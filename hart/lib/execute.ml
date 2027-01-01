open! Core
open Hardcaml
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  module Op = Op.Make (Hart_config)
  module Op_with_mul = Op_with_mul.Make (Hart_config)
  module Branch = Branch.Make (Hart_config)

  let register_width = Register_width.bits Hart_config.register_width
  let instruction_size_in_bytes = 4
  let next_instruction = incr ~by:instruction_size_in_bytes

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"input$"]
  end

  module O = struct
    type 'a t =
      { instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"output$"]
  end

  module Opcode_output = struct
    type 'a t =
      { valid : 'a
      ; transaction : 'a Transaction.t
      }
    [@@deriving fields ~getters]
  end

  let op_instructions
        ~valid
        ~clock
        ~pipeline_clear
        ~pc
        scope
        ({ opcode; argument_1; argument_2; alu_operation; muldiv_operation; is_muldiv; _ } :
          _ Decoded_instruction.t)
    =
    let alu_input = valid &: Decoded_opcode.valid opcode ALU in
    let valid, new_rd =
      if Hart_config.Extensions.zmul
      then (
        let { Op_with_mul.O.valid; rd = new_rd } =
          Op_with_mul.hierarchical
            scope
            { Op_with_mul.I.clock
            ; pipeline_clear
            ; valid = alu_input
            ; alu_op = alu_operation
            ; muldiv_op = Option.value_exn muldiv_operation
            ; is_muldiv = Option.value_exn is_muldiv
            ; lhs = argument_1
            ; rhs = argument_2
            }
        in
        valid, new_rd)
      else (
        let { Op.O.valid; rd = new_rd } =
          Op.hierarchical
            scope
            { Op.I.valid = alu_input
            ; op = alu_operation
            ; lhs = argument_1
            ; rhs = argument_2
            }
        in
        valid, new_rd)
    in
    { Opcode_output.valid
    ; transaction =
        { Transaction.set_rd = vdd
        ; new_rd
        ; error = gnd
        ; new_pc = next_instruction pc
        ; mispredict = gnd
        }
    }
  ;;

  (** Assign PC = argument 1 + argument 2, set rd = pc + 4. Implements JAL and JALR. *)
  let assign_pc_sum_of_arguments
        ~valid
        (decoded_instruction : _ Decoded_instruction.t)
        _scope
    =
    { Opcode_output.valid =
        valid
        &: Decoded_opcode.valid decoded_instruction.opcode Assign_pc_sum_of_arguments
    ; transaction =
        { Transaction.set_rd = vdd
        ; new_rd = next_instruction decoded_instruction.pc
        ; new_pc =
            concat_msb
              [ drop_bottom
                  ~width:1
                  (decoded_instruction.argument_1 +: decoded_instruction.argument_2)
              ; zero 1
              ]
        ; mispredict = gnd
        ; error = gnd
        }
    }
  ;;

  (** The branch table either compares rs1 and rs2 based on funct3 and then
    either adds a b immediate to the PC or skips to the next instruction
    based on the result. *)
  let branch_instruction ~valid (decoded_instruction : _ Decoded_instruction.t) scope =
    let { Branch.O.new_pc; branch = _ } =
      Branch.hierarchical
        scope
        { Branch.I.op = decoded_instruction.branch_onehot
        ; lhs = decoded_instruction.argument_1
        ; rhs = decoded_instruction.argument_2
        ; branch_offset = decoded_instruction.argument_3
        ; pc = decoded_instruction.pc
        }
    in
    { Opcode_output.valid =
        valid &: Decoded_opcode.valid decoded_instruction.opcode Branch
    ; transaction =
        { Transaction.set_rd = gnd
        ; new_rd = zero register_width
        ; error = gnd
        ; new_pc
        ; mispredict = gnd
        }
    }
  ;;

  (** Instructions handled by the memory or write back stages are 
      passed through this stage. *)
  let pass_through_instruction
        ~valid
        (decoded_instruction : _ Decoded_instruction.t)
        _scope
    =
    { Opcode_output.valid =
        valid
        &: (Decoded_opcode.valid decoded_instruction.opcode Load
            |: Decoded_opcode.valid decoded_instruction.opcode Store
            |: Decoded_opcode.valid decoded_instruction.opcode System)
    ; transaction =
        { Transaction.set_rd = gnd
        ; new_rd = zero register_width
        ; new_pc = next_instruction decoded_instruction.pc
        ; mispredict = gnd
        ; error = gnd
        }
    }
  ;;

  let instruction_table ~clock ~pipeline_clear ~valid ~pc input_instruction scope =
    ( op_instructions ~clock ~pipeline_clear ~valid ~pc scope input_instruction
    , assign_pc_sum_of_arguments ~valid input_instruction scope
    , branch_instruction ~valid input_instruction scope
    , pass_through_instruction ~valid input_instruction scope )
  ;;

  let input_valid (i : _ I.t) = i.instruction.valid

  let map_input_valid (i : _ I.t) ~valid =
    { i with instruction = { With_valid.valid; value = i.instruction.value } }
  ;;

  let output_valid (o : _ O.t) = o.instruction.valid

  let map_output_valid (o : _ O.t) ~valid =
    { o with instruction = { With_valid.valid; value = o.instruction.value } }
  ;;

  let output_clear (i : _ I.t) = i.clock.clear |: i.pipeline_clear
  let output_reg_enable (_ : _ O.t) = vdd

  let create scope ({ I.clock; pipeline_clear; instruction } : _ I.t) =
    let stage_clock = Clocking.add_clear clock pipeline_clear in
    let valid = instruction.valid in
    let input_instruction = instruction.value in
    let%hw mul_start =
      valid
      &: Decoded_opcode.valid input_instruction.opcode ALU
      &:
      if Hart_config.Extensions.zmul
      then Option.value_exn input_instruction.is_muldiv
      else gnd
    in
    let%hw mul_pending = wire 1 in
    let cached_instruction =
      Decoded_instruction.Of_signal.reg
        ~enable:mul_start
        (Clocking.to_spec_no_clear stage_clock)
        input_instruction
    in
    let pc = mux2 mul_pending cached_instruction.pc input_instruction.pc in
    let alu_output, assign_output, branch_output, pass_through_output =
      instruction_table ~clock ~pipeline_clear ~valid ~pc input_instruction scope
    in
    let alu_valid = Opcode_output.valid alu_output in
    let assign_valid = Opcode_output.valid assign_output in
    let branch_valid = Opcode_output.valid branch_output in
    let pass_through_valid = Opcode_output.valid pass_through_output in
    let executed_valid = alu_valid |: assign_valid |: branch_valid in
    let predicted_successor =
      mux2 mul_pending cached_instruction.predicted_successor input_instruction.predicted_successor
    in
    let transaction =
      let select =
        concat_msb [ assign_valid |: branch_valid; alu_valid |: branch_valid ]
      in
      let transaction =
        Transaction.Of_signal.mux
          select
          [ pass_through_output.transaction
          ; alu_output.transaction
          ; assign_output.transaction
          ; branch_output.transaction
          ]
      in
      { transaction with mispredict = transaction.new_pc <>: predicted_successor }
    in
    mul_pending
    <-- reg
          (Clocking.to_spec stage_clock)
          (mux2 mul_start vdd (mul_pending &: ~:executed_valid));
    { O.instruction =
        { With_valid.valid = executed_valid |: pass_through_valid
        ; value =
            Decoded_instruction.Of_signal.mux2
              mul_pending
              cached_instruction
              input_instruction
        }
    ; transaction
    ; error = transaction.error
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"execute" create input
  ;;
end
