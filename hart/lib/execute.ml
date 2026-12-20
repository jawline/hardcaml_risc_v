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
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      }
    [@@deriving hardcaml]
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
        scope
        ({ pc
         ; opcode
         ; argument_1
         ; argument_2
         ; alu_operation
         ; muldiv_operation
         ; is_muldiv
         ; _
         } :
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
        { Transaction.set_rd = vdd; new_rd; error = gnd; new_pc = next_instruction pc }
    }
  ;;

  (** Assign PC = argument 1 + argument 2, set rd = pc + 4. Implements JAL and JALR. *)
  let assign_pc_sum_of_arguments
        ~valid
        (decoded_instruction : _ Decoded_instruction.t)
        scope
    =
    let new_pc =
      let%hw arg1 = decoded_instruction.argument_1 in
      let%hw arg2 = decoded_instruction.argument_2 in
      arg1 +: arg2
    in
    let new_pc = concat_msb [ drop_bottom ~width:1 new_pc; zero 1 ] in
    { Opcode_output.valid =
        valid
        &: Decoded_opcode.valid decoded_instruction.opcode Assign_pc_sum_of_arguments
    ; transaction =
        { Transaction.set_rd = vdd
        ; new_rd = next_instruction decoded_instruction.pc
        ; new_pc
        ; error = gnd
        }
    }
  ;;

  (** The branch table either compares rs1 and rs2 based on funct3 and then
    either adds a b immediate to the PC or skips to the next instruction
    based on the result. *)
  let branch_instruction ~valid (decoded_instruction : _ Decoded_instruction.t) scope =
    let { Branch.O.new_pc } =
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
        { Transaction.set_rd = gnd; new_rd = zero register_width; error = gnd; new_pc }
    }
  ;;

  module Table_entry = struct
    (* This doesn't need to be a whole type *)
    type 'a t =
      { opcode : Decoded_opcode.t
      ; output : 'a Opcode_output.t
      }
    [@@deriving fields ~getters]

    let create ~opcode output = { opcode; output }
  end

  let instruction_table ~clock ~valid ~decoded_instruction scope =
    [ Table_entry.create
        ~opcode:Decoded_opcode.ALU
        (op_instructions ~clock ~valid scope decoded_instruction)
    ; Table_entry.create
        ~opcode:Decoded_opcode.Assign_pc_sum_of_arguments
        (assign_pc_sum_of_arguments ~valid decoded_instruction scope)
    ; Table_entry.create
        ~opcode:Decoded_opcode.Branch
        (branch_instruction ~valid decoded_instruction scope)
    ]
  ;;

  let input_valid (i : _ I.t) = i.instruction.valid

  let map_input_valid (i : _ I.t) ~valid =
    { i with instruction = { With_valid.valid; value = i.instruction.value } }
  ;;

  let output_valid (o : _ O.t) = o.instruction.valid

  let map_output_valid (o : _ O.t) ~valid =
    { o with instruction = { With_valid.valid; value = o.instruction.value } }
  ;;

  let output_clear (i : _ I.t) = i.clock.clear
  let output_reg_enable (_ : _ O.t) = vdd

  let create scope ({ I.clock; instruction } : _ I.t) =
    let input_valid = instruction.valid in
    let input_instruction = instruction.value in
    let spec = Clocking.to_spec clock in
    let spec_no_clear = Clocking.to_spec_no_clear clock in
    let%hw is_muldiv =
      if Hart_config.Extensions.zmul
      then Option.value_exn input_instruction.is_muldiv
      else gnd
    in
    let%hw mul_start =
      input_valid &: Decoded_opcode.valid input_instruction.opcode ALU &: is_muldiv
    in
    let%hw mul_pending = wire 1 in
    let held_instruction : Signal.t Decoded_instruction.t =
      Decoded_instruction.Of_signal.reg ~enable:mul_start spec_no_clear input_instruction
    in
    let decoded_instruction =
      Decoded_instruction.Of_signal.mux2 mul_pending held_instruction input_instruction
    in
    let valid = input_valid in
    let instruction_table = instruction_table ~clock ~valid ~decoded_instruction scope in
    let executed_valid =
      List.map ~f:Table_entry.output instruction_table
      |> List.map ~f:Opcode_output.valid
      |> List.reduce_exn ~f:( |: )
    in
    (* Instructions handled by the memory or write back stages are simply
       passed through this stage. *)
    let opcode = decoded_instruction.opcode in
    let%hw pass_through_valid =
      valid
      &: (Decoded_opcode.valid opcode Load
          |: Decoded_opcode.valid opcode Store
          |: Decoded_opcode.valid opcode System)
    in
    let pass_through_transaction =
      { Transaction.set_rd = gnd
      ; new_rd = zero register_width
      ; new_pc = next_instruction decoded_instruction.pc
      ; error = gnd
      }
    in
    let transaction =
      let opcodes_with_valid =
        List.map ~f:Table_entry.output instruction_table
        |> List.map ~f:(fun output ->
          { With_valid.valid = output.valid; value = output.transaction })
      in
      Transaction.Of_signal.onehot_select
        ({ With_valid.valid = pass_through_valid; value = pass_through_transaction }
         :: opcodes_with_valid)
    in
    let valid = executed_valid |: pass_through_valid in
    let%hw mul_done = mul_pending &: executed_valid in
    mul_pending <-- reg spec (mux2 mul_start vdd (mux2 mul_done gnd mul_pending));
    { O.instruction = { With_valid.valid; value = decoded_instruction }
    ; transaction
    ; error = transaction.error
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"execute" create input
  ;;
end
