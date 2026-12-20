(** The write back stage implementation.

    Commits architectural state, detects deviations from the predicted PC+4 flow
    and selects the external ecall transaction.  The output is combinational;
    the surrounding [One_in_flight] wrapper owns the architectural register
    output register. *)
open! Core

open Hardcaml
open Signal
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  let register_width = Register_width.bits Hart_config.register_width

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; registers : 'a Registers.For_writeback.t [@rtlprefix "input_"]
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; ecall_transaction : 'a Transaction.With_valid.t
      ; system_clear : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { valid : 'a
      ; registers : 'a Registers.For_writeback.With_valid.t
      ; is_ecall : 'a
      ; fault : 'a
      ; branched : 'a
      ; branched_new_pc : 'a [@bits register_width]
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  let input_valid (i : _ I.t) = i.instruction.valid

  let map_input_valid (i : _ I.t) ~valid =
    { i with instruction = { With_valid.valid; value = i.instruction.value } }
  ;;

  let output_valid (o : _ O.t) = o.valid

  let map_output_valid (o : _ O.t) ~valid =
    { o with valid; registers = { o.registers with valid } }
  ;;

  let output_clear (i : _ I.t) = i.system_clear
  let output_reg_enable (_o : _ O.t) = vdd

  let create scope (i : _ I.t) =
    let valid = i.instruction.valid in
    let input_instr = i.instruction.value in
    let spec_no_clear = Clocking.to_spec_no_clear i.clock in
    let wb_instr =
      Decoded_instruction.Of_signal.mux2
        valid
        input_instr
        (Decoded_instruction.Of_signal.reg ~enable:valid spec_no_clear input_instr)
    in
    let wb_transaction =
      Transaction.Of_signal.mux2
        valid
        i.transaction
        (Transaction.Of_signal.reg ~enable:valid spec_no_clear i.transaction)
    in
    let%hw pending = wire 1 in
    let%hw active = valid |: pending in
    let ecall_transaction = i.ecall_transaction in
    let%hw wb_is_ecall_op =
      Decoded_opcode.valid wb_instr.opcode System &: wb_instr.is_ecall
    in
    let%hw wb_wait_ecall = wb_is_ecall_op &: ~:(ecall_transaction.valid) in
    (* Do not commit on a unified pipeline clear.  The clear may be due to an
       older instruction branching away from PC+4; the successor is wrong path
       and must not update architectural state. *)
    let%hw commit =
      active
      &: ~:(wb_instr.opcode.packed ==:. 0)
      &: ~:wb_wait_ecall
      &: ~:(i.clock.clear)
    in
    pending
    <-- reg
          (Clocking.to_spec i.clock)
          (mux2
             (valid &: wb_wait_ecall)
             vdd
             (mux2 (pending &: ~:wb_wait_ecall) gnd pending));
    let%hw wb_is_ecall = commit &: wb_is_ecall_op in
    let wb_transaction_effective =
      Transaction.Of_signal.onehot_select
        [ { With_valid.valid = wb_is_ecall; value = ecall_transaction.value }
        ; { With_valid.valid = ~:wb_is_ecall; value = wb_transaction }
        ]
    in
    let%hw is_ecall =
      commit &: Decoded_opcode.valid wb_instr.opcode System &: wb_instr.is_ecall
    in
    let transaction =
      Transaction.Of_signal.onehot_select
        [ { With_valid.valid = is_ecall; value = ecall_transaction.value }
        ; { With_valid.valid = ~:is_ecall; value = wb_transaction }
        ]
    in
    { O.valid = commit
    ; registers =
        ({ valid = commit
         ; value =
             Registers.set_pc
               (Registers.For_writeback.to_registers i.registers)
               transaction.new_pc
             |> Registers.assign_when
                  ~when_:transaction.set_rd
                  ~index_signal:wb_instr.rd
                  ~value_signal:transaction.new_rd
             |> Registers.For_writeback.of_registers
         }
         : Signal.t Registers.For_writeback.With_valid.t)
    ; is_ecall = is_ecall &: ecall_transaction.valid
    ; fault =
        active &: mux2 valid i.error (reg ~enable:valid spec_no_clear i.error)
    ; branched =
        commit
        &: ~:(i.system_clear)
        &: (wb_transaction_effective.new_pc <>: wb_instr.pc +:. 4)
    ; branched_new_pc = wb_transaction_effective.new_pc
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"write_back" create input
  ;;
end
