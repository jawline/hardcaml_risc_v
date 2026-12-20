(** The memory stage implementation.

    Load/store/CSR instructions use the core [Memory_op] logic.  Every other
    instruction is passed through unchanged (the passthrough mux is part of the
    implementation, not the [One_in_flight] wrapper). *)
open! Core

open Hardcaml
open Hardcaml_memory_controller
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  module Memory_op =
    Memory_op.Make (Hart_config) (Memory) (Registers) (Decoded_instruction) (Transaction)

  let register_width = Register_width.bits Hart_config.register_width

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; branched : 'a
      ; branched_new_pc : 'a [@bits register_width]
      ; instret : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      ; write_bus : 'a Memory.Write_bus.Dest.t
      ; write_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; read_bus : 'a Memory.Read_bus.Source.t
      ; write_bus : 'a Memory.Write_bus.Source.t
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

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

  let create scope (i : _ I.t) =
    let valid = i.instruction.valid in
    let input_instruction = i.instruction.value in
    let spec_no_clear = Clocking.to_spec_no_clear i.clock in
    let held_instruction =
      Decoded_instruction.Of_signal.reg ~enable:valid spec_no_clear input_instruction
    in
    let held_transaction =
      Transaction.Of_signal.reg ~enable:valid spec_no_clear i.transaction
    in
    let held_error = reg ~enable:valid spec_no_clear i.error in
    let instruction =
      Decoded_instruction.Of_signal.mux2 valid input_instruction held_instruction
    in
    let transaction = Transaction.Of_signal.mux2 valid i.transaction held_transaction in
    let error = mux2 valid i.error held_error in
    let%hw last_mem_new_pc = wire register_width in
    let%hw is_load = Decoded_opcode.valid instruction.opcode Load in
    let%hw is_store = Decoded_opcode.valid instruction.opcode Store in
    let%hw is_csr =
      Decoded_opcode.valid instruction.opcode System &: instruction.is_csr
    in
    let%hw needs_op = is_load |: is_store |: is_csr in
    let%hw side_effect_allowed = last_mem_new_pc ==: instruction.pc in
    let%hw core_start = valid &: needs_op &: side_effect_allowed in
    let logic =
      Memory_op.hierarchical
        scope
        { Memory_op.I.clock = i.clock
        ; instruction = { With_valid.valid = core_start; value = instruction }
        ; instret = i.instret
        ; read_bus = i.read_bus
        ; read_response = i.read_response
        ; write_bus = i.write_bus
        ; write_response = i.write_response
        }
    in
    let current_transaction =
      Transaction.Of_signal.onehot_select
        [ { With_valid.valid = needs_op; value = logic.transaction }
        ; { With_valid.valid = ~:needs_op; value = transaction }
        ]
    in
    let%hw current_error = mux2 needs_op logic.error error in
    let%hw effective_new_pc = mux2 needs_op (instruction.pc +:. 4) transaction.new_pc in
    (* [last_mem_new_pc] must survive a pipeline clear: on a branched
       instruction it is loaded with the branched target so side effects for
       the new path are allowed.  The stage clock carries [pipeline_clear] as
       its clear, so use a no-clear register here and reset explicitly only on
       the external system clear (when [branched] is low). *)
    let%hw system_clear = i.clock.clear &: ~:(i.branched) in
    let%hw last_mem_new_pc_next =
      mux2
        system_clear
        (zero register_width)
        (mux2 i.branched i.branched_new_pc (mux2 valid effective_new_pc last_mem_new_pc))
    in
    last_mem_new_pc <-- reg (Clocking.to_spec_no_clear i.clock) last_mem_new_pc_next;
    let output_valid = mux2 needs_op logic.valid valid in
    { O.instruction = { With_valid.valid = output_valid; value = instruction }
    ; transaction = current_transaction
    ; error = current_error
    ; read_bus = logic.read_bus
    ; write_bus = logic.write_bus
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"memory_op" create input
  ;;
end
