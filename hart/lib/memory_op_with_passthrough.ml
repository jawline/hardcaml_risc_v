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

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; side_effect_allowed : 'a
      ; instret : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      ; write_bus : 'a Memory.Write_bus.Dest.t
      ; write_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"input$"]
  end

  module O = struct
    type 'a t =
      { instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; read_bus : 'a Memory.Read_bus.Source.t
      ; write_bus : 'a Memory.Write_bus.Source.t
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"output$"]
  end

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

  let create scope (i : _ I.t) =
    let valid = i.instruction.valid in
    let input_instruction = i.instruction.value in
    let spec_no_clear = Clocking.to_spec_no_clear i.clock in
    let instruction =
      Decoded_instruction.Of_signal.mux2
        valid
        input_instruction
        (Decoded_instruction.Of_signal.reg ~enable:valid spec_no_clear input_instruction)
    in
    let transaction =
      Transaction.Of_signal.mux2
        valid
        i.transaction
        (Transaction.Of_signal.reg ~enable:valid spec_no_clear i.transaction)
    in
    let%hw needs_op =
      Decoded_opcode.valid instruction.opcode Load
      |: Decoded_opcode.valid instruction.opcode Store
      |: (Decoded_opcode.valid instruction.opcode System &: instruction.is_csr)
    in
    let logic =
      Memory_op.hierarchical
        scope
        { Memory_op.I.clock = i.clock
        ; pipeline_clear = i.pipeline_clear
        ; instruction =
            { With_valid.valid = valid &: needs_op &: i.side_effect_allowed
            ; value = instruction
            }
        ; instret = i.instret
        ; read_bus = i.read_bus
        ; read_response = i.read_response
        ; write_bus = i.write_bus
        ; write_response = i.write_response
        }
    in
    { O.instruction =
        { With_valid.valid = mux2 needs_op logic.valid valid; value = instruction }
    ; transaction =
        Transaction.Of_signal.onehot_select
          [ { With_valid.valid = needs_op; value = logic.transaction }
          ; { With_valid.valid = ~:needs_op; value = transaction }
          ]
    ; error =
        mux2
          needs_op
          logic.error
          (mux2 valid i.error (reg ~enable:valid spec_no_clear i.error))
    ; read_bus = logic.read_bus
    ; write_bus = logic.write_bus
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"memory_op" create input
  ;;
end
