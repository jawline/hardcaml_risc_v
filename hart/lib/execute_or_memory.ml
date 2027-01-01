(** Combined Execute-or-Memory stage.

    Non-memory instructions are handled by [Execute], while load/store/CSR
    instructions are handled by [Memory_op]. Both operate on the same input
    instruction in parallel and the result is selected based on the decoded
    opcode. This stage is intended to be registered once (e.g. with
    [One_in_flight]) instead of registering Execute and Memory separately. *)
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
  module Execute =
    Execute.Make (Hart_config) (Registers) (Decoded_instruction) (Transaction)

  module Memory_op =
    Memory_op_with_passthrough.Make (Hart_config) (Memory) (Registers)
      (Decoded_instruction)
      (Transaction)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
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
    let%hw side_effect_allowed = wire 1 in
    let execute =
      Execute.hierarchical
        scope
        { Execute.I.clock = i.clock
        ; pipeline_clear = i.pipeline_clear
        ; instruction = i.instruction
        }
    in
    let memory =
      Memory_op.hierarchical
        scope
        { Memory_op.I.clock = i.clock
        ; pipeline_clear = i.pipeline_clear
        ; instruction = i.instruction
        ; transaction = Transaction.Of_signal.zero ()
        ; error = gnd
        ; side_effect_allowed
        ; instret = i.instret
        ; read_bus = i.read_bus
        ; read_response = i.read_response
        ; write_bus = i.write_bus
        ; write_response = i.write_response
        }
    in
    let memory_instruction = memory.instruction.value in
    let needs_memory =
      Decoded_opcode.valid memory_instruction.opcode Load
      |: Decoded_opcode.valid memory_instruction.opcode Store
      |: (Decoded_opcode.valid memory_instruction.opcode System
          &: memory_instruction.is_csr)
    in
    let instruction : Signal.t Decoded_instruction.With_valid.t =
      { With_valid.valid =
          mux2 needs_memory memory.instruction.valid execute.instruction.valid
      ; value =
          Decoded_instruction.Of_signal.mux2
            needs_memory
            memory.instruction.value
            execute.instruction.value
      }
    in
    let transaction =
      Transaction.Of_signal.mux2 needs_memory memory.transaction execute.transaction
    in
    let spec =
      Clocking.to_spec (Clocking.add_clear i.clock i.pipeline_clear)
    in
    (* [One_in_flight] qualifies the incoming valid with ready, so this updates
       exactly when an instruction is accepted into the stage. A younger
       instruction will only be allowed to perform memory side effects if the
       previously accepted instruction was not a mispredicted transfer. *)
    side_effect_allowed
    <-- reg
          ~clear_to:vdd
          ~initialize_to:Bits.vdd
          ~enable:i.instruction.valid
          spec
          ~:(transaction.mispredict);
    { O.instruction
    ; transaction
    ; error = mux2 needs_memory memory.error execute.error
    ; read_bus = memory.read_bus
    ; write_bus = memory.write_bus
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"execute_or_memory" create input
  ;;
end
