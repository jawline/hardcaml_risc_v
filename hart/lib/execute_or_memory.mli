(** Combined Execute-or-Memory stage implementation.

    Executes ALU/branch/jump instructions through [Execute] and load/store/CSR
    instructions through [Memory_op] in parallel, selecting the appropriate
    result from the decoded opcode. Registered as a single stage by
    [One_in_flight], this replaces the sequential Execute -> Memory stages. *)
open! Core

open Hardcaml
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) : sig
  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; side_effect_allowed : 'a
      ; instret : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      ; write_bus : 'a Memory.Write_bus.Dest.t
      ; write_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; read_bus : 'a Memory.Read_bus.Source.t
      ; write_bus : 'a Memory.Write_bus.Source.t
      }
    [@@deriving hardcaml]
  end

  val input_valid : Signal.t I.t -> Signal.t
  val map_input_valid : Signal.t I.t -> valid:Signal.t -> Signal.t I.t
  val output_valid : Signal.t O.t -> Signal.t
  val map_output_valid : Signal.t O.t -> valid:Signal.t -> Signal.t O.t
  val output_clear : Signal.t I.t -> Signal.t
  val output_reg_enable : Signal.t O.t -> Signal.t
  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
