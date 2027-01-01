open! Core

open Hardcaml
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) : sig
  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; registers : 'a Registers.For_writeback.t
      ; memory_capacity : 'a [@bits Register_width.bits Hart_config.register_width]
      ; rd : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { read_bus : 'a Memory.Read_bus.Source.t
      ; instruction : 'a
      ; pc : 'a
      ; predicted_successor : 'a
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
