(** The combined Execute-or-Memory stage wrapped by [One_in_flight]. *)
open! Core

open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  module Implementation =
    Execute_or_memory.Make (Hart_config) (Memory) (Registers) (Decoded_instruction)
      (Transaction)

  include One_in_flight.Make (Implementation)
end
