(** The execute stage: the core [Execute] implementation wrapped by
    [One_in_flight]. *)
open! Core

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  module Implementation =
    Execute.Make (Hart_config) (Registers) (Decoded_instruction) (Transaction)

  include One_in_flight.Make (Implementation)
end
