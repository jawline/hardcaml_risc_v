(** The decode stage: the decode implementation wrapped by [One_in_flight]. *)
open! Core

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  module Implementation = Decode.Make (Hart_config) (Registers) (Decoded_instruction)
  include One_in_flight.Make (Implementation)
end
