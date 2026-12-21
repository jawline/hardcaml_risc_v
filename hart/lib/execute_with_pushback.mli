open! Core

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) : sig
  module Implementation :
    module type of Execute.Make
                    (Hart_config)
                    (Registers)
                    (Decoded_instruction)
                    (Transaction)

  include module type of One_in_flight.Make (Implementation)
end
