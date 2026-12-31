open! Core
open Hardcaml

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) : sig
  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; instret : 'a
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { valid : 'a [@rtlprefix "output_"]
      ; value : 'a [@bits register_width]
      }
    [@@deriving hardcaml]
  end

  val hierarchical
    :  initialize_registers_to:Bits.t
    -> Scope.t
    -> Signal.t I.t
    -> Signal.t O.t
end
