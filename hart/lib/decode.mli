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
      ; valid : 'a
      ; registers : 'a Registers.For_writeback.t
      ; instruction : 'a [@bits 32]
      ; predicted_successor : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t = { instruction : 'a Decoded_instruction.With_valid.t }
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
