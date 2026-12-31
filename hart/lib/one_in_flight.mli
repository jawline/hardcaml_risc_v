open! Core
open Hardcaml

module type Module = sig
  module I : Interface.S
  module O : Interface.S

  val input_valid : Signal.t I.t -> Signal.t
  val map_input_valid : Signal.t I.t -> valid:Signal.t -> Signal.t I.t
  val output_valid : Signal.t O.t -> Signal.t
  val map_output_valid : Signal.t O.t -> valid:Signal.t -> Signal.t O.t

  (** When should the output data be cleared (not the valid signal). Useful for Write_back where the output is actually our register file. *)
  val output_clear : Signal.t I.t -> Signal.t

  (** When should the output data be registered, it can be conditional when the output is valid on details about the output. *)
  val output_reg_enable : Signal.t O.t -> Signal.t

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end

module Make (M : Module) : sig
  val input_valid : Signal.t M.I.t -> Signal.t
  val output_valid : Signal.t M.O.t -> Signal.t

  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; input : 'a M.I.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { ready : 'a
      ; output : 'a M.O.t
      ; raw_output : 'a M.O.t (** Used for pass through signals like memory access *)
      }
    [@@deriving hardcaml]
  end

  val create : Scope.t -> Signal.t I.t -> Signal.t O.t
  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
