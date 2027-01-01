(** One-cycle forwarding stage.

    Takes the registered Decode output, resolves its source operands through
    [Forward_tracker], and registers the rewritten instruction for Execute.
    [ready] applies Decode backpressure while source operands are not yet
    current or the stage cannot advance. *)
open! Core
open Hardcaml

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) : sig
  module Forward_tracker : module type of Forward_tracker.Make (Hart_config)

  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; active_forwards :
          'a Forward_tracker.Active_forward.With_valid.t list [@length 3]
      ; next_ready : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { ready : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml]
  end

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
