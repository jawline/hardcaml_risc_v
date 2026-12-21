(** Takes a set of active hazards and a decoded instruction and decides if a
    hazard has happened (so this instruction should stall).  *)

open! Core

open Hardcaml

module Make
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) : sig
  module I : sig
    type 'a t =
      { decoded_head : 'a Decoded_instruction.t
      ; hazards : 'a Write_tracker.Entry.t list
      }
  end

  module O : sig
    type 'a t = { should_stall : 'a }
  end

  val create : Signal.t I.t -> Signal.t O.t
end
