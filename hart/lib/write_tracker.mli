open! Core
open Hardcaml

module Entry : sig
  type 'a t =
    { rd : 'a [@bits 5]
    ; will_set : 'a
    }
  [@@deriving hardcaml]

  module With_valid : With_valid.Wrap.S with type 'a value = 'a t
end

module I : sig
  type 'a t =
    { clock : 'a Clocking.t
    ; pipeline_clear : 'a
    ; input : 'a Entry.With_valid.t
    ; retired : 'a
    }
  [@@deriving hardcaml]
end

module O : sig
  type 'a t = { hazards : 'a Entry.t list }
end

val create : pipeline_length:int -> Signal.t I.t -> Signal.t O.t
