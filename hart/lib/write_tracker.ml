(** Tracks the writer metadata of all instructions currently in the pipeline
    for decode RAW hazard detection.  Entries are pushed when an instruction is
    accepted into Decode and popped when an instruction retires at WriteBack. *)
open! Core

open Hardcaml
open Signal

module Entry = struct
  module T = struct
    type 'a t =
      { rd : 'a [@bits 5]
      ; will_set : 'a
      }
    [@@deriving hardcaml]
  end

  include T
  module With_valid = With_valid.Wrap.Make (T)
end

module I = struct
  type 'a t =
    { clock : 'a Clocking.t
    ; input : 'a Entry.With_valid.t
    ; retired : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { hazards : 'a Entry.t list }
end

let valid (t : Signal.t Entry.With_valid.t) = t.valid
let value (t : Signal.t Entry.With_valid.t) = t.value

let create ~pipeline_length (i : _ I.t) =
  let spec = Clocking.to_spec i.clock in
  let pointer_width = address_bits_for pipeline_length in
  let incr pointer =
    mux2 (pointer ==:. pipeline_length - 1) (zero pointer_width) (pointer +:. 1)
  in
  let head =
    reg_fb ~enable:i.retired ~width:pointer_width spec ~f:(fun head ->
      (incr head) )
  in
  let tail =
    reg_fb ~enable:i.input.valid ~width:pointer_width spec ~f:(fun tail ->
      (incr tail) )
  in
  let input_slot : Signal.t Entry.With_valid.t =
    { With_valid.valid = vdd; value = i.input.value }
  in
  let invalid : Signal.t Entry.With_valid.t = Entry.With_valid.Of_signal.zero ()
    
  in
  let slots =
    List.init pipeline_length ~f:(fun index ->
      let write_here = i.input.valid &: (tail ==:. index) in
      let retire_here = i.retired &: (head ==:. index) in
      Entry.With_valid.Of_signal.reg
        ~enable:(write_here |: retire_here)
        spec
        (Entry.With_valid.Of_signal.mux2 write_here input_slot invalid))
  in
  { O.hazards =
      List.map slots ~f:(fun slot ->
        { Entry.rd = (value slot).rd
        ; will_set = (value slot).will_set &: valid slot
        })
  }
;;
