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
  let push = i.input.valid in
  let retired = i.retired in
  let zero_entry : Signal.t Entry.t = { Entry.rd = zero 5; will_set = gnd } in
  let invalid : Signal.t Entry.With_valid.t =
    { With_valid.valid = gnd; value = zero_entry }
  in
  let regs =
    List.init pipeline_length ~f:(fun _ -> Entry.With_valid.Of_signal.wires ())
  in
  (* Remove the oldest entry when an instruction retires. *)
  let after_pop =
    List.init pipeline_length ~f:(fun index ->
      let current = List.nth_exn regs index in
      let after_shift =
        if index = pipeline_length - 1 then invalid else List.nth_exn regs (index + 1)
      in
      Entry.With_valid.Of_signal.mux2 retired after_shift current)
  in
  (* Insert a new instruction into the first free slot. *)
  let rec insert_push slots all_previous_valid =
    match slots with
    | [] -> []
    | slot :: rest ->
      let slot_was_valid = valid slot in
      let fill = push &: all_previous_valid &: ~:slot_was_valid in
      let slot = Entry.With_valid.Of_signal.mux2 fill i.input slot in
      let all_previous_valid = all_previous_valid &: slot_was_valid in
      slot :: insert_push rest all_previous_valid
  in
  let next = insert_push after_pop vdd in
  List.iter2_exn regs next ~f:(fun reg_value next_value ->
    Entry.With_valid.Of_signal.(reg_value <-- reg spec next_value));
  let hazards =
    List.map regs ~f:(fun slot ->
      { Entry.rd = (value slot).rd; will_set = (value slot).will_set &: valid slot })
  in
  { O.hazards }
;;
