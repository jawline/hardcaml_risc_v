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
    ; pipeline_clear : 'a
    ; input : 'a Entry.With_valid.t
    ; retired : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t = { hazards : 'a Entry.t list }
end

let create ~pipeline_length ({ I.clock; pipeline_clear; input; retired } : _ I.t) =
  let clock = Clocking.add_clear clock pipeline_clear in
  let spec = Clocking.to_spec clock in
  let push = input.valid in
  let count_width = address_bits_for (pipeline_length + 1) in
  let zero_count = zero count_width in
  (* in_flight <= in_flight + push - retire. *)
  let next_count count =
    let increment = uextend ~width:count_width (push &: ~:retired) in
    let decrement = uextend ~width:count_width (retired &: ~:push) in
    count +: increment -: decrement |> sel_bottom ~width:count_width
  in
  let in_flight = reg_fb ~width:count_width ~clear_to:zero_count spec ~f:next_count in
  (* Shift only when an instruction is accepted.  Slot 0 is the newest entry.
     Entries beyond the valid window keep their old values but are masked out. *)
  let slots =
    List.init pipeline_length ~f:Fn.id
    |> List.fold ~init:(input.value, []) ~f:(fun (previous, slots) _index ->
      let slot = Entry.Of_signal.reg ~enable:push spec previous in
      slot, slot :: slots)
    |> snd
    |> List.rev
  in
  let hazards =
    List.mapi slots ~f:(fun index (slot : _ Entry.t) ->
      let in_valid_window = in_flight >:. index in
      { Entry.rd = slot.rd; will_set = slot.will_set &: in_valid_window })
  in
  { O.hazards }
;;
