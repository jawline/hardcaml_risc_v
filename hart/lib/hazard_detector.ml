(** Decode RAW hazard detection against in-flight writers. *)
open! Core

open Hardcaml
open Signal

module Make
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  module I = struct
    type 'a t =
      { decoded_head : 'a Decoded_instruction.t
      ; hazards : 'a Write_tracker.Entry.t list
      }
  end

  module O = struct
    type 'a t = { raw_hazard : 'a }
  end

  let create (i : _ I.t) =
    let decoded_head = i.decoded_head in
    let hazard_with_entry (entry : _ Write_tracker.Entry.t) =
      let rs1_match = decoded_head.uses_rs1 &: (decoded_head.rs1_index ==: entry.rd) in
      let rs2_match = decoded_head.uses_rs2 &: (decoded_head.rs2_index ==: entry.rd) in
      entry.will_set &: (entry.rd <>:. 0) &: (rs1_match |: rs2_match)
    in
    { O.raw_hazard =
        List.fold i.hazards ~init:gnd ~f:(fun acc entry -> acc |: hazard_with_entry entry)
    }
  ;;
end
