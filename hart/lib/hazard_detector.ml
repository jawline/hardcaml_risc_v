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
    { O.raw_hazard =
        List.fold i.hazards ~init:gnd ~f:(fun acc (entry : _ Write_tracker.Entry.t) ->
          acc
          |: (entry.will_set
              &: (entry.rd <>:. 0)
              &: ((i.decoded_head.uses_rs1
                   &: (i.decoded_head.rs1_index ==: entry.rd))
                  |: (i.decoded_head.uses_rs2
                      &: (i.decoded_head.rs2_index ==: entry.rd)))))
    }
  ;;
end
