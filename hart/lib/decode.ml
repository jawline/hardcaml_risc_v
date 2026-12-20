(** The decode stage implementation.  Decodes a fetched instruction using the
    current committed register file.  The surrounding [One_in_flight] wrapper
    owns the input handshake and output register. *)
open! Core

open Hardcaml
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; valid : 'a
      ; registers : 'a Registers.For_writeback.t
      ; instruction : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t = { instruction : 'a Decoded_instruction.With_valid.t }
    [@@deriving hardcaml]
  end

  let input_valid (i : _ I.t) = i.valid
  let map_input_valid (i : _ I.t) ~valid = { i with valid }
  let output_valid (o : _ O.t) = o.instruction.valid

  let map_output_valid (o : _ O.t) ~valid =
    { O.instruction = { With_valid.valid; value = o.instruction.value } }
  ;;

  let output_clear (i : _ I.t) = i.clock.clear
  let output_reg_enable (_ : _ O.t) = vdd

  let create scope (i : _ I.t) =
    { O.instruction =
        { With_valid.valid = i.valid
        ; value =
            Decoded_instruction.of_instruction
              i.instruction
              (Registers.For_writeback.to_registers i.registers)
              scope
        }
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"decode" create input
  ;;
end
