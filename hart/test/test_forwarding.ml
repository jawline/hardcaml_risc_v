open! Core
open Hardcaml
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits
module Forward_tracker = Forward_tracker.Make (Example_hart)

module Test_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; tracked0_valid : 'a
      ; tracked0_register : 'a [@bits 32]
      ; tracked0_index : 'a [@bits 5]
      ; tracked1_valid : 'a
      ; tracked1_register : 'a [@bits 32]
      ; tracked1_index : 'a [@bits 5]
      ; tracked2_valid : 'a
      ; tracked2_register : 'a [@bits 32]
      ; tracked2_index : 'a [@bits 5]
      ; in_arg1_valid : 'a
      ; in_arg1_register : 'a [@bits 32]
      ; in_arg1_index : 'a [@bits 5]
      ; in_arg2_valid : 'a
      ; in_arg2_register : 'a [@bits 32]
      ; in_arg2_index : 'a [@bits 5]
      ; new_outstanding_valid : 'a
      ; new_outstanding_index : 'a [@bits 5]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { out_arg1_register : 'a [@bits 32]
      ; out_arg1_index : 'a [@bits 5]
      ; out_arg2_register : 'a [@bits 32]
      ; out_arg2_index : 'a [@bits 5]
      ; source_args_are_current : 'a
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock
         ; clear
         ; tracked0_valid
         ; tracked0_register
         ; tracked0_index
         ; tracked1_valid
         ; tracked1_register
         ; tracked1_index
         ; tracked2_valid
         ; tracked2_register
         ; tracked2_index
         ; in_arg1_valid
         ; in_arg1_register
         ; in_arg1_index
         ; in_arg2_valid
         ; in_arg2_register
         ; in_arg2_index
         ; new_outstanding_valid
         ; new_outstanding_index
         } :
          _ I.t)
    =
    let tracked_registers : Signal.t Forward_tracker.Active_forward.With_valid.t list =
      [ { valid = tracked0_valid
        ; value =
            { register = tracked0_register
            ; index = tracked0_index
            ; set_rd = tracked0_valid
            ; advance = tracked0_valid
            }
        }
      ; { valid = tracked1_valid
        ; value =
            { register = tracked1_register
            ; index = tracked1_index
            ; set_rd = tracked1_valid
            ; advance = tracked1_valid
            }
        }
      ; { valid = tracked2_valid
        ; value =
            { register = tracked2_register
            ; index = tracked2_index
            ; set_rd = tracked2_valid
            ; advance = tracked2_valid
            }
        }
      ]
    in
    let source_args : Signal.t Forward_tracker.Source_arg.With_valid.t list =
      [ { valid = in_arg1_valid
        ; value = { register = in_arg1_register; index = in_arg1_index }
        }
      ; { valid = in_arg2_valid
        ; value = { register = in_arg2_register; index = in_arg2_index }
        }
      ]
    in
    let new_outstanding_forward : Signal.t Forward_tracker.Outstanding_forward.With_valid.t =
      { valid = new_outstanding_valid; value = { index = new_outstanding_index } }
    in
    let input : Signal.t Forward_tracker.I.t =
      { clock = { clock; clear }
      ; pipeline_clear = clear
      ; active_forwards = tracked_registers
      ; new_outstanding_forward
      ; issue_advance = Signal.gnd
      ; source_args
      }
    in
    let result = Forward_tracker.hierarchical scope input in
    let arg1 = List.nth_exn result.source_args 0 in
    let arg2 = List.nth_exn result.source_args 1 in
    { O.out_arg1_register = arg1.register
    ; out_arg1_index = arg1.index
    ; out_arg2_register = arg2.register
    ; out_arg2_index = arg2.index
    ; source_args_are_current = result.source_args_are_current
    }
  ;;
end

module Harness = Cyclesim_harness.Make (Test_machine.I) (Test_machine.O)

type tracked =
  { valid : bool
  ; register : int
  ; index : int
  }

type source_arg =
  { valid : bool
  ; register : int
  ; index : int
  }

type expected_arg =
  { register : int
  ; index : int
  }
[@@deriving sexp]

let set_inputs ~(tracked : tracked list) ~(source_args : source_arg list) sim =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  let set_tracked i ({ valid; register; index } : tracked) =
    let valid_signal, register_signal, index_signal =
      match i with
      | 0 -> inputs.tracked0_valid, inputs.tracked0_register, inputs.tracked0_index
      | 1 -> inputs.tracked1_valid, inputs.tracked1_register, inputs.tracked1_index
      | 2 -> inputs.tracked2_valid, inputs.tracked2_register, inputs.tracked2_index
      | _ -> assert false
    in
    valid_signal := of_bool valid;
    register_signal := of_unsigned_int ~width:32 register;
    index_signal := of_unsigned_int ~width:5 index
  in
  List.iteri tracked ~f:set_tracked;
  match source_args with
  | [ arg1; arg2 ] ->
    inputs.in_arg1_valid := of_bool arg1.valid;
    inputs.in_arg1_register := of_unsigned_int ~width:32 arg1.register;
    inputs.in_arg1_index := of_unsigned_int ~width:5 arg1.index;
    inputs.in_arg2_valid := of_bool arg2.valid;
    inputs.in_arg2_register := of_unsigned_int ~width:32 arg2.register;
    inputs.in_arg2_index := of_unsigned_int ~width:5 arg2.index;
    inputs.new_outstanding_valid := gnd;
    inputs.new_outstanding_index := of_unsigned_int ~width:5 0
  | _ -> raise_s [%message "expected exactly two source args"]
;;

let clear_tracker sim =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  inputs.clear := vdd;
  Cyclesim.cycle sim;
  inputs.clear := gnd
;;

let check ~tracked ~source_args ~(expected : expected_arg list) sim =
  clear_tracker sim;
  set_inputs ~tracked ~source_args sim;
  Cyclesim.cycle sim;
  let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
  let actual =
    [ { register = to_int_trunc !(outputs.out_arg1_register)
      ; index = to_int_trunc !(outputs.out_arg1_index)
      }
    ; { register = to_int_trunc !(outputs.out_arg2_register)
      ; index = to_int_trunc !(outputs.out_arg2_index)
      }
    ]
  in
  let equal a b = a.register = b.register && a.index = b.index in
  if not (List.equal equal actual expected)
  then
    raise_s
      [%message
        "forwarded arguments mismatch"
          (actual : expected_arg list)
          (expected : expected_arg list)]
;;

let expect_int ~name actual expected =
  if actual <> expected then raise_s [%message name (actual : int) (expected : int)]
;;

let expect_bool ~name actual expected =
  if not (Bool.equal actual expected)
  then failwithf "%s: actual=%b expected=%b" name actual expected ()
;;

let%expect_test "forwarding tracker selects newest matching valid result" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    (* Newest valid entry wins for matching index. *)
    check
      ~tracked:
        [ { valid = true; register = 0x55; index = 5 }
        ; { valid = true; register = 0x44; index = 5 }
        ; { valid = true; register = 0x66; index = 6 }
        ]
      ~source_args:
        [ { valid = true; register = 0x05; index = 5 }
        ; { valid = true; register = 0x06; index = 6 }
        ]
      ~expected:[ { register = 0x55; index = 5 }; { register = 0x66; index = 6 } ]
      sim;
    (* Invalid newest entry falls back to the next matching valid entry. *)
    check
      ~tracked:
        [ { valid = false; register = 0x55; index = 5 }
        ; { valid = true; register = 0x44; index = 5 }
        ; { valid = true; register = 0x66; index = 6 }
        ]
      ~source_args:
        [ { valid = true; register = 0x05; index = 5 }
        ; { valid = true; register = 0x06; index = 6 }
        ]
      ~expected:[ { register = 0x44; index = 5 }; { register = 0x66; index = 6 } ]
      sim;
    (* No match leaves the source argument unchanged. *)
    check
      ~tracked:
        [ { valid = true; register = 0x55; index = 5 }
        ; { valid = false; register = 0x77; index = 7 }
        ; { valid = true; register = 0x00; index = 0 }
        ]
      ~source_args:
        [ { valid = true; register = 0x77; index = 7 }
        ; { valid = true; register = 0x00; index = 0 }
        ]
      ~expected:[ { register = 0x77; index = 7 }; { register = 0x00; index = 0 } ]
      sim;
    (* Both source args can be overridden from the same tracked entry. *)
    check
      ~tracked:
        [ { valid = true; register = 0x99; index = 3 }
        ; { valid = false; register = 0; index = 0 }
        ; { valid = false; register = 0; index = 0 }
        ]
      ~source_args:
        [ { valid = true; register = 0x01; index = 3 }
        ; { valid = true; register = 0x02; index = 3 }
        ]
      ~expected:[ { register = 0x99; index = 3 }; { register = 0x99; index = 3 } ]
      sim;
    (* Invalid source args are left unchanged even when the index matches. *)
    check
      ~tracked:
        [ { valid = true; register = 0x99; index = 3 }
        ; { valid = false; register = 0; index = 0 }
        ; { valid = false; register = 0; index = 0 }
        ]
      ~source_args:
        [ { valid = false; register = 0x01; index = 3 }
        ; { valid = true; register = 0x02; index = 3 }
        ]
      ~expected:[ { register = 0x01; index = 3 }; { register = 0x99; index = 3 } ]
      sim;
    (* A valid tracked result is retained while its input is invalid. *)
    clear_tracker sim;
    set_inputs
      ~tracked:
        [ { valid = true; register = 0xAA; index = 5 }
        ; { valid = false; register = 0; index = 0 }
        ; { valid = false; register = 0; index = 0 }
        ]
      ~source_args:
        [ { valid = true; register = 0x01; index = 5 }
        ; { valid = true; register = 0x02; index = 3 }
        ]
      sim;
    Cyclesim.cycle sim;
    set_inputs
      ~tracked:
        [ { valid = false; register = 0xBB; index = 5 }
        ; { valid = false; register = 0; index = 0 }
        ; { valid = false; register = 0; index = 0 }
        ]
      ~source_args:
        [ { valid = true; register = 0x01; index = 5 }
        ; { valid = true; register = 0x02; index = 3 }
        ]
      sim;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_int ~name:"retained arg1" (to_int_trunc !(outputs.out_arg1_register)) 0xAA;
    expect_int ~name:"unchanged arg2" (to_int_trunc !(outputs.out_arg2_register)) 0x02);
  [%expect {| |}]
;;
