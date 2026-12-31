open! Core
open Hardcaml
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits

module Test_machine = struct
  open! Signal

  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; push : 'a
      ; rd : 'a [@bits 5]
      ; will_set : 'a
      ; retired : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t = { hazards : 'a Write_tracker.Entry.t list [@length 4] }
    [@@deriving hardcaml]
  end

  let create _scope ({ I.clock; clear; push; rd; will_set; retired } : _ I.t) =
    let input : Signal.t Write_tracker.Entry.With_valid.t =
      { valid = push; value = { Write_tracker.Entry.rd; will_set } }
    in
    let tracker =
      Write_tracker.create
        ~pipeline_length:4
        { Write_tracker.I.clock = { clock; clear }
        ; pipeline_clear = clear
        ; input
        ; retired
        }
    in
    { O.hazards = tracker.hazards }
  ;;
end

module Harness = Cyclesim_harness.Make (Test_machine.I) (Test_machine.O)

let hazards_to_string hazards =
  List.filter_map hazards ~f:(fun (entry : Bits.t ref Write_tracker.Entry.t) ->
    let rd = !(entry.rd) |> to_int_trunc in
    let will_set = !(entry.will_set) |> to_int_trunc in
    Option.some_if (will_set <> 0) (sprintf "%d:%d" rd will_set))
  |> List.sort ~compare:String.compare
  |> String.concat ~sep:","
;;

type model_entry =
  { rd : int
  ; will_set : bool
  }

let model_to_string model =
  List.filter_map model ~f:(fun { rd; will_set } ->
    Option.some_if will_set (sprintf "%d:1" rd))
  |> List.sort ~compare:String.compare
  |> String.concat ~sep:","
;;

let check_equal (outputs : Bits.t ref Test_machine.O.t) ~model =
  let actual = hazards_to_string outputs.hazards in
  let expected = model_to_string model in
  if not (String.equal actual expected)
  then
    raise_s
      [%message
        "write tracker hazards disagree with model" (actual : string) (expected : string)]
;;

let set_inputs sim ~clear ~push ~rd ~will_set ~retired =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  inputs.clear := if clear then vdd else gnd;
  inputs.push := if push then vdd else gnd;
  inputs.rd := of_unsigned_int ~width:5 rd;
  inputs.will_set := if will_set then vdd else gnd;
  inputs.retired := if retired then vdd else gnd
;;

let cycle sim ~clear ~push ~rd ~will_set ~retired ~model =
  set_inputs sim ~clear ~push ~rd ~will_set ~retired;
  Cyclesim.cycle sim;
  let model =
    if clear
    then []
    else (
      (* Model is newest first. *)
      let model = if retired then List.rev (List.tl_exn (List.rev model)) else model in
      let model = if push then { rd; will_set } :: model else model in
      model)
  in
  let outputs : Bits.t ref Test_machine.O.t = Cyclesim.outputs sim in
  check_equal outputs ~model;
  model
;;

let%expect_test "write tracker shift register with occupancy mask" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    (* Push I0 (x1) then retire it before any further push.  No pop means the
          old entry remains in the shift register, but it must be masked. *)
    let model = ref [] in
    model
    := cycle sim ~clear:false ~push:true ~rd:1 ~will_set:true ~retired:false ~model:!model;
    model
    := cycle
         sim
         ~clear:false
         ~push:false
         ~rd:0
         ~will_set:false
         ~retired:false
         ~model:!model;
    model
    := cycle
         sim
         ~clear:false
         ~push:false
         ~rd:0
         ~will_set:false
         ~retired:true
         ~model:!model;
    (* Push three entries, then drain them with no further pushes. *)
    model
    := cycle sim ~clear:false ~push:true ~rd:2 ~will_set:true ~retired:false ~model:!model;
    model
    := cycle sim ~clear:false ~push:true ~rd:3 ~will_set:true ~retired:false ~model:!model;
    model
    := cycle sim ~clear:false ~push:true ~rd:4 ~will_set:true ~retired:false ~model:!model;
    let outputs : Bits.t ref Test_machine.O.t = Cyclesim.outputs sim in
    print_s [%message (hazards_to_string outputs.hazards : string)];
    model
    := cycle
         sim
         ~clear:false
         ~push:false
         ~rd:0
         ~will_set:false
         ~retired:true
         ~model:!model;
    print_s [%message (hazards_to_string outputs.hazards : string)];
    model
    := cycle
         sim
         ~clear:false
         ~push:false
         ~rd:0
         ~will_set:false
         ~retired:true
         ~model:!model;
    model
    := cycle
         sim
         ~clear:false
         ~push:false
         ~rd:0
         ~will_set:false
         ~retired:true
         ~model:!model;
    print_s [%message (hazards_to_string outputs.hazards : string)];
    (* Random push/retire/clear traffic bounded to at most 4 in flight. *)
    Random.init 42;
    for _ = 1 to 1000 do
      let clear = Random.int 100 < 3 in
      let retired = (not clear) && List.length !model > 0 && Random.int 2 = 0 in
      let can_push = (not clear) && (List.length !model < 4 || retired) in
      let push = can_push && Random.int 2 = 0 in
      let rd = Random.int 32 in
      let will_set = Random.bool () in
      model := cycle sim ~clear ~push ~rd ~will_set ~retired ~model:!model
    done;
    print_endline "random traffic matched");
  [%expect
    {|
    ("hazards_to_string outputs.hazards" 2:1,3:1,4:1)
    ("hazards_to_string outputs.hazards" 3:1,4:1)
    ("hazards_to_string outputs.hazards" "")
    random traffic matched
    |}]
;;
