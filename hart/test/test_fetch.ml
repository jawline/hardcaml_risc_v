open! Core
open Hardcaml
module Test_util = Util
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits

let debug = false

module Memory_controller = Test_memory_controller
module Registers = Registers.Make (Example_hart)
open Memory_controller.Memory_bus
module Fetch = Fetch.Make (Example_hart) (Memory_controller.Memory_bus) (Registers)

module Test_machine = struct
  open! Signal
  open! Always

  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; committed_pc : 'a [@bits 32]
      ; rd : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { instruction : 'a [@bits 32]
      ; pc : 'a [@bits 32]
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  let create (scope : Scope.t) ({ I.clock; clear; committed_pc; rd } : _ I.t) =
    let read_bus = Read_bus.Dest.Of_always.wire zero in
    let read_response = Read_response.With_valid.Of_always.wire zero in
    let registers =
      { (Registers.For_writeback.Of_signal.zero ()) with pc = committed_pc }
    in
    let fetch =
      Fetch.hierarchical
        scope
        { Fetch.I.clock = { clock; clear }
        ; pipeline_clear = clear
        ; registers
        ; rd
        ; read_bus = Read_bus.Dest.Of_always.value read_bus
        ; read_response = Read_response.With_valid.Of_always.value read_response
        }
    in
    let controller =
      Memory_controller.hierarchical
        ~build_mode:Simulation
        ~priority_mode:Priority_order
        ~read_latency:4
        scope
        { Memory_controller.I.clock = { clock; clear }
        ; flush = Signal.gnd
        ; instruction = { read_to_controller = []; write_to_controller = [] }
        ; data =
            { write_to_controller = [ Write_bus.Source.Of_signal.zero () ]
            ; read_to_controller = [ fetch.read_bus ]
            }
        }
    in
    compile
      [ Read_bus.Dest.Of_always.assign
          read_bus
          (List.nth_exn controller.data.read_to_controller 0)
      ; Read_response.With_valid.Of_always.assign
          read_response
          (List.nth_exn controller.data.read_response 0)
      ];
    { O.instruction = fetch.instruction; pc = fetch.pc; empty = fetch.empty }
  ;;
end

module Harness = Cyclesim_harness.Make (Test_machine.I) (Test_machine.O)

let waves_config = Waves_config.to_home_subdirectory_when debug

let create_sim f =
  Harness.run
    ~trace:`All_named
    ~create:Test_machine.create
    ~waves_config
    (fun ~inputs:_ ~outputs:_ sim -> f sim)
;;

let clear sim =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  inputs.clear := Bits.vdd;
  Cyclesim.cycle ~n:10 sim;
  inputs.clear := Bits.gnd
;;

let%expect_test "free running fetch" =
  create_sim (fun sim ->
    Test_util.program_ram
      sim
      (Array.init
         ~f:(fun i -> Bits.of_unsigned_int ~width:8 (if i % 4 = 0 then i else 0))
         128);
    clear sim;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    let seen = ref [] in
    for _ = 1 to 60 do
      if not (Bits.to_bool !(outputs.empty))
      then (
        seen
        := (Bits.to_int_trunc !(outputs.pc), Bits.to_int_trunc !(outputs.instruction))
           :: !seen;
        inputs.rd := Bits.vdd;
        Cyclesim.cycle sim;
        inputs.rd := Bits.gnd)
      else Cyclesim.cycle sim
    done;
    print_s [%message (List.take (List.rev !seen) 8 : (int * int) list)]);
  [%expect
    {|
    ("List.take (List.rev (!seen)) 8"
     ((0 0) (4 4) (8 8) (12 12) (16 16) (20 20) (24 24) (28 28)))
    |}]
;;
