open! Core
open Hardcaml
module Test_util = Util
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits

let debug = false

module Memory_controller = Test_memory_controller
module Registers = Registers.Make (Example_hart)
module Decoded_instruction = Decoded_instruction.Make (Example_hart) (Registers)
open Memory_controller.Memory_bus
module Fetch = Fetch.Make (Example_hart) (Memory_controller.Memory_bus) (Registers) (Decoded_instruction)

module Test_machine = struct
  open! Signal
  open! Always

  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; committed_pc : 'a [@bits 32]
      ; rs1_value : 'a [@bits 32]
      ; rd : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { instruction : 'a [@bits 32]
      ; pc : 'a [@bits 32]
      ; predicted_successor : 'a [@bits 32]
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  let create (scope : Scope.t) ({ I.clock; clear; committed_pc; rs1_value; rd } : _ I.t) =
    let read_bus = Read_bus.Dest.Of_always.wire zero in
    let read_response = Read_response.With_valid.Of_always.wire zero in
    let zero_registers = Registers.For_writeback.Of_signal.zero () in
    let registers : Signal.t Registers.For_writeback.t =
      { pc = committed_pc
      ; general =
          List.mapi zero_registers.general ~f:(fun i v ->
            if i = 0 then rs1_value else v)
      }
    in
    let fetch =
      Fetch.hierarchical
        scope
        { Fetch.I.clock = { clock; clear }
        ; pipeline_clear = clear
        ; registers
        ; memory_capacity = Signal.of_unsigned_int ~width:32 1024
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
    { O.instruction = fetch.instruction
    ; pc = fetch.pc
    ; predicted_successor = fetch.predicted_successor
    ; empty = fetch.empty
    }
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
  inputs.rs1_value := Bits.zero 32;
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

let j_type ~rd ~imm =
  (((imm lsr 20) land 0x1) lsl 31)
  lor (((imm lsr 1) land 0x3ff) lsl 21)
  lor (((imm lsr 11) land 0x1) lsl 20)
  lor (((imm lsr 12) land 0xff) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor 0x6f
;;

let%expect_test "fetch redirects direct JAL without flushing" =
  create_sim (fun sim ->
    let program =
      Array.init 128 ~f:(fun i ->
        let word =
          match i / 4 with
          | 1 -> j_type ~rd:0 ~imm:20 (* pc 4 -> pc 24 *)
          | _ -> 0x00000013 (* nop *)
        in
        Bits.of_unsigned_int ~width:8 ((word lsr (i % 4 * 8)) land 0xff))
    in
    Test_util.program_ram sim program;
    clear sim;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    let seen = ref [] in
    for _ = 1 to 80 do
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
     ((0 19) (4 20971631) (24 19) (28 19) (32 19) (36 19) (40 19) (44 19)))
    |}]
;;

let i_type ~op ~rd ~funct3 ~rs1 ~imm =
  ((imm land 0xfff) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

let%expect_test "fetch predicts JALR target from committed register" =
  create_sim (fun sim ->
    let jalr = i_type ~op:0x67 ~rd:0 ~funct3:0 ~rs1:1 ~imm:4 in
    let program =
      Array.init 128 ~f:(fun i ->
        let word = match i / 4 with 0 -> jalr | _ -> 0x00000013 in
        Bits.of_unsigned_int ~width:8 ((word lsr (i % 4 * 8)) land 0xff))
    in
    Test_util.program_ram sim program;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    inputs.rs1_value := Bits.of_unsigned_int ~width:32 20;
    inputs.clear := Bits.vdd;
    Cyclesim.cycle ~n:10 sim;
    inputs.clear := Bits.gnd;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    let seen = ref [] in
    for _ = 1 to 80 do
      if not (Bits.to_bool !(outputs.empty))
      then (
        let pc = Bits.to_int_trunc !(outputs.pc) in
        let predicted_successor = Bits.to_int_trunc !(outputs.predicted_successor) in
        if pc = 0 && predicted_successor <> 24
        then failwithf "bad JALR prediction %d" predicted_successor ();
        seen := pc :: !seen;
        inputs.rd := Bits.vdd;
        Cyclesim.cycle sim;
        inputs.rd := Bits.gnd)
      else Cyclesim.cycle sim
    done;
    print_s [%message (List.take (List.rev !seen) 8 : int list)]);
  [%expect {| ("List.take (List.rev (!seen)) 8" (0 24 28 32 36 40 44 48)) |}]
;;

let b_type ~op ~funct3 ~rs1 ~rs2 ~imm =
  (((imm lsr 12) land 0x1) lsl 31)
  lor (((imm lsr 5) land 0x3f) lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor (((imm lsr 1) land 0xf) lsl 8)
  lor (((imm lsr 11) land 0x1) lsl 7)
  lor (op land 0x7f)
;;

let%expect_test "fetch predicts backward branches taken and forward not taken" =
  create_sim (fun sim ->
    let backward_branch = b_type ~op:0x63 ~funct3:0 ~rs1:0 ~rs2:0 ~imm:(-8) in
    let program =
      Array.init 128 ~f:(fun i ->
        let word =
          match i / 4 with
          | 2 -> backward_branch (* pc 8 -> pc 0 *)
          | _ -> 0x00000013
        in
        Bits.of_unsigned_int ~width:8 ((word lsr (i % 4 * 8)) land 0xff))
    in
    Test_util.program_ram sim program;
    clear sim;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    let seen = ref [] in
    for _ = 1 to 80 do
      if not (Bits.to_bool !(outputs.empty))
      then (
        let pc = Bits.to_int_trunc !(outputs.pc) in
        let predicted_successor = Bits.to_int_trunc !(outputs.predicted_successor) in
        seen := (pc, predicted_successor) :: !seen;
        inputs.rd := Bits.vdd;
        Cyclesim.cycle sim;
        inputs.rd := Bits.gnd)
      else Cyclesim.cycle sim
    done;
    print_s [%message (List.take (List.rev !seen) 8 : (int * int) list)]);
  [%expect
    {|
    ("List.take (List.rev (!seen)) 8"
     ((0 4) (4 8) (8 0) (0 4) (4 8) (8 0) (0 4) (4 8)))
    |}]
;;

let%expect_test "fetch predicts forward branches not taken" =
  create_sim (fun sim ->
    let forward_branch = b_type ~op:0x63 ~funct3:0 ~rs1:0 ~rs2:0 ~imm:8 in
    let program =
      Array.init 128 ~f:(fun i ->
        let word =
          match i / 4 with
          | 0 -> forward_branch (* pc 0 -> pc 8 *)
          | _ -> 0x00000013
        in
        Bits.of_unsigned_int ~width:8 ((word lsr (i % 4 * 8)) land 0xff))
    in
    Test_util.program_ram sim program;
    clear sim;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    let seen = ref [] in
    for _ = 1 to 80 do
      if not (Bits.to_bool !(outputs.empty))
      then (
        let pc = Bits.to_int_trunc !(outputs.pc) in
        let predicted_successor = Bits.to_int_trunc !(outputs.predicted_successor) in
        seen := (pc, predicted_successor) :: !seen;
        inputs.rd := Bits.vdd;
        Cyclesim.cycle sim;
        inputs.rd := Bits.gnd)
      else Cyclesim.cycle sim
    done;
    print_s [%message (List.take (List.rev !seen) 8 : (int * int) list)]);
  [%expect
    {|
    ("List.take (List.rev (!seen)) 8"
     ((0 4) (4 8) (8 12) (12 16) (16 20) (20 24) (24 28) (28 32)))
    |}]
;;
