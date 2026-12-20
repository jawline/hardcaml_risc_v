(** End-to-end tests for the pipelined hart. A small BRAM-backed hart is run
    against a handful of programs; each test checks the architectural final
    state (PC and registers) and prints pipeline statistics. *)
open! Core

open Hardcaml
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open Hardcaml_memory_controller
open! Bits
module Test_util = Util

module Memory_controller = Bram_memory_controller.Make (struct
    let capacity_in_bytes = 1024
    let address_width = 8
    let data_bus_width = 32

    module Instruction_config = struct
      let num_read_channels = 1
      let num_write_channels = 0
      let cache_memory = None
    end

    module Data_config = struct
      let num_read_channels = 1
      let num_write_channels = 1
      let cache_memory = None
    end
  end)

open Memory_controller.Memory_bus
module Registers = Registers.Make (Example_hart)
module Decoded_instruction = Decoded_instruction.Make (Example_hart) (Registers)
module Transaction = Transaction.Make (Example_hart) (Memory_controller.Memory_bus)

module Hart =
  Hart.Make (Example_hart) (Memory_controller.Memory_bus) (Registers)
    (Decoded_instruction)
    (Transaction)

module Test_machine = struct
  open! Signal
  open! Always

  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { registers : 'a Registers.t
      ; retires : 'a [@bits 32]
      ; clocks : 'a [@bits 32]
      ; pipeline_clears : 'a [@bits 32]
      ; decode_stalls : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create scope ({ I.clock; clear } : _ I.t) =
    let read_instruction = Read_bus.Dest.Of_always.wire zero in
    let read_instruction_response = Read_response.With_valid.Of_always.wire zero in
    let read_data = Read_bus.Dest.Of_always.wire zero in
    let read_data_response = Read_response.With_valid.Of_always.wire zero in
    let write_data = Write_bus.Dest.Of_always.wire zero in
    let write_data_response = Write_response.With_valid.Of_always.wire zero in
    let hart =
      Hart.hierarchical
        scope
        { Hart.I.clock = { clock; clear }
        ; ecall_transaction =
            { With_valid.valid = gnd
            ; value =
                { Transaction.set_rd = gnd
                ; new_rd = zero 32
                ; new_pc = zero 32
                ; branch = gnd
                ; error = gnd
                }
            }
        ; read_instruction = Read_bus.Dest.Of_always.value read_instruction
        ; read_instruction_response =
            Read_response.With_valid.Of_always.value read_instruction_response
        ; read_data = Read_bus.Dest.Of_always.value read_data
        ; read_data_response = Read_response.With_valid.Of_always.value read_data_response
        ; write_data = Write_bus.Dest.Of_always.value write_data
        ; write_data_response =
            Write_response.With_valid.Of_always.value write_data_response
        }
    in
    let controller =
      Memory_controller.hierarchical
        ~build_mode:Simulation
        ~read_latency:1
        ~priority_mode:Priority_order
        scope
        { Memory_controller.I.clock = { clock; clear }
        ; flush = gnd
        ; instruction =
            { read_to_controller = [ hart.read_instruction ]; write_to_controller = [] }
        ; data =
            { read_to_controller = [ hart.read_data ]
            ; write_to_controller = [ hart.write_data ]
            }
        }
    in
    compile
      [ Read_bus.Dest.Of_always.assign
          read_instruction
          (List.nth_exn controller.instruction.read_to_controller 0)
      ; Read_response.With_valid.Of_always.assign
          read_instruction_response
          (List.nth_exn controller.instruction.read_response 0)
      ; Read_bus.Dest.Of_always.assign
          read_data
          (List.nth_exn controller.data.read_to_controller 0)
      ; Read_response.With_valid.Of_always.assign
          read_data_response
          (List.nth_exn controller.data.read_response 0)
      ; Write_bus.Dest.Of_always.assign
          write_data
          (List.nth_exn controller.data.write_to_controller 0)
      ; Write_response.With_valid.Of_always.assign
          write_data_response
          (List.nth_exn controller.data.write_response 0)
      ];
    { O.registers = Hart.O.registers hart
    ; retires = hart.retires
    ; clocks = hart.clocks
    ; pipeline_clears = hart.pipeline_clears
    ; decode_stalls = hart.decode_stalls
    }
  ;;
end

module Harness = Cyclesim_harness.Make (Test_machine.I) (Test_machine.O)

(* Minimal RISC-V encoders, enough for the tiny programs below. *)
let r_type ~op ~rd ~funct3 ~rs1 ~rs2 ~funct7 =
  (funct7 lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

let i_type ~op ~rd ~funct3 ~rs1 ~imm =
  ((imm land 0xfff) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor (op land 0x7f)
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

let j_type ~op ~rd ~imm =
  (((imm lsr 20) land 0x1) lsl 31)
  lor (((imm lsr 1) land 0x3ff) lsl 21)
  lor (((imm lsr 11) land 0x1) lsl 20)
  lor (((imm lsr 12) land 0xff) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

let addi rd rs1 imm = i_type ~op:0x13 ~rd ~funct3:0 ~rs1 ~imm
let beq rs1 rs2 imm = b_type ~op:0x63 ~funct3:0 ~rs1 ~rs2 ~imm
let nop = addi 0 0 0

let write_program sim insns =
  let ram = Cyclesim.lookup_mem_by_name sim "main_memory_bram" |> Option.value_exn in
  let bytes =
    Array.init 128 ~f:(fun i ->
      let word = List.nth insns (i / 4) |> Option.value ~default:nop in
      Bits.of_unsigned_int ~width:8 ((word lsr (i % 4 * 8)) land 0xff))
  in
  Array.iteri ~f:(fun i m -> Cyclesim.Memory.of_bits ~address:i ram m) bytes
;;

let int signal = Bits.to_int_trunc !signal

let check_register ~(registers : _ Registers.t) ~index ~expected =
  let actual = int (List.nth_exn registers.general index) in
  if actual <> expected
  then
    raise_s [%message "bad register value" (index : int) (actual : int) (expected : int)]
;;

let check_pc ~(registers : _ Registers.t) ~expected =
  let actual = int registers.pc in
  if actual <> expected then raise_s [%message "bad pc" (actual : int) (expected : int)]
;;

let run_until_pc sim ~pc =
  let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
  let rec loop cycles =
    if int outputs.registers.pc = pc
    then ()
    else if cycles >= 5000
    then raise_s [%message "timed out waiting for pc" (pc : int)]
    else (
      Cyclesim.cycle sim;
      loop (cycles + 1))
  in
  loop 0
;;

let run_program
      ~name
      ~insns
      ~expected_pc
      ~expected_registers
      ~expected_clears
      ~expected_stalls
  =
  Harness.run
    ~trace:`All_named
    ~create:Test_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs:_ sim ->
       write_program sim insns;
       inputs.clear := vdd;
       Cyclesim.cycle ~n:10 sim;
       inputs.clear := gnd;
       run_until_pc sim ~pc:expected_pc;
       let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
       let clocks = int outputs.clocks in
       check_pc ~registers:outputs.registers ~expected:expected_pc;
       List.iter expected_registers ~f:(fun (index, expected) ->
         check_register ~registers:outputs.registers ~index ~expected);
       let retires = int outputs.retires in
       let pipeline_clears = int outputs.pipeline_clears in
       let decode_stalls = int outputs.decode_stalls in
       if pipeline_clears <> expected_clears
       then
         raise_s
           [%message
             "bad pipeline clear count" (pipeline_clears : int) (expected_clears : int)];
       if decode_stalls <> expected_stalls
       then
         raise_s
           [%message
             "bad decode stall count" (decode_stalls : int) (expected_stalls : int)];
       let retires_per_clock = Float.of_int retires /. Float.of_int clocks in
       printf
         "%s: clocks=%d retires=%d retires_per_clock=%.3f pipeline_clears=%d \
          decode_stalls=%d pc=%d\n"
         name
         clocks
         retires
         retires_per_clock
         pipeline_clears
         decode_stalls
         expected_pc)
;;

let sentinel = addi 31 0 0

let%expect_test "execute pipeline statistics" =
  run_program
    ~name:"fully predictable"
    ~insns:[ addi 1 0 11; addi 2 0 22; addi 3 0 33; addi 4 0 44; addi 5 0 55; sentinel ]
    ~expected_pc:20
    ~expected_registers:[ 0, 0; 1, 11; 2, 22; 3, 33; 4, 44; 5, 55; 6, 0 ]
    ~expected_clears:0
    ~expected_stalls:0;
  run_program
    ~name:"dependency stall"
    ~insns:[ addi 1 0 5; addi 2 1 0; addi 3 2 0; addi 4 3 0; sentinel ]
    ~expected_pc:16
    ~expected_registers:[ 0, 0; 1, 5; 2, 5; 3, 5; 4, 5; 5, 0 ]
    ~expected_clears:0
    ~expected_stalls:12;
  run_program
    ~name:"branch"
    ~insns:
      [ addi 1 0 7
      ; beq 1 0 12
      ; addi 2 0 20
      ; beq 1 1 8
      ; addi 3 0 99
      ; addi 4 0 30
      ; sentinel
      ]
    ~expected_pc:24
    ~expected_registers:[ 0, 0; 1, 7; 2, 20; 3, 0; 4, 30; 5, 0 ]
    ~expected_clears:1
    ~expected_stalls:4;
  run_program
    ~name:"loop with dependency"
    ~insns:
      [ addi 1 0 0
      ; addi 2 0 3
      ; addi 1 1 2
      ; addi 3 1 0
      ; addi 2 2 (-1)
      ; b_type ~op:0x63 ~funct3:1 ~rs1:2 ~rs2:0 ~imm:(-12)
      ; addi 4 1 0
      ; sentinel
      ]
    ~expected_pc:28
    ~expected_registers:[ 0, 0; 1, 6; 2, 0; 3, 6; 4, 6; 5, 0 ]
    ~expected_clears:2
    ~expected_stalls:27;
  [%expect
    {|
    fully predictable: clocks=10 retires=5 retires_per_clock=0.500 pipeline_clears=0 decode_stalls=0 pc=20
    dependency stall: clocks=21 retires=4 retires_per_clock=0.190 pipeline_clears=0 decode_stalls=12 pc=16
    branch: clocks=20 retires=5 retires_per_clock=0.250 pipeline_clears=1 decode_stalls=4 pc=24
    loop with dependency: clocks=59 retires=15 retires_per_clock=0.254 pipeline_clears=2 decode_stalls=27 pc=28
    |}]
;;
