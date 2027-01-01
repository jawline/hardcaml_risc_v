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
        ; memory_capacity = Signal.of_unsigned_int ~width:32 1024
        ; ecall_transaction =
            { With_valid.valid = gnd
            ; value =
                { Transaction.set_rd = gnd
                ; new_rd = zero 32
                ; new_pc = zero 32
                ; mispredict = gnd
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
    ~expected_stalls:0;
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
    ~expected_stalls:0;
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
    ~expected_clears:1
    ~expected_stalls:0;
  [%expect
    {|
    fully predictable: clocks=10 retires=5 retires_per_clock=0.500 pipeline_clears=0 decode_stalls=0 pc=20
    dependency stall: clocks=12 retires=4 retires_per_clock=0.333 pipeline_clears=0 decode_stalls=0 pc=16
    branch: clocks=17 retires=5 retires_per_clock=0.294 pipeline_clears=1 decode_stalls=0 pc=24
    loop with dependency: clocks=32 retires=15 retires_per_clock=0.469 pipeline_clears=1 decode_stalls=0 pc=28
    |}]
;;

(* The following tests inject pipeline_clear on the same cycle that a stage sees
   a valid operation, then immediately issue a second request and check that the
   stage recovers and performs the second operation correctly. Stages which are
   wrapped in [One_in_flight] are tested through the wrapped interface. *)

let s_type ~op ~funct3 ~rs1 ~rs2 ~imm =
  (((imm lsr 5) land 0x7f) lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((imm land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

module Decode_with_clear =
  Decode_with_pushback.Make (Example_hart) (Registers) (Decoded_instruction)

module Decode_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { ready : 'a
      ; out_valid : 'a
      ; out_rd : 'a [@bits 5]
      ; out_arg1 : 'a [@bits 32]
      ; out_arg2 : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock; clear; pipeline_clear; next_ready; valid; instruction } : _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers = Registers.For_writeback.Of_signal.zero () in
    let decode =
      Decode_with_clear.hierarchical
        scope
        { Decode_with_clear.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Decode_with_clear.Implementation.I.clock = clocking
            ; pipeline_clear
            ; valid
            ; registers
            ; instruction
            ; predicted_successor = Signal.zero 32
            }
        }
    in
    let out = decode.output.instruction in
    { O.ready = decode.ready
    ; out_valid = out.valid
    ; out_rd = out.value.rd
    ; out_arg1 = out.value.argument_1
    ; out_arg2 = out.value.argument_2
    }
  ;;
end

module Decode_clear_harness =
  Cyclesim_harness.Make (Decode_clear_machine.I) (Decode_clear_machine.O)

module Execute_with_clear =
  Execute_with_pushback.Make (Example_hart) (Registers) (Decoded_instruction)
    (Transaction)

module Raw_decode = Decode.Make (Example_hart) (Registers) (Decoded_instruction)

module Execute_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { ready : 'a
      ; out_valid : 'a
      ; set_rd : 'a
      ; new_rd : 'a [@bits 32]
      ; error : 'a
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock; clear; pipeline_clear; next_ready; valid; instruction } : _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers = Registers.For_writeback.Of_signal.zero () in
    let decoded =
      Raw_decode.hierarchical
        scope
        { Raw_decode.I.clock = clocking
        ; pipeline_clear
        ; valid
        ; registers
        ; instruction
        ; predicted_successor = Signal.zero 32
        }
    in
    let execute =
      Execute_with_clear.hierarchical
        scope
        { Execute_with_clear.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Execute_with_clear.Implementation.I.clock = clocking
            ; pipeline_clear
            ; instruction = decoded.instruction
            }
        }
    in
    { O.ready = execute.ready
    ; out_valid = execute.output.instruction.valid
    ; set_rd = execute.output.transaction.set_rd
    ; new_rd = execute.output.transaction.new_rd
    ; error = execute.output.error
    }
  ;;
end

module Execute_clear_harness =
  Cyclesim_harness.Make (Execute_clear_machine.I) (Execute_clear_machine.O)

module Zmulk_hart = struct
  include Example_hart

  module Extensions = struct
    let zmul = true
    let zba = true
  end
end

module Zmul_registers = Hardcaml_risc_v_hart.Registers.Make (Zmulk_hart)

module Zmul_decoded_instruction =
  Hardcaml_risc_v_hart.Decoded_instruction.Make (Zmulk_hart) (Zmul_registers)

module Zmul_transaction =
  Hardcaml_risc_v_hart.Transaction.Make (Zmulk_hart) (Memory_controller.Memory_bus)

module Zmul_raw_decode =
  Decode.Make (Zmulk_hart) (Zmul_registers) (Zmul_decoded_instruction)

module Zmul_execute_with_clear =
  Execute_with_pushback.Make (Zmulk_hart) (Zmul_registers) (Zmul_decoded_instruction)
    (Zmul_transaction)

module Execute_mul_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      ; lhs : 'a [@bits 32]
      ; rhs : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { out_valid : 'a
      ; new_rd : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock; clear; pipeline_clear; next_ready; valid; instruction; lhs; rhs } :
          _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers =
      let zero = Zmul_registers.For_writeback.Of_signal.zero () in
      { zero with
        general =
          List.mapi zero.general ~f:(fun i v ->
            match i with
            | 0 -> lhs
            | 1 -> rhs
            | _ -> v)
      }
    in
    let decoded =
      Zmul_raw_decode.hierarchical
        scope
        { Zmul_raw_decode.I.clock = clocking
        ; pipeline_clear
        ; valid
        ; registers
        ; instruction
        ; predicted_successor = Signal.zero 32
        }
    in
    let execute =
      Zmul_execute_with_clear.hierarchical
        scope
        { Zmul_execute_with_clear.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Zmul_execute_with_clear.Implementation.I.clock = clocking
            ; pipeline_clear
            ; instruction = decoded.instruction
            }
        }
    in
    { O.out_valid = execute.output.instruction.valid
    ; new_rd = execute.output.transaction.new_rd
    }
  ;;
end

module Execute_mul_clear_harness =
  Cyclesim_harness.Make (Execute_mul_clear_machine.I) (Execute_mul_clear_machine.O)

module Memory_op_with_clear =
  Memory_op_with_pushback.Make (Example_hart) (Memory_controller.Memory_bus) (Registers)
    (Decoded_instruction)
    (Transaction)

module Memory_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      ; operand : 'a [@bits 32]
      ; read_ready : 'a
      ; read_response_valid : 'a
      ; read_response_data : 'a [@bits 32]
      ; write_ready : 'a
      ; write_response_valid : 'a
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { ready : 'a
      ; out_valid : 'a
      ; set_rd : 'a
      ; new_rd : 'a [@bits 32]
      ; read_valid : 'a
      ; read_address : 'a [@bits 8]
      ; write_valid : 'a
      ; write_address : 'a [@bits 8]
      ; write_data : 'a [@bits 32]
      ; wstrb : 'a [@bits 4]
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock
         ; clear
         ; pipeline_clear
         ; next_ready
         ; valid
         ; instruction
         ; operand
         ; read_ready
         ; read_response_valid
         ; read_response_data
         ; write_ready
         ; write_response_valid
         } :
          _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers =
      let zero = Registers.For_writeback.Of_signal.zero () in
      { zero with
        general = List.mapi zero.general ~f:(fun i v -> if i = 1 then operand else v)
      }
    in
    let decoded =
      Raw_decode.hierarchical
        scope
        { Raw_decode.I.clock = clocking
        ; pipeline_clear
        ; valid
        ; registers
        ; instruction
        ; predicted_successor = Signal.zero 32
        }
    in
    let read_bus : Signal.t Read_bus.Dest.t = { ready = read_ready } in
    let read_response : Signal.t Read_response.With_valid.t =
      { valid = read_response_valid; value = { read_data = read_response_data } }
    in
    let write_bus : Signal.t Write_bus.Dest.t = { ready = write_ready } in
    let write_response : Signal.t Write_response.With_valid.t =
      { valid = write_response_valid; value = { dummy = Signal.gnd } }
    in
    let dummy_transaction : Signal.t Transaction.t =
      { set_rd = Signal.gnd
      ; new_rd = Signal.zero 32
      ; new_pc = Signal.zero 32
      ; mispredict = Signal.gnd
      ; error = Signal.gnd
      }
    in
    let memory_op =
      Memory_op_with_clear.hierarchical
        scope
        { Memory_op_with_clear.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Memory_op_with_clear.Implementation.I.clock = clocking
            ; pipeline_clear
            ; instruction = decoded.instruction
            ; transaction = dummy_transaction
            ; error = Signal.gnd
            ; side_effect_allowed = Signal.vdd
            ; instret = Signal.gnd
            ; read_bus
            ; read_response
            ; write_bus
            ; write_response
            }
        }
    in
    { O.ready = memory_op.ready
    ; out_valid = memory_op.output.instruction.valid
    ; set_rd = memory_op.output.transaction.set_rd
    ; new_rd = memory_op.output.transaction.new_rd
    ; read_valid = memory_op.raw_output.read_bus.valid
    ; read_address = memory_op.raw_output.read_bus.data.address
    ; write_valid = memory_op.raw_output.write_bus.valid
    ; write_address = memory_op.raw_output.write_bus.data.address
    ; write_data = memory_op.raw_output.write_bus.data.write_data
    ; wstrb = memory_op.raw_output.write_bus.data.wstrb
    }
  ;;
end

module Memory_clear_harness =
  Cyclesim_harness.Make (Memory_clear_machine.I) (Memory_clear_machine.O)

module Fetch_with_clear =
  Fetch.Make (Example_hart) (Memory_controller.Memory_bus) (Registers)
    (Decoded_instruction)

module Fetch_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; committed_pc : 'a [@bits 32]
      ; rd : 'a
      ; request_ready : 'a
      ; response_valid : 'a
      ; response_data : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { request_valid : 'a
      ; request_address : 'a [@bits 8]
      ; instruction : 'a [@bits 32]
      ; pc : 'a [@bits 32]
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock
         ; clear
         ; pipeline_clear
         ; committed_pc
         ; rd
         ; request_ready
         ; response_valid
         ; response_data
         } :
          _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers =
      { (Registers.For_writeback.Of_signal.zero ()) with pc = committed_pc }
    in
    let read_bus : Signal.t Read_bus.Dest.t = { ready = request_ready } in
    let read_response : Signal.t Read_response.With_valid.t =
      { valid = response_valid; value = { read_data = response_data } }
    in
    let fetch =
      Fetch_with_clear.hierarchical
        scope
        { Fetch_with_clear.I.clock = clocking
        ; pipeline_clear
        ; registers
        ; memory_capacity = Signal.of_unsigned_int ~width:32 1024
        ; rd
        ; read_bus
        ; read_response
        }
    in
    { O.request_valid = fetch.read_bus.valid
    ; request_address = fetch.read_bus.data.address
    ; instruction = fetch.instruction
    ; pc = fetch.pc
    ; empty = fetch.empty
    }
  ;;
end

module Fetch_clear_harness =
  Cyclesim_harness.Make (Fetch_clear_machine.I) (Fetch_clear_machine.O)

let expect_int ~name actual expected =
  if actual <> expected then raise_s [%message name (actual : int) (expected : int)]
;;

let expect_true ~name condition = if not condition then raise_s [%message name]

module Write_back_with_clear =
  Write_back_with_pushback.Make (Example_hart) (Memory_controller.Memory_bus) (Registers)
    (Decoded_instruction)
    (Transaction)

module Write_back_clear_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      ; new_rd : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { out_valid : 'a
      ; x1 : 'a [@bits 32]
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock; clear; pipeline_clear; next_ready; valid; instruction; new_rd } :
          _ I.t)
    =
    let clocking : Signal.t Clocking.t = { clock; clear } in
    let registers = Registers.For_writeback.Of_signal.zero () in
    let decoded =
      Raw_decode.hierarchical
        scope
        { Raw_decode.I.clock = clocking
        ; pipeline_clear
        ; valid
        ; registers
        ; instruction
        ; predicted_successor = Signal.zero 32
        }
    in
    let zero_transaction : Signal.t Transaction.t =
      { set_rd = Signal.gnd
      ; new_rd = Signal.zero 32
      ; new_pc = Signal.zero 32
      ; mispredict = Signal.gnd
      ; error = Signal.gnd
      }
    in
    let transaction : Signal.t Transaction.t =
      { zero_transaction with set_rd = Signal.vdd; new_rd }
    in
    let ecall_transaction : Signal.t Transaction.With_valid.t =
      { valid = Signal.gnd; value = zero_transaction }
    in
    let write_back =
      Write_back_with_clear.hierarchical
        scope
        { Write_back_with_clear.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Write_back_with_clear.Implementation.I.clock = clocking
            ; pipeline_clear
            ; registers
            ; instruction = decoded.instruction
            ; transaction
            ; error = Signal.gnd
            ; ecall_transaction
            }
        }
    in
    { O.out_valid = write_back.output.valid
    ; x1 = List.nth_exn write_back.output.registers.value.general 0
    }
  ;;
end

module Write_back_clear_harness =
  Cyclesim_harness.Make (Write_back_clear_machine.I) (Write_back_clear_machine.O)

let mul rd rs1 rs2 = r_type ~op:0x33 ~rd ~funct3:0 ~rs1 ~rs2 ~funct7:1
let csrrs rd csr = i_type ~op:0x73 ~rd ~funct3:2 ~rs1:0 ~imm:csr
let lw rd rs1 imm = i_type ~op:0x03 ~rd ~funct3:2 ~rs1 ~imm
let sw rs1 rs2 imm = s_type ~op:0x23 ~funct3:2 ~rs1 ~rs2 ~imm

let%expect_test "decode wrapped recovers from pipeline_clear on valid" =
  Decode_clear_harness.run
    ~trace:`All_named
    ~create:Decode_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       (* pipeline_clear on the start cycle of a valid decode. *)
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 1 0 5);
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded decode not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue a second request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 2 0 7);
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       expect_true ~name:"second decode valid" (Bits.to_bool !(outputs.out_valid));
       expect_int ~name:"rd" (int outputs.out_rd) 2;
       expect_int ~name:"arg1" (int outputs.out_arg1) 0;
       expect_int ~name:"arg2" (int outputs.out_arg2) 7);
  [%expect {| |}]
;;

let%expect_test "execute wrapped recovers from pipeline_clear on valid" =
  Execute_clear_harness.run
    ~trace:`All_named
    ~create:Execute_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 1 0 5);
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded execute not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue a second request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 2 0 7);
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       expect_true ~name:"second execute valid" (Bits.to_bool !(outputs.out_valid));
       expect_true ~name:"execute set_rd" (Bits.to_bool !(outputs.set_rd));
       expect_int ~name:"execute new_rd" (int outputs.new_rd) 7;
       expect_true ~name:"execute no error" (not (Bits.to_bool !(outputs.error))));
  [%expect {| |}]
;;

let%expect_test "multiply wrapped execute recovers from pipeline_clear on valid" =
  Execute_mul_clear_harness.run
    ~trace:`All_named
    ~create:Execute_mul_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       inputs.lhs := zero 32;
       inputs.rhs := zero 32;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       (* Abort a multiply with pipeline_clear on its start cycle. *)
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (mul 3 1 2);
       inputs.lhs := of_unsigned_int ~width:32 100;
       inputs.rhs := of_unsigned_int ~width:32 200;
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded multiply not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue the next multiply request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (mul 3 1 2);
       inputs.lhs := of_unsigned_int ~width:32 12;
       inputs.rhs := of_unsigned_int ~width:32 1;
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       let rec wait n =
         if Bits.to_bool !(outputs.out_valid)
         then ()
         else if n = 0
         then raise_s [%message "multiply timed out"]
         else (
           Cyclesim.cycle sim;
           wait (n - 1))
       in
       wait 20;
       expect_int ~name:"multiply result" (int outputs.new_rd) 12);
  [%expect {| |}]
;;

let%expect_test "wrapped memory stage CSR recovers from pipeline_clear on valid" =
  Memory_clear_harness.run
    ~trace:`All_named
    ~create:Memory_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       inputs.operand := zero 32;
       inputs.read_ready := gnd;
       inputs.read_response_valid := gnd;
       inputs.read_response_data := zero 32;
       inputs.write_ready := gnd;
       inputs.write_response_valid := gnd;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       Cyclesim.cycle ~n:100 sim;
       let read_time ~pipeline_clear =
         inputs.valid := vdd;
         inputs.instruction := of_unsigned_int ~width:32 (csrrs 1 0xC01);
         inputs.pipeline_clear := if pipeline_clear then vdd else gnd;
         Cyclesim.cycle sim;
         inputs.valid := gnd;
         inputs.instruction := zero 32;
         inputs.pipeline_clear := gnd;
         if pipeline_clear
         then (
           Cyclesim.cycle ~n:2 sim;
           expect_true
             ~name:"cleared CSR read not valid"
             (not (Bits.to_bool !(outputs.out_valid)));
           None)
         else (
           let rec wait n =
             if Bits.to_bool !(outputs.out_valid)
             then Some (int outputs.new_rd)
             else if n = 0
             then raise_s [%message "CSR read timed out"]
             else (
               Cyclesim.cycle sim;
               wait (n - 1))
           in
           let result = wait 10 in
           Cyclesim.cycle sim;
           result)
       in
       let time1 = read_time ~pipeline_clear:false |> Option.value_exn ~here:[%here] in
       expect_true ~name:"time advanced" (time1 > 0);
       let _ = read_time ~pipeline_clear:true in
       let time2 = read_time ~pipeline_clear:false |> Option.value_exn ~here:[%here] in
       if time2 <= time1
       then
         raise_s
           [%message "time counter reset by pipeline clear" (time1 : int) (time2 : int)]);
  [%expect {| |}]
;;

let%expect_test "wrapped memory stage load recovers from pipeline_clear on valid" =
  Memory_clear_harness.run
    ~trace:`All_named
    ~create:Memory_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       inputs.operand := zero 32;
       inputs.read_ready := vdd;
       inputs.read_response_valid := gnd;
       inputs.read_response_data := zero 32;
       inputs.write_ready := gnd;
       inputs.write_response_valid := gnd;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       (* pipeline_clear on the start cycle of a load. *)
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (lw 1 0 4);
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded load not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue a second load request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (lw 1 0 4);
       inputs.read_ready := gnd;
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       expect_true ~name:"load request valid" (Bits.to_bool !(outputs.read_valid));
       expect_int ~name:"load request address" (int outputs.read_address) 1;
       inputs.read_ready := vdd;
       Cyclesim.cycle sim;
       inputs.read_response_valid := vdd;
       inputs.read_response_data := of_unsigned_int ~width:32 0x12345678;
       Cyclesim.cycle sim;
       inputs.read_response_valid := gnd;
       expect_true ~name:"load result valid" (Bits.to_bool !(outputs.out_valid));
       expect_true ~name:"load set_rd" (Bits.to_bool !(outputs.set_rd));
       expect_int ~name:"load value" (int outputs.new_rd) 0x12345678);
  [%expect {| |}]
;;

let%expect_test "wrapped memory stage store recovers from pipeline_clear on valid" =
  Memory_clear_harness.run
    ~trace:`All_named
    ~create:Memory_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       inputs.operand := zero 32;
       inputs.read_ready := gnd;
       inputs.read_response_valid := gnd;
       inputs.read_response_data := zero 32;
       inputs.write_ready := vdd;
       inputs.write_response_valid := gnd;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       (* pipeline_clear on the start cycle of a store. *)
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (sw 0 2 8);
       inputs.operand := of_unsigned_int ~width:32 0xDEADBEEF;
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded store not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue a second store request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (sw 0 2 8);
       inputs.operand := of_unsigned_int ~width:32 0xCAFEBABE;
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       expect_true ~name:"store request valid" (Bits.to_bool !(outputs.write_valid));
       expect_int ~name:"store address" (int outputs.write_address) 2;
       expect_int ~name:"store data" (int outputs.write_data) 0xCAFEBABE;
       expect_int ~name:"store wstrb" (int outputs.wstrb) 0xF;
       Cyclesim.cycle sim;
       inputs.write_response_valid := vdd;
       Cyclesim.cycle sim;
       inputs.write_response_valid := gnd;
       expect_true ~name:"store result valid" (Bits.to_bool !(outputs.out_valid)));
  [%expect {| |}]
;;

let%expect_test "write back wrapped recovers from pipeline_clear on valid" =
  Write_back_clear_harness.run
    ~trace:`All_named
    ~create:Write_back_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := gnd;
       inputs.next_ready := vdd;
       inputs.valid := gnd;
       inputs.instruction := zero 32;
       inputs.new_rd := zero 32;
       Cyclesim.cycle ~n:2 sim;
       inputs.clear := gnd;
       (* pipeline_clear on the start cycle of a valid write back. *)
       inputs.pipeline_clear := vdd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 1 0 0);
       inputs.new_rd := of_unsigned_int ~width:32 7;
       Cyclesim.cycle sim;
       expect_true
         ~name:"discarded write back not valid"
         (not (Bits.to_bool !(outputs.out_valid)));
       (* Immediately issue a second request. *)
       inputs.pipeline_clear := gnd;
       inputs.valid := vdd;
       inputs.instruction := of_unsigned_int ~width:32 (addi 1 0 0);
       inputs.new_rd := of_unsigned_int ~width:32 42;
       Cyclesim.cycle sim;
       inputs.valid := gnd;
       expect_true ~name:"second write back valid" (Bits.to_bool !(outputs.out_valid));
       expect_int ~name:"write back x1" (int outputs.x1) 42);
  [%expect {| |}]
;;

let%expect_test "fetch recovers from pipeline_clear on valid response" =
  Fetch_clear_harness.run
    ~trace:`All_named
    ~create:Fetch_clear_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs sim ->
       inputs.clear := vdd;
       inputs.pipeline_clear := vdd;
       inputs.committed_pc := of_unsigned_int ~width:32 8;
       inputs.rd := gnd;
       inputs.request_ready := gnd;
       inputs.response_valid := gnd;
       inputs.response_data := zero 32;
       Cyclesim.cycle ~n:3 sim;
       inputs.clear := gnd;
       inputs.pipeline_clear := gnd;
       (* Settle and expect a fetch from committed PC 8 (word address 2). *)
       Cyclesim.cycle sim;
       expect_true ~name:"initial fetch valid" (Bits.to_bool !(outputs.request_valid));
       expect_int ~name:"initial fetch address" (int outputs.request_address) 2;
       inputs.request_ready := vdd;
       Cyclesim.cycle sim;
       inputs.request_ready := gnd;
       (* pipeline_clear on the same cycle as a valid fetch response. *)
       inputs.response_valid := vdd;
       inputs.response_data := of_unsigned_int ~width:32 0x11111111;
       inputs.pipeline_clear := vdd;
       Cyclesim.cycle sim;
       inputs.response_valid := gnd;
       inputs.pipeline_clear := gnd;
       expect_true ~name:"stale response discarded" (Bits.to_bool !(outputs.empty));
       (* Fetch must restart from committed PC 8. *)
       Cyclesim.cycle sim;
       expect_true ~name:"restart fetch valid" (Bits.to_bool !(outputs.request_valid));
       expect_int ~name:"restart fetch address" (int outputs.request_address) 2;
       inputs.request_ready := vdd;
       Cyclesim.cycle sim;
       inputs.request_ready := gnd;
       inputs.response_valid := vdd;
       inputs.response_data := of_unsigned_int ~width:32 0xDEADBEEF;
       Cyclesim.cycle sim;
       inputs.response_valid := gnd;
       expect_true ~name:"new response valid" (not (Bits.to_bool !(outputs.empty)));
       expect_int ~name:"fetched pc" (int outputs.pc) 8;
       expect_int ~name:"fetched instruction" (int outputs.instruction) 0xDEADBEEF);
  [%expect {| |}]
;;

(* P (write x1) commits and leaves WriteBack while L stalls in Memory and X is
   still held in Decode with the old x1 value. P's forwarded result must be
   retained until X reaches Execute; otherwise x4 becomes 1 instead of 6. *)
let%expect_test "load stall retains forwarded result for held decode" =
  Harness.run
    ~trace:`All_named
    ~create:Test_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs:_ sim ->
       write_program sim [ addi 1 0 5; lw 2 0 0; addi 3 0 0; addi 4 1 1; sentinel ];
       inputs.clear := vdd;
       Cyclesim.cycle ~n:10 sim;
       inputs.clear := gnd;
       run_until_pc sim ~pc:16;
       let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
       check_pc ~registers:outputs.registers ~expected:16;
       check_register ~registers:outputs.registers ~index:1 ~expected:5;
       check_register ~registers:outputs.registers ~index:4 ~expected:6);
  [%expect {| |}]
;;

let%expect_test "taken branch squashes speculative store" =
  Harness.run
    ~trace:`All_named
    ~create:Test_machine.create
    ~waves_config:(Waves_config.to_home_subdirectory_when false)
    (fun ~inputs ~outputs:_ sim ->
      write_program
        sim
        [ addi 1 0 0x55
        ; addi 2 0 0x100
        ; beq 0 0 8
        ; s_type ~op:0x23 ~funct3:2 ~rs1:2 ~rs2:1 ~imm:0
        ; s_type ~op:0x23 ~funct3:2 ~rs1:2 ~rs2:1 ~imm:4
        ; sentinel
        ];
      let ram = Cyclesim.lookup_mem_by_name sim "main_memory_bram" |> Option.value_exn in
      Cyclesim.Memory.of_int ram ~address:0x100 0;
      Cyclesim.Memory.of_int ram ~address:0x104 0;
      inputs.clear := vdd;
      Cyclesim.cycle ~n:10 sim;
      inputs.clear := gnd;
      run_until_pc sim ~pc:20;
      Cyclesim.cycle ~n:20 sim;
      let speculative_word = Cyclesim.Memory.to_int ram ~address:0x100 in
      if speculative_word <> 0
      then
        raise_s
          [%message
            "speculative store wrote memory" (speculative_word : int)];
      let target_word = Cyclesim.Memory.to_int ram ~address:0x104 in
      if target_word <> 0x55
      then raise_s [%message "target store did not write memory" (target_word : int)];
      let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
      check_register ~registers:outputs.registers ~index:1 ~expected:0x55;
      check_register ~registers:outputs.registers ~index:2 ~expected:0x100);
  [%expect {| |}]
;;

let%expect_test "direct JAL is resolved in fetch" =
  run_program
    ~name:"jal"
    ~insns:
      [ j_type ~op:0x6f ~rd:1 ~imm:8
      ; addi 2 0 99
      ; addi 2 0 7
      ; sentinel
      ]
    ~expected_pc:12
    ~expected_registers:[ 1, 4; 2, 7; 31, 0 ]
    ~expected_clears:0
    ~expected_stalls:0;
  [%expect
    {| jal: clocks=8 retires=2 retires_per_clock=0.250 pipeline_clears=0 decode_stalls=0 pc=12 |}]
;;

let%expect_test "JALR mispredict recovers to forwarded target" =
  run_program
    ~name:"jalr"
    ~insns:
      [ addi 1 0 24
      ; i_type ~op:0x67 ~rd:2 ~funct3:0 ~rs1:1 ~imm:0
      ; addi 3 0 99
      ; nop
      ; nop
      ; nop
      ; addi 3 0 7
      ; sentinel
      ]
    ~expected_pc:28
    ~expected_registers:[ 1, 24; 2, 8; 3, 7; 31, 0 ]
    ~expected_clears:1
    ~expected_stalls:0;
  [%expect
    {| jalr: clocks=15 retires=3 retires_per_clock=0.200 pipeline_clears=1 decode_stalls=0 pc=28 |}]
;;

let%expect_test "JALR correct prediction avoids pipeline clear" =
  run_program
    ~name:"jalr_correct"
    ~insns:
      [ i_type ~op:0x67 ~rd:2 ~funct3:0 ~rs1:0 ~imm:24
      ; addi 3 0 99
      ; nop
      ; nop
      ; nop
      ; nop
      ; nop
      ; addi 3 0 7
      ; sentinel
      ]
    ~expected_pc:32
    ~expected_registers:[ 2, 4; 3, 7; 31, 0 ]
    ~expected_clears:0
    ~expected_stalls:0;
  [%expect
    {| jalr_correct: clocks=9 retires=3 retires_per_clock=0.333 pipeline_clears=0 decode_stalls=0 pc=32 |}]
;;


let%expect_test "JALR out-of-range stale prediction recovers" =
  let nops = List.init 22 ~f:(fun _ -> nop) in
  run_program
    ~name:"jalr_out_of_range"
    ~insns:
      ([ addi 1 0 100
       ; i_type ~op:0x67 ~rd:2 ~funct3:0 ~rs1:1 ~imm:(-4)
       ]
       @ nops
       @ [ addi 3 0 7; addi 4 0 9; j_type ~op:0x6f ~rd:0 ~imm:0 ])
    ~expected_pc:104
    ~expected_registers:[ 1, 100; 2, 8; 3, 7; 4, 9 ]
    ~expected_clears:1
    ~expected_stalls:0;
  [%expect
    {| jalr_out_of_range: clocks=16 retires=4 retires_per_clock=0.250 pipeline_clears=1 decode_stalls=0 pc=104 |}]
;;
