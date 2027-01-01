open! Core
open Hardcaml
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits
module Registers = Registers.Make (Example_hart)
module Decoded_instruction = Decoded_instruction.Make (Example_hart) (Registers)

module Forward_rewrite =
  Forward_rewrite.Make (Example_hart) (Registers) (Decoded_instruction)

module Raw_decode = Decode.Make (Example_hart) (Registers) (Decoded_instruction)

module Test_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
      ; forward_valid : 'a
      ; forward_index : 'a [@bits 5]
      ; forward_register : 'a [@bits 32]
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
        ({ I.clock
         ; clear
         ; pipeline_clear
         ; next_ready
         ; valid
         ; instruction
         ; forward_valid
         ; forward_index
         ; forward_register
         } :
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
    let execute_forward
      : Signal.t Forward_rewrite.Forward_tracker.Active_forward.With_valid.t
      =
      { valid = forward_valid
      ; value =
          { register = forward_register
          ; index = forward_index
          ; set_rd = forward_valid
          ; advance = forward_valid
          }
      }
    in
    let inactive_forward
      : Signal.t Forward_rewrite.Forward_tracker.Active_forward.With_valid.t
      =
      { valid = Signal.gnd
      ; value =
          { register = Signal.zero 32
          ; index = Signal.zero 5
          ; set_rd = Signal.gnd
          ; advance = Signal.gnd
          }
      }
    in
    let forward_rewrite =
      Forward_rewrite.hierarchical
        scope
        { Forward_rewrite.I.clock = clocking
        ; pipeline_clear
        ; active_forwards = [ execute_forward; inactive_forward ]
        ; next_ready
        ; instruction = decoded.instruction
        }
    in
    { O.ready = forward_rewrite.ready
    ; out_valid = forward_rewrite.instruction.valid
    ; out_rd = forward_rewrite.instruction.value.rd
    ; out_arg1 = forward_rewrite.instruction.value.argument_1
    ; out_arg2 = forward_rewrite.instruction.value.argument_2
    }
  ;;
end

module Harness = Cyclesim_harness.Make (Test_machine.I) (Test_machine.O)

let i_type ~op ~rd ~funct3 ~rs1 ~imm =
  ((imm land 0xfff) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((rd land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

let addi rd rs1 imm = i_type ~op:0x13 ~rd ~funct3:0 ~rs1 ~imm
let int signal = Bits.to_int_trunc !signal
let bool signal = Bits.to_bool !signal

let set_inputs
      sim
      ~clear
      ~pipeline_clear
      ~next_ready
      ~valid
      ~instruction
      ~forward_valid
      ~forward_index
      ~forward_register
  =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  inputs.clear := of_bool clear;
  inputs.pipeline_clear := of_bool pipeline_clear;
  inputs.next_ready := of_bool next_ready;
  inputs.valid := of_bool valid;
  inputs.instruction := of_unsigned_int ~width:32 instruction;
  inputs.forward_valid := of_bool forward_valid;
  inputs.forward_index := of_unsigned_int ~width:5 forward_index;
  inputs.forward_register := of_unsigned_int ~width:32 forward_register
;;

let expect_int ~name actual expected =
  if actual <> expected then raise_s [%message name (actual : int) (expected : int)]
;;

let expect_bool ~name actual expected =
  if not (Bool.equal actual expected)
  then failwithf "%s: actual=%b expected=%b" name actual expected ()
;;

let%expect_test "forward rewrite registers and forwards operands" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    set_inputs
      sim
      ~clear:true
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:false
      ~instruction:0
      ~forward_valid:false
      ~forward_index:0
      ~forward_register:0;
    Cyclesim.cycle sim;
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(addi 3 1 0)
      ~forward_valid:true
      ~forward_index:1
      ~forward_register:5;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    (* The rewrite stage has one cycle of latency. *)
    expect_bool ~name:"not yet valid" (bool outputs.out_valid) false;
    expect_bool ~name:"ready" (bool outputs.ready) true;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"valid after one cycle" (bool outputs.out_valid) true;
    expect_int ~name:"rd" (int outputs.out_rd) 3;
    expect_int ~name:"forwarded argument" (int outputs.out_arg1) 5;
    (* Backpressure holds both the valid bit and datapath. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:false
      ~valid:true
      ~instruction:(addi 4 2 0)
      ~forward_valid:true
      ~forward_index:2
      ~forward_register:9;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"not ready while held" (bool outputs.ready) false;
    expect_bool ~name:"still valid while held" (bool outputs.out_valid) true;
    expect_int ~name:"held rd" (int outputs.out_rd) 3;
    expect_int ~name:"held argument" (int outputs.out_arg1) 5;
    (* Releasing ready accepts the new instruction. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(addi 4 2 0)
      ~forward_valid:true
      ~forward_index:2
      ~forward_register:9;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"new valid" (bool outputs.out_valid) true;
    expect_int ~name:"new rd" (int outputs.out_rd) 4;
    expect_int ~name:"new forwarded argument" (int outputs.out_arg1) 9;
    (* Pipeline clear removes a held instruction. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:true
      ~next_ready:true
      ~valid:false
      ~instruction:0
      ~forward_valid:false
      ~forward_index:0
      ~forward_register:0;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"cleared valid" (bool outputs.out_valid) false);
  [%expect {| |}]
;;
