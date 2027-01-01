(** Direct tests for the combined Execute-or-Memory stage. *)
open! Core
open Hardcaml
open Hardcaml_test_harness
open Hardcaml_risc_v_hart
open! Bits

module Memory_controller = Test_memory_controller
open Memory_controller.Memory_bus

module Registers = Registers.Make (Example_hart)
module Decoded_instruction = Decoded_instruction.Make (Example_hart) (Registers)
module Transaction = Transaction.Make (Example_hart) (Memory_controller.Memory_bus)

module Raw_decode = Decode.Make (Example_hart) (Registers) (Decoded_instruction)

module Stage =
  Execute_or_memory_with_pushback.Make
    (Example_hart)
    (Memory_controller.Memory_bus)
    (Registers)
    (Decoded_instruction)
    (Transaction)

module Test_machine = struct
  module I = struct
    type 'a t =
      { clock : 'a
      ; clear : 'a
      ; pipeline_clear : 'a
      ; next_ready : 'a
      ; valid : 'a
      ; instruction : 'a [@bits 32]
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
      ; new_pc : 'a [@bits 32]
      ; mispredict : 'a
      ; error : 'a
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
         ; read_ready
         ; read_response_valid
         ; read_response_data
         ; write_ready
         ; write_response_valid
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
        ; predicted_successor = Signal.of_unsigned_int ~width:32 4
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
    let stage =
      Stage.hierarchical
        scope
        { Stage.I.clock = clocking
        ; pipeline_clear
        ; next_ready
        ; input =
            { Stage.Implementation.I.clock = clocking
            ; pipeline_clear
            ; instruction = decoded.instruction
            ; instret = Signal.gnd
            ; read_bus
            ; read_response
            ; write_bus
            ; write_response
            }
        }
    in
    let output = stage.output in
    let raw_output = stage.raw_output in
    { O.ready = stage.ready
    ; out_valid = Stage.output_valid output
    ; set_rd = output.transaction.set_rd
    ; new_rd = output.transaction.new_rd
    ; new_pc = output.transaction.new_pc
    ; mispredict = output.transaction.mispredict
    ; error = output.error
    ; read_valid = raw_output.read_bus.valid
    ; read_address = raw_output.read_bus.data.address
    ; write_valid = raw_output.write_bus.valid
    ; write_address = raw_output.write_bus.data.address
    ; write_data = raw_output.write_bus.data.write_data
    ; wstrb = raw_output.write_bus.data.wstrb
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

let s_type ~op ~funct3 ~rs1 ~rs2 ~imm =
  (((imm lsr 5) land 0x7f) lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor ((funct3 land 0x7) lsl 12)
  lor ((imm land 0x1f) lsl 7)
  lor (op land 0x7f)
;;

let addi rd rs1 imm = i_type ~op:0x13 ~rd ~funct3:0 ~rs1 ~imm
let beq rs1 rs2 imm =
  ((((imm lsr 12) land 0x1) lsl 31)
  lor (((imm lsr 5) land 0x3f) lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor (((imm lsr 1) land 0xf) lsl 8)
  lor (((imm lsr 11) land 0x1) lsl 7)
  lor 0x63)
;;
let sw rs2 rs1 imm = s_type ~op:0x23 ~funct3:2 ~rs1 ~rs2 ~imm

let bool signal = Bits.to_bool !signal
let int signal = Bits.to_int_trunc !signal

let set_inputs
      sim
      ~clear
      ~pipeline_clear
      ~next_ready
      ~valid
      ~instruction
      ~read_ready
      ~read_response_valid
      ~read_response_data
      ~write_ready
      ~write_response_valid
  =
  let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
  inputs.clear := of_bool clear;
  inputs.pipeline_clear := of_bool pipeline_clear;
  inputs.next_ready := of_bool next_ready;
  inputs.valid := of_bool valid;
  inputs.instruction := of_unsigned_int ~width:32 instruction;
  inputs.read_ready := of_bool read_ready;
  inputs.read_response_valid := of_bool read_response_valid;
  inputs.read_response_data := of_unsigned_int ~width:32 read_response_data;
  inputs.write_ready := of_bool write_ready;
  inputs.write_response_valid := of_bool write_response_valid
;;

let idle_inputs sim =
  set_inputs
    sim
    ~clear:false
    ~pipeline_clear:false
    ~next_ready:true
    ~valid:false
    ~instruction:0
    ~read_ready:true
    ~read_response_valid:false
    ~read_response_data:0
    ~write_ready:true
    ~write_response_valid:false
;;

let clear_stage sim =
  set_inputs
    sim
    ~clear:true
    ~pipeline_clear:false
    ~next_ready:true
    ~valid:false
    ~instruction:0
    ~read_ready:true
    ~read_response_valid:false
    ~read_response_data:0
    ~write_ready:true
    ~write_response_valid:false;
  Cyclesim.cycle sim;
  idle_inputs sim
;;

let expect_bool ~name actual expected =
  if not (Bool.equal actual expected)
  then failwithf "%s: actual=%b expected=%b" name actual expected ()
;;

let expect_int ~name actual expected =
  if actual <> expected then raise_s [%message name (actual : int) (expected : int)]
;;

let%expect_test "execute path produces an ALU result" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    clear_stage sim;
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(addi 1 0 5)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"alu valid" (bool outputs.out_valid) true;
    expect_bool ~name:"alu set_rd" (bool outputs.set_rd) true;
    expect_int ~name:"alu rd value" (int outputs.new_rd) 5;
    expect_int ~name:"alu next pc" (int outputs.new_pc) 4;
    expect_bool ~name:"alu branch" (bool outputs.mispredict) false;
    expect_bool ~name:"alu no write" (bool outputs.write_valid) false);
  [%expect {| |}]
;;

(* A taken branch at the stage output can advance into WriteBack on the same
   cycle that a younger store enters the stage. The younger store must not
   perform its memory side effect. *)
let%expect_test "taken branch blocks younger store side effects" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    clear_stage sim;
    (* Accept the taken branch. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(beq 0 0 8)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"branch valid" (bool outputs.out_valid) true;
    expect_bool ~name:"branch taken" (bool outputs.mispredict) true;
    expect_int ~name:"branch target" (int outputs.new_pc) 8;
    (* While the branch is at the output, present a speculative store. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(sw 0 0 0)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"speculative store suppressed" (bool outputs.write_valid) false;
    (* The real pipeline flushes the stage when the branch commits. *)
    idle_inputs sim;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    inputs.pipeline_clear := vdd;
    Cyclesim.cycle sim;
    idle_inputs sim;
    (* A store at the branch target is allowed to proceed. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(sw 0 0 4)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"target store writes" (bool outputs.write_valid) true;
    expect_int ~name:"target store address" (int outputs.write_address) 1;
    expect_int ~name:"target store wstrb" (int outputs.wstrb) 0b1111;
    idle_inputs sim;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"target write deasserted" (bool outputs.write_valid) false;
    let inputs : _ Test_machine.I.t = Cyclesim.inputs sim in
    inputs.write_response_valid := vdd;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"store completes" (bool outputs.out_valid) true;
    expect_bool ~name:"store clears no rd" (bool outputs.set_rd) false);
  [%expect {| |}]
;;

let bne rs1 rs2 imm =
  ((((imm lsr 12) land 0x1) lsl 31)
  lor (((imm lsr 5) land 0x3f) lsl 25)
  lor ((rs2 land 0x1f) lsl 20)
  lor ((rs1 land 0x1f) lsl 15)
  lor (1 lsl 12)
  lor (((imm lsr 1) land 0xf) lsl 8)
  lor (((imm lsr 11) land 0x1) lsl 7)
  lor 0x63)
;;

let%expect_test "not-taken branch allows younger store side effects" =
  Harness.run ~create:Test_machine.create (fun ~inputs:_ ~outputs:_ sim ->
    clear_stage sim;
    (* x0 == x0, so bne is not taken and the fall-through store is valid. *)
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(bne 0 0 8)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"branch valid" (bool outputs.out_valid) true;
    expect_bool ~name:"branch not taken" (bool outputs.mispredict) false;
    set_inputs
      sim
      ~clear:false
      ~pipeline_clear:false
      ~next_ready:true
      ~valid:true
      ~instruction:(sw 0 0 4)
      ~read_ready:true
      ~read_response_valid:false
      ~read_response_data:0
      ~write_ready:true
      ~write_response_valid:false;
    Cyclesim.cycle sim;
    let outputs : _ Test_machine.O.t = Cyclesim.outputs sim in
    expect_bool ~name:"fallthrough store writes" (bool outputs.write_valid) true;
    expect_int ~name:"fallthrough store address" (int outputs.write_address) 1);
  [%expect {| |}]
;;
