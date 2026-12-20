open! Core
open Hardcaml
open Hardcaml_memory_controller
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) =
struct
  module Execute =
    Execute_with_pushback.Make (Hart_config) (Registers) (Decoded_instruction)
      (Transaction)

  module Memory_op =
    Memory_op_with_pushback.Make (Hart_config) (Memory) (Registers) (Decoded_instruction)
      (Transaction)

  module Write_back =
    Write_back.Make (Hart_config) (Memory) (Registers) (Decoded_instruction) (Transaction)

  module Fetch = Fetch.Make (Hart_config) (Memory) (Registers)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; valid : 'a
            [@rtlprefix "input_"]
            (* Retained for interface compatibility. Fetch is now free running and
           no longer needs a valid pulse to step it. *)
      ; registers : 'a Registers.For_writeback.t [@rtlprefix "input_"]
      ; ecall_transaction : 'a Transaction.With_valid.t
      ; instret : 'a
      ; read_instruction : 'a Memory.Read_bus.Dest.t
      ; read_instruction_response : 'a Memory.Read_response.With_valid.t
      ; read_data : 'a Memory.Read_bus.Dest.t
      ; read_data_response : 'a Memory.Read_response.With_valid.t
      ; write_data : 'a Memory.Write_bus.Dest.t
      ; write_data_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { valid : 'a
      ; registers : 'a Registers.For_writeback.t
      ; is_ecall : 'a
      ; fault : 'a
      ; read_instruction : 'a Memory.Read_bus.Source.t
      ; read_data : 'a Memory.Read_bus.Source.t
      ; write_data : 'a Memory.Write_bus.Source.t
      ; retires : 'a
            [@bits 32] (* Number of instructions committed since the last clear. *)
      ; clocks : 'a [@bits 32] (* Number of clock cycles since the last clear. *)
      ; pipeline_clears : 'a
            [@bits 32] (* Number of PC-mispredict pipeline clears since the last clear. *)
      ; decode_stalls : 'a [@bits 32]
        (* Number of cycles decode was held by a register RAW hazard. *)
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module Statistics = struct
    module I = struct
      type 'a t =
        { clock : 'a Clocking.t
        ; retire : 'a
        ; pipeline_clear : 'a
        ; decode_stall : 'a
        }
      [@@deriving hardcaml ~rtlmangle:"$"]
    end

    module O = struct
      type 'a t =
        { retires : 'a [@bits 32]
        ; clocks : 'a [@bits 32]
        ; pipeline_clears : 'a [@bits 32]
        ; decode_stalls : 'a [@bits 32]
        }
      [@@deriving hardcaml ~rtlmangle:"$"]
    end

    let create _scope (i : _ I.t) =
      let reg_spec = Clocking.to_spec i.clock in
      let counter enable =
        reg_fb ~width:32 ~clear_to:(zero 32) ~enable reg_spec ~f:(fun t -> t +:. 1)
      in
      { O.retires = counter i.retire
      ; clocks = counter vdd
      ; pipeline_clears = counter i.pipeline_clear
      ; decode_stalls = counter i.decode_stall
      }
    ;;

    let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
      let module H = Hierarchy.In_scope (I) (O) in
      H.hierarchical ~scope ~name:"statistics" create input
    ;;
  end

  let create scope (i : _ I.t) =
    let register_width = Register_width.bits Hart_config.register_width in
    (* Control feedback from write back to fetch and the stages. No separate
       flush signal is needed: write back reports PC mispredictions. *)
    let%hw mispredict = wire 1 in
    let%hw redirect_pc = wire register_width in
    let%hw pipeline_clear = i.clock.clear |: mispredict in
    (* The stage payload registers are deliberately unreset to avoid routing
       clear to every data bit.  Mask the architectural register feedback to
       zero after an external clear until the first instruction commits so the
       register file still restarts from the cleared state. *)
    let%hw reset_view = wire 1 in
    let zero_registers = Registers.For_writeback.Of_signal.zero () in
    let registers_for_pipeline =
      Registers.For_writeback.Of_signal.mux2 reset_view zero_registers i.registers
    in
    (* ------------------------------------------------------------------
       Free running fetch with a +4 predicted PC and an instruction FIFO.
       ------------------------------------------------------------------ *)
    let%hw fifo_rd = wire 1 in
    let fetch =
      Fetch.hierarchical
        scope
        { Fetch.I.clock = i.clock
        ; clear = pipeline_clear
        ; redirect_pc
        ; rd = fifo_rd
        ; read_bus = i.read_instruction
        ; read_response = i.read_instruction_response
        }
    in
    let read_instruction = fetch.read_bus in
    let%hw queue_empty = fetch.empty in
    (* ------------------------------------------------------------------
       Decode. The queue head is decoded combinationally from the committed
       register file and enters EX when EX is ready and no older in-flight
       instruction writes one of its source registers.
       ------------------------------------------------------------------ *)
    let%hw head_pc = fetch.pc in
    let%hw head_instruction = fetch.instruction in
    let decoded_head =
      Decoded_instruction.of_instruction
        head_instruction
        (Registers.For_writeback.to_registers { registers_for_pipeline with pc = head_pc })
        scope
    in
    let writes_rd (instr : _ Decoded_instruction.t) =
      let op = instr.opcode in
      Decoded_opcode.valid op ALU
      |: Decoded_opcode.valid op Assign_pc_sum_of_arguments
      |: Decoded_opcode.valid op Load
      |: (Decoded_opcode.valid op System &: (instr.is_csr |: instr.is_ecall))
    in
    (* Track the writer metadata for every instruction occupying a pipeline
       stage.  A multi-cycle instruction (load/store/CSR/mul/ecall) is busy in
       its stage before its [output.valid] asserts, so hazard detection cannot
       look only at stage outputs.  The tracker occupies a stage from input
       acceptance until the stage output is consumed. *)
    let make_writer_tracker ~accept ~finish ~writes ~rd =
      let valid =
        reg_fb
          ~width:1
          (Clocking.to_spec (Clocking.add_clear i.clock pipeline_clear))
          ~f:(fun v -> mux2 accept vdd (mux2 finish gnd v))
      in
      let spec_no_clear = Clocking.to_spec_no_clear i.clock in
      let writes = reg ~enable:accept spec_no_clear writes in
      let rd = reg ~enable:accept spec_no_clear rd in
      valid, rd, writes
    in
    let hazard_with_head ~(valid : Signal.t) ~(writes : Signal.t) ~(rd : Signal.t) =
      let rs1_match = decoded_head.uses_rs1 &: (decoded_head.rs1_index ==: rd) in
      let rs2_match = decoded_head.uses_rs2 &: (decoded_head.rs2_index ==: rd) in
      valid &: writes &: (rd <>:. 0) &: (rs1_match |: rs2_match)
    in
    (* ------------------------------------------------------------------
       Execute stage.
       ------------------------------------------------------------------ *)
    let%hw decode_valid = wire 1 in
    let%hw mem_ready = wire 1 in
    let stage_clock = Clocking.add_clear i.clock pipeline_clear in
    let execute =
      Execute.hierarchical
        scope
        { Execute.I.clock = stage_clock
        ; next_ready = mem_ready
        ; input =
            { Execute.Implementation.I.clock = stage_clock
            ; instruction = { With_valid.valid = decode_valid; value = decoded_head }
            }
        }
    in
    let%hw execute_valid = Execute.output_valid execute.output in
    (* ------------------------------------------------------------------
       Memory stage.
       ------------------------------------------------------------------ *)
    let%hw wb_ready = wire 1 in
    let memory_op =
      Memory_op.hierarchical
        scope
        { Memory_op.I.clock = stage_clock
        ; next_ready = wb_ready
        ; input =
            { Memory_op.Implementation.I.clock = stage_clock
            ; instruction =
                { With_valid.valid = execute_valid
                ; value = execute.output.instruction.value
                }
            ; transaction = execute.output.transaction
            ; error = execute.output.error
            ; mispredict
            ; redirect_pc
            ; instret = i.instret
            ; read_bus = i.read_data
            ; read_response = i.read_data_response
            ; write_bus = i.write_data
            ; write_response = i.write_data_response
            }
        }
    in
    mem_ready <-- memory_op.ready;
    let%hw memory_valid = Memory_op.output_valid memory_op.output in
    (* ------------------------------------------------------------------
       Write back stage.
       ------------------------------------------------------------------ *)
    let write_back =
      Write_back.hierarchical
        scope
        { Write_back.I.clock = stage_clock
        ; next_ready = vdd
        ; input =
            { Write_back.Implementation.I.clock = i.clock
            ; registers = registers_for_pipeline
            ; instruction =
                { With_valid.valid = memory_valid
                ; value = memory_op.output.instruction.value
                }
            ; transaction = memory_op.output.transaction
            ; error = memory_op.output.error
            ; ecall_transaction = i.ecall_transaction
            }
        }
    in
    wb_ready <-- write_back.ready;
    let%hw commit_now = write_back.raw_output.committed in
    reset_view
    <-- reg
          (Clocking.to_spec_no_clear i.clock)
          (mux2 i.clock.clear vdd (mux2 commit_now gnd reset_view));
    let%hw write_back_valid = Write_back.output_valid write_back.output in
    mispredict <-- (write_back_valid &: write_back.output.mispredict);
    redirect_pc <-- write_back.output.redirect_pc;
    let%hw write_back_commit = write_back_valid in
    (* Decode hazard detection against the valid writers in EX, MEM and WB. *)
    let execute_writer =
      make_writer_tracker
        ~accept:(decode_valid &: execute.ready)
        ~finish:(execute_valid &: mem_ready)
        ~writes:(writes_rd decoded_head)
        ~rd:decoded_head.rd
    in
    let memory_writer =
      let instr = execute.output.instruction.value in
      make_writer_tracker
        ~accept:(execute_valid &: memory_op.ready)
        ~finish:(memory_valid &: wb_ready)
        ~writes:(writes_rd instr)
        ~rd:instr.rd
    in
    let write_back_writer =
      let instr = memory_op.output.instruction.value in
      make_writer_tracker
        ~accept:(memory_valid &: write_back.ready)
        ~finish:write_back_valid
        ~writes:(writes_rd instr)
        ~rd:instr.rd
    in
    let%hw raw_hazard =
      let exec_valid, exec_rd, exec_writes = execute_writer in
      let mem_valid, mem_rd, mem_writes = memory_writer in
      let wb_valid, wb_rd, wb_writes = write_back_writer in
      hazard_with_head ~valid:exec_valid ~writes:exec_writes ~rd:exec_rd
      |: hazard_with_head ~valid:mem_valid ~writes:mem_writes ~rd:mem_rd
      |: hazard_with_head ~valid:wb_valid ~writes:wb_writes ~rd:wb_rd
    in
    decode_valid <-- (~:queue_empty &: ~:raw_hazard);
    fifo_rd <-- (decode_valid &: execute.ready &: ~:pipeline_clear);
    (* ------------------------------------------------------------------
       Statistics.
       ------------------------------------------------------------------ *)
    let%hw decode_stall_enable = ~:queue_empty &: raw_hazard &: ~:pipeline_clear in
    let statistics =
      Statistics.hierarchical
        scope
        { Statistics.I.clock = i.clock
        ; retire = memory_valid &: write_back.ready &: ~:pipeline_clear
        ; pipeline_clear = mispredict
        ; decode_stall = decode_stall_enable
        }
    in
    { O.valid = write_back_commit
    ; registers =
        Registers.For_writeback.Of_signal.mux2
          reset_view
          zero_registers
          write_back.output.registers
    ; is_ecall = write_back.raw_output.is_ecall
    ; fault = write_back.output.fault
    ; read_instruction
    ; read_data = memory_op.raw_output.read_bus
    ; write_data = memory_op.raw_output.write_bus
    ; retires = statistics.retires
    ; clocks = statistics.clocks
    ; pipeline_clears = statistics.pipeline_clears
    ; decode_stalls = statistics.decode_stalls
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"execute_pipeline" create input
  ;;
end
