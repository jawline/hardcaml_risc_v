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
    Write_back_with_pushback.Make (Hart_config) (Memory) (Registers) (Decoded_instruction)
      (Transaction)

  module Decode =
    Decode_with_pushback.Make (Hart_config) (Registers) (Decoded_instruction)

  module Hazard_detector = Hazard_detector.Make (Registers) (Decoded_instruction)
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
    (* Control feedback from write back to fetch and the stages. No separate
       flush signal is needed: write back reports when a committed instruction
       deviated from the predicted PC + 4 flow. *)
    let%hw branch = wire 1 in
    let%hw pipeline_clear = i.clock.clear |: branch in
    (* Fetch will try to maintain one instruction per clock (with pushback)
       with an assumed PC of PC + 4. On branch the entire pipeline is flushed.
       *)
    let%hw fetch_rd = wire 1 in
    let fetch =
      Fetch.hierarchical
        scope
        { Fetch.I.clock = i.clock
        ; pipeline_clear
        ; registers = i.registers
        ; rd = fetch_rd
        ; read_bus = i.read_instruction
        ; read_response = i.read_instruction_response
        }
    in
    let%hw queue_empty = fetch.empty in
    (* Decode *)
    let%hw decode_input_valid = wire 1 in
    let%hw execute_ready = wire 1 in
    let stage_clock = Clocking.add_clear i.clock pipeline_clear in
    let decode =
      Decode.hierarchical
        scope
        { Decode.I.clock = i.clock
        ; pipeline_clear
        ; next_ready = execute_ready
        ; input =
            { Decode.Implementation.I.clock = i.clock
            ; pipeline_clear
            ; valid = decode_input_valid
            ; registers = { i.registers with pc = fetch.pc }
            ; instruction = fetch.instruction
            }
        }
    in
    let decoded_head = decode.raw_output.instruction.value in
    (* Execute *)
    let%hw mem_ready = wire 1 in
    let execute =
      Execute.hierarchical
        scope
        { Execute.I.clock = i.clock
        ; pipeline_clear
        ; next_ready = mem_ready
        ; input =
            { Execute.Implementation.I.clock = i.clock
            ; pipeline_clear
            ; instruction =
                { With_valid.valid = Decode.output_valid decode.output
                ; value = decode.output.instruction.value
                }
            }
        }
    in
    execute_ready <-- execute.ready;
    (* Memory *)
    let%hw wb_ready = wire 1 in
    let%hw side_effect_allowed =
      reg
        ~clear_to:vdd
        ~initialize_to:Bits.vdd
        ~enable:(Execute.output_valid execute.output &: mem_ready)
        (Clocking.to_spec stage_clock)
        ~:(execute.output.transaction.branch)
    in
    let memory_op =
      Memory_op.hierarchical
        scope
        { Memory_op.I.clock = i.clock
        ; pipeline_clear
        ; next_ready = wb_ready
        ; input =
            { Memory_op.Implementation.I.clock = i.clock
            ; pipeline_clear
            ; instruction =
                { With_valid.valid = Execute.output_valid execute.output
                ; value = execute.output.instruction.value
                }
            ; transaction = execute.output.transaction
            ; error = execute.output.error
            ; side_effect_allowed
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
    (* Write back *)
    let write_back =
      Write_back.hierarchical
        scope
        { Write_back.I.clock = i.clock
        ; pipeline_clear
        ; next_ready = vdd
        ; input =
            { Write_back.Implementation.I.clock = i.clock
            ; pipeline_clear
            ; registers = i.registers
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
    let%hw write_back_valid = Write_back.output_valid write_back.output in
    branch <-- (~:(i.clock.clear) &: write_back_valid &: write_back.output.branch);
    (* Decode hazard detection against all instructions currently in flight. *)
    let%hw decode_accept = wire 1 in
    let hazard_detector =
      Hazard_detector.create
        { Hazard_detector.I.decoded_head = decode.raw_output.instruction.value
        ; hazards =
            (Write_tracker.create
               ~pipeline_length:4
               { Write_tracker.I.clock = i.clock
               ; pipeline_clear
               ; input =
                   { With_valid.valid = decode_accept
                   ; value =
                       { Write_tracker.Entry.rd = decoded_head.rd
                       ; will_set = decoded_head.will_set_rd
                       }
                   }
               ; retired = write_back_valid
               })
              .hazards
        }
    in
    decode_input_valid
    <-- (~:queue_empty &: ~:(hazard_detector.should_stall) &: ~:pipeline_clear);
    decode_accept <-- (decode_input_valid &: decode.ready);
    fetch_rd <-- decode_accept;
    (* Statistics *)
    let statistics =
      Statistics.hierarchical
        scope
        { Statistics.I.clock = i.clock
        ; retire = memory_valid &: write_back.ready &: ~:pipeline_clear
        ; pipeline_clear = branch
        ; decode_stall = ~:queue_empty &: hazard_detector.should_stall &: ~:pipeline_clear
        }
    in
    { O.valid = write_back_valid
    ; registers = write_back.output.registers.value
    ; is_ecall = write_back.raw_output.is_ecall
    ; fault = write_back.output.fault
    ; read_instruction = fetch.read_bus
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
