(** A pipelined implementation of RISC-V instruction execution.

    Fetch is free running: it maintains its own fetch PC (predicting PC+4) and
    fills a small instruction FIFO independently of instruction retirement.
    Instructions then flow through one register stage per pipeline module:
    Decode -> Forward rewrite -> Execute or Memory -> Write back, so multiple
    instructions can be in flight.

    Forward rewrite resolves operand dependencies using forwarding and stalls
    Decode while a matching producer is still pending.
    JAL/JALR targets and branch direction are predicted in Fetch without a
    pipeline clear when the target is in range (backward branches predicted
    taken, forward branches predicted not taken). Execute compares the computed
    next PC against the fetch-time predicted successor; any mispredict clears
    the pipeline and redirects fetch at write back. Store/CSR side effects in the
    Execute-or-Memory stage are gated while a mispredicted transfer is in
    flight. Ecall handling happens at write back: the external ecall
    transaction is selected at commit. *)
open! Core

open Hardcaml
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) : sig
  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; valid : 'a
        (* Retained for interface compatibility. Fetch is free running and no
           longer needs a valid pulse to step it. *)
      ; registers : 'a Registers.For_writeback.t
      ; memory_capacity : 'a [@bits 32]
      ; ecall_transaction : 'a Transaction.With_valid.t
      ; instret : 'a
      ; read_instruction : 'a Memory.Read_bus.Dest.t
      ; read_instruction_response : 'a Memory.Read_response.With_valid.t
      ; read_data : 'a Memory.Read_bus.Dest.t
      ; read_data_response : 'a Memory.Read_response.With_valid.t
      ; write_data : 'a Memory.Write_bus.Dest.t
      ; write_data_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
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
    [@@deriving hardcaml]
  end

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
