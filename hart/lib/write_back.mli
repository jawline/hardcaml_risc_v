(** Write back commits the outstanding register file transaction and if a
    branch mispredict occurs (which means the successor instructions are
    invalid, but this one is still fine) sends a signal that the pipeline
    should be flushed. *)

open! Core
open Hardcaml
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S) : sig
  val register_width : int

  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; registers : 'a Registers.For_writeback.t [@rtlprefix "input_"]
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; ecall_transaction : 'a Transaction.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { valid : 'a
      ; registers : 'a Registers.For_writeback.With_valid.t
      ; is_ecall : 'a
      ; fault : 'a
      ; mispredict : 'a
      ; mispredict_new_pc : 'a [@bits register_width]
      ; forward_set_rd : 'a
      ; forward_rd : 'a [@bits 5]
      ; forward_value : 'a [@bits register_width]
      }
    [@@deriving hardcaml]
  end

  val input_valid : Signal.t I.t -> Signal.t
  val map_input_valid : Signal.t I.t -> valid:Signal.t -> Signal.t I.t
  val output_valid : Signal.t O.t -> Signal.t
  val map_output_valid : Signal.t O.t -> valid:Signal.t -> Signal.t O.t
  val output_clear : Signal.t I.t -> Signal.t
  val output_reg_enable : Signal.t O.t -> Signal.t
  val create : Scope.t -> Signal.t I.t -> Signal.t O.t
  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
