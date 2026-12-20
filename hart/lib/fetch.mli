open! Core
open Hardcaml
open Hardcaml_memory_controller

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S) : sig
  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; clear : 'a
        (* Consistent pipeline clear: flushes the fetch FIFO and returns to a
           cleared state.  The next cycle resumes fetching from the committed
           register file's PC. *)
      ; registers : 'a Registers.For_writeback.t
      ; rd : 'a (* Pops the head instruction from the FIFO. *)
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { read_bus : 'a Memory.Read_bus.Source.t
      ; instruction : 'a
      ; pc : 'a
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
