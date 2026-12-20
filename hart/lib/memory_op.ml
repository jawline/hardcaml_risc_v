(** The core memory operation logic. Drives the load / store state machines
    and CSR accesses, producing a Transaction that expresses the result of the
    operation (the loaded/CSR value or the error condition), without the
    pipeline stage registers. *)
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
  module Load = Load.Make (Hart_config) (Memory)
  module Store = Store.Make (Hart_config) (Memory)
  module Csr = Csr.Make (Hart_config) (Registers) (Decoded_instruction)

  let register_width = Register_width.bits Hart_config.register_width
  let instruction_size_in_bytes = 4
  let next_instruction = incr ~by:instruction_size_in_bytes

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; instret : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      ; write_bus : 'a Memory.Write_bus.Dest.t
      ; write_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { valid : 'a
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; read_bus : 'a Memory.Read_bus.Source.t
      ; write_bus : 'a Memory.Write_bus.Source.t
      }
    [@@deriving hardcaml]
  end

  let create
        scope
        ({ I.clock
         ; instruction
         ; instret
         ; read_bus
         ; read_response
         ; write_bus
         ; write_response
         } :
          _ I.t)
    =
    let valid = instruction.valid in
    let instruction = instruction.value in
    (* Guard the Load and Store instructions since their internal state
       machines might otherwise try to access memory and get stuck. *)
    let is_load = valid &: Decoded_opcode.valid instruction.opcode Load in
    let is_store = valid &: Decoded_opcode.valid instruction.opcode Store in
    let { Csr.O.valid = csr_valid; value = csr_value } =
      Csr.hierarchical
        ~initialize_registers_to:(Bits.zero 64)
        scope
        { Csr.I.clock; instruction = { With_valid.valid; value = instruction }; instret }
    in
    let { Load.O.finished = load_finished
        ; ready = _
        ; new_rd
        ; error = load_error
        ; read_bus
        }
      =
      Load.hierarchical
        scope
        { Load.I.clock
        ; enable = is_load
        ; op = instruction.load_onehot
        ; address = instruction.argument_1 +: instruction.argument_3
        ; read_bus
        ; read_response
        }
    in
    let { Store.O.finished = store_finished; ready = _; error = store_error; write_bus } =
      Store.hierarchical
        scope
        { Store.I.clock
        ; enable = is_store
        ; op = instruction.store_onehot
        ; destination = instruction.argument_1 +: instruction.argument_3
        ; value = instruction.argument_2
        ; write_bus
        ; write_response
        }
    in
    let valid = load_finished |: store_finished |: csr_valid in
    let transaction =
      Transaction.Of_signal.onehot_select
        [ { With_valid.valid = load_finished
          ; value =
              { Transaction.set_rd = vdd
              ; new_rd
              ; error = load_error
              ; new_pc = next_instruction instruction.pc
              ; branch = gnd
              }
          }
        ; { With_valid.valid = store_finished
          ; value =
              { Transaction.set_rd = gnd
              ; new_rd = zero register_width
              ; error = store_error
              ; new_pc = next_instruction instruction.pc
              ; branch = gnd
              }
          }
        ; { With_valid.valid = csr_valid
          ; value =
              { Transaction.set_rd = vdd
              ; new_rd = csr_value
              ; error = gnd
              ; new_pc = next_instruction instruction.pc
              ; branch = gnd
              }
          }
        ]
    in
    { O.valid; transaction; error = transaction.error; read_bus; write_bus }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"memory_op" create input
  ;;
end
