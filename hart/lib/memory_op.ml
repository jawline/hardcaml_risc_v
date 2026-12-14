(** The memory operation stage of the pipeline. Takes in a decoded instruction
    and drives the load / store state machines, producing a Transaction that
    expresses the result of the memory access (the loaded value or the error
    condition) for the write back step. *)
open! Core
open Hardcaml
open Hardcaml_memory_controller
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S)
    (Transaction : Transaction_intf.S)
  = struct
  (* The register file itself is not accessed here; Registers is only required
     to build the decoded instruction. *)
  module Load = Load.Make (Hart_config) (Memory)
  module Store = Store.Make (Hart_config) (Memory)

  let register_width = Register_width.bits Hart_config.register_width
  let instruction_size_in_bytes = 4
  let next_instruction = incr ~by:instruction_size_in_bytes

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; valid : 'a [@rtlname "input_valid"]
      ; instruction : 'a Decoded_instruction.t
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      ; write_bus : 'a Memory.Write_bus.Dest.t
      ; write_response : 'a Memory.Write_response.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$input_"]
  end

  module O = struct
    type 'a t =
      { valid : 'a [@rtlname "output_valid"]
      ; instruction : 'a Decoded_instruction.t
      ; transaction : 'a Transaction.t
      ; error : 'a
      ; read_bus : 'a Memory.Read_bus.Source.t
      ; write_bus : 'a Memory.Write_bus.Source.t
      }
    [@@deriving hardcaml ~rtlmangle:"$output_"]
  end

  module Without_registers = struct
    let create scope (i : _ I.t) =
      (* We need to guard the Load and Store instructions since their internal
         state machines might try to access memory and get stuck otherwise. *)
      let is_load = i.valid &: Decoded_opcode.valid i.instruction.opcode Load in
      let is_store = i.valid &: Decoded_opcode.valid i.instruction.opcode Store in
      let { Load.O.finished = load_finished; new_rd; error = load_error; read_bus } =
        Load.hierarchical
          scope
          { Load.I.clock = i.clock
          ; enable = is_load
          ; op = i.instruction.load_onehot
          ; address = i.instruction.argument_1 +: i.instruction.argument_3
          ; read_bus = i.read_bus
          ; read_response = i.read_response
          }
      in
      let { Store.O.finished = store_finished
        ; error = store_error
        ; write_bus
        }
        =
        Store.hierarchical
          scope
          { Store.I.clock = i.clock
          ; enable = is_store
          ; op = i.instruction.store_onehot
          ; destination = i.instruction.argument_1 +: i.instruction.argument_3
          ; value = i.instruction.argument_2
          ; write_bus = i.write_bus
          ; write_response = i.write_response
          }
      in
      let valid = load_finished |: store_finished in
      let transaction =
        Transaction.Of_signal.onehot_select
          [ { With_valid.valid = load_finished
            ; value =
                { Transaction.set_rd = vdd
                ; new_rd
                ; error = load_error
                ; new_pc = next_instruction i.instruction.pc
                }
            }
          ; { With_valid.valid = store_finished
            ; value =
                { Transaction.set_rd = gnd
                ; new_rd = zero register_width
                ; error = store_error
                ; new_pc = next_instruction i.instruction.pc
                }
            }
          ]
      in
      { O.valid
      ; instruction = i.instruction
      ; transaction
      ; error = transaction.error
      ; read_bus
      ; write_bus
      }
    ;;

    let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
      let module H = Hierarchy.In_scope (I) (O) in
      H.hierarchical ~scope ~name:"memory_op_base" create input
    ;;
  end

  let create scope (i : _ I.t) =
    let reg_spec_with_clear = Clocking.to_spec i.clock in
    let reg_spec_no_clear = Clocking.to_spec_no_clear i.clock in
    let maybe_register ~f t = if Hart_config.register_execute_output then f t else t in
    let o = Without_registers.hierarchical scope i in
    { O.valid = maybe_register ~f:(reg reg_spec_with_clear) o.valid
    ; instruction =
        maybe_register
          ~f:(Decoded_instruction.Of_signal.reg ~enable:o.valid reg_spec_no_clear)
          o.instruction
    ; transaction =
        maybe_register
          ~f:(Transaction.Of_signal.reg ~enable:o.valid reg_spec_no_clear)
          o.transaction
    ; error = maybe_register ~f:(reg reg_spec_with_clear) o.error
    ; read_bus = o.read_bus
    ; write_bus = o.write_bus
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"memory_op" create input
  ;;
end