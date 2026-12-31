open! Core
open Hardcaml
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  module Cs_registers = Cs_registers.Make (Hart_config)

  let register_width = Register_width.bits Hart_config.register_width

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      ; instret : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { valid : 'a [@rtlprefix "output_"]
      ; value : 'a [@bits register_width]
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  let create
        ~initialize_registers_to
        scope
        ({ clock; pipeline_clear; instruction; instret } : _ I.t)
    =
    let valid = instruction.valid in
    let instruction = instruction.value in
    (* TODO: Send a zero / sign extend signal too so the bank can decide how to expand bank signals smaller than the Hart register with. *)
    let csrrw = instruction.funct3 ==:. Funct3.System.to_int Csrrw in
    let register_io =
      Cs_registers.hierarchical
        ~initialize_registers_to
        ~clock_frequency:Hart_config.clock_domain.frequency
        scope
        { Cs_registers.I.clock
        ; pipeline_clear
        ; enable =
            valid &: Decoded_opcode.valid instruction.opcode System &: instruction.is_csr
        ; is_write = csrrw
        ; write_value = instruction.argument_1
        ; address = instruction.csr
        ; instret
        }
    in
    { O.valid = register_io.valid; value = register_io.value }
  ;;

  let hierarchical ~initialize_registers_to (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"csr" (create ~initialize_registers_to) input
  ;;
end
