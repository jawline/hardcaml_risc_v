open Hardcaml_risc_v_hart

let register_width = Register_width.B32
let num_registers = 32
let clock_domain = Hardcaml_memory_controller.Custom_clock_domain.create 50_000_000

module Extensions = struct
  let zmul = false
  let zba = true
end
