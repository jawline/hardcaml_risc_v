open! Core
open Hardcaml
open Hardcaml_memory_controller
open Hardcaml_risc_v_hart
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory_config : System_intf.Memory_config)
    (General_config : System_intf.Config) =
struct
  let axi_bits =
    let open General_config in
    match include_instruction_cache, include_data_cache with
    | None, None -> 32
    | Some (module Config : System_intf.Cache_config), None
    | None, Some (module Config : System_intf.Cache_config) ->
      (* Keep the AXI data width at 128 bits to match the Alinx memory
         interface, even when a cache line is wider than one beat. *)
      Int.min (Config.line_width * 32) 128
    | ( Some (module Instruction_config : System_intf.Cache_config)
      , Some (module Data_config : System_intf.Cache_config) ) ->
      Int.min
        (Int.min Instruction_config.line_width Data_config.line_width * 32)
        128
  ;;

  module Axi_config = struct
    let id_bits = 8
    let data_bits = axi_bits
    let addr_bits = address_bits_for Memory_config.capacity_in_bytes
    let burst_length_bits = 1
  end

  module Axi4 = Axi4.Make (Axi_config)

  module Memory =
    Axi4_bram.Make
      (struct
        let capacity_in_bytes = Memory_config.capacity_in_bytes
        let synthetic_pushback = 0
      end)
      (Axi4)

  module System = System.Make (Hart_config) (Memory_config) (General_config) (Axi4)

  (* Re-exports *)
  include struct
    open System

    let include_uart_wires = include_uart_wires
    let include_video_out = include_video_out

    module Memory_bus = Memory_bus
    module Registers = Registers
    module Video_out_with_memory = Video_out_with_memory
  end

  module I = struct
    type 'a t =
      { memory_clock : 'a Clocking.t
      ; video_clock : 'a Clocking.t
      ; hart_clock : 'a Clocking.t
      ; dma_clock : 'a Clocking.t
      ; uart_rx : 'a option [@exists include_uart_wires]
      }
    [@@deriving hardcaml ~rtlmangle:"_"]
  end

  module O = struct
    type 'a t =
      { registers : 'a Registers.t list [@length General_config.num_harts]
      ; uart_tx : 'a option [@exists include_uart_wires]
      ; uart_rx_valid : 'a option [@exists include_uart_wires]
      ; video_out : 'a Video_out_with_memory.O.t option [@exists include_video_out]
      ; instruction_cache : 'a Shared_access_ports_intf.Debug.t
      ; data_cache : 'a Shared_access_ports_intf.Debug.t
      }
    [@@deriving hardcaml ~rtlmangle:"_"]
  end

  let create
        ~build_mode
        ~read_latency
        scope
        { I.hart_clock; video_clock; memory_clock; dma_clock; uart_rx }
    =
    let memory = Axi4.O.Of_signal.wires () in
    let mem =
      Memory.hierarchical
        ~build_mode
        ~read_latency
        scope
        { Memory.I.clock = memory_clock; memory }
    in
    let core =
      System.hierarchical
        ~build_mode
        scope
        { System.I.hart_clock
        ; memory_clock
        ; video_clock
        ; dma_clock
        ; uart_rx
        ; memory = mem.memory
        }
    in
    Axi4.O.Of_signal.assign memory core.memory;
    { O.registers = core.registers
    ; uart_tx = core.uart_tx
    ; uart_rx_valid = core.uart_rx_valid
    ; video_out = core.video_out
    ; instruction_cache = core.instruction_cache
    ; data_cache = core.data_cache
    }
  ;;

  let hierarchical ~build_mode ~read_latency (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical
      ~scope
      ~name:"system_with_bram"
      (create ~build_mode ~read_latency)
      input
  ;;
end
