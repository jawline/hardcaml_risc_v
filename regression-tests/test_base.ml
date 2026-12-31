open! Core
open Hardcaml
open Hardcaml_risc_v
open Hardcaml_risc_v_hart
open Hardcaml_uart
open Hardcaml_risc_v_test
open Hardcaml_waveterm
open Opcode_helper
open! Bits

module Make (C : sig
    val debug : bool
    val read_latency : int
    val share_clocks : bool
    val memory_capacity : int
    val cache_line_width : int
    val cache_num_cache_lines : int
    val cache_num_ways : int
  end) =
struct
  let debug = C.debug
  let output_width = 64
  let output_height = 34

  let uart_config =
    { Hardcaml_uart.Config.clock_frequency = 40
    ; baud_rate = 10
    ; include_parity_bit = false
    ; stop_bits = 1
    }
  ;;

  module Uart_rx = Uart_rx.Make (struct
      let config = uart_config
    end)

  module Uart_tx = Uart_tx.Make (struct
      let config = uart_config
    end)

  (* The design will inject fifos between communicating domains if these differ (distincted by a UUID, not frequency). *)
  let clock_domain_memory, clock_domain_cpu, clock_domain_video =
    if C.share_clocks
    then (
      let shared_domain = Hardcaml_memory_controller.Custom_clock_domain.create 500 in
      shared_domain, shared_domain, shared_domain)
    else
      ( Hardcaml_memory_controller.Custom_clock_domain.create 500
      , Hardcaml_memory_controller.Custom_clock_domain.create 2000
      , Hardcaml_memory_controller.Custom_clock_domain.create 1000 )
  ;;

  module Cpu_with_dma_memory =
    System_with_bram.Make
      (struct
        let register_width = Register_width.B32
        let num_registers = 32
        let clock_domain = clock_domain_cpu

        module Extensions = struct
          let zmul = true
          let zba = true
        end
      end)
      (struct
        let capacity_in_bytes = C.memory_capacity
      end)
      (struct
        let num_harts = 1
        let include_io_controller = Io_controller_config.Uart_controller uart_config
        let dma_domain = clock_domain_cpu
        let memory_domain = clock_domain_memory

        let include_instruction_cache =
          Some
            (module struct
              let line_width = C.cache_line_width
              let num_cache_lines = C.cache_num_cache_lines
              let register_responses = true
              let register_axi_requests = true
              let num_ways = C.cache_num_ways
            end : System_intf.Cache_config)
        ;;

        let include_data_cache = include_instruction_cache

        let include_video_out =
          Video_config.Video_out
            ( (module struct
                let output_width = output_width
                let output_height = output_height
                let input_width = 64
                let input_height = 32
                let framebuffer_address = 0x8000
                let input_pixel_mode = Hardcaml_framebuffer_expander.Pixel_mode.One_bit
              end : Video_out_intf.Config)
            , (module struct
                (* TODO: Add a clock requirement *)

                let h_active = output_width
                let v_active = output_height
                let h_fp = 1
                let h_sync = 1
                let h_bp = 1
                let v_fp = 1
                let v_sync = 8
                let v_bp = 1
                let enable_every_n_cycles = 1
                let clock_domain = clock_domain_video
              end : Video_signals.Config) )
        ;;
      end)

  module With_transmitter = struct
    module I = struct
      type 'a t =
        { clock : 'a
        ; clear : 'a
        ; data_in_valid : 'a
        ; data_in : 'a [@bits 8]
        }
      [@@deriving sexp_of, hardcaml ~rtlmangle:"$"]
    end

    module O = struct
      type 'a t =
        { data_out_valid : 'a
        ; data_out : 'a [@bits 8]
        ; video_out : 'a Cpu_with_dma_memory.Video_out_with_memory.O.t
        ; registers : 'a Cpu_with_dma_memory.Registers.t list [@length 1]
        ; ready_for_next_input : 'a
        ; instruction_cache :
            'a Hardcaml_memory_controller.Shared_access_ports_intf.Debug.t
        ; data_cache : 'a Hardcaml_memory_controller.Shared_access_ports_intf.Debug.t
        }
      [@@deriving sexp_of, hardcaml ~rtlmangle:"$"]
    end

    let create scope { I.clock; clear; data_in_valid; data_in } =
      let { Uart_tx.O.uart_tx; idle = ready_for_next_input; _ } =
        Uart_tx.hierarchical
          scope
          { Uart_tx.I.clock = { clock; clear }; data_in_valid; data_in }
      in
      let { Cpu_with_dma_memory.O.registers
          ; uart_tx = cpu_uart_tx
          ; video_out
          ; instruction_cache
          ; data_cache
          ; _
          }
        =
        Cpu_with_dma_memory.hierarchical
          ~read_latency:C.read_latency
          ~build_mode:Simulation
          scope
          { hart_clock = { clock; clear }
          ; video_clock = { clock; clear }
          ; memory_clock = { clock; clear }
          ; dma_clock = { clock; clear }
          ; uart_rx = Some uart_tx
          }
      in
      let { Uart_rx.O.data_out_valid; data_out; _ } =
        Uart_rx.hierarchical
          scope
          { Uart_rx.I.clock = { clock; clear }; uart_rx = Option.value_exn cpu_uart_tx }
      in
      { O.registers
      ; data_out_valid
      ; data_out
      ; video_out = Option.value_exn video_out
      ; ready_for_next_input
      ; instruction_cache
      ; data_cache
      }
    ;;
  end

  type sim =
    (Bits.t ref With_transmitter.I.t, Bits.t ref With_transmitter.O.t) Cyclesim.t
    * Waveform.t
    * string

  module Sim = Cyclesim.With_interface (With_transmitter.I) (With_transmitter.O)

  let base_sim ~trace =
    let base =
      if trace then Cyclesim.Config.trace_all else Cyclesim.Config.trace `All_named
    in
    let _random =
      Cyclesim.Config.add_random_initialization
        base
        Cyclesim.Config.Random_initializer.(create randomize_all)
    in
    Sim.create
      ~config:base
      (With_transmitter.create
         (Scope.create ~auto_label_hierarchical_ports:true ~flatten_design:true ()))
  ;;

  let create_sim name : sim =
    let sim = base_sim ~trace:true in
    let waveform, sim = Waveform.create sim in
    sim, waveform, name
  ;;

  let finalize_sim sim =
    if debug
    then (
      let _, waveform, name = sim in
      Waveform.Serialize.marshall waveform ("/tmp/programs_" ^ name))
    else ()
  ;;

  let print_ram sim =
    let ram = Cyclesim.lookup_mem_by_name sim "main_memory_bram" |> Option.value_exn in
    let data =
      Cyclesim.Memory.read_all ram
      |> Array.to_list
      |> concat_lsb
      |> split_lsb ~part_width:8
      |> List.map ~f:to_char
      |> String.of_char_list
    in
    print_s [%message "" ~_:(data : String.Hexdump.t)]
  ;;

  let clear_registers ~(inputs : Bits.t ref With_transmitter.I.t) sim =
    inputs.clear := vdd;
    Cyclesim.cycle ~n:20 sim;
    inputs.clear := gnd
  ;;

  let send_bits sim whole_packet =
    (* Send the message through byte by byte. Uart_tx will transmit a
         byte once every ~10 cycles (this is dependent on the number of stop
         bits and the parity bit. *)
    let inputs : _ With_transmitter.I.t = Cyclesim.inputs sim in
    let outputs : _ With_transmitter.O.t = Cyclesim.outputs sim in
    let rec loop_until_ready_for_next_input () =
      Cyclesim.cycle sim;
      if Bits.to_bool !(outputs.ready_for_next_input)
      then ()
      else loop_until_ready_for_next_input ()
    in
    List.iter
      ~f:(fun input ->
        inputs.data_in_valid := vdd;
        inputs.data_in := of_int_trunc ~width:8 input;
        Cyclesim.cycle sim;
        inputs.data_in_valid := of_int_trunc ~width:1 0;
        loop_until_ready_for_next_input ())
      whole_packet
  ;;

  let send_dma_message ~address ~packet sim =
    (* TODO: Move this to a util section *)
    let whole_packet = dma_packet ~address packet in
    send_bits sim whole_packet
  ;;

  let flush () = Core.Out_channel.flush Stdio.stdout

  module Result_machine = struct
    type t =
      | Wait_header
      | Wait_length_msb
      | Wait_length_lsb of int
      | Wait_data of int

    let on_byte t c =
      match t with
      | Wait_header ->
        if Char.(c = 'D')
        then Wait_length_msb
        else raise_s [%message "Unexpected header byte"]
      | Wait_length_msb -> Wait_length_lsb (Char.to_int c)
      | Wait_length_lsb msb -> Wait_data ((msb lsl 8) lor Char.to_int c)
      | Wait_data remaining ->
        printf "%c" c;
        if remaining = 1
        then (
          flush ();
          Wait_header)
        else Wait_data (remaining - 1)
    ;;
  end

  let program_ram ~ram ~program =
    let open Bits in
    print_s [%message "looking up ram properties"];
    let width_in_bits = Cyclesim.Memory.width_in_bits ram in
    let size_in_words = Cyclesim.Memory.size_in_words ram in
    let bytes_ = String.to_list program |> List.map ~f:of_char in
    print_s
      [%message
        "programming ram"
          (width_in_bits : int)
          (size_in_words : int)
          (Cyclesim.Memory.memory_size ram : int)];
    List.iteri
      ~f:(fun i word -> Hardcaml.Cyclesim.Memory.of_bits ~address:i ram word)
      bytes_
  ;;

  let test
        ?(directly_program_ram = false)
        ?(before_printing_frame = fun () -> ())
        ?(skip_first_n_frames = 0)
        ?print_state_every_n_cycles
        ~print_frames
        ~cycles
        ~data
        sim
    =
    let inputs : _ With_transmitter.I.t = Cyclesim.inputs sim in
    clear_registers ~inputs sim;
    print_s [%message "constructing video emulator"];
    let video_emulator =
      Video_emulator.create
        ~width:output_width
        ~height:output_height
        ~on_frame:(fun ~which_frame ~frame ->
          if print_frames && which_frame >= skip_first_n_frames
          then (
            before_printing_frame ();
            printf "Framebuffer %i\n" which_frame;
            Sequence.range 0 output_height
            |> Sequence.iter ~f:(fun y ->
              Sequence.range 0 output_width
              |> Sequence.iter ~f:(fun x ->
                let px = Array.get frame ((y * output_width) + x) <> 0 in
                printf "%s" (if px then "*" else "-"));
              printf "\n";
              flush ())))
    in
    print_s [%message "preparing to program ram"];
    if directly_program_ram
    then (
      let ram = Cyclesim.lookup_mem_by_name sim "main_memory_bram" |> Option.value_exn in
      print_s [%message "found bram"];
      program_ram ~ram ~program:data;
      (* Send a clear signal and then start the vsync logic *)
      clear_registers ~inputs sim)
    else (
      send_dma_message ~address:0 ~packet:data sim;
      send_bits sim clear_packet);
    let outputs : _ With_transmitter.O.t = Cyclesim.outputs sim in
    let current_output_state = ref Result_machine.Wait_header in
    let print_state ~include_ram =
      match outputs.registers with
      | [ outputs ] ->
        let outputs =
          Cpu_with_dma_memory.Registers.map ~f:(fun t -> to_int_trunc !t) outputs
        in
        print_s [%message "" ~_:(outputs : int Cpu_with_dma_memory.Registers.t)];
        if include_ram then print_ram sim;
        ()
      | _ -> raise_s [%message "BUG: Unexpected number of harts"]
    in
    let print_cache_debug
          name
          (d :
            Bits.t ref
              Hardcaml_memory_controller.Shared_access_ports_intf.Debug.t)
      =
      let int bits = to_int_trunc !bits in
      print_s
        [%message
          "cache"
            ~_:(name : string)
            ~locked:(int d.locked : int)
            ~read_ready:(int d.read_ready : int)
            ~write_ready:(int d.write_ready : int)
            ~awaiting_read:(int d.awaiting_read : int)
            ~awaiting_write:(int d.awaiting_write : int)
            ~issuing_read_request:(int d.issuing_read_request : int)
            ~issuing_write_request:(int d.issuing_write_request : int)
            ~read_response_finished:(int d.read_response_finished : int)
            ~write_response_finished:(int d.write_response_finished : int)
            ~incoming:(int d.incoming : int)
            ~incoming_write:(int d.incoming_write : int)
            ~incoming_need_to_write_back:(int d.incoming_need_to_write_back : int)
            ~incoming_read_hits:(int d.incoming_read_hits : int)
            ~incoming_write_hits:(int d.incoming_write_hits : int)
            ~read_requests:(int d.read_requests : int)
            ~read_responses:(int d.read_responses : int)
            ~write_requests:(int d.write_requests : int)
            ~write_responses:(int d.write_responses : int)
            ~read_request_valid:(int d.read_request_valid : int)
            ~raw_read_finishes:(int d.raw_read_finishes : int)
            ~memory_arvalid_cycles:(int d.memory_arvalid_cycles : int)
            ~memory_ar_handshakes:(int d.memory_ar_handshakes : int)
            ~memory_r_beats:(int d.memory_r_beats : int)
            ~memory_r_lasts:(int d.memory_r_lasts : int)
            ~total_cycles:(int d.total_cycles : int)
            ~locked_cycles:(int d.locked_cycles : int)]
    in
    let maybe_print_state remaining_cycles =
      match print_state_every_n_cycles with
      | Some num_cycles ->
        if remaining_cycles % num_cycles = 0
        then (
          match outputs.registers with
          | [ registers ] ->
            let registers =
              Cpu_with_dma_memory.Registers.map ~f:(fun t -> to_int_trunc !t) registers
            in
            print_s [%message "" ~_:(registers : int Cpu_with_dma_memory.Registers.t)];
            print_cache_debug "instruction_cache" outputs.instruction_cache;
            print_cache_debug "data_cache" outputs.data_cache
          | _ -> raise_s [%message "BUG: Can't print state"])
      | None -> ()
    in
    let rec loop_for cycles =
      if cycles = 0
      then ()
      else (
        Cyclesim.cycle sim;
        Video_emulator.cycle
          video_emulator
          ~video_data:!(outputs.video_out.video_data.vdata)
          ~video_signals:
            (Video_signals.Video_signals.map
               ~f:(fun t -> !t)
               outputs.video_out.video_signals);
        if to_bool !(outputs.data_out_valid)
        then
          current_output_state
          := Result_machine.on_byte !current_output_state (to_char !(outputs.data_out));
        maybe_print_state cycles;
        loop_for (cycles - 1))
    in
    printf "RECEIVED FROM CPU VIA DMA: \n";
    flush ();
    loop_for cycles;
    printf "\n";
    flush ();
    print_state ~include_ram:true
  ;;
end
