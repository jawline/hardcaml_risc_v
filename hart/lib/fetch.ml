open! Core
open Hardcaml
open Hardcaml_memory_controller
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S) =
struct
  let register_width = Register_width.bits Hart_config.register_width
  let max_queued_instructions = 4
  let counter_width = address_bits_for (max_queued_instructions + 1)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; clear : 'a
      ; registers : 'a Registers.For_writeback.t
      ; rd : 'a
      ; read_bus : 'a Memory.Read_bus.Dest.t
      ; read_response : 'a Memory.Read_response.With_valid.t
      }
    [@@deriving hardcaml]
  end

  module O = struct
    type 'a t =
      { read_bus : 'a Memory.Read_bus.Source.t
      ; instruction : 'a [@bits 32]
      ; pc : 'a [@bits register_width]
      ; empty : 'a
      }
    [@@deriving hardcaml]
  end

  let create_fifo = Fifo.create ~showahead:true () ~capacity:max_queued_instructions

  let create_counter ~(clocking : Signal.t Clocking.t) ~width ~inc ~dec =
    let inc = uextend ~width inc in
    let dec = uextend ~width dec in
    Clocking.reg_fb clocking ~width ~clear_to:(zero width) ~f:(fun count ->
      count +: inc -: dec |> sel_bottom ~width)
  ;;

  let request_valid ~clear ~occupied ~in_flight =
    ~:clear
    &: (occupied <:. max_queued_instructions)
    &: (in_flight <:. max_queued_instructions)
  ;;

  let next_fetch_pc
        ~clear
        ~(registers : Signal.t Registers.For_writeback.t)
        ~request_accepted
        ~fetch_pc
    =
    mux2 clear registers.pc (mux2 request_accepted (fetch_pc +:. 4) fetch_pc)
  ;;

  let classify_response ~discard_count ~pending_empty ~response_valid =
    let stale = response_valid &: (discard_count <>:. 0) in
    let live = response_valid &: ~:stale &: ~:pending_empty in
    stale, live
  ;;

  let next_discard_count
        ~clear
        ~in_flight
        ~discard_count
        ~stale_response
        ~response_consumes
    =
    let discard_normal = mux2 stale_response (discard_count -:. 1) discard_count in
    let in_flight_after_response = mux2 response_consumes (in_flight -:. 1) in_flight in
    mux2 clear in_flight_after_response discard_normal
  ;;

  let create
        (scope : Scope.t)
        ({ I.clock; clear; registers; rd; read_bus; read_response } : _ I.t)
    =
    let pipeline_clock = Clocking.add_clear clock clear in
    let%hw occupied = wire counter_width in
    let%hw in_flight = wire counter_width in
    let%hw discard_count = wire counter_width in
    let request_valid = request_valid ~clear ~occupied ~in_flight in
    let request_accepted = request_valid &: read_bus.ready in
    let fetch_pc =
      Clocking.reg_fb_no_clear clock ~width:register_width ~f:(fun fetch_pc ->
        next_fetch_pc ~clear ~registers ~request_accepted ~fetch_pc)
    in
    (* ---- Response classification and response FIFOs ---- *)
    let pending_empty = wire 1 in
    let stale_response, live_response =
      classify_response ~discard_count ~pending_empty ~response_valid:read_response.valid
    in
    let response_consumes = stale_response |: live_response in
    let response_write = live_response &: ~:clear in
    let request_pc_fifo =
      create_fifo
        ~clock:clock.clock
        ~clear
        ~wr:request_accepted
        ~rd:response_write
        ~d:fetch_pc
    in
    pending_empty <-- request_pc_fifo.empty;
    let fetch_fifo =
      create_fifo
        ~clock:clock.clock
        ~clear
        ~wr:response_write
        ~rd
        ~d:
          (concat_msb
             [ request_pc_fifo.q; sel_bottom ~width:32 read_response.value.read_data ])
    in
    let instr_empty = fetch_fifo.empty in
    let rd_effective = rd &: ~:instr_empty in
    occupied
    <-- create_counter
          ~clocking:pipeline_clock
          ~width:counter_width
          ~inc:request_accepted
          ~dec:rd_effective;
    in_flight
    <-- create_counter
          ~clocking:clock
          ~width:counter_width
          ~inc:request_accepted
          ~dec:read_response.valid;
    let discard_next =
      next_discard_count
        ~clear
        ~in_flight
        ~discard_count
        ~stale_response
        ~response_consumes
    in
    discard_count <-- Clocking.reg clock ~clear_to:(zero counter_width) discard_next;
    { O.read_bus =
        { Memory.Read_bus.Source.valid = request_valid
        ; data = { address = (Memory.byte_address_to_memory_address fetch_pc).value }
        }
    ; instruction = sel_bottom ~width:32 fetch_fifo.q
    ; pc = drop_bottom ~width:32 fetch_fifo.q
    ; empty = fetch_fifo.empty
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"fetch" create input
  ;;
end
