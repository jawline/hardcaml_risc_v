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
  let max_queued_instructions = 10 (* Two filled piplines *)
  let counter_width = address_bits_for (max_queued_instructions + 1)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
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

  let request_valid ~clear ~occupied ~pending ~discard_count =
    ~:clear
    &: (discard_count ==:. 0)
    &: (occupied <:. max_queued_instructions)
    &: (pending <:. max_queued_instructions)
  ;;

  let next_fetch_pc
        ~clear
        ~(registers : Signal.t Registers.For_writeback.t)
        ~request_accepted
        ~fetch_pc
    =
    mux2 clear registers.pc (mux2 request_accepted (fetch_pc +:. 4) fetch_pc)
  ;;

  let live_response ~discard_count ~pending_empty ~response_valid =
    let stale = response_valid &: (discard_count <>:. 0) in
    response_valid &: ~:stale &: ~:pending_empty
  ;;

  let create
        (scope : Scope.t)
        ({ I.clock; pipeline_clear; registers; rd; read_bus; read_response } : _ I.t)
    =
    let pipeline_clock = Clocking.add_clear clock pipeline_clear in
    let%hw occupied = wire counter_width in
    let%hw outgoing_request = wire 1 in
    let%hw response_write = wire 1 in
    let%hw discarding = wire 1 in
    let fetch_pc =
      Clocking.reg_fb_no_clear clock ~width:register_width ~f:(fun fetch_pc ->
        next_fetch_pc
          ~clear:pipeline_clear
          ~registers
          ~request_accepted:outgoing_request
          ~fetch_pc)
    in
    let request_pc_fifo =
      create_fifo
        ~clock:clock.clock
        ~clear:clock.clear
        ~wr:outgoing_request
        ~rd:read_response.valid
        ~d:fetch_pc
    in
    let pending_empty = request_pc_fifo.empty in
    let pending = uresize ~width:counter_width request_pc_fifo.used in
    let discard_count =
      Clocking.reg_fb
        clock
        ~width:counter_width
        ~clear_to:(zero counter_width)
        ~enable:(read_response.valid |: pipeline_clear)
        ~f:(fun discard_count ->
          let outstanding_requests_in_flight =
            pending -: uextend ~width:counter_width read_response.valid
          in
          let normal_update =
            mux2 (discard_count <>:. 0) (discard_count -:. 1) discard_count
          in
          mux2 pipeline_clear outstanding_requests_in_flight normal_update)
    in
    discarding <-- (discard_count <>:. 0);
    let live_response =
      live_response ~discard_count ~pending_empty ~response_valid:read_response.valid
    in
    response_write <-- (live_response &: ~:pipeline_clear);
    let fetch_fifo =
      create_fifo
        ~clock:pipeline_clock.clock
        ~clear:pipeline_clock.clear
        ~wr:response_write
        ~rd
        ~d:
          (concat_msb
             [ request_pc_fifo.q; sel_bottom ~width:32 read_response.value.read_data ])
    in
    let instr_empty = fetch_fifo.empty in
    let request_valid =
      request_valid ~clear:pipeline_clear ~occupied ~pending ~discard_count
    in
    outgoing_request <-- (request_valid &: read_bus.ready);
    let rd_effective = rd &: ~:instr_empty in
    occupied
    <-- create_counter
          ~clocking:pipeline_clock
          ~width:counter_width
          ~inc:outgoing_request
          ~dec:rd_effective;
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
