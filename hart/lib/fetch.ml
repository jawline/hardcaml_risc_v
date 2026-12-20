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
  let fetch_queue_capacity = 4
  let max_outstanding_requests = 4
  let pending_queue_capacity = max_outstanding_requests
  let counter_width = 8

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

  let create
        (scope : Scope.t)
        ({ I.clock; clear; registers; rd; read_bus; read_response } : _ I.t)
    =
    let reg_spec_with_clear = Clocking.to_spec clock in
    let reg_spec_no_clear = Clocking.to_spec_no_clear clock in
    let%hw fetch_pc = wire register_width in
    let%hw recovering = wire 1 in
    let%hw response_valid = read_response.valid in
    let%hw request_accepted = wire 1 in
    let%hw request_pc_rd = wire 1 in
    let%hw queue_wr = wire 1 in
    (* PCs of accepted requests, in the order the memory controller will
       respond to them. *)
    let%hw request_pc = mux2 recovering registers.pc fetch_pc in
    let request_pc_fifo =
      Fifo.create
        ~showahead:true
        ~clock:clock.clock
        ~clear
        ~capacity:pending_queue_capacity
        ~wr:request_accepted
        ~d:request_pc
        ~rd:request_pc_rd
        ()
    in
    let fetch_fifo =
      Fifo.create
        ~showahead:true
        ~clock:clock.clock
        ~clear
        ~capacity:fetch_queue_capacity
        ~wr:queue_wr
        ~d:
          (concat_msb
             [ request_pc_fifo.q; sel_bottom ~width:32 read_response.value.read_data ])
        ~rd
        ()
    in
    let%hw pending_empty = request_pc_fifo.empty in
    let%hw pending_used = uresize ~width:counter_width request_pc_fifo.used in
    let%hw instr_empty = fetch_fifo.empty in
    let%hw instr_used = uresize ~width:counter_width fetch_fifo.used in
    let%hw discard_count = wire counter_width in
    (* Responses arrive in order. If there are stale responses left over from
       a clear, consume those before pairing responses with the current
       pending request PCs. *)
    let%hw stale_pending = discard_count <>:. 0 in
    let%hw stale_response = response_valid &: stale_pending in
    let%hw pending_response = response_valid &: ~:stale_pending &: ~:pending_empty in
    let%hw response_consumes = stale_response |: pending_response in
    queue_wr <-- (pending_response &: ~:clear);
    request_pc_rd <-- (pending_response &: ~:clear);
    (* On clear, every request still in flight (both already-stale responses
       and requests from the current path) becomes stale. A response arriving
       in the same cycle is consumed/dropped now. *)
    let%hw total_inflight = discard_count +: pending_used in
    let%hw total_minus_response =
      total_inflight -: uextend ~width:counter_width response_consumes
    in
    let%hw discard_normal = mux2 stale_response (discard_count -:. 1) discard_count in
    let%hw discard_next = mux2 clear total_minus_response discard_normal in
    discard_count <-- reg reg_spec_with_clear discard_next;
    (* Look ahead by issuing new reads while earlier responses are still in
       flight. Bound both the fetch queue occupancy and the total number of
       outstanding memory requests so neither FIFO can overflow and stale
       responses remain bounded. *)
    let%hw rd_effective = rd &: ~:instr_empty in
    let%hw new_path_total = instr_used +: pending_used in
    let%hw new_path_after_rd =
      new_path_total -: uextend ~width:counter_width rd_effective
    in
    let%hw request_valid =
      ~:clear
      &: ~:(request_pc_fifo.full)
      &: (new_path_after_rd <:. fetch_queue_capacity)
      &: (total_minus_response <:. max_outstanding_requests)
    in
    request_accepted <-- (request_valid &: read_bus.ready);
    let%hw fetch_pc_next =
      mux2 request_accepted (request_pc +:. 4) fetch_pc
    in
    fetch_pc <-- reg ~clear reg_spec_no_clear fetch_pc_next;
    recovering
    <-- reg
          reg_spec_no_clear
          (mux2 clear vdd (mux2 request_accepted gnd recovering));
    { O.read_bus =
        { Memory.Read_bus.Source.valid = request_valid
        ; data = { address = (Memory.byte_address_to_memory_address request_pc).value }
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
