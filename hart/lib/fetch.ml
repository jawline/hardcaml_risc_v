open! Core
open Hardcaml
open Hardcaml_memory_controller
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Memory : Memory_bus_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  let register_width = Register_width.bits Hart_config.register_width
  let max_queued_instructions = 32
  let counter_width = address_bits_for (max_queued_instructions + 1)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; registers : 'a Registers.For_writeback.t
      ; memory_capacity : 'a [@bits register_width]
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
      ; predicted_successor : 'a [@bits register_width]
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
        ~jump_redirect
        ~jump_target
        ~request_accepted
        ~fetch_pc
    =
    mux2
      clear
      registers.pc
      (mux2
         jump_redirect
         jump_target
         (mux2 request_accepted (fetch_pc +:. 4) fetch_pc))
  ;;

  let live_response ~discard_count ~pending_empty ~response_valid =
    let stale = response_valid &: (discard_count <>:. 0) in
    response_valid &: ~:stale &: ~:pending_empty
  ;;

  let create
        (scope : Scope.t)
        ({ I.clock
         ; pipeline_clear
         ; registers
         ; memory_capacity
         ; rd
         ; read_bus
         ; read_response
         } :
          _ I.t)
    =
    let pipeline_clock = Clocking.add_clear clock pipeline_clear in
    let%hw occupied = wire counter_width in
    let%hw outgoing_request = wire 1 in
    let%hw response_write = wire 1 in
    let%hw discarding = wire 1 in
    let%hw jump_redirect = wire 1 in
    let%hw jump_target = wire register_width in
    let fetch_pc =
      Clocking.reg_fb_no_clear clock ~width:register_width ~f:(fun fetch_pc ->
        next_fetch_pc
          ~clear:pipeline_clear
          ~registers
          ~jump_redirect
          ~jump_target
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
    let response_instruction = read_response.value.read_data in
    let response_pc = request_pc_fifo.q in
    let response_opcodes =
      Decoded_instruction.Opcodes.decode scope response_instruction
    in
    let align_halfword x = concat_msb [ drop_bottom ~width:1 x; zero 1 ] in
    let register_file = Registers.For_writeback.to_registers registers in
    let response_rs1 =
      mux (Instruction_parts.rs1 response_instruction) register_file.general
    in
    let jal_target =
      align_halfword
        (response_pc
        +: Instruction_parts.j_immediate ~width:register_width response_instruction)
    in
    let jalr_target =
      align_halfword
        (response_rs1
        +: Instruction_parts.i_immediate ~width:register_width response_instruction)
    in
    let branch_target =
      align_halfword
        (response_pc
        +: Instruction_parts.b_immediate ~width:register_width response_instruction)
    in
    (* Static branch prediction: backward branches are predicted taken,
       forward branches are predicted not taken. *)
    let predict_taken_branch =
      response_opcodes.is_branch &: (branch_target <: response_pc)
    in
    let response_jump_target =
      mux2
        response_opcodes.is_jal
        jal_target
        (mux2 response_opcodes.is_jalr jalr_target branch_target)
    in
    let response_is_redirect =
      response_opcodes.is_jal
      |: response_opcodes.is_jalr
      |: predict_taken_branch
    in
    (* Do not issue speculative fetches for an out-of-range target. The
       memory controller stalls bad reads, which would otherwise block the
       request queue and prevent recovery from a stale prediction. *)
    let response_take_jump =
      response_is_redirect &: (response_jump_target <: memory_capacity)
    in
    let response_predicted_successor =
      mux2 response_take_jump response_jump_target (response_pc +:. 4)
    in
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
          mux2
            pipeline_clear
            outstanding_requests_in_flight
            (mux2 jump_redirect outstanding_requests_in_flight normal_update))
    in
    discarding <-- (discard_count <>:. 0);
    let live_response =
      live_response ~discard_count ~pending_empty ~response_valid:read_response.valid
    in
    response_write <-- (live_response &: ~:pipeline_clear);
    jump_redirect <-- (response_write &: response_take_jump);
    jump_target <-- response_jump_target;
    let fetch_fifo =
      create_fifo
        ~clock:pipeline_clock.clock
        ~clear:pipeline_clock.clear
        ~wr:response_write
        ~rd
        ~d:
          (concat_msb
             [ response_predicted_successor
             ; request_pc_fifo.q
             ; sel_bottom ~width:32 read_response.value.read_data
             ])
    in
    let instr_empty = fetch_fifo.empty in
    let request_valid =
      request_valid ~clear:pipeline_clear ~occupied ~pending ~discard_count
      &: ~:jump_redirect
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
    ; pc = sel_bottom ~width:32 (drop_bottom ~width:32 fetch_fifo.q)
    ; predicted_successor = drop_bottom ~width:64 fetch_fifo.q
    ; empty = fetch_fifo.empty
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"fetch" create input
  ;;
end
