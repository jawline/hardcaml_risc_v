open! Core
open Hardcaml
open Signal

module Make (Hart_config : Hart_config_intf.S) = struct
  let register_width = Register_width.bits Hart_config.register_width
  let register_index_width = address_bits_for Hart_config.num_registers

  module Active_forward = struct
    module T = struct
      type 'a t =
        { register : 'a [@bits register_width]
        ; index : 'a [@bits register_index_width]
        ; set_rd : 'a
        ; advance : 'a
        }
      [@@deriving hardcaml]
    end

    include T
    module With_valid = With_valid.Wrap.Make (T)
  end

  module Source_arg = struct
    module T = struct
      type 'a t =
        { register : 'a [@bits register_width]
        ; index : 'a [@bits register_index_width]
        }
      [@@deriving hardcaml]
    end

    include T
    module With_valid = With_valid.Wrap.Make (T)
  end

  module Outstanding_forward = struct
    module T = struct
      type 'a t = { index : 'a [@bits register_index_width] } [@@deriving hardcaml]
    end

    include T
    module With_valid = With_valid.Wrap.Make (T)
  end

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; active_forwards : 'a Active_forward.With_valid.t list [@length 3]
      ; new_outstanding_forward : 'a Outstanding_forward.With_valid.t
      ; issue_advance : 'a
      ; source_args : 'a Source_arg.With_valid.t list [@length 2]
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"input$"]
  end

  module O = struct
    type 'a t =
      { source_args : 'a Source_arg.t list [@length 2]
      ; source_args_are_current : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"output$"]
  end

  let create (scope : Scope.t) (i : _ I.t) =
    let pipeline_clear = i.pipeline_clear in
    let clock = Clocking.add_clear i.clock pipeline_clear in
    let spec = Clocking.to_spec clock in
    let execute_active = List.nth_exn i.active_forwards 0 in
    let memory_active = List.nth_exn i.active_forwards 1 in
    let write_back_active = List.nth_exn i.active_forwards 2 in
    let active_forwards =
      List.map i.active_forwards ~f:(fun active_forward ->
        let active_forward =
          { active_forward with valid = active_forward.valid &: ~:pipeline_clear }
        in
        Active_forward.With_valid.Of_signal.cut_through_reg
          spec
          ~enable:active_forward.valid
          active_forward)
    in
    (* Retain the last few committed writes in retire order.  A decoded
       instruction can be held behind a long memory stall while older produces
       retire and overwrite the per-stage forwarding slots. *)
    let committed = write_back_active in
    let commit_write =
      committed.valid
      &: committed.value.set_rd
      &: (committed.value.index <>:. 0)
      &: ~:pipeline_clear
    in
    (* At most four instructions can be ahead of an instruction sitting in
       Decode: issue, Execute, Memory, and WriteBack. *)
    let committed_history_length = 4 in
    let committed_forwards =
      List.init committed_history_length ~f:Fn.id
      |> List.fold
           ~init:([], committed)
           ~f:(fun (slots, previous) _ ->
             let slot =
               Active_forward.With_valid.Of_signal.reg ~enable:commit_write spec previous
             in
             slot :: slots, slot)
      |> fst
      |> List.rev
    in
    let execute_available = execute_active.valid &: ~:pipeline_clear in
    let memory_available = memory_active.valid &: ~:pipeline_clear in
    let write_back_available = write_back_active.valid &: ~:pipeline_clear in
    let execute_advance = execute_active.value.advance &: ~:pipeline_clear in
    let memory_advance = memory_active.value.advance &: ~:pipeline_clear in
    let write_back_advance = write_back_active.value.advance &: ~:pipeline_clear in
    let issue_advance = i.issue_advance &: ~:pipeline_clear in
    let%hw issue_pending_valid = wire 1 in
    let%hw issue_pending_index = wire register_index_width in
    let%hw execute_pending_valid = wire 1 in
    let%hw execute_pending_index = wire register_index_width in
    let%hw memory_pending_valid = wire 1 in
    let%hw memory_pending_index = wire register_index_width in
    let%hw write_back_pending_valid = wire 1 in
    let%hw write_back_pending_index = wire register_index_width in
    let new_outstanding_valid = i.new_outstanding_forward.valid &: ~:pipeline_clear in
    let issue_pending_valid_next =
      mux2
        new_outstanding_valid
        vdd
        (mux2 issue_advance gnd issue_pending_valid)
    in
    let issue_pending_index_next =
      mux2
        new_outstanding_valid
        i.new_outstanding_forward.value.index
        issue_pending_index
    in
    let execute_result_ready = execute_available &: execute_active.value.set_rd in
    let execute_pending_valid_next =
      mux2
        issue_advance
        issue_pending_valid
        (mux2 (execute_result_ready |: execute_advance) gnd execute_pending_valid)
    in
    let execute_pending_index_next =
      mux2 issue_advance issue_pending_index execute_pending_index
    in
    let execute_moves_to_memory =
      execute_advance
      &: ~:(execute_active.value.set_rd)
      &: execute_pending_valid
    in
    let memory_result_ready = memory_available &: memory_active.value.set_rd in
    let memory_pending_valid_next =
      mux2
        execute_advance
        execute_moves_to_memory
        (mux2 (memory_result_ready |: memory_advance) gnd memory_pending_valid)
    in
    let memory_pending_index_next =
      mux2 execute_advance execute_pending_index memory_pending_index
    in
    let memory_moves_to_write_back =
      memory_advance
      &: ~:(memory_active.value.set_rd)
      &: memory_pending_valid
    in
    let write_back_result_ready =
      write_back_available &: write_back_active.value.set_rd
    in
    let write_back_pending_valid_next =
      mux2
        memory_advance
        memory_moves_to_write_back
        (mux2
           (write_back_result_ready |: write_back_advance)
           gnd
           write_back_pending_valid)
    in
    let write_back_pending_index_next =
      mux2 memory_advance memory_pending_index write_back_pending_index
    in
    issue_pending_valid <-- reg ~clear_to:gnd spec issue_pending_valid_next;
    issue_pending_index
    <-- reg ~clear_to:(zero register_index_width) spec issue_pending_index_next;
    execute_pending_valid
    <-- reg ~clear_to:gnd spec execute_pending_valid_next;
    execute_pending_index
    <-- reg ~clear_to:(zero register_index_width) spec execute_pending_index_next;
    memory_pending_valid
    <-- reg ~clear_to:gnd spec memory_pending_valid_next;
    memory_pending_index
    <-- reg ~clear_to:(zero register_index_width) spec memory_pending_index_next;
    write_back_pending_valid
    <-- reg ~clear_to:gnd spec write_back_pending_valid_next;
    write_back_pending_index
    <-- reg ~clear_to:(zero register_index_width) spec write_back_pending_index_next;
    let issue_pending_blocking = issue_pending_valid &: (issue_pending_index <>:. 0) in
    let execute_pending_blocking =
      execute_pending_valid
      &: ~:execute_result_ready
      &: (execute_pending_index <>:. 0)
    in
    let memory_pending_blocking =
      memory_pending_valid
      &: ~:memory_result_ready
      &: (memory_pending_index <>:. 0)
    in
    let write_back_pending_blocking =
      write_back_pending_valid
      &: ~:write_back_result_ready
      &: (write_back_pending_index <>:. 0)
    in
    let source_args =
      List.map i.source_args ~f:(fun (source_arg : _ Source_arg.With_valid.t) ->
        let unchanged = source_arg.value.register in
        let index = source_arg.value.index in
        let replacement =
          (* Apply oldest to newest so newer entries override older ones. *)
          List.fold
            (List.rev (active_forwards @ committed_forwards))
            ~init:unchanged
            ~f:(fun fallback (active_forward : _ Active_forward.With_valid.t) ->
              let matches =
                source_arg.valid
                &: active_forward.valid
                &: active_forward.value.set_rd
                &: (active_forward.value.index <>:. 0)
                &: (active_forward.value.index ==: index)
              in
              mux2 matches active_forward.value.register fallback)
        in
        { Source_arg.register = replacement; index })
    in
    let source_args_are_current =
      List.fold
        i.source_args
        ~init:vdd
        ~f:(fun all_current (source_arg : _ Source_arg.With_valid.t) ->
          let index = source_arg.value.index in
          let pending_match =
            (issue_pending_blocking &: (issue_pending_index ==: index))
            |: (execute_pending_blocking &: (execute_pending_index ==: index))
            |: (memory_pending_blocking &: (memory_pending_index ==: index))
            |: (write_back_pending_blocking &: (write_back_pending_index ==: index))
          in
          all_current &: (~:(source_arg.valid) |: ~:pending_match))
    in
    { O.source_args; source_args_are_current }
  ;;

  let hierarchical scope (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"forward_tracker" create input
  ;;
end
