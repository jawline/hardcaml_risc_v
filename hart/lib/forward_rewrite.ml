(** The forward rewrite stage: resolves source operands with [Forward_tracker]
    and registers the rewritten instruction on the way to Execute. *)
open! Core
open Hardcaml
open Signal

module Make
    (Hart_config : Hart_config_intf.S)
    (Registers : Registers_intf.S)
    (Decoded_instruction : Decoded_instruction_intf.M(Registers).S) =
struct
  module Forward_tracker = Forward_tracker.Make (Hart_config)

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; active_forwards :
          'a Forward_tracker.Active_forward.With_valid.t list [@length 3]
      ; next_ready : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"input$"]
  end

  module O = struct
    type 'a t =
      { ready : 'a
      ; instruction : 'a Decoded_instruction.With_valid.t
      }
    [@@deriving hardcaml ~rtlmangle:"$" ~rtlprefix:"output$"]
  end

  let create scope (i : _ I.t) =
    let stage_clock = Clocking.add_clear i.clock i.pipeline_clear in
    let decoded_instruction = i.instruction.value in
    let%hw issue_valid = wire 1 in
    let new_outstanding_forward =
      Forward_tracker.Outstanding_forward.With_valid.Of_signal.wires ()
    in
    let issue_advance = issue_valid &: i.next_ready in
    let forward_tracker =
      Forward_tracker.hierarchical
        scope
        { Forward_tracker.I.clock = i.clock
        ; pipeline_clear = i.pipeline_clear
        ; active_forwards = i.active_forwards
        ; new_outstanding_forward
        ; issue_advance
        ; source_args =
            [ { valid = decoded_instruction.uses_rs1
              ; value =
                  { Forward_tracker.Source_arg.register = decoded_instruction.argument_1
                  ; index = decoded_instruction.rs1_index
                  }
              }
            ; { valid = decoded_instruction.uses_rs2
              ; value =
                  { Forward_tracker.Source_arg.register = decoded_instruction.argument_2
                  ; index = decoded_instruction.rs2_index
                  }
              }
            ]
        }
    in
    let source_args_with_forwarding = forward_tracker.source_args in
    let source_args_are_current = forward_tracker.source_args_are_current in
    let forwarded_instruction =
      { decoded_instruction with
        argument_1 = (List.nth_exn source_args_with_forwarding 0).register
      ; argument_2 = (List.nth_exn source_args_with_forwarding 1).register
      }
    in
    let issue_ready = ~:issue_valid |: i.next_ready in
    let issue_accept =
      i.instruction.valid &: source_args_are_current &: issue_ready
    in
    let issue_valid_next =
      mux2 issue_accept vdd (mux2 (issue_valid &: i.next_ready) gnd issue_valid)
    in
    issue_valid <-- reg ~clear_to:gnd (Clocking.to_spec stage_clock) issue_valid_next;
    let issue_instruction =
      Decoded_instruction.Of_signal.reg
        ~enable:issue_accept
        (Clocking.to_spec stage_clock)
        forwarded_instruction
    in
    Forward_tracker.Outstanding_forward.With_valid.Of_signal.assign
      new_outstanding_forward
      { valid = issue_accept &: decoded_instruction.will_set_rd
      ; value = { index = decoded_instruction.rd }
      };
    { O.ready = issue_ready &: source_args_are_current
    ; instruction = { With_valid.valid = issue_valid; value = issue_instruction }
    }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"forward_rewrite" create input
  ;;
end
