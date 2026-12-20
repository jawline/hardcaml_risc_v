(** One-instruction-in-flight pipeline stage wrapper.

    Takes a handshaking module (valid, ready on input and output) and maintains
    that there is at least one request in flight for this module (by masking
    out the successor valid until an output is released) and manages
    downstream buffering. *)
open! Core

open Hardcaml
open Signal

module type Module = sig
  module I : Interface.S
  module O : Interface.S

  val input_valid : Signal.t I.t -> Signal.t
  val map_input_valid : Signal.t I.t -> valid:Signal.t -> Signal.t I.t
  val output_valid : Signal.t O.t -> Signal.t
  val map_output_valid : Signal.t O.t -> valid:Signal.t -> Signal.t O.t

  (** When should the output data be cleared (not the valid signal). Useful for Write_back where the output is actually our register file. *)
  val output_clear : Signal.t I.t -> Signal.t

  (** When should the output data be registered, it can be conditional when the output is valid on details about the output. *)
  val output_reg_enable : Signal.t O.t -> Signal.t

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end

module Make (M : Module) = struct
  let input_valid = M.input_valid
  let output_valid = M.output_valid

  module I = struct
    type 'a t =
      { clock : 'a Clocking.t
      ; next_ready : 'a
      ; input : 'a M.I.t
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { ready : 'a
      ; output : 'a M.O.t
      ; raw_output : 'a M.O.t (** Used for pass through signals like memory access *)
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  let create scope (i : _ I.t) =
    let valid_reg_spec = Clocking.to_spec i.clock in
    let data_reg_spec = Clocking.to_spec_no_clear i.clock in
    let%hw out_valid = wire 1 in
    let%hw running = wire 1 in
    let%hw ready = ~:running &: (~:out_valid |: i.next_ready) in
    let%hw start_this_cycle = M.input_valid i.input &: ready in
    let raw_output =
      M.hierarchical scope (M.map_input_valid ~valid:start_this_cycle i.input)
    in
    let%hw inner_done = M.output_valid raw_output in
    let%hw active = start_this_cycle |: running in
    let%hw captured = active &: inner_done in
    let output_reg_enable = M.output_reg_enable raw_output in
    let output_clear = M.output_clear i.input in
    let output_registered =
      M.O.Of_signal.reg
        ~enable:(captured &: M.output_valid raw_output &: output_reg_enable)
        ~clear:output_clear
        data_reg_spec
        raw_output
    in
    let output = M.map_output_valid ~valid:out_valid output_registered in
    out_valid <-- reg valid_reg_spec (captured |: (out_valid &: ~:(i.next_ready)));
    running <-- reg valid_reg_spec (~:captured &: active);
    { O.ready; output; raw_output }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"one_in_flight" create input
  ;;
end
