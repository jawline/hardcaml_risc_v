open! Core
open Hardcaml

module Make (Hart_config : Hart_config_intf.S) : sig
  module Active_forward : sig
    type 'a t =
      { register : 'a [@bits Register_width.bits Hart_config.register_width]
      ; index : 'a [@bits address_bits_for Hart_config.num_registers]
      ; set_rd : 'a
      ; advance : 'a
      }
    [@@deriving hardcaml]

    module With_valid : With_valid.Wrap.S with type 'a value = 'a t
  end

  module Source_arg : sig
    type 'a t =
      { register : 'a [@bits Register_width.bits Hart_config.register_width]
      ; index : 'a [@bits address_bits_for Hart_config.num_registers]
      }
    [@@deriving hardcaml]

    module With_valid : With_valid.Wrap.S with type 'a value = 'a t
  end

  module Outstanding_forward : sig
    type 'a t = { index : 'a [@bits address_bits_for Hart_config.num_registers] }
    [@@deriving hardcaml]

    module With_valid : With_valid.Wrap.S with type 'a value = 'a t
  end

  module I : sig
    type 'a t =
      { clock : 'a Clocking.t
      ; pipeline_clear : 'a
      ; active_forwards : 'a Active_forward.With_valid.t list [@length 3]
      ; new_outstanding_forward : 'a Outstanding_forward.With_valid.t
      ; issue_advance : 'a
      ; source_args : 'a Source_arg.With_valid.t list [@length 2]
      }
    [@@deriving hardcaml]
  end

  module O : sig
    type 'a t =
      { source_args : 'a Source_arg.t list [@length 2]
      ; source_args_are_current : 'a
      }
    [@@deriving hardcaml]
  end

  val hierarchical : Scope.t -> Signal.t I.t -> Signal.t O.t
end
