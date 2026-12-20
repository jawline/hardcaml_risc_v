open! Core
open Hardcaml
open Signal

module Make (Hart_config : Hart_config_intf.S) = struct
  let register_width = Register_width.bits Hart_config.register_width

  module I = struct
    type 'a t =
      { pc : 'a [@bits register_width]
      ; lhs : 'a [@bits register_width]
      ; rhs : 'a [@bits register_width]
      ; op : 'a Funct3.Branch.Onehot.t
      ; branch_offset : 'a [@bits register_width]
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  module O = struct
    type 'a t =
      { new_pc : 'a [@bits register_width]
      ; branch : 'a
      }
    [@@deriving hardcaml ~rtlmangle:"$"]
  end

  let create (_scope : Scope.t) ({ I.pc; op; lhs; rhs; branch_offset } : _ I.t) =
    let branch_when ~key ~f =
      [ { With_valid.valid = Funct3.Branch.Onehot.valid op key &: f lhs rhs
        ; value = pc +: branch_offset
        }
      ; { With_valid.valid = Funct3.Branch.Onehot.valid op key &: ~:(f lhs rhs)
        ; value = pc +:. 4
        }
      ]
    in
    let conditions =
      [ Funct3.Branch.Beq, ( ==: )
      ; Funct3.Branch.Bne, ( <>: )
      ; Funct3.Branch.Blt, ( <+ )
      ; Funct3.Branch.Bge, ( >=+ )
      ; Funct3.Branch.Bltu, ( <: )
      ; Funct3.Branch.Bgeu, ( >=: )
      ]
    in
    let all_options_with_valid =
      List.concat_map conditions ~f:(fun (key, f) -> branch_when ~key ~f)
    in
    let branch =
      List.map conditions ~f:(fun (key, f) ->
        Funct3.Branch.Onehot.valid op key &: f lhs rhs)
      |> List.reduce_exn ~f:( |: )
    in
    { O.new_pc = onehot_select all_options_with_valid; branch }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"branch" create input
  ;;
end
