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
    let conditions =
      [ Funct3.Branch.Beq, ( ==: )
      ; Funct3.Branch.Bne, ( <>: )
      ; Funct3.Branch.Blt, ( <+ )
      ; Funct3.Branch.Bge, ( >=+ )
      ; Funct3.Branch.Bltu, ( <: )
      ; Funct3.Branch.Bgeu, ( >=: )
      ]
    in
    let branch =
      List.map conditions ~f:(fun (key, f) ->
        Funct3.Branch.Onehot.valid op key &: f lhs rhs)
      |> List.reduce_exn ~f:( |: )
    in
    let keep signal =
      Signal.add_attribute signal (Rtl_attribute.Vivado.dont_touch true)
    in
    (* We keep to avoid vivado incorrectly optimizing into pc + (0 | 4) *)
    let target_pc = keep (pc +: branch_offset) in
    let fallthrough_pc = keep (pc +:. 4) in
    let next_pc = mux2 branch target_pc fallthrough_pc in
    { O.new_pc = next_pc; branch }
  ;;

  let hierarchical (scope : Scope.t) (input : Signal.t I.t) =
    let module H = Hierarchy.In_scope (I) (O) in
    H.hierarchical ~scope ~name:"branch" create input
  ;;
end
