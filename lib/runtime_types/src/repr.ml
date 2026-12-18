open! Import

module Frame = struct
  module Held = struct
    type 'repr t =
      | Value of 'repr
      | Cell
      | Instance of 'repr
      | Static
    [@@deriving sexp_of]
  end

  type 'repr t =
    { held : 'repr Held.t list
    ; layout : Frame_decl.Layout.t
    ; cases : (Frame_decl.Case.t * int list) list
    }
  [@@deriving sexp_of]
end

type t =
  | Scalar of
      { scalar : Shape.Scalar.t
      ; valid : (int * int) option
      }
  | Unit
  | Ptr
  | Tuple of t list
  | Record of t list
  | Variant of t list list
  | Structural_variant of t list
  | Var of Type.Id.t
  | Row of Type.Id.t
  | Maybe of
      { presence : Type.Id.t
      ; repr : t
      }
  | Frame of t Frame.t
  | Declared of
      { id : int
      ; repr : t
      }
[@@deriving sexp_of]

let memo_declared memo ~id ~f = Hashtbl.find_or_add memo id ~default:f
let struct_ fields = Shape.Struct { repr = Default; fields }
let union cases = Shape.Union { repr = Default; cases }

let rec to_shape shapes repr =
  let to_shape = to_shape shapes in
  match repr with
  | Scalar { scalar; valid } -> Shape.Scalar { scalar; valid }
  | Unit -> struct_ []
  | Ptr -> Ptr
  | Tuple fields | Record fields -> struct_ (List.map fields ~f:to_shape)
  | Variant cases ->
    union (List.map cases ~f:(fun args -> struct_ (List.map args ~f:to_shape)))
  | Structural_variant cases ->
    union (List.map cases ~f:(fun payload -> struct_ [ to_shape payload ]))
  | Declared { id; repr } ->
    memo_declared shapes ~id ~f:(fun () -> to_shape repr)
  | Var _ | Row _ | Maybe _ ->
    raise_s [%message "Repr.to_shape: an open repr" (repr : t)]
  | Frame { held; layout = _; cases } ->
    let held = Array.of_list held in
    let stored index : Shape.t option =
      match held.(index) with
      | Frame.Held.Value repr | Instance repr -> Some (to_shape repr)
      | Cell -> Some Ptr
      | Static -> None
    in
    struct_
      [ Ptr
      ; union
          (List.map cases ~f:(fun (_, indices) ->
             struct_ (List.filter_map indices ~f:stored)))
      ]
;;
