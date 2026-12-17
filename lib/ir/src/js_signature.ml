open! Import

module Shape = struct
  type t =
    | Value
    | Fn of
        { args : t list
        ; unit_arg : bool
        ; ret : t
        }
  [@@deriving sexp_of, equal, compare, hash]
end

type t =
  { arity : int
  ; unit_arg : bool
  ; arg_shapes : Shape.t list
  }
[@@deriving sexp_of, equal, compare, hash]

let is_unit ty =
  match Type.canonical_ty ty with
  | TCon (name, []) ->
    (match Builtin_type.find name with
     | Some { kind = Unit; _ } -> true
     | Some _ | None -> false)
  | _ -> false
;;

let arrows seen ty =
  let rec go seen ty acc =
    match ty with
    | Type.TVar { id; state = Link target; _ } ->
      if Set.mem seen id
      then seen, List.rev acc, ty
      else go (Set.add seen id) target acc
    | Type.TArrow (arg, res, _) -> go seen res (arg :: acc)
    | _ -> seen, List.rev acc, ty
  in
  go seen ty []
;;

let rec shape_of_type seen ty =
  match arrows seen ty with
  | _, [], _ -> Shape.Value
  | seen, args, result ->
    let unit_arg =
      match args with
      | [ arg ] -> is_unit arg
      | _ -> false
    in
    let args = List.map args ~f:(shape_of_type seen) in
    let ret = shape_of_type seen result in
    Shape.Fn { args; unit_arg; ret }
;;

let of_type ty =
  let seen, args, _result = arrows Int.Set.empty ty in
  let arity = List.length args in
  let unit_arg =
    match args with
    | [ arg ] -> is_unit arg
    | _ -> false
  in
  let arg_shapes = List.map args ~f:(shape_of_type seen) in
  { arity; unit_arg; arg_shapes }
;;
