open! Import

type t =
  { arity : int
  ; unit_arg : bool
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

let arrows ty =
  let rec go seen ty acc =
    match ty with
    | Type.TVar { id; state = Link target; _ } ->
      if Set.mem seen id
      then List.rev acc, ty
      else go (Set.add seen id) target acc
    | Type.TArrow (arg, res, _) -> go seen res (arg :: acc)
    | _ -> List.rev acc, ty
  in
  go Int.Set.empty ty []
;;

let of_type ty =
  let args, _result = arrows ty in
  let arity = List.length args in
  let unit_arg =
    match args with
    | [ arg ] -> is_unit arg
    | _ -> false
  in
  { arity; unit_arg }
;;
