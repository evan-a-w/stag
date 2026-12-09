open! Import

type t =
  | Stag_type
  | Type_ref
  | Constructor_ref
  | Field_ref
  | Value_ref
  | Module_ref
  | Sealed_expr
  | List
  | Option
[@@deriving compare, equal, hash, sexp_of, enumerate]

let canonical_name = function
  | Stag_type -> Prelude_name.Stag.Type.t
  | Type_ref -> Prelude_name.Stag.Type_ref.t
  | Constructor_ref -> Prelude_name.Stag.Constructor_ref.t
  | Field_ref -> Prelude_name.Stag.Field_ref.t
  | Value_ref -> Prelude_name.Stag.Value_ref.t
  | Module_ref -> Prelude_name.Stag.Module_ref.t
  | Sealed_expr -> Prelude_name.Stag.Sealed_expr.t
  | List -> Prelude_name.list
  | Option -> Prelude_name.option
;;

let by_name =
  Canonical_name.Map.of_alist_exn
    (List.map all ~f:(fun t -> canonical_name t, t))
;;

let find name = Map.find by_name name

let is_ref = function
  | Type_ref | Constructor_ref | Field_ref | Value_ref | Module_ref -> true
  | Stag_type | Sealed_expr | List | Option -> false
;;

let is_ref_name name = Option.exists (find name) ~f:is_ref

module Constructor = struct
  type t =
    | Nil
    | Cons
    | None_
    | Some_
  [@@deriving compare, equal, hash, sexp_of, enumerate]

  let canonical_name = function
    | Nil -> Prelude_name.nil
    | Cons -> Prelude_name.cons
    | None_ -> Prelude_name.none
    | Some_ -> Prelude_name.some
  ;;

  let by_name =
    Canonical_name.Map.of_alist_exn
      (List.map all ~f:(fun t -> canonical_name t, t))
  ;;

  let find name = Map.find by_name name
end
