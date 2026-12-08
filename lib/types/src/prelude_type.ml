open! Import

type t =
  | Stag_type
  | Type_ref
  | Constructor_ref
  | Field_ref
  | Value_ref
  | Sealed_expr
  | List
  | Option
[@@deriving compare, equal, hash, sexp_of, enumerate]

let canonical_name = function
  | Stag_type ->
    Canonical_name.create (Module_path.of_names Prelude [ "Stag"; "Type" ]) "t"
  | Type_ref ->
    Canonical_name.create
      (Module_path.of_names Prelude [ "Stag"; "Type_ref" ])
      "t"
  | Constructor_ref ->
    Canonical_name.create
      (Module_path.of_names Prelude [ "Stag"; "Constructor_ref" ])
      "t"
  | Field_ref ->
    Canonical_name.create
      (Module_path.of_names Prelude [ "Stag"; "Field_ref" ])
      "t"
  | Value_ref ->
    Canonical_name.create
      (Module_path.of_names Prelude [ "Stag"; "Value_ref" ])
      "t"
  | Sealed_expr ->
    Canonical_name.create
      (Module_path.of_names Prelude [ "Stag"; "Sealed_expr" ])
      "t"
  | List -> Canonical_name.create (Module_path.prelude []) "list"
  | Option -> Canonical_name.create (Module_path.prelude []) "option"
;;

let by_name =
  Canonical_name.Map.of_alist_exn
    (List.map all ~f:(fun t -> canonical_name t, t))
;;

let find name = Map.find by_name name

let is_ref = function
  | Type_ref | Constructor_ref | Field_ref | Value_ref -> true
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
    | Nil -> Canonical_name.prelude [] "Nil"
    | Cons -> Canonical_name.prelude [] "Cons"
    | None_ -> Canonical_name.prelude [] "None"
    | Some_ -> Canonical_name.prelude [] "Some"
  ;;

  let by_name =
    Canonical_name.Map.of_alist_exn
      (List.map all ~f:(fun t -> canonical_name t, t))
  ;;

  let find name = Map.find by_name name
end
