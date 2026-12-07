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

let name t = Canonical_name.to_string (canonical_name t)
let by_name = String.Map.of_alist_exn (List.map all ~f:(fun t -> name t, t))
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
    | Nil -> Canonical_name.create (Module_path.prelude []) "Nil"
    | Cons -> Canonical_name.create (Module_path.prelude []) "Cons"
    | None_ -> Canonical_name.create (Module_path.prelude []) "None"
    | Some_ -> Canonical_name.create (Module_path.prelude []) "Some"
  ;;

  let name t = Canonical_name.to_string (canonical_name t)
  let by_name = String.Map.of_alist_exn (List.map all ~f:(fun t -> name t, t))
  let find name = Map.find by_name name
end
