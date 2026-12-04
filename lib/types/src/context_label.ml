open! Import

type t =
  | Local of string
  | Toplevel of Canonical_name.t
[@@deriving sexp_of]

(* A local's name is an identifier, so has no [.]; a canonical name always has a
   module path. *)
let of_label label =
  if String.mem label '.'
  then Toplevel (Canonical_name.of_string label)
  else Local label
;;

let is_toplevel label =
  match of_label label with
  | Toplevel _ -> true
  | Local _ -> false
;;
