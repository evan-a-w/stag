open! Import

(** What a label of a code type's context names: a variable local to where the
    code is spliced, or a toplevel, free by its canonical name. *)
type t =
  | Local of string
  | Toplevel of Canonical_name.t
[@@deriving sexp_of]

val of_label : string -> t
val is_toplevel : string -> bool
