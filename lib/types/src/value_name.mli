open! Import

(** A value's name: a local's, as written, or a toplevel's canonical name. *)
type t =
  | Local of string
  | Toplevel of Canonical_name.t
[@@deriving compare, equal, hash, sexp_of]

include Comparable.S_plain with type t := t
include Hashable.S_plain with type t := t

(** A local's name, or a toplevel's [Canonical_name.to_string]. *)
val to_string : t -> string
