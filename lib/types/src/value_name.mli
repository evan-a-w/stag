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

(** The name a label of a code type's context gives, a free variable of the
    code: [to_label]'s inverse, but for a toplevel of the program's root module,
    whose label is its bare name as a local's is, read as [Local]. Context rows
    are labelled by strings (see docs/plans.md), which no other name is read
    from. *)
val of_label : string -> t

val to_label : t -> string
val is_toplevel : string -> bool
