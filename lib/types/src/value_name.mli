open! Import

(** A value's name: a local's, as written, or a toplevel's canonical name.

    Rows are labelled by these: a record's field or a variant's tag is a
    [Local], as is a code's free variable named as written, which is resolved
    where the code is spliced; a code's free toplevel is its [Toplevel]. *)
type t =
  | Local of string
  | Toplevel of Canonical_name.t
[@@deriving compare, equal, hash, sexp_of]

include Comparable.S_plain with type t := t
include Hashable.S_plain with type t := t

(** A local's name, or a toplevel's [Canonical_name.to_string]. *)
val to_string : t -> string

(** A [Local]'s name: raises on a [Toplevel], which no field or tag is. *)
val local_exn : t -> string
