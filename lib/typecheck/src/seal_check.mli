open! Import

(** A check of the prelude whose errors are reported only once what it checks is
    used: a sealed module's (elaborating its signature, and matching the module
    against it) or an alias's (resolving it), or a module type definition's, by
    canonical name. *)
type t =
  | Module of string
  | Module_type of string
[@@deriving sexp_of, compare, hash]

include Hashable.S_plain with type t := t
include Comparable.S_plain with type t := t

(** The checks of the sealed modules the member of canonical [name] is in,
    outermost first. *)
val enclosing : string -> t list

(** Those using [t] runs: [enclosing] its name's, then [t]. *)
val with_enclosing : t -> t list

val name : t -> string
