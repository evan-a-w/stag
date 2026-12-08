open! Import

(** A check of the prelude whose errors are reported only once what it checks is
    used: a sealed module's (elaborating its signature, and matching the module
    against it) or an alias's (resolving it), by the module's path, or a module
    type definition's, by canonical name. *)
type t =
  | Module of Module_path.t
  | Module_type of Canonical_name.t
[@@deriving sexp_of, compare, hash]

include Hashable.S_plain with type t := t
include Comparable.S_plain with type t := t

(** The check of module [name] of the module at [path]. *)
val submodule : Module_path.t -> string -> t

(** The checks of the sealed modules the member of canonical name [name] is in,
    outermost first. *)
val enclosing : Canonical_name.t -> t list

(** The checks of the sealed modules enclosing the module or member of [t],
    outermost first, then [t]. *)
val with_enclosing : t -> t list

(** The path of the module or module type it checks. *)
val path : t -> Module_path.t
