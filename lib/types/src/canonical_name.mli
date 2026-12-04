open! Import

(** The canonical name of a declaration: its enclosing module's path and its own
    short name. *)
type t =
  { module_ : Module_path.t
  ; name : string
  }
[@@deriving compare, equal, hash, sexp_of]

val create : Module_path.t -> string -> t
val of_string : string -> t
val to_string : t -> string
val to_segments : t -> string list
val to_string_hum : t -> string

(** Whether [t] is declared in [module_] or a module within it. *)
val within : t -> module_:Module_path.t -> bool

(** The path naming [t] from its root scope: prelude items (and builtin types
    with no enclosing module) under [`Prelude], program items under [`Program]. *)
val root_path : t -> [ `Prelude of string list | `Program of string list ]
