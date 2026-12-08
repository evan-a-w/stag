open! Import

(** The canonical name of a declaration: its enclosing module's path and its own
    short name. *)
type t =
  { module_ : Module_path.t
  ; name : string
  }
[@@deriving compare, equal, hash, sexp_of]

include Hashable.S_plain with type t := t

val create : Module_path.t -> string -> t

(** As a module path whose last segment is its name. *)
val path : t -> Module_path.t

(** Of a path whose last segment is a [Name]. *)
val of_path : Module_path.t -> t option

(** The canonical form, [Module_path.to_string]'s followed by [.name]: what
    [Type.TCon] and values' names carry. *)
val to_string : t -> string

(** The inverse of [to_string] (see [Module_path.of_string]). *)
val of_string : string -> t

(** As [of_string], [None] for what isn't a canonical name. *)
val of_string_opt : string -> t option

(** As [Module_path.to_string_hum] of [path]. *)
val to_string_hum
  :  ?shadowed:([ `Type | `Module ] -> string -> bool)
  -> ?root_modules:String.Set.t
  -> ?kind:[ `Type | `Module ]
  -> t
  -> string

(** [to_string_hum] of a canonical form: of [Type.TCon]'s, a value's, a
    constructor's name, which are strings. *)
val string_hum
  :  ?shadowed:([ `Type | `Module ] -> string -> bool)
  -> ?root_modules:String.Set.t
  -> ?kind:[ `Type | `Module ]
  -> string
  -> string

(** As named from the root scope: a prim by its public name, without the
    prelude's module [Prelude_path.prim_module] ([prelude.Prim.String.length] is
    [prelude.String.length]), others as they are. *)
val public : t -> t

(** Whether [t] is declared in [module_] or a module within it. *)
val within : t -> module_:Module_path.t -> bool

(** A canonical form as [Module_path.as_written] gives it, for messages. *)
val as_written : string -> string
