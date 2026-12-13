open! Import

(** The value of a [Stag.Type_ref.t], [Stag.Constructor_ref.t],
    [Stag.Field_ref.t], [Stag.Value_ref.t] or [Stag.Module_ref.t]: a declared
    type, constructor, field or value by its canonical name, or a module by its
    canonical path, as reflection, [Stag.Code.erase] and lifted syntax give.
    Programs can't make one otherwise. *)

module Kind : sig
  type t =
    | Type
    | Constructor
    | Field
    | Value
  [@@deriving compare, equal, hash]
end

type t =
  | Decl of
      { kind : Kind.t
      ; name : Decl_name.t
      }
  | Module of Module_path.t
[@@deriving sexp_of, compare, equal, hash]

include Hashable.S_plain with type t := t

(** The last name of its path, as declared, eg. [C] of [M.C]. *)
val short_name : t -> string

(** The canonical path it names, a declaration's as a module path ending in its
    name. *)
val path : t -> Module_path.t

(** The names of the path naming it from the root scope, as
    [Prelude_path.root_path]: the prelude's (and the builtin types') from the
    prelude's. A functor's instance is named by its application, its arguments
    from the root: [F(.A).t]. Returns [None] for [Self]- or [Local]-scoped paths
    that have no global path. *)
val root_path_opt
  :  t
  -> [ `Prelude of string list | `Program of string list ] option

(** As [root_path_opt], raising on [Self]- or [Local]-scoped paths. *)
val root_path : t -> [ `Prelude of string list | `Program of string list ]

(** Eg. [<constructor M.C>], with [name] as by [Prelude_path.to_string_hum] (its
    views left out: compiled code doesn't keep them). *)
val to_string_hum : t -> string
