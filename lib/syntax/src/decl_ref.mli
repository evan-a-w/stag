open! Import

(** The value of a [Stag.Type_ref.t], [Stag.Constructor_ref.t],
    [Stag.Field_ref.t] or [Stag.Value_ref.t]: a declared type, constructor,
    field or value by its canonical name, as reflection and [Stag.Code.erase]
    give. Programs can't make one otherwise. *)

module Kind : sig
  type t =
    | Type
    | Constructor
    | Field
    | Value
  [@@deriving compare, equal, hash]
end

type t =
  { kind : Kind.t
  ; name : Decl_name.t
  }
[@@deriving sexp_of, compare, equal, hash]

include Hashable.S_plain with type t := t

(** The last name of [name], as declared, eg. [C] of [M.C]. *)
val short_name : t -> string

(** The names of the path naming it from the root scope, as
    [Prelude_path.root_path]: the prelude's (and the builtin types') from the
    prelude's. A functor's instance is named by its application, its arguments
    from the root: [F(.A).t]. *)
val root_path : t -> [ `Prelude of string list | `Program of string list ]

(** Eg. [<constructor M.C>], with [name] as by [Prelude_path.to_string_hum] (its
    views left out: compiled code doesn't keep them). *)
val to_string_hum : t -> string
