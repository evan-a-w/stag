open! Import

(** Special nominal types declared by the prelude that runtime, layout, and
    lowering passes recognise structurally. *)
type t =
  | Stag_type (** [Stag.Type.t] *)
  | Type_ref (** [Stag.Type_ref.t] *)
  | Constructor_ref (** [Stag.Constructor_ref.t] *)
  | Field_ref (** [Stag.Field_ref.t] *)
  | Value_ref (** [Stag.Value_ref.t] *)
  | Sealed_expr (** [Stag.Sealed_expr.t] *)
  | List (** [list] *)
  | Option (** [option] *)
[@@deriving compare, equal, hash, sexp_of, enumerate]

val canonical_name : t -> Canonical_name.t
val name : t -> string
val find : string -> t option

(** Whether [t] is one of the four [Stag.*_ref.t] handle types. *)
val is_ref : t -> bool

val is_ref_name : string -> bool

module Constructor : sig
  type t =
    | Nil
    | Cons
    | None_
    | Some_
  [@@deriving compare, equal, hash, sexp_of, enumerate]

  val canonical_name : t -> Canonical_name.t
  val name : t -> string
  val find : string -> t option
end
