open! Import

(** Substitution of [Generic] type, row, and presence variables to un-defaulted
    types, preserving [Unbound] weak variables for embedded-value checks. *)
type t

val empty : t

(** Of code at a boundary whose values escape to the heap (a toplevel, a splice,
    code run): reading the locality it leaves open at its least solution, as
    [Mode_instance.empty_global]. *)
val empty_global : t

(** [t] at such a boundary. *)
val global : t -> t

val is_empty : t -> bool

(** What the instance fixes of its scheme's modes. *)
val modes : t -> Mode_instance.t

(** Whether [a] and [b] instantiate alike: substituting the same types, fixing
    the same modes. *)
val same : t -> t -> bool

val apply : t -> fresh_id:(unit -> int) -> Type.ty -> Type.ty

val expand_alias_once
  :  Signature.Type_decl.t Canonical_name.Table.t
  -> fresh_id:(unit -> int)
  -> Canonical_name.t
  -> Type.arg list
  -> Type.ty option

(** [scheme] matched against [instance], as [caller] has it, nested in [parent].
    Unless [observed] (the instance builds or runs code: [Observes_modes]), its
    modes are not read, so not fixed. *)
val match_scheme
  :  aliases:Signature.Type_decl.t Canonical_name.Table.t
  -> fresh_id:(unit -> int)
  -> parent:t
  -> caller:t
  -> observed:bool
  -> scheme:Type.ty
  -> instance:Type.ty
  -> t
