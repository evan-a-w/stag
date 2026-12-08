open! Import

(** Substitution of [Generic] type, row, and presence variables to un-defaulted
    types, preserving [Unbound] weak variables for embedded-value checks. *)
type t

val empty : t
val is_empty : t -> bool
val apply : t -> fresh_id:(unit -> int) -> Type.ty -> Type.ty

val expand_alias_once
  :  Signature.Type_decl.t Canonical_name.Table.t
  -> fresh_id:(unit -> int)
  -> Canonical_name.t
  -> Type.arg list
  -> Type.ty option

val match_scheme
  :  aliases:Signature.Type_decl.t Canonical_name.Table.t
  -> fresh_id:(unit -> int)
  -> parent:t
  -> caller:t
  -> scheme:Type.ty
  -> instance:Type.ty
  -> t
