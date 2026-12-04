open! Import

(** Substitution of [Generic] type, row, and presence variables to un-defaulted
    types, preserving [Unbound] weak variables for embedded-value checks. *)
type t

val empty : t
val is_empty : t -> bool
val apply : t -> Type.ty -> Type.ty

val match_scheme
  :  aliases:Signature.Type_decl.t String.Table.t
  -> parent:t
  -> caller:t
  -> scheme:Type.ty
  -> instance:Type.ty
  -> t
