open! Import

(** Equality of syntax that holds names resolved in different places, eg. a
    functor body's and an instance's: the same but for their resolved names,
    each pair of which is the same by [same_name]. *)

val same_type_expr
  :  Syntax.Type_expr.t
  -> Syntax.Type_expr.t
  -> same_name:(string -> string -> bool)
  -> bool

val same_decl_ref
  :  Decl_ref.t
  -> Decl_ref.t
  -> same_name:(string -> string -> bool)
  -> bool

val same_sealed_expr
  :  Syntax.Sealed_expr.t
  -> Syntax.Sealed_expr.t
  -> same_name:(string -> string -> bool)
  -> bool
