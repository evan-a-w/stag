open! Import

(** Equality of syntax that holds names resolved in different places, eg. a
    functor body's and an instance's: the same but for their resolved names,
    each pair of which is the same by [same_name]. *)

val same_type_expr
  :  Syntax.Type_expr.t
  -> Syntax.Type_expr.t
  -> same_name:(Module_path.t -> Module_path.t -> bool)
  -> bool

val same_decl_ref
  :  Decl_ref.t
  -> Decl_ref.t
  -> same_name:(Module_path.t -> Module_path.t -> bool)
  -> bool

(** Structural shape of a [Type.ty] with module-resolved constructor names
    removed (and reported in traversal order via [record_name]),
    alpha-normalised across type/row/presence variables and cycles. Used to
    compare [sealed_ty] across functor bodies/instances and in
    [same_sealed_expr]. *)
module Ty_shape : sig
  type t [@@deriving equal]

  val of_ty : Type.ty -> record_name:(Canonical_name.t -> unit) -> t
end

(** Maps each name resolved in syntax to the root module, reporting it to
    [record_name] in traversal order, and each [In_viewpoint]'s sealed type to
    none, reporting its shape to [record_sealed_ty]: syntax the same but for its
    resolved names maps to the same. *)
val blanking_visitor
  :  record_name:(Module_path.t -> unit)
  -> record_sealed_ty:(Ty_shape.t option -> unit)
  -> unit Traverse.Visitor.t

val same_sealed_expr
  :  Syntax.Sealed_expr.t
  -> Syntax.Sealed_expr.t
  -> same_name:(Module_path.t -> Module_path.t -> bool)
  -> bool
