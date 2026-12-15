open! Import

(** The syntax a value run at compile time stands for. *)
type _ t =
  | Expr : Syntax.Expr.t t
  | Type_expr : Syntax.Type_expr.t t
  | Type_decl_kind : Syntax.Type_decl.Kind.t t
  | Toplevel : Syntax.Toplevel.t t
  | Program : Syntax.Program.t t
  | Sig_item : Syntax.Module_type.Item.t t
  | Sig_items : Syntax.Module_type.Item.t list t

(** The prelude type representing this syntax (e.g. [Stag.Expr.t]). *)
val ty : _ t -> Type.ty
