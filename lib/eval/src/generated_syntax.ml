open! Import

type _ t =
  | Expr : Syntax.Expr.t t
  | Type_expr : Syntax.Type_expr.t t
  | Type_decl_kind : Syntax.Type_decl.Kind.t t
  | Toplevel : Syntax.Toplevel.t t
  | Program : Syntax.Program.t t
  | Sig_item : Syntax.Module_type.Item.t t
  | Sig_items : Syntax.Module_type.Item.t list t

let list_of ty = Type.TCon (Prelude_name.list, [ ATy ty ])

let ty : type a. a t -> Type.ty = function
  | Expr -> TCon (Prelude_name.Stag.Expr.t, [])
  | Type_expr -> TCon (Prelude_name.Stag.Type_expr.t, [])
  | Type_decl_kind -> TCon (Prelude_name.Stag.Type_decl.Kind.t, [])
  | Toplevel -> TCon (Prelude_name.Stag.Toplevel.t, [])
  | Program -> list_of (TCon (Prelude_name.Stag.Toplevel.t, []))
  | Sig_item -> TCon (Prelude_name.Stag.Module_type.Item.t, [])
  | Sig_items -> list_of (TCon (Prelude_name.Stag.Module_type.Item.t, []))
;;
