open! Import

(** Decodes flat [Stag_runtime] values of [Stag.Expr.t], [Stag.Type_expr.t],
    [Stag.Type_decl.Kind.t], or [list[Stag.Toplevel.t]] into OCaml [Syntax.*]
    ASTs. Refs are read by [decl_ref], else as handles of [state]. *)

val decode
  :  ?decl_ref:(Memory.Addr.t -> Decl_ref.t option)
  -> state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> format_value:
       (ty:Type.ty
        -> layout:Layout.t
        -> src_s:Memory.Addr.t
        -> src_p:Memory.Addr.t
        -> string)
  -> loc:Loc.t
  -> 'a Generated_syntax.t
  -> ty:Type.ty
  -> layout:Layout.t
  -> src_s:Memory.Addr.t
  -> src_p:Memory.Addr.t
  -> 'a Or_error.t
