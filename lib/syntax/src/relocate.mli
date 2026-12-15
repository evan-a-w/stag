open! Import

(** [generated] located as [written], when they are the same declarations up to
    locations and [Decl_path.Resolved] and [Decl_path.Root] paths, which match
    any path written (the caller checks that each is written as it prints), eg.
    [written] parsed from [generated] printed. [None] if they differ, keeping
    the paths of [generated] otherwise. *)
val toplevels
  :  written:Syntax.Toplevel.t list
  -> Syntax.Toplevel.t list
  -> Syntax.Toplevel.t list option

(** Best-effort location preservation for macro outputs: any sub-node in
    [generated] that matches an untouched sub-node in [origin] inherits its
    original [Loc.t], while newly synthesized nodes keep their existing [Loc.t]
    (the macro site). *)
val preserve_sig_items
  :  origin:Syntax.Module_type.Item.t list
  -> Syntax.Module_type.Item.t list
  -> Syntax.Module_type.Item.t list

val preserve_toplevels
  :  origin:Syntax.Toplevel.t list
  -> Syntax.Toplevel.t list
  -> Syntax.Toplevel.t list

val preserve_expr : origin:Syntax.Expr.t -> Syntax.Expr.t -> Syntax.Expr.t
