open! Import

(** [ty] with each path of a type it names mapped by [f] (mode arguments, which
    are written as type names, are left as they are). *)
val map_type_paths
  :  Syntax.Type_expr.t
  -> f:(Syntax.Decl_path.t Located.t -> Syntax.Decl_path.t Located.t)
  -> Syntax.Type_expr.t
