open! Import

(** Decodes the binary AST serialized by [stag_code_erase_run] into a
    pre-recheck [Run_code.Decoded.Expr.t] suitable for
    [Typecheck.check_run_code], preserving viewpoints, ref views, annotations,
    type expressions, and captured locals. *)
val decode
  :  stamps:Stamp_counter.t
  -> add_ident_info:(ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit)
  -> refs:Decl_ref.t Nativeint.Map.t
  -> annots:Syntax.Annot.t Nativeint.Map.t
  -> type_vals:Syntax.Type_expr.t Nativeint.Map.t
  -> vp_path:(int -> Module_path.t option)
  -> sealed_ty:(int -> Type.ty option)
  -> captures:Typed.Ident.t array
  -> string
  -> Run_code.Decoded.Expr.t Or_error.t
