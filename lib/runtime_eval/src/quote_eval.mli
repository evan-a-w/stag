open! Import

(** Evaluation of [Compiled.Expr.Quote], with [Treewalk]'s staging semantics. *)

(** Evaluates a [Compiled.Expr.Quote], calling [eval_splice i] lazily as each
    depth-1 splice is encountered in AST traversal order, capturing persistent
    locals, with the infos of the binders it renames and its [held_infos],
    allocating the resulting [Runtime_objects.Code.t] handle via
    [Runtime_state.alloc_handle], and storing it into the caller's rooted
    [dst_p]. *)
val eval_quote
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> stamps:Stamp_counter.t
  -> budget:Budget.t
  -> find_ident_info:(Typed.Ident.t -> Typed.Ident_info.t Or_error.t)
  -> held_infos:Typed.Ident_info.t Typed.Ident.Map.t
  -> find_persistent:
       (Typed.Ident.t -> Runtime_objects.Persistent_entry.t option)
  -> frame_s:Memory.Addr.t
  -> frame_p:Memory.Addr.t
  -> env_s:Memory.Addr.t
  -> env_p:Memory.Addr.t
  -> self_closure:Memory.Addr.t
  -> body:Typed.Expr.t
  -> viewpoint:Module_path.t
  -> captures:Compiled.Quote_capture.t array
  -> level:int
  -> eval_splice:(int -> dst_p:Memory.Addr.t -> unit Or_error.t)
  -> splice_sealed_ty:(int -> Type.ty)
  -> dst_p:Memory.Addr.t
  -> unit Or_error.t
