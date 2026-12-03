open! Import

(** Evaluation of [Compiled.Expr.Quote], code splicing, and AST instantiation
    mirroring [Treewalk]'s staging semantics. *)

(** Copies [code] with fresh binders (registering each via [add_ident_info]) and
    resolves free variables at depth 0 using [entry]. Counts [Budget.step] per
    AST node. *)
val instantiate
  :  stamps:Stamp_counter.t
  -> budget:Budget.t
  -> find_ident_info:(Typed.Ident.t -> Typed.Ident_info.t)
  -> add_ident_info:(ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit)
  -> code_viewpoint:Module_path.t
  -> splice_viewpoint:Module_path.t
  -> Typed.Expr.t
  -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
  -> Typed.Expr.t Or_error.t

(** Instantiates [code] spliced at [level] with [subs]. *)
val splice_code
  :  stamps:Stamp_counter.t
  -> budget:Budget.t
  -> find_ident_info:(Typed.Ident.t -> Typed.Ident_info.t)
  -> add_ident_info:(ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit)
  -> code_viewpoint:Module_path.t
  -> code_views:Syntax.Decl_name.View.t list
  -> splice_viewpoint:Module_path.t
  -> sealed_ty:Type.ty
  -> loc:Loc.t
  -> Typed.Expr.t
  -> subs:Typed.Expr.t Typed.Expr.Subs.t
  -> level:int
  -> Typed.Expr.t Or_error.t

(** Evaluates a [Compiled.Expr.Quote], calling [eval_splice i] lazily as each
    depth-1 splice is encountered in AST traversal order, capturing persistent
    locals, allocating the resulting [Runtime_objects.Code.t] handle via
    [Runtime_state.alloc_handle], and storing it into the caller's rooted
    [dst_p]. *)
val eval_quote
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> stamps:Stamp_counter.t
  -> budget:Budget.t
  -> find_ident_info:(Typed.Ident.t -> Typed.Ident_info.t)
  -> add_ident_info:(ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit)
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
  -> dst_p:Memory.Addr.t
  -> unit Or_error.t
