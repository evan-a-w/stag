open! Import

(** Compiler-synthesised [Free] and [Copy] implicit instances for:
    - [Access]-crossing types (trivial no-op [Free]; trivial identity [Copy]
      when no closures/[TCode] are reached via [Type_env.crosses_copy_trivial])
    - [box[t]] with non-trivial [Copy] contents (allocates a fresh [Box.make])
    - Closed structural tuples, records, and polymorphic variants (cycle-safe
      for equirecursive structural types)
    - Open structural rows ([TRecord]/[TVariant] ending in [RVar r]), attaching
      [Row_implicit] watchers onto [r]. *)

(** Creates a fresh [Implicit_resolve.Fallback.t] with per-resolution cycle
    tracking for equirecursive structural types. The type variables [assumed]
    (by id) are taken to have the instance, trivially: for checking that one
    holds whenever its arguments' do, not for code. *)
val create_fallback
  :  ?row_args:(Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
  -> ?close_non_escaping_variant:((Type.row, Type.bound) Type.Var.t -> bool)
  -> ?assumed:Int.Set.t
  -> unit
  -> Implicit_resolve.Fallback.t

(** Why an obligation failed, as a synthesised instance's refusal says it: the
    first step of its trace. [err] must not be already reported. *)
val failure_reason : Typecheck_error.t -> string

(** The type of [free] for [target_ty]: [target_ty @ local -> unit]. *)
val free_ty : Type.ty -> Type.ty

(** The type of [copy] for [target_ty]: [target_ty -> target_ty]. *)
val copy_ty : Type.ty -> Type.ty

(** Checks whether [ty] is trivial for [kind] (no-op [Free] or identity [Copy]). *)
val is_trivial
  :  viewpoint:Module_scope.t
  -> Type_env.t
  -> kind:Implicit_resolve.Synth_kind.t
  -> Type.ty
  -> bool

(** Whether [r] transitively mentions a [Recursive_self] placeholder. *)
val has_rec : Implicit_resolve.Resolved.t -> bool

(** Materialises a static (local-free, open-row-free) synthesised [Free]/[Copy]
    plan into a memoised synthetic [Module_scope.t] with standard [Typed]
    toplevels registered via [Program_env.add_synth_toplevel]. *)
val materialize_static
  :  Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> materialize_sub:
       (Implicit_resolve.Resolved.t
        -> (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t)
  -> Implicit_resolve.Synthesized.t
  -> (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t

(** Lookup callback for resolving a sub-instance's [free] or [copy] function
    into a [Typed.Var_ref.t] and its function type. *)
type sub_val_lookup =
  Implicit_resolve.Resolved.t -> [ `Free | `Copy ] -> Typed.Var_ref.t * Type.ty

(** Lookup callback for resolving a [Recursive_self] reference by structural
    type id into a [Typed.Var_ref.t] and its function type. *)
type self_val_lookup =
  int -> Type.ty -> [ `Free | `Copy ] -> Typed.Var_ref.t * Type.ty

(** Builds the [Typed.Expr.t] body of a synthesised [free] or [copy] function
    for [synth] taking parameter [arg_ident : synth.target_ty]. *)
val build_body
  :  Program_env.t
  -> loc:Loc.t
  -> level:int
  -> lookup_self:self_val_lookup
  -> lookup_sub:sub_val_lookup
  -> kind:[ `Free | `Copy ]
  -> arg_ident:Typed.Ident.t
  -> Implicit_resolve.Synthesized.t
  -> Typed.Expr.t
