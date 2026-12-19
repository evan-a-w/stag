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
    (by id) are taken to have the instance, as the [Frame_arg] of the index it
    maps them to: what a sealed frame's instance is given. *)
val create_fallback
  :  ?row_args:(Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
  -> ?close_non_escaping_variant:((Type.row, Type.bound) Type.Var.t -> bool)
  -> ?assumed:int Int.Map.t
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

(** Specialises a [Frame_template] for static instances
    ([Implicit_specialize.specialize_toplevel_static]). *)
type specialize =
  Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> template:Toplevel_binding.t
  -> Implicit_resolve.Resolved.t list
  -> (Toplevel_binding.t, Typecheck_error.t) Result.t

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
  -> specialize:specialize
  -> Implicit_resolve.Synthesized.t
  -> (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t

(** Lookup callback for resolving a sub-instance's [free] or [copy] function
    into a [Typed.Var_ref.t] and its function type, as applied to [arg_ty]. *)
type sub_val_lookup =
  Implicit_resolve.Resolved.t
  -> [ `Free | `Copy ]
  -> arg_ty:Type.ty
  -> Typed.Var_ref.t * Type.ty

(** Lookup callback for resolving a [Recursive_self] reference by structural
    type id into a [Typed.Var_ref.t] and its function type. *)
type self_val_lookup =
  int -> Type.ty -> [ `Free | `Copy ] -> Typed.Var_ref.t * Type.ty

(** [defer ~fn_ty fill]: an expression of type [fn_ty], [fill ()] once the
    component being inferred is ([Scc_frame.deferred_instances]). *)
type defer = fn_ty:Type.ty -> (unit -> Typed.Expr.t) -> Typed.Expr.t

(** The [free] or [copy] function of the instance of a sealed frame, of a
    [Sealed_frame] plan. *)
type frame_instance_lookup =
  Implicit_resolve.Synthesized.t -> [ `Free | `Copy ] -> Typed.Expr.t

(** The [Frame_template] function of the sealed frame [frame] for [kind], over
    [arity] types, and whether its seal is matched: matching it first if not yet
    ([Program_env.match_frame_seal]). Before its seal can be matched (used in
    the recursive component that defines it), made from the value's own code, if
    it has one. [`Interface] if its implementation is known by its interface
    only ([Frame_template.create_interface]). [`Failed] if the seal failed, as
    reported. *)
val frame_template
  :  Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> arity:int
  -> Frame_id.t
  -> [ `Free | `Copy ]
  -> [ `Template of Toplevel_binding.t * bool
     | `Interface of Toplevel_binding.t
     | `Failed of Error_sink.Reported.t
     | `Not_ready
     ]

(** The error for a sealed frame whose instance can't be made with no component
    being inferred: a checker bug. *)
val frame_not_ready : loc:Loc.t -> Typecheck_error.t

(** The instances of what the frame of a [Sealed_frame] plan is over, which its
    [Frame_template] takes. *)
val frame_template_args
  :  Implicit_resolve.Synthesized.t
  -> Implicit_resolve.Resolved.t list

(** The function of the instance of the sealed frame of [synth] (a
    [Sealed_frame] plan) for instances known statically, used from [viewpoint]:
    the specialisation of its [Frame_template], used through [resolve_toplevel]
    (which checks it, as any use of a toplevel). Before its seal can be matched
    (in the recursive component that defines it), [defer]red. *)
val frame_instance
  :  Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> specialize:specialize
  -> resolve_toplevel:(Toplevel_binding.t -> Typed.Toplevel_ident.t)
  -> defer:defer
  -> frame_instance_lookup

(** Builds the [Typed.Expr.t] body of a synthesised [free] or [copy] function
    for [synth] taking parameter [arg_ident : synth.target_ty]. *)
val build_body
  :  Program_env.t
  -> loc:Loc.t
  -> level:int
  -> lookup_self:self_val_lookup
  -> lookup_sub:sub_val_lookup
  -> frame_instance:frame_instance_lookup
  -> kind:[ `Free | `Copy ]
  -> arg_ident:Typed.Ident.t
  -> Implicit_resolve.Synthesized.t
  -> Typed.Expr.t
