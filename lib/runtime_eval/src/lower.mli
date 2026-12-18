open! Import

(** Lazy monomorphiser and layout/frame lowering pass from [Typed.Expr.t] to
    [Compiled]. *)

type t

val create : stamps:Stamp_counter.t -> unit -> t
val runtime_types : t -> Runtime_types.t
val set_viewpoint_seal : t -> Viewpoint_seal.t -> unit
val viewpoint_seal : t -> Viewpoint_seal.t option
val set_fresh_type_id : t -> (unit -> int) -> unit
val set_frames : t -> Frames.t -> unit
val fresh_type_id : t -> unit -> int

val add_type_decl
  :  t
  -> name:Canonical_name.t
  -> decl:Signature.Type_decl.t
  -> unit

val add_scc : t -> Typed.Scc.t -> allocations:Typed.Allocation.t list -> unit
val mem_toplevel : t -> Typed.Toplevel_ident.t -> bool

val add_persistent
  :  t
  -> ident:Typed.Ident.t
  -> entry:Runtime_objects.Persistent_entry.t
  -> unit

val remove_persistent : t -> Typed.Ident.t -> unit

val persistent_entry
  :  t
  -> Typed.Ident.t
  -> Runtime_objects.Persistent_entry.t option

(** Specializes the toplevel [ident] at [ty] (or its least/default instantiation
    if [ty] is omitted), returning its memoized [Compiled.Global_id.t]. *)
val specialize_toplevel
  :  t
  -> ident:Typed.Toplevel_ident.t
  -> ?ty:Type.ty
  -> unit
  -> Compiled.Global_id.t Or_error.t

module Poly_binding : sig
  module Kind : sig
    type t =
      | Fn of
          { self : Typed.Ident.t
          ; params : Typed.Ident.t list
          ; body : Typed.Expr.t
          ; partials : Typed.Allocation.Id.t list
          ; made : Typed.Allocation.Id.t option
          }
      | Value of { body : Typed.Expr.t }
    [@@deriving sexp_of]
  end

  type t =
    { ident : Typed.Ident.t
    ; kind : Kind.t
    ; scheme : Mono_type.Mono_ty.t
    ; mode : Mode.Const.t
    ; owner : Typed.Allocation.Owner.t option
    ; viewpoint : Module_path.t option
    ; parent_subst : Mono_type.Subst.t
    ; parent_default_poly : bool
    ; sub_captures : (Typed.Ident.t * Typed.Ident.t) list
    (** [(orig_ident, bound_ident)] mapping each free local of [body] to its
        decoded ident in [compile_expr]'s [bindings] / [poly_bindings]. *)
    }
  [@@deriving sexp_of]
end

(** Compiles a standalone expression (eg. an expect test, benchmark body, or
    compile-time splice) with optional pre-bound locals, polymorphic captures,
    and stage [level] (default [0]). *)
val compile_expr
  :  t
  -> ?run_owner:Run_owner.t
  -> ?bindings:(Typed.Ident.t * Type.ty) list
  -> ?poly_bindings:Poly_binding.t list
  -> ?level:int
  -> ?viewpoint:Module_path.t
  -> Typed.Expr.t
  -> Compiled.Expr_unit.t Or_error.t

val fn : t -> Compiled.Fn_id.t -> Compiled.Fn.t
val global : t -> Compiled.Global_id.t -> Compiled.Global.t

(** All compiled functions, in id order. *)
val fns : t -> Compiled.Fn.t list

(** All compiled globals, in id order. *)
val globals : t -> Compiled.Global.t list

(** All toplevels registered via [add_scc] that carry [[@@export]]. *)
val exported_toplevels : t -> Typed.Toplevel_ident.t list

(** Drops what it keeps of definitions no longer alive. *)
val collect : t -> unit

(** The number of entries of each table that grows as code is lowered, for tests
    that what running code adds is freed after it. *)
val table_sizes : t -> (string * int) list

module Freed : sig
  type t =
    { fns : Compiled.Fn.t list
    ; globals : Compiled.Global_id.t list
    }
end

(** The run that owns [id]'s function, if a run's lowering made it. *)
val fn_owner : t -> Compiled.Fn_id.t -> Run_owner.t option

(** The run that owns [id]'s global, if a run's lowering made it. *)
val global_owner : t -> Compiled.Global_id.t -> Run_owner.t option

(** Forgets what lowering made for the run: its functions, globals, memo entries
    and synthetic persistent entries. The caller must know nothing can reach
    them (its handle was swept). *)
val free_run_owner : t -> Run_owner.t -> Freed.t
