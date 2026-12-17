open! Import

(** Materialisation of resolved implicit module trees and memoised
    specialisation of toplevel implicit functions. *)

val max_specialize_depth : int

(** Materialises a static (local-free) [Implicit_resolve.Resolved.t] tree into a
    canonical [Module_path.t] and its [Module_scope.t], instantiating any
    [Apply_implicit] implicit functor nodes via
    [Module_scope.instantiate_implicit]. *)
val materialize_static_module
  :  Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> Implicit_resolve.Resolved.t
  -> (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t

(** Wraps a static module path as a [Local_module.t], instantiating any
    [['a, ...]] type parameters of a type-parameterised [implicit module] with
    fresh [Unbound] type variables at [rank]. *)
val local_module_of_static
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> Module_path.t
  -> Local_module.t

(** Looks up or creates the memoised specialised [Toplevel_binding.t] for
    [template] applied to static [resolved_args]. The specialised binding is
    registered in [program.implicit_specializations], [program.toplevels], and
    [program.pending_specializations] before its body is checked, supporting
    direct and mutual recursion. The specialisation sees the arguments' own
    types as [viewpoint] does ([Module_scope.with_argument_views]). *)
val specialize_toplevel_static
  :  ?row_keys:Type_key.row list
  -> ?bound_row_scheme:Implicit_resolve.Resolved.t Row_argument.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> template:Toplevel_binding.t
  -> Implicit_resolve.Resolved.t list
  -> (Toplevel_binding.t, Typecheck_error.t) Result.t

(** Postorder occurrence within this tree, consed onto the site of the splice
    that produced it. Physical identity is used only within the rebuilt tree. *)
val index_sites
  :  ?parent:int list
  -> Syntax.Expr.t
  -> Syntax.Expr.t * (Syntax.Expr.t -> int list option)

val replay_functor_body_implicit
  :  ?specialized:bool
  -> Implicit_resolve.Context.t
  -> Implicit_resolve.Obligation.t
  -> Implicit_evidence.t option
  -> (Implicit_resolve.Resolved.t, Typecheck_error.t) Result.t

val resolve_at_site
  :  ?entry:Implicit_entry.t
  -> Scope.t
  -> slot:Implicit_evidence.Slot.t
  -> loc:Loc.t
  -> Implicit_resolve.Context.t
  -> Implicit_resolve.Obligation.t
  -> (Implicit_resolve.Resolved.t, Typecheck_error.t) Result.t

val should_introduce
  :  Scope.t
  -> Implicit_resolve.Context.t
  -> Implicit_resolve.Obligation.t
  -> sig_name:Canonical_name.t
  -> (bool, Typecheck_error.t) Result.t
