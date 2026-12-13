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
    direct and mutual recursion. *)
val specialize_toplevel_static
  :  ?row_keys:Type_key.row list
  -> ?bound_row_scheme:Type.ty
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> template:Toplevel_binding.t
  -> Implicit_resolve.Resolved.t list
  -> (Toplevel_binding.t, Typecheck_error.t) Result.t

(** Replays a recorded functor-body implicit resolution inside a functor
    instance by resubstituting static paths through [viewpoint]'s instance
    levels. *)
val replay_functor_body_implicit
  :  viewpoint:Module_scope.t
  -> find_local:(string -> Implicit_resolve.Local_implicit.t option)
  -> Program_env.Functor_body_implicit_val.resolved
  -> Implicit_resolve.Resolved.t option
