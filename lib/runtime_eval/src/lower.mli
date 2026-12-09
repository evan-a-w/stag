open! Import

(** Lazy monomorphiser and layout/frame lowering pass from [Typed.Expr.t] to
    [Compiled]. *)

type t

val create : unit -> t
val runtime_types : t -> Runtime_types.t
val set_viewpoint_seal : t -> Viewpoint_seal.t -> unit
val viewpoint_seal : t -> Viewpoint_seal.t option
val set_fresh_type_id : t -> (unit -> int) -> unit
val fresh_type_id : t -> unit -> int

val add_type_decl
  :  t
  -> name:Canonical_name.t
  -> decl:Signature.Type_decl.t
  -> unit

val add_ident_info : t -> ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit
val ident_info : t -> Typed.Ident.t -> Typed.Ident_info.t option
val find_ident_info : t -> Typed.Ident.t -> Typed.Ident_info.t Or_error.t

(** [f ~hold], the infos it [hold]s of binders that had none kept until it
    returns: those of a run copy and of the code it runs, which only the code
    built with them keeps after ([Compiled.Expr.Quote]'s [held_infos]). *)
val holding_infos
  :  t
  -> f:(hold:(ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit) -> 'a)
  -> 'a

val add_scc : t -> Typed.Scc.t -> allocations:Typed.Allocation.t list -> unit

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

(** Compiles a standalone expression (eg. an expect test, benchmark body, or
    compile-time splice) with optional pre-bound locals and stage [level]
    (default [0]). *)
val compile_expr
  :  t
  -> ?run_owner:Run_owner.t
  -> ?bindings:(Typed.Ident.t * Type.ty) list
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
