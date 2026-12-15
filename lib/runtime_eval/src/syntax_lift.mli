open! Import

(** GC-safe target-type-driven lifting of OCaml [Syntax.*], [Reflected_decl.t],
    [Stag.Type_ref.Path.t], and [Prim.Value.t] values via [Lift.Make] into
    [Stag_runtime] memory.

    All [write_*] functions require [dst] to be GC-rooted storage of the target
    type's [Layout.t] (e.g. a unified shadow-frame slot or a rooted heap block).
    Intermediate heap allocations are stored into rooted slots before recursing,
    so a GC triggered mid-lift never sweeps a partially constructed value. *)

val type_expr
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Type_expr.t
  -> Value.t

val write_type_expr
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Type_expr.t
  -> unit

val type_decl_kind
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Type_decl.Kind.t
  -> Value.t

val write_type_decl_kind
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Type_decl.Kind.t
  -> unit

val pattern
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Pattern.t
  -> Value.t

val write_pattern
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Pattern.t
  -> unit

val expr
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Expr.t
  -> Value.t

val write_expr
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Expr.t
  -> unit

val toplevel
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Toplevel.t
  -> Value.t

val write_toplevel
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Toplevel.t
  -> unit

val program
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Program.t
  -> Value.t

val write_program
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Program.t
  -> unit

val sig_item
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Module_type.Item.t
  -> Value.t

val write_sig_item
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Module_type.Item.t
  -> unit

val sig_items
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Syntax.Module_type.Item.t list
  -> Value.t

val write_sig_items
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Syntax.Module_type.Item.t list
  -> unit

val write_syntax
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> 'a Generated_syntax.t
  -> 'a
  -> unit

val type_ref_path
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> [ `Prelude of string list | `Program of string list ]
  -> Value.t

val write_type_ref_path
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> [ `Prelude of string list | `Program of string list ]
  -> unit

val reflected_decl
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> decl_type:Typed.Record_type.t
  -> Reflected_decl.t option
  -> Value.t

val write_reflected_decl
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> decl_type:Typed.Record_type.t
  -> dst:Memory.Addr.t
  -> Reflected_decl.t option
  -> unit

val of_prim
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> Prim.Value.t
  -> Value.t

val write_prim
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> dst:Memory.Addr.t
  -> Prim.Value.t
  -> unit
