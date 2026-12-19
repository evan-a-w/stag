open! Import

module Hooks : sig
  type t =
    { takes_dictionary : Typed.Ident.t -> Treewalk.Value.t -> bool
    (** Whether a binder of a value takes a dictionary ([Layout_needs]): its
        value is lifted as a function of it. *)
    ; emit_closure :
        dictionary:Typed.Ident.t option
        -> cell_idents:Typed.Ident.Set.t
        -> ident_map:Js_ast.Ident.t Typed.Ident.Map.t
        -> args:Typed.Ident.t list
        -> body:Typed.Expr.t
        -> Js_ast.Expr.t Or_error.t
    ; compile_coroutine_plan :
        capture_is_cell:(Typed.Ident.t -> bool)
        -> Suspension_plan.t
        -> Js_ast.Ident.t Or_error.t
    ; emit_prim_value : Prim.t -> applied:Js_ast.Expr.t list -> Js_ast.Expr.t
    ; emit_intrinsic_value :
        Intrinsic.t -> applied:Js_ast.Expr.t list -> Js_ast.Expr.t
    ; emit_external_value :
        symbol:string
        -> kind:External_kind.t
        -> applied:Js_ast.Expr.t list
        -> Js_ast.Expr.t Or_error.t
    ; static_exn_tag_expr : Canonical_name.t -> Js_ast.Expr.t
    }
end

module Lifted : sig
  type t =
    { js_ident : Js_ast.Ident.t
    ; is_cell : bool
    }
end

type t

val create
  :  treewalk:Treewalk.t
  -> runtime_types:Runtime_types.t
  -> hooks:Hooks.t
  -> t

(** Lifts a persistent local [ident] looked up in [treewalk], returning its
    generated top-level JS identifier and whether it is stored in a [$Cell]. *)
val lift_ident
  :  t
  -> is_cell:bool
  -> is_exn_tag:bool
  -> Typed.Ident.t
  -> Lifted.t Or_error.t

(** All top-level JS declarations and initialization statements generated for
    lifted persistent values, in dependency order. *)
val stmts : t -> Js_ast.Stmt.t list
