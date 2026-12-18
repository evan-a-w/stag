open! Import

module Hooks : sig
  type t =
    { emit_expr :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Js_ast.Ident.t Typed.Ident.Map.t
        -> Typed.Expr.t
        -> (Js_ast.Stmt.t list * Js_ast.Expr.t) Or_error.t
    ; emit_expr_drop :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Js_ast.Ident.t Typed.Ident.Map.t
        -> Typed.Expr.t
        -> Js_ast.Stmt.t list Or_error.t
    ; emit_binding :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Js_ast.Ident.t Typed.Ident.Map.t
        -> Suspension_plan.Stmt.Binding.t
        -> (Js_ast.Stmt.t list * Js_ast.Expr.t) Or_error.t
    ; resolve_var_ref :
        cell_idents:Typed.Ident.Set.t
        -> ident_map:Js_ast.Ident.t Typed.Ident.Map.t
        -> Typed.Var_ref.t
        -> (Js_ast.Stmt.t list * Js_ast.Expr.t) Or_error.t
    }
end

(** The coroutine-local [let mut] idents of [plan] that must be heap-allocated
    as [$Cell]s (because they are shared with a nested closure/coroutine,
    addressed via [&x], or packed into a mutable package slot). *)
val local_cell_idents : Suspension_plan.t -> Typed.Ident.Set.t

(** Compiles [plan] into a top-level JS step function
    [function step_name($frame, $arg) { ... }]. *)
val compile_plan
  :  hooks:Hooks.t
  -> scope:Mangle.Scope.t
  -> tmp_counter:int ref
  -> step_name:Js_ast.Ident.t
  -> capture_is_cell:(Typed.Ident.t -> bool)
  -> Suspension_plan.t
  -> Js_ast.Stmt.t Or_error.t
