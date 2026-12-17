open! Import

module Bind_mode : sig
  type t =
    | Const
    | Assign
end

module Context : sig
  type t =
    { resolve_var_ref :
        Typed.Var_ref.t -> (Js_ast.Stmt.t list * Js_ast.Expr.t) Or_error.t
    ; bind_ident : Typed.Ident.t -> Js_ast.Ident.t
    ; fresh_tmp : string -> Js_ast.Ident.t
    }
end

(** Compiles a list of [(pattern, arm_stmts)] cases against an already-bound
    scrutinee variable [scrut]. When [arms_always_exit] is true (e.g. return or
    coroutine dispatch position), arms are emitted sequentially without extra
    match-state flags so [continue] targets any enclosing loop. *)
val compile_match_cases
  :  Context.t
  -> bind_mode:Bind_mode.t
  -> scrut:Js_ast.Ident.t
  -> cases:(Typed.Pattern.t * Js_ast.Stmt.t list) list
  -> on_fail:Js_ast.Stmt.t list
  -> arms_always_exit:bool
  -> Js_ast.Stmt.t list Or_error.t
