(** Running code at compile time: declaration and type splices. *)

open! Import

(** Checks [expr] in a scope: [Typecheck]'s expression checker. *)
type check_expr :=
  Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> expr:Source.Expr.t
  -> ty:Type.ty
  -> Typed.Expr.t

(** Abandons the toplevels of [scc] with the splice whose code reached them, to
    be checked anew. *)
val abandon : Program_env.t -> Scc_frame.t -> unfinished:int -> unit

(** Within an instance, ensures the splice at [loc] of the functor's body was
    expanded ([ensure_body] expands it), else its error. *)
val ensure_body_splice_ok
  :  ?step:int list
  -> Scope.t
  -> loc:Loc.t
  -> code_syntax:Syntax.Expr.t option
  -> ensure_body:(unit -> unit)
  -> (unit, Typecheck_error.t) Result.t

(** The expansions of the splices of [root] and its submodules, by location. *)
val expansions : Module_scope.t -> Expansion.t list

(** The type a type splice [.~expr] at [loc] in [module_] gives. *)
val evaluate_type_splice
  :  check_expr:check_expr
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Syntax.Expr.t
  -> loc:Loc.t
  -> (Syntax.Type_expr.t, Typecheck_error.t) Result.t

(** The signature items a signature splice [include .~expr] at [loc] in
    [module_] gives. *)
val evaluate_sig_splice
  :  check_expr:check_expr
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Syntax.Expr.t
  -> loc:Loc.t
  -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t

(** Evaluates a signature macro expression once to a compile-time function value
    of type [Stag.Sig_item.t -> list[Stag.Sig_item.t]] (for [Item]) or
    [list[Stag.Sig_item.t] -> list[Stag.Sig_item.t]] (for [Block]). *)
val evaluate_sig_macro_fn
  :  check_expr:check_expr
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Program_env.Sig_macro_kind.t
  -> Syntax.Macro.t
  -> loc:Loc.t
  -> (Interpreter.Value.t, Typecheck_error.t) Result.t

(** The declarations [splice] generates, recorded as its expansion. *)
val generate
  :  check_expr:check_expr
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.Splice.t
  -> (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t
