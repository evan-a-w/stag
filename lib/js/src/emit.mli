open! Import

(** Emits the JS program statements (after [Runtime.prelude_stmts]) for a
    typechecked [Typed.Program.t], using [eval_order] for top-level evaluation
    order, [treewalk] for lifting compile-time persistent values, and
    [runtime_types] for [Stag.Layout.size_of] and persistent [Offset] paths.

    With [expect_tests], the program runs them after its toplevel instead, over
    the protocol of [c_runtime/stag_harness.c] (see [Runtime]), and each
    [[%expect]] in them, as their markers name it by index, is returned. *)
val emit_program
  :  ?expect_tests:Typed.Expr.t list
  -> program:Typed.Program.t
  -> eval_order:Typed.Toplevel_ident.t list
  -> treewalk:Treewalk.t
  -> runtime_types:Runtime_types.t
  -> unit
  -> (Js_ast.Program.t * string Located.t list) Or_error.t
