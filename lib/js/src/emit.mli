open! Import

(** Emits the JS program statements (after [Runtime.prelude_stmts]) for a
    typechecked [Typed.Program.t], using [eval_order] for top-level evaluation
    order, [treewalk] for lifting compile-time persistent values, and
    [runtime_types] for [Stag.Layout.size_of] and persistent [Offset] paths. *)
val emit_program
  :  program:Typed.Program.t
  -> eval_order:Typed.Toplevel_ident.t list
  -> treewalk:Treewalk.t
  -> runtime_types:Runtime_types.t
  -> Js_ast.Program.t Or_error.t
