open! Import

(** Returns the runtime JS identifier for a built-in prelude exception's tag
    descriptor (e.g. [$exnDivisionByZero]), if [name] is one of the built-in
    runtime exceptions. *)
val builtin_exn_tag_ident : Canonical_name.t -> Js_ast.Ident.t option

(** Generates the Node/Bun ESM runtime preamble statements, importing any
    [--js-extern] modules listed in [extern_imports]. *)
val prelude_stmts : extern_imports:string list -> Js_ast.Stmt.t list

(** Pretty-printed ESM runtime preamble string. *)
val prelude : extern_imports:string list -> string
