open! Import

val quote_string : string -> string
val is_valid_ident_name : string -> bool
val expr_to_string : Js_ast.Expr.t -> string
val stmt_to_string : Js_ast.Stmt.t -> string
val program_to_string : Js_ast.Program.t -> string
