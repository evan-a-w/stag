open! Import

(** Compiles a typechecked [Driver.t] (checked with [Stag_treewalk]) into a
    self-contained Node/Bun ESM JavaScript program string. *)
val emit_program : ?extern_imports:string list -> Driver.t -> string Or_error.t

(** As [emit_program], a program that runs [tests], the bodies of the program's
    expect tests, after its toplevel, over the protocol of
    [c_runtime/stag_harness.c]: with each [[%expect]] in them, by the index
    their markers name. *)
val emit_test_runner
  :  ?extern_imports:string list
  -> Driver.t
  -> Typed.Expr.t list
  -> (string * string Located.t list) Or_error.t

(** Compiles a typechecked [Driver.t] to JavaScript and writes it to [output]. *)
val compile_to_file
  :  ?extern_imports:string list
  -> Driver.t
  -> output:string
  -> unit Or_error.t
