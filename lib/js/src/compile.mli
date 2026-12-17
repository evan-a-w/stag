open! Import

(** Compiles a typechecked [Driver.t] (checked with [Stag_treewalk]) into a
    self-contained Node/Bun ESM JavaScript program string. *)
val emit_program : ?extern_imports:string list -> Driver.t -> string Or_error.t

(** Compiles a typechecked [Driver.t] to JavaScript and writes it to [output]. *)
val compile_to_file
  :  ?extern_imports:string list
  -> Driver.t
  -> output:string
  -> unit Or_error.t
