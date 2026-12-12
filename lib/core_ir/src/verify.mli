open! Import

val check_program : Program.t -> unit Or_error.t

(** Check initialisers of definitions against all declarations. Split JIT
    objects need not include the dependencies of external initialisers. *)
val check_statics
  :  ?is_extern:(Static_id.t -> bool)
  -> Program.t
  -> unit Or_error.t

val check_fn : Program.t -> Func.t -> unit Or_error.t
val check_freestanding : Program.t -> unit Or_error.t
