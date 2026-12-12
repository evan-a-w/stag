open! Import

val check_program : Program.t -> unit Or_error.t

(** Check every declaration's layout. Resolve references only in definitions:
    split JIT objects need not include dependencies of external initialisers. *)
val check_statics
  :  ?is_extern:(Static_id.t -> bool)
  -> Program.t
  -> unit Or_error.t

val check_fn : Program.t -> Func.t -> unit Or_error.t
val check_freestanding : Program.t -> unit Or_error.t
