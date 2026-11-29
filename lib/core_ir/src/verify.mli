open! Import

val check_program : Program.t -> unit Or_error.t
val check_fn : Program.t -> Func.t -> unit Or_error.t
val check_freestanding : Program.t -> unit Or_error.t
