open! Import

(** Opt-in checks of what the GC and compiled code assume of each other, for
    testing: set the environment variable [STAG_GC_DEBUG] (to anything) when
    compiling and when running. Compiled code then fills the frame words the GC
    doesn't trace with junk when it allocates a frame, so a scalar read before
    it is written changes the program's output; the C runtime collects at every
    allocation and fills freed blocks with junk (see [stag_rt_debug_from_env] in
    [c_runtime]). *)

val env_var : string

(** Whether [env_var] is set now: the default of [Emit.emit]'s [gc_debug]. *)
val enabled : unit -> bool

(** The byte junk is made of. *)
val junk_byte : int
