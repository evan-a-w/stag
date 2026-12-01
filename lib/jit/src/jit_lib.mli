open! Import

(** The path of the stag_jit_runner library for a program compiled by the
    executable [executable] (default [Sys.executable_name]) to load:
    [$STAG_JIT_LIB], else beside it in the build tree, else in its install
    prefix's [lib/stag]. *)
val find : ?executable:string -> unit -> string Or_error.t
