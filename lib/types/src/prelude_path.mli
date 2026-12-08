open! Import

(** Canonical names of the prelude's items. The prelude is outside the program's
    root module, and its canonical names start with [root ^ "."], which no
    program name does (a lowercase name is never a module). *)

val root : string

(** Prims' canonical names are the prelude's under its module [prim_module]. *)
val prim_module : string

(** The prelude's module of intrinsics, named only within the prelude. *)
val intrinsic_module : string
