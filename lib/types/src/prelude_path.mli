open! Import

(** Canonical names of the prelude's items. The prelude is outside the program's
    root module, and its canonical names start with [root ^ "."], which no
    program name does (a lowercase name is never a module). *)

val root : string

(** The path within the prelude of a value's canonical name (still a string: see
    docs/plans.md), if it is the prelude's. *)
val relative : string -> string option

(** Prims' canonical names are the prelude's under its module [prim_module]. *)
val prim_module : string

(** The prelude's module of intrinsics, named only within the prelude. *)
val intrinsic_module : string

(** The last name of a value's canonical name (still a string: see
    docs/plans.md), as declared: [x] of [M.N.x]. *)
val short_name : string -> string
