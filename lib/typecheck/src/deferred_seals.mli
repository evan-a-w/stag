open! Import

(** The checks of the prelude's seals (elaborating a sealed module's signature,
    and matching the module against it) and module type definitions, when the
    prelude is checked with the program: each is run once something in its
    module is used, or the module type is, so its errors are reported as a check
    sharing the prelude's units reports them ([Imports.Attribution.Seal]). *)
type t

val create : unit -> t

(** Adds the check of the seal of the module, or of the module type, of
    canonical [name]. *)
val add : t -> string -> (unit -> unit) -> unit

(** Marks the checks of the seals of the modules the canonical [name] is in, or
    is (or of the module type it is), to run. *)
val use : t -> string -> unit

(** Runs the checks marked, and those marked as they run. *)
val run_used : t -> unit
