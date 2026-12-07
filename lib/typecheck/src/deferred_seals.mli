open! Import

(** The checks of the prelude's seals and module type definitions
    ([Seal_check]), when the prelude is checked with the program: each is run
    once used, so its errors are reported as a check sharing the prelude's units
    reports them ([Imports.Attribution.Seal]). *)
type t

val create : unit -> t
val add : t -> Seal_check.t -> (unit -> unit) -> unit

(** Marks the checks to run. *)
val use : t -> Seal_check.t list -> unit

(** Runs the checks marked, and those marked as they run, returning whether any
    ran. *)
val run_used : t -> bool
