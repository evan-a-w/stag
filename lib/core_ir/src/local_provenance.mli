open! Import

(** Check stack-address provenance after structural verification. Inputs are
    symbolic: passing a borrowed aggregate's address is not passing its
    contents. Tracks explicit data flow (including comparison results), not
    information leaked by control flow. *)
val check_program : Program.t -> unit Or_error.t
