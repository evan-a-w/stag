open! Import

(** Zero-based argument positions. [Value i] denotes the bits passed,
    [Contents i] the bytes reachable through that argument (not the address
    itself). Arguments not retained are borrowed for the dynamic extent of the
    call. *)
type source =
  | Value of int
  | Contents of int

type t =
  { result : source list
  ; retained : source list
  ; writes : (int * source list) list
  }

(** Exhaustive runtime ABI summary. [writes] lists possible output destinations
    and sources for each; a write with no dependencies carries no address bits.
    Scalar operations including comparisons carry input provenance. *)
val of_runtime_fn : Runtime_fn.t -> t
