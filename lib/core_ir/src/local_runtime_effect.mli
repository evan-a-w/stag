open! Import

(** Zero-based argument positions. [Value i] denotes the bits passed,
    [Contents i] the bytes reachable through that argument (not the address
    itself). [Capture_payloads i] denotes the bytes addressed by entries of the
    capture vector, not the vector or the source addresses it contains.
    Arguments not retained are borrowed for the dynamic extent of the call. *)
type source =
  | Value of int
  | Contents of int
  | Capture_payloads of int
[@@deriving sexp_of]

type t =
  { result : source list
  ; retained : source list
  ; writes : (int * source list) list
  }
[@@deriving sexp_of]

(** Exhaustive runtime ABI summary. [writes] lists possible output destinations
    and sources for each; a write with no dependencies carries no address bits.
    Scalar operations including comparisons carry input provenance. *)
val of_runtime_fn : Runtime_fn.t -> t
