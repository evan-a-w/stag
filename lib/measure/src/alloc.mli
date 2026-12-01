open! Import

(** What a routine allocated, or the counters it is the difference of. Floats,
    so that they can be averaged per iteration. *)

(** The OCaml GC's counters, of an interpreted routine: what it allocated on the
    heap (not on the stack). *)
module Ocaml : sig
  type t =
    { minor_words : float
    ; promoted_words : float
    ; major_words : float
    ; minor_collections : float
    ; major_collections : float
    }
  [@@deriving sexp]

  val zero : t
end

(** The stag runtime's counters, of a compiled routine. *)
module Stag : sig
  type t =
    { heap_words : float (** Of blocks allocated on the heap. *)
    ; stack_words : float (** Of blocks allocated on the data stack. *)
    ; collections : float
    }
  [@@deriving sexp]
end

type t =
  | Ocaml of Ocaml.t
  | Stag of Stag.t
[@@deriving sexp]

(** The counters of this process now, from [Gc.quick_stat], except the minor
    words, which it counts only up to the last minor collection in OCaml 5, from
    [Gc.minor_words]. *)
val read : unit -> t

(** [diff after before]. Raises if they are of different runtimes, as [add]. *)
val diff : t -> t -> t

val add : t -> t -> t

(** Each counter divided by [by]. *)
val div : t -> by:float -> t
