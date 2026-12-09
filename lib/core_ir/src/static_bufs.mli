open! Import

(** The static buffers ([Unsafe.Raw_ptr.static_buf]) of the run object of one
    piece of run code ([Lower.Jit]), by call site, numbered in the order its
    lowering reaches them: lowering the same code again, once its run object is
    unloaded, gives each call site the buffer it had. *)
type t [@@deriving sexp_of]

val create : unit -> t
val is_empty : t -> bool

(** Over the call sites of one lowering of the code, from the first. *)
module Cursor : sig
  type static_bufs := t
  type t

  val create : static_bufs -> t

  (** The buffer of the next call site, of [bytes] bytes: the one an earlier
      lowering gave it, else [add ()], kept for later ones. Raises if the
      earlier lowering's call site was of another size. *)
  val next : t -> bytes:int -> add:(unit -> Static_id.t) -> Static_id.t

  (** Errs if an earlier lowering reached more call sites than this one. *)
  val finish : t -> unit Or_error.t
end
