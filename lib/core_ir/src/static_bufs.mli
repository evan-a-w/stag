open! Import

(** The static buffers ([Unsafe.Raw_ptr.static_buf]) of the run object of one
    piece of run code ([Lower.Jit]), by call site
    ([Compiled.Static_buf_site.Run]). Once a lowering of the code has finished,
    its call sites are known: lowering the code again, once its run object is
    unloaded, must reach exactly those, at the same sizes, and gives each the
    buffer it had. Lowering is deterministic, so a mismatch is a compiler bug:
    it raises. *)

(** A call site's buffer, of [bytes] bytes. *)
module Site : sig
  type t =
    { bytes : int
    ; static : Static_id.t
    }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

val create : unit -> t
val is_empty : t -> bool

(** One lowering of the code. *)
module Lowering : sig
  type static_bufs := t
  type t

  val create : static_bufs -> t

  (** The buffer of call site [site], of [bytes] bytes: the one it had, else,
      the first time the code is lowered, [add ()]. *)
  val find_or_add
    :  t
    -> site:int
    -> bytes:int
    -> add:(unit -> Static_id.t)
    -> Static_id.t

  (** Checks that the lowering reached every call site the code has. *)
  val finish : t -> unit
end
