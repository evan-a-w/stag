open! Import

(** The identity of a coroutine literal ([fun p => e] or [fun p =>> e]): what
    makes its frame type distinct from every other literal's. Compared by [id]
    only; [loc] is the literal's, for messages. *)
type t =
  { id : int
  ; loc : Loc.t
  }
[@@deriving compare, equal, hash, sexp_of]

include Comparable.S_plain with type t := t
include Hashable.S_plain with type t := t
