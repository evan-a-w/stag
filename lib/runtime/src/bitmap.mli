open! Import

(** Compact, immutable word-level pointer bitmap. Stored normalized (no trailing
    zero words). Construction raises if the requested extent exceeds the
    descriptor's unsigned 32-bit word count. *)

type t [@@deriving equal, compare, hash, sexp_of]

val empty : t
val is_empty : t -> bool

(** [0] if empty, otherwise [1 + max_set_bit_index]. *)
val ptrdata_words : t -> int

module Occupancy : sig
  type bitmap = t
  type t

  val empty : t
  val bitmap : t -> bitmap

  module Search : sig
    type t

    val empty : t
  end

  (** Reserve [[first,stop)] and require all overlaps (including zero bits)
      to agree. Requires a nonempty, nonnegative interval containing every
      set bit of [bits] relative to [first]. [aligned] means the candidate
      starts on a word boundary; only scalar-only candidates may be unaligned.
      On conflict, retry the same candidate at or beyond the returned word
      with the updated search state. *)
  val place
    :  t
    -> first:int
    -> stop:int
    -> bits:bitmap
    -> aligned:bool
    -> search:Search.t
    -> (t, int * Search.t) result
end

(** Copies and normalizes [words] by stripping trailing zero words. *)
val of_words : int64 array -> t

(** Returns a fresh copy of the normalized 64-bit bitmap words. *)
val to_words : t -> int64 array

(** Bitmap with only bit [i] set. Raises if [i < 0]. *)
val single : int -> t

(** Bitmap with bits [0 .. n - 1] set. Raises if [n < 0]. *)
val all_ones : int -> t

(** True iff [size_words >= 0], [ptrdata_words t = size_words], and every bit in
    [0 .. size_words - 1] is set. *)
val is_all_ones : t -> size_words:int -> bool

val mem : t -> int -> bool

(** Shifts every set bit left by [words] word positions. Raises if [words < 0]. *)
val shift : t -> words:int -> t

(** Repeats [t] [count] times, shifted by [i * stride_words] for
    [i = 0 .. count - 1]. Raises if [stride_words < 0] or [count < 0]. *)
val repeat : t -> stride_words:int -> count:int -> t

(** Combine consecutive runs over [[0, ptrdata_words)]. [run i] returns
    the bit and exclusive end of a nonempty run starting at [i]. *)
val of_runs : ptrdata_words:int -> run:(int -> bool * int) -> t

(** Bits in [[first_word .. last_word]] that are not set in [exclude]. *)
val of_word_range : first_word:int -> last_word:int -> exclude:t -> t

val union : t -> t -> t
val intersects : t -> t -> bool

(** Iterates set bit indices in ascending order. *)
val iter_set : t -> f:(int -> unit) -> unit

(** Iterates the maximal runs of set bits in ascending order. *)
val iter_set_runs : t -> f:(first:int -> count:int -> unit) -> unit

val to_word_indices : t -> int list

(** Maximum word count for an inline header bitmap (50 words = 400 bytes). *)
val max_inline_words : int

(** True iff [0 <= size_words <= max_inline_words] and
    [ptrdata_words t <= size_words]. *)
val fits_inline : t -> size_words:int -> bool

(** Returns bits [0..49] as an [int64]. Raises if [ptrdata_words t > 50]. *)
val inline_bits : t -> int64
