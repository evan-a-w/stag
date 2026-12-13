open! Import

(** Finalized layout of a unified stack frame or partial-application payload.
    [bytes] is always a multiple of 8 bytes, and [ptr_bitmap] marks every 8-byte
    word holding a GC-traced pointer. *)
type t =
  { bytes : int
  ; ptr_bitmap : Bitmap.t
  }
[@@deriving sexp_of, equal, compare, hash]

include Hashable.S_plain with type t := t

val empty : t
val size_words : t -> int [@@zero_alloc]

module Builder : sig
  type frame_layout := t
  type t

  (** Creates a frame layout builder. When [with_owner] is [true], reserves word
      0 ([offset = 0], bit 0 in [ptr_bitmap]) for the frame's [env_owner]. *)
  val create : with_owner:bool -> unit -> t

  (** Number of 8-byte words covered by allocations so far: [(bytes + 7) / 8]. *)
  val word_count : t -> int

  (** Pads the current byte cursor up to the next 8-byte boundary. *)
  val align_to_word : t -> unit

  (** Reserve a word-aligned, word-padded region and return its byte offset.
      Like [alloc], checks the combined frame before modifying the builder. *)
  val alloc_region : t -> bytes:int -> ptr_bitmap:Bitmap.t -> int

  (** Reserves a [Slot.t] for a value of [layout]. Zero-size layouts return
      [{ offset = 0; layout }] without advancing the cursor. *)
  val alloc : t -> Layout.t -> Slot.t

  val finalize : t -> frame_layout
end
