open! Import

(** The layout of a heap block in the single-base mixed layout:
    - [fixed layout]: a single value of [layout], represented as:
      - [Bytes] if pointer-free;
      - [Ptr_only] if [Layout.is_ptr_only layout];
      - [Inline_bitmap] if mixed and [size_words <= 50];
      - [Desc_fixed] if mixed and [size_words > 50].
    - [array elt]: a dynamic array of [capacity] elements of [elt]:
      - [Bytes] if pointer-free (with exact byte length when [bytes > 0], or a
        hidden 8-byte capacity word at offset 0 when [bytes = 0]);
      - [Ptr_only] if [Layout.is_ptr_only elt];
      - [Desc_array] if mixed (payload word 0 stores [uint64_t capacity],
        elements start at byte offset 8). *)

module Array_header : sig
  (** Dynamic array header block: 3 words ([length], [capacity], [data_ptr]),
      encoded as [Inline_bitmap] with bit 2 set. *)

  val size_words : int
  val length_offset : int
  val capacity_offset : int
  val data_offset : int
  val bitmap : int64
  val header : Header.Color.t -> Header.t [@@zero_alloc]
end

module Repr : sig
  type t = private
    | Bytes of { length : int }
    | Ptr_only of { size_words : int }
    | Inline_bitmap of
        { size_words : int
        ; bitmap : int64
        }
    | Desc_fixed of
        { size_words : int
        ; ptr_bitmap : Bitmap.t
        }
    | Desc_array of
        { elem_bytes : int
        ; elem_bitmap : Bitmap.t
        ; capacity : int
        }
  [@@deriving sexp_of, equal]

  (** Checked fixed-block classification, also used for shadow frames and
      statics that have no [Layout.t]. Traced blocks must be word-padded. *)
  val fixed : bytes:int -> ptr_bitmap:Bitmap.t -> t

  val fixed_words : size_words:int -> ptr_bitmap:Bitmap.t -> t
  val needs_desc : t -> bool
  val header_inline : t -> Header.Color.t -> Header.t
end

type t [@@deriving sexp_of]

val fixed : Layout.t -> t
val array : Layout.t -> t
val is_fixed : t -> bool
val layout : t -> Layout.t
val element : t -> Layout.Element.t option

(** True iff payload word 0 stores [uint64_t capacity] ([Desc_array] or
    zero-size-element array). *)
val has_capacity_word : t -> bool

(** Byte offset where elements start: [8] if [has_capacity_word], else [0]. *)
val elements_offset : t -> int

(** As [elements_offset (array layout)], without allocating a [Block.t]. *)
val array_elements_offset : Layout.t -> int

(** Maximum element count for a dynamic array, including the capacity word in
    the payload size limit where necessary. Raises for an unencodable stride. *)
val max_array_capacity : Layout.t -> int

(** Check a known count, validating the element descriptor even at zero. *)
val array_capacity_fits : Layout.t -> length:int -> bool

(** [length] must be [0] for a [fixed] block and [>= 0] for an [array] block.
    Raises for an unencodable header, descriptor, or capacity. *)
val repr : t -> length:int -> Repr.t

(** True iff [t] requires an external descriptor ([Desc_fixed] or [Desc_array]). *)
val needs_desc : t -> bool

(** Builds a header without allocating a descriptor. Raises if [needs_desc t]. *)
val header_inline : t -> length:int -> Header.Color.t -> Header.t

(** Builds a header, interning a descriptor via [alloc_type_desc] /
    [alloc_array_desc] when needed. *)
val header
  :  t
  -> length:int
  -> alloc_type_desc:(size_words:int -> ptr_bitmap:Bitmap.t -> Memory.Addr.t)
  -> alloc_array_desc:(elem_bytes:int -> elem_bitmap:Bitmap.t -> Memory.Addr.t)
  -> Header.Color.t
  -> Header.t

(** Recovers the element count from a header when [not (has_capacity_word t)].
    Raises if [has_capacity_word t] or on a header of the wrong kind. *)
val length : t -> Header.t -> int
