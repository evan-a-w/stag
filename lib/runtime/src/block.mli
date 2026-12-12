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

module Repr : sig
  type t =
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

(** [length] must be [0] for a [fixed] block and [>= 0] for an [array] block. *)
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
