open! Import

(** The 64-bit word before every heap/data-stack/static block: a pointer to a
    block points to its first field, its header at [addr - 8]. Matches
    [c_runtime/stag_rt.h] and [stag_runtime/header.stag] bit for bit:
    - Bits [0..1]: [Color] ([0 = Unmarked], [1 = Marked], [2 = Immortal]).
    - Bits [2..4]: [Kind] (bits [5..7] reserved/0):
      - [0 = Ptr_only]: bits [8..63] = [size_words] (all words are GC ptrs).
      - [1 = Bytes]: bits [8..63] = exact byte [length];
        [size_words = (length + 7) / 8] (no pointers).
      - [2 = Free]: bits [32..63] = [size_words].
      - [3 = Handle]: bits [8..31] = 1, bits [32..63] = [size_words = refs + 1]
        (word 0 = OCaml ID, words [1..refs] = traced ptrs).
      - [4 = Inline_bitmap]: bits [8..13] = [size_words] ([0..50]), bits
        [14..63] = 50-bit pointer bitmap.
      - [5 = Desc_fixed]: bits [8..63] = 56-bit pointer to [stag_type_desc_t].
      - [6 = Desc_array]: bits [8..63] = 56-bit pointer to [stag_array_desc_t],
        with payload word 0 storing [uint64_t capacity] and elements at [+8]. *)

module Kind : sig
  type t =
    | Ptr_only
    | Bytes
    | Free
    | Handle
    | Inline_bitmap
    | Desc_fixed
    | Desc_array
  [@@deriving sexp_of, equal, enumerate]
end

module Color : sig
  type t =
    | Unmarked
    | Marked
    | Immortal (** Static data: never marked, swept or freed. *)
  [@@deriving sexp_of, equal, enumerate]
end

type t : bits64

val max_size_words : int
val max_ptr_only_words : int
val max_length : int
val max_inline_words : int

(** The low 8 bits of a header word encoding [kind] and [color]. *)
val low_byte : kind:Kind.t -> Color.t -> int
[@@zero_alloc]

(** Raises unless [0 <= size_words <= max_ptr_only_words]. *)
val ptr_only : size_words:int -> Color.t -> t
[@@zero_alloc]

(** Raises unless [0 <= length <= max_length]. *)
val bytes : length:int -> Color.t -> t
[@@zero_alloc]

(** [Unmarked]. Raises unless [0 <= size_words <= max_size_words]. *)
val free : size_words:int -> t
[@@zero_alloc]

(** [Unmarked]. One word for its metadata ID, then [refs] pointer words. Raises
    unless [0 <= refs < max_size_words]. *)
val handle : refs:int -> t
[@@zero_alloc]

(** Raises unless [0 <= size_words <= max_inline_words] and [bitmap] has no set
    bits at or above [size_words]. *)
val inline_bitmap : size_words:int -> bitmap:int64_u -> Color.t -> t
[@@zero_alloc]

(** Raises unless [desc] is non-null, 8-byte aligned, and fits in 56 bits. *)
val desc_fixed : desc:Memory.Addr.t -> Color.t -> t
[@@zero_alloc]

(** Raises unless [desc] is non-null, 8-byte aligned, and fits in 56 bits. *)
val desc_array : desc:Memory.Addr.t -> Color.t -> t
[@@zero_alloc]

(** The following raise on a header with an unknown kind or colour. *)

val kind : t -> Kind.t [@@zero_alloc]
val color : t -> Color.t [@@zero_alloc]
val with_color : t -> Color.t -> t [@@zero_alloc]

(** Payload word count of a fixed header (all kinds except [Desc_array], which
    raises because its size depends on payload word 0). *)
val size_words : t -> int
[@@zero_alloc]

(** Payload word count of a live block at [addr] with header [t] (all 7 kinds,
    reading capacity at [addr] for [Desc_array]). *)
val block_size_words : Memory.Addr.t -> t -> int
[@@zero_alloc]

val has_ptrs : t -> bool [@@zero_alloc]

(** Raises unless [Bytes]. *)
val length : t -> int [@@zero_alloc]

(** Raises unless [Inline_bitmap]. *)
val inline_bitmap_bits : t -> int64_u
[@@zero_alloc]

(** Raises unless [Desc_fixed] or [Desc_array]. *)
val desc_addr : t -> Memory.Addr.t
[@@zero_alloc]

val to_int64 : t -> int64_u [@@zero_alloc]
val of_int64 : int64_u -> t [@@zero_alloc]
val equal : t -> t -> bool [@@zero_alloc]
val sexp_of_t : t -> Sexp.t

(** The header of the block at [addr]. *)
val load : Memory.Addr.t -> t
[@@zero_alloc]

val store : Memory.Addr.t -> t -> unit [@@zero_alloc]
