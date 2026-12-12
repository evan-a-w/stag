open! Import

(** How a value of a [Shape.t] is laid out in a single contiguous byte range of
    [bytes] bytes (a multiple of [align]), with scalars and traced pointers
    interleaved in declaration order (Go/C-style) and a fixed word-level pointer
    bitmap ([ptr_bitmap], bounded by [ptrdata]). Every place within a value is a
    single byte offset from the value's base.

    A union is tagged or niche-filled (one case stored as itself, the others as
    values its type never has at one of its leaves), whichever is smaller.
    Scalars and pointers never share a word across cases, so each union type has
    a single fixed pointer bitmap. A case that is uninhabited and of no size is
    never stored, so takes no room. *)

type t [@@deriving sexp_of, compare, equal, hash]

(** Errs on a [repr C] union with no cases or conflicting pointer/scalar words,
    a valid range that is empty, exceeds its scalar or is of [Code], a negative
    array length, or a layout exceeding the representable byte or bitmap extent. *)
val of_shape : Shape.t -> t Or_error.t

(** Total size in bytes, always a multiple of [align]. *)
val bytes : t -> int

(** Power of 2 [>= 1]; always [>= 8] whenever [has_ptrs t]. *)
val align : t -> int

(** Byte offset just past the last pointer word (multiple of 8); [0] iff
    pointer-free. *)
val ptrdata : t -> int

val ptr_bitmap : t -> Bitmap.t
val has_ptrs : t -> bool

(** True iff [bytes > 0], [bytes mod 8 = 0], and every word is a pointer. *)
val is_ptr_only : t -> bool

(** Whether any value has the layout: not of a union all of whose cases are
    uninhabited, nor of a struct with such a field (which still has its fields'
    size), nor a non-empty array of such. *)
val inhabited : t -> bool

(** Of the same size, alignment, [ptrdata] and pointer bitmap, so a value of one
    can be copied as the other: [Unsafe.transmute] between them is allowed. *)
val transmutable : t -> t -> bool

module Path : sig
  module Step : sig
    type t =
      | Field of int (** In declaration order, whatever the repr. *)
      | Case of int
      | Index of int
    [@@deriving sexp_of, compare, equal, hash]
  end

  type t = Step.t list [@@deriving sexp_of, compare, equal, hash]
end

(** Where a part of a value is, as a byte offset from the value's base. A case
    never stored is of no size, at offset 0. *)
module Place : sig
  type nonrec t =
    { offset : int
    ; layout : t
    }
  [@@deriving sexp_of, compare, equal, hash]
end

(** Raises on a path that does not fit [t]. *)
val place : t -> Path.t -> Place.t

(** The byte offset of [&] of the part at [path] from the value's base. A
    zero-size part's is [0]: its own offset may be the end of the value, which
    the GC would not see as within it. Raises on a path that does not fit [t]. *)
val address_offset : t -> Path.t -> int

(** Of an [Array], for indices known only at run time. *)
module Element : sig
  type nonrec t =
    { stride : int
    ; layout : t
    }
  [@@deriving sexp_of, compare, equal, hash]
end

val element : t -> Element.t option

module Leaf : sig
  type t =
    | Scalar of
        { offset : int
        ; scalar : Shape.Scalar.t
        }
    | Ptr of { offset : int }
    (** As an unsigned 64-bit value at an 8-byte aligned offset. *)
  [@@deriving sexp_of, compare, equal, hash]

  val offset : t -> int
  val bytes : t -> int
end

(** Values no value of [t] has at [leaf]: [available] of them from [start],
    wrapping around the leaf's width. *)
module Niche : sig
  type t =
    { leaf : Leaf.t
    ; start : int
    ; available : int (** Saturated at [Int.max_value]. *)
    }
  [@@deriving sexp_of, compare, equal, hash]
end

(** The niche with the most values, if any. A union's is what its discriminant
    leaves unused. *)
val niche : t -> Niche.t option

(** How a union's case is stored. A case's contents are at [place t [Case i]]. *)
module Discriminant : sig
  type t =
    | Uninhabited (** No case is ever stored: zero size. *)
    | Single of { case : int } (** The only case ever stored. *)
    | Tag of Leaf.t (** Holds the case's index. *)
    | Niche of
        { leaf : Leaf.t
        ; untagged : int (** The case whose own value is there. *)
        ; first : int
        ; last : int
        ; start : int
        (** Case [c] in [first, last], other than [untagged], is stored as
            [start + c - first], wrapping. Any other value is [untagged]. *)
        }
  [@@deriving sexp_of, compare, equal, hash]
end

(** Of a [Union]. *)
val discriminant : t -> Discriminant.t option

(** How to write a whole value of a case of the union at a path, relative to the
    root value's base:
    1. Zero the 8-byte pointer words at every offset in [ptr_offsets].
    2. Write the case's contents at [place t (path @ [Case case])].
    3. Write [discriminant], if any, at its leaf offset. *)
module Write_plan : sig
  type t =
    { ptr_offsets : int list
    ; discriminant : (Leaf.t * int) option
    (** The value to write at the leaf, modulo its width. *)
    }
  [@@deriving sexp_of, compare, equal, hash]
end

(** Raises unless [path] is of a union, and [case] one of it that is stored. *)
val write_plan : t -> Path.t -> case:int -> Write_plan.t
