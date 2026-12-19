open! Import

(** [Stag.Layout.size_of] on the JavaScript backend: the bytes of a value as
    this backend represents it (see "Sizes" in docs/semantics.md).

    Each value is a slot of 8 bytes: a JS primitive ([int] a BigInt, [bool], a
    [char] number, [unit] [undefined], a string) or a reference to what the
    value does not hold ([ptr], [box], [array], closures, exceptions, packages,
    meta values). A value native code holds inline (a tuple, record,
    constructor, structural variant or coroutine frame) is an object or array
    the backend allocates for it, which it holds: 16 bytes of header and its
    properties or elements as values.
    - a tuple is an array of its components, and a record an object of its
      fields;
    - a constructor is an object of its tag and arguments, as large as the
      variant's largest; a structural variant an object of its tag and payload
      (a slot even without one);
    - a frame is an object of its step, state, captures and live values: the
      captures an array of what it captures, the live values an array of what is
      live at a suspension, as large as the largest suspension's. A cell, a
      polymorphic local and an implicit argument's value are held by reference. *)

(** What a size is made of where it depends on generic variables
    ([Runtime_types.repr_open]): what their instances give it. *)
module Atom : sig
  type t =
    | Bytes of Type.Id.t (** The bytes of a type variable's instance. *)
    | Fields of Type.Id.t
    (** The bytes of the entries of a row variable's instance, summed, as a
        record's fields. *)
    | Largest of Type.Id.t
    (** The bytes of the largest entry of a row variable's instance, as a
        structural variant's payloads, or 0. *)
    | Present of Type.Id.t
    (** Whether a presence variable's instance is present: a condition. *)
  [@@deriving compare, equal, sexp_of]

  val var : t -> Type.Id.t
end

module Size : sig
  type t = private
    | Const of int
    | Atom of Atom.t (** A [Bytes], [Fields] or [Largest]. *)
    | Sum of t list
    | Max of t list
    | If_present of Type.Id.t * t (** 0 unless the variable is present. *)
  [@@deriving sexp_of]

  val const : t -> int option

  (** What it is made of, in the order it reads them, without duplicates. *)
  val atoms : t -> Atom.t list
end

(** The size of a value of the [repr]. *)
val size : Runtime_types.Repr.t -> Size.t

(** The size of a value of a closed [repr]. *)
val bytes : Runtime_types.Repr.t -> int

(** The sum, or largest, of the sizes of a record's [Record] fields, or a
    structural variant's [Structural_variant] payloads, of a row: what [Fields]
    and [Largest] of a row variable are at that row. *)
val fields : Runtime_types.Repr.t list -> Size.t

val largest : Runtime_types.Repr.t list -> Size.t
