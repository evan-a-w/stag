open! Import

(** What a value of a concrete type is made of, as [Stag_runtime_types] expands
    its type: each engine represents it from this, native memory by [to_shape]. *)

module Frame : sig
  module Held : sig
    (** As [Frame_decl.Held.Storage]: of a [Value] or [Instance], what it is at
        the frame's instance. *)
    type 'repr t =
      | Value of 'repr
      | Cell
      | Instance of 'repr
      | Static
    [@@deriving sexp_of]
  end

  type 'repr t =
    { held : 'repr Held.t list (** As [Frame_decl.t]'s [held]. *)
    ; layout : Frame_decl.Layout.t
    ; cases : (Frame_decl.Case.t * int list) list (** [Frame_decl.cases]. *)
    }
  [@@deriving sexp_of]
end

type t =
  | Scalar of
      { scalar : Shape.Scalar.t
      ; valid : (int * int) option
      } (** [int], [char], [bool] and the other builtin scalars. *)
  | Unit
  | Ptr
  (** A reference to what the value does not hold: [string], [exn], [ptr],
      [box], [array], closures, packages and meta values. *)
  | Tuple of t list
  | Record of t list
  (** A nominal or structural record's fields, structural ones sorted by label. *)
  | Variant of t list list
  (** A nominal variant's constructors' arguments, in declaration order. *)
  | Structural_variant of t list
  (** A structural variant's present cases' payloads, sorted by tag. *)
  | Var of Type.Id.t
  (** A generic type variable's instance ([Stag_runtime_types.repr_open] only,
      as are [Row] and [Maybe]). *)
  | Row of Type.Id.t
  (** Last of a [Record]'s fields or a [Structural_variant]'s cases: the entries
      of a generic row variable's instance. *)
  | Maybe of
      { presence : Type.Id.t
      ; repr : t
      } (** A field or case present if a generic presence variable is. *)
  | Frame of t Frame.t
  (** A coroutine literal's frame. A sealed frame is what its witness stands
      for. *)
  | Declared of
      { id : int
      ; repr : t
      }
  (** An instance of a declared type, expanded once and shared by each of its
      occurrences (by every [Stag_runtime_types.repr] of the same [t]): they
      have the same [id], by which a consumer computes what it derives from
      [repr] once. *)
[@@deriving sexp_of]

(** [Stag_runtime_types.shape]'s description of native memory, of a [repr] (not
    [repr_open]'s, which may have variables):
    - a scalar is itself and a unit an empty [Struct];
    - a tuple or record is a [Struct] of its fields, a variant a [Union] of a
      [Struct] per case;
    - a frame is a [Struct] of a [Ptr] (the closure that resumes it, so that a
      frame of a type not known where it is resumed is) and a [Union] of its
      [cases], each a [Struct] of the values it stores: a cell is its [Ptr];
    - a [Declared] is its [repr]'s shape, the one in the table by its [id]. *)
val to_shape : Shape.t Int.Table.t -> t -> Shape.t

(** What [memo] has for a [Declared]'s [id], or [f ()] stored there. *)
val memo_declared : 'a Int.Table.t -> id:int -> f:(unit -> 'a) -> 'a
