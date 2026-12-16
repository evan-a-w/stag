open! Import

(** What the frame of a coroutine literal ([Frame_id.Literal]) holds, as its
    check records it: one declaration every engine lays the frame out from, so
    that each gives it the same layout and size. *)

(** A local the frame holds. *)
module Held : sig
  module Storage : sig
    type t =
      | Value
      | Cell
      (** A [let mut] whose cell others share, so the frame holds a pointer to
          the cell: one captured from outside the literal, or one of its body
          that something nested in it refers to
          ([Suspension_plan.is_shared_cell]). *)
      | Static
      (** A polymorphic local, which each use instantiates anew: the frame holds
          nothing of it. *)
      | Instance
      (** The [Coroutine] instance a [yield_from] of a user coroutine resumes it
          through ([Suspension_plan.is_instance]): held by reference, as what
          the frame's copies share and none frees. *)
    [@@deriving sexp_of, compare, equal]
  end

  type t =
    { ty : Type.ty
    ; storage : Storage.t
    }
  [@@deriving sexp_of]
end

(** Which held values each state of the frame holds, by index into [held]. *)
module Layout : sig
  type t =
    { captures : int list (** In the order of [Suspension_plan.captures]. *)
    ; live : int list list
    (** Of each suspension, in order: [Suspension_plan.Suspension.live]. *)
    }
  [@@deriving sexp_of]
end

type t =
  { args : Type.ty list
  (** The frame type's arguments where the literal is: every type variable of
      [held] is in them, so matching them to an instance's gives its held types. *)
  ; held : Held.t list
  ; layout : Layout.t
  }
[@@deriving sexp_of]

(** Whether [a] and [b] hold the same, as copies of one literal: as many
    arguments, the same storage for each held value, and the same layout. The
    types they hold are then the same at the same arguments, as every variable
    of them is among the arguments. *)
val same_shape : t -> t -> bool

(** The cases of the frame's union, in order: [Start] holds the captures, the
    [i]th [Suspended] those and the values live at the [i]th suspension. *)
module Case : sig
  type t =
    | Start
    | Suspended of int
    | Done
    | Running
  [@@deriving sexp_of, compare, equal]

  val index : t -> suspensions:int -> int
end

(** Of each case, in order: the indices into [held] it stores, all but the
    [Static] ones. [Done] holds the captures (a frame holds them until it is
    freed, after it returns too), [Running] nothing (its run holds them). *)
val cases : t -> (Case.t * int list) list

(** The closure at the head of every literal's frame, which resumes it (so that
    a frame whose type is not known where it is resumed is). *)
module Resume : sig
  (** Of a coroutine [TCoroutine { arg; _ }]: [(ptr[coroutine], arg)]. *)
  val input : coroutine:Type.ty -> arg:Type.ty -> Type.ty

  val step : yield:Type.ty -> ret:Type.ty -> Type.ty

  (** [input -> step], of a [TCoroutine]; [None] of any other type. *)
  val closure : Type.ty -> Type.ty option
end
