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
      (** A pointer to a shared cell. This includes captured [let mut]s and
          recursive values whose initialisers suspend
          ([Suspension_plan.is_shared_cell]). *)
      | Pending (** An unfinished recursive cell or its initialisation guard. *)
      | Static
      (** A polymorphic local, which each use instantiates anew: the frame holds
          nothing of it. *)
      | Instance
      (** Held by reference, as what the frame's copies share and none frees
          ([Suspension_plan.is_instance]): a value of an implicit argument of
          the code around the literal, or the [Coroutine] instance a
          [yield_from] of a user coroutine resumes it through. *)
    [@@deriving sexp_of, compare, equal]
  end

  type t =
    { ty : Type.ty
    ; storage : Storage.t
    ; depends_on_pending : bool
    (** Whether a destructor could reach an unfinished recursive cell. *)
    }
  [@@deriving sexp_of]

  (** Whether the frame holds it: it is not [Static]. *)
  val is_stored : t -> bool

  (** Whether the frame derives a [Free] or [Copy] operation for this value. *)
  val owns_value : t -> bool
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
  ; held_apart : string list
  (** The values of implicit arguments with type variables of their own (named
      as the code refers to them) that the literal refers to, so holds what they
      refer to: other checks of its code (to other arguments) may hold
      otherwise. *)
  }
[@@deriving sexp_of]

(** [t]'s layout without its [Static] values, which are not in the frame: what a
    [Copy] or [Free] of the frame goes through, alike for every literal laid out
    alike ([same_shape]). *)
val stored_layout : t -> Layout.t

(** Whether frames of [a] and [b] are laid out alike: as many arguments, and in
    each case the same storage and pending dependencies for each value in the
    frame ([Static] ones are not). The types they hold are then the same at the
    same arguments, as every variable of them is among the arguments. *)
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

(** [t] with each abstract type of an implicit parameter of the code around the
    literal (a [Module_path.self] root's) a variable of the declaration, as its
    other variables are: an instance's arguments give it, as they give each
    instance's own frame its types. *)
val abstract_self_types : t -> id:(unit -> Type.Id.t) -> t
