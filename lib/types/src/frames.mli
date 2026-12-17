open! Import

(** What each frame type ([Type.TFrame]) of a program stands for, as its check
    finds it: one store, shared by the typechecker and the engines that lay
    frames out, so that they agree. *)
type t

val create : unit -> t

(** An abstract type of an implicit parameter of the code around a literal: of
    its [param]th (outermost first), the type [name] of its module [segments]. *)
module Instance_type : sig
  type t =
    { param : int
    ; segments : Module_path.segment list
    ; name : string
    }
  [@@deriving sexp_of, equal]
end

module Instance_types : sig
  type t =
    | Held of Instance_type.t list
    (** The abstract types of implicit parameters the generic check of the
        literal found its frame holds by value, in order. *)
    | Constructors_held
    (** It holds values of type constructors with parameters of implicit
        parameters, which no frame variable stands for: reported, so the frame
        is no one layout. *)
  [@@deriving sexp_of]
end

val record_instance_types : t -> Coroutine_id.t -> Instance_types.t -> unit

(** [None] until the literal's generic check is closed. *)
val instance_types : t -> Coroutine_id.t -> Instance_types.t option

(** Records the frame of the literal [id]. A literal is checked once, but a
    check that is undone and redone records it anew, so a later one replaces an
    earlier. *)
val record_literal : t -> Coroutine_id.t -> Frame_decl.t -> unit

module Copy_mismatch : sig
  type t =
    | Other_literal of { recorded : Loc.t }
    (** [id] is recorded as the literal at [recorded]: the copy is of a literal
        of another program. *)
    | Other_shape
    (** The copy holds other values than the literal ([Frame_decl.same_shape]),
        as its splices refer to locals of the code they are in. *)
end

(** Of a copy in code of the literal [id] ([Source.Expr.Coroutine.literal]),
    checked as it: records [decl] if [id] has none, as of a run of code from
    elsewhere, and otherwise keeps the one recorded, which frames of [id] are
    laid out by. *)
val record_copy
  :  t
  -> Coroutine_id.t
  -> Frame_decl.t
  -> (unit, Copy_mismatch.t) Result.t

val find_literal : t -> Coroutine_id.t -> Frame_decl.t option

(** Once the literal [id]'s frame arguments are complete:
    [Frame_decl.abstract_self_types] of its declaration. *)
val close_literal : t -> Coroutine_id.t -> id:(unit -> Type.Id.t) -> unit

(** Records that a resume of a frame of the literal [id] must go through the
    frame, which runs the code of the literal that made it, rather than call the
    code its type names: as the code of [id] depends on type variables of the
    code around it that its frame's arguments do not take (instances of it at
    the same arguments may run differently), or as frames of [id] may be of
    another literal's type, or of a type other literals' frames are of (a
    specialisation's literal of the code it specialises). *)
val mark_resumed_through_frame : t -> Coroutine_id.t -> unit

(** Whether every frame of the literal [id] at the same arguments runs the same
    code, so that a resume knowing its frame's type can call its resume
    function: [id] is not site dependent, and has no copy (a copy's spliced code
    may differ), and is not [mark_resumed_through_frame]. Once false, it stays
    false. *)
val resumes_by_type : t -> Coroutine_id.t -> bool

module Sealed : sig
  (** The functions a sealed frame's [Free] (and [Copy]) instance is made of,
      taking the instances of what the frame is over as implicit arguments. *)
  module Instances : sig
    type t =
      { free : Canonical_name.t
      ; copy : Canonical_name.t option
      }
  end

  (** What a sealed frame stands for, and the module whose implementation gives
      it. *)
  type t =
    { witness : Frame_witness.t
    ; owner : Module_path.t
    }
end

(** Records a sealed frame, keeping an earlier record: an implementation is
    checked against its signature once, so a second is of the same definition. *)
val record_sealed : t -> Frame_id.t -> Sealed.t -> unit

val find_sealed : t -> Frame_id.t -> Sealed.t option

(** Every sealed frame recorded, in no particular order. *)
val sealed : t -> (Frame_id.t * Sealed.t) list

(** The type [TFrame { id; args }] stands for, if [id] is sealed and has a
    witness. *)
val expand_sealed
  :  t
  -> id:(unit -> Type.Id.t)
  -> Frame_id.t
  -> Type.ty list
  -> Type.ty option

(** [ty], canonical, or if it is a sealed frame with a witness, what that stands
    for, through any number of sealings: a sealed frame without one is kept. *)
val resolve : t -> id:(unit -> Type.Id.t) -> Type.ty -> Type.ty

(** [ty] with every sealed frame in it that has a witness replaced by what it
    stands for, through any number of sealings: two types that are the same
    frame once seen through are then equal. *)
val resolve_deep : t -> id:(unit -> Type.Id.t) -> Type.ty -> Type.ty
