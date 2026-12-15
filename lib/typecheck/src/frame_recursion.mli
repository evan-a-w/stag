open! Import

(** Completing a coroutine literal's frame, and checking it is finite.

    A frame holds what is live across each of its suspensions by value, so one
    holding a value that holds the frame itself, directly or through other
    frames (not behind a [box], [ptr] or other indirection), would be infinitely
    large. *)

(** A coroutine literal of the component being checked. The last argument of its
    frame, its extension, is the variables of what the frame holds that its
    other arguments do not mention, so that instances of the frame hold their
    own. As those are only known once the literal's type is, it is added to as
    each [let] around it generalises, and closed when the component is. *)
module Pending : sig
  type t

  (** [extension] is a fresh variable. *)
  val create
    :  Suspension_plan.t
    -> loc:Loc.t
    -> args:Type.ty list
    -> extension:Type.ty
    -> t

  val coroutine_id : t -> Coroutine_id.t
end

(** Before a [let] of rank [rank] generalises: adds to the extensions of
    [pending] the variables they are to have that it generalises. *)
val extend : Fresh.t -> Pending.t list -> rank:Type.Rank.t -> unit

(** Closes the extensions of [pending], before their component generalises, then
    reports each value live across a suspension of a frame of [pending] that
    holds its own frame by value. *)
val finish
  :  Type_env.t
  -> Fresh.t
  -> frames:Coroutine_frame_info.t Coroutine_id.Table.t
  -> sealed:Sealed_frames.t
  -> Pending.t list
  -> report:(Typecheck_error.t -> unit)
  -> unit
