open! Import

(** Completing a coroutine literal's frame, and checking it is finite.

    A frame holds what is live across each of its suspensions by value, so one
    holding a value that holds the frame itself, directly or through other
    frames (not behind a [box], [ptr] or other indirection), would be infinitely
    large. *)

(** An implicit argument of the code around a literal: its module, and the type
    member it has in place of one of the parameter's. *)
module Instance : sig
  type t =
    { argument : Module_path.t
    ; type_ : Frames.Instance_type.t -> Type.ty option
    }
end

(** A coroutine literal of the component being checked. The last argument of its
    frame, its extension, is the variables of what the frame holds that its
    other arguments do not mention, so that instances of the frame hold their
    own. As those are only known once the literal's type is, it is added to as
    each [let] around it generalises, and closed when the component is. *)
module Pending : sig
  type t

  (** [extension] is a fresh variable; [ty], [arg] and [body] the literal's. *)
  val create
    :  Suspension_plan.t
    -> loc:Loc.t
    -> ty:Type.ty
    -> args:Type.ty list
    -> extension:Type.ty
    -> instances:Instance.t list
    -> arg:Typed.Pattern.t
    -> body:Typed.Expr.t
    -> t

  val coroutine_id : t -> Coroutine_id.t
end

(** Expose only the abstract types needed by a call to an unfinished template.
    This does not generalise the frame's variables. *)
val expose_parameters
  :  Fresh.t
  -> Pending.t
  -> rank:Type.Rank.t
  -> implicit_params:Type.Implicit_sig.t list
  -> unit

(** Before a [let] of rank [rank] generalises: adds to the extensions of
    [pending] the variables they are to have that it generalises, and marks
    [Frames.mark_resumed_through_frame] those whose code has other variables it
    generalises. The abstract types of [implicit_params] are included before
    each call substitutes the corresponding arguments. *)
val extend
  :  Fresh.t
  -> frames:Frames.t
  -> Pending.t list
  -> rank:Type.Rank.t
  -> implicit_params:Type.Implicit_sig.t list
  -> unit

(** Closes the extensions of [pending], before their component generalises (as
    [extend] at rank [0]), then reports each value live across a suspension of a
    frame of [pending] that holds its own frame by value. *)
val finish
  :  Type_env.t
  -> Fresh.t
  -> frames:Frames.t
  -> Pending.t list
  -> report:(Typecheck_error.t -> unit)
  -> unit

(** Once the [let]s around the literals of [pending] have generalised, each
    toplevel's included: marks those whose code has a mode variable one of them
    generalised that the literal's type does not name, which its instances then
    run at as where they are made ([Frames.mark_resumed_through_frame]). *)
val generalized : frames:Frames.t -> Pending.t list -> unit
