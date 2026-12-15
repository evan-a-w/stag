open! Import

(** What each sealed frame ([Frame_id.Sealed], a signature's [[_]]) stands for:
    found when the implementation is checked against the signature, so that
    lowering can see through it. A [Witness.t] is also what an abstract type of
    a signature its implementation leaves undefined is inferred to be. *)

module Witness : sig
  (** [Sealed id] over [params] (distinct [Generic] variables, in the order of
      the frame's [args]) is [definition], which mentions no other variable. *)
  type t =
    { params : (Type.ty, Nothing.t) Type.Var.t list
    ; definition : Type.ty
    }
  [@@deriving sexp_of]

  (** [definition] with [params] replaced by the types given, in order. *)
  val instantiate : t -> Fresh.t -> Type.ty list -> Type.ty
end

type t

val create : unit -> t

(** Records [id]'s witness, keeping an earlier one: an implementation is checked
    against its signature once, so a second is of the same definition. *)
val record : t -> Frame_id.t -> Witness.t -> unit

val find : t -> Frame_id.t -> Witness.t option

(** The type [TFrame { id; args }] stands for, if [id] has a witness. *)
val expand : t -> Fresh.t -> Frame_id.t -> Type.ty list -> Type.ty option

(** [ty], canonical, or if it is a sealed frame with a witness, what that stands
    for, through any number of sealings: a sealed frame without one is kept. *)
val resolve : t -> Fresh.t -> Type.ty -> Type.ty
