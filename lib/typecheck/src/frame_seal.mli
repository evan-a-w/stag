open! Import

(** Gives the coroutine frames written [_] (or not written) in a signature's
    [val value : ty] their meaning: [wildcards] are their variables, in the
    order elaborated, and [ty] is not yet generalised. One where [ty] gives out
    a coroutine (a covariant or invariant position) becomes the sealed frame
    [Sealed { value; index; ability }] over [ty]'s other type variables in order
    of first occurrence, where [index] is its position in [wildcards]; one where
    [ty] only takes a coroutine in stays a variable, so the value is polymorphic
    in it, and is an error if written with an ability. *)
val seal_val
  :  Fresh.t
  -> Type_env.t
  -> viewpoint:Module_scope.t
  -> value:Canonical_name.t
  -> wildcards:Frame_wildcard.t list
  -> Type.ty
  -> Typecheck_error.t list

(** The abstract types of a signature that its implementation does not define,
    each inferred from the first [val] of the signature mentioning it, as a
    sealed frame is. *)
module Abstract_types : sig
  type t

  val create : unit -> t

  (** [name] is to be inferred. *)
  val add : t -> Canonical_name.t -> unit

  (** [name] is inferred to be [witness] (over its parameters). *)
  val infer : t -> Canonical_name.t -> Frame_witness.t -> unit

  (** [name] could not be inferred, and that was reported. *)
  val reported : t -> Canonical_name.t -> unit

  (** Those not inferred, nor reported. *)
  val undetermined : t -> Canonical_name.t list
end

(** The sealed frames and abstract types still to infer of one [val], opened for
    checking its implementation. *)
module Opened : sig
  type t

  (** The type with each sealed frame of the [val] replaced by a fresh variable
      (one per frame, wherever it occurs), each abstract type to infer by a
      fresh variable (one per occurrence), and each one inferred by its
      definition. *)
  val ty : t -> Type.ty

  (** The coroutine literals whose frames [got] (the implementation's type) has
      where [t] has a sealed frame, as the two are laid side by side, each with
      the frame type [got] has there. *)
  val literals_at_sealed : t -> got:Type.ty -> (Coroutine_id.t * Type.ty) list

  (** [ty t] with the sealed frames where [got] has these [literals] as
      [Type.error], which unifies with them: what is left to check of [got] once
      they are reported. *)
  val ty_with_literals
    :  Fresh.t
    -> t
    -> got:Type.ty
    -> Coroutine_id.t list
    -> Type.ty
end

(** Opens the sealed frames [Sealed { value; _ }] and the [abstract_types] of
    [ty], an instance of [value]'s scheme in a signature, at [rank]. *)
val open_
  :  Fresh.t
  -> rank:Type.Rank.t
  -> value:Canonical_name.t
  -> abstract_types:Abstract_types.t
  -> Type.ty
  -> Opened.t

module Found : sig
  type t =
    { frames : (Frame_id.t * Frame_witness.t) list
    (** Each sealed frame the implementation gives one, other than itself. *)
    ; abstract_types : (Canonical_name.t * Frame_witness.t) list
    }
end

module Not_found : sig
  type t =
    | Frame of int (** The sealed frame of this index. *)
    | Abstract_type of Canonical_name.t
end

(** Once the implementation's type has been related to [Opened.ty], what each
    opened frame and abstract type was given: one type over the frame's (or the
    abstract type's) arguments, which must still be distinct variables, that
    mentions no other variable. *)
val witnesses : Fresh.t -> Opened.t -> (Found.t, Not_found.t) Result.t
