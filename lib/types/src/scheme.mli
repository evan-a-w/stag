open! Import

(** Instantiation and generalization of type schemes, whose quantified variables
    are [Generic]. *)

(** Replaces [Generic] variables by fresh ones at [rank], for a use [at] a
    location if given. The types one partial application
    [instantiate fresh ~rank] is applied to share their instances. *)
val instantiate : ?at:Loc.t -> Fresh.t -> rank:Type.Rank.t -> Type.ty -> Type.ty

(** Like [instantiate], additionally substituting any [Generic] row variable
    whose id is in [row_overrides] with the given concrete [Type.row], and
    returning [(generic_id, row_implicits, instantiated_var)] for every
    non-overridden [Generic] row variable carrying [Row_implicit] watchers. *)
val instantiate_with_rows
  :  ?at:Loc.t
  -> ?row_overrides:Type.row Int.Map.t
  -> Fresh.t
  -> rank:Type.Rank.t
  -> Type.ty
  -> Type.ty
     * (int * Canonical_name.t list * (Type.row, Type.bound) Type.Var.t) list

(** Returns [(generic_id, row_implicits)] for every [Generic] row variable
    reachable from [ty] that carries non-empty [Type.Var.row_implicits], in
    deterministic encounter order. *)
val row_implicit_vars : Type.ty -> (int * Canonical_name.t list) list

(** Like [instantiate], sharing one instantiation across all [args] (type, row
    and mode arguments). *)
val instantiate_args
  :  ?at:Loc.t
  -> Fresh.t
  -> rank:Type.Rank.t
  -> Type.arg list
  -> Type.arg list

(** Marks unbound variables of [tys] with rank greater than [rank] as [Generic],
    in place, along with those reached through their bounds and equalities.
    Variables that are not generalized but may still be used lose their bounds
    and equalities with generalized variables: the scheme keeps them, as a
    [Type.kept] of each generalized variable still in them once the scheme is
    simplified, and each instance adds them again, once. The variables not
    generalized in a kept bound, including the one bounded, are lowered to
    [rank]. Variables that can no longer be used keep theirs. An instance of
    what is kept is added to the variables not generalized, as the constraints
    that held through the generalized ones. The scheme is simplified to an
    equivalent one: entry types are simplified (see [Entry_types]), bounds and
    equalities that an instance can always satisfy are dropped, and generalized
    presences no instance can make [Present], such as ones with an equality
    between types that [Unify.clash], are [Absent]. [tys] must have every type
    that may share the variables generalized, as what is not seen in them may be
    simplified away or dropped. *)
val generalize : Fresh.t -> rank:Type.Rank.t -> Type.ty list -> unit

(** Makes the [Generic] variables of [tys], type and mode, ones of [rank] again,
    in place, with the constraints the scheme kept with variables it was not
    generalized with: the scheme is refined by unifying its own variables, and
    whatever shares them (such as the code it is the type of) sees it, before it
    is generalized anew. Instances made before are unaffected. [tys] must have
    every type of the scheme, as for [generalize]. Errs if a kept constraint no
    longer holds, as a variable outside the scheme has changed since. *)
val reopen
  :  Fresh.t
  -> rank:Type.Rank.t
  -> Type.ty list
  -> (unit, Unification_error.t) Result.t

(** Runs the [Watcher.generalize] of the variables [generalize] would
    generalize, with the same arguments: before it, and before anything that
    depends on the constraints they may add. *)
val generalize_watchers
  :  Fresh.t
  -> rank:Type.Rank.t
  -> Type.ty list
  -> Unification_error.t list

(** Makes each variable of [tys] still unknown, of any rank, equal to what is to
    have its structure ([Unify.fix_join]), reaching them as [generalize] would:
    for a weak toplevel, whose type is then fixed without being generalized. *)
val fix_joins : Fresh.t -> Type.ty list -> Unification_error.t list

(** Whether [generalize] would generalize any variable of [ty], type or mode. *)
val generalizes : rank:Type.Rank.t -> Type.ty -> bool

(** The ids of the type variables [generalize] would generalize. *)
val reachable_ids : rank:Type.Rank.t -> Type.ty list -> Int.Hash_set.t

module Reached : sig
  type t =
    | Ty of (Type.ty, Nothing.t) Type.Var.t
    | Row of (Type.row, Type.bound) Type.Var.t
    | Presence of (Type.presence, Type.presence_bound) Type.Var.t
end

(** The unbound variables of [tys] of rank at least [rank], with those reached
    through their bounds, as [generalize] reaches them. *)
val reached_vars : rank:Type.Rank.t -> Type.ty list -> Reached.t list

(** All the unbound variables of [tys], with those reached through their bounds. *)
val free_vars : Type.ty list -> Reached.t list

(** The mode variables of [tys] of rank at least [rank] that functions' sides,
    types' mode arguments and the bounds of their variables name. *)
val general_modes : rank:Type.Rank.t -> Type.ty list -> Mode.Var.t list

(** The mode variables of [tys] that functions' sides, types' mode arguments and
    the bounds of their unbound variables name, generic or not. *)
val modes : Type.ty list -> Mode.Var.t list
