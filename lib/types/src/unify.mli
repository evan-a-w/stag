open! Import

(** Unification of types, rows and presences, and row bounds. Variables bound
    are rank lowered and occurs checked, allowing cycles through records and
    variants. Cyclic types are unified coinductively. The types of entries with
    the same presence are only unified if it is [Present], as an entry's type
    doesn't matter when it is [Absent]. *)

(** Runs [f] under an undo transaction: if [f] returns [Error _] or raises, all
    type/row/presence/mode mutations performed by [f] are rolled back. *)
val atomically : (unit -> ('a, 'e) Result.t) -> ('a, 'e) Result.t

val unify_ty
  :  Fresh.t
  -> ty1:Type.ty
  -> ty2:Type.ty
  -> (unit, Unification_error.t) Result.t

val unify_row
  :  Fresh.t
  -> row1:Type.row
  -> row2:Type.row
  -> (unit, Unification_error.t) Result.t

(** Fails with [error] if [presence] is or must be [Present]. *)
val make_absent
  :  Fresh.t
  -> Type.presence
  -> error:'error
  -> (unit, 'error) Result.t

module Presence_error : sig
  type t =
    | Conflict (** A presence must be both [Present] and [Absent]. *)
    | Unification of Unification_error.t
  [@@deriving sexp_of]
end

(** Constrains [presence <= bound]: if [presence] is [Present] so is [bound].
    Between unknown presences, this adds a bound to both, whatever their ranks. *)
val presence_at_most
  :  Fresh.t
  -> presence:Type.presence
  -> bound:Type.presence
  -> (unit, Presence_error.t) Result.t

(** Makes [presence1] and [presence2] equal, binding the variable of [presence1]
    if both are variables. *)
val unify_presence
  :  Fresh.t
  -> presence1:Type.presence
  -> presence2:Type.presence
  -> (unit, Presence_error.t) Result.t

(** Whether two types can't be unified whatever their variables become.
    Conservative: cyclic types may be found not to clash. *)
val clash : Type.ty -> Type.ty -> bool

(** Unifies [ty1] and [ty2] if [presence] is or becomes [Present]: while it is
    unknown, the equality is a bound of its variable, dropped if it becomes
    [Absent]. If [ty1] and [ty2] [clash], [presence] becomes [Absent]. *)
val unify_if_present
  :  Fresh.t
  -> presence:Type.presence
  -> ty1:Type.ty
  -> ty2:Type.ty
  -> (unit, Unification_error.t) Result.t

(** Lowers the ranks of the variables of [ty] to at most [rank], so that they
    are not generalized at greater ranks. *)
val lower_ty : rank:Type.Rank.t -> Type.ty -> unit

(** Checks that [ty] contains no local-module abstract type or module path of
    rank greater than [rank], failing with [Abstract_type_escapes] if one is
    found. *)
val check_no_escape
  :  rank:Type.Rank.t
  -> Type.ty
  -> (unit, Unification_error.t) Result.t

(** Makes [row] a record's or variant's: none of its entries, including those it
    later gets, is [assigned]. *)
val in_record : Fresh.t -> Type.row -> (unit, Unification_error.t) Result.t

(** Constrains every entry [row] has, or later gets, to also be an entry of
    [bound]. Names in [shadowed] are hidden by earlier entries of the row the
    constraint is about, so are not constrained. A variable [row] gets the bound
    whatever the ranks of the variables in it. *)
val constrain_row
  :  ?locks:Mode.Lock_chain.Lock.t list
  -> ?loc:Loc.t
  -> ?viewpoint:Module_path.t option
  -> Fresh.t
  -> row:Type.row
  -> bound:Type.row
  -> shadowed:String.Set.t
  -> (unit, Unification_error.t) Result.t

(** Applies an assignment lock-chain constraint once [assigned] is or becomes
    [Present]; dropped if [assigned] becomes [Absent]. *)
val constrain_if_assigned
  :  Fresh.t
  -> assigned:Type.presence
  -> Type.assign_constraint
  -> (unit, Unification_error.t) Result.t

(** The type and mode of the first entry for [name] in [row], which must be
    present. [rank] is that of the variable standing for the type in the error
    if [row] lacks [name]. If [assigned], the entry must be assigned too. *)
val present_entry
  :  ?assigned:bool
  -> Fresh.t
  -> row:Type.row
  -> name:string
  -> rank:Type.Rank.t
  -> (Type.ty * Entry_modes.t, Unification_error.t) Result.t

(** Like [Fresh.var], for a type that values are used at by variance (a scheme's
    instance, a match's result): [sub_ty] relates what is used at it by variance
    even while either is unknown, so it becomes their join. *)
val join_var : Fresh.t -> rank:Type.Rank.t -> (Type.ty, Nothing.t) Type.Var.t

(** Makes [var], if still unknown, equal to what is to have its structure, as
    generalizing it does ([Scheme.fix_joins]). *)
val fix_join
  :  Fresh.t
  -> (Type.ty, Nothing.t) Type.Var.t
  -> (unit, Unification_error.t) Result.t

(** [lower <= upper]: what has type [lower] may be used where [upper] is
    expected. Their structures are unified as by [unify_ty], but the modes in
    them are related by variance: a function's argument and [curry]
    contravariantly, its result and a tuple's components covariantly, a nominal
    type's parameters as [Fresh.cons] says (invariantly if it doesn't know).
    Records, variants and code contexts are unified exactly, and so is a
    variable with what it is bound to. *)
val sub_ty
  :  Fresh.t
  -> lower:Type.ty
  -> upper:Type.ty
  -> (unit, Unification_error.t) Result.t
