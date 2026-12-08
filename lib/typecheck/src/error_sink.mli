open! Import

(** Where errors are reported. Reporting one gives a [Reported.t], which is the
    only way to make one but for the [Reported.Assume] trust boundaries, so code
    that stands in for an error with [Typecheck_error.Already_reported], fails
    the code it is in, or drops it, must have reported it, have the witness of
    what did, or name the check that reports it. *)

module Reported : sig
  (** That an error was reported. *)
  type t [@@deriving sexp_of]

  module Assume : sig
    (** Where an error is reported that the checker can't carry the witness of:
        each an invariant the checker relies on, rather than one it checks. *)
    type t =
      | Syntax_error (** By the parser: of [Malformed] code. *)
      | Error_type
      (** As made the type, or typed code, of code that did not check (see
          [Type.is_error] and [Typed.Expr.has_error]), which its check made only
          once it reported why. *)
      | Reached_error
      (** By the check of code that did not check, compiled to a trap, which
          code run at compile time reached. *)
      | Seal_check
      (** By the check of the seal of the module: an item of its signature that
          can't be seen through it ([check_seen_through_seal]), left out of a
          signature shown of it. *)
      | Seal_match
      (** By the match of a seal's module with its signature, which checks the
          signature's items as those of the module do. *)
      | Splice_error
      (** By the check of a splice run at compile time, which returns the error
          of running it: recorded as it failed (see
          [Splice_agreement.record_failure]), before it is reported. *)
      | Cut_instance
      (** By the application of a functor that makes an instance cut (see
          [Module_scope.is_cut]), or the binding of a sealed alias of one. *)
      | Instance_code
      (** By the check of the functor body an instance's code is of, whose
          errors are muted (see [Program_env.with_muted]). *)
      | Prelude_check
      (** By the check of the whole prelude, which reports the errors of
          declaring its names (see [Prelude_units.prepare]). *)
      | Imported_unit
      (** By the check of a unit of the prelude, in a program of its own, whose
          witnesses its users can't check. *)
      | Alias_check
      (** By the check of a module alias that names nothing
          ([Typecheck_error.Alias_unresolvable]). *)
      | Signature_check
      (** By the check of the signature where it is written (a module type's
          declaration, a seal's or a functor's), which elaborates it as each use
          does. *)
    [@@deriving sexp_of]
  end

  val assume : Assume.t -> t
end

(** Only [Program_env] creates one: it is what checks the witnesses it makes
    (see [dropped]). Each is distinct: a witness of one is foreign to another. *)
type 'a t

val create : unit -> 'a t

(** Adds an entry, numbered after those before it. *)
val report : 'a t -> 'a -> Reported.t

(** The number of [reported]'s entry, if of [t]. *)
val id : _ t -> Reported.t -> int option

(** Whether [reported] is of an entry of [t]. *)
val owns : _ t -> Reported.t -> bool

(** Whether [reported] is of an entry of another sink. *)
val foreign : _ t -> Reported.t -> bool

module Mark : sig
  type t
end

val mark : _ t -> Mark.t

(** Those kept, latest first, with their witnesses. *)
val to_list : 'a t -> (Reported.t * 'a) list

(** Those of [to_list] since [since]. *)
val since : 'a t -> since:Mark.t -> (Reported.t * 'a) list

(** Drops those since [since] that [f] doesn't keep: their witnesses are
    [dropped] from then on. *)
val retain : 'a t -> since:Mark.t -> f:('a -> bool) -> unit

(** Records that the error [old] witnesses was reported again, as [by]: as of
    code checked again once abandoned. Mapped to what replaced [by], so none
    forms a cycle. *)
val replace : _ t -> old:Reported.t -> by:Reported.t -> unit

(** [reported], or what replaced it, transitively. *)
val resolve : _ t -> Reported.t -> Reported.t

(** Whether [reported] (resolved) is of an entry of [t] since dropped. *)
val dropped : _ t -> Reported.t -> bool
