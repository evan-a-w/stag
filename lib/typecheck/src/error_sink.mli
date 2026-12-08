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
      | Signature_check
      (** By the check of the signature where it is written (a module type's
          declaration, a seal's or a functor's), which elaborates it as each use
          does. *)
    [@@deriving sexp_of]
  end

  val assume : Assume.t -> t
end

(** Drops an error that [Assume.t] reports. *)
val explained_by : Reported.Assume.t -> _ -> unit

(** Of an error, whether it is reported. *)
module Speculation : sig
  type t =
    | Report
    | Trial
    (** Only whether there is an error is asked: errors are not reported, but
        decide the result, which the caller must not take to have been
        explained. *)
end

type 'a t

val create : unit -> 'a t
val report : 'a t -> 'a -> Reported.t

(** How many were reported, including those dropped since. *)
val count : _ t -> int

(** That one was reported since [count] was [since]. *)
val reported_since : _ t -> since:int -> Reported.t option

(** Those not dropped, latest first. *)
val to_list : 'a t -> 'a list

(** Drops those [f] doesn't keep: errors which some other report explains, or of
    code whose checking was abandoned. *)
val filter_inplace : 'a t -> f:('a -> bool) -> unit
