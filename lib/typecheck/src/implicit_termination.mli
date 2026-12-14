open! Import

(** Structural-decreasing termination check for parameterised [implicit module]
    declarations.

    Every implicit parameter [{Ei : Si}] of an implicit module
    [implicit module M ['a, ...] {E1 : S1} ... : T] must have its target type
    member occur as a strict structural subterm of a manifest type member of [T]
    (after following transparent type alias links). This guarantees that
    recursive implicit resolution strictly decreases the size of the target type
    and therefore always terminates without cycles. *)

val check
  :  name:string
  -> loc:Loc.t
  -> implicit_params:Compiled_sig.Param.t list
  -> result_sig:Compiled_sig.t
  -> (unit, Typecheck_error.t) Result.t
