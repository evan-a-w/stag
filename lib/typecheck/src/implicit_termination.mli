open! Import

(** Structural-decreasing termination check for parameterised [implicit module]
    declarations.

    Every implicit parameter [{Ei : Si}] of an implicit module
    [implicit module M ['a, ...] {E1 : S1} ... : T] must decrease (strictly for
    overlapping signatures, or non-expanding with a threaded parameter type for
    disjoint cross-signature adapters) relative to the manifest type members of
    [T], after following transparent type alias links, and no shared type member
    may strictly expand. Combined with the resolution depth bound, this prevents
    divergent implicit search while permitting multi-type associated-type
    signatures (such as [Coroutine] / [Fuse_co]) and cross-signature adapters
    (such as [Coroutine] to [Callable]). *)

val check
  :  name:string
  -> loc:Loc.t
  -> implicit_params:Compiled_sig.Param.t list
  -> result_sig:Compiled_sig.t
  -> (unit, Typecheck_error.t) Result.t
