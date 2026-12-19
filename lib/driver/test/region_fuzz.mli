open! Import

(** Random programs passing allocations through closures, curried and partially
    applied functions (of toplevels, of closures they return, and of a curried
    parameter), higher-order parameters, toplevels calling each other and
    recursing, generalized [let]s, tuples, records and variants holding closures
    (also returned from toplevels), cells holding and captured by closures,
    [region_], [exclave_] (also of a [let]) and [stack_], tail calls returning
    allocations (also of recursive builders and searches), and stores to
    globals; run by [Region_check] from callers using what they give at [global]
    and at [local], and passing them closures that keep what they are given.
    None uses an allocation after its region ends. *)

(** Runs [runs] random programs from [seed], each from every caller, returning
    the programs and messages of those that used an allocation wrongly, how many
    had each outcome, and how many allocations were made in regions. *)
val fuzz
  :  ?override:(Typed.Allocation.t -> Typed.Allocation.t)
  -> ?tail_calls_end_regions:bool
  -> seed:int
  -> runs:int
  -> unit
  -> string Queue.t * (string * int) list * int

(** Prints the failures, outcomes and regions of [fuzz ~seed ~runs:300]. *)
val print_seed : int -> unit
