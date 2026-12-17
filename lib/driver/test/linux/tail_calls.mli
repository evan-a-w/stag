open! Import

(** Tail calls run in constant memory: the peak resident memory of a loop of
    millions of iterations is that of a short one, unlike non-tail recursion.
    Checked of both interpreters, as either may be the one that runs a program,
    each check in a test file of its own, so they run in parallel. *)

(** Prints whether loops of tail calls of a hundred thousand and ten million
    iterations grow the peak resident memory by less than a bound. *)
val tail_loops
  :  interpreter:(module Stag_eval.Interpreter_intf.S)
  -> interpreter_name:string
  -> unit

(** As [tail_loops], of non-tail recursion, which exceeds the bound: it does not
    just hold of anything. *)
val non_tail_recursion
  :  interpreter:(module Stag_eval.Interpreter_intf.S)
  -> interpreter_name:string
  -> unit
