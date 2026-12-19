open! Import

(** [Core.List] on a million elements runs in constant stack and linear time:
    within a depth limit far below the length, and fuel proportional to it. *)

(** The checks, each a test of a program whose toplevel defines [l], the list
    from 1 to a million, and [check name l], which prints [l]'s length, first
    elements and last. *)
module Part : sig
  type t =
    | Map
    | Append
    | Sort
    | Sort_two_runs
    | Fold
    | Result
  [@@deriving enumerate, sexp_of]

  (** The fuel the part's test has, per element. *)
  val fuel_per_element : t -> int
end

(** The fuel the program's toplevel has, per element. With the parts', it is the
    fuel all the checks had when they were one program: 1500 per element. *)
val toplevel_fuel_per_element : int

(** Evaluates the program's toplevel, building [l] once, then each part's test
    in a process forked after it, printing each part, then its output. *)
val run : unit -> unit
