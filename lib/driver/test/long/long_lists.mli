open! Import

(** [Core.List] on a million elements runs in constant stack and linear time:
    within a depth limit far below the length, and fuel proportional to it. The
    functions checked are split into parts, each checked by a test file of its
    own so that they run in parallel. *)

module Part : sig
  type t =
    | Map
    | Append
    | Sort
    | Sort_two_runs
    | Sort_scrambled
    | Fold
    | Result
  [@@deriving enumerate, sexp_of]

  (** The fuel [run] gives the part, per element. Together, the parts have the
      fuel all the checks had when they were one program: 1500 per element. *)
  val fuel_per_element : t -> int
end

(** Evaluates the checks of the part after toplevels defining [l], the list from
    1 to a million, and [check name l], which prints [l]'s length, first
    elements and last. *)
val run : Part.t -> unit
