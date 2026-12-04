open! Import

(** Semantic generality check for signature mode variables: decides whether
    constraints added after [take] leave the taken nodes as general as they
    were, quantifying universally over the taken nodes and non-fixed lower-rank
    (outer) nodes, and existentially over internal nodes. *)

module Lost : sig
  type t =
    | Lowered of Graph.t
    | Counterexample of
        { target : Graph.t
        ; required : int
        ; assignment : (Graph.t * int) list
        ; guards : (int * bool) list
        }
    | Budget_exceeded of { steps : int }
  [@@deriving sexp_of]
end

type t

val max_steps : int
val max_guard_vars : int
val take : Graph.t list -> rank:int -> t
val check : t -> (unit, Lost.t) Result.t

(** If [lost] involves a lower-rank (outer) node, returns [Some reasons] with
    the reasons on constraints touching the outer node(s); else [None]. *)
val outer_reasons : t -> Lost.t -> Reason.t list option
