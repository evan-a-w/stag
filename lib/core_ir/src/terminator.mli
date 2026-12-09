open! Import

type t =
  | Jump of
      { target : Block_id.t
      ; args : Vreg.t list
      }
  | Branch of
      { cond : Vreg.t
      ; then_ : Block_id.t
      ; then_args : Vreg.t list
      ; else_ : Block_id.t
      ; else_args : Vreg.t list
      }
  | Switch of
      { scrutinee : Vreg.t
      ; cases : (int64 * Block_id.t * Vreg.t list) list
      ; default : Block_id.t
      ; default_args : Vreg.t list
      }
  | Return of Vreg.t option
  | Tail_call of
      { callee : Instr.Callee.t
      ; args : Vreg.t list
      }
  | Raise of Vreg.t
  | Unreachable
[@@deriving sexp_of, compare, equal]

val iter_uses : t -> f:(Vreg.t -> unit) -> unit
val iter_names : t -> f:(Name.t -> unit) -> unit
val iter_targets : t -> f:(Block_id.t -> Vreg.t list -> unit) -> unit
