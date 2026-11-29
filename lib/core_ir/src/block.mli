open! Import

type t =
  { id : Block_id.t
  ; params : (Vreg.t * Ty.t) list
  ; instrs : Instr.t array
  ; term : Terminator.t
  }
[@@deriving sexp_of, compare, equal]
