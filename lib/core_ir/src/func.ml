open! Import

module Scalar_slot_decl = struct
  type t =
    { bytes : int
    ; align : int
    }
  [@@deriving sexp_of, compare, equal]
end

type t =
  { id : Fn_id.t
  ; name : string
  ; params : (Vreg.t * Ty.t) list
  ; ret : Ty.t option
  ; scalar_slots : Scalar_slot_decl.t array
  ; shadow_slots : int
  ; exn_slots : int
  ; export : (string * C_signature.t) option [@sexp.option]
  ; entry : Block_id.t
  ; blocks : Block.t array
  }
[@@deriving sexp_of, compare, equal]

let iter_names t ~f =
  Array.iter t.blocks ~f:(fun (block : Block.t) ->
    Array.iter block.instrs ~f:(fun (ins : Instr.t) ->
      Instr.Op.iter_names ins.op ~f);
    Terminator.iter_names block.term ~f)
;;
