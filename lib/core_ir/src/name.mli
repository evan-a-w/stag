open! Import

(** A program item an instruction, terminator, static or global names. *)
type t =
  | Fn of Fn_id.t
  | Static of Static_id.t
  | Global of Global_id.t
  | Extern of Extern_id.t
[@@deriving sexp_of, compare, equal]
