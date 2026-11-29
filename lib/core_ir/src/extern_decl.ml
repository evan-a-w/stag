open! Import

type t =
  { id : Extern_id.t
  ; symbol : string
  ; signature : C_signature.t
  ; param_tys : Ty.t list
  ; ret_ty : Ty.t option
  }
[@@deriving sexp_of, compare, equal]

let ty_of_c_int : C_int.t -> Ty.t = function
  | Int8 | Uint8 -> I8
  | Int16 | Uint16 -> I16
  | Int32 | Int | Uint32 | Uint -> I32
  | Int64 | Long | Uint64 | Ulong | Size_t -> I64
;;

let ty_of_arg : C_signature.Arg.t -> Ty.t = function
  | Int -> I64
  | Bool | Char -> I8
  | C_int kind -> ty_of_c_int kind
  | String | Raw_ptr -> Ptr Raw
;;

let ty_of_result : C_signature.Result.t -> Ty.t option = function
  | Int -> Some I64
  | Bool | Char -> Some I8
  | Unit -> None
  | C_int kind -> Some (ty_of_c_int kind)
  | Raw_ptr -> Some (Ptr Raw)
;;

let create ~id ~symbol ~(signature : C_signature.t) =
  { id
  ; symbol
  ; signature
  ; param_tys = List.map signature.args ~f:ty_of_arg
  ; ret_ty = ty_of_result signature.result
  }
;;
