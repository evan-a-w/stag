open! Import

type t =
  { id : Extern_id.t
  ; symbol : string
  ; signature : C_signature.t
  ; param_tys : Ty.t list
  ; ret_ty : Ty.t option
  }
[@@deriving sexp_of, compare, equal]

val ty_of_c_int : C_int.t -> Ty.t
val ty_of_arg : C_signature.Arg.t -> Ty.t
val ty_of_result : C_signature.Result.t -> Ty.t option
val create : id:Extern_id.t -> symbol:string -> signature:C_signature.t -> t
