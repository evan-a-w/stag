open! Import

module Class : sig
  type t =
    | Unit
    | Scalar of Ty.t
    | Ptr
    | Indirect
  [@@deriving sexp_of, compare, equal]
end

val classify : Layout.t -> Class.t
val arg_tys : Layout.t -> Ty.t list
val ret_ty : Layout.t -> Ty.t option
val ret_out_param_tys : Layout.t -> Ty.t list
val direct_param_tys : has_env:bool -> Layout.t array -> Layout.t -> Ty.t list
val apply_param_tys : arg_layout:Layout.t -> ret_layout:Layout.t -> Ty.t list

(** Invert the lowered apply ABI. [`Value] may be retained; [`Borrowed] is an
    aggregate input and [`Output] a borrowed possible result destination
    (including when indistinguishable from an input). *)
val classify_apply
  :  Ty.t list
  -> Ty.t option
  -> [ `Borrowed | `Output | `Value ] list option

val is_indirect : Layout.t -> bool
