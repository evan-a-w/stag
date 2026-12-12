open! Import

module Class = struct
  type t =
    | Unit
    | Scalar of Ty.t
    | Ptr
    | Indirect
  [@@deriving sexp_of, compare, equal]
end

let classify (layout : Layout.t) : Class.t =
  let bytes = Layout.bytes layout in
  let align = Layout.align layout in
  if bytes = 0
  then Unit
  else if Layout.has_ptrs layout
  then if bytes = 8 && Layout.is_ptr_only layout then Ptr else Indirect
  else (
    match bytes, align with
    | 1, _ -> Scalar I8
    | 2, 2 -> Scalar I16
    | 4, 4 -> Scalar I32
    | 8, 8 -> Scalar I64
    | _ -> Indirect)
;;

let arg_tys layout : Ty.t list =
  match classify layout with
  | Unit -> []
  | Scalar ty -> [ ty ]
  | Ptr -> [ Ptr Gc ]
  | Indirect -> [ Ptr Raw ]
;;

let ret_ty layout : Ty.t option =
  match classify layout with
  | Unit | Indirect -> None
  | Scalar ty -> Some ty
  | Ptr -> Some (Ptr Gc)
;;

let ret_out_param_tys layout : Ty.t list =
  match classify layout with
  | Indirect -> [ Ptr Raw ]
  | Unit | Scalar _ | Ptr -> []
;;

let direct_param_tys ~has_env param_layouts result_layout : Ty.t list =
  let env_tys = if has_env then [ Ty.Ptr Raw ] else [] in
  let args = Array.to_list param_layouts |> List.concat_map ~f:arg_tys in
  let ret_outs = ret_out_param_tys result_layout in
  env_tys @ args @ ret_outs
;;

let apply_param_tys ~arg_layout ~ret_layout : Ty.t list =
  (Ty.Ptr Gc :: arg_tys arg_layout) @ ret_out_param_tys ret_layout
;;

let is_indirect layout =
  match classify layout with
  | Indirect -> true
  | Unit | Scalar _ | Ptr -> false
;;
