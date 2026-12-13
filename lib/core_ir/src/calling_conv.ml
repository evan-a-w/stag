open! Import

module Class = struct
  type t =
    | Unit
    | Scalar of Ty.t
    | Ptr
    | Indirect
  [@@deriving sexp_of, compare, equal]
end

let scalar_classes : (int * Class.t) list =
  [ 1, Scalar I8; 2, Scalar I16; 4, Scalar I32; 8, Scalar I64 ]
;;

let classify (layout : Layout.t) : Class.t =
  let bytes = Layout.bytes layout in
  let align = Layout.align layout in
  if bytes = 0
  then Unit
  else if Layout.has_ptrs layout
  then if bytes = 8 && Layout.is_ptr_only layout then Ptr else Indirect
  else if bytes <> 1 && align <> bytes
  then Indirect
  else
    List.Assoc.find scalar_classes bytes ~equal:Int.equal
    |> Option.value ~default:Class.Indirect
;;

let value_ty (cls : Class.t) : Ty.t option =
  match cls with
  | Unit | Indirect -> None
  | Scalar ty -> Some ty
  | Ptr -> Some (Ptr Gc)
;;

let output_params (cls : Class.t) =
  match cls with
  | Indirect -> [ Ty.Ptr Raw, `Output ]
  | Unit | Scalar _ | Ptr -> []
;;

let input_params (cls : Class.t) =
  match cls with
  | Indirect -> [ Ty.Ptr Raw, `Borrowed ]
  | Unit | Scalar _ | Ptr ->
    Option.to_list (value_ty cls) |> List.map ~f:(fun ty -> ty, `Value)
;;

let arg_tys layout = List.map (input_params (classify layout)) ~f:fst
let ret_ty layout = value_ty (classify layout)
let ret_out_param_tys layout = List.map (output_params (classify layout)) ~f:fst

let direct_param_tys ~has_env param_layouts result_layout : Ty.t list =
  let env_tys = if has_env then [ Ty.Ptr Raw ] else [] in
  let args = Array.to_list param_layouts |> List.concat_map ~f:arg_tys in
  let ret_outs = ret_out_param_tys result_layout in
  env_tys @ args @ ret_outs
;;

let apply_params arg ret =
  (Ty.Ptr Gc, `Value) :: (input_params arg @ output_params ret)
;;

let apply_param_tys ~arg_layout ~ret_layout =
  List.map (apply_params (classify arg_layout) (classify ret_layout)) ~f:fst
;;

let classify_apply =
  let classes : Class.t list =
    Unit :: Ptr :: Indirect :: List.map scalar_classes ~f:snd
  in
  let signatures =
    List.cartesian_product classes classes
    |> List.map ~f:(fun (arg, ret) ->
      let params, roles = List.unzip (apply_params arg ret) in
      (params, value_ty ret), roles)
    |> Map.Poly.of_alist_reduce ~f:(fun left right ->
      (* Aggregate -> unit and unit -> aggregate lower identically. The borrowed
         address may be written in the latter case. *)
      List.map2_exn left right ~f:(fun a b ->
        match a, b with
        | `Output, _ | _, `Output -> `Output
        | `Value, _ | _, `Value -> `Value
        | `Borrowed, `Borrowed -> `Borrowed))
  in
  fun params ret -> Map.find signatures (params, ret)
;;

let is_indirect layout =
  match classify layout with
  | Indirect -> true
  | Unit | Scalar _ | Ptr -> false
;;
