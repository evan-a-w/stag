open! Import
module Addr = Memory.Addr

let next_synthetic_id = Stdlib.Atomic.make (-1_000_000_000)
let fresh_id () = Stdlib.Atomic.fetch_and_add next_synthetic_id (-1)
let stag_type_name = Prelude_path.canonical "Stag.Type.t"
let cons_canonical_name = Prelude_path.canonical "Cons"

let ref_type_names =
  String.Set.of_list
    (List.map
       [ "Stag.Type_ref.t"
       ; "Stag.Constructor_ref.t"
       ; "Stag.Field_ref.t"
       ; "Stag.Value_ref.t"
       ]
       ~f:Prelude_path.canonical)
;;

let addr_to_nativeint addr = Nativeint_u.to_nativeint (Addr.to_word addr)
let addr_of_nativeint word = Addr.of_word (Nativeint_u.of_nativeint word)

let qualify_member ~type_name member_name =
  match String.rsplit2 type_name ~on:'.' with
  | Some (prefix, _) -> prefix ^ "." ^ member_name
  | None -> member_name
;;

let expand_ty runtime_types ty =
  Mono_type.Subst.expand_aliases
    (Runtime_types.resolver runtime_types)
    ~fresh_id
    ty
;;

let subst_decl_params (decl : Signature.Type_decl.t) (args : Type.arg list) =
  let expected = List.length decl.params in
  let got = List.length args in
  if expected <> got
  then
    raise_s
      [%message
        "Type_layout_util.subst_decl_params: arity mismatch"
          (expected : int)
          (got : int)];
  let ty_bindings = ref Int.Map.empty in
  let row_bindings = ref Int.Map.empty in
  List.iter2_exn decl.params args ~f:(fun (param : Type.arg) (arg : Type.arg) ->
    match param, arg with
    | ATy param_ty, ATy arg_ty ->
      (match Type.canonical_ty param_ty with
       | TVar { id; _ } ->
         ty_bindings := Map.set !ty_bindings ~key:id ~data:arg_ty
       | _ -> ())
    | ATy param_ty, ARow arg_row ->
      (match Type.canonical_ty param_ty with
       | TVar { id; _ } ->
         ty_bindings
         := Map.set
              !ty_bindings
              ~key:id
              ~data:(Type.TRecord { id = fresh_id (); row = arg_row })
       | _ -> ())
    | ARow param_row, ARow arg_row ->
      (match Type.canonical_row param_row with
       | RVar { id; _ } ->
         row_bindings := Map.set !row_bindings ~key:id ~data:arg_row
       | _ -> ())
    | _, AMode _ | AMode _, _ | ARow _, ATy _ -> ());
  let ty_map = !ty_bindings in
  let row_map = !row_bindings in
  if Map.is_empty ty_map && Map.is_empty row_map
  then Fn.id
  else
    fun ty ->
    Type.map_ty
      { keeps =
          (fun var ->
            (not (Map.mem ty_map var.id)) && not (Map.mem row_map var.id))
      ; ty =
          (fun var ->
            match Map.find ty_map var.id with
            | Some ty -> ty
            | None -> TVar var)
      ; row =
          (fun var ->
            match Map.find row_map var.id with
            | Some row -> row
            | None -> RVar var)
      ; presence = (fun var -> PVar var)
      ; mode = Fn.id
      ; id = fresh_id
      }
      ty
;;

let extract_single_ty_arg (args : Type.arg list) : Type.ty option =
  let non_mode =
    List.filter args ~f:(function
      | AMode _ -> false
      | ATy _ | ARow _ -> true)
  in
  match non_mode with
  | [ ATy ty ] -> Some ty
  | [ ARow row ] -> Some (Type.TRecord { id = fresh_id (); row })
  | _ -> None
;;

let is_unit_ty runtime_types ty =
  match expand_ty runtime_types ty with
  | TCon ("unit", []) | TVar _ -> true
  | _ -> false
;;

let error_of_runtime_type_error ~where ~ty (error : Runtime_types.Error.t) =
  let detail =
    [%message
      where ~ty:(Type.to_string_hum ty : string) (error : Runtime_types.Error.t)]
  in
  match error with
  | Abstract_type name ->
    Stag_eval.Runtime_error.to_error
      { Stag_eval.Runtime_error.loc = Loc.none
      ; kind = Abstract_type { name; detail }
      }
  | Unresolved_ty _
  | Unresolved_row _
  | Unresolved_presence _
  | Recursive_row _
  | Unknown_type _
  | Wrong_arity _
  | Recursive_ty _
  | Row_expected _
  | Recursive _
  | Error_type
  | Too_deep _
  | Too_large _
  | Layout _ -> Error.create_s detail
;;

let layout_of_ty runtime_types ty =
  match Runtime_types.layout runtime_types ty with
  | Ok layout -> Ok layout
  | Error error ->
    Error
      (error_of_runtime_type_error
         ~where:"Type_layout_util: cannot compute layout"
         ~ty
         error)
;;

let layout_of_ty_exn runtime_types ty =
  Or_error.ok_exn (layout_of_ty runtime_types ty)
;;
