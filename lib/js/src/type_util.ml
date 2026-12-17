open! Import

let next_fresh_id =
  let counter = ref (-1) in
  fun () ->
    let id = !counter in
    decr counter;
    id
;;

let expand_head (runtime_types : Runtime_types.t) (ty : Type.ty) : Type.ty =
  let resolver = Runtime_types.resolver runtime_types in
  let rec loop ~fuel (t : Type.ty) =
    let t = Type.canonical_ty t in
    if fuel <= 0
    then t
    else (
      match t with
      | TCon (name, args) ->
        (match
           Alias_expansion.expand_once
             ~find:(Runtime_types.Resolver.find resolver)
             ~fresh_id:next_fresh_id
             name
             args
         with
         | Some expanded -> loop ~fuel:(fuel - 1) expanded
         | None -> t)
      | _ -> t)
  in
  loop ~fuel:64 ty
;;

let instantiate_decl_ty
  ~(decl : Signature.Type_decl.t)
  ~(args : Type.arg list)
  (ty : Type.ty)
  : Type.ty
  =
  Alias_expansion.expand_once
    ~find:(fun _ -> Some { decl with kind = Alias ty })
    ~fresh_id:next_fresh_id
    (Canonical_name.toplevel decl.name)
    args
  |> Option.value ~default:ty
;;

let rec find_row_field (row : Type.row) label =
  match Type.canonical_row row with
  | REmpty | RVar _ -> None
  | RExtend (l, _, _, _, fty, rest) ->
    if String.equal l label then Some fty else find_row_field rest label
;;

let layout_bytes_of_type_arg (runtime_types : Runtime_types.t) (ty : Type.ty)
  : int64 option
  =
  match expand_head runtime_types ty with
  | TCon (name, [ ATy target_ty ])
    when Canonical_name.equal name Prelude_name.Stag.Type.t ->
    let target_ty = expand_head runtime_types target_ty in
    (match Runtime_types.layout runtime_types target_ty with
     | Ok layout -> Some (Int64.of_int (Layout.bytes layout))
     | Error _ -> None)
  | _ -> None
;;

let rec type_expr_to_ty (te : Syntax.Type_expr.t) : Type.ty option =
  match te.txt with
  | Con ({ txt = Resolved { name; _ }; _ }, args) ->
    let%map.Option args =
      List.map args ~f:(function
        | Syntax.Type_expr.Ty t ->
          Option.map (type_expr_to_ty t) ~f:(fun ty -> Type.ATy ty)
        | Row r -> Option.map (row_expr_to_row r) ~f:(fun row -> Type.ARow row)
        | Mode _ -> Some (Type.AMode Mode_arg.gc))
      |> Option.all
    in
    Type.TCon (name, args)
  | Con _ -> None
  | Tuple ts ->
    let%map.Option ts = List.map ts ~f:type_expr_to_ty |> Option.all in
    Type.TTuple ts
  | Arrow _ | Curried_arrow _ | Implicit_arrow _ ->
    Some (Type.arrow Type.unit Type.unit)
  | Code _ -> Some (Type.code ~inner:Type.unit ~context:REmpty)
  | Record r ->
    let%map.Option row = row_expr_to_row r in
    Type.TRecord { id = next_fresh_id (); row }
  | Variant r ->
    let%map.Option row = row_expr_to_row r in
    Type.TVariant { id = next_fresh_id (); row }
  | Moded (t, _)
  | Write_mode (t, _)
  | Constrained (t, _)
  | Bounded (t, _)
  | Modality (t, _)
  | Mut t
  | Immut t
  | Maybe_mut (_, t)
  | Maybe_present (_, t) -> type_expr_to_ty t
  | Package _ -> Some (Type.arrow Type.unit Type.unit)
  | Coroutine { frame = Some (Type f); _ }
  | Unboxed_arrow { frame = Some (Type f); _ } -> type_expr_to_ty f
  | Coroutine { frame = None | Some (Wildcard _); _ }
  | Unboxed_arrow { frame = None | Some (Wildcard _); _ }
  | Var _ | Wildcard | Splice _ | Recursive _ -> None

and row_expr_to_row (r : Syntax.Type_expr.row) : Type.row option =
  match r.txt with
  | Empty -> Some Type.REmpty
  | Extend (label, ty, rest) ->
    let%bind.Option ty = type_expr_to_ty ty in
    let%map.Option rest = row_expr_to_row rest in
    Type.RExtend (label.txt, Present, Absent, None, ty, rest)
  | Absent (_, rest) -> row_expr_to_row rest
  | Var _ -> None
;;

let layout_bytes_of_type_expr
  (runtime_types : Runtime_types.t)
  (te : Syntax.Type_expr.t)
  : int64 option
  =
  match type_expr_to_ty te with
  | None -> None
  | Some ty ->
    let ty = expand_head runtime_types ty in
    (match Runtime_types.layout runtime_types ty with
     | Ok layout -> Some (Int64.of_int (Layout.bytes layout))
     | Error _ -> None)
;;
