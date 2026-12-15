open! Import

type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t
  ; modality : Value_modality.t
  ; modality_loc : Loc.t
  }

let modality ({ txt; loc } : Syntax.Mode_expr.t) =
  let invalid why = Error (Typecheck_error.create ~loc (Invalid_mode why)) in
  match txt with
  | Atoms atoms ->
    let%map.Result const =
      Mode_atoms.declared ~default:Arrow_modes.default_const atoms ~loc
    in
    { Value_modality.stage = const.stage
    ; provenance = const.provenance
    ; access = const.access
    }
  | Var _ | Var_bounded _ | Var_at _ | Meet_vars _ ->
    invalid "a signature item's modality can't be a variable"
  | Exclave _ | Bounded _ -> invalid Syntax.Mode_expr.inline_not_here
;;

let create ~mut_ (ty : Syntax.Type_expr.t) =
  match ty.txt with
  | Modality (ty, mode) ->
    let%map.Result modality = modality mode in
    { mut_; ty; modality; modality_loc = mode.loc }
  | _ ->
    Ok { mut_; ty; modality = Value_modality.default; modality_loc = ty.loc }
;;

let apply_defaults (items : (Syntax.Module_type.Item.t * 'a) list) ~report =
  List.folding_map items ~init:None ~f:(fun default (item, meta) ->
    match item.txt, default with
    | Default_modality mode, _ ->
      (match modality mode with
       | Error error ->
         report item meta error;
         default, None
       | Ok (_ : Value_modality.t) -> Some mode, None)
    | Val ({ ty; _ } as val_), Some mode ->
      (match ty.txt with
       | Modality _ -> default, Some (item, meta)
       | _ ->
         ( default
         , Some
             ( { item with
                 txt =
                   Val { val_ with ty = { ty with txt = Modality (ty, mode) } }
               }
             , meta ) ))
    | ( ( Val _
        | Type _
        | Exception _
        | Module _
        | Module_alias _
        | Implicit_module _
        | Module_type _
        | Include _
        | Include_splice _
        | Apply _
        | Include_apply _
        | Default_apply _
        | Apply_rest _ )
      , _ ) -> default, Some (item, meta))
  |> List.filter_opt
;;

let default_after (items : Syntax.Module_type.Item.t list) ~active =
  List.fold items ~init:active ~f:(fun active item ->
    match item.txt with
    | Default_modality mode ->
      Result.ok (modality mode) |> Option.value ~default:active
    | Val _
    | Type _
    | Exception _
    | Module _
    | Module_alias _
    | Implicit_module _
    | Module_type _
    | Include _
    | Include_splice _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> active)
;;
