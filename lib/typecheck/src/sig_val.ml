open! Import

type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t
  ; mode : Syntax.Mode_expr.t
  }

let modality_error ({ txt; loc } : Syntax.Mode_expr.t) =
  let invalid why = Some (Typecheck_error.create ~loc (Invalid_mode why)) in
  match txt with
  | Atoms atoms -> Option.bind (Mode_atoms.invalid atoms) ~f:invalid
  | Var _ | Var_at _ | Meet_vars _ ->
    invalid "a signature item's modality can't be a variable"
  | Exclave _ | Bounded _ -> invalid Syntax.Mode_expr.inline_not_here
;;

let create ~mut_ (ty : Syntax.Type_expr.t) =
  let ty, (written : Syntax.Mode_expr.t option) =
    match ty.txt with
    | Modality (ty, mode) -> ty, Some mode
    | _ -> ty, None
  in
  match Option.bind written ~f:modality_error with
  | Some error -> Error error
  | None ->
    let atoms =
      match written with
      | Some { txt = Atoms atoms; _ } -> atoms
      | Some { txt = Var _ | Var_at _ | Meet_vars _ | Exclave _ | Bounded _; _ }
      | None -> []
    in
    let defaults =
      let written axis =
        List.exists atoms ~f:(fun atom ->
          Syntax.Mode_expr.Axis.equal (Syntax.Mode_expr.Atom.axis atom) axis)
      in
      let provenance : Syntax.Mode_expr.Atom.t =
        if List.mem atoms Const ~equal:Syntax.Mode_expr.Atom.equal
        then Static
        else Gc
      in
      List.filter
        [ Syntax.Mode_expr.Atom.Nonportable; provenance; Global; Writable ]
        ~f:(fun default -> not (written (Syntax.Mode_expr.Atom.axis default)))
    in
    let loc =
      Option.value_map written ~f:(fun mode -> mode.loc) ~default:ty.loc
    in
    Ok
      { mut_
      ; ty
      ; mode = Located.create ~loc (Syntax.Mode_expr.Atoms (atoms @ defaults))
      }
;;

let apply_defaults (items : Syntax.Module_type.Item.t list) ~report =
  List.folding_map items ~init:None ~f:(fun default item ->
    match item.txt, default with
    | Default_modality mode, _ ->
      (match modality_error mode with
       | Some error ->
         report error;
         default, None
       | None -> Some mode, None)
    | Val ({ ty; _ } as val_), Some mode ->
      (match ty.txt with
       | Modality _ -> default, Some item
       | _ ->
         ( default
         , Some
             { item with
               txt =
                 Val { val_ with ty = { ty with txt = Modality (ty, mode) } }
             } ))
    | ( ( Val _
        | Type _
        | Exception _
        | Module _
        | Module_alias _
        | Module_type _
        | Include _ )
      , _ ) -> default, Some item)
  |> List.filter_opt
;;

let atom t ~f =
  match t.mode.txt with
  | Atoms atoms -> List.find_map_exn atoms ~f
  | Var _ | Var_at _ | Meet_vars _ | Exclave _ | Bounded _ -> assert false
;;

let stage t : Mode.Stage.t =
  atom t ~f:(function
    | Const -> Some Mode.Stage.Const
    | Portable -> Some Mode.Stage.Portable
    | Nonportable -> Some Mode.Stage.Nonportable
    | _ -> None)
;;

let provenance t : Mode.Provenance.t =
  atom t ~f:(function
    | Static -> Some Mode.Provenance.Static
    | Gc -> Some Mode.Provenance.Gc
    | External -> Some Mode.Provenance.External
    | _ -> None)
;;

let access t : Mode.Access.t =
  atom t ~f:(function
    | Writable -> Some Mode.Access.Writable
    | Read_only -> Some Mode.Access.Read_only
    | _ -> None)
;;
