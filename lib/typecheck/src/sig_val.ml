open! Import

type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t
  ; mode : Syntax.Mode_expr.t
  }

let create ~mut_ (ty : Syntax.Type_expr.t) =
  let ty, (written : Syntax.Mode_expr.t option) =
    match ty.txt with
    | Modality (ty, mode) -> ty, Some mode
    | _ -> ty, None
  in
  let atoms =
    match written with
    | Some { txt = Atoms atoms; _ } -> atoms
    | Some { txt = Var _ | Var_at _ | Meet_vars _; _ } | None -> []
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
  { mut_
  ; ty
  ; mode = Located.create ~loc (Syntax.Mode_expr.Atoms (atoms @ defaults))
  }
;;

let atom t ~f =
  match t.mode.txt with
  | Atoms atoms -> List.find_map_exn atoms ~f
  | Var _ | Var_at _ | Meet_vars _ -> assert false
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
