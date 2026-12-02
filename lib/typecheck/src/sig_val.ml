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
    | Some { txt = Var _ | Var_at _; _ } | None -> []
  in
  let defaults =
    let written axis =
      List.exists atoms ~f:(fun atom ->
        Syntax.Mode_expr.Axis.equal (Syntax.Mode_expr.Atom.axis atom) axis)
    in
    (* A [val] is [const] unless it says otherwise, a [val mut] [nonportable]. *)
    let stage : Syntax.Mode_expr.Atom.t = if mut_ then Nonportable else Const in
    let const =
      List.mem atoms Const ~equal:Syntax.Mode_expr.Atom.equal
      || ((not (written (Syntax.Mode_expr.Atom.axis stage))) && not mut_)
    in
    let provenance : Syntax.Mode_expr.Atom.t = if const then Static else Gc in
    List.filter [ stage; provenance; Global ] ~f:(fun default ->
      not (written (Syntax.Mode_expr.Atom.axis default)))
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
  | Var _ | Var_at _ -> assert false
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
