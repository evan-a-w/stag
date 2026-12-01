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
    let provenance : Syntax.Mode_expr.Atom.t =
      if List.mem atoms Const ~equal:Syntax.Mode_expr.Atom.equal
      then Static
      else Gc
    in
    List.filter
      [ Syntax.Mode_expr.Atom.Nonportable; provenance; Global ]
      ~f:(fun default ->
        not
          (List.exists atoms ~f:(fun atom ->
             Syntax.Mode_expr.Axis.equal
               (Syntax.Mode_expr.Atom.axis atom)
               (Syntax.Mode_expr.Atom.axis default))))
  in
  let loc =
    Option.value_map written ~f:(fun mode -> mode.loc) ~default:ty.loc
  in
  { mut_
  ; ty
  ; mode = Located.create ~loc (Syntax.Mode_expr.Atoms (atoms @ defaults))
  }
;;
