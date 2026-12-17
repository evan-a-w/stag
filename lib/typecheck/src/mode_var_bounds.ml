open! Import

let has_locality_or_access (bounds : Syntax.Mode_expr.Var_bound.t list) =
  let axis_disallowed : Syntax.Mode_expr.Axis.t -> bool = function
    | Locality | Access | Ownership -> true
    | Stage | Provenance -> false
  in
  List.exists bounds ~f:(fun bound ->
    let target =
      match bound with
      | At_most t | At_least t -> t
    in
    match target with
    | Atoms atoms ->
      List.exists atoms ~f:(fun atom ->
        axis_disallowed (Syntax.Mode_expr.Atom.axis atom))
    | Axis (axis, _) -> axis_disallowed axis
    | Var _ -> false)
;;

let apply var (bounds : Syntax.Mode_expr.Var_bound.t list) ~resolve ~reason ~loc
  =
  let open Result.Let_syntax in
  let checked result =
    Result.map_error result ~f:(fun error ->
      Typecheck_error.create ~loc (Mode_error error))
  in
  let resolve_named (name : Syntax.Mode_expr.Var_name.t) =
    match name with
    | Anonymous ->
      Error (Typecheck_error.create ~loc Anonymous_mode_in_constraint)
    | Named _ -> resolve name ~loc
  in
  let check_atoms atoms =
    match Mode_atoms.invalid atoms with
    | Some why -> Error (Typecheck_error.create ~loc (Invalid_mode why))
    | None -> Ok ()
  in
  List.fold_result bounds ~init:() ~f:(fun () bound ->
    match bound with
    | At_most (Atoms atoms) ->
      let%bind () = check_atoms atoms in
      checked
        (List.fold_result atoms ~init:() ~f:(fun () atom ->
           let (T (axis, point)) = Mode_atoms.point atom in
           Mode.Var.at_most var axis point reason))
    | At_least (Atoms atoms) ->
      let%bind () = check_atoms atoms in
      checked
        (List.fold_result atoms ~init:() ~f:(fun () atom ->
           let (T (axis, point)) = Mode_atoms.point atom in
           Mode.Var.at_least var axis point reason))
    | At_most (Var target) ->
      let%bind u = resolve_named target in
      checked (Mode.Var.submode var u reason)
    | At_least (Var target) ->
      let%bind u = resolve_named target in
      checked (Mode.Var.submode u var reason)
    | At_most (Axis (axis, [ target ])) ->
      let%bind u = resolve_named target in
      let (T m_axis) = Mode_atoms.axis axis in
      checked (Mode.Var.submode_on var u m_axis reason)
    | At_most (Axis (_, [])) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode "an axis bound requires at least one mode variable"))
    | At_most (Axis (axis, _ :: _ :: _)) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode
              (sprintf
                 "a projected join `%s(...)` can only be used with `>=`, not \
                  `<=`"
                 (Syntax.Mode_expr.Axis.to_string axis))))
    | At_least (Axis (_, [])) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode "an axis bound requires at least one mode variable"))
    | At_least (Axis (axis, targets)) ->
      let (T m_axis) = Mode_atoms.axis axis in
      List.fold_result targets ~init:() ~f:(fun () target ->
        let%bind u = resolve_named target in
        checked (Mode.Var.submode_on u var m_axis reason)))
;;
