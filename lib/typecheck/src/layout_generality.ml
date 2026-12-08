open! Import

let take tys =
  let bounded var =
    match Type.canonical_ty (TVar var) with
    | TVar var ->
      List.exists (Type.Var.layouts var) ~f:(fun (_, layout) ->
        Option.is_some (Mode.Layout.bound layout))
    | _ -> true
  in
  let free =
    List.filter_map (Scheme.reached_vars ~rank:0 tys) ~f:(function
      | Ty var when not (bounded var) -> Some var
      | Ty _ | Row _ | Presence _ -> None)
  in
  fun () -> not (List.exists free ~f:bounded)
;;
