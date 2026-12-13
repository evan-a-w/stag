open! Import

let unrestricted_layouts var =
  List.for_all (Type.Var.layouts var) ~f:(fun (_, layout) ->
    Mode.Layout.may_hold_pointers layout)
;;

(* Whether the variable, as it is now, still allows any pointer-ness. *)
let unrestricted_pf : Scheme.Reached.t -> bool = function
  | Ty var ->
    (match Type.canonical_ty (TVar var) with
     | TVar var -> unrestricted_layouts var
     | _ -> false)
  | Row var ->
    (match Type.canonical_row (RVar var) with
     | RVar var -> unrestricted_layouts var
     | REmpty | RExtend _ -> false)
  | Presence var ->
    (match Type.canonical_presence (PVar var) with
     | PVar var -> unrestricted_layouts var
     | Present | Absent -> false)
;;

(* Whether the variable, as it is now, is still unsized-polymorphic (has no
   sized watcher attached). *)
let unrestricted_unsized : Scheme.Reached.t -> bool = function
  | Ty var ->
    (match Type.canonical_ty (TVar var) with
     | TVar var -> not (Type.Var.is_sized_ty var)
     | _ -> false)
  | Row var ->
    (match Type.canonical_row (RVar var) with
     | RVar var -> not (Type.Var.is_sized_row var)
     | REmpty | RExtend _ -> false)
  | Presence _ -> false
;;

let take tys =
  let reached = Scheme.reached_vars ~rank:0 tys in
  let free_pf = List.filter reached ~f:unrestricted_pf in
  let free_unsized = List.filter reached ~f:unrestricted_unsized in
  let row_implicits =
    List.filter_map reached ~f:(function
      | Scheme.Reached.Row var ->
        (match Type.canonical_row (RVar var) with
         | RVar var ->
           Some (var, Canonical_name.Set.of_list (Type.Var.row_implicits var))
         | REmpty | RExtend _ -> None)
      | Ty _ | Presence _ -> None)
  in
  fun () ->
    List.for_all free_pf ~f:unrestricted_pf
    && List.for_all free_unsized ~f:unrestricted_unsized
    && List.for_all row_implicits ~f:(fun (var, before) ->
      match Type.canonical_row (RVar var) with
      | RVar var ->
        let before =
          if Set.mem before Prelude_name.copy
          then Set.add before Prelude_name.free
          else before
        in
        let now = Canonical_name.Set.of_list (Type.Var.row_implicits var) in
        Set.is_subset now ~of_:before
      | REmpty | RExtend _ -> false)
;;
