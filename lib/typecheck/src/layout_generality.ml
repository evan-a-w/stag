open! Import

let unrestricted_layouts var =
  List.for_all (Type.Var.layouts var) ~f:(fun (_, layout) ->
    Mode.Layout.may_hold_pointers layout)
;;

(* Whether the variable, as it is now, still allows any layout. *)
let unrestricted : Scheme.Reached.t -> bool = function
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

let take tys =
  let free = List.filter (Scheme.reached_vars ~rank:0 tys) ~f:unrestricted in
  fun () -> List.for_all free ~f:unrestricted
;;
