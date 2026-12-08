open! Import

(* Whether [layout] may still hold pointers: raising it fails if it is, or is
   below, one annotated pointer-free. The raise is undone. *)
let may_hold_pointers layout =
  match
    Mode.Private.Undo.atomically (fun () ->
      Error (Result.is_ok (Mode.Layout.raise layout ~because:[])))
  with
  | Error may -> may
  | Ok (_ : Nothing.t) -> .
;;

let unrestricted var =
  match Type.canonical_ty (TVar var) with
  | TVar var ->
    List.for_all (Type.Var.layouts var) ~f:(fun (_, layout) ->
      may_hold_pointers layout)
  | _ -> false
;;

let take tys =
  let free =
    List.filter_map (Scheme.reached_vars ~rank:0 tys) ~f:(function
      | Ty var when unrestricted var -> Some var
      | Ty _ | Row _ | Presence _ -> None)
  in
  fun () -> List.for_all free ~f:unrestricted
;;
