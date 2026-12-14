open! Import

type 'a field =
  { binder : int
  ; slot_index : int
  ; label : string
  ; signature : Canonical_name.t
  ; value : 'a
  }
[@@deriving sexp_of]

type 'a t =
  { scheme : Type.ty
  ; fields : 'a field list
  }
[@@deriving sexp_of]

let bind fresh ~slot_index ~label ~signature ty value =
  let binder = Fresh.id fresh in
  ( Type.TVar (Type.Var.create binder (Link ty))
  , { binder; slot_index; label; signature; value } )
;;

let canonical_fields fields =
  List.sort fields ~compare:(fun a b ->
    match Int.compare a.slot_index b.slot_index with
    | 0 -> String.compare a.label b.label
    | cmp -> cmp)
;;

let environment bound ~f =
  match bound with
  | None -> Int.Map.empty
  | Some { fields; _ } ->
    Int.Map.of_alist_exn
      (List.map fields ~f:(fun { binder; signature; value; _ } ->
         binder, (signature, f value)))
;;

let find environment ~signature (ty : Type.ty) =
  if Map.is_empty environment
  then None
  else (
    let rec walk seen (ty : Type.ty) =
      match ty with
      | Type.TVar v ->
        if Set.mem seen v.id
        then None
        else (
          match Map.find environment v.id with
          | Some (supplied, value)
            when Canonical_name.equal signature supplied
                 || (Canonical_name.equal signature Prelude_name.free
                     && Canonical_name.equal supplied Prelude_name.copy) ->
            Some value
          | _ ->
            (match v.state with
             | Link target -> walk (Set.add seen v.id) target
             | Unbound _ | Generic -> None))
      | _ -> None
    in
    walk Int.Set.empty ty)
;;
