open! Import
open Or_error.Let_syntax

module Slot = struct
  type 'value t = { mutable value : 'value or_null }
end

type 'value t =
  { values : 'value Slot.t Typed.Ident.Table.t
  ; parent : 'value t or_null
  ; mutable extended : bool
  ; mutable local_captures : Typed.Ident.Set.t or_null
  ; needs_instantiation : Typed.Ident.Set.t
  ; scope : Scope.t
  }

let create ~scope =
  { values = Typed.Ident.Table.create ~size:4 ()
  ; parent = Null
  ; extended = false
  ; local_captures = Null
  ; needs_instantiation = Typed.Ident.Set.empty
  ; scope
  }
;;

let scope t = t.scope

let extend t =
  t.extended <- true;
  { values = Typed.Ident.Table.create ~size:4 ()
  ; parent = This t
  ; extended = false
  ; local_captures = This Typed.Ident.Set.empty
  ; needs_instantiation = t.needs_instantiation
  ; scope = t.scope
  }
;;

let flatten t ~onto =
  let rec above t acc =
    if phys_equal t onto
    then acc
    else (
      match t.parent with
      | Null ->
        raise_s [%message "Env.flatten: [onto] is not an ancestor of the env"]
      | This parent -> above parent (t :: acc))
  in
  let frames = above t [] in
  let env = extend onto in
  List.iter frames ~f:(fun frame ->
    Hashtbl.iteri frame.values ~f:(fun ~key ~data ->
      Hashtbl.set env.values ~key ~data));
  { env with needs_instantiation = t.needs_instantiation }
;;

let bind t ~ident slot =
  if t.extended
  then
    raise_s
      [%message
        "Env: binding in an env already extended" (ident : Typed.Ident.t)];
  Hashtbl.set t.values ~key:ident ~data:slot
;;

(* Ident's hash and compare don't allocate. *)
let[@inline] find_own t ident =
  (Hashtbl.find_or_null [@zero_alloc assume]) t.values ident
;;

let rec find_slot_or_null t ident =
  match find_own t ident with
  | This _ as slot -> slot
  | Null ->
    (match t.parent with
     | Null -> Null
     | This parent -> find_slot_or_null parent ident)
;;

let mem t ident =
  match find_slot_or_null t ident with
  | This _ -> true
  | Null -> false
;;

let mark_captures_for_instantiation t =
  let local_captures =
    match t.local_captures with
    | This set -> set
    | Null ->
      let set =
        Hashtbl.fold
          t.values
          ~init:Typed.Ident.Set.empty
          ~f:(fun ~key ~data:_ acc ->
            if Option.is_some (Typed.Toplevel_ident.of_ident key)
               || Option.is_some (Scope.generic_let t.scope key)
            then acc
            else Set.add acc key)
      in
      t.local_captures <- This set;
      set
  in
  if Set.is_empty local_captures
  then t
  else (
    let needs_instantiation =
      if Set.is_empty t.needs_instantiation
      then local_captures
      else Set.union t.needs_instantiation local_captures
    in
    { t with needs_instantiation })
;;

let needs_instantiation t ident =
  (not (Set.is_empty t.needs_instantiation))
  && Set.mem t.needs_instantiation ident
;;

let[@zero_alloc] find_slot t ~fallback ident =
  match find_slot_or_null t ident with
  | This _ as slot -> slot
  | Null -> find_own fallback ident
;;

let lookup ?fallback t ~ident =
  let slot =
    match fallback with
    | Some fallback -> find_slot t ~fallback ident
    | None -> find_slot_or_null t ident
  in
  match slot with
  | Null -> Or_error.error_s [%message "Unbound ident" (ident : Typed.Ident.t)]
  | This { value = Null } ->
    Or_error.error_s
      [%message
        "Used value before it was defined (eg. because of recursion on values)"
          (ident : Typed.Ident.t)]
  | This { value = This value } -> Ok value
;;

let declare t ~ident = bind t ~ident { Slot.value = Null }

let set t ~ident ~value =
  match find_slot_or_null t ident with
  | This slot -> slot.value <- This value
  | Null -> bind t ~ident { Slot.value = This value }
;;

let of_captures t ~fallback ~captures =
  let env =
    { (create ~scope:t.scope) with needs_instantiation = t.needs_instantiation }
  in
  let%map () =
    Hash_set.to_list captures
    |> List.fold_result ~init:() ~f:(fun () ident ->
      match find_slot t ~fallback ident with
      | This slot -> Ok (Hashtbl.set env.values ~key:ident ~data:slot)
      | Null ->
        Or_error.error_s
          [%message "Captured ident not in scope" (ident : Typed.Ident.t)])
  in
  env
;;

let rec iter t ~f =
  Hashtbl.iteri t.values ~f:(fun ~key:ident ~data:slot ->
    match slot.value with
    | Null -> ()
    | This value -> f ~ident ~value);
  match t.parent with
  | Null -> ()
  | This parent -> iter parent ~f
;;
