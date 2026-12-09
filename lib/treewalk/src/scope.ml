open! Import

module Generic_let = struct
  type t =
    { args : Typed.Ident.t list
    ; body : Typed.Expr.t
    ; owns : Typed.Allocation.Id.t option
    }
end

type t =
  { infos : Typed.Ident_info.t Typed.Ident.Table.t
  ; generic_lets : Generic_let.t Typed.Ident.Table.t
  ; closure_captures :
      (Typed.Expr.t * Typed.Ident.Hash_set.t) Typed.Ident.Table.t
  ; observes : Observes_modes.t
  ; parent : t or_null
  }

let create parent =
  { infos = Typed.Ident.Table.create ()
  ; generic_lets = Typed.Ident.Table.create ()
  ; closure_captures = Typed.Ident.Table.create ()
  ; observes = Observes_modes.create ()
  ; parent
  }
;;

let root () = create Null
let child t = create (This t)

let rec owner t ident =
  if Hashtbl.mem t.infos ident
  then This t
  else (
    match t.parent with
    | Null -> Null
    | This parent -> owner parent ident)
;;

let rec info t ident =
  match Hashtbl.find t.infos ident with
  | Some _ as info -> info
  | None ->
    (match t.parent with
     | Null -> None
     | This parent -> info parent ident)
;;

let find_info t ident =
  match info t ident with
  | Some info -> Ok info
  | None -> Or_error.error_s [%message "Scope: no info" (ident : Typed.Ident.t)]
;;

let info_exn t ident =
  match info t ident with
  | Some info -> info
  | None -> raise_s [%message "Scope.info_exn: no info" (ident : Typed.Ident.t)]
;;

let add_info t ~ident ~info = Hashtbl.set t.infos ~key:ident ~data:info

let rec index_generic_lets t (expr : Typed.Expr.t) =
  (match expr.desc with
   | Let { ident; args; body; generalized = true; _ } ->
     Hashtbl.set
       t.generic_lets
       ~key:ident
       ~data:{ Generic_let.args; body; owns = expr.made.owns }
   | _ -> ());
  Typed.Expr.iter_children expr ~f:(fun _ child -> index_generic_lets t child)
;;

let rec generic_let t ident =
  match Hashtbl.find t.generic_lets ident with
  | Some _ as found -> found
  | None ->
    (match t.parent with
     | Null -> None
     | This parent -> generic_let parent ident)
;;

(* The scope whose tables have [ident]'s entries: [t] itself for a binder with
   no info, as a quote's own whose code value never ran. *)
let entries t ident =
  match owner t ident with
  | This owner -> owner
  | Null -> t
;;

let closure_captures t ~param ~body ~find =
  let table = (entries t param).closure_captures in
  match Hashtbl.find table param with
  | Some (found_for, captures) when phys_equal found_for body -> captures
  | Some _ | None ->
    let captures = find () in
    Hashtbl.set table ~key:param ~data:(body, captures);
    captures
;;

let observes_memo t ident = (entries t ident).observes

let table_sizes t =
  [ "ident_info", Hashtbl.length t.infos
  ; "generic_lets", Hashtbl.length t.generic_lets
  ; "closure_captures", Hashtbl.length t.closure_captures
  ]
;;
