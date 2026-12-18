open! Import

module Generic_let = struct
  type t =
    { args : Typed.Ident.t list
    ; body : Typed.Expr.t
    ; owns : Typed.Allocation.Id.t option
    }
end

type t =
  { generic_lets : Generic_let.t Typed.Ident.Table.t
  ; embedded : Captures.Entry.t Typed.Ident.Table.t
  ; closure_captures :
      (Typed.Expr.t * Typed.Ident.Hash_set.t) Typed.Ident.Table.t
  ; parent : t or_null
  }

let create parent =
  { generic_lets = Typed.Ident.Table.create ()
  ; embedded = Typed.Ident.Table.create ()
  ; closure_captures = Typed.Ident.Table.create ()
  ; parent
  }
;;

let root () = create Null
let child t = create (This t)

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

let index_generic_binding
  t
  ({ ident; args; generalized; body; made; loc = _ } :
    Suspension_plan.Stmt.Binding.t)
  =
  if generalized
  then
    Hashtbl.set
      t.generic_lets
      ~key:ident
      ~data:{ Generic_let.args; body; owns = made.owns };
  index_generic_lets t body
;;

let rec generic_let t ident =
  match
    if Hashtbl.is_empty t.generic_lets
    then None
    else Hashtbl.find t.generic_lets ident
  with
  | Some _ as found -> found
  | None ->
    (match t.parent with
     | Null -> None
     | This parent -> generic_let parent ident)
;;

let add_embedded t ~ident ~entry = Hashtbl.set t.embedded ~key:ident ~data:entry

let rec find_embedded t ident =
  match
    if Hashtbl.is_empty t.embedded then None else Hashtbl.find t.embedded ident
  with
  | Some _ as found -> found
  | None ->
    (match t.parent with
     | Null -> None
     | This parent -> find_embedded parent ident)
;;

let closure_captures t ~param ~body ~find =
  let table = t.closure_captures in
  match Hashtbl.find table param with
  | Some (found_for, captures) when phys_equal found_for body -> captures
  | Some _ | None ->
    let captures = find () in
    Hashtbl.set table ~key:param ~data:(body, captures);
    captures
;;

let table_sizes t =
  [ "generic_lets", Hashtbl.length t.generic_lets
  ; "embedded", Hashtbl.length t.embedded
  ; "closure_captures", Hashtbl.length t.closure_captures
  ]
;;
