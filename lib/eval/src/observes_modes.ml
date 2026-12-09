open! Import

type t = bool Typed.Ident.Table.t

let create () = Typed.Ident.Table.create ()

(* Whether [body] builds code or runs it itself, and what it refers to. *)
let builds_code_and_refs (body : Typed.Expr.t) =
  let builds = ref false in
  let refs = Queue.create () in
  let rec scan (e : Typed.Expr.t) =
    (match e.desc with
     | Var (Intrinsic Run, _) -> builds := true
     | _ -> ());
    Typed.Expr.iter_own_refs e ~f:(function
      | Binder binder -> Queue.enqueue refs binder
      | Free _ -> ());
    Typed.Expr.iter_children e ~f:(fun child sub ->
      if child.depth > 0 then builds := true;
      scan sub)
  in
  scan body;
  !builds, Queue.to_list refs
;;

let observes ~memo ident ~body ~context ~toplevel ~local =
  let definition (binder : Typed.Binder.t) context =
    match binder with
    | Toplevel ident ->
      toplevel ident |> Option.map ~f:(fun body -> body, context)
    | Local ident -> local ident context
  in
  let find ident = Hashtbl.find (memo ident) ident in
  let set ident observes = Hashtbl.set (memo ident) ~key:ident ~data:observes in
  match find ident with
  | Some observes -> observes
  | None ->
    let visited = Typed.Ident.Hash_set.create () in
    let rec reaches body ~context =
      let builds, refs = builds_code_and_refs body in
      builds
      || List.exists refs ~f:(fun binder ->
        let ident = Typed.Binder.ident binder in
        match find ident with
        | Some observes -> observes
        | None ->
          (not (Hash_set.mem visited ident))
          &&
          (Hash_set.add visited ident;
           match definition binder context with
           | Some (body, context) -> reaches body ~context
           | None -> false))
    in
    Hash_set.add visited ident;
    let observes = reaches body ~context in
    (* Unless found, all that [ident] reaches was searched, in vain. *)
    if observes
    then set ident true
    else Hash_set.iter visited ~f:(fun ident -> set ident false);
    observes
;;

let forget = Hashtbl.remove
let length = Hashtbl.length
