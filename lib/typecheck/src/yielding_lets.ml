open! Import

module Fn_let = struct
  type t =
    { arity : int
    ; mutable yields : bool (** Directly, or by calling one that does. *)
    ; mutable calls : Typed.Ident.Set.t
    (** The function lets of the coroutine its body refers to. *)
    }
end

let local_var (e : Typed.Expr.t) =
  match (Typed.Expr.unwrap e).desc with
  | Var (Bound (Local ident), _) -> Some ident
  | _ -> None
;;

(* [f a1 ... an] as [f] and [n]. *)
let rec spine (e : Typed.Expr.t) ~args =
  match e.desc with
  | App (f, _) -> spine f ~args:(args + 1)
  | Annotated (inner, _) -> spine inner ~args
  | _ -> e, args
;;

(* Whether a child is in another function, coroutine or stage than [e]: not part
   of the coroutine's control flow. *)
let is_boundary (e : Typed.Expr.t) (child : Typed.Expr.Child.t) =
  child.depth <> 0
  ||
  match e.desc with
  | Fun _ | Coroutine _ | Quote _ -> true
  | _ -> false
;;

(* The function lets of the coroutine [body], each with what its own body (not
   those of the function lets within it) yields and refers to. *)
let collect body =
  let lets = Typed.Ident.Table.create () in
  let rec go ~(owner : Fn_let.t option) (e : Typed.Expr.t) =
    (match e.desc, owner with
     | (Yield _ | Yield_from _), Some owner -> owner.yields <- true
     | Var (Bound (Local ident), _), Some owner ->
       owner.calls <- Set.add owner.calls ident
     | _ -> ());
    match e.desc with
    | Let { ident; args = _ :: _ as args; body; in_; _ } ->
      let fn =
        { Fn_let.arity = List.length args
        ; yields = false
        ; calls = Typed.Ident.Set.empty
        }
      in
      Hashtbl.set lets ~key:ident ~data:fn;
      go ~owner:(Some fn) body;
      go ~owner in_
    | _ ->
      Typed.Expr.iter_children e ~f:(fun child sub ->
        if not (is_boundary e child) then go ~owner sub)
  in
  go ~owner:None body;
  let lets =
    Hashtbl.map lets ~f:(fun (fn : Fn_let.t) ->
      { fn with calls = Set.filter fn.calls ~f:(Hashtbl.mem lets) })
  in
  let changed = ref true in
  while !changed do
    changed := false;
    Hashtbl.iter lets ~f:(fun (fn : Fn_let.t) ->
      if (not fn.yields)
         && Set.exists fn.calls ~f:(fun callee ->
           (Hashtbl.find_exn lets callee).yields)
      then (
        fn.yields <- true;
        changed := true))
  done;
  Hashtbl.filter lets ~f:(fun (fn : Fn_let.t) -> fn.yields)
;;

let reaches (lets : Fn_let.t Typed.Ident.Table.t) ~from ~to_ =
  let seen = Typed.Ident.Hash_set.create () in
  let rec go ident =
    (not (Hash_set.mem seen ident))
    &&
    (Hash_set.add seen ident;
     match Hashtbl.find lets ident with
     | None -> false
     | Some fn -> Set.mem fn.calls to_ || Set.exists fn.calls ~f:go)
  in
  go from
;;

module Position = struct
  type t =
    { owner : Typed.Ident.t option
    (** The innermost function let whose body it is in. *)
    ; crossed : bool
    ; tail : bool (** Of [owner]'s body. *)
    ; in_handler : bool
    (** In the scrutinee of a [match] with [exception] cases in [owner]'s body. *)
    }

  let nontail t = { t with tail = false }
end

let check_uses lets body ~report =
  let recursive caller callee = reaches lets ~from:callee ~to_:caller in
  let misuse (e : Typed.Expr.t) ident misuse =
    report
      (Typecheck_error.create
         ~loc:e.loc
         (Yielding_function_misuse
            { name = Typed.Ident.to_string ident; misuse }))
  in
  let rec go (pos : Position.t) (e : Typed.Expr.t) =
    let head, given = spine e ~args:0 in
    match local_var head with
    | Some ident when given > 0 && Hashtbl.mem lets ident ->
      let fn = Hashtbl.find_exn lets ident in
      let tail = pos.tail && given = fn.arity in
      if pos.crossed
      then misuse head ident Across_boundary
      else if given < fn.arity
      then misuse e ident (Partially_applied { arity = fn.arity; given })
      else (
        match pos.owner with
        | Some caller when (not tail) && recursive caller ident ->
          misuse
            e
            ident
            (if pos.in_handler then Recursive_in_handler else Recursive_not_tail)
        | Some _ | None -> ());
      args (Position.nontail pos) e
    | _ -> node pos e
  and args pos (e : Typed.Expr.t) =
    match e.desc with
    | App (f, x) ->
      args pos f;
      go pos x
    | Annotated (inner, _) -> args pos inner
    | _ -> ()
  and node (pos : Position.t) (e : Typed.Expr.t) =
    let same = go pos in
    let nontail = go (Position.nontail pos) in
    match e.desc with
    | Var (Bound (Local ident), _) when Hashtbl.mem lets ident ->
      misuse e ident (if pos.crossed then Across_boundary else Not_called)
    | Let { ident; args = _ :: _; body; in_; _ } ->
      go
        (if pos.crossed
         then pos
         else
           { owner = Some ident
           ; crossed = false
           ; tail = true
           ; in_handler = false
           })
        body;
      same in_
    | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
      nontail body;
      same in_
    | Seq (first, second) ->
      nontail first;
      same second
    | Match { scrutinee; cases; exception_cases } ->
      go
        { pos with
          tail = false
        ; in_handler = pos.in_handler || not (List.is_empty exception_cases)
        }
        scrutinee;
      List.iter (cases @ exception_cases) ~f:(fun (_, arm) -> same arm)
    | Annotated (inner, _) | In_viewpoint { expr = inner; _ } -> same inner
    | Settled_splice settled ->
      (match Typed.Expr.Settled_splice.get settled with
       | `Settled inner -> same inner
       | `Unsettled code -> go { pos with crossed = true; tail = false } code)
    | _ ->
      Typed.Expr.iter_children e ~f:(fun child sub ->
        if is_boundary e child
        then go { pos with crossed = true; tail = false } sub
        else nontail sub)
  in
  go { owner = None; crossed = false; tail = false; in_handler = false } body
;;

let rec mark lets (e : Typed.Expr.t) =
  match e.desc with
  | Fun _ | Coroutine _ | Quote _ -> e
  | Settled_splice settled
    when match Typed.Expr.Settled_splice.get settled with
         | `Unsettled _ -> true
         | `Settled _ -> false -> e
  | _ ->
    let e =
      Typed.Expr.map_children e ~f:(fun child sub ->
        if child.depth <> 0 then sub else mark lets sub)
    in
    (match e.desc with
     | Let ({ ident; _ } as let_) when Hashtbl.mem lets ident ->
       { e with desc = Let { let_ with yielding = true } }
     | _ -> e)
;;

let check body ~report =
  let lets = collect body in
  check_uses lets body ~report;
  if Hashtbl.is_empty lets then body else mark lets body
;;
