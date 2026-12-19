open! Import

module Why = struct
  type t =
    | Initial
    | Bound of Reason.t
    | Step of
        { reasons : Reason.t list
        ; prev : t
        }

  let to_list t =
    let rec go acc = function
      | Initial -> acc
      | Bound reason -> reason :: acc
      | Step { reasons; prev } -> go (reasons @ acc) prev
    in
    go [] t
  ;;
end

type t =
  { id : int
  ; var_id : int
  ; axis : Axis.Any.t
  ; mutable lower : int
  ; mutable lower_why : Why.t
  ; mutable upper : int
  ; mutable upper_why : Why.t
  ; mutable succ : edge list
  ; mutable pred : edge list
  ; mutable dormant : dormant list
  (** The dormant constraints on it, fired or not: [generalize] follows them. *)
  ; mutable meets : meet list
  ; mutable state : state
  ; mutable searched : int
  (** The last [connected] search that reached it: scratch, not undone. *)
  }

(* [meet(a, b) <= c]: on a chain, [a <= c] or [b <= c]. Once one can't hold, or
   [a] or [b] is fixed, it is [resolved] into an edge. *)
and meet =
  { a : t
  ; b : t
  ; c : t
  ; meet_reasons : Reason.t list
  ; mutable resolved : bool
  }

and edge =
  { lo : t
  ; morphism : Morphism.t
  ; hi : t
  ; reasons : Reason.t list
  }

and state =
  | Rank of int
  | Generic of
      { above : implied list (** [this <= m(other)] *)
      ; below : implied list (** [other <= m(this)] *)
      ; guarded : dormant list
      (** What its scheme adds once a layout of a variable not generalized has
          pointers: each instance gets a copy, on copies of the generic nodes. *)
      ; scheme_meets : meet list (** Each instance gets a copy. *)
      }

and implied =
  { other : t
  ; implied_morphism : Morphism.t
  ; path : Reason.t list
  }

(* A constraint added once any of [guards] has pointers. *)
and dormant =
  { kind : kind
  ; guards : layout list
  ; dormant_reasons : Reason.t list
  ; mutable fired : bool
  }

and kind =
  | Edge of t * Morphism.t * t
  | Upper of t * int
  | Lower of t * int

and layout =
  { layout_id : int
  ; mutable layout_state : layout_state
  ; mutable bound : Mode_error.Bound.t option (** Annotated as pointer-free. *)
  ; mutable layout_above : layout list
  ; mutable layout_below : layout list
  (** It has pointers if any of these do: the layouts of the variables of the
      type its own variable was bound to. *)
  ; mutable waiting : dormant list
  ; mutable conjuncts : (layout * layout) list
  (** [(other, both)]: [both] has pointers once it and [other] do. *)
  ; conjunct_of : (layout * layout) option
  }

and layout_state =
  | Unknown
  | Pointer_free
  | Has_pointers of Reason.t list

let name t = sprintf !"m%d.%{Sexp}" t.var_id (Axis.Any.sexp_of_t t.axis)

let sexp_of_bounds t =
  let point = Axis.Any.sexp_of_point t.axis in
  if t.lower = t.upper
  then point t.lower
  else Sexp.Atom (sprintf !"%{Sexp}..%{Sexp}" (point t.lower) (point t.upper))
;;

let sexp_of_applied morphism t =
  if Morphism.is_identity morphism
  then Sexp.Atom (name t)
  else List [ Morphism.sexp_of_t morphism; Atom (name t) ]
;;

let sexp_of_kind = function
  | Edge (lo, morphism, hi) ->
    [ Sexp.Atom (name lo); Atom "<="; sexp_of_applied morphism hi ]
  | Upper (t, point) ->
    [ Atom (name t); Atom "<="; Axis.Any.sexp_of_point t.axis point ]
  | Lower (t, point) ->
    [ Axis.Any.sexp_of_point t.axis point; Atom "<="; Atom (name t) ]
;;

let sexp_of_guards guards =
  Sexp.List
    (List.map guards ~f:(fun layout ->
       Sexp.Atom (sprintf "l%d" layout.layout_id)))
;;

let sexp_of_meet { a; b; c; _ } =
  Sexp.List
    [ List [ Atom "meet"; Atom (name a); Atom (name b) ]
    ; Atom "<="
    ; Atom (name c)
    ]
;;

let sexp_of_t t =
  match t.state with
  | Rank _ -> Sexp.List [ Atom (name t); sexp_of_bounds t ]
  | Generic { above; below; guarded; scheme_meets } ->
    let constraints =
      List.map above ~f:(fun { other; implied_morphism; _ } ->
        Sexp.List
          [ Atom (name t); Atom "<="; sexp_of_applied implied_morphism other ])
      @ List.map below ~f:(fun { other; implied_morphism; _ } ->
        Sexp.List
          [ Atom (name other); Atom "<="; sexp_of_applied implied_morphism t ])
      @ List.map guarded ~f:(fun dormant ->
        Sexp.List
          (sexp_of_kind dormant.kind
           @ [ Atom "unless"; sexp_of_guards dormant.guards ]))
      @ List.map scheme_meets ~f:sexp_of_meet
    in
    List
      [ Atom (name t); sexp_of_bounds t; List (Atom "generic" :: constraints) ]
;;

let create ~var_id axis ~rank =
  { id = (var_id * List.length Axis.Any.all) + Axis.Any.index axis
  ; var_id
  ; axis
  ; lower = 0
  ; lower_why = Initial
  ; upper = Axis.Any.size axis - 1
  ; upper_why = Initial
  ; succ = []
  ; pred = []
  ; dormant = []
  ; meets = []
  ; state = Rank rank
  ; searched = 0
  }
;;

let can_snapshot t =
  (match t.state with
   | Rank _ -> true
   | Generic _ -> false)
  && (not (List.exists t.dormant ~f:(fun dormant -> not dormant.fired)))
  && not (List.exists t.meets ~f:(fun meet -> not meet.resolved))
;;

let snapshot t ~var_id =
  let rank =
    match t.state with
    | Rank rank -> rank
    | Generic _ -> raise_s [%message "Graph.snapshot: generic" (name t)]
  in
  if List.exists t.dormant ~f:(fun dormant -> not dormant.fired)
     || List.exists t.meets ~f:(fun meet -> not meet.resolved)
  then raise_s [%message "Graph.snapshot: may still rise" (name t)];
  { (create ~var_id t.axis ~rank) with
    lower = t.lower
  ; lower_why = t.lower_why
  ; upper = t.upper
  ; upper_why = t.upper_why
  }
;;

let lower t = t.lower
let upper t = t.upper

let is_generic t =
  match t.state with
  | Generic _ -> true
  | Rank _ -> false
;;

let lower_rank t ~rank =
  match t.state with
  | Rank r when r > rank ->
    Undo.change
      ~undo:(fun () -> t.state <- Rank r)
      (fun () -> t.state <- Rank rank)
  | Rank _ | Generic _ -> ()
;;

let log = Undo.record
let atomically = Undo.atomically

let check t =
  if t.lower <= t.upper
  then Ok ()
  else (
    let (T axis) = t.axis in
    let module C = (val Axis.chain axis) in
    Error
      (Mode_error.Mismatch
         { var = t.var_id
         ; axis
         ; lower = C.of_index_exn t.lower
         ; upper = C.of_index_exn t.upper
         ; lower_because = Why.to_list t.lower_why
         ; upper_because = Why.to_list t.upper_why
         }))
;;

let rec raise_lower t point why =
  if point <= t.lower
  then Ok ()
  else (
    let%bind.Result () = raise_lower_edges t point why in
    List.fold_result t.meets ~init:() ~f:(fun () meet ->
      if phys_equal meet.c t
      then Ok ()
      else (
        let%bind.Result () = raise_meet meet in
        resolve meet)))

and raise_meet { a; b; c; meet_reasons; _ } =
  let from = if a.lower <= b.lower then a else b in
  raise_lower
    c
    from.lower
    (Why.Step { reasons = meet_reasons; prev = from.lower_why })

and resolve meet =
  let { a; b; c; meet_reasons; resolved } = meet in
  let fixed t = t.lower = t.upper in
  let edge lo morphism =
    log (fun () -> meet.resolved <- false);
    meet.resolved <- true;
    add_edge' lo morphism c meet_reasons
  in
  if resolved
  then Ok ()
  else if a.lower > c.upper
  then edge b (Morphism.identity c.axis)
  else if b.lower > c.upper
  then edge a (Morphism.identity c.axis)
  else if fixed a
  then edge b (Morphism.meet_with c.axis a.lower)
  else if fixed b
  then edge a (Morphism.meet_with c.axis b.lower)
  else Ok ()

and raise_lower_edges t point why =
  if point <= t.lower
  then Ok ()
  else (
    let lower = t.lower
    and lower_why = t.lower_why in
    log (fun () ->
      t.lower <- lower;
      t.lower_why <- lower_why);
    t.lower <- point;
    t.lower_why <- why;
    let%bind.Result () = check t in
    List.fold_result t.succ ~init:() ~f:(fun () edge ->
      raise_lower
        edge.hi
        (Morphism.left edge.morphism t.lower)
        (Step { reasons = edge.reasons; prev = t.lower_why })))

and lower_upper t point why =
  if point >= t.upper
  then Ok ()
  else (
    let%bind.Result () = lower_upper_edges t point why in
    List.fold_result t.meets ~init:() ~f:(fun () meet -> resolve meet))

and lower_upper_edges t point why =
  if point >= t.upper
  then Ok ()
  else (
    let upper = t.upper
    and upper_why = t.upper_why in
    log (fun () ->
      t.upper <- upper;
      t.upper_why <- upper_why);
    t.upper <- point;
    t.upper_why <- why;
    let%bind.Result () = check t in
    List.fold_result t.pred ~init:() ~f:(fun () edge ->
      lower_upper
        edge.lo
        (Morphism.right edge.morphism t.upper)
        (Step { reasons = List.rev edge.reasons; prev = t.upper_why })))

and has_edge lo morphism hi =
  let rec loop succ pred =
    match succ, pred with
    | [], _ | _, [] -> false
    | e :: succ, e' :: pred ->
      (phys_equal e.hi hi && Morphism.equal e.morphism morphism)
      || (phys_equal e'.lo lo && Morphism.equal e'.morphism morphism)
      || loop succ pred
  in
  loop lo.succ hi.pred

and add_edge' lo morphism hi reasons =
  assert (Axis.Any.equal (Morphism.dst morphism) lo.axis);
  assert (Axis.Any.equal (Morphism.src morphism) hi.axis);
  if (phys_equal lo hi && Morphism.is_inflationary morphism)
     || has_edge lo morphism hi
  then Ok ()
  else (
    let edge = { lo; morphism; hi; reasons } in
    let succ = lo.succ
    and pred = hi.pred in
    log (fun () ->
      lo.succ <- succ;
      hi.pred <- pred);
    lo.succ <- edge :: lo.succ;
    hi.pred <- edge :: hi.pred;
    let%bind.Result () =
      raise_lower
        hi
        (Morphism.left morphism lo.lower)
        (Step { reasons; prev = lo.lower_why })
    in
    lower_upper
      lo
      (Morphism.right morphism hi.upper)
      (Step { reasons = List.rev reasons; prev = hi.upper_why }))
;;

let meets t =
  List.filter_map t.meets ~f:(fun { a; b; c; resolved; _ } ->
    Option.some_if (not resolved) (a, b, c))
;;

let add_meet a b c reasons =
  assert (Axis.Any.equal a.axis c.axis && Axis.Any.equal b.axis c.axis);
  if phys_equal a b
  then add_edge' a (Morphism.identity c.axis) c reasons
  else if List.exists a.meets ~f:(fun meet ->
            phys_equal meet.c c
            && ((phys_equal meet.a a && phys_equal meet.b b)
                || (phys_equal meet.a b && phys_equal meet.b a)))
  then Ok ()
  else (
    let meet = { a; b; c; meet_reasons = reasons; resolved = false } in
    let nodes =
      List.dedup_and_sort [ a; b; c ] ~compare:(fun x y ->
        Int.compare x.id y.id)
    in
    List.iter nodes ~f:(fun node ->
      let meets = node.meets in
      log (fun () -> node.meets <- meets);
      node.meets <- meet :: meets);
    let%bind.Result () = raise_meet meet in
    resolve meet)
;;

let defaulted = Reason.create "defaulted"

let default_to_lower t =
  atomically (fun () -> lower_upper t t.lower (Bound defaulted))
  |> Mode_error.ok_exn
;;

let default_to_upper t =
  atomically (fun () -> raise_lower t t.upper (Bound defaulted))
  |> Mode_error.ok_exn
;;

let why_of_reasons = function
  | [] -> Why.Initial
  | first :: rest -> Step { reasons = rest; prev = Bound first }
;;

let add_kind kind reasons =
  match kind with
  | Edge (lo, morphism, hi) -> add_edge' lo morphism hi reasons
  | Upper (t, point) -> lower_upper t point (why_of_reasons reasons)
  | Lower (t, point) -> raise_lower t point (why_of_reasons reasons)
;;

let kind_nodes = function
  | Edge (lo, _, hi) -> [ lo; hi ]
  | Upper (t, _) | Lower (t, _) -> [ t ]
;;

(* In the innermost [attempt]: the dormant constraints that failed to be added,
   and the layouts raised. *)
module Attempted = struct
  type t =
    { mutable failed : dormant list
    ; mutable raised : layout list
    }
end

let attempted : Attempted.t option Undo.Scoped.t =
  Undo.Scoped.create ~name:"mode.graph.attempted" ~default:None
;;

let fire dormant ~because =
  if dormant.fired
  then Ok ()
  else (
    log (fun () -> dormant.fired <- false);
    dormant.fired <- true;
    let result = add_kind dormant.kind (dormant.dormant_reasons @ because) in
    if Result.is_error result
    then
      Option.iter (Undo.Scoped.get attempted) ~f:(fun attempted ->
        attempted.failed <- dormant :: attempted.failed);
    result)
;;

module Layout_ = struct
  type t = layout

  let create_with ?conjunct_of ids =
    { layout_id = Id_source.next ids
    ; layout_state = Unknown
    ; bound = None
    ; layout_above = []
    ; layout_below = []
    ; waiting = []
    ; conjuncts = []
    ; conjunct_of
    }
  ;;

  let create ids = create_with ids
  let id t = t.layout_id

  let state t =
    match t.layout_state, t.bound with
    | Has_pointers _, _ -> `Has_pointers
    | Pointer_free, _ | Unknown, Some _ -> `Pointer_free
    | Unknown, None -> `Unknown
  ;;

  let below t = t.layout_below
  let conjunct_of t = t.conjunct_of

  let has_pointers t =
    match t.layout_state with
    | Has_pointers _ -> true
    | Unknown | Pointer_free -> false
  ;;

  let bound t = Option.map t.bound ~f:(fun bound -> bound.reason)

  let is_unknown t =
    match t.layout_state, t.bound with
    | Unknown, None -> true
    | Unknown, Some _ | Pointer_free, _ | Has_pointers _, _ -> false
  ;;

  let set_state t state =
    let previous = t.layout_state in
    log (fun () -> t.layout_state <- previous);
    t.layout_state <- state
  ;;

  let rec raise t ~because =
    match t.layout_state with
    | Has_pointers _ | Pointer_free -> Ok ()
    | Unknown ->
      (match t.bound with
       | Some bound -> Error (Mode_error.Has_pointers { because; bound })
       | None ->
         set_state t (Has_pointers because);
         Option.iter (Undo.Scoped.get attempted) ~f:(fun attempted ->
           attempted.raised <- t :: attempted.raised);
         let%bind.Result () =
           List.fold_result (List.rev t.waiting) ~init:() ~f:(fun () dormant ->
             fire dormant ~because)
         in
         let%bind.Result () =
           List.fold_result t.layout_above ~init:() ~f:(fun () above ->
             raise above ~because)
         in
         List.fold_result t.conjuncts ~init:() ~f:(fun () (other, both) ->
           match other.layout_state with
           | Has_pointers because' -> raise both ~because:(because @ because')
           | Unknown | Pointer_free -> Ok ()))
  ;;

  let rec pointer_free t =
    match t.layout_state with
    | Unknown ->
      set_state t Pointer_free;
      List.iter t.conjuncts ~f:(fun (_, both) -> pointer_free both)
    | Pointer_free | Has_pointers _ -> ()
  ;;

  let both ids a b =
    let both = create_with ~conjunct_of:(a, b) ids in
    (match state a, state b with
     | `Pointer_free, _ | _, `Pointer_free -> pointer_free both
     | `Has_pointers, `Has_pointers ->
       let because =
         match a.layout_state, b.layout_state with
         | Has_pointers because, Has_pointers because' -> because @ because'
         | _ -> []
       in
       set_state both (Has_pointers because)
     | _ ->
       List.iter
         [ a, b; b, a ]
         ~f:(fun (layout, other) ->
           let conjuncts = layout.conjuncts in
           log (fun () -> layout.conjuncts <- conjuncts);
           layout.conjuncts <- (other, both) :: conjuncts));
    both
  ;;

  let rec bound_by t bound =
    match t.layout_state, t.bound with
    | Has_pointers because, _ ->
      Error (Mode_error.Has_pointers { because; bound })
    | Pointer_free, _ | Unknown, Some _ -> Ok ()
    | Unknown, None ->
      log (fun () -> t.bound <- None);
      t.bound <- Some bound;
      List.iter t.conjuncts ~f:(fun (_, both) -> pointer_free both);
      List.fold_result t.layout_below ~init:() ~f:(fun () below ->
        bound_by below bound)
  ;;

  let add_below ~lower t =
    match lower.layout_state, t.layout_state with
    | _, (Has_pointers _ | Pointer_free) | Pointer_free, Unknown -> Ok ()
    | Has_pointers because, Unknown -> raise t ~because
    | Unknown, Unknown ->
      let above = lower.layout_above
      and below = t.layout_below in
      log (fun () ->
        lower.layout_above <- above;
        t.layout_below <- below);
      lower.layout_above <- t :: lower.layout_above;
      t.layout_below <- lower :: t.layout_below;
      (match t.bound with
       | None -> Ok ()
       | Some reason -> bound_by lower reason)
  ;;

  (* The layouts without [layout_below] that decide whether [t] has pointers:
     those of unbound variables, or conjuncts whose two sides are both still
     unknown (a conjunct with one side known simplifies to the other, or to
     pointer-free). *)
  let roots ts =
    let memo = Int.Table.create () in
    let visiting = Int.Hash_set.create () in
    let dedup xs =
      List.dedup_and_sort xs ~compare:(fun a b ->
        Int.compare a.layout_id b.layout_id)
    in
    let rec eval t =
      match state t with
      | `Pointer_free -> [], false
      | `Has_pointers -> [ t ], false
      | `Unknown ->
        (match Hashtbl.find memo t.layout_id with
         | Some cached -> cached, false
         | None ->
           if Hash_set.mem visiting t.layout_id
           then [], true
           else (
             Hash_set.add visiting t.layout_id;
             let from_below, below_cycle =
               List.fold
                 t.layout_below
                 ~init:([], false)
                 ~f:(fun (acc, cyc) below ->
                   let rs, c = eval below in
                   rs @ acc, cyc || c)
             in
             let result, hit_cycle =
               match t.conjunct_of with
               | Some (a, b) ->
                 let ra, ca = eval a in
                 let rb, cb = eval b in
                 let own =
                   match
                     List.find ra ~f:has_pointers, List.find rb ~f:has_pointers
                   with
                   | Some hp, Some _ -> [ hp ]
                   | Some _, None -> rb
                   | None, Some _ -> ra
                   | None, None ->
                     if List.is_empty ra || List.is_empty rb then [] else [ t ]
                 in
                 dedup (own @ from_below), below_cycle || ca || cb
               | None ->
                 if List.is_empty t.layout_below
                 then [ t ], false
                 else dedup from_below, below_cycle
             in
             Hash_set.remove visiting t.layout_id;
             if not hit_cycle
             then Hashtbl.set memo ~key:t.layout_id ~data:result;
             result, hit_cycle))
    in
    List.concat_map ts ~f:(fun t -> fst (eval t)) |> dedup
  ;;
end

(* Adds [kind] now if a guard has pointers, else once one does. *)
let guard kind ~guards reasons =
  match
    List.find_map guards ~f:(fun layout ->
      match layout.layout_state with
      | Has_pointers because -> Some because
      | Unknown | Pointer_free -> None)
  with
  | Some because -> add_kind kind (reasons @ because)
  | None ->
    let guards =
      List.filter guards ~f:(fun layout ->
        match layout.layout_state with
        | Unknown -> true
        | Pointer_free | Has_pointers _ -> false)
    in
    if not (List.is_empty guards)
    then (
      let dormant =
        { kind; guards; dormant_reasons = reasons; fired = false }
      in
      List.iter guards ~f:(fun layout ->
        let waiting = layout.waiting in
        log (fun () -> layout.waiting <- waiting);
        layout.waiting <- dormant :: waiting);
      List.iter (kind_nodes kind) ~f:(fun node ->
        let previous = node.dormant in
        log (fun () -> node.dormant <- previous);
        node.dormant <- dormant :: previous));
    Ok ()
;;

module Layout = struct
  include Layout_

  let raise t ~because = atomically (fun () -> raise t ~because)

  let bound_by ?instance t reason =
    atomically (fun () -> bound_by t { reason; instance })
  ;;

  let add_below ~lower t = atomically (fun () -> add_below ~lower t)

  let attempt f =
    let outer = Undo.Scoped.get attempted in
    let mine = { Attempted.failed = []; raised = [] } in
    let result =
      Undo.Scoped.with_value attempted (Some mine) (fun () -> atomically f)
    in
    match result with
    | Ok _ ->
      Option.iter outer ~f:(fun outer ->
        outer.failed <- mine.failed @ outer.failed;
        outer.raised <- mine.raised @ outer.raised);
      result
    | Error _ ->
      (* Undone, what the layouts raised guard would fire again: it all follows
         from the one binding that failed. *)
      let dropped =
        mine.failed
        @ List.concat_map mine.raised ~f:(fun layout -> layout.waiting)
      in
      Undo.atomically_exn (fun () ->
        List.iter dropped ~f:(fun dormant ->
          if not dormant.fired
          then (
            log (fun () -> dormant.fired <- false);
            dormant.fired <- true)));
      result
  ;;

  let may_hold_pointers t =
    match t.layout_state with
    | Pointer_free -> false
    | Has_pointers _ -> true
    | Unknown ->
      (* Raised outside any [attempt], which would keep what it raised. *)
      (match
         Undo.Scoped.with_value attempted None (fun () ->
           Undo.atomically (fun () ->
             Error (Result.is_ok (Layout_.raise t ~because:[]))))
       with
       | Error may -> may
       | Ok (_ : Nothing.t) -> .)
  ;;

  let pointer_free t = Undo.atomically_exn (fun () -> pointer_free t)
  let both ids a b = Undo.atomically_exn (fun () -> both ids a b)

  let guard_edge lo morphism hi ~guards reason =
    guard (Edge (lo, morphism, hi)) ~guards [ reason ]
  ;;

  let guard_upper node point ~guards reason =
    guard (Upper (node, point)) ~guards [ reason ]
  ;;
end

let add_edge lo morphism hi reason =
  add_kind (Edge (lo, morphism, hi)) [ reason ]
;;

let at_least t point reason = add_kind (Lower (t, point)) [ reason ]
let at_most t point reason = add_kind (Upper (t, point)) [ reason ]

module Direction = struct
  (** Along edges to the nodes above, or below. *)
  type t =
    | Up
    | Down
end

(* The reasons along a path, extended at either end in constant time, as
   searches extend paths at their end. *)
module Path = struct
  type t =
    | Reasons of Reason.t list
    | Append of t * t

  let empty = Reasons []
  let of_list reasons = Reasons reasons

  let append a b =
    match a, b with
    | Reasons [], t | t, Reasons [] -> t
    | _ -> Append (a, b)
  ;;

  let to_list t =
    let rec go t acc =
      match t with
      | Reasons reasons -> reasons @ acc
      | Append (a, b) -> go a (go b acc)
    in
    go t []
  ;;
end

(* Each node or edge a search of the graph looks at. *)
let work = Work.create "mode.graph"

module Search_table = struct
  type 'a entry =
    { mutable stamp : int
    ; mutable value : 'a
    }

  type 'a t =
    { entries : 'a entry Int.Table.t
    ; mutable stamp : int
    }

  let create () = { entries = Int.Table.create (); stamp = 0 }
  let reset t = t.stamp <- t.stamp + 1

  let find t key =
    match Hashtbl.find t.entries key with
    | Some entry when entry.stamp = t.stamp -> Some entry.value
    | Some _ | None -> None
  ;;

  let set t key value =
    match Hashtbl.find t.entries key with
    | Some entry ->
      entry.stamp <- t.stamp;
      entry.value <- value
    | None -> Hashtbl.set t.entries ~key ~data:{ stamp = t.stamp; value }
  ;;

  let mem_or_add t key x ~equal =
    match Hashtbl.find t.entries key with
    | Some entry when entry.stamp = t.stamp ->
      List.mem entry.value x ~equal
      ||
      (entry.value <- x :: entry.value;
       false)
    | Some entry ->
      entry.stamp <- t.stamp;
      entry.value <- [ x ];
      false
    | None ->
      Hashtbl.set t.entries ~key ~data:{ stamp = t.stamp; value = [ x ] };
      false
  ;;
end

let has_active_dormant node ~(direction : Direction.t) =
  List.exists node.dormant ~f:(fun dormant ->
    (not dormant.fired)
    &&
    match dormant.kind, direction with
    | Upper (n, _), Up -> phys_equal n node
    | Lower (n, _), Down -> phys_equal n node
    | Edge (lo, _, _), Up -> phys_equal lo node
    | Edge (_, _, hi), Down -> phys_equal hi node
    | Upper _, Down | Lower _, Up -> false)
;;

(* The constraints between [start] and the nodes [stop] accepts, through paths
   in nodes [through] accepts: [start <= m(other)] going [Up],
   [other <= m(start)] going [Down]. Also returns whether any visited node
   ([start] or a [through] node) has an unfired dormant constraint in
   [direction]. *)
let implied ~reached start ~(direction : Direction.t) ~stop ~through =
  let edges_of node =
    match direction with
    | Up -> node.succ
    | Down -> node.pred
  in
  match edges_of start with
  | [] -> [], has_active_dormant start ~direction
  | _ ->
    Search_table.reset reached;
    let reached_before node morphism =
      Search_table.mem_or_add
        reached
        node.id
        (Morphism.code morphism)
        ~equal:Int.equal
    in
    let found = ref [] in
    let saw_dormant = ref false in
    let rec visit node morphism path =
      if (not !saw_dormant) && has_active_dormant node ~direction
      then saw_dormant := true;
      List.iter (edges_of node) ~f:(fun edge ->
        Work.incr work;
        let other, morphism =
          match direction with
          | Up -> edge.hi, Morphism.compose morphism edge.morphism
          | Down -> edge.lo, Morphism.compose edge.morphism morphism
        in
        let path () =
          match direction with
          | Up -> Path.append path (Path.of_list edge.reasons)
          | Down -> Path.append (Path.of_list edge.reasons) path
        in
        if stop other
        then (
          if not (reached_before other morphism)
          then
            found
            := { other
               ; implied_morphism = morphism
               ; path = Path.to_list (path ())
               }
               :: !found)
        else if through other && not (reached_before other morphism)
        then visit other morphism (path ()))
    in
    visit start (Morphism.identity start.axis) Path.empty;
    let implied =
      List.rev !found
      |> List.filter ~f:(fun implied ->
        not
          (phys_equal implied.other start
           && Morphism.is_inflationary implied.implied_morphism))
    in
    implied, !saw_dormant
;;

module Fate = struct
  type t =
    | Outer
    | Kept
    | Generic
    | Eliminated
  [@@deriving equal]
end

let fate node ~rank ~kept : Fate.t =
  match node.state with
  | Generic _ -> Generic
  | Rank r when r <= rank -> Outer
  | Rank _ -> if kept node then Kept else Eliminated
;;

(* The dormant constraints of [x]'s scheme: those between it and the nodes kept
   or outer, through paths in internal nodes with dormant constraints, guarded
   by the layouts any of which has pointers once they hold. (Requiring each of a
   path's layouts, rather than any, would be more precise.) Those [above] and
   [below] already imply, unguarded, are left out.

   So read, the constraints of one kind and ends found through several paths are
   one, guarded by the union of the paths' layouts: a node is visited with the
   union of those of the paths to it, again only when that grows, so at most
   once per layout. *)
module Int3 = struct
  module T = struct
    type t = int * int * int [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Kind_key = struct
  module T = struct
    type t =
      | Edge of Int3.t
      | Upper of int
      | Lower of int
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let guarded_implied
  ?(search_up = true)
  ?(search_down = true)
  x
  ~is_kept
  ~is_outer
  ~internal
  ~above
  ~below
  ~above_of
  =
  if not (search_up || search_down)
  then []
  else (
    let by_id a b = Int.compare a.layout_id b.layout_id in
    let union a b =
      List.merge a b ~compare:by_id
      |> List.remove_consecutive_duplicates ~equal:phys_equal
    in
    let subset a b =
      List.for_all a ~f:(fun layout -> List.mem b layout ~equal:phys_equal)
    in
    let kind_key = function
      | Edge (lo, morphism, hi) ->
        Kind_key.Edge (lo.id, Morphism.code morphism, hi.id)
      | Upper (_, point) -> Upper point
      | Lower (_, point) -> Lower point
    in
    (* By kind: the guards so far, and the reasons of the first path found. *)
    let found = Kind_key.Table.create () in
    let add kind guards path =
      if not (List.is_empty guards)
      then
        Hashtbl.update found (kind_key kind) ~f:(function
          | None -> kind, guards, path
          | Some (kind, guards', path) -> kind, union guards guards', path)
    in
    (* An annotated layout never has pointers. *)
    let guards_of dormant =
      if dormant.fired
      then None
      else (
        match
          List.filter (Layout.roots dormant.guards) ~f:(fun layout ->
            Option.is_none layout.bound)
        with
        | [] -> None
        | roots -> Some (List.sort roots ~compare:by_id))
    in
    let reached_guards = Search_table.create () in
    let search ~(direction : Direction.t) =
      (* By node and morphism: the guards it was last visited with, [[]] once
         reached by a path not guarded. *)
      Search_table.reset reached_guards;
      let visited node morphism =
        Search_table.find reached_guards node.id
        |> Option.bind ~f:(fun reached ->
          List.Assoc.find reached (Morphism.code morphism) ~equal:Int.equal)
      in
      let unguarded = Queue.create ()
      and guarded = Queue.create () in
      let reach node morphism guards path =
        let visit guards =
          let current =
            Search_table.find reached_guards node.id |> Option.value ~default:[]
          in
          Search_table.set
            reached_guards
            node.id
            (List.Assoc.add
               current
               (Morphism.code morphism)
               guards
               ~equal:Int.equal);
          Queue.enqueue
            (if List.is_empty guards then unguarded else guarded)
            (node, morphism, guards, path)
        in
        match visited node morphism with
        | Some [] -> ()
        | None -> visit guards
        | Some current ->
          if List.is_empty guards
          then visit []
          else if not (subset guards current)
          then visit (union guards current)
      in
      let step other morphism guards path =
        Work.incr work;
        let kept =
          match direction with
          | Up -> is_kept other
          | Down -> false
        in
        if kept || is_outer other
        then
          add
            (match direction with
             | Up -> Edge (x, morphism, other)
             | Down -> Edge (other, morphism, x))
            guards
            (lazy (Path.to_list path))
        else if internal other
        then reach other morphism guards path
      in
      let visit (node, morphism, guards, path) =
        (* Unless visited again since, with more guards. *)
        if List.equal
             phys_equal
             guards
             (Option.value_exn (visited node morphism))
        then (
          if (not (List.is_empty guards)) && not (phys_equal node x)
          then (
            match direction with
            | Up ->
              add
                (Upper (x, Morphism.right morphism node.upper))
                guards
                (lazy
                  (Why.to_list node.upper_why @ List.rev (Path.to_list path)))
            | Down ->
              add
                (Lower (x, Morphism.left morphism node.lower))
                guards
                (lazy (Why.to_list node.lower_why @ Path.to_list path)));
          List.iter node.dormant ~f:(fun dormant ->
            match guards_of dormant with
            | None -> ()
            | Some dormant_guards ->
              let guards = union guards dormant_guards in
              (match dormant.kind, direction with
               | Upper (n, point), Up when phys_equal n node ->
                 add
                   (Upper (x, Morphism.right morphism point))
                   guards
                   (lazy
                     (dormant.dormant_reasons @ List.rev (Path.to_list path)))
               | Lower (n, point), Down when phys_equal n node ->
                 add
                   (Lower (x, Morphism.left morphism point))
                   guards
                   (lazy (dormant.dormant_reasons @ Path.to_list path))
               | Edge (lo, edge_morphism, hi), Up when phys_equal lo node ->
                 step
                   hi
                   (Morphism.compose morphism edge_morphism)
                   guards
                   (Path.append path (Path.of_list dormant.dormant_reasons))
               | Edge (lo, edge_morphism, hi), Down when phys_equal hi node ->
                 step
                   lo
                   (Morphism.compose edge_morphism morphism)
                   guards
                   (Path.append (Path.of_list dormant.dormant_reasons) path)
               | (Edge _ | Upper _ | Lower _), _ -> ()));
          match direction with
          | Up ->
            List.iter node.succ ~f:(fun edge ->
              step
                edge.hi
                (Morphism.compose morphism edge.morphism)
                guards
                (Path.append path (Path.of_list edge.reasons)))
          | Down ->
            List.iter node.pred ~f:(fun edge ->
              step
                edge.lo
                (Morphism.compose edge.morphism morphism)
                guards
                (Path.append (Path.of_list edge.reasons) path)))
      in
      reach x (Morphism.identity x.axis) [] Path.empty;
      (* What paths not guarded reach first, so that guarded ones skip it. *)
      while not (Queue.is_empty unguarded) do
        visit (Queue.dequeue_exn unguarded)
      done;
      while not (Queue.is_empty guarded) do
        visit (Queue.dequeue_exn guarded)
      done
    in
    if search_up then search ~direction:Up;
    if search_down then search ~direction:Down;
    let found =
      Hashtbl.data found
      |> List.map ~f:(fun (kind, guards, path) ->
        { kind; guards; dormant_reasons = Lazy.force path; fired = false })
    in
    let implied_by (implied : implied list) other morphism =
      List.exists implied ~f:(fun implied ->
        phys_equal implied.other other
        && Morphism.le implied.implied_morphism morphism)
    in
    (* By [hi]: the [x <= m(hi)] another, to a kept node, implies with a
       constraint of that node's scheme. *)
    let through = Int.Table.create () in
    List.iter found ~f:(fun dormant ->
      match dormant.kind with
      | Edge (lo, morphism, mid) when phys_equal lo x && is_kept mid ->
        List.iter (above_of mid) ~f:(fun implied ->
          Hashtbl.add_multi
            through
            ~key:implied.other.id
            ~data:(dormant, Morphism.compose morphism implied.implied_morphism))
      | Edge _ | Upper _ | Lower _ -> ());
    let implied_through dormant =
      match dormant.kind with
      | Edge (lo, morphism, hi) when phys_equal lo x ->
        List.exists (Hashtbl.find_multi through hi.id) ~f:(fun (other, via) ->
          (not (phys_equal other dormant))
          && subset other.guards dormant.guards
          && Morphism.le via morphism)
      | Edge _ | Upper _ | Lower _ -> false
    in
    List.filter found ~f:(fun dormant ->
      let redundant =
        match dormant.kind with
        | Upper (_, point) -> point >= x.upper
        | Lower (_, point) -> point <= x.lower
        | Edge (lo, morphism, hi) ->
          if phys_equal lo x
          then
            (phys_equal hi x && Morphism.is_inflationary morphism)
            || implied_by above hi morphism
          else implied_by below lo morphism
      in
      not (redundant || implied_through dormant))
    |> List.sort ~compare:(fun a b ->
      Kind_key.compare (kind_key a.kind) (kind_key b.kind)))
;;

let generalize nodes ~rank =
  Undo.assert_not_atomic "generalize";
  let kept =
    List.filter nodes ~f:(fun node ->
      match node.state with
      | Rank r -> r > rank
      | Generic _ -> false)
    |> List.dedup_and_sort ~compare:(fun a b -> Int.compare a.id b.id)
  in
  let unresolved node =
    List.filter node.meets ~f:(fun meet ->
      (not meet.resolved)
      && List.for_all [ meet.a; meet.b; meet.c ] ~f:(fun node ->
        not (is_generic node)))
  in
  (* A meet can't be summarized by edges: the nodes of those reachable from the
     nodes kept are kept too. *)
  let kept, kept_ids =
    let local node =
      match node.state with
      | Rank r -> r > rank
      | Generic _ -> false
    in
    let seen = Int.Hash_set.create () in
    let must = Int.Hash_set.of_list (List.map kept ~f:(fun node -> node.id)) in
    let extra = Queue.create () in
    let todo = Stack.of_list kept in
    while not (Stack.is_empty todo) do
      let node = Stack.pop_exn todo in
      if Hash_set.strict_add seen node.id |> Hash_set.Ok_or_duplicate.is_ok
      then (
        let meets = unresolved node in
        if (not (List.is_empty meets))
           && Hash_set.strict_add must node.id |> Hash_set.Ok_or_duplicate.is_ok
        then Queue.enqueue extra node;
        List.iter meets ~f:(fun meet ->
          List.iter [ meet.a; meet.b; meet.c ] ~f:(fun other ->
            if local other
               && Hash_set.strict_add must other.id
                  |> Hash_set.Ok_or_duplicate.is_ok
            then (
              Queue.enqueue extra other;
              Stack.push todo other)));
        List.iter node.succ ~f:(fun edge ->
          if local edge.hi then Stack.push todo edge.hi);
        List.iter node.pred ~f:(fun edge ->
          if local edge.lo then Stack.push todo edge.lo))
    done;
    let kept =
      if Queue.is_empty extra
      then kept
      else
        List.dedup_and_sort
          (kept @ Queue.to_list extra)
          ~compare:(fun a b -> Int.compare a.id b.id)
    in
    kept, must
  in
  let fate node =
    fate node ~rank ~kept:(fun node -> Hash_set.mem kept_ids node.id)
  in
  let is_kept node = Fate.equal (fate node) Kept in
  let is_outer node = Fate.equal (fate node) Outer in
  (* Nodes of other schemes are passed through, as eliminated ones are. *)
  let internal node =
    match fate node with
    | Eliminated | Generic -> true
    | Outer | Kept -> false
  in
  let above = Int.Table.create ()
  and below = Int.Table.create ()
  and dormant_up = Int.Hash_set.create ()
  and dormant_down = Int.Hash_set.create ()
  and reached = Search_table.create () in
  List.iter kept ~f:(fun node ->
    let up, saw_up =
      implied
        ~reached
        node
        ~direction:Up
        ~stop:(fun other -> is_kept other || is_outer other)
        ~through:internal
    in
    let down, saw_down =
      implied ~reached node ~direction:Down ~stop:is_outer ~through:internal
    in
    Hashtbl.set above ~key:node.id ~data:up;
    Hashtbl.set below ~key:node.id ~data:down;
    if saw_up then Hash_set.add dormant_up node.id;
    if saw_down then Hash_set.add dormant_down node.id);
  let find table node =
    Hashtbl.find table node.id |> Option.value ~default:[]
  in
  (* The constraints [n <= m(y)] of the kept [y] by the outer [n]. *)
  let outer_below = Int.Table.create () in
  List.iter kept ~f:(fun y ->
    List.iter (find below y) ~f:(fun c ->
      if is_outer c.other
      then Hashtbl.add_multi outer_below ~key:c.other.id ~data:(y, c)));
  (* The constraints [n <= m(other)] from [n] in the scheme. Edges between outer
     nodes are not used: a later generalization may make one end generic and the
     other not, so an instance would lose them. *)
  let out n =
    if is_kept n
    then List.map (find above n) ~f:(fun c -> c, c.other)
    else if is_outer n
    then List.map (Hashtbl.find_multi outer_below n.id) ~f:(fun (y, c) -> c, y)
    else []
  in
  (* The nodes of the constraints, numbered, and their constraints: the [i]th
     from node [v] is [constraint_ids.(v).(i)], to [succ.(v).(i)]. *)
  let index = Int.Table.create () in
  let nodes = Queue.create () in
  let add node =
    Hashtbl.find_or_add index node.id ~default:(fun () ->
      Queue.enqueue nodes node;
      Queue.length nodes - 1)
  in
  List.iter kept ~f:(fun y ->
    ignore (add y : int);
    List.iter (find below y) ~f:(fun c -> ignore (add c.other : int)));
  let outs = Queue.create () in
  while Queue.length outs < Queue.length nodes do
    Queue.enqueue
      outs
      (Array.of_list_map
         (out (Queue.get nodes (Queue.length outs)))
         ~f:(fun (c, other) -> c, add other))
  done;
  let outs = Queue.to_array outs in
  let succ =
    Array.map outs ~f:(Array.map ~f:(fun (c, w) -> w, c.implied_morphism))
  in
  let n_constraints = ref 0 in
  let constraint_ids =
    Array.map outs ~f:(fun constraints ->
      Array.map constraints ~f:(fun _ ->
        let id = !n_constraints in
        incr n_constraints;
        id))
  in
  (* Of [src <= m(dst)]: [(v, i, id)], the [i]th constraint from the [v]th node,
     numbered [id]. *)
  let constraint_at =
    let by_key = Int3.Table.create () in
    Array.iteri outs ~f:(fun v constraints ->
      Array.iteri constraints ~f:(fun i (c, w) ->
        Hashtbl.add_exn
          by_key
          ~key:(v, w, Morphism.code c.implied_morphism)
          ~data:(v, i, constraint_ids.(v).(i))));
    fun ~src ~dst c ->
      Hashtbl.find_exn
        by_key
        ( Hashtbl.find_exn index src.id
        , Hashtbl.find_exn index dst.id
        , Morphism.code c.implied_morphism )
  in
  let dropped = Array.create ~len:!n_constraints false in
  (* Whether [src <= m(dst)] follows from the constraints not dropped, other
     than [excluding]. *)
  let derivable =
    let visited = Array.create ~len:(Array.length succ) [] in
    let touched = Stack.create () in
    fun ~excluding ~src ~dst m ->
      let rec go v acc =
        Work.incr work;
        (v = dst && Morphism.le acc m)
        ||
        let code = Morphism.code acc in
        (not (List.mem visited.(v) code ~equal:Int.equal))
        &&
        (if List.is_empty visited.(v) then Stack.push touched v;
         visited.(v) <- code :: visited.(v);
         let constraints = succ.(v) in
         let ids = constraint_ids.(v) in
         let rec any i =
           i < Array.length constraints
           && ((let id = ids.(i) in
                id <> excluding
                && (not dropped.(id))
                &&
                let w, e = constraints.(i) in
                go w (Morphism.compose acc e))
               || any (i + 1))
         in
         any 0)
      in
      let derivable = go src (Morphism.identity (Queue.get nodes src).axis) in
      Stack.until_empty touched (fun v -> visited.(v) <- []);
      derivable
  in
  (* Whether each constraint is implied, decided once for all those for which
     that doesn't depend on which others are dropped first. *)
  let verdicts = Implied_constraints.create ~succ in
  (* Drops, one at a time, the constraints the others imply. Each dropped one is
     implied by those remaining when it is dropped, so by the final ones. *)
  let reduce constraints ~src ~dst =
    List.iter constraints ~f:(fun c ->
      let src = src c
      and dst = dst c in
      let v, i, id = constraint_at ~src ~dst c in
      if match Implied_constraints.verdict verdicts ~src:v i with
         | Implied -> true
         | Not_implied -> false
         | Unknown ->
           derivable
             ~excluding:id
             ~src:v
             ~dst:(Hashtbl.find_exn index dst.id)
             c.implied_morphism
      then dropped.(id) <- true)
  in
  List.iter kept ~f:(fun x ->
    reduce (find above x) ~src:(fun _ -> x) ~dst:(fun c -> c.other);
    reduce (find below x) ~src:(fun c -> c.other) ~dst:(fun _ -> x));
  List.iter kept ~f:(fun x ->
    let keep table ~src ~dst =
      Hashtbl.set
        table
        ~key:x.id
        ~data:
          (List.filter (find table x) ~f:(fun c ->
             let _, _, id = constraint_at ~src:(src c) ~dst:(dst c) c in
             not dropped.(id)))
    in
    keep above ~src:(fun _ -> x) ~dst:(fun c -> c.other);
    keep below ~src:(fun c -> c.other) ~dst:(fun _ -> x));
  let guarded =
    List.map kept ~f:(fun x ->
      let search_up = Hash_set.mem dormant_up x.id
      and search_down = Hash_set.mem dormant_down x.id in
      ( x
      , guarded_implied
          ~search_up
          ~search_down
          x
          ~is_kept
          ~is_outer
          ~internal
          ~above:(find above x)
          ~below:(find below x)
          ~above_of:(find above) ))
  in
  let taken = Int3.Hash_set.create () in
  let scheme_meets node =
    List.filter (unresolved node) ~f:(fun meet ->
      Hash_set.strict_add taken (meet.a.id, meet.b.id, meet.c.id)
      |> Hash_set.Ok_or_duplicate.is_ok)
  in
  let scheme_meets = List.map guarded ~f:(fun (node, _) -> scheme_meets node) in
  List.iter2_exn guarded scheme_meets ~f:(fun (node, guarded) scheme_meets ->
    node.state
    <- Generic
         { above = find above node
         ; below = find below node
         ; guarded
         ; scheme_meets
         });
  (* A scheme is fixed once made: its instances add what it guards. *)
  List.iter kept ~f:(fun node ->
    List.iter node.dormant ~f:(fun dormant ->
      if not dormant.fired
      then (
        dormant.fired <- true;
        List.iter dormant.guards ~f:(fun layout ->
          layout.waiting
          <- List.filter layout.waiting ~f:(fun d -> not (phys_equal d dormant)))));
    node.dormant <- [])
;;

let reopen node ~rank =
  Undo.assert_not_atomic "reopen";
  match node.state with
  | Generic _ -> node.state <- Rank rank
  | Rank _ -> ()
;;

let create_generic ~var_id axes ~edges =
  let nodes = List.map axes ~f:(fun axis -> create ~var_id axis ~rank:0) in
  let node axis =
    List.find_exn nodes ~f:(fun node -> Axis.Any.equal node.axis axis)
  in
  let edges = edges node in
  List.iter edges ~f:(fun (lo, morphism, hi, reason) ->
    if Morphism.left morphism lo.lower > hi.lower
       || Morphism.right morphism hi.upper < lo.upper
    then raise_s [%message "Graph.create_generic: an edge tightens a bound"];
    let edge = { lo; morphism; hi; reasons = [ reason ] } in
    lo.succ <- edge :: lo.succ;
    hi.pred <- edge :: hi.pred);
  let implied ~f node = List.filter_map edges ~f:(fun edge -> f node edge) in
  List.iter nodes ~f:(fun node ->
    let above =
      implied node ~f:(fun node (lo, implied_morphism, hi, reason) ->
        Option.some_if
          (phys_equal lo node)
          { other = hi; implied_morphism; path = [ reason ] })
    and below =
      implied node ~f:(fun node (lo, implied_morphism, hi, reason) ->
        Option.some_if
          (phys_equal hi node)
          { other = lo; implied_morphism; path = [ reason ] })
    in
    node.state <- Generic { above; below; guarded = []; scheme_meets = [] });
  node
;;

(* Number roots in scheme order and shared nodes on first visit. An instance
   copies the generic graph, but shares non-generic nodes and layout guards. *)
module Scheme_key = struct
  type node = t

  type constraint_ =
    | Relate of int * Morphism.t * int
    | At_most of int * int
    | At_least of int * int
  [@@deriving compare, equal, sexp_of]

  type description =
    | External of int
    | Bound of
        { axis : int
        ; variable : int
        ; lower : int
        ; upper : int
        ; edges : constraint_ list
        ; guards : (constraint_ * int list) list
        ; meets : (int * int * int) list
        }
  [@@deriving compare, equal, sexp_of]

  type t = int list * description list [@@deriving compare, equal, sexp_of]

  let create roots =
    let variables = Int.Table.create () in
    let indices = Int.Table.create () in
    let pending = Queue.create () in
    let index (n : node) =
      Hashtbl.find_or_add indices n.id ~default:(fun () ->
        Queue.enqueue pending n;
        Hashtbl.length indices)
    in
    let roots = List.map roots ~f:index in
    let describe (n : node) =
      match n.state with
      | Rank _ -> External n.id
      | Generic { above; below; guarded; scheme_meets } ->
        let variable =
          Hashtbl.find_or_add variables n.var_id ~default:(fun () ->
            Hashtbl.length variables)
        in
        let edge lo m hi =
          let lo = index lo in
          Relate (lo, m, index hi)
        in
        let edges =
          List.map above ~f:(fun i -> edge n i.implied_morphism i.other)
          @ List.map below ~f:(fun i -> edge i.other i.implied_morphism n)
        in
        let guards =
          List.map guarded ~f:(fun d ->
            let c =
              match d.kind with
              | Edge (a, m, b) -> edge a m b
              | Upper (_, p) -> At_most (index n, p)
              | Lower (_, p) -> At_least (index n, p)
            in
            c, List.map d.guards ~f:(fun g -> g.layout_id))
        in
        let meets =
          List.map scheme_meets ~f:(fun m ->
            let a = index m.a in
            let b = index m.b in
            a, b, index m.c)
        in
        Bound
          { axis = Axis.Any.index n.axis
          ; variable
          ; lower = n.lower
          ; upper = n.upper
          ; edges
          ; guards
          ; meets
          }
    in
    let descriptions = Queue.create () in
    while not (Queue.is_empty pending) do
      Queue.enqueue descriptions (describe (Queue.dequeue_exn pending))
    done;
    roots, Queue.to_list descriptions
  ;;
end

module Instance = struct
  type node = t

  let create_node = create

  type t =
    { ids : Id_source.t
    ; rank : int
    ; var_ids : int Int.Table.t
    ; nodes : node Int.Table.t
    }

  let create ids ~rank =
    { ids; rank; var_ids = Int.Table.create (); nodes = Int.Table.create () }
  ;;

  let var_id t var_id =
    Hashtbl.find_or_add t.var_ids var_id ~default:(fun () ->
      Id_source.next t.ids)
  ;;

  let rec instantiate t (node : node) =
    match node.state with
    | Rank _ -> node
    | Generic { above; below; guarded; scheme_meets } ->
      (match Hashtbl.find t.nodes node.id with
       | Some copy -> copy
       | None ->
         let copy =
           { (create_node ~var_id:(var_id t node.var_id) node.axis ~rank:t.rank) with
             lower = node.lower
           ; lower_why = node.lower_why
           ; upper = node.upper
           ; upper_why = node.upper_why
           }
         in
         atomically (fun () ->
           Hashtbl.set t.nodes ~key:node.id ~data:copy;
           log (fun () -> Hashtbl.remove t.nodes node.id);
           let%bind.Result () =
             List.fold_result above ~init:() ~f:(fun () implied ->
               add_edge'
                 copy
                 implied.implied_morphism
                 (instantiate t implied.other)
                 implied.path)
           in
           let%bind.Result () =
             List.fold_result below ~init:() ~f:(fun () implied ->
               add_edge'
                 (instantiate t implied.other)
                 implied.implied_morphism
                 copy
                 implied.path)
           in
           List.fold_result guarded ~init:() ~f:(fun () dormant ->
             let kind =
               match dormant.kind with
               | Edge (lo, morphism, hi) ->
                 Edge (instantiate t lo, morphism, instantiate t hi)
               | Upper (_, point) -> Upper (copy, point)
               | Lower (_, point) -> Lower (copy, point)
             in
             guard kind ~guards:dormant.guards dormant.dormant_reasons)
           |> Result.bind ~f:(fun () ->
             List.fold_result scheme_meets ~init:() ~f:(fun () meet ->
               add_meet
                 (instantiate t meet.a)
                 (instantiate t meet.b)
                 (instantiate t meet.c)
                 meet.meet_reasons)))
         |> Mode_error.ok_exn;
         copy)
  ;;
end

let rank t =
  match t.state with
  | Rank rank -> Some rank
  | Generic _ -> None
;;

let var_id t = t.var_id

let above sources ~more =
  let seen = Int.Hash_set.create () in
  let found = Queue.create () in
  let todo = Stack.of_list sources in
  while not (Stack.is_empty todo) do
    let node = Stack.pop_exn todo in
    Work.incr work;
    if not (Hash_set.mem seen node.id)
    then (
      Hash_set.add seen node.id;
      Queue.enqueue found node;
      List.iter
        (List.rev (List.map node.succ ~f:(fun edge -> edge.hi) @ more node))
        ~f:(Stack.push todo))
  done;
  Queue.to_list found
;;

module Above_each = struct
  type node = t

  type t =
    { kept : node array
    ; above : Bitset.t array
    }

  (* The nodes are found in one search from all [sources], which also gives
     their strongly connected components (Tarjan's), each after those it leads
     to: so each component's set, its kept nodes' positions and the sets of the
     components it has edges to, is made in one pass. *)
  let create sources ~keep =
    let index = Int.Table.create () in
    let low = Int.Table.create () in
    let on_stack = Int.Hash_set.create () in
    let component = Stack.create () in
    let finished = Queue.create () in
    let components = Queue.create () in
    let start node =
      let at = Hashtbl.length index in
      Hashtbl.set index ~key:node.id ~data:at;
      Hashtbl.set low ~key:node.id ~data:at;
      Stack.push component node;
      Hash_set.add on_stack node.id
    in
    let lower node bound =
      Hashtbl.update low node.id ~f:(fun current ->
        Int.min (Option.value_exn current) bound)
    in
    let close node =
      let rec pop members =
        let member = Stack.pop_exn component in
        Hash_set.remove on_stack member.id;
        if phys_equal member node
        then member :: members
        else pop (member :: members)
      in
      Queue.enqueue components (pop [])
    in
    let visit source =
      if not (Hashtbl.mem index source.id)
      then (
        start source;
        let todo = Stack.singleton (source, ref source.succ) in
        while not (Stack.is_empty todo) do
          let node, edges = Stack.top_exn todo in
          Work.incr work;
          match !edges with
          | edge :: rest ->
            edges := rest;
            let hi = edge.hi in
            if not (Hashtbl.mem index hi.id)
            then (
              start hi;
              Stack.push todo (hi, ref hi.succ))
            else if Hash_set.mem on_stack hi.id
            then lower node (Hashtbl.find_exn index hi.id)
          | [] ->
            ignore (Stack.pop_exn todo : node * edge list ref);
            Queue.enqueue finished node;
            let node_low = Hashtbl.find_exn low node.id in
            Option.iter (Stack.top todo) ~f:(fun (parent, _) ->
              lower parent node_low);
            if node_low = Hashtbl.find_exn index node.id then close node
        done)
    in
    List.iter sources ~f:visit;
    let position = Int.Table.create () in
    let kept = Queue.create () in
    Queue.iter finished ~f:(fun node ->
      if keep node
      then (
        Hashtbl.set position ~key:node.id ~data:(Queue.length kept);
        Queue.enqueue kept node));
    let kept = Queue.to_array kept in
    let sets = Int.Table.create () in
    Queue.iter components ~f:(fun members ->
      let set = Bitset.create (Array.length kept) in
      List.iter members ~f:(fun member ->
        Option.iter (Hashtbl.find position member.id) ~f:(Bitset.add set));
      List.iter members ~f:(fun member ->
        List.iter member.succ ~f:(fun edge ->
          Work.incr work;
          Option.iter (Hashtbl.find sets edge.hi.id) ~f:(fun above ->
            ignore (Bitset.union set above : bool))));
      List.iter members ~f:(fun member ->
        Hashtbl.set sets ~key:member.id ~data:set));
    { kept
    ; above =
        Array.of_list_map sources ~f:(fun source ->
          Hashtbl.find_exn sets source.id)
    }
  ;;
end

(* What a generic node's scheme adds to every instance, as a layout guarding it
   has pointers. *)
let holding t =
  match t.state with
  | Rank _ -> []
  | Generic { guarded; _ } ->
    List.filter_map guarded ~f:(fun dormant ->
      Option.some_if
        (List.exists (Layout.roots dormant.guards) ~f:Layout.has_pointers)
        dormant.kind)
;;

module Floors = struct
  type t = int Int.Table.t

  let create () = Int.Table.create ()

  (* A generic node's constraints are those its scheme keeps, which imply the
     rest. The nodes of edges into it may have schemes of their own, generalized
     later, so their floors count too: to a fixpoint, as the edges may form
     cycles. A floor computed is final, as it is a fixpoint over all the nodes
     it comes from, so [t] keeps it for later queries. *)
  (* A meet [node]'s floor comes from, through its other two nodes. *)
  let meet_into node meet =
    phys_equal meet.c node
    && not (phys_equal meet.a node || phys_equal meet.b node)
  ;;

  let lower (known : t) node =
    match Hashtbl.find known node.id with
    | Some floor -> floor
    | None ->
      let first_holding = holding node in
      if List.is_empty first_holding
         && not (List.exists node.meets ~f:(meet_into node))
      then (
        Work.incr work;
        node.lower)
      else (
        let holding n =
          if phys_equal n node then first_holding else holding n
        in
        let floors = Int.Table.create () in
        let into = Int.Table.create () in
        let dependents = Int.Table.create () in
        let nodes = Queue.create () in
        let todo = Stack.singleton node in
        while not (Stack.is_empty todo) do
          let node = Stack.pop_exn todo in
          Work.incr work;
          if not (Hashtbl.mem floors node.id)
          then (
            Hashtbl.set floors ~key:node.id ~data:node.lower;
            Hashtbl.set
              into
              ~key:node.id
              ~data:
                (List.filter_map (holding node) ~f:(function
                   | Lower (_, point) -> Some (`Point point)
                   | Edge (lo, morphism, hi) when phys_equal hi node ->
                     (match Hashtbl.find known lo.id with
                      | Some floor ->
                        Some (`Point (Morphism.left morphism floor))
                      | None ->
                        Stack.push todo lo;
                        Hashtbl.add_multi dependents ~key:lo.id ~data:node;
                        Some (`From (lo, morphism)))
                   | Edge _ | Upper _ -> None)
                 @ List.filter_map node.meets ~f:(fun meet ->
                   if meet_into node meet
                   then (
                     List.iter [ meet.a; meet.b ] ~f:(fun lo ->
                       if not (Hashtbl.mem known lo.id)
                       then (
                         Stack.push todo lo;
                         Hashtbl.add_multi dependents ~key:lo.id ~data:node));
                     Some (`Meet (meet.a, meet.b)))
                   else None));
            Queue.enqueue nodes node)
        done;
        let floor node =
          match Hashtbl.find floors node.id with
          | Some floor -> floor
          | None -> Hashtbl.find_exn known node.id
        in
        let queued = Int.Hash_set.create () in
        Queue.iter nodes ~f:(fun node -> Hash_set.add queued node.id);
        while not (Queue.is_empty nodes) do
          let node = Queue.dequeue_exn nodes in
          Work.incr work;
          Hash_set.remove queued node.id;
          let lower =
            List.fold
              (Hashtbl.find_exn into node.id)
              ~init:(floor node)
              ~f:(fun lower -> function
              | `Point point -> Int.max lower point
              | `From (lo, morphism) ->
                Int.max lower (Morphism.left morphism (floor lo))
              | `Meet (a, b) -> Int.max lower (Int.min (floor a) (floor b)))
          in
          if lower > floor node
          then (
            Hashtbl.set floors ~key:node.id ~data:lower;
            List.iter
              (Hashtbl.find_multi dependents node.id)
              ~f:(fun dependent ->
                if not (Hash_set.mem queued dependent.id)
                then (
                  Hash_set.add queued dependent.id;
                  Queue.enqueue nodes dependent)))
        done;
        Hashtbl.iteri floors ~f:(fun ~key ~data -> Hashtbl.set known ~key ~data);
        floor node)
  ;;
end

let scheme_lower t = Floors.lower (Floors.create ()) t

let scheme_upper t =
  List.fold (holding t) ~init:t.upper ~f:(fun upper -> function
    | Upper (_, point) -> Int.min upper point
    | Edge _ | Lower _ -> upper)
;;

let forward t =
  match t.state with
  | Rank _ -> List.map t.succ ~f:(fun edge -> edge.morphism, edge.hi)
  | Generic { above; _ } ->
    List.map above ~f:(fun { other; implied_morphism; _ } ->
      implied_morphism, other)
    @ List.filter_map (holding t) ~f:(function
      | Edge (lo, morphism, hi) when phys_equal lo t -> Some (morphism, hi)
      | Edge _ | Upper _ | Lower _ -> None)
;;

let raised ?(floors = Floors.create ()) seeds =
  let estimates = Int.Table.create () in
  let raised = Int.Table.create () in
  let nodes = Queue.create () in
  let estimate node =
    Work.incr work;
    Hashtbl.find_or_add estimates node.id ~default:(fun () ->
      let lower = Floors.lower floors node in
      if lower > node.lower
      then (
        Hashtbl.set raised ~key:node.id ~data:node;
        Queue.enqueue nodes node);
      lower)
  in
  let raise_to node point =
    if point <= estimate node
    then Ok ()
    else if point > scheme_upper node
    then Error ()
    else (
      Hashtbl.set estimates ~key:node.id ~data:point;
      Hashtbl.set raised ~key:node.id ~data:node;
      Queue.enqueue nodes node;
      Ok ())
  in
  let rec propagate () =
    match Queue.dequeue nodes with
    | None -> Ok ()
    | Some node ->
      let%bind.Result () =
        List.fold_result (forward node) ~init:() ~f:(fun () (morphism, other) ->
          raise_to other (Morphism.left morphism (estimate node)))
      in
      let%bind.Result () =
        List.fold_result node.meets ~init:() ~f:(fun () meet ->
          if meet.resolved || phys_equal meet.c node
          then Ok ()
          else raise_to meet.c (Int.min (estimate meet.a) (estimate meet.b)))
      in
      propagate ()
  in
  match
    let%bind.Result () =
      List.fold_result seeds ~init:() ~f:(fun () (node, point) ->
        raise_to node point)
    in
    propagate ()
  with
  | Error () -> None
  | Ok () ->
    Some (Hashtbl.data raised |> List.map ~f:(fun node -> node, estimate node))
;;

(* The nodes [t]'s lower bound may come from, through edges and dormant edges
   not fired, and the layouts deciding whether those are. *)
let lower_sources t =
  let seen = Int.Hash_set.create () in
  let nodes = Queue.create () in
  let guards = Queue.create () in
  let todo = Stack.singleton t in
  while not (Stack.is_empty todo) do
    let node = Stack.pop_exn todo in
    Work.incr work;
    if Hash_set.strict_add seen node.id |> Hash_set.Ok_or_duplicate.is_ok
    then (
      Queue.enqueue nodes node;
      List.iter node.pred ~f:(fun edge -> Stack.push todo edge.lo);
      List.iter node.meets ~f:(fun meet ->
        if phys_equal meet.c node
        then (
          Stack.push todo meet.a;
          Stack.push todo meet.b));
      List.iter node.dormant ~f:(fun dormant ->
        match dormant.kind with
        | _ when dormant.fired -> ()
        | Edge (lo, _, hi) when phys_equal hi node ->
          Queue.enqueue_all guards dormant.guards;
          Stack.push todo lo
        | Lower _ -> Queue.enqueue_all guards dormant.guards
        | Edge _ | Upper _ -> ()))
  done;
  ( Queue.to_list nodes
  , Layout.roots (Queue.to_list guards)
    |> List.filter ~f:(fun layout ->
      Option.is_none layout.bound
      &&
      match layout.layout_state with
      | Unknown -> true
      | Pointer_free | Has_pointers _ -> false) )
;;

let lower_assuming t ~raised =
  let estimates = Int.Table.create () in
  let nodes = Queue.create () in
  let todo = Stack.singleton t in
  while not (Stack.is_empty todo) do
    let node = Stack.pop_exn todo in
    Work.incr work;
    if not (Hashtbl.mem estimates node.id)
    then (
      Hashtbl.set
        estimates
        ~key:node.id
        ~data:
          (match raised node with
           | Some point when not (is_generic node) -> Int.max node.lower point
           | Some _ | None -> node.lower);
      Queue.enqueue nodes node;
      List.iter node.pred ~f:(fun edge -> Stack.push todo edge.lo);
      List.iter node.meets ~f:(fun meet ->
        if phys_equal meet.c node
        then (
          Stack.push todo meet.a;
          Stack.push todo meet.b)))
  done;
  while not (Queue.is_empty nodes) do
    let node = Queue.dequeue_exn nodes in
    let estimate = Hashtbl.find_exn estimates node.id in
    List.iter node.succ ~f:(fun edge ->
      Work.incr work;
      match Hashtbl.find estimates edge.hi.id with
      | None -> ()
      | Some current ->
        let from = Morphism.left edge.morphism estimate in
        if from > current
        then (
          Hashtbl.set estimates ~key:edge.hi.id ~data:from;
          Queue.enqueue nodes edge.hi));
    List.iter node.meets ~f:(fun meet ->
      match
        ( Hashtbl.find estimates meet.a.id
        , Hashtbl.find estimates meet.b.id
        , Hashtbl.find estimates meet.c.id )
      with
      | Some a, Some b, Some current when Int.min a b > current ->
        Hashtbl.set estimates ~key:meet.c.id ~data:(Int.min a b);
        Queue.enqueue nodes meet.c
      | _ -> ())
  done;
  Hashtbl.find_exn estimates t.id
;;

let axis t = t.axis

module Guarded = struct
  type node = t

  type nonrec kind = kind =
    | Edge of node * Morphism.t * node
    | Upper of node * int
    | Lower of node * int

  type t =
    { kind : kind
    ; guards : Layout.t list
    ; holds : bool
    }

  let among nodes =
    let ids = Int.Hash_set.of_list (List.map nodes ~f:(fun node -> node.id)) in
    let is_in node = Hash_set.mem ids node.id in
    let of_dormant (dormant : dormant) =
      let roots = Layout.roots dormant.guards in
      let holds = List.exists roots ~f:Layout.has_pointers in
      let guards =
        List.filter roots ~f:(fun layout ->
          Option.is_none layout.bound && Layout.is_unknown layout)
      in
      if holds || not (List.is_empty guards)
      then Some { kind = dormant.kind; guards; holds }
      else None
    in
    List.dedup_and_sort nodes ~compare:(fun a b -> Int.compare a.id b.id)
    |> List.concat_map ~f:(fun x ->
      let dormants =
        match x.state with
        | Generic { guarded; _ } -> guarded
        | Rank _ ->
          guarded_implied
            x
            ~is_kept:is_in
            ~is_outer:(fun _ -> false)
            ~internal:(fun node -> not (is_in node || is_generic node))
            ~above:[]
            ~below:[]
            ~above_of:(fun _ -> [])
      in
      List.filter_map dormants ~f:(fun (dormant : dormant) ->
        if List.for_all (kind_nodes dormant.kind) ~f:is_in
        then of_dormant dormant
        else None))
  ;;
end

let id t = t.id
let succ t = List.map t.succ ~f:(fun edge -> edge.morphism, edge.hi)
let pred t = List.map t.pred ~f:(fun edge -> edge.lo, edge.morphism)

let dormant t =
  List.filter_map t.dormant ~f:(fun dormant ->
    Option.some_if (not dormant.fired) (dormant.kind, dormant.guards))
;;

let reason_from_rank t ~rank:target_rank =
  let at_or_above node =
    match rank node with
    | Some r -> r >= target_rank
    | None -> true
  in
  let chains =
    List.filter_map t.pred ~f:(fun edge ->
      Option.some_if (at_or_above edge.lo) edge.reasons)
    @ List.filter_map t.succ ~f:(fun edge ->
      Option.some_if (at_or_above edge.hi) edge.reasons)
    @ List.filter_map t.meets ~f:(fun meet ->
      Option.some_if (not meet.resolved) meet.meet_reasons)
    |> List.filter ~f:(Fn.non List.is_empty)
  in
  Reason.most_specific chains |> Option.value ~default:[]
;;

let witnessed pairs =
  let subst = Int.Table.create ~size:(List.length pairs) () in
  List.iter pairs ~f:(fun (node, img) ->
    Hashtbl.set subst ~key:node.id ~data:img);
  let image node =
    Hashtbl.find subst node.id |> Option.value ~default:(`Node node)
  in
  let reaches u target_m v =
    let seen = Int.Table.create () in
    let rec go cur m =
      if phys_equal cur v && Morphism.le m target_m
      then true
      else (
        let code = Morphism.code m in
        let prev = Hashtbl.find_multi seen cur.id in
        if List.mem prev code ~equal:Int.equal
        then false
        else (
          Hashtbl.add_multi seen ~key:cur.id ~data:code;
          let nexts =
            match cur.state with
            | Generic { above; _ } ->
              List.map above ~f:(fun c -> c.implied_morphism, c.other)
            | Rank _ -> List.map cur.succ ~f:(fun e -> e.morphism, e.hi)
          in
          List.exists nexts ~f:(fun (edge_m, next) ->
            go next (Morphism.compose m edge_m))))
    in
    go u (Morphism.identity u.axis)
    ||
    match v.state with
    | Generic { below; _ } ->
      List.exists below ~f:(fun c ->
        phys_equal c.other u && Morphism.le c.implied_morphism target_m)
    | Rank _ ->
      List.exists v.pred ~f:(fun e ->
        phys_equal e.lo u && Morphism.le e.morphism target_m)
  in
  let holds lo m hi =
    match lo, hi with
    | `Point p, `Point q -> Morphism.left m p <= q
    | `Point p, `Node v -> Morphism.left m p <= v.lower
    | `Node u, `Point q -> u.upper <= Morphism.right m q
    | `Node u, `Node v ->
      (phys_equal u v && Morphism.is_inflationary m)
      || Morphism.left m u.upper <= v.lower
      || reaches u m v
  in
  List.for_all pairs ~f:(fun (node, img) ->
    match node.state with
    | Rank _ -> false
    | Generic { above; below; guarded; scheme_meets } ->
      List.is_empty guarded
      && List.is_empty scheme_meets
      && (match img with
          | `Node w -> node.lower <= w.lower && w.upper <= node.upper
          | `Point p -> node.lower <= p && p <= node.upper)
      && List.for_all above ~f:(fun c ->
        holds img c.implied_morphism (image c.other))
      && List.for_all below ~f:(fun c ->
        holds (image c.other) c.implied_morphism img))
;;

let is_open_outer node =
  match node.state with
  | Rank _ -> node.lower < node.upper
  | Generic _ -> false
;;

let has_outer_constraint node =
  match node.state with
  | Rank _ -> false
  | Generic { above; below; guarded; scheme_meets } ->
    List.exists above ~f:(fun { other; implied_morphism; _ } ->
      is_open_outer other
      && Morphism.left implied_morphism node.upper > other.lower)
    || List.exists below ~f:(fun { other; implied_morphism; _ } ->
      is_open_outer other
      && Morphism.left implied_morphism other.upper > node.lower)
    || List.exists guarded ~f:(fun { kind; _ } ->
      match kind with
      | Edge (lo, m, hi) ->
        (is_open_outer lo || is_open_outer hi)
        && Morphism.left m lo.upper > hi.lower
      | Upper _ | Lower _ -> false)
    || List.exists scheme_meets ~f:(fun { a; b; c; _ } ->
      is_open_outer a || is_open_outer b || is_open_outer c)
;;

let searches = ref 0

(* Each node [t] shares a constraint with, either way: by an edge, a meet, a
   dormant constraint, or as its scheme keeps them. *)
let iter_neighbours t ~f =
  let meets meets =
    List.iter meets ~f:(fun meet ->
      f meet.a;
      f meet.b;
      f meet.c)
  in
  let dormants dormants =
    List.iter dormants ~f:(fun dormant ->
      match dormant.kind with
      | Edge (lo, _, hi) ->
        f lo;
        f hi
      | Upper (n, _) | Lower (n, _) -> f n)
  in
  List.iter t.succ ~f:(fun edge -> f edge.hi);
  List.iter t.pred ~f:(fun edge -> f edge.lo);
  meets t.meets;
  dormants t.dormant;
  match t.state with
  | Rank _ -> ()
  | Generic { above; below; guarded; scheme_meets } ->
    List.iter above ~f:(fun implied -> f implied.other);
    List.iter below ~f:(fun implied -> f implied.other);
    dormants guarded;
    meets scheme_meets
;;

(* A node whose bounds are equal passes nothing on: constraining it either
   changes nothing or fails. *)
let connected ~targets candidates ~node =
  incr searches;
  let search = !searches in
  (* A candidate not yet reached is marked [-search]. *)
  let wanted = ref 0 in
  List.iter candidates ~f:(fun c ->
    let t = node c in
    if t.searched <> -search
    then (
      t.searched <- -search;
      incr wanted));
  let todo = ref targets in
  let push n = if n.searched <> search then todo := n :: !todo in
  while !wanted > 0 && not (List.is_empty !todo) do
    match !todo with
    | [] -> ()
    | t :: rest ->
      todo := rest;
      if t.searched <> search
      then (
        if t.searched = -search then decr wanted;
        t.searched <- search;
        if t.lower <> t.upper then iter_neighbours t ~f:push)
  done;
  List.filter candidates ~f:(fun c -> (node c).searched = search)
;;
