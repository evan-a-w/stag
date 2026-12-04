open! Import

let max_steps = 100_000
let max_guard_vars = 16

module Lost = struct
  type t =
    | Lowered of Graph.t
    | Counterexample of
        { target : Graph.t
        ; required : int
        ; assignment : (Graph.t * int) list
        ; guards : (int * bool) list
        }
    | Budget_exceeded of { steps : int }

  let sexp_of_binding (node, point) =
    Sexp.List
      [ Atom (Graph.name node); Axis.Any.sexp_of_point (Graph.axis node) point ]
  ;;

  let sexp_of_t = function
    | Lowered node -> Sexp.List [ Atom "Lowered"; Atom (Graph.name node) ]
    | Counterexample { target; required; assignment; guards } ->
      let fields =
        [ Sexp.List [ Atom "target"; Atom (Graph.name target) ]
        ; List
            [ Atom "required"
            ; Axis.Any.sexp_of_point (Graph.axis target) required
            ]
        ; List (Atom "assignment" :: List.map assignment ~f:sexp_of_binding)
        ]
      in
      let fields =
        if List.is_empty guards
        then fields
        else
          fields
          @ [ List
                (Atom "guards"
                 :: List.map guards ~f:(fun (id, has_pointers) ->
                   Sexp.List
                     [ Atom (sprintf "l%d" id); Bool.sexp_of_t has_pointers ]))
            ]
      in
      List (Atom "Counterexample" :: fields)
    | Budget_exceeded { steps } ->
      List
        [ Atom "Budget_exceeded"; List [ Atom "steps"; Int.sexp_of_t steps ] ]
  ;;
end

module Edge_key = struct
  module T = struct
    type t = int * int * int [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Meet_key = struct
  module T = struct
    type t = int * int * int [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Dormant_key = struct
  module T = struct
    type kind =
      | Edge of int * int * int
      | Upper of int * int
      | Lower of int * int
    [@@deriving compare, hash, sexp_of]

    type t = kind * int list [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Snapshot = struct
  type t =
    { nodes : Graph.t list
    ; bounds : (int * int) Int.Table.t
    ; edges : (Graph.t * Morphism.t * Graph.t) list
    ; meets : (Graph.t * Graph.t * Graph.t) list
    ; dormant : (Graph.Guarded.kind * Graph.Layout.t list) list
    }
end

type t =
  { rank : int
  ; taken : Graph.t list
  ; sig_snapshot : Snapshot.t
  }

let is_point node = Graph.lower node = Graph.upper node

let kind_nodes = function
  | Graph.Guarded.Edge (lo, _, hi) -> [ lo; hi ]
  | Upper (node, _) | Lower (node, _) -> [ node ]
;;

let dormant_key kind guards : Dormant_key.t =
  let kind : Dormant_key.kind =
    match kind with
    | Graph.Guarded.Edge (lo, m, hi) ->
      Edge (Graph.id lo, Morphism.code m, Graph.id hi)
    | Upper (node, point) -> Upper (Graph.id node, point)
    | Lower (node, point) -> Lower (Graph.id node, point)
  in
  let guard_ids =
    List.map guards ~f:Graph.Layout.id
    |> List.dedup_and_sort ~compare:Int.compare
  in
  kind, guard_ids
;;

let collect_subgraph roots ~allow_node ~expand_node =
  let visited = Int.Table.create () in
  let bounds = Int.Table.create () in
  let seen_edges = Edge_key.Hash_set.create () in
  let seen_meets = Meet_key.Hash_set.create () in
  let seen_dormant = Dormant_key.Hash_set.create () in
  let edges = Queue.create () in
  let meets = Queue.create () in
  let dormant = Queue.create () in
  let todo = Stack.create () in
  let visit node =
    if (not (Graph.is_generic node)) && allow_node node
    then (
      let id = Graph.id node in
      if not (Hashtbl.mem visited id)
      then (
        Hashtbl.set visited ~key:id ~data:node;
        Hashtbl.set bounds ~key:id ~data:(Graph.lower node, Graph.upper node);
        if expand_node node then Stack.push todo node))
  in
  let add_edge lo m hi =
    let key = Graph.id lo, Morphism.code m, Graph.id hi in
    if Hash_set.strict_add seen_edges key |> Hash_set.Ok_or_duplicate.is_ok
    then Queue.enqueue edges (lo, m, hi)
  in
  let add_meet a b c =
    let id_a = Graph.id a
    and id_b = Graph.id b in
    let key = Int.min id_a id_b, Int.max id_a id_b, Graph.id c in
    if Hash_set.strict_add seen_meets key |> Hash_set.Ok_or_duplicate.is_ok
    then Queue.enqueue meets (a, b, c)
  in
  let add_dormant kind guards =
    let key = dormant_key kind guards in
    if Hash_set.strict_add seen_dormant key |> Hash_set.Ok_or_duplicate.is_ok
    then Queue.enqueue dormant (kind, guards)
  in
  List.iter roots ~f:visit;
  while not (Stack.is_empty todo) do
    let node = Stack.pop_exn todo in
    List.iter (Graph.succ node) ~f:(fun (m, hi) ->
      if (not (Graph.is_generic hi)) && allow_node hi
      then (
        visit hi;
        if not (is_point node || is_point hi) then add_edge node m hi));
    List.iter (Graph.pred node) ~f:(fun (lo, m) ->
      if (not (Graph.is_generic lo)) && allow_node lo
      then (
        visit lo;
        if not (is_point lo || is_point node) then add_edge lo m node));
    List.iter (Graph.meets node) ~f:(fun (a, b, c) ->
      if (not (Graph.is_generic a || Graph.is_generic b || Graph.is_generic c))
         && allow_node a
         && allow_node b
         && allow_node c
      then (
        visit a;
        visit b;
        visit c;
        add_meet a b c));
    List.iter (Graph.dormant node) ~f:(fun (kind, guards) ->
      let nodes = kind_nodes kind in
      if List.for_all nodes ~f:(fun n ->
           (not (Graph.is_generic n)) && allow_node n)
      then (
        List.iter nodes ~f:visit;
        add_dormant kind guards))
  done;
  let nodes =
    Hashtbl.data visited
    |> List.sort ~compare:(fun a b -> Int.compare (Graph.id a) (Graph.id b))
  in
  { Snapshot.nodes
  ; bounds
  ; edges = Queue.to_list edges
  ; meets = Queue.to_list meets
  ; dormant = Queue.to_list dormant
  }
;;

let take nodes ~rank =
  let taken =
    List.filter nodes ~f:(fun node ->
      (not (Graph.is_generic node)) && not (is_point node))
    |> List.dedup_and_sort ~compare:(fun a b ->
      Int.compare (Graph.id a) (Graph.id b))
  in
  let sig_snapshot =
    collect_subgraph
      taken
      ~allow_node:(fun _ -> true)
      ~expand_node:(fun node -> not (is_point node))
  in
  { rank; taken; sig_snapshot }
;;

module Layout_eval = struct
  let unknown_leaves layouts =
    let seen = Int.Hash_set.create () in
    let leaves = Queue.create () in
    let rec visit layout =
      let id = Graph.Layout.id layout in
      if Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
      then (
        match Graph.Layout.state layout with
        | `Pointer_free | `Has_pointers -> ()
        | `Unknown ->
          let below = Graph.Layout.below layout in
          let conjunct = Graph.Layout.conjunct_of layout in
          (match conjunct, below with
           | None, [] -> Queue.enqueue leaves id
           | Some (a, b), _ ->
             visit a;
             visit b;
             List.iter below ~f:visit
           | None, _ -> List.iter below ~f:visit))
    in
    List.iter layouts ~f:visit;
    Queue.to_list leaves |> List.dedup_and_sort ~compare:Int.compare
  ;;

  let eval ~assign layout =
    let memo = Int.Table.create () in
    let visiting = Int.Hash_set.create () in
    let rec go layout =
      match Graph.Layout.state layout with
      | `Pointer_free -> false
      | `Has_pointers -> true
      | `Unknown ->
        let id = Graph.Layout.id layout in
        (match Hashtbl.find memo id with
         | Some result -> result
         | None ->
           if Hash_set.mem visiting id
           then false
           else (
             Hash_set.add visiting id;
             let result =
               let below = Graph.Layout.below layout in
               match Graph.Layout.conjunct_of layout with
               | Some (a, b) -> (go a && go b) || List.exists below ~f:go
               | None ->
                 if List.is_empty below
                 then assign id
                 else List.exists below ~f:go
             in
             Hash_set.remove visiting id;
             Hashtbl.set memo ~key:id ~data:result;
             result))
    in
    go layout
  ;;

  let active ~assign guards = List.exists guards ~f:(eval ~assign)
end

module Base_system = struct
  type t =
    { nodes : Graph.t array
    ; index : int Int.Table.t
    ; lo0 : int array
    ; hi0 : int array
    ; succ : (Morphism.t * int) list array
    ; pred : (int * Morphism.t) list array
    ; meets_by_arg : (int * int * int) list array
    }

  let propagate_from t lo hi start_nodes =
    let n = Array.length t.nodes in
    let in_queue = Array.create ~len:n false in
    let q = Queue.create () in
    let enqueue i =
      if not in_queue.(i)
      then (
        in_queue.(i) <- true;
        Queue.enqueue q i)
    in
    let ok = ref true in
    List.iter start_nodes ~f:(fun i ->
      if lo.(i) > hi.(i) then ok := false else enqueue i);
    while !ok && not (Queue.is_empty q) do
      let u = Queue.dequeue_exn q in
      in_queue.(u) <- false;
      let val_u = lo.(u) in
      List.iter t.succ.(u) ~f:(fun (m, v) ->
        if !ok
        then (
          let p = Morphism.left m val_u in
          if p > lo.(v)
          then
            if p > hi.(v)
            then ok := false
            else (
              lo.(v) <- p;
              enqueue v)));
      if !ok
      then
        List.iter t.meets_by_arg.(u) ~f:(fun (a, b, c) ->
          if !ok
          then (
            let p = Int.min lo.(a) lo.(b) in
            if p > lo.(c)
            then
              if p > hi.(c)
              then ok := false
              else (
                lo.(c) <- p;
                enqueue c)))
    done;
    !ok
  ;;

  let propagate_upper_down t lo hi start =
    let n = Array.length t.nodes in
    let in_queue = Array.create ~len:n false in
    let q = Queue.create () in
    let enqueue i =
      if not in_queue.(i)
      then (
        in_queue.(i) <- true;
        Queue.enqueue q i)
    in
    let ok = ref (lo.(start) <= hi.(start)) in
    if !ok then enqueue start;
    while !ok && not (Queue.is_empty q) do
      let v = Queue.dequeue_exn q in
      in_queue.(v) <- false;
      let val_v = hi.(v) in
      List.iter t.pred.(v) ~f:(fun (u, m) ->
        if !ok
        then (
          let p = Morphism.right m val_v in
          if p < hi.(u)
          then
            if lo.(u) > p
            then ok := false
            else (
              hi.(u) <- p;
              enqueue u)))
    done;
    !ok
  ;;

  let create
    ~(sig_snapshot : Snapshot.t)
    ~(outer_snapshot : Snapshot.t)
    ~below_rank
    ~assign
    =
    let node_table = Int.Table.create () in
    List.iter sig_snapshot.nodes ~f:(fun node ->
      Hashtbl.set node_table ~key:(Graph.id node) ~data:node);
    List.iter outer_snapshot.nodes ~f:(fun node ->
      Hashtbl.set node_table ~key:(Graph.id node) ~data:node);
    let nodes =
      Hashtbl.data node_table
      |> List.sort ~compare:(fun a b -> Int.compare (Graph.id a) (Graph.id b))
      |> Array.of_list
    in
    let n = Array.length nodes in
    let index = Int.Table.create ~size:n () in
    Array.iteri nodes ~f:(fun i node ->
      Hashtbl.set index ~key:(Graph.id node) ~data:i);
    let idx node = Hashtbl.find_exn index (Graph.id node) in
    (* Outer nodes always use their current bounds, which are permanent global
       facts (including any constraints from guards that fire later). *)
    let lo0 =
      Array.map nodes ~f:(fun node ->
        if below_rank node
        then Graph.lower node
        else (
          match Hashtbl.find sig_snapshot.bounds (Graph.id node) with
          | Some (lo, _) -> lo
          | None -> Graph.lower node))
    in
    let hi0 =
      Array.map nodes ~f:(fun node ->
        if below_rank node
        then Graph.upper node
        else (
          match Hashtbl.find sig_snapshot.bounds (Graph.id node) with
          | Some (_, hi) -> hi
          | None -> Graph.upper node))
    in
    let succ = Array.create ~len:n [] in
    let pred = Array.create ~len:n [] in
    let meets_by_arg = Array.create ~len:n [] in
    let seen_edges = Edge_key.Hash_set.create () in
    let seen_meets = Meet_key.Hash_set.create () in
    let add_edge lo m hi =
      let u = idx lo
      and v = idx hi in
      let key = u, Morphism.code m, v in
      if Hash_set.strict_add seen_edges key |> Hash_set.Ok_or_duplicate.is_ok
      then (
        succ.(u) <- (m, v) :: succ.(u);
        pred.(v) <- (u, m) :: pred.(v))
    in
    let add_meet a b c =
      let ia = idx a
      and ib = idx b
      and ic = idx c in
      let key = Int.min ia ib, Int.max ia ib, ic in
      if Hash_set.strict_add seen_meets key |> Hash_set.Ok_or_duplicate.is_ok
      then (
        meets_by_arg.(ia) <- (ia, ib, ic) :: meets_by_arg.(ia);
        if ib <> ia then meets_by_arg.(ib) <- (ia, ib, ic) :: meets_by_arg.(ib))
    in
    let add_snapshot (s : Snapshot.t) =
      List.iter s.edges ~f:(fun (lo, m, hi) -> add_edge lo m hi);
      List.iter s.meets ~f:(fun (a, b, c) -> add_meet a b c);
      List.iter s.dormant ~f:(fun (kind, guards) ->
        if Layout_eval.active ~assign guards
        then (
          match kind with
          | Graph.Guarded.Edge (lo, m, hi) -> add_edge lo m hi
          | Upper (node, point) ->
            let i = idx node in
            hi0.(i) <- Int.min hi0.(i) point
          | Lower (node, point) ->
            let i = idx node in
            lo0.(i) <- Int.max lo0.(i) point))
    in
    add_snapshot sig_snapshot;
    add_snapshot outer_snapshot;
    let t = { nodes; index; lo0; hi0; succ; pred; meets_by_arg } in
    let all = List.init n ~f:Fn.id in
    if propagate_from t lo0 hi0 all then Some t else None
  ;;
end

module Impl_system = struct
  type t =
    { nodes : Graph.t array
    ; index : int Int.Table.t
    ; max_point : int array
    ; lo : int array
    ; hi : int array
    ; pred_edges : (int * Morphism.t) list array
    ; pred_meets : (int * int) list array
    }

  let create ~(impl_snapshot : Snapshot.t) ~assign =
    let nodes = Array.of_list impl_snapshot.nodes in
    let n = Array.length nodes in
    let index = Int.Table.create ~size:n () in
    Array.iteri nodes ~f:(fun i node ->
      Hashtbl.set index ~key:(Graph.id node) ~data:i);
    let idx node = Hashtbl.find_exn index (Graph.id node) in
    let max_point =
      Array.map nodes ~f:(fun node -> Axis.Any.size (Graph.axis node) - 1)
    in
    let lo = Array.map nodes ~f:Graph.lower in
    let hi = Array.map nodes ~f:Graph.upper in
    let pred_edges = Array.create ~len:n [] in
    let pred_meets = Array.create ~len:n [] in
    let seen_edges = Edge_key.Hash_set.create () in
    let seen_meets = Meet_key.Hash_set.create () in
    let add_edge u_node m v_node =
      let u = idx u_node
      and v = idx v_node in
      let key = u, Morphism.code m, v in
      if Hash_set.strict_add seen_edges key |> Hash_set.Ok_or_duplicate.is_ok
      then pred_edges.(v) <- (u, m) :: pred_edges.(v)
    in
    List.iter impl_snapshot.edges ~f:(fun (lo_n, m, hi_n) ->
      add_edge lo_n m hi_n);
    List.iter impl_snapshot.meets ~f:(fun (a, b, c) ->
      let ia = idx a
      and ib = idx b
      and ic = idx c in
      let key = Int.min ia ib, Int.max ia ib, ic in
      if Hash_set.strict_add seen_meets key |> Hash_set.Ok_or_duplicate.is_ok
      then pred_meets.(ic) <- (ia, ib) :: pred_meets.(ic));
    List.iter impl_snapshot.dormant ~f:(fun (kind, guards) ->
      if Layout_eval.active ~assign guards
      then (
        match kind with
        | Graph.Guarded.Edge (lo_n, m, hi_n) -> add_edge lo_n m hi_n
        | Upper (node, point) ->
          let i = idx node in
          hi.(i) <- Int.min hi.(i) point
        | Lower (node, point) ->
          let i = idx node in
          lo.(i) <- Int.max lo.(i) point));
    { nodes; index; max_point; lo; hi; pred_edges; pred_meets }
  ;;
end

exception Budget_exceeded_exn

let check_for_assignment
  ~(base : Base_system.t)
  ~(impl : Impl_system.t)
  ~universal_base_indices
  ~universal_of_impl
  ~guards_report
  =
  let n_impl = Array.length impl.nodes in
  (* Backward search stops at universal nodes, so a target's backward cone can
     only reach a meet if that meet is at the target itself or at a
     non-universal predecessor reachable via non-universal nodes. *)
  let cone_has_meet =
    let succ_all = Array.create ~len:n_impl [] in
    Array.iteri impl.pred_edges ~f:(fun v edges ->
      List.iter edges ~f:(fun (u, _) -> succ_all.(u) <- v :: succ_all.(u)));
    Array.iteri impl.pred_meets ~f:(fun c meets ->
      List.iter meets ~f:(fun (a, b) ->
        succ_all.(a) <- c :: succ_all.(a);
        if b <> a then succ_all.(b) <- c :: succ_all.(b)));
    let has = Array.create ~len:n_impl false in
    let q = Queue.create () in
    Array.iteri impl.pred_meets ~f:(fun v meets ->
      if not (List.is_empty meets)
      then (
        has.(v) <- true;
        if Option.is_none universal_of_impl.(v) then Queue.enqueue q v));
    while not (Queue.is_empty q) do
      let u = Queue.dequeue_exn q in
      List.iter succ_all.(u) ~f:(fun w ->
        if not has.(w)
        then (
          has.(w) <- true;
          if Option.is_none universal_of_impl.(w) then Queue.enqueue q w))
    done;
    has
  in
  let extract_assignment base_lo =
    List.map universal_base_indices ~f:(fun bi -> base.nodes.(bi), base_lo.(bi))
  in
  let counterexample target required base_lo =
    Error
      (Lost.Counterexample
         { target
         ; required
         ; assignment = extract_assignment base_lo
         ; guards = guards_report
         })
  in
  (* Fast check: direct bound tightening on universal (taken or outer) nodes. *)
  let check_direct_bounds () =
    let rec loop ii =
      if ii >= n_impl
      then Ok ()
      else (
        match universal_of_impl.(ii) with
        | None -> loop (ii + 1)
        | Some bi ->
          let node = impl.nodes.(ii) in
          if impl.hi.(ii) < base.hi0.(bi)
          then (
            let req = impl.hi.(ii) + 1 in
            let lo = Array.copy base.lo0 in
            lo.(bi) <- Int.max lo.(bi) req;
            if Base_system.propagate_from base lo base.hi0 [ bi ]
            then counterexample node req lo
            else loop (ii + 1))
          else if impl.lo.(ii) > base.lo0.(bi)
          then (
            let req = impl.lo.(ii) in
            let lo = Array.copy base.lo0 in
            let hi = Array.copy base.hi0 in
            hi.(bi) <- Int.min hi.(bi) (req - 1);
            if Base_system.propagate_upper_down base lo hi bi
               && Base_system.propagate_from base lo hi [ bi ]
            then counterexample node req lo
            else loop (ii + 1))
          else loop (ii + 1))
    in
    loop 0
  in
  (* Meet-free fast path: BFS over (node, threshold) pairs in O(|V| + |E|). *)
  let search_meet_free ~target_ii ~target_p ~lo0 ~hi0 =
    if impl.lo.(target_ii) >= target_p
    then Some lo0
    else (
      let steps = ref 0 in
      let tick () =
        incr steps;
        if !steps > max_steps then raise Budget_exceeded_exn
      in
      let visited = Array.create ~len:n_impl 0 in
      let q = Queue.create () in
      let enqueue u q' =
        let bit = 1 lsl q' in
        if visited.(u) land bit = 0
        then (
          visited.(u) <- visited.(u) lor bit;
          Queue.enqueue q (u, q'))
      in
      List.iter impl.pred_edges.(target_ii) ~f:(fun (u, m) ->
        let q' = Morphism.right m (target_p - 1) + 1 in
        if q' <= impl.max_point.(u) then enqueue u q');
      let found = ref None in
      while Option.is_none !found && not (Queue.is_empty q) do
        tick ();
        let v, q_val = Queue.dequeue_exn q in
        if impl.lo.(v) >= q_val
        then found := Some lo0
        else (
          match universal_of_impl.(v) with
          | Some bi ->
            if q_val <= lo0.(bi)
            then found := Some lo0
            else if q_val <= hi0.(bi)
            then (
              let lo = Array.copy lo0 in
              lo.(bi) <- q_val;
              if Base_system.propagate_from base lo hi0 [ bi ]
              then found := Some lo)
          | None ->
            List.iter impl.pred_edges.(v) ~f:(fun (u, m) ->
              let q' = Morphism.right m (q_val - 1) + 1 in
              if q' <= impl.max_point.(u) then enqueue u q'))
      done;
      !found)
  in
  (* General backward AND-OR search when the target's backward cone contains a
     meet. Each search gets its own [max_steps] budget. *)
  let search_with_meets ~target_ii ~target_p ~lo0 ~hi0 =
    let steps = ref 0 in
    let tick () =
      incr steps;
      if !steps > max_steps then raise Budget_exceeded_exn
    in
    let shadowed ancestors v q =
      List.exists ancestors ~f:(fun (av, aq) -> av = v && aq <= q)
    in
    let rec solve ~goals ~base_lo =
      tick ();
      match goals with
      | [] -> Some base_lo
      | (v, q, ancestors) :: rest ->
        if q <= 0 || impl.lo.(v) >= q
        then solve ~goals:rest ~base_lo
        else (
          match universal_of_impl.(v) with
          | Some bi ->
            if q <= base_lo.(bi)
            then solve ~goals:rest ~base_lo
            else if q > hi0.(bi)
            then None
            else (
              let lo' = Array.copy base_lo in
              lo'.(bi) <- q;
              if Base_system.propagate_from base lo' hi0 [ bi ]
              then solve ~goals:rest ~base_lo:lo'
              else None)
          | None -> expand ~ancestors v q rest base_lo)
    and expand ~ancestors v q rest base_lo =
      let ancestors' = (v, q) :: ancestors in
      let from_edges =
        List.find_map impl.pred_edges.(v) ~f:(fun (u, m) ->
          let q' = Morphism.right m (q - 1) + 1 in
          if q' <= impl.max_point.(u) && not (shadowed ancestors' u q')
          then solve ~goals:((u, q', ancestors') :: rest) ~base_lo
          else None)
      in
      match from_edges with
      | Some _ as hit -> hit
      | None ->
        List.find_map impl.pred_meets.(v) ~f:(fun (a, b) ->
          if (not (shadowed ancestors' a q)) && not (shadowed ancestors' b q)
          then
            solve
              ~goals:((a, q, ancestors') :: (b, q, ancestors') :: rest)
              ~base_lo
          else None)
    in
    if impl.lo.(target_ii) >= target_p
    then Some lo0
    else expand ~ancestors:[] target_ii target_p [] lo0
  in
  let search ~target_ii ~target_p ~lo0 ~hi0 =
    if cone_has_meet.(target_ii)
    then search_with_meets ~target_ii ~target_p ~lo0 ~hi0
    else search_meet_free ~target_ii ~target_p ~lo0 ~hi0
  in
  let%bind.Result () = check_direct_bounds () in
  let rec check_targets ii =
    if ii >= n_impl
    then Ok ()
    else (
      let node = impl.nodes.(ii) in
      match universal_of_impl.(ii) with
      | Some bi ->
        let max_p = Int.min (base.hi0.(bi) + 1) impl.max_point.(ii) in
        let rec check_p p =
          if p > max_p
          then check_targets (ii + 1)
          else (
            let lo0 = Array.copy base.lo0 in
            let hi0 = Array.copy base.hi0 in
            hi0.(bi) <- Int.min hi0.(bi) (p - 1);
            if Base_system.propagate_upper_down base lo0 hi0 bi
               && Base_system.propagate_from base lo0 hi0 [ bi ]
            then (
              match search ~target_ii:ii ~target_p:p ~lo0 ~hi0 with
              | Some witness_lo -> counterexample node p witness_lo
              | None -> check_p (p + 1))
            else check_p (p + 1))
        in
        check_p (base.lo0.(bi) + 1)
      | None ->
        let u = impl.hi.(ii) in
        if u < impl.max_point.(ii)
        then (
          let p = u + 1 in
          match
            search ~target_ii:ii ~target_p:p ~lo0:base.lo0 ~hi0:base.hi0
          with
          | Some witness_lo -> counterexample node p witness_lo
          | None -> check_targets (ii + 1))
        else check_targets (ii + 1))
  in
  check_targets 0
;;

let check { rank; taken; sig_snapshot } =
  if List.is_empty taken
  then Ok ()
  else (
    let below_rank node =
      match Graph.rank node with
      | Some r -> r < rank
      | None -> false
    in
    match List.find taken ~f:below_rank with
    | Some lowered -> Error (Lost.Lowered lowered)
    | None ->
      let taken_ids = Int.Hash_set.of_list (List.map taken ~f:Graph.id) in
      let is_taken node = Hash_set.mem taken_ids (Graph.id node) in
      let impl_snapshot =
        collect_subgraph
          (taken @ sig_snapshot.nodes)
          ~allow_node:(fun _ -> true)
          ~expand_node:(fun node -> is_taken node || not (is_point node))
      in
      let outer_roots =
        List.filter impl_snapshot.nodes ~f:(fun node ->
          (not (is_taken node)) && (not (is_point node)) && below_rank node)
      in
      let outer_snapshot =
        if List.is_empty outer_roots
        then
          { Snapshot.nodes = []
          ; bounds = Int.Table.create ()
          ; edges = []
          ; meets = []
          ; dormant = []
          }
        else
          collect_subgraph
            outer_roots
            ~allow_node:below_rank
            ~expand_node:(fun node -> not (is_point node))
      in
      let all_guards_of (s : Snapshot.t) = List.concat_map s.dormant ~f:snd in
      let branch_guards =
        Layout_eval.unknown_leaves
          (all_guards_of sig_snapshot @ all_guards_of outer_snapshot)
      in
      let impl_only_guards =
        let branch_set = Int.Hash_set.of_list branch_guards in
        Layout_eval.unknown_leaves (all_guards_of impl_snapshot)
        |> List.filter ~f:(fun id -> not (Hash_set.mem branch_set id))
      in
      if List.length branch_guards > max_guard_vars
      then Error (Lost.Budget_exceeded { steps = 0 })
      else (
        let branch_arr = Array.of_list branch_guards in
        let n_branch = Array.length branch_arr in
        let total = 1 lsl n_branch in
        try
          let rec loop mask =
            if mask >= total
            then Ok ()
            else (
              let assign_table = Int.Table.create () in
              Array.iteri branch_arr ~f:(fun bit id ->
                Hashtbl.set
                  assign_table
                  ~key:id
                  ~data:((mask lsr bit) land 1 = 1));
              (* Monotonicity: guards appearing only in [impl] are worst-case
                 when [true]. *)
              List.iter impl_only_guards ~f:(fun id ->
                Hashtbl.set assign_table ~key:id ~data:true);
              let assign id =
                Hashtbl.find assign_table id |> Option.value ~default:true
              in
              let guards_report =
                Hashtbl.to_alist assign_table
                |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
              in
              match
                Base_system.create
                  ~sig_snapshot
                  ~outer_snapshot
                  ~below_rank
                  ~assign
              with
              | None -> loop (mask + 1)
              | Some base ->
                let impl = Impl_system.create ~impl_snapshot ~assign in
                let universal_ids = Int.Hash_set.create () in
                List.iter taken ~f:(fun n ->
                  Hash_set.add universal_ids (Graph.id n));
                List.iter outer_roots ~f:(fun n ->
                  Hash_set.add universal_ids (Graph.id n));
                let universal_of_impl =
                  Array.map impl.nodes ~f:(fun node ->
                    let id = Graph.id node in
                    if Hash_set.mem universal_ids id
                    then Hashtbl.find base.index id
                    else None)
                in
                let universal_base_indices =
                  Array.filter_mapi base.nodes ~f:(fun bi node ->
                    Option.some_if
                      (Hash_set.mem universal_ids (Graph.id node))
                      bi)
                  |> Array.to_list
                in
                let%bind.Result () =
                  check_for_assignment
                    ~base
                    ~impl
                    ~universal_base_indices
                    ~universal_of_impl
                    ~guards_report
                in
                loop (mask + 1))
          in
          loop 0
        with
        | Budget_exceeded_exn ->
          Error (Lost.Budget_exceeded { steps = max_steps })))
;;

let outer_reasons { rank; _ } (lost : Lost.t) =
  let below_rank node =
    match Graph.rank node with
    | Some r -> r < rank
    | None -> false
  in
  let outer_nodes =
    match lost with
    | Lowered node -> [ node ]
    | Counterexample { target; assignment; _ } ->
      List.filter (target :: List.map assignment ~f:fst) ~f:below_rank
    | Budget_exceeded _ -> []
  in
  List.filter_map outer_nodes ~f:(fun node ->
    match Graph.reason_from_rank node ~rank with
    | [] -> None
    | reasons -> Some reasons)
  |> Reason.most_specific
;;
