open! Import

let work = Work.create "types.mode_model"

module Edge = struct
  type t =
    { lo : Mode_node.t
    ; morphism : Mode.Morphism.t
    ; hi : Mode_node.t
    }
end

module Item = struct
  type t =
    | Edges of Edge.t list
    | Lower of Mode_node.t * int
    | Upper of Mode_node.t * int
    | Meets of (Mode_node.t list * Mode_node.t) list
end

module Reduced = struct
  type 'a t =
    { items : 'a list
    ; lower : Mode_node.t -> int
    ; upper : Mode_node.t -> int
    }
end

(* The nodes by index, and each item's edges in adjacency lists, with whether
   the item is kept. A raise is propagated over [base] levels sparsely: a node's
   level is [over.(i)] if [stamp.(i) = generation], else [base.(i)]. *)
type t =
  { closure : Mode_closure.t
  ; nodes : Mode_node.t array
  ; observed : int (* The nodes before it; those after are hidden. *)
  ; is_input : bool array
  ; is_output : bool array
  ; polar : bool
  ; index : Mode_node.t -> int
  ; find : Mode_node.t -> int option
  ; real_lows : int array
  ; base_lower : int array
  ; kept : bool array (* By item; the implicit edges' item is the last. *)
  ; forward : (int * Mode.Morphism.t * int) list array
  ; backward : (int * Mode.Morphism.t * int) list array
  ; lower : (int * int) list array (* Bounds, as (item, point), by node. *)
  ; upper : (int * int) list array
  ; meets : (int * int list * int) list array
      (* By argument: (item, args, c) of [meet(args) <= c]. *)
  ; over : int array
  ; stamp : int array
  ; mutable generation : int
  ; queue : int Queue.t
  }

let create closure ~nodes ~hidden ~base_lower ~implicit ~polarity items =
  let observed = List.length nodes in
  let nodes = Array.of_list (nodes @ hidden) in
  let table = Mode_node.Table.create () in
  Array.iteri nodes ~f:(fun i n -> Hashtbl.set table ~key:n ~data:i);
  let index = Hashtbl.find_exn table in
  let size = Array.length nodes in
  let is_input =
    Array.init size ~f:(fun i ->
      i < observed
      &&
      match polarity with
      | None -> true
      | Some pol ->
        (match pol nodes.(i) with
         | Variance.Contravariant | Invariant -> true
         | Covariant | Bivariant -> false))
  in
  let is_output =
    Array.init size ~f:(fun i ->
      i < observed
      &&
      match polarity with
      | None -> true
      | Some pol ->
        (match pol nodes.(i) with
         | Variance.Covariant | Invariant -> true
         | Contravariant | Bivariant -> false))
  in
  let items = Array.of_list (items @ [ Item.Edges implicit ]) in
  let t =
    { closure
    ; nodes
    ; observed
    ; is_input
    ; is_output
    ; polar = Option.is_some polarity
    ; index
    ; find = Hashtbl.find table
    ; real_lows =
        Array.mapi nodes ~f:(fun i n ->
          if i < observed then Mode_closure.lower closure n else base_lower n)
    ; base_lower = Array.map nodes ~f:base_lower
    ; kept = Array.create ~len:(Array.length items) true
    ; forward = Array.create ~len:size []
    ; backward = Array.create ~len:size []
    ; lower = Array.create ~len:size []
    ; upper = Array.create ~len:size []
    ; meets = Array.create ~len:size []
    ; over = Array.create ~len:size 0
    ; stamp = Array.create ~len:size 0
    ; generation = 0
    ; queue = Queue.create ()
    }
  in
  Array.iteri items ~f:(fun item -> function
    | Edges edges ->
      List.iter edges ~f:(fun { Edge.lo; morphism; hi } ->
        let lo = index lo
        and hi = index hi in
        t.forward.(lo) <- (item, morphism, hi) :: t.forward.(lo);
        t.backward.(hi) <- (item, morphism, lo) :: t.backward.(hi))
    | Lower (n, p) -> t.lower.(index n) <- (item, p) :: t.lower.(index n)
    | Upper (n, p) -> t.upper.(index n) <- (item, p) :: t.upper.(index n)
    | Meets meets ->
      List.iter meets ~f:(fun (args, c) ->
        let args = List.map args ~f:index in
        let meet = item, args, index c in
        List.iter args ~f:(fun i -> t.meets.(i) <- meet :: t.meets.(i))));
  t, items
;;

let bound t bounds ~init ~f =
  List.fold bounds ~init ~f:(fun acc (item, p) ->
    if t.kept.(item) then f acc p else acc)
;;

let size t = Array.length t.nodes

let meet_level args ~level =
  List.fold args ~init:Int.max_value ~f:(fun acc a -> Int.min acc (level a))
;;

(* The least levels the kept items give, from [init], raised along the kept
   edges until nothing changes. *)
let fixpoint ?(meets = false) t ~init ~edges ~step ~better =
  let levels = Array.init (size t) ~f:init in
  let queue = Queue.of_list (List.init (size t) ~f:Fn.id) in
  while not (Queue.is_empty queue) do
    let from = Queue.dequeue_exn queue in
    Work.incr work;
    List.iter (edges from) ~f:(fun (item, m, other) ->
      Work.incr work;
      if t.kept.(item)
      then (
        let point = step m levels.(from) in
        if better point levels.(other)
        then (
          levels.(other) <- point;
          Queue.enqueue queue other)));
    if meets
    then
      List.iter t.meets.(from) ~f:(fun (item, args, c) ->
        let point = meet_level args ~level:(Array.get levels) in
        if t.kept.(item) && point > levels.(c)
        then (
          levels.(c) <- point;
          Queue.enqueue queue c))
  done;
  levels
;;

let lows t =
  fixpoint
    ~meets:true
    t
    ~init:(fun i -> bound t t.lower.(i) ~init:t.base_lower.(i) ~f:Int.max)
    ~edges:(fun i -> t.forward.(i))
    ~step:Mode.Morphism.left
    ~better:( > )
;;

let ups t =
  fixpoint
    t
    ~init:(fun i ->
      bound t t.upper.(i) ~init:(Mode_node.max t.nodes.(i).axis) ~f:Int.min)
    ~edges:(fun i -> t.backward.(i))
    ~step:Mode.Morphism.right
    ~better:( < )
;;

(* Raises [x] to [p] over [base], until [stop] holds; then [level] reads the
   levels raised, and [touched] the nodes raised, until the next raise. *)
let raise_ t base x p ~stop =
  t.generation <- t.generation + 1;
  let level i = if t.stamp.(i) = t.generation then t.over.(i) else base.(i) in
  let set i point =
    t.over.(i) <- point;
    t.stamp.(i) <- t.generation
  in
  let touched = ref [] in
  if p > level x
  then (
    set x p;
    touched := [ x ];
    Queue.clear t.queue;
    Queue.enqueue t.queue x;
    while (not (Queue.is_empty t.queue)) && not (stop level) do
      let lo = Queue.dequeue_exn t.queue in
      Work.incr work;
      List.iter t.forward.(lo) ~f:(fun (item, m, hi) ->
        if t.kept.(item)
        then (
          let point = Mode.Morphism.left m (level lo) in
          if point > level hi
          then (
            if t.stamp.(hi) <> t.generation then touched := hi :: !touched;
            set hi point;
            Queue.enqueue t.queue hi)));
      List.iter t.meets.(lo) ~f:(fun (item, args, c) ->
        let point = meet_level args ~level in
        if t.kept.(item) && point > level c
        then (
          if t.stamp.(c) <> t.generation then touched := c :: !touched;
          set c point;
          Queue.enqueue t.queue c))
    done);
  level, !touched
;;

let observed t i = i < t.observed
let real_lower t i = t.real_lows.(i)

(* A hidden node reads back with no bound but what the items give it. *)
let real_upper t i =
  if observed t i
  then Mode_closure.upper t.closure t.nodes.(i)
  else Mode_node.max t.nodes.(i).axis
;;

let domain t i =
  if observed t i
  then Mode_closure.domain t.closure t.nodes.(i)
  else
    List.range
      ~start:`exclusive
      (real_lower t i)
      ~stop:`inclusive
      (real_upper t i)
;;

let raises_preserved t lows =
  let ok = ref true in
  let i = ref 0 in
  while !ok && !i < t.observed do
    let idx = !i in
    if t.is_input.(idx)
    then (
      let x = t.nodes.(idx) in
      List.iter (domain t idx) ~f:(fun p ->
        if !ok
        then (
          let needed =
            List.filter_map
              (Mode_closure.raised_alist t.closure x p)
              ~f:(fun (y, point) ->
                match t.find y with
                | Some j when t.is_output.(j) && point > lows.(j) ->
                  Some (j, point)
                | _ -> None)
          in
          if not (List.is_empty needed)
          then (
            let level, _ = raise_ t lows idx p ~stop:(fun _ -> false) in
            if not (List.for_all needed ~f:(fun (j, point) -> level j >= point))
            then ok := false))));
    incr i
  done;
  !ok
;;

let implied t (item : Item.t) =
  match item with
  | Edges edges when t.polar ->
    let lows = lows t in
    Array.for_alli lows ~f:(fun i p ->
      (not t.is_output.(i)) || p = real_lower t i)
    && Array.for_alli (ups t) ~f:(fun i p ->
      (not t.is_input.(i)) || p = real_upper t i)
    && (List.for_all edges ~f:(fun { lo; morphism; hi } ->
          let lo = t.index lo
          and hi = t.index hi in
          List.for_all (domain t lo) ~f:(fun p ->
            let need = Mode.Morphism.left morphism p in
            let level, _ =
              raise_ t lows lo p ~stop:(fun level -> level hi >= need)
            in
            level hi >= need))
        || raises_preserved t lows)
  | Edges edges ->
    (* While the rest are exact, an edge raising nothing above [0] at its
       source's lower bound adds nothing to the observed lower bounds; hidden
       ones are known only by fixpoint, so with any hidden node each edge
       recomputes them all: quadratic in the items, but only for types with a
       variable only of mode arguments related through them. *)
    let lows =
      if t.observed < size t
         || List.exists edges ~f:(fun { lo; morphism; hi = _ } ->
           Mode.Morphism.left morphism (real_lower t (t.index lo)) > 0)
      then lows t
      else t.real_lows
    in
    List.for_all edges ~f:(fun { lo; morphism; hi } ->
      let lo = t.index lo
      and hi = t.index hi in
      List.for_all (domain t lo) ~f:(fun p ->
        let need = Mode.Morphism.left morphism p in
        let level, _ =
          raise_ t lows lo p ~stop:(fun level -> level hi >= need)
        in
        level hi >= need))
  | Lower _ ->
    Array.for_alli (lows t) ~f:(fun i p ->
      (not t.is_output.(i)) || p = real_lower t i)
  | Upper _ ->
    Array.for_alli (ups t) ~f:(fun i p ->
      (not t.is_input.(i)) || p = real_upper t i)
  | Meets _ -> false
;;

let check t =
  let fail what =
    raise_s
      [%message
        (if t.polar
         then "Mode_model: the printed constraints are not polar-equivalent"
         else "Mode_model: the printed constraints are not exact")
          (what : Sexp.t)]
  in
  let lows = lows t in
  let ups = ups t in
  Array.iteri t.nodes ~f:(fun i n ->
    if (t.is_output.(i) && lows.(i) <> real_lower t i)
       || (t.is_input.(i) && ups.(i) <> real_upper t i)
    then
      fail
        [%message
          "bounds"
            (n : Mode_node.t)
            (lows.(i) : int)
            (ups.(i) : int)
            (real_lower t i : int)
            (real_upper t i : int)]);
  (* The levels being the real ones, a raise needs comparing only where either
     raises. *)
  Array.iteri t.nodes ~f:(fun i x ->
    if t.is_input.(i)
    then
      List.iter (domain t i) ~f:(fun p ->
        let real = Int.Table.create () in
        List.iter
          (Mode_closure.raised_alist t.closure x p)
          ~f:(fun (y, point) ->
            Option.iter (t.find y) ~f:(fun j ->
              if t.is_output.(j) && point > lows.(j)
              then
                Hashtbl.update real j ~f:(fun current ->
                  Int.max point (Option.value current ~default:point))));
        let level, touched = raise_ t lows i p ~stop:(fun _ -> false) in
        List.iter
          (List.filter touched ~f:(fun j -> t.is_output.(j)) @ Hashtbl.keys real)
          ~f:(fun j ->
            let real = Hashtbl.find real j |> Option.value ~default:lows.(j) in
            if level j <> real
            then
              fail
                [%message
                  "raise"
                    (x : Mode_node.t)
                    (p : int)
                    ~y:(t.nodes.(j) : Mode_node.t)
                    ~level:(level j : int)
                    (real : int)])));
  lows, ups
;;

let reduce closure ~nodes ~hidden ~base_lower ~implicit ?polarity items ~item =
  let t, kinds =
    create
      closure
      ~nodes
      ~hidden
      ~base_lower
      ~implicit
      ~polarity
      (List.map items ~f:item)
  in
  List.iteri items ~f:(fun i _ ->
    t.kept.(i) <- false;
    if not (implied t kinds.(i)) then t.kept.(i) <- true);
  let lows, ups = check t in
  let lower node =
    match t.find node with
    | Some i -> lows.(i)
    | None -> Mode_closure.lower closure node
  and upper node =
    match t.find node with
    | Some i -> ups.(i)
    | None -> Mode_closure.upper closure node
  in
  { Reduced.items = List.filteri items ~f:(fun i _ -> t.kept.(i))
  ; lower
  ; upper
  }
;;
