open! Import
module Written = Mode.Written_morphism

(* [lo <= w(hi)], as [w]'s left adjoint, [w(lo) <= hi] reads: raising [lo]
   raises [hi]. *)
module Relation = struct
  type t =
    { lo : Mode_node.t
    ; written : Written.t
    ; hi : Mode_node.t
    }

  let edge t =
    { Mode_model.Edge.lo = t.lo
    ; morphism = Written.morphism t.written
    ; hi = t.hi
    }
  ;;
end

module Printed = struct
  type t =
    | Lower of Mode_node.t * int
    | Upper of Mode_node.t * int
    | Plain of int * int (** On every axis. *)
    | Relation of Relation.t
    | Meet of int * int * int * Mode.Axis.Any.t list

  let item : t -> Mode_model.Item.t = function
    | Meet (a, b, c, axes) ->
      Meets
        (List.map axes ~f:(fun axis ->
           let node var = { Mode_node.var; axis } in
           node a, node b, node c))
    | Lower (n, p) -> Lower (n, p)
    | Upper (n, p) -> Upper (n, p)
    | Relation r -> Edges [ Relation.edge r ]
    | Plain (a, b) ->
      Edges
        (List.map Mode.Axis.Any.all ~f:(fun axis ->
           Relation.edge
             { lo = { var = a; axis }
             ; written = Plain axis
             ; hi = { var = b; axis }
             }))
  ;;
end

(* A constraint not added yet, printed [unless] its guards are pointer-free, or,
   if it [holds] (one has pointers), as is. *)
module Guarded = struct
  type kind =
    | Upper of Mode_node.t * int
    | Lower of Mode_node.t * int
    | Relation of Relation.t

  type t =
    { kind : kind
    ; guards : Mode.Layout.t list
    ; holds : bool
    }

  let compare_kind a b =
    match a, b with
    | Upper (n, p), Upper (n', p') | Lower (n, p), Lower (n', p') ->
      [%compare: Mode_node.t * int] (n, p) (n', p')
    | Relation r, Relation r' ->
      [%compare: Mode_node.t * int * Mode_node.t]
        (r.lo, Mode.Morphism.code (Written.morphism r.written), r.hi)
        (r'.lo, Mode.Morphism.code (Written.morphism r'.written), r'.hi)
    | Upper _, _ -> -1
    | _, Upper _ -> 1
    | Lower _, _ -> -1
    | _, Lower _ -> 1
  ;;

  let compare a b =
    let ids t = List.map t.guards ~f:Mode.Layout.id in
    match compare_kind a.kind b.kind with
    | 0 -> [%compare: int list * bool] (ids a, a.holds) (ids b, b.holds)
    | c -> c
  ;;
end

(* [internal] are the nodes, not of the variables counted, in meets with theirs
   (and so on): kept by their schemes, and named. *)
type t =
  { vars : Mode.Var.t Int.Table.t
  ; internal : Mode.Var.Node.t Mode_node.Table.t
  ; order : int Int.Table.t
  ; counts : int Int.Table.t
  ; results : Int.Hash_set.t
  ; on_arrows : Int.Hash_set.t
  ; access_read : Int.Hash_set.t
  ; rep : int Int.Table.t
  ; atoms : (Mode.Axis.Any.t * int) list Int.Table.t
  ; names : string Int.Table.t
  ; anonymous : Int.Hash_set.t
  ; mutable printed : Printed.t list
  ; mutable guarded : Guarded.t list
  }

let create () =
  { vars = Int.Table.create ()
  ; internal = Mode_node.Table.create ()
  ; order = Int.Table.create ()
  ; counts = Int.Table.create ()
  ; results = Int.Hash_set.create ()
  ; on_arrows = Int.Hash_set.create ()
  ; access_read = Int.Hash_set.create ()
  ; rep = Int.Table.create ()
  ; atoms = Int.Table.create ()
  ; names = Int.Table.create ()
  ; anonymous = Int.Hash_set.create ()
  ; printed = []
  ; guarded = []
  }
;;

let count t var ~(side : [ `Arg | `Res | `Res_at | `Mode_arg ]) ~reads_access =
  let id = Mode.Var.id var in
  Hashtbl.set t.vars ~key:id ~data:var;
  if reads_access then Hash_set.add t.access_read id;
  (match side with
   | `Arg -> Hash_set.add t.on_arrows id
   | `Res ->
     Hash_set.add t.on_arrows id;
     Hash_set.add t.results id
   | `Res_at -> Hash_set.add t.results id
   | `Mode_arg -> ());
  if not (Hashtbl.mem t.order id)
  then Hashtbl.set t.order ~key:id ~data:(Hashtbl.length t.order);
  Hashtbl.incr t.counts id
;;

let portable = Mode.Stage.index Portable

(* Whether [b] is at least [a] on the axis. *)
let at_least closure a b axis =
  let a = { Mode_node.var = a; axis } in
  let b = { Mode_node.var = b; axis } in
  List.for_all (Mode_closure.domain closure a) ~f:(fun p ->
    Mode_closure.raise closure a p b >= p)
;;

(* Whether [a <= b] on the axis: [b] is at least [a] at its lower bound too. *)
let holds closure a b axis =
  let lo = { Mode_node.var = a; axis } in
  let hi = { Mode_node.var = b; axis } in
  List.for_all
    (Mode_closure.lower closure lo :: Mode_closure.domain closure lo)
    ~f:(fun p -> Mode_closure.raise closure lo p hi >= p)
;;

(* Each written form, with its morphism and table. *)
let written_forms =
  List.map Written.all ~f:(fun written ->
    let m = Written.morphism written in
    ( written
    , m
    , Array.init
        (Mode.Axis.Any.size (Mode.Morphism.dst m))
        ~f:(Mode.Morphism.left m) ))
;;

(* The relation of a written form from [lo] to [hi] the closure has, the
   greatest (they are a chain), or [None] if it implies nothing more than the
   bounds do (or, from a node to itself, than that it is itself). *)
let strongest closure ~(lo : Mode_node.t) ~(hi : Mode_node.t) =
  let points =
    Array.of_list
      (Mode_closure.lower closure lo :: Mode_closure.domain closure lo)
  in
  let raised =
    Array.map points ~f:(fun p -> Mode_closure.raise closure lo p hi)
  in
  let valid =
    List.filter written_forms ~f:(fun (_, m, table) ->
      Mode.Axis.Any.equal (Mode.Morphism.dst m) lo.axis
      && Mode.Axis.Any.equal (Mode.Morphism.src m) hi.axis
      && Array.for_alli points ~f:(fun i p -> table.(p) <= raised.(i)))
  in
  let le (_, _, a) (_, _, b) =
    Array.for_all points ~f:(fun p -> a.(p) <= b.(p))
  in
  List.find valid ~f:(fun w -> List.for_all valid ~f:(fun w' -> le w' w))
  |> Option.filter ~f:(fun (_, m, _) ->
    List.exists (Mode_closure.domain closure lo) ~f:(fun p ->
      Mode.Morphism.left m p
      > if Mode_node.equal lo hi then p else Mode_closure.lower closure hi))
  |> Option.map ~f:(fun (written, _, _) -> { Relation.lo; written; hi })
;;

let is_plain (r : Relation.t) =
  match r.written with
  | Plain _ -> true
  | Meet _ | Release | Static_if_const | Const_if_static -> false
;;

let rep_id t id = Hashtbl.find t.rep id |> Option.value ~default:id

(* The constraints not added yet between the variables [ids], as the layouts
   guarding them aren't known, on their classes' representatives: those the
   closure doesn't imply already. *)
let guarded t closure ~ids ~solver_nodes ~is_node =
  let of_solver node =
    { Mode_node.var = rep_id t (Mode.Var.Node.var_id node)
    ; axis = Mode.Var.Node.axis node
    }
  in
  let written_of morphism =
    List.find_map written_forms ~f:(fun (written, m, _) ->
      Option.some_if
        (Mode.Morphism.le m morphism && Mode.Morphism.le morphism m)
        written)
  in
  let implied (lo : Mode_node.t) morphism hi =
    List.for_all (Mode_closure.domain closure lo) ~f:(fun p ->
      Mode_closure.raise closure lo p hi >= Mode.Morphism.left morphism p)
  in
  let printed node = Hash_set.mem is_node node in
  List.concat_map ids ~f:solver_nodes
  |> Mode.Var.Node.Guarded.among
  |> List.filter_map ~f:(fun { Mode.Var.Node.Guarded.kind; guards; holds } ->
    let kind : Guarded.kind option =
      match kind with
      | Upper (n, p) ->
        let n = of_solver n in
        Option.some_if
          (printed n && p < Mode_closure.upper closure n)
          (Guarded.Upper (n, p))
      | Lower (n, p) ->
        let n = of_solver n in
        Option.some_if
          (printed n && p > Mode_closure.lower closure n)
          (Guarded.Lower (n, p))
      | Edge (lo, morphism, hi) ->
        let lo = of_solver lo
        and hi = of_solver hi in
        if printed lo && printed hi && not (implied lo morphism hi)
        then
          Option.map (written_of morphism) ~f:(fun written ->
            Guarded.Relation { lo; written; hi })
        else None
    in
    Option.map kind ~f:(fun kind -> { Guarded.kind; guards; holds }))
  |> List.dedup_and_sort ~compare:Guarded.compare
;;

(* The meets [meets] over the nodes of the variables [counted] alone, as the
   closure has them, if their internal nodes can be eliminated. On a chain, meet
   distributes over join, so a node is at least the meet of its arguments just
   when it is at least that of each of their terms: the meets of counted nodes
   below them (a counted node its own). An internal node's terms are the counted
   nodes it is at least, and those of the meets at most it; a meet with an
   internal result holds of each counted node that is at least the result.
   Single nodes and terms with a node at most the result are implied already.
   Not eliminated if an internal node relates to another node other than as at
   most or at least it, or has an upper bound the counted ones don't imply (a
   disjunction), or if a term of more than two nodes remains. *)
let eliminate_internal closure ~is_internal ~counted meets =
  let module N = Mode_node in
  let internal (n : N.t) = is_internal n.var in
  let le (lo : N.t) (hi : N.t) =
    N.equal lo hi || holds closure lo.var hi.var lo.axis
  in
  let reaches lo hi =
    List.mem (Mode_closure.reached closure lo) hi ~equal:N.equal
  in
  let counted_nodes axis = List.map counted ~f:(fun var -> { N.var; axis }) in
  let internal_nodes =
    List.concat_map meets ~f:(fun (a, b, c) -> [ a; b; c ])
    |> List.filter ~f:internal
    |> List.dedup_and_sort ~compare:N.compare
  in
  (* [meet(term) <= meet(term')], so [term]'s constraint is implied by
     [term']'s. *)
  let implied_by term term' =
    List.for_all term' ~f:(fun y -> List.exists term ~f:(fun x -> le x y))
  in
  let prune terms =
    let terms = List.dedup_and_sort terms ~compare:[%compare: N.t list] in
    List.filteri terms ~f:(fun i term ->
      not
        (List.existsi terms ~f:(fun j term' ->
           i <> j
           && implied_by term term'
           && ((not (implied_by term' term)) || j < i))))
  in
  let only_by_le n =
    List.for_all
      (counted_nodes n.N.axis @ internal_nodes)
      ~f:(fun m ->
        ((not (reaches m n)) || le m n) && ((not (reaches n m)) || le n m))
  in
  let upper_implied (c : N.t) =
    Mode_closure.upper closure c = N.max c.axis
    || List.exists (counted_nodes c.axis) ~f:(fun hi ->
      le c hi && Mode_closure.upper closure hi <= Mode_closure.upper closure c)
  in
  let results = List.map meets ~f:(fun (_, _, c) -> c) in
  if not
       (List.for_all internal_nodes ~f:(fun n ->
          only_by_le n
          && ((not (List.exists results ~f:(le n))) || upper_implied n)))
  then None
  else (
    let terms = N.Table.create () in
    let terms_of n =
      if internal n then Hashtbl.find_multi terms n else [ [ n ] ]
    in
    List.iter internal_nodes ~f:(fun n ->
      Hashtbl.set
        terms
        ~key:n
        ~data:
          (List.filter (counted_nodes n.axis) ~f:(fun lo -> le lo n)
           |> List.map ~f:List.return));
    let products (a, b, _) =
      List.concat_map (terms_of a) ~f:(fun ta ->
        List.map (terms_of b) ~f:(fun tb ->
          List.dedup_and_sort (ta @ tb) ~compare:N.compare))
    in
    let rec settle_terms () =
      let changed = ref false in
      List.iter internal_nodes ~f:(fun n ->
        let current = Hashtbl.find_multi terms n in
        let next =
          prune
            (current
             @ List.concat_map meets ~f:(fun ((_, _, c) as meet) ->
               if internal c && le c n then products meet else []))
        in
        if not ([%equal: N.t list list] current next)
        then (
          changed := true;
          Hashtbl.set terms ~key:n ~data:next));
      if !changed then settle_terms ()
    in
    settle_terms ();
    List.concat_map meets ~f:(fun ((_, _, c) as meet) ->
      let highs =
        if internal c
        then List.filter (counted_nodes c.axis) ~f:(le c)
        else [ c ]
      in
      List.concat_map highs ~f:(fun hi ->
        List.filter_map (products meet) ~f:(fun term ->
          if List.exists term ~f:(fun x -> le x hi)
          then None
          else Some (term, hi))))
    |> List.map ~f:(fun (term, hi) ->
      match term with
      | [ a; b ] -> Some (a, b, hi)
      | _ -> None)
    |> Option.all
    |> Option.map ~f:(List.dedup_and_sort ~compare:[%compare: N.t * N.t * N.t]))
;;

(* The variables are grouped into classes equal on every axis they read, each
   printed as one. Every relation of the written forms the constraints imply
   between classes (as the greatest form per pair of nodes), or of every axis
   between two classes, and every bound is a candidate; [Mode_model.reduce]
   drops those the rest imply. A class related to nothing, named once (or fixed
   on every axis), prints as the atoms of its fixed axes.

   A mode argument reads only stage and provenance, so a variable only of mode
   arguments has a locality and access no position reads: their nodes are
   eliminated, the closure composing the relations through them, and neither
   bounded nor related on their own. Equal on stage and provenance to a variable
   whose locality and access are read, it is printed as that one. Plain
   relations still relate it as read back, so they are hidden nodes of the
   reduction, and they are kept only where the localities and accesses they
   relate through it are related. *)
let settle t =
  let of_solver node =
    { Mode_node.var = Mode.Var.Node.var_id node
    ; axis = Mode.Var.Node.axis node
    }
  in
  Hashtbl.clear t.internal;
  let meets = Hash_set.Poly.create () in
  let rec visit node =
    List.iter (Mode.Var.Node.meets node) ~f:(fun (a, b, c) ->
      let key = of_solver a, of_solver b, of_solver c in
      if not (Hash_set.mem meets key)
      then (
        Hash_set.add meets key;
        List.iter [ a; b; c ] ~f:(fun node ->
          let id = Mode.Var.Node.var_id node in
          if not
               (Hashtbl.mem t.vars id || Hashtbl.mem t.internal (of_solver node))
          then (
            Hashtbl.set t.internal ~key:(of_solver node) ~data:node;
            if not (Hashtbl.mem t.order id)
            then Hashtbl.set t.order ~key:id ~data:(Hashtbl.length t.order);
            visit node))))
  in
  Hashtbl.data t.vars
  |> List.sort ~compare:(fun a b ->
    Int.compare
      (Hashtbl.find_exn t.order (Mode.Var.id a))
      (Hashtbl.find_exn t.order (Mode.Var.id b)))
  |> List.iter ~f:(fun var ->
    List.iter Mode.Axis.Any.all ~f:(fun (T axis) ->
      visit (Mode.Var.node var axis)));
  let internal = Int.Hash_set.create () in
  Hashtbl.iter_keys t.internal ~f:(fun (n : Mode_node.t) ->
    Hash_set.add internal n.var);
  let solver_nodes id =
    match Hashtbl.find t.vars id with
    | Some var ->
      List.map Mode.Axis.Any.all ~f:(fun (T axis) -> Mode.Var.node var axis)
    | None ->
      List.filter_map Mode.Axis.Any.all ~f:(fun axis ->
        Hashtbl.find t.internal { var = id; axis })
  in
  let by_order ids =
    List.sort ids ~compare:(fun a b ->
      Int.compare (Hashtbl.find_exn t.order a) (Hashtbl.find_exn t.order b))
  in
  let all_ids = by_order (Hashtbl.keys t.vars @ Hash_set.to_list internal) in
  let closure =
    Mode_closure.create
      (List.concat_map all_ids ~f:solver_nodes)
      ~floors:
        (List.filter_map all_ids ~f:(fun id ->
           Option.some_if
             (Hash_set.mem t.results id)
             ({ Mode_node.var = id; axis = T Stage }, portable)))
  in
  let meets, internal =
    match
      eliminate_internal
        closure
        ~is_internal:(Hash_set.mem internal)
        ~counted:(Hashtbl.keys t.vars)
        (Hash_set.to_list meets)
    with
    | Some meets ->
      Hashtbl.clear t.internal;
      meets, Int.Hash_set.create ()
    | None -> Hash_set.to_list meets, internal
  in
  let ids =
    List.filter all_ids ~f:(fun id ->
      Hashtbl.mem t.vars id || Hash_set.mem internal id)
  in
  let hideable = [ Mode.Axis.Any.T Locality; T Access ] in
  let live var (Mode.Axis.Any.T axis as any) =
    if Hash_set.mem internal var
    then Hashtbl.mem t.internal { var; axis = any }
    else (
      match axis with
      | Locality -> Hash_set.mem t.on_arrows var
      | Access -> Hash_set.mem t.access_read var
      | Stage | Provenance -> true)
  in
  let axes var = List.filter Mode.Axis.Any.all ~f:(live var) in
  let hidden var =
    if Hash_set.mem internal var
    then []
    else List.filter hideable ~f:(Fn.non (live var))
  in
  (* Candidates to be equal share their bounds, so are found by them. *)
  let signature var =
    List.fold
      [ Mode.Axis.Any.T Stage; T Provenance ]
      ~init:0
      ~f:(fun acc axis ->
        let node = { Mode_node.var; axis } in
        (acc * 16)
        +
        if live var axis
        then
          (Mode_closure.lower closure node * 4)
          + Mode_closure.upper closure node
        else 0)
  in
  let equal a b =
    List.for_all (axes a) ~f:(fun axis ->
      live b axis
      &&
      let node var = { Mode_node.var; axis } in
      Mode_closure.lower closure (node a) = Mode_closure.lower closure (node b)
      && Mode_closure.upper closure (node a)
         = Mode_closure.upper closure (node b)
      && at_least closure a b axis
      && at_least closure b a axis)
  in
  Hashtbl.clear t.rep;
  let classes = Int.Table.create () in
  let reps = Queue.create () in
  let members = Int.Table.create () in
  (* A class's representative reads every axis a member does: the variables
     reading more axes are grouped first, and one joins only a class reading
     every axis it does. *)
  List.stable_sort ids ~compare:(fun a b ->
    Int.compare (List.length (hidden a)) (List.length (hidden b)))
  |> List.iter ~f:(fun id ->
    let key = signature id in
    let candidates = Hashtbl.find_multi classes key in
    let rep =
      match List.find candidates ~f:(equal id) with
      | Some rep -> rep
      | None ->
        Hashtbl.add_multi classes ~key ~data:id;
        Queue.enqueue reps id;
        id
    in
    Hashtbl.set t.rep ~key:id ~data:rep;
    Hashtbl.add_multi members ~key:rep ~data:id);
  let order id = Hashtbl.find_exn t.order id in
  let reps =
    Queue.to_list reps
    |> List.sort ~compare:(fun a b -> Int.compare (order a) (order b))
  in
  let members rep = Hashtbl.find_multi members rep in
  let nodes =
    List.concat_map reps ~f:(fun var ->
      List.map (axes var) ~f:(fun axis -> { Mode_node.var; axis }))
  in
  let is_node = Mode_node.Hash_set.of_list nodes in
  let base_lower ({ var; axis } : Mode_node.t) =
    match axis with
    | T Stage when List.exists (members var) ~f:(Hash_set.mem t.results) ->
      portable
    | T (Stage | Provenance | Locality | Access) -> 0
  in
  (* Every variable's [const] is [static]. *)
  let implicit =
    List.filter reps ~f:(fun var ->
      live var (T Provenance) && live var (T Stage))
    |> List.map ~f:(fun var ->
      { Mode_model.Edge.lo = { var; axis = T Provenance }
      ; morphism = Mode.Morphism.const_is_static
      ; hi = { var; axis = T Stage }
      })
  in
  let relations =
    List.concat_map nodes ~f:(fun lo ->
      List.filter_map (Mode_closure.reached closure lo) ~f:(fun hi ->
        if Hash_set.mem is_node hi then strongest closure ~lo ~hi else None))
  in
  (* A pair related on every axis both have prints as one relation. *)
  let plain_valid a b =
    List.for_all (axes a) ~f:(fun axis ->
      (not (live b axis)) || holds closure a b axis)
  in
  let plain_pairs =
    List.filter_map relations ~f:(fun r ->
      Option.some_if
        (is_plain r
         && r.lo.var <> r.hi.var
         && not
              (Hash_set.mem internal r.lo.var || Hash_set.mem internal r.hi.var)
        )
        (r.lo.var, r.hi.var))
    |> List.dedup_and_sort ~compare:(fun (a, b) (a', b') ->
      [%compare: int * int] (order a, order b) (order a', order b'))
    |> List.filter ~f:(fun (a, b) -> plain_valid a b)
  in
  (* Read back, a pair relates the axes no position reads too, and so on each
     such axis the variables at either end of a path of pairs through those not
     reading it: kept only where the closure has that. *)
  let kept = Queue.create () in
  let ends axis start ~step =
    let unread var = not (live var axis) in
    let seen = Int.Hash_set.create () in
    let rec go var =
      if not (Hash_set.mem seen var)
      then (
        Hash_set.add seen var;
        if unread var
        then Queue.iter kept ~f:(fun pair -> Option.iter (step pair var) ~f:go))
    in
    go start;
    Hash_set.filter seen ~f:(Fn.non unread) |> Hash_set.to_list
  in
  let plain_pairs =
    List.filter plain_pairs ~f:(fun (a, b) ->
      List.for_all hideable ~f:(fun axis ->
        (live a axis && live b axis)
        ||
        let lows =
          ends axis a ~step:(fun (lo, hi) var -> Option.some_if (hi = var) lo)
        in
        let highs =
          ends axis b ~step:(fun (lo, hi) var -> Option.some_if (lo = var) hi)
        in
        List.for_all lows ~f:(fun lo ->
          List.for_all highs ~f:(fun hi -> holds closure lo hi axis)))
      &&
      (Queue.enqueue kept (a, b);
       true))
  in
  let plain_set = Int.Table.create () in
  List.iter plain_pairs ~f:(fun (a, b) ->
    Hash_set.add
      (Hashtbl.find_or_add plain_set a ~default:Int.Hash_set.create)
      b);
  let in_plain (r : Relation.t) =
    is_plain r
    && Option.exists (Hashtbl.find plain_set r.lo.var) ~f:(fun set ->
      Hash_set.mem set r.hi.var)
  in
  let bounds =
    List.concat_map nodes ~f:(fun n ->
      let lower = Mode_closure.lower closure n
      and upper = Mode_closure.upper closure n in
      (if lower > base_lower n then [ Printed.Lower (n, lower) ] else [])
      @
      if upper < Mode_node.max n.axis then [ Printed.Upper (n, upper) ] else [])
  in
  let meets =
    meets
    |> List.map
         ~f:(fun ((a : Mode_node.t), (b : Mode_node.t), (c : Mode_node.t)) ->
           (rep_id t a.var, rep_id t b.var, rep_id t c.var), a.axis)
    |> List.sort_and_group ~compare:(fun (k, _) (k', _) ->
      [%compare: int * int * int] k k')
    |> List.map ~f:(fun group -> fst (List.hd_exn group), List.map group ~f:snd)
    |> List.map ~f:(fun ((a, b, c), axes) ->
      Printed.Meet
        ( a
        , b
        , c
        , List.dedup_and_sort
            axes
            ~compare:(Comparable.lift Int.compare ~f:Mode.Axis.Any.index) ))
  in
  (* Meets first, never dropped; then latest first, then pairs, then bounds. *)
  let printed =
    Mode_model.reduce
      closure
      ~nodes
      ~hidden:
        (List.concat_map reps ~f:(fun var ->
           List.map (hidden var) ~f:(fun axis -> { Mode_node.var; axis })))
      ~base_lower
      ~implicit
      (meets
       @ List.rev_map
           (List.filter relations ~f:(Fn.non in_plain))
           ~f:(fun r -> Printed.Relation r)
       @ List.rev_map plain_pairs ~f:(fun (a, b) -> Printed.Plain (a, b))
       @ bounds)
      ~item:Printed.item
  in
  t.guarded <- guarded t closure ~ids ~solver_nodes ~is_node;
  let related = Int.Hash_set.create () in
  List.iter t.guarded ~f:(fun { kind; _ } ->
    match kind with
    | Upper (n, _) | Lower (n, _) -> Hash_set.add related n.var
    | Relation { lo; hi; _ } ->
      Hash_set.add related lo.var;
      Hash_set.add related hi.var);
  let bounded = Mode_node.Hash_set.create () in
  List.iter printed ~f:(function
    | Meet (a, b, c, _) -> List.iter [ a; b; c ] ~f:(Hash_set.add related)
    | Relation r ->
      Hash_set.add related r.lo.var;
      Hash_set.add related r.hi.var
    | Plain (a, b) ->
      Hash_set.add related a;
      Hash_set.add related b
    | Lower (n, _) | Upper (n, _) -> Hash_set.add bounded n);
  (* Written atoms read back as a constant, the axes not written the default's,
     so a class is written as atoms only if related to nothing and fixed on
     every axis it has. *)
  Hashtbl.clear t.atoms;
  List.iter reps ~f:(fun rep ->
    let node axis = { Mode_node.var = rep; axis } in
    let fixed axis =
      Mode_closure.lower closure (node axis)
      = Mode_closure.upper closure (node axis)
    in
    if (not (Hash_set.mem related rep)) && List.for_all (axes rep) ~f:fixed
    then
      Hashtbl.set
        t.atoms
        ~key:rep
        ~data:
          (List.map (axes rep) ~f:(fun axis ->
             axis, Mode_closure.lower closure (node axis))));
  (* A class of one variable, written once, in no relation and with no bound
     printed, reads back as any fresh variable: it is written [_]. *)
  Hash_set.clear t.anonymous;
  let members = Int.Table.create () in
  Hashtbl.iteri t.counts ~f:(fun ~key:id ~data:count ->
    let rep = Hashtbl.find t.rep id |> Option.value ~default:id in
    Hashtbl.update members rep ~f:(fun previous ->
      count + Option.value previous ~default:0));
  List.iter reps ~f:(fun rep ->
    let generic =
      Hashtbl.find t.vars rep |> Option.exists ~f:Mode.Var.is_generic
    in
    if generic
       && (not (Hash_set.mem related rep))
       && (not (Hashtbl.mem t.atoms rep))
       && (not
             (List.exists (axes rep) ~f:(fun axis ->
                Hash_set.mem bounded { Mode_node.var = rep; axis })))
       && Option.equal Int.equal (Hashtbl.find members rep) (Some 1)
    then Hash_set.add t.anonymous rep);
  let rank = Int.Table.create () in
  List.iteri reps ~f:(fun i rep -> Hashtbl.set rank ~key:rep ~data:i);
  let rank = Hashtbl.find_exn rank in
  let key : Printed.t -> int * int * int * int = function
    | Lower (n, _) -> rank n.var, 0, 0, Mode.Axis.Any.index n.axis
    | Plain (a, b) -> rank a, 1, rank b, -1
    | Relation r ->
      rank r.lo.var, 1, rank r.hi.var, Mode.Axis.Any.index r.lo.axis
    | Upper (n, _) -> rank n.var, 2, 0, Mode.Axis.Any.index n.axis
    | Meet (a, b, c, _) -> rank c, 3, (rank a * List.length reps) + rank b, -1
  in
  t.printed
  <- List.filter printed ~f:(function
       | Lower (n, _) | Upper (n, _) -> not (Hashtbl.mem t.atoms n.var)
       | Relation _ | Plain _ | Meet _ -> true)
     |> List.stable_sort ~compare:(fun a b ->
       [%compare: int * int * int * int] (key a) (key b))
;;

let name t rep =
  if Hash_set.mem t.anonymous rep
  then "_"
  else
    Hashtbl.find_or_add t.names rep ~default:(fun () ->
      let weak =
        Hashtbl.find t.vars rep
        |> Option.exists ~f:(fun var -> not (Mode.Var.is_generic var))
      in
      sprintf "'%sm%d" (if weak then "_" else "") (Hashtbl.length t.names))
;;

let rep t var = rep_id t (Mode.Var.id var)

let side t var =
  let rep = rep t var in
  match Hashtbl.find t.atoms rep with
  | Some atoms -> `Atoms atoms
  | None -> `Name (name t rep)
;;

let constraints t ~layout_name =
  let on ({ var; axis } : Mode_node.t) =
    sprintf "%s(%s)" (Mode_node.axis_name axis) (name t var)
  in
  (* A class's bounds on one side print together. *)
  let rec group (printed : Printed.t list) =
    match printed with
    | [] -> []
    | Lower (n, p) :: rest ->
      let same, rest =
        List.split_while rest ~f:(function
          | Lower (n', _) -> n'.var = n.var
          | Upper _ | Plain _ | Relation _ | Meet _ -> false)
      in
      let atoms =
        Mode_node.atoms
          (List.map
             ((n, p)
              :: List.filter_map same ~f:(function
                | Lower (n, p) -> Some (n, p)
                | Upper _ | Plain _ | Relation _ | Meet _ -> None))
             ~f:(fun ((n : Mode_node.t), p) -> n.axis, p))
      in
      (String.concat ~sep:" " atoms ^ " <= " ^ name t n.var) :: group rest
    | Upper (n, p) :: rest ->
      let same, rest =
        List.split_while rest ~f:(function
          | Upper (n', _) -> n'.var = n.var
          | Lower _ | Plain _ | Relation _ | Meet _ -> false)
      in
      let atoms =
        Mode_node.atoms
          (List.map
             ((n, p)
              :: List.filter_map same ~f:(function
                | Upper (n, p) -> Some (n, p)
                | Lower _ | Plain _ | Relation _ | Meet _ -> None))
             ~f:(fun ((n : Mode_node.t), p) -> n.axis, p))
      in
      (name t n.var ^ " <= " ^ String.concat ~sep:" " atoms) :: group rest
    | Plain (lo, hi) :: rest -> (name t lo ^ " <= " ^ name t hi) :: group rest
    | Meet (a, b, c, axes) :: rest ->
      (if List.length axes = List.length Mode.Axis.Any.all
       then [ sprintf "meet(%s, %s) <= %s" (name t a) (name t b) (name t c) ]
       else
         List.map axes ~f:(fun axis ->
           let on var = on { var; axis } in
           sprintf "meet(%s, %s) <= %s" (on a) (on b) (on c)))
      @ group rest
    | Relation { lo; written; hi } :: rest ->
      (match written with
       | Plain _ -> on lo ^ " <= " ^ on hi
       | Meet axis ->
         sprintf
           "meet(%s, %s) <= %s"
           (on lo)
           (Mode_node.atom axis (Written.middle axis))
           (on hi)
       | Release -> sprintf "release(%s) <= %s" (on lo) (on hi)
       | Static_if_const -> sprintf "%s <= static_if_const(%s)" (on lo) (on hi)
       | Const_if_static -> sprintf "%s <= const_if_static(%s)" (on lo) (on hi))
      :: group rest
  in
  let guarded ({ kind; guards; holds } : Guarded.t) =
    let printed : Printed.t =
      match kind with
      | Upper (n, p) -> Upper (n, p)
      | Lower (n, p) -> Lower (n, p)
      | Relation r -> Relation r
    in
    let constraint_ = String.concat (group [ printed ]) in
    if holds
    then constraint_
    else
      sprintf
        "%s unless pointer_free(%s)"
        constraint_
        (String.concat ~sep:", " (List.map guards ~f:layout_name))
  in
  group t.printed @ List.map t.guarded ~f:guarded
;;
