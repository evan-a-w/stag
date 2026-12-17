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
    | Meet of int list * int * Mode.Axis.Any.t list
    (** [meet(args) <= result] on each axis given. *)

  let item : t -> Mode_model.Item.t = function
    | Meet (args, c, axes) ->
      Meets
        (List.map axes ~f:(fun axis ->
           let node var = { Mode_node.var; axis } in
           List.map args ~f:node, node c))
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

  let vars = function
    | Lower (n, _) | Upper (n, _) -> [ n.var ]
    | Plain (a, b) -> [ a; b ]
    | Relation { lo; hi; _ } -> [ lo.var; hi.var ]
    | Meet (args, c, _) -> c :: args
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

module Partial = struct
  type t =
    { captured : Arrow_modes.Side.t list
    ; curry : Arrow_modes.Side.t option
    }
end

module Polar = struct
  type t =
    { merged : int Int.Table.t (** Classes written as another, by it. *)
    ; inline : int Mode_inline.t Int.Table.t
    ; fixed : Int.Hash_set.t (** Written without a mode, as the default. *)
    ; anonymous : Int.Hash_set.t
    }

  let none () =
    { merged = Int.Table.create ()
    ; inline = Int.Table.create ()
    ; fixed = Int.Hash_set.create ()
    ; anonymous = Int.Hash_set.create ()
    }
  ;;

  let written_out t rep =
    Hashtbl.mem t.merged rep
    || Hashtbl.mem t.inline rep
    || Hash_set.mem t.fixed rep
    || Hash_set.mem t.anonymous rep
  ;;
end

module Inline_var_bounds = struct
  type item =
    | At_most_atoms of (Mode.Axis.Any.t * int) list
    | At_least_atoms of (Mode.Axis.Any.t * int) list
    | At_least_var of int
    | At_least_axis of Mode.Axis.Any.t * int list

  type t =
    { anonymous : bool
    ; items : item list
    }

  let has_locality_or_access items =
    let is_loc_or_acc : Mode.Axis.Any.t -> bool = function
      | T (Locality | Access | Ownership) -> true
      | T (Stage | Provenance) -> false
    in
    List.exists items ~f:(function
      | At_most_atoms points | At_least_atoms points ->
        List.exists points ~f:(fun (axis, _) -> is_loc_or_acc axis)
      | At_least_axis (axis, _) -> is_loc_or_acc axis
      | At_least_var _ -> false)
  ;;
end

(* [internal] are the nodes, not of the variables counted, in meets with theirs
   (and so on): kept by their schemes, and named where [Mode_meets.eliminate]
   can't eliminate them. *)
type t =
  { vars : Mode.Var.t Int.Table.t
  ; internal : Mode.Var.Node.t Mode_node.Table.t
  ; order : int Int.Table.t
  ; mutable seq : int
  ; first_count_seq : int Int.Table.t
  ; first_bindable_seq : int Int.Table.t
  ; bindable_arrow_side : Int.Hash_set.t
  ; bindable_mode_arg : Int.Hash_set.t
  ; counts : int Int.Table.t
  ; results : Int.Hash_set.t
  ; on_arrows : Int.Hash_set.t
  ; access_read : Int.Hash_set.t
  ; curry_ceilings : Mode.Var.Node.t Int.Table.t
  ; callback_curries : (Mode.Var.t * Mode.Var.t * int) Queue.t
  ; curried_callbacks : int Int.Table.t
  ; curried_callback_res : Int.Hash_set.t
  ; partials : Partial.t Int.Table.t
  ; elided : Int.Hash_set.t
  ; rep : int Int.Table.t
  ; atoms : (Mode.Axis.Any.t * int) list Int.Table.t
  ; names : string Int.Table.t
  ; anonymous : Int.Hash_set.t
  ; var_bounds : Inline_var_bounds.t Int.Table.t
  ; emitted_bounds : Int.Hash_set.t
  ; polarities : Variance.t Int.Table.t
  ; mutable polar_forms : Polar.t
  ; name_all : bool
  ; inline_modes : bool
  ; polar : bool
  ; mutable weak : bool
  ; mutable printed : Printed.t list
  ; mutable guarded : Guarded.t list
  }

let create ?(name_all = false) ?(inline = false) ?(polar = false) () =
  { vars = Int.Table.create ()
  ; internal = Mode_node.Table.create ()
  ; order = Int.Table.create ()
  ; seq = 0
  ; first_count_seq = Int.Table.create ()
  ; first_bindable_seq = Int.Table.create ()
  ; bindable_arrow_side = Int.Hash_set.create ()
  ; bindable_mode_arg = Int.Hash_set.create ()
  ; counts = Int.Table.create ()
  ; results = Int.Hash_set.create ()
  ; on_arrows = Int.Hash_set.create ()
  ; access_read = Int.Hash_set.create ()
  ; curry_ceilings = Int.Table.create ()
  ; callback_curries = Queue.create ()
  ; curried_callbacks = Int.Table.create ()
  ; curried_callback_res = Int.Hash_set.create ()
  ; partials = Int.Table.create ()
  ; elided = Int.Hash_set.create ()
  ; rep = Int.Table.create ()
  ; atoms = Int.Table.create ()
  ; names = Int.Table.create ()
  ; anonymous = Int.Hash_set.create ()
  ; var_bounds = Int.Table.create ()
  ; emitted_bounds = Int.Hash_set.create ()
  ; polarities = Int.Table.create ()
  ; polar_forms = Polar.none ()
  ; name_all
  ; inline_modes = inline
  ; polar
  ; weak = false
  ; printed = []
  ; guarded = []
  }
;;

let count
  t
  var
  ~(side : [ `Arg | `Res | `Res_at | `Mode_arg ])
  ~reads_access
  ~polarity
  ~bindable
  =
  let id = Mode.Var.id var in
  let seq = t.seq in
  t.seq <- seq + 1;
  Hashtbl.set t.vars ~key:id ~data:var;
  Hashtbl.update t.polarities id ~f:(fun before ->
    Variance.join (Option.value before ~default:Variance.Bivariant) polarity);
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
  if not (Hashtbl.mem t.first_count_seq id)
  then Hashtbl.set t.first_count_seq ~key:id ~data:seq;
  if bindable
  then (
    if not (Hashtbl.mem t.first_bindable_seq id)
    then Hashtbl.set t.first_bindable_seq ~key:id ~data:seq;
    match side with
    | `Arg | `Res -> Hash_set.add t.bindable_arrow_side id
    | `Mode_arg -> Hash_set.add t.bindable_mode_arg id
    | `Res_at -> ());
  Hashtbl.incr t.counts id
;;

let portable = Mode.Stage.index Portable
let regional = Mode.Locality.index Regional
let local = Mode.Locality.index Local

let bound_curry t var =
  if Mode.Locality.compare (Mode.Var.lower var).locality Regional <= 0
  then
    Hashtbl.set
      t.curry_ceilings
      ~key:(Mode.Var.id var)
      ~data:(Mode.Var.node var Locality)
;;

let callback_curry t ~res ~curry =
  let seq = t.seq in
  t.seq <- seq + 1;
  Queue.enqueue t.callback_curries (res, curry, seq)
;;

let is_curried_callback t ~res ~curry =
  match Hashtbl.find t.curried_callbacks (Mode.Var.id curry) with
  | Some res_id -> Int.equal res_id (Mode.Var.id res)
  | None -> false
;;

let partial t var ~captured ~curry =
  Hashtbl.set
    t.partials
    ~key:(Mode.Var.id var)
    ~data:{ Partial.captured; curry }
;;

let elided t var = Hash_set.mem t.elided (Mode.Var.id var)

(* The nodes a [partial]'s node [c] holds on its axis, with the morphism raising
   one raises [c] by; held points raise nothing. *)
let held_nodes (partial : Partial.t) (T axis as any : Mode.Axis.Any.t) =
  match Curried_capture.morphism any with
  | None -> []
  | Some m ->
    List.filter_map partial.captured ~f:(fun side ->
      match Arrow_modes.Side.on_axis side axis with
      | Point _ -> None
      | Var var -> Some ({ Mode_node.var = Mode.Var.id var; axis = any }, m))
;;

(* Whether [id], a [partial], is on its own exactly the partial application
   holding its [captured] in [closure]: written once, in no meet or constraint
   not added yet, as [Curried_capture.bounds] gives on each axis, with its
   [curry] as an unwritten one's, and raising no other node. What raises it is
   left to [raised_only_by_held]. *)
let is_partial_alone
  t
  closure
  ~in_meets
  ~guarded
  ~bounded_curries
  id
  (partial : Partial.t)
  =
  let counted (side : Arrow_modes.Side.t) =
    match Arrow_modes.Side.var side with
    | None -> true
    | Some var -> Hashtbl.mem t.vars (Mode.Var.id var)
  in
  Option.equal Int.equal (Hashtbl.find t.counts id) (Some 1)
  && (not (Hash_set.mem in_meets id))
  && (not (Hash_set.mem guarded id))
  && List.for_all partial.captured ~f:counted
  && List.for_all Mode.Axis.Any.all ~f:(fun (T axis as any) ->
    let module C = (val Mode.Axis.chain axis) in
    let c = { Mode_node.var = id; axis = any } in
    let held ~var =
      List.map partial.captured ~f:(fun side ->
        match Arrow_modes.Side.on_axis side axis with
        | Point (point, _) -> Some (C.index point)
        | Var held -> var { Mode_node.var = Mode.Var.id held; axis = any })
    in
    let lower, _ =
      Curried_capture.bounds
        any
        ~held:(held ~var:(fun node -> Some (Mode_closure.lower closure node)))
    in
    let known =
      held ~var:(fun node ->
        let lower = Mode_closure.lower closure node in
        Option.some_if (lower = Mode_closure.upper closure node) lower)
    in
    let _, upper = Curried_capture.bounds any ~held:known in
    Mode_closure.lower closure c = lower
    && Mode_closure.upper closure c = upper
    && (match axis with
        | Locality ->
          Option.for_all partial.curry ~f:(fun curry ->
            let expected = Curried_capture.unwritten_curry ~held:known in
            Curried_capture.curry_reads_back curry ~expected
            &&
            match curry with
            | Var var ->
              (not (Hash_set.mem bounded_curries (Mode.Var.id var)))
              || Mode.Locality.compare expected Regional <= 0
            | Fixed _ | Var_at _ -> true)
        | Stage | Provenance | Access | Ownership -> true)
    && List.for_all
         (Mode_closure.reached closure c)
         ~f:(fun (n : Mode_node.t) -> n.var = id))
;;

(* Of [candidates], the partials raised by raising any node of [nodes] just as
   by what they hold, no more and no less: raising [lo] to [p] raises [c] to the
   join of its lower bound and what the nodes it holds are raised to, through
   their morphisms. Only the nodes a raise reaches are visited. *)
let raised_only_by_held closure ~nodes candidates =
  let holders = Mode_node.Table.create () in
  let partial_nodes = Mode_node.Hash_set.create () in
  List.iter candidates ~f:(fun (id, partial) ->
    List.iter Mode.Axis.Any.all ~f:(fun axis ->
      let c = { Mode_node.var = id; axis } in
      Hash_set.add partial_nodes c;
      List.iter (held_nodes partial axis) ~f:(fun (h, m) ->
        Hashtbl.add_multi holders ~key:h ~data:(c, m))));
  let failed = Int.Hash_set.create () in
  List.iter nodes ~f:(fun (lo : Mode_node.t) ->
    List.iter (Mode_closure.domain closure lo) ~f:(fun p ->
      let expected = Mode_node.Table.create () in
      let raised = Mode_closure.raised_alist closure lo p in
      List.iter raised ~f:(fun (n, _) ->
        let point = Mode_closure.raise closure lo p n in
        if Hash_set.mem partial_nodes n
        then Hashtbl.update expected n ~f:(Option.value ~default:Int.min_value);
        List.iter (Hashtbl.find_multi holders n) ~f:(fun (c, m) ->
          let by = Mode.Morphism.left m point in
          Hashtbl.update expected c ~f:(function
            | None -> by
            | Some e -> Int.max e by)));
      Hashtbl.iteri expected ~f:(fun ~key:(c : Mode_node.t) ~data:by ->
        if not (Mode_node.equal c lo)
        then (
          let lower = Mode_closure.lower closure c in
          if Mode_closure.raise closure lo p c <> Int.max lower by
          then Hash_set.add failed c.var))));
  List.filter_map candidates ~f:(fun (id, _) ->
    Option.some_if (not (Hash_set.mem failed id)) id)
;;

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

(* What the printed constraints say of a class: bounds, and relations on one
   axis of the forms [Mode_inline] writes; any other ([Meet]s, the [static] and
   [const] ones between axes) makes it [unwritable]. *)
module Polar_info = struct
  module Edge = struct
    type t =
      | Every_axis (** A [Printed.Plain]. *)
      | On of Mode.Axis.Any.t * Written.t
  end

  type t =
    { lowers : (Mode.Axis.Any.t * int) list
    ; uppers : (Mode.Axis.Any.t * int) list
    ; incoming : (int * Edge.t) list
    ; outgoing : (int * Edge.t) list
    ; unwritable : bool
    }

  let empty =
    { lowers = []
    ; uppers = []
    ; incoming = []
    ; outgoing = []
    ; unwritable = false
    }
  ;;

  let of_printed (printed : Printed.t list) =
    let infos = Int.Table.create () in
    let update var ~f =
      Hashtbl.update infos var ~f:(fun info ->
        f (Option.value info ~default:empty))
    in
    let edge lo hi edge =
      update lo ~f:(fun info ->
        { info with outgoing = (hi, edge) :: info.outgoing });
      update hi ~f:(fun info ->
        { info with incoming = (lo, edge) :: info.incoming })
    in
    let unwritable var =
      update var ~f:(fun info -> { info with unwritable = true })
    in
    List.iter printed ~f:(function
      | Lower (n, p) ->
        update n.var ~f:(fun info ->
          { info with lowers = (n.axis, p) :: info.lowers })
      | Upper (n, p) ->
        update n.var ~f:(fun info ->
          { info with uppers = (n.axis, p) :: info.uppers })
      | Plain (lo, hi) -> edge lo hi Every_axis
      | Relation { lo; written = (Plain _ | Meet _ | Release) as written; hi }
        when Mode.Axis.Any.equal lo.axis hi.axis ->
        edge lo.var hi.var (On (lo.axis, written))
      | Relation { lo; hi; _ } ->
        unwritable lo.var;
        unwritable hi.var
      | Meet (args, c, _) -> List.iter (c :: args) ~f:unwritable);
    infos
  ;;

  let on axis points =
    List.filter_map points ~f:(fun (axis', p) ->
      Option.some_if (Mode.Axis.Any.equal axis axis') p)
  ;;

  let lower t axis = List.fold (on axis t.lowers) ~init:0 ~f:Int.max

  let upper t axis =
    List.fold (on axis t.uppers) ~init:(Mode.Axis.Any.size axis - 1) ~f:Int.min
  ;;

  (* On [axis], by the point of the other end of [edges]: the least they raise a
     node to from [Lower], or the greatest they let it be from [Upper]. [None]
     if none relates the axis. *)
  let table edges axis ~(direction : Mode_inline.Direction.t) =
    let adjoint, combine =
      match direction with
      | Lower -> Mode.Morphism.left, Int.max
      | Upper -> Mode.Morphism.right, Int.min
    in
    let size = Mode.Axis.Any.size axis in
    List.filter_map edges ~f:(fun (_, (edge : Edge.t)) ->
      match edge with
      | Every_axis -> Some (Array.init size ~f:Fn.id)
      | On (axis', written) when Mode.Axis.Any.equal axis axis' ->
        Some (Array.init size ~f:(adjoint (Written.morphism written)))
      | On _ -> None)
    |> List.reduce ~f:(Array.map2_exn ~f:combine)
  ;;
end

let default_point (Mode.Axis.Any.T axis) =
  let module C = (val Mode.Axis.chain axis) in
  C.index (Mode.Const.get Arrow_modes.default_const axis)
;;

(* The classes of [reps] [settle] writes with no name of their own. Only a class
   whose occurrences are all covariant ([Lower]: read back bounded from below
   alone) or all contravariant ([Upper]), as [Type.side_variances] gives the
   sides read back, and generic, in no constraint but those [printed] (not
   [excluded]), and in those only bounded on its side, is:

   - Bounded only by points, or by them and a single class [base] through
     [Mode_inline]'s functions on each axis, written inline as that, which reads
     back as a fresh variable with just those constraints, so the same scheme
     when written once ([(<= global)], [exclave('m0)]). Where it doesn't read an
     axis, a [base] relates it too as read back, so only as [base] itself, and
     only if [printed] relates it so too ([Printed.Plain]).
   - With [polar] (of a [val] matched by submoding, not by equivalence), written
     as what is as general under submoding: inline when written more than once
     too (each occurrence's fresh variable can be the others' least or greatest
     solution); without a mode ([fixed]) if bounded from below by the default
     alone; as its [base] when bounded by it alone on every axis, unless that
     would raise [base] to a result's floor. Contravariant classes bounding one
     covariant class alike stay apart: as one (their join), a curry holding the
     first would be at least the others too (docs/plans.md). *)
let polar_forms
  t
  ~(printed : Printed.t list)
  ~reps
  ~members
  ~live
  ~hidden
  ~base_lower
  ~lower
  ~excluded
  ~captured_by_elided
  =
  let polar = Polar.none () in
  let infos = Polar_info.of_printed printed in
  let info rep =
    Hashtbl.find infos rep |> Option.value ~default:Polar_info.empty
  in
  let rank = Int.Table.create () in
  List.iteri reps ~f:(fun i rep -> Hashtbl.set rank ~key:rep ~data:i);
  let count rep =
    List.sum (module Int) (members rep) ~f:(fun id ->
      Hashtbl.find t.counts id |> Option.value ~default:0)
  in
  let single rep =
    match members rep with
    | [ _ ] -> count rep = 1
    | _ -> false
  in
  let generic rep =
    List.for_all (members rep) ~f:(fun id ->
      Hashtbl.find t.vars id |> Option.exists ~f:Mode.Var.is_generic)
  in
  let named rep =
    (not (Hashtbl.mem t.atoms rep))
    && (not (Hash_set.mem t.anonymous rep))
    && generic rep
  in
  let direction rep : Mode_inline.Direction.t option =
    if excluded rep || (info rep).unwritable || not (named rep)
    then None
    else (
      match
        List.fold (members rep) ~init:Variance.Bivariant ~f:(fun acc id ->
          Variance.join
            acc
            (Hashtbl.find t.polarities id |> Option.value ~default:Invariant))
      with
      | Covariant -> Some Lower
      | Contravariant -> Some Upper
      | Bivariant | Invariant -> None)
  in
  let has wanted rep =
    [%equal: Mode_inline.Direction.t option] (direction rep) (Some wanted)
  in
  let edges rep (direction : Mode_inline.Direction.t) =
    match direction with
    | Lower -> (info rep).incoming
    | Upper -> (info rep).outgoing
  in
  let one_sided rep (direction : Mode_inline.Direction.t) =
    let info = info rep in
    match direction with
    | Lower -> List.is_empty info.uppers && List.is_empty info.outgoing
    | Upper -> List.is_empty info.lowers && List.is_empty info.incoming
  in
  let axes rep = List.filter Mode.Axis.Any.all ~f:(live rep) in
  let floor rep axis = base_lower { Mode_node.var = rep; axis } in
  let bound rep (direction : Mode_inline.Direction.t) axis =
    match direction with
    | Lower -> Int.max (floor rep axis) (Polar_info.lower (info rep) axis)
    | Upper -> Polar_info.upper (info rep) axis
  in
  let sources rep direction =
    List.map (edges rep direction) ~f:fst
    |> List.dedup_and_sort
         ~compare:(Comparable.lift Int.compare ~f:(Hashtbl.find_exn rank))
  in
  let bases = Int.Hash_set.create () in
  let merged_upper_bases = Int.Hash_set.create () in
  let into rep = Hashtbl.find polar.merged rep |> Option.value ~default:rep in
  let may_split v = single v || (t.polar && not (captured_by_elided v)) in
  let decide v (direction : Mode_inline.Direction.t) =
    let combine =
      match direction with
      | Lower -> Int.max
      | Upper -> Int.min
    in
    match
      List.map (sources v direction) ~f:into
      |> List.dedup_and_sort ~compare:Int.compare
    with
    | [ base ]
      when may_split v
           && base <> v
           && named base
           && not (Polar.written_out polar base) ->
      let edges = edges v direction in
      let relates_unread =
        List.is_empty (hidden v)
        || List.exists edges ~f:(fun (_, (edge : Polar_info.Edge.t)) ->
          match edge with
          | Every_axis -> true
          | On _ -> false)
      in
      let targets =
        List.map (axes v) ~f:(fun axis ->
          let size = Mode.Axis.Any.size axis in
          let c = bound v direction axis in
          ( axis
          , match Polar_info.table edges axis ~direction with
            | Some table -> Array.map table ~f:(combine c)
            | None -> Array.create ~len:size c ))
      in
      let fit ~floor =
        Mode_inline.fit ~base:(Some base) ~direction ~floor targets
        |> Option.filter ~f:(fun (form : _ Mode_inline.t) ->
          not
            (form.exclave
             && List.mem
                  (hidden v)
                  (Mode.Axis.Any.T Locality)
                  ~equal:Mode.Axis.Any.equal))
      in
      (match fit ~floor:(floor v) with
       | Some form when Mode_inline.is_base form ->
         let can_merge =
           match direction with
           | Lower ->
             not
               (List.exists (axes v) ~f:(fun axis ->
                  floor v axis > lower { Mode_node.var = base; axis }))
           | Upper ->
             (not (captured_by_elided v))
             && not (Hash_set.mem merged_upper_bases base)
         in
         if t.polar && relates_unread && can_merge
         then (
           Hashtbl.set polar.merged ~key:v ~data:base;
           Hash_set.add bases base;
           if [%equal: Mode_inline.Direction.t] direction Upper
           then Hash_set.add merged_upper_bases base)
         else (
           match fit ~floor:(fun _ -> 0) with
           | Some form when (not (Mode_inline.is_base form)) && relates_unread
             ->
             Hashtbl.set polar.inline ~key:v ~data:form;
             Hash_set.add bases base
           | Some _ | None -> ())
       | Some form when relates_unread ->
         Hashtbl.set polar.inline ~key:v ~data:form;
         Hash_set.add bases base
       | Some _ | None -> ())
    | [] ->
      let bounds =
        List.map (axes v) ~f:(fun axis -> axis, bound v direction axis)
      in
      let unbounded =
        List.for_all bounds ~f:(fun (axis, b) ->
          match direction with
          | Lower -> b = floor v axis
          | Upper -> b = Mode.Axis.Any.size axis - 1)
      in
      if unbounded
      then (
        if t.polar && (not t.name_all) && may_split v
        then Hash_set.add polar.anonymous v)
      else if t.polar
              && [%equal: Mode_inline.Direction.t] direction Lower
              && List.for_all bounds ~f:(fun (axis, b) ->
                b = default_point axis)
      then Hash_set.add polar.fixed v
      else if may_split v
      then
        Option.iter
          (Mode_inline.fit
             ~base:None
             ~direction
             ~floor:(floor v)
             (List.map bounds ~f:(fun (axis, b) ->
                axis, Array.create ~len:(Mode.Axis.Any.size axis) b)))
          ~f:(fun form -> Hashtbl.set polar.inline ~key:v ~data:form)
    | _ :: _ :: _ | [ _ ] -> ()
  in
  if t.inline_modes
  then
    List.iter
      (List.filter reps ~f:(has Lower) @ List.filter reps ~f:(has Upper))
      ~f:(fun v ->
        let direction = Option.value_exn (direction v) in
        if (not (Polar.written_out polar v))
           && (not (Hash_set.mem bases v))
           && one_sided v direction
        then decide v direction);
  polar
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
  let meets = ref Mode_meets.Meet.Set.empty in
  (* A meet's arguments may be above the variables, and its result below them,
     through other nodes. *)
  let (_ : Mode.Var.Node.t list) =
    Mode.Var.Node.above
      (Hashtbl.data t.vars
       |> List.sort ~compare:(fun a b ->
         Int.compare
           (Hashtbl.find_exn t.order (Mode.Var.id a))
           (Hashtbl.find_exn t.order (Mode.Var.id b)))
       |> List.concat_map ~f:(fun var ->
         List.map Mode.Axis.Any.all ~f:(fun (T axis) -> Mode.Var.node var axis))
      )
      ~more:(fun node ->
        List.concat_map (Mode.Var.Node.meets node) ~f:(fun (a, b, c) ->
          let key =
            { Mode_meets.Meet.args = [ of_solver a; of_solver b ]
            ; result = of_solver c
            }
          in
          if Set.mem !meets key
          then []
          else (
            meets := Set.add !meets key;
            List.filter [ a; b; c ] ~f:(fun node ->
              let id = Mode.Var.Node.var_id node in
              (not
                 (Hashtbl.mem t.vars id
                  || Hashtbl.mem t.internal (of_solver node)))
              &&
              (Hashtbl.set t.internal ~key:(of_solver node) ~data:node;
               if not (Hashtbl.mem t.order id)
               then Hashtbl.set t.order ~key:id ~data:(Hashtbl.length t.order);
               true)))))
  in
  let has_outer_through_internal =
    Hashtbl.exists t.internal ~f:Mode.Var.Node.has_outer_constraint
  in
  let meets = Set.to_list !meets in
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
  let floors =
    List.filter_map all_ids ~f:(fun id ->
      Option.some_if
        (Hash_set.mem t.results id)
        ({ Mode_node.var = id; axis = T Stage }, portable))
  in
  let in_meets = Int.Hash_set.create () in
  List.iter meets ~f:(fun { Mode_meets.Meet.args; result } ->
    List.iter (result :: args) ~f:(fun (n : Mode_node.t) ->
      Hash_set.add in_meets n.var));
  let solver_nodes_all = List.concat_map all_ids ~f:solver_nodes in
  let closure_nodes = List.map solver_nodes_all ~f:of_solver in
  Hashtbl.clear t.curried_callbacks;
  Hash_set.clear t.curried_callback_res;
  let curried_callback_seq = Int.Table.create () in
  let extra_ceilings =
    if Queue.is_empty t.callback_curries
    then []
    else (
      let callback_entries = Queue.to_list t.callback_curries in
      let curry_solver_nodes =
        List.map callback_entries ~f:(fun (_, curry_var, _) ->
          Mode.Var.node curry_var Locality)
      in
      let probe_guarded = Int.Hash_set.create () in
      List.iter
        (Mode.Var.Node.Guarded.among (solver_nodes_all @ curry_solver_nodes))
        ~f:(fun { Mode.Var.Node.Guarded.kind; _ } ->
          match kind with
          | Edge (lo, _, hi) ->
            Hash_set.add probe_guarded (Mode.Var.Node.var_id lo);
            Hash_set.add probe_guarded (Mode.Var.Node.var_id hi)
          | Upper (n, _) | Lower (n, _) ->
            Hash_set.add probe_guarded (Mode.Var.Node.var_id n));
      let probe =
        Mode_closure.create
          (solver_nodes_all @ curry_solver_nodes)
          ~floors
          ~ceilings:
            (Hashtbl.data t.curry_ceilings
             |> List.map ~f:(fun node -> node, regional))
          ()
      in
      let ceilings = Int.Table.create () in
      let add_ceiling curry_var =
        if Mode.Locality.compare (Mode.Var.lower curry_var).locality Regional
           <= 0
        then
          Hashtbl.set
            ceilings
            ~key:(Mode.Var.id curry_var)
            ~data:(Mode.Var.node curry_var Locality)
      in
      (* A callback arrow prints as [-> @(res)] when its [curry] is raised to
         [local] by [res] and by no other counted node without also raising
         [res] to [local]; then reading back [curry = join regional res] loses
         no generality and drops no constraint. *)
      let by_curry = Int.Table.create () in
      List.iter callback_entries ~f:(fun (res_var, curry_var, seq) ->
        Hashtbl.add_multi
          by_curry
          ~key:(Mode.Var.id curry_var)
          ~data:(res_var, curry_var, seq));
      Hashtbl.iteri by_curry ~f:(fun ~key:curry_id ~data:entries ->
        let distinct_res =
          List.map entries ~f:(fun (res_var, _, _) -> Mode.Var.id res_var)
          |> List.dedup_and_sort ~compare:Int.compare
        in
        match entries, distinct_res with
        | (_, curry_var, _) :: _, [ res_id ] ->
          let res_node = { Mode_node.var = res_id; axis = T Locality } in
          let curry_node = { Mode_node.var = curry_id; axis = T Locality } in
          let curry_solver = Mode.Var.node curry_var Locality in
          let ok =
            Hashtbl.mem t.vars res_id
            && Mode.Var.is_generic curry_var
            && (not (Mode.Var.Node.has_outer_constraint curry_solver))
            && (not (Hashtbl.mem t.curry_ceilings curry_id))
            && (not (Hash_set.mem in_meets curry_id))
            && List.is_empty (Mode.Var.Node.meets curry_solver)
            && (not (Hash_set.mem probe_guarded curry_id))
            && Mode_closure.upper probe res_node = local
            && Mode_closure.upper probe curry_node = local
            && Mode_closure.lower probe res_node < local
            && Mode_closure.lower probe curry_node < local
            && Mode_closure.raise probe res_node local curry_node = local
            && List.for_all
                 (Mode_closure.reached probe curry_node)
                 ~f:(fun (n : Mode_node.t) -> n.var = curry_id)
            && List.for_all closure_nodes ~f:(fun n ->
              List.for_all (Mode_closure.domain probe n) ~f:(fun p ->
                Mode_closure.raise probe n p curry_node < local
                || Mode_closure.raise probe n p res_node = local))
          in
          if ok
          then (
            Hashtbl.set t.curried_callbacks ~key:curry_id ~data:res_id;
            Hash_set.add t.curried_callback_res res_id;
            List.iter entries ~f:(fun (_, _, seq) ->
              Hashtbl.update curried_callback_seq res_id ~f:(function
                | None -> seq
                | Some prev -> Int.min prev seq)))
          else add_ceiling curry_var
        | (_, curry_var, _) :: _, _ -> add_ceiling curry_var
        | [], _ -> ());
      Hashtbl.data ceilings)
  in
  let all_curry_ceilings = Hashtbl.data t.curry_ceilings @ extra_ceilings in
  let bounded_curries =
    List.map all_curry_ceilings ~f:Mode.Var.Node.var_id |> Int.Hash_set.of_list
  in
  let closure =
    Mode_closure.create
      solver_nodes_all
      ~floors
      ~ceilings:(List.map all_curry_ceilings ~f:(fun node -> node, regional))
      ()
  in
  Hash_set.clear t.elided;
  let guarded_ids = Int.Hash_set.create () in
  List.iter
    (Mode.Var.Node.Guarded.among solver_nodes_all)
    ~f:(fun { Mode.Var.Node.Guarded.kind; _ } ->
      match kind with
      | Edge (lo, _, hi) ->
        Hash_set.add guarded_ids (Mode.Var.Node.var_id lo);
        Hash_set.add guarded_ids (Mode.Var.Node.var_id hi)
      | Upper (n, _) | Lower (n, _) ->
        Hash_set.add guarded_ids (Mode.Var.Node.var_id n));
  let candidates =
    Hashtbl.to_alist t.partials
    |> List.filter ~f:(fun (id, partial) ->
      Hashtbl.mem t.vars id
      && is_partial_alone
           t
           closure
           ~in_meets
           ~guarded:guarded_ids
           ~bounded_curries
           id
           partial)
  in
  List.iter
    (raised_only_by_held closure ~nodes:closure_nodes candidates)
    ~f:(Hash_set.add t.elided);
  let read var (Mode.Axis.Any.T axis) =
    match axis with
    | Locality -> Hash_set.mem t.on_arrows var
    | Access | Ownership -> Hash_set.mem t.access_read var
    | Stage | Provenance -> true
  in
  let read_nodes =
    List.concat_map
      (List.filter (Hashtbl.keys t.vars) ~f:(Fn.non (Hash_set.mem t.elided)))
      ~f:(fun var ->
        List.filter_map Mode.Axis.Any.all ~f:(fun axis ->
          Option.some_if (read var axis) { Mode_node.var; axis }))
  in
  (* A node no position reads is eliminated from the meets as the internal ones
     are. If they can't be, those constrained other than by meets are printed as
     read, the meets naming them. *)
  let meets, internal, unread_in_meets =
    match Mode_meets.eliminate closure ~counted:read_nodes meets with
    | Some meets ->
      Hashtbl.clear t.internal;
      meets, Int.Hash_set.create (), Mode_node.Hash_set.create ()
    | None ->
      let unread =
        List.concat_map meets ~f:(fun { args; result } -> result :: args)
        |> List.filter ~f:(fun (n : Mode_node.t) ->
          Hashtbl.mem t.vars n.var && not (read n.var n.axis))
        |> List.dedup_and_sort ~compare:Mode_node.compare
      in
      let constrained =
        if List.is_empty unread
        then Mode_node.Hash_set.create ()
        else (
          let reached =
            List.concat_map read_nodes ~f:(Mode_closure.reached closure)
            |> Mode_node.Hash_set.of_list
          in
          let is_read (n : Mode_node.t) =
            Hashtbl.mem t.vars n.var && read n.var n.axis
          in
          List.filter unread ~f:(fun n ->
            Hash_set.mem reached n
            || List.exists (Mode_closure.reached closure n) ~f:is_read
            || Mode_closure.lower closure n > 0
            || Mode_closure.upper closure n < Mode_node.max n.axis
            || List.exists (Mode_closure.domain closure n) ~f:(fun p ->
              Mode_closure.raise closure n p n > p))
          |> Mode_node.Hash_set.of_list)
      in
      meets, internal, constrained
  in
  let ids =
    List.filter all_ids ~f:(fun id ->
      (Hashtbl.mem t.vars id && not (Hash_set.mem t.elided id))
      || Hash_set.mem internal id)
  in
  let hideable = [ Mode.Axis.Any.T Locality; T Access; T Ownership ] in
  let live var axis =
    if Hash_set.mem internal var
    then Hashtbl.mem t.internal { var; axis }
    else read var axis || Hash_set.mem unread_in_meets { var; axis }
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
    | T (Stage | Provenance | Locality | Access | Ownership) -> 0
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
    |> List.filter_map ~f:(fun { Mode_meets.Meet.args; result } ->
      let c = rep_id t result.var in
      let args =
        List.map args ~f:(fun (a : Mode_node.t) -> rep_id t a.var)
        |> List.dedup_and_sort ~compare:(Comparable.lift Int.compare ~f:order)
      in
      Option.some_if
        (List.length args >= 2 && not (List.mem args c ~equal:Int.equal))
        ((args, c), result.axis))
    |> List.sort_and_group ~compare:(fun (k, _) (k', _) ->
      [%compare: int list * int] k k')
    |> List.map ~f:(fun group -> fst (List.hd_exn group), List.map group ~f:snd)
    |> List.map ~f:(fun ((args, c), axes) ->
      Printed.Meet
        ( args
        , c
        , List.dedup_and_sort
            axes
            ~compare:(Comparable.lift Int.compare ~f:Mode.Axis.Any.index) ))
  in
  t.guarded <- guarded t closure ~ids ~solver_nodes ~is_node;
  let related = Int.Hash_set.create () in
  List.iter t.guarded ~f:(fun { kind; _ } ->
    match kind with
    | Upper (n, _) | Lower (n, _) -> Hash_set.add related n.var
    | Relation { lo; hi; _ } ->
      Hash_set.add related lo.var;
      Hash_set.add related hi.var);
  let guarded = Hash_set.copy related in
  let in_printed_meets = Int.Hash_set.create () in
  List.iter meets ~f:(function
    | Printed.Meet (args, c, _) ->
      List.iter (c :: args) ~f:(Hash_set.add in_printed_meets)
    | Lower _ | Upper _ | Plain _ | Relation _ -> ());
  let elided_ids =
    Hash_set.to_list t.elided |> List.sort ~compare:Int.compare
  in
  let partial_polarity id =
    Hashtbl.find t.polarities id |> Option.value ~default:Variance.Invariant
  in
  let captured_by_elided = Int.Hash_set.create () in
  let captured_by_non_covariant_elided = Int.Hash_set.create () in
  List.iter elided_ids ~f:(fun var ->
    let partial = Hashtbl.find_exn t.partials var in
    let non_covariant = not (Variance.equal (partial_polarity var) Covariant) in
    List.iter partial.captured ~f:(fun side ->
      Option.iter (Arrow_modes.Side.var side) ~f:(fun held ->
        let rep = rep_id t (Mode.Var.id held) in
        Hash_set.add captured_by_elided rep;
        if non_covariant then Hash_set.add captured_by_non_covariant_elided rep)));
  (* Single source of truth for classes that polar simplification and
     [polar_forms] must treat as invariant / non-rewritable: internal meet
     nodes, guarded constraints, remaining meets, arguments captured by a
     contravariant/invariant elided partial, bounded curries (including
     [extra_ceilings]), and [-> @(res)] callback results. *)
  let polar_excluded rep =
    Hash_set.mem internal rep
    || Hash_set.mem guarded rep
    || Hash_set.mem in_printed_meets rep
    || Hash_set.mem captured_by_non_covariant_elided rep
    || List.exists (members rep) ~f:(fun id ->
      Hash_set.mem bounded_curries id || Hash_set.mem t.curried_callback_res id)
  in
  let non_plain_relations = List.filter relations ~f:(Fn.non in_plain) in
  let { Mode_model.Reduced.items = printed
      ; lower = eff_lower
      ; upper = eff_upper
      }
    =
    if not t.polar
    then
      (* Meets first, never dropped; then latest first, then pairs, then bounds. *)
      Mode_model.reduce
        closure
        ~nodes
        ~hidden:
          (List.concat_map reps ~f:(fun var ->
             List.map (hidden var) ~f:(fun axis -> { Mode_node.var; axis })))
        ~base_lower
        ~implicit
        (meets
         @ List.rev_map non_plain_relations ~f:(fun r -> Printed.Relation r)
         @ List.rev_map plain_pairs ~f:(fun (a, b) -> Printed.Plain (a, b))
         @ bounds)
        ~item:Printed.item
    else (
      let class_has_outer rep =
        List.exists (members rep) ~f:(fun id ->
          match Hashtbl.find t.vars id with
          | None -> true
          | Some var ->
            (not (Mode.Var.is_generic var))
            || List.exists Mode.Axis.Any.all ~f:(fun (T axis) ->
              Mode.Var.Node.has_outer_constraint (Mode.Var.node var axis)))
      in
      let var_polarity rep : Variance.t =
        if Hash_set.mem t.elided rep
        then Covariant
        else if polar_excluded rep || class_has_outer rep
        then Invariant
        else
          List.fold (members rep) ~init:Variance.Bivariant ~f:(fun acc id ->
            Variance.join
              acc
              (Hashtbl.find t.polarities id |> Option.value ~default:Invariant))
      in
      let node_polarity ({ var; axis = _ } : Mode_node.t) = var_polarity var in
      (* Elided partial applications in covariant/invariant positions read back
         constrained by [Curried_capture] from the arguments they capture.
         Including them as virtual covariant observers keeps any lower bound on
         a captured argument that raises a partial above
         [Curried_capture.floor]. Non-covariant elided partials already mark
         their captured arguments as [Invariant] via [polar_excluded], so their
         read-back upper bounds (through [Curried_capture.bounds ~held:known])
         stay intact too. *)
      let elided_axes = [ Mode.Axis.Any.T Stage; T Provenance; T Locality ] in
      let observed_elided_ids =
        List.filter elided_ids ~f:(fun var ->
          match partial_polarity var with
          | Covariant | Invariant -> true
          | Contravariant | Bivariant -> false)
      in
      let elided_nodes =
        List.concat_map observed_elided_ids ~f:(fun var ->
          List.map elided_axes ~f:(fun axis -> { Mode_node.var; axis }))
      in
      let elided_base = Mode_node.Table.create () in
      let elided_implicit = Queue.create () in
      List.iter observed_elided_ids ~f:(fun var ->
        let partial = Hashtbl.find_exn t.partials var in
        List.iter elided_axes ~f:(fun (T axis as any) ->
          let module C = (val Mode.Axis.chain axis) in
          let held_fixed =
            List.map partial.captured ~f:(fun side ->
              match Arrow_modes.Side.on_axis side axis with
              | Point (point, _) -> Some (C.index point)
              | Var _ -> None)
          in
          let floor, _ = Curried_capture.bounds any ~held:held_fixed in
          Hashtbl.set elided_base ~key:{ Mode_node.var; axis = any } ~data:floor;
          List.iter (held_nodes partial any) ~f:(fun (h, morphism) ->
            let lo = { Mode_node.var = rep_id t h.var; axis = any } in
            if Hash_set.mem is_node lo
            then
              Queue.enqueue
                elided_implicit
                { Mode_model.Edge.lo
                ; morphism
                ; hi = { Mode_node.var; axis = any }
                })));
      let base_lower node =
        match Hashtbl.find elided_base node with
        | Some floor -> floor
        | None -> base_lower node
      in
      let is_co_to_contra lo hi =
        Variance.equal (var_polarity lo) Covariant
        && Variance.equal (var_polarity hi) Contravariant
      in
      let self_relations, other_relations =
        List.partition_tf non_plain_relations ~f:(fun r -> r.lo.var = r.hi.var)
      in
      let co_to_contra_relations, main_relations =
        List.partition_tf other_relations ~f:(fun r ->
          is_co_to_contra r.lo.var r.hi.var)
      in
      let co_to_contra_plain, main_plain =
        List.partition_tf plain_pairs ~f:(fun (a, b) -> is_co_to_contra a b)
      in
      let bad_side_bounds, good_side_bounds =
        List.partition_tf bounds ~f:(function
          | Printed.Lower (n, _) ->
            Variance.equal (node_polarity n) Contravariant
          | Upper (n, _) -> Variance.equal (node_polarity n) Covariant
          | Plain _ | Relation _ | Meet _ -> false)
      in
      (* Drop polar-redundant self-relations and [Co -> Contra] edges first,
         then remaining edges in exact order, then wrong-side bounds (input
         lowers, output uppers) before right-side bounds so needed bounds settle
         on the polar side where inline fitting can absorb them. *)
      Mode_model.reduce
        closure
        ~nodes:(nodes @ elided_nodes)
        ~hidden:
          (List.concat_map reps ~f:(fun var ->
             List.map (hidden var) ~f:(fun axis -> { Mode_node.var; axis })))
        ~base_lower
        ~implicit:(implicit @ Queue.to_list elided_implicit)
        ~polarity:node_polarity
        (meets
         @ List.rev_map self_relations ~f:(fun r -> Printed.Relation r)
         @ List.rev_map co_to_contra_relations ~f:(fun r -> Printed.Relation r)
         @ List.rev_map co_to_contra_plain ~f:(fun (a, b) ->
           Printed.Plain (a, b))
         @ List.rev_map main_relations ~f:(fun r -> Printed.Relation r)
         @ List.rev_map main_plain ~f:(fun (a, b) -> Printed.Plain (a, b))
         @ bad_side_bounds
         @ good_side_bounds)
        ~item:Printed.item)
  in
  let class_members = members in
  let bounded = Mode_node.Hash_set.create () in
  List.iter printed ~f:(function
    | Meet (args, c, _) -> List.iter (c :: args) ~f:(Hash_set.add related)
    | Relation r ->
      Hash_set.add related r.lo.var;
      Hash_set.add related r.hi.var
    | Plain (a, b) ->
      Hash_set.add related a;
      Hash_set.add related b
    | Lower (n, _) | Upper (n, _) -> Hash_set.add bounded n);
  (* Written atoms read back as a constant, the axes not written the default's,
     so a class is written as atoms only if related to nothing and fixed on
     every axis it has. In polar mode, a class fixed in [closure] whose bounds
     all dropped away prints as [_]; one that still needs bounds keeps its atoms
     (e.g. [local] or unwritten default) rather than expanding into constraints. *)
  Hashtbl.clear t.atoms;
  List.iter reps ~f:(fun rep ->
    let node axis = { Mode_node.var = rep; axis } in
    let fixed_after axis = eff_lower (node axis) = eff_upper (node axis) in
    let fixed_orig axis =
      Mode_closure.lower closure (node axis)
      = Mode_closure.upper closure (node axis)
    in
    let has_printed_bound =
      List.exists (axes rep) ~f:(fun axis -> Hash_set.mem bounded (node axis))
    in
    if (not (Hash_set.mem related rep))
       && (List.for_all (axes rep) ~f:fixed_after
           || (has_printed_bound && List.for_all (axes rep) ~f:fixed_orig))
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
    if (not t.name_all)
       && generic
       && (not (Hash_set.mem related rep))
       && (not (Hashtbl.mem t.atoms rep))
       && (not
             (List.exists (axes rep) ~f:(fun axis ->
                Hash_set.mem bounded { Mode_node.var = rep; axis })))
       && Option.equal Int.equal (Hashtbl.find members rep) (Some 1)
    then Hash_set.add t.anonymous rep);
  let polar =
    polar_forms
      t
      ~printed
      ~reps
      ~members:class_members
      ~live
      ~hidden
      ~base_lower
      ~lower:eff_lower
      ~excluded:polar_excluded
      ~captured_by_elided:(Hash_set.mem captured_by_elided)
  in
  t.polar_forms <- polar;
  Hashtbl.iteri polar.merged ~f:(fun ~key:merged ~data:into ->
    List.iter (class_members merged) ~f:(fun id ->
      Hashtbl.set t.rep ~key:id ~data:into));
  Hash_set.iter polar.anonymous ~f:(Hash_set.add t.anonymous);
  Hash_set.iter polar.fixed ~f:(fun rep ->
    Hashtbl.set
      t.atoms
      ~key:rep
      ~data:(List.map (axes rep) ~f:(fun axis -> axis, default_point axis)));
  let printed =
    List.filter printed ~f:(fun printed ->
      not (List.exists (Printed.vars printed) ~f:(Polar.written_out polar)))
  in
  let rank = Int.Table.create () in
  List.iteri reps ~f:(fun i rep -> Hashtbl.set rank ~key:rep ~data:i);
  let rank = Hashtbl.find_exn rank in
  let printed =
    List.filter printed ~f:(function
      | Lower (n, _) | Upper (n, _) -> not (Hashtbl.mem t.atoms n.var)
      | Relation _ | Plain _ | Meet _ -> true)
  in
  Hashtbl.clear t.var_bounds;
  Hash_set.clear t.emitted_bounds;
  let printed =
    if not t.inline_modes
    then printed
    else (
      (* 1. Convert base-less [polar.inline] forms into inline var bounds
            [_[<= ...]] / [_[>= ...]] (or named ['m0[...]] when [t.name_all]). *)
      let baseless_inline =
        Hashtbl.fold polar.inline ~init:[] ~f:(fun ~key:rep ~data:form acc ->
          match form.base with
          | None -> (rep, form) :: acc
          | Some _ -> acc)
      in
      List.iter baseless_inline ~f:(fun (rep, form) ->
        Hashtbl.remove polar.inline rep;
        let items =
          (if List.is_empty form.at_most
           then []
           else [ Inline_var_bounds.At_most_atoms form.at_most ])
          @
          if List.is_empty form.at_least
          then []
          else [ Inline_var_bounds.At_least_atoms form.at_least ]
        in
        if not (List.is_empty items)
        then
          Hashtbl.set
            t.var_bounds
            ~key:rep
            ~data:{ Inline_var_bounds.anonymous = not t.name_all; items });
      (* 2. Compute active occurrence orders (first naming vs first bindable)
         and bindability per remaining rep. *)
      let active_members = Int.Table.create () in
      let inline_bases = Int.Hash_set.create () in
      let first_name_order = Int.Table.create () in
      let first_bindable_order = Int.Table.create () in
      let record_min table key value =
        Hashtbl.update table key ~f:(function
          | None -> value
          | Some prev -> Int.min prev value)
      in
      Hashtbl.iter_keys t.vars ~f:(fun id ->
        if not (Hash_set.mem t.elided id)
        then (
          let rep = rep_id t id in
          match Hashtbl.find polar.inline rep with
          | Some { base = Some base; _ } ->
            Hash_set.add inline_bases base;
            Option.iter (Hashtbl.find t.first_count_seq id) ~f:(fun seq ->
              record_min first_name_order base seq)
          | Some { base = None; _ } -> ()
          | None ->
            if (not (Hashtbl.mem t.var_bounds rep))
               && (not (Hash_set.mem polar.fixed rep))
               && not (Hash_set.mem polar.anonymous rep)
            then (
              Hashtbl.add_multi active_members ~key:rep ~data:id;
              let cb_seq = Hashtbl.find curried_callback_seq id in
              Option.iter (Hashtbl.find t.first_count_seq id) ~f:(fun seq ->
                let seq =
                  Option.value_map cb_seq ~default:seq ~f:(Int.min seq)
                in
                record_min first_name_order rep seq);
              Option.iter (Hashtbl.find t.first_bindable_seq id) ~f:(fun seq ->
                let seq =
                  Option.value_map cb_seq ~default:seq ~f:(Int.min seq)
                in
                record_min first_bindable_order rep seq))));
      let active_of rep = Hashtbl.find_multi active_members rep in
      let total_active_count rep =
        List.sum (module Int) (active_of rep) ~f:(fun id ->
          Hashtbl.find t.counts id |> Option.value ~default:0)
      in
      let is_mode_arg_only_bindable rep =
        let members = active_of rep in
        List.exists members ~f:(Hash_set.mem t.bindable_mode_arg)
        && not (List.exists members ~f:(Hash_set.mem t.bindable_arrow_side))
      in
      let is_bindable rep = Hashtbl.mem first_bindable_order rep in
      let named_before lo hi =
        match
          Hashtbl.find first_name_order lo, Hashtbl.find first_bindable_order hi
        with
        | Some lo_o, Some hi_o -> lo_o < hi_o
        | _ -> false
      in
      (* 3. Group plain single-axis relations by [{ var = hi.var; axis }] to
         decide which whole groups fold into [hi]'s inline bounds. *)
      let plain_axis_groups = Mode_node.Table.create () in
      List.iter printed ~f:(function
        | Printed.Relation { lo; written = Plain axis; hi } ->
          Hashtbl.add_multi
            plain_axis_groups
            ~key:{ Mode_node.var = hi.var; axis }
            ~data:lo.var
        | Lower _ | Upper _ | Plain _ | Relation _ | Meet _ -> ());
      let folded_axis_groups = Mode_node.Table.create () in
      let is_loc_or_acc : Mode.Axis.Any.t -> bool = function
        | T (Locality | Access | Ownership) -> true
        | T (Stage | Provenance) -> false
      in
      Hashtbl.iteri
        plain_axis_groups
        ~f:(fun ~key:({ Mode_node.var = hi_var; axis } as key) ~data:los ->
          let los =
            List.dedup_and_sort
              los
              ~compare:(Comparable.lift Int.compare ~f:rank)
          in
          if is_bindable hi_var
             && (not (is_mode_arg_only_bindable hi_var && is_loc_or_acc axis))
             && List.for_all los ~f:(fun lo ->
               lo <> hi_var && named_before lo hi_var)
          then Hashtbl.set folded_axis_groups ~key ~data:los);
      (* 4. Collect folded atom bounds, folded [Plain (lo, hi)], and folded axis
         groups per [rep], filtering them out of [printed]. *)
      let uppers_by_rep = Int.Table.create () in
      let lowers_by_rep = Int.Table.create () in
      let vars_by_rep = Int.Table.create () in
      let axes_by_rep = Int.Table.create () in
      Hashtbl.iteri
        folded_axis_groups
        ~f:(fun ~key:{ Mode_node.var = hi_var; axis } ~data:los ->
          Hashtbl.add_multi axes_by_rep ~key:hi_var ~data:(axis, los));
      let remaining =
        List.filter printed ~f:(function
          | Printed.Upper (n, p) when is_bindable n.var ->
            Hashtbl.add_multi uppers_by_rep ~key:n.var ~data:(n.axis, p);
            false
          | Lower (n, p) when is_bindable n.var ->
            Hashtbl.add_multi lowers_by_rep ~key:n.var ~data:(n.axis, p);
            false
          | Plain (lo, hi) when lo <> hi && named_before lo hi ->
            Hashtbl.add_multi vars_by_rep ~key:hi ~data:lo;
            false
          | Relation { lo = _; written = Plain axis; hi }
            when Hashtbl.mem folded_axis_groups { Mode_node.var = hi.var; axis }
            -> false
          | Upper _ | Lower _ | Plain _ | Relation _ | Meet _ -> true)
      in
      let remaining_vars = Int.Hash_set.create () in
      List.iter remaining ~f:(fun item ->
        List.iter (Printed.vars item) ~f:(Hash_set.add remaining_vars));
      let guarded_vars = Int.Hash_set.create () in
      List.iter t.guarded ~f:(fun { kind; _ } ->
        match kind with
        | Upper (n, _) | Lower (n, _) -> Hash_set.add guarded_vars n.var
        | Relation { lo; hi; _ } ->
          Hash_set.add guarded_vars lo.var;
          Hash_set.add guarded_vars hi.var);
      let referenced_by_folded = Int.Hash_set.create () in
      Hashtbl.iter vars_by_rep ~f:(fun los ->
        List.iter los ~f:(Hash_set.add referenced_by_folded));
      Hashtbl.iter axes_by_rep ~f:(fun groups ->
        List.iter groups ~f:(fun (_, los) ->
          List.iter los ~f:(Hash_set.add referenced_by_folded)));
      let all_folded_reps =
        Hashtbl.keys uppers_by_rep
        @ Hashtbl.keys lowers_by_rep
        @ Hashtbl.keys vars_by_rep
        @ Hashtbl.keys axes_by_rep
        |> List.dedup_and_sort ~compare:Int.compare
      in
      let sort_points points =
        List.dedup_and_sort
          points
          ~compare:
            (Comparable.lift Int.compare ~f:(fun (axis, _) ->
               Mode.Axis.Any.index axis))
      in
      List.iter all_folded_reps ~f:(fun rep ->
        let uppers = sort_points (Hashtbl.find_multi uppers_by_rep rep) in
        let lowers = sort_points (Hashtbl.find_multi lowers_by_rep rep) in
        let incoming_vars =
          Hashtbl.find_multi vars_by_rep rep
          |> List.dedup_and_sort ~compare:(Comparable.lift Int.compare ~f:rank)
        in
        let incoming_axes =
          Hashtbl.find_multi axes_by_rep rep
          |> List.sort
               ~compare:
                 (Comparable.lift Int.compare ~f:(fun (axis, _) ->
                    Mode.Axis.Any.index axis))
        in
        let items =
          (if List.is_empty uppers
           then []
           else [ Inline_var_bounds.At_most_atoms uppers ])
          @ (if List.is_empty lowers
             then []
             else [ Inline_var_bounds.At_least_atoms lowers ])
          @ List.map incoming_vars ~f:(fun lo ->
            Inline_var_bounds.At_least_var lo)
          @ List.map incoming_axes ~f:(fun (axis, los) ->
            Inline_var_bounds.At_least_axis (axis, los))
        in
        let generic =
          let members = active_of rep in
          (not (List.is_empty members))
          && List.for_all members ~f:(fun id ->
            Hashtbl.find t.vars id |> Option.exists ~f:Mode.Var.is_generic)
        in
        let anonymous =
          (not t.name_all)
          && generic
          && total_active_count rep = 1
          && is_bindable rep
          && (not (Hash_set.mem inline_bases rep))
          && (not (Hash_set.mem remaining_vars rep))
          && (not (Hash_set.mem guarded_vars rep))
          && (not (Hash_set.mem referenced_by_folded rep))
          && (not (Hash_set.mem internal rep))
          && not
               (is_mode_arg_only_bindable rep
                && Inline_var_bounds.has_locality_or_access items)
        in
        Hashtbl.set
          t.var_bounds
          ~key:rep
          ~data:{ Inline_var_bounds.anonymous; items });
      remaining)
  in
  let key : Printed.t -> int * int * int list * int = function
    | Lower (n, _) -> rank n.var, 0, [], Mode.Axis.Any.index n.axis
    | Plain (a, b) -> rank a, 1, [ rank b ], -1
    | Relation r ->
      rank r.lo.var, 1, [ rank r.hi.var ], Mode.Axis.Any.index r.lo.axis
    | Upper (n, _) -> rank n.var, 2, [], Mode.Axis.Any.index n.axis
    | Meet (args, c, _) -> rank c, 3, List.map args ~f:rank, -1
  in
  t.printed
  <- List.stable_sort printed ~compare:(fun a b ->
       [%compare: int * int * int list * int] (key a) (key b));
  if has_outer_through_internal
     || Hashtbl.exists t.vars ~f:(fun var ->
       Mode.Var.is_generic var
       && List.exists Mode.Axis.Any.all ~f:(fun (T axis) ->
         Mode.Var.Node.has_outer_constraint (Mode.Var.node var axis)))
  then t.weak <- true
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
      if weak then t.weak <- true;
      sprintf "'%sm%d" (if weak then "_" else "") (Hashtbl.length t.names))
;;

let rep t var = rep_id t (Mode.Var.id var)
let atoms t var = Hashtbl.find t.atoms (rep t var)

let is_anonymous t var =
  let rep = rep t var in
  (not (Hashtbl.mem t.atoms rep))
  && (not (Hashtbl.mem t.polar_forms.inline rep))
  && (not (Hashtbl.mem t.var_bounds rep))
  && (Hash_set.mem t.anonymous rep || Hash_set.mem t.elided rep)
;;

let format_inline_var_bounds t items =
  List.map items ~f:(function
    | Inline_var_bounds.At_most_atoms points ->
      "<= " ^ String.concat ~sep:" " (Mode_node.atoms points)
    | At_least_atoms points ->
      ">= " ^ String.concat ~sep:" " (Mode_node.atoms points)
    | At_least_var lo -> ">= " ^ name t lo
    | At_least_axis (axis, los) ->
      sprintf
        ">= %s(%s)"
        (Mode_node.axis_name axis)
        (String.concat ~sep:", " (List.map los ~f:(name t))))
  |> String.concat ~sep:", "
;;

let side t var ~bindable =
  let rep = rep t var in
  match Hashtbl.find t.atoms rep with
  | Some atoms -> `Atoms atoms
  | None when Hashtbl.mem t.polar_forms.inline rep ->
    `Inline
      (Mode_inline.map_base
         (Hashtbl.find_exn t.polar_forms.inline rep)
         ~f:(name t))
  | None ->
    (match Hashtbl.find t.var_bounds rep with
     | Some { anonymous = true; items } when bindable ->
       `Name (sprintf "_[%s]" (format_inline_var_bounds t items))
     | Some { anonymous = false; items }
       when bindable && not (Hash_set.mem t.emitted_bounds rep) ->
       Hash_set.add t.emitted_bounds rep;
       let var_name = name t rep in
       `Name (sprintf "%s[%s]" var_name (format_inline_var_bounds t items))
     | _ when Hash_set.mem t.anonymous rep || Hash_set.mem t.elided rep ->
       `Anonymous
     | _ -> `Name (name t rep))
;;

let same_class t var1 var2 = rep t var1 = rep t var2

let constraints t ~layout_name =
  let on ({ var; axis } : Mode_node.t) =
    sprintf "%s(%s)" (Mode_node.axis_name axis) (name t var)
  in
  let on_join axis vars =
    sprintf
      "%s(%s)"
      (Mode_node.axis_name axis)
      (String.concat ~sep:", " (List.map vars ~f:(name t)))
  in
  let meet args c = sprintf "meet(%s) <= %s" (String.concat ~sep:", " args) c in
  (* Group plain single-axis and [Release] relations sharing their target when
     [t.inline_modes] is enabled, preserving the position of each group's first
     element. *)
  let group_items (items : Printed.t list) =
    let plain_axis_groups = Mode_node.Table.create () in
    let release_groups = Int.Table.create () in
    if t.inline_modes
    then
      List.iter items ~f:(function
        | Printed.Relation { lo; written = Plain axis; hi } ->
          Hashtbl.add_multi
            plain_axis_groups
            ~key:{ Mode_node.var = hi.var; axis }
            ~data:lo.var
        | Relation { lo; written = Release; hi } ->
          Hashtbl.add_multi release_groups ~key:hi.var ~data:lo.var
        | Lower _ | Upper _ | Plain _ | Relation _ | Meet _ -> ());
    let emitted_plain_axis = Mode_node.Hash_set.create () in
    let emitted_release = Int.Hash_set.create () in
    let dedup_preserve vars =
      let seen = Int.Hash_set.create () in
      List.filter vars ~f:(fun v ->
        if Hash_set.mem seen v
        then false
        else (
          Hash_set.add seen v;
          true))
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
      | Meet (args, c, axes) :: rest ->
        (if List.length axes = List.length Mode.Axis.Any.all
         then [ meet (List.map args ~f:(name t)) (name t c) ]
         else
           List.map axes ~f:(fun axis ->
             let on var = on { var; axis } in
             meet (List.map args ~f:on) (on c)))
        @ group rest
      | Relation { lo; written; hi } :: rest ->
        (match written with
         | Plain axis when t.inline_modes ->
           let key = { Mode_node.var = hi.var; axis } in
           if Hash_set.mem emitted_plain_axis key
           then group rest
           else (
             Hash_set.add emitted_plain_axis key;
             let los =
               Hashtbl.find_multi plain_axis_groups key
               |> List.rev
               |> dedup_preserve
             in
             (on_join axis los ^ " <= " ^ on hi) :: group rest)
         | Plain _ -> (on lo ^ " <= " ^ on hi) :: group rest
         | Meet axis ->
           sprintf
             "meet(%s, %s) <= %s"
             (on lo)
             (Mode_node.atom axis (Written.middle axis))
             (on hi)
           :: group rest
         | Release when t.inline_modes ->
           if Hash_set.mem emitted_release hi.var
           then group rest
           else (
             Hash_set.add emitted_release hi.var;
             let los =
               Hashtbl.find_multi release_groups hi.var
               |> List.rev
               |> dedup_preserve
             in
             sprintf "release(%s) <= %s" (on_join (T Locality) los) (on hi)
             :: group rest)
         | Release -> sprintf "release(%s) <= %s" (on lo) (on hi) :: group rest
         | Static_if_const ->
           sprintf "%s <= static_if_const(%s)" (on lo) (on hi) :: group rest
         | Const_if_static ->
           sprintf "%s <= const_if_static(%s)" (on lo) (on hi) :: group rest)
    in
    group items
  in
  let guarded_constraints =
    if not t.inline_modes
    then
      List.map t.guarded ~f:(fun ({ kind; guards; holds } : Guarded.t) ->
        let printed : Printed.t =
          match kind with
          | Upper (n, p) -> Upper (n, p)
          | Lower (n, p) -> Lower (n, p)
          | Relation r -> Relation r
        in
        let constraint_ = String.concat (group_items [ printed ]) in
        if holds
        then constraint_
        else
          sprintf
            "%s unless pointer_free(%s)"
            constraint_
            (String.concat ~sep:", " (List.map guards ~f:layout_name)))
    else (
      (* Never merge across different guard sets or [holds] flags. *)
      let guard_key (g : Guarded.t) =
        List.map g.guards ~f:Mode.Layout.id, g.holds
      in
      let by_guard = Hashtbl.Poly.create () in
      let guard_order = Queue.create () in
      List.iter t.guarded ~f:(fun g ->
        let k = guard_key g in
        if not (Hashtbl.mem by_guard k)
        then Queue.enqueue guard_order (k, g.guards, g.holds);
        Hashtbl.add_multi by_guard ~key:k ~data:g.kind);
      Queue.to_list guard_order
      |> List.concat_map ~f:(fun (k, guards, holds) ->
        let items =
          Hashtbl.find_multi by_guard k
          |> List.rev
          |> List.map ~f:(function
            | Guarded.Upper (n, p) -> Printed.Upper (n, p)
            | Lower (n, p) -> Printed.Lower (n, p)
            | Relation r -> Printed.Relation r)
        in
        List.map (group_items items) ~f:(fun constraint_ ->
          if holds
          then constraint_
          else
            sprintf
              "%s unless pointer_free(%s)"
              constraint_
              (String.concat ~sep:", " (List.map guards ~f:layout_name)))))
  in
  group_items t.printed @ guarded_constraints
;;

let weak t = t.weak
