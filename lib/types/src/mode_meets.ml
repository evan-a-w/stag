open! Import
module N = Mode_node

let work = Work.create "types.mode_meets"

module Meet = struct
  module T = struct
    type t =
      { args : N.t list
      ; result : N.t
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

module Key = struct
  module T = struct
    type t = N.t * int [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* Nodes at least points, each node once, sorted: a clause's premises. *)
module Premises = struct
  type t = Key.t list

  let union a b =
    List.merge a b ~compare:(fun (n, _) (n', _) -> N.compare n n')
    |> List.fold_right ~init:[] ~f:(fun (n, p) acc ->
      match acc with
      | (n', p') :: rest when N.equal n n' -> (n, Int.max p p') :: rest
      | _ -> (n, p) :: acc)
  ;;

  (* Whether raising [by] raises each of [t], each by one node of [by]. *)
  let implied closure t ~by =
    let rec go t by_rest =
      match t with
      | [] -> true
      | (n, p) :: t ->
        let by_rest =
          List.drop_while by_rest ~f:(fun (n', _) ->
            Work.incr work;
            N.compare n' n < 0)
        in
        (match by_rest with
         | (n', p') :: _ when N.equal n n' && p' >= p -> true
         | _ ->
           List.exists by ~f:(fun (n', p') ->
             Work.incr work;
             Mode_closure.raise closure n' p' n >= p))
        && go t by_rest
    in
    go t by
  ;;

  (* The least premises among [ts] and [t]. *)
  let add closure ts t =
    if List.exists ts ~f:(fun t' -> implied closure t' ~by:t)
    then ts
    else t :: List.filter ts ~f:(fun t' -> not (implied closure t ~by:t'))
  ;;
end

exception Too_many

let max_premises = 32
let max_clauses = 256
let points (n : N.t) = List.range 1 (N.max n.axis) ~stop:`inclusive

(* What [meets] and the single raises of [closure] give of the counted nodes
   when [seeds] are raised: [None] if they can't all be. *)
let close closure ~is_counted meets =
  let by_arg = N.Table.create () in
  List.iter meets ~f:(fun (meet : Meet.t) ->
    List.iter meet.args ~f:(fun a -> Hashtbl.add_multi by_arg ~key:a ~data:meet));
  fun seeds ->
    let levels = N.Table.create () in
    let level n =
      Hashtbl.find levels n
      |> Option.value ~default:(Mode_closure.lower closure n)
    in
    let queue = Queue.create () in
    let raise_ (n, p) =
      if p > level n
      then
        if p > Mode_closure.upper closure n
        then Error ()
        else (
          Hashtbl.set levels ~key:n ~data:p;
          Queue.enqueue queue n;
          Ok ())
      else Ok ()
    in
    let rec go () =
      match Queue.dequeue queue with
      | None -> Ok ()
      | Some n ->
        Work.incr work;
        let open Result.Let_syntax in
        let%bind () =
          Mode_closure.raised_alist closure n (level n)
          |> List.filter ~f:(fun (y, _) -> is_counted y)
          |> List.map ~f:raise_
          |> Result.all_unit
        in
        let%bind () =
          Hashtbl.find_multi by_arg n
          |> List.map ~f:(fun { Meet.args; result } ->
            raise_
              ( result
              , List.fold args ~init:Int.max_value ~f:(fun acc a ->
                  Int.min acc (level a)) ))
          |> Result.all_unit
        in
        go ()
    in
    match Result.all_unit (List.map seeds ~f:raise_) |> Result.bind ~f:go with
    | Ok () -> Some level
    | Error () -> None
;;

(* Whether raising, by [close], every argument to a point makes the result at
   least that point (or fails). *)
let implies_meet closure ~close { Meet.args; result } =
  List.for_all (points result) ~f:(fun p ->
    p <= Mode_closure.lower closure result
    ||
    match
      List.filter_map args ~f:(fun a ->
        Option.some_if (p > Mode_closure.lower closure a) (a, p))
    with
    | [] ->
      (* Every argument is at least [p] already but the result isn't: the meet
         doesn't hold. *)
      false
    | seeds ->
      (match close seeds with
       | None -> true
       | Some level -> level result >= p))
;;

let eliminate closure ~counted meets =
  if List.is_empty meets
  then Some []
  else (
    let is_counted = Hash_set.mem (N.Hash_set.of_list counted) in
    let lower = Mode_closure.lower closure in
    let upper = Mode_closure.upper closure in
    let meets = Array.of_list meets in
    (* The meets each internal argument is of. *)
    let by_arg = N.Table.create () in
    Array.iteri meets ~f:(fun i { Meet.args; result = _ } ->
      List.iter args ~f:(fun a ->
        if not (is_counted a) then Hashtbl.add_multi by_arg ~key:a ~data:i));
    (* The counted nodes raising each internal argument. *)
    let reaching = N.Table.create () in
    if not (Hashtbl.is_empty by_arg)
    then
      List.iter counted ~f:(fun x ->
        List.iter (Mode_closure.reached closure x) ~f:(fun y ->
          Work.incr work;
          if Hashtbl.mem by_arg y then Hashtbl.add_multi reaching ~key:y ~data:x));
    (* The least point of [x] making [n] at least [p]: [n] may raise itself
       further, through a [release] say. *)
    let raising x n p =
      match
        List.find (Mode_closure.domain closure x) ~f:(fun q ->
          Mode_closure.raise closure x q n >= p)
      with
      | None when N.equal x n -> Some p
      | found -> found
    in
    let add = Premises.add closure in
    (* The least premises over counted nodes making each node at least each
       point, to a fixpoint through the meets: of an internal argument, all; of
       a counted node, those through meets. A meet's counted argument is its own
       premise: what raises it, each clause the closure or its own premises
       have, follows. Other internal nodes need only those beyond their upper
       bounds, which only their own meets give (a raise within bounds succeeds):
       the meets they are results of give the nodes they raise their premises
       directly. *)
    let premises = Key.Table.create () in
    let derived n p =
      Hashtbl.find premises (n, p) |> Option.value ~default:[]
    in
    let find n p =
      if p <= lower n
      then [ [] ]
      else if is_counted n
      then (
        match raising n n p with
        | Some q when q <= upper n -> [ [ n, q ] ]
        | _ -> [])
      else derived n p
    in
    let check ts =
      if List.length ts > max_clauses then raise Too_many;
      ts
    in
    (* The premises that raise every one of [args] to [q]. *)
    let product args q =
      List.fold args ~init:[ [] ] ~f:(fun products a ->
        let choices = find a q in
        if List.length products * List.length choices > max_clauses * 4
        then raise Too_many;
        List.fold products ~init:[] ~f:(fun acc t ->
          List.fold choices ~init:acc ~f:(fun acc s ->
            let t = Premises.union t s in
            if List.length t > max_premises then raise Too_many;
            add acc t))
        |> check)
    in
    try
      Hashtbl.iter_keys by_arg ~f:(fun n ->
        List.iter (points n) ~f:(fun p ->
          if p > lower n
          then
            Hashtbl.set
              premises
              ~key:(n, p)
              ~data:
                (List.filter_map (Hashtbl.find_multi reaching n) ~f:(fun x ->
                   Option.map (raising x n p) ~f:(fun q -> [ x, q ]))
                 |> List.fold ~init:[] ~f:add
                 |> check)));
      (* Each meet's targets by the point [q] of its result: the counted nodes
         and internal arguments its result at [q] raises, with their points, and
         its result beyond its upper bound (the arguments failing).

         Not those an internal argument at [q] raises too: each of the meet's
         premises has one of that argument's, which by induction on how it was
         found the target has (or a premise it implies) through that argument's
         own premises, or raises directly. *)
      let targets =
        Array.map meets ~f:(fun { Meet.args; result } ->
          let by_point = Int.Table.create () in
          let through_arg n p q =
            List.exists args ~f:(fun a ->
              Work.incr work;
              (not (is_counted a))
              && q <= upper a
              && Mode_closure.raise closure a q n >= p)
          in
          List.iter
            (result :: Mode_closure.reached closure result
             |> List.dedup_and_sort ~compare:N.compare)
            ~f:(fun n ->
              List.iter (points n) ~f:(fun p ->
                if p > lower n
                   && (is_counted n
                       || Hashtbl.mem by_arg n
                       || (N.equal n result && p > upper n))
                then
                  Option.iter (raising result n p) ~f:(fun q ->
                    if not (through_arg n p q)
                    then Hashtbl.add_multi by_point ~key:q ~data:(n, p))));
          by_point)
      in
      (* A meet's product at [q] changes only as its internal arguments'
         premises at [q] do, so it is redone only then. *)
      let queue = Queue.create () in
      let queued = Array.map meets ~f:(fun _ -> Int.Hash_set.create ()) in
      let enqueue i q =
        if Hashtbl.mem targets.(i) q
           && Hash_set.strict_add queued.(i) q |> Hash_set.Ok_or_duplicate.is_ok
        then Queue.enqueue queue (i, q)
      in
      Array.iteri targets ~f:(fun i by_point ->
        List.iter
          (Hashtbl.keys by_point |> List.sort ~compare:Int.compare)
          ~f:(enqueue i));
      let rec fixpoint () =
        match Queue.dequeue queue with
        | None -> ()
        | Some (i, q) ->
          Hash_set.remove queued.(i) q;
          let products = product meets.(i).args q in
          List.iter
            (Hashtbl.find_multi targets.(i) q)
            ~f:(fun (n, p) ->
              let current = derived n p in
              let next = List.fold products ~init:current ~f:add |> check in
              if not (phys_equal next current)
              then (
                Hashtbl.set premises ~key:(n, p) ~data:next;
                List.iter (Hashtbl.find_multi by_arg n) ~f:(fun j ->
                  enqueue j p)));
          fixpoint ()
      in
      fixpoint ();
      let candidates =
        Hashtbl.to_alist premises
        |> List.concat_map ~f:(fun (((result : N.t), p), ts) ->
          if not (is_counted result)
          then []
          else
            List.filter_map ts ~f:(fun t ->
              Option.some_if
                (List.length t >= 2
                 && List.for_all t ~f:(fun ((x : N.t), q) ->
                   q = p && Mode.Axis.Any.equal x.axis result.axis))
                { Meet.args = List.map t ~f:fst; result }))
        |> List.dedup_and_sort ~compare:Meet.compare
      in
      let real seeds = Mode_closure.raise_many closure seeds in
      let written = Meet.Set.of_array meets in
      (* Dropped first, so kept rather than those implying them: those not the
         solver's own (as written), then those of more arguments. *)
      let candidates =
        List.filter candidates ~f:(fun meet ->
          implies_meet closure ~close:real meet
          && not
               (List.exists meet.args ~f:(fun a ->
                  implies_meet closure ~close:real { meet with args = [ a ] })))
        |> List.stable_sort ~compare:(fun a b ->
          [%compare: bool * int]
            (Set.mem written a, -List.length a.args)
            (Set.mem written b, -List.length b.args))
      in
      let printed =
        List.fold candidates ~init:candidates ~f:(fun kept meet ->
          let rest =
            List.filter kept ~f:(fun m -> not (Meet.compare m meet = 0))
          in
          if implies_meet closure ~close:(close closure ~is_counted rest) meet
          then rest
          else kept)
      in
      let close = close closure ~is_counted printed in
      (* Each node's least premises hold as read back: a counted node's raise
         it, and those beyond an internal node's upper bound fail. One premise
         is a single raise, which the closure has. *)
      let exact =
        Hashtbl.for_alli premises ~f:(fun ~key:(n, p) ~data ->
          ((not (is_counted n)) && p <= upper n)
          || List.for_all data ~f:(fun t ->
            List.length t <= 1
            ||
            match close t with
            | None -> true
            | Some level -> p <= upper n && level n >= p))
      in
      Option.some_if exact (List.sort printed ~compare:Meet.compare)
    with
    | Too_many -> None)
;;
