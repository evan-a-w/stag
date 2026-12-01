open! Import
module N = Mode_node

module Meet = struct
  type t =
    { args : N.t list
    ; result : N.t
    }
  [@@deriving compare, sexp_of]
end

(* Nodes at least points, each node once, sorted: a clause's premises. *)
module Premises = struct
  type t = (N.t * int) list [@@deriving compare, equal]

  let union a b =
    List.merge a b ~compare:(fun (n, _) (n', _) -> N.compare n n')
    |> List.fold_right ~init:[] ~f:(fun (n, p) acc ->
      match acc with
      | (n', p') :: rest when N.equal n n' -> (n, Int.max p p') :: rest
      | _ -> (n, p) :: acc)
  ;;

  (* Whether [b] implies [a]. *)
  let weaker a b =
    List.for_all a ~f:(fun (n, p) ->
      List.exists b ~f:(fun (n', p') -> N.equal n n' && p' >= p))
  ;;

  (* The least premises among [ts] and [t]. *)
  let add ts t =
    if List.exists ts ~f:(fun t' -> weaker t' t)
    then ts
    else t :: List.filter ts ~f:(fun t' -> not (weaker t t'))
  ;;
end

exception Too_many

let max_premises = 6
let max_clauses = 256
let points (n : N.t) = List.range 1 (N.max n.axis) ~stop:`inclusive

(* What [meets] and the single raises of [closure] give of the counted nodes
   when [seeds] are raised: [None] if they can't all be. *)
let close closure ~is_counted meets seeds =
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
      let open Result.Let_syntax in
      let%bind () =
        Mode_closure.raised_alist closure n (level n)
        |> List.filter ~f:(fun (y, _) -> is_counted y)
        |> List.map ~f:raise_
        |> Result.all_unit
      in
      let%bind () =
        List.filter meets ~f:(fun { Meet.args; _ } ->
          List.mem args n ~equal:N.equal)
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
    | [] -> false
    | seeds ->
      (match close seeds with
       | None -> true
       | Some level -> level result >= p))
;;

let eliminate closure ~counted meets =
  let is_counted = Hash_set.mem (N.Hash_set.of_list counted) in
  let nodes =
    counted
    @ (List.concat_map meets ~f:(fun { Meet.args; result } -> result :: args)
       |> List.filter ~f:(Fn.non is_counted)
       |> List.dedup_and_sort ~compare:N.compare)
  in
  let lower = Mode_closure.lower closure in
  let upper = Mode_closure.upper closure in
  (* The least premises over counted nodes making each node at least each point,
     to a fixpoint through the meets. *)
  let premises = Hashtbl.Poly.create () in
  let find n p =
    if p <= lower n then [ [] ] else Hashtbl.find_exn premises (n, p)
  in
  (* The least point of [x] making [n] at least [p]. *)
  let raising x n p =
    if N.equal x n
    then Some p
    else
      List.find (Mode_closure.domain closure x) ~f:(fun q ->
        Mode_closure.raise closure x q n >= p)
  in
  try
    List.iter nodes ~f:(fun n ->
      List.iter (points n) ~f:(fun p ->
        if p > lower n
        then
          Hashtbl.set
            premises
            ~key:(n, p)
            ~data:
              (List.filter_map counted ~f:(fun x ->
                 Option.map (raising x n p) ~f:(fun q -> [ x, q ])))));
    let rec fixpoint () =
      let changed = ref false in
      Hashtbl.to_alist premises
      |> List.iter ~f:(fun ((n, p), current) ->
        let next =
          List.fold meets ~init:current ~f:(fun acc { Meet.args; result } ->
            match raising result n p with
            | None -> acc
            | Some q ->
              List.fold args ~init:[ [] ] ~f:(fun products a ->
                List.concat_map products ~f:(fun t ->
                  List.map (find a q) ~f:(Premises.union t)))
              |> List.fold ~init:acc ~f:Premises.add)
        in
        if List.length next > max_clauses
           || List.exists next ~f:(fun t -> List.length t > max_premises)
        then raise Too_many;
        if not
             (List.equal
                Premises.equal
                (List.sort current ~compare:Premises.compare)
                (List.sort next ~compare:Premises.compare))
        then (
          changed := true;
          Hashtbl.set premises ~key:(n, p) ~data:next));
      if !changed then fixpoint ()
    in
    fixpoint ();
    let candidates =
      List.concat_map counted ~f:(fun result ->
        List.concat_map (points result) ~f:(fun p ->
          if p <= lower result
          then []
          else
            List.filter_map (find result p) ~f:(fun t ->
              Option.some_if
                (List.length t >= 2
                 && List.for_all t ~f:(fun ((x : N.t), q) ->
                   q = p && Mode.Axis.Any.equal x.axis result.axis))
                { Meet.args = List.map t ~f:fst; result })))
      |> List.dedup_and_sort ~compare:Meet.compare
    in
    let real seeds = Mode_closure.raise_many closure seeds in
    let candidates =
      List.filter candidates ~f:(fun meet ->
        implies_meet closure ~close:real meet
        && not
             (List.exists meet.args ~f:(fun a ->
                implies_meet closure ~close:real { meet with args = [ a ] })))
      |> List.stable_sort ~compare:(fun a b ->
        Int.compare (List.length b.args) (List.length a.args))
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
    (* Each node's least premises hold as read back: a counted node's raise it,
       and those beyond a node's upper bound fail. *)
    let exact =
      List.for_all nodes ~f:(fun n ->
        List.for_all (points n) ~f:(fun p ->
          p <= lower n
          || ((not (is_counted n)) && p <= upper n)
          || List.for_all (find n p) ~f:(fun t ->
            match close t with
            | None -> true
            | Some level -> p <= upper n && level n >= p)))
    in
    Option.some_if exact (List.sort printed ~compare:Meet.compare)
  with
  | Too_many -> None
;;
