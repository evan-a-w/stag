open! Import

type t =
  { solver : Mode.Var.Node.t Mode_node.Table.t
  ; floors : (Mode.Var.Node.t * int) list
  ; ceilings : int Mode_node.Table.t
  ; shared : Mode.Var.Node.Floors.t
  ; base : int Mode_node.Table.t
  ; lowers : int Mode_node.Table.t
  ; uppers : int Mode_node.Table.t
  ; raises : (int * int Mode_node.Table.t option) list Mode_node.Table.t
  }

let of_solver node =
  { Mode_node.var = Mode.Var.Node.var_id node; axis = Mode.Var.Node.axis node }
;;

let solver_node t node = Hashtbl.find_exn t.solver node

let within_ceilings t raised =
  Hashtbl.is_empty t.ceilings
  || List.for_all raised ~f:(fun (n, point) ->
    match Hashtbl.find t.ceilings (of_solver n) with
    | None -> true
    | Some max_point -> point <= max_point)
;;

(* The levels of the nodes of [t]'s variables, with [seeds] raised: [None] if
   they can't all be. *)
let levels t seeds =
  Mode.Var.Node.raised ~floors:t.shared seeds
  |> Option.bind ~f:(fun raised ->
    if not (within_ceilings t raised)
    then None
    else (
      let table = Mode_node.Table.create () in
      List.iter raised ~f:(fun (n, point) ->
        let node = of_solver n in
        if Hashtbl.mem t.solver node
        then
          Hashtbl.update table node ~f:(function
            | None -> point
            | Some point' -> Int.max point point'));
      Some table))
;;

let lower t node =
  Hashtbl.find_or_add t.lowers node ~default:(fun () ->
    match Hashtbl.find t.base node with
    | Some point -> point
    | None -> Mode.Var.Node.lower (solver_node t node))
;;

let raised_opt t x p =
  let cached = Hashtbl.find_multi t.raises x in
  match List.Assoc.find cached p ~equal:Int.equal with
  | Some raised -> raised
  | None ->
    let raised = levels t ((solver_node t x, p) :: t.floors) in
    Hashtbl.add_multi t.raises ~key:x ~data:(p, raised);
    raised
;;

(* Not the solver's upper bound, which a meet may keep above the points a raise
   succeeds at (a meet with an argument below its other one is a plain edge from
   that argument, which the solver doesn't see). *)
let upper t node =
  Hashtbl.find_or_add t.uppers node ~default:(fun () ->
    let lower = lower t node in
    let rec down p =
      if p <= lower || Option.is_some (raised_opt t node p)
      then p
      else down (p - 1)
    in
    down (Int.max lower (Mode.Var.Node.upper (solver_node t node))))
;;

let create nodes ~floors ?(ceilings = []) () =
  let solver = Mode_node.Table.create () in
  List.iter nodes ~f:(fun node ->
    Hashtbl.set solver ~key:(of_solver node) ~data:node);
  let t =
    { solver
    ; floors = []
    ; ceilings = Mode_node.Table.create ()
    ; shared = Mode.Var.Node.Floors.create ()
    ; base = Mode_node.Table.create ()
    ; lowers = Mode_node.Table.create ()
    ; uppers = Mode_node.Table.create ()
    ; raises = Mode_node.Table.create ()
    }
  in
  (* A generic node's bound its scheme adds once a layout has pointers raises
     what it is below. *)
  let scheme_lowers =
    List.map nodes ~f:(fun node ->
      node, Mode.Var.Node.Floors.lower t.shared node)
  in
  let floors =
    List.map floors ~f:(fun (node, point) -> solver_node t node, point)
    @ scheme_lowers
  in
  match Mode.Var.Node.raised ~floors:t.shared floors with
  | None ->
    raise_s
      [%message
        "Mode_closure: the floors can't all be raised"
          (List.map floors ~f:(fun (n, p) -> of_solver n, p)
           : (Mode_node.t * int) list)]
  | Some raised ->
    let raised_all = Mode_node.Table.create () in
    List.iter raised ~f:(fun (n, point) ->
      Hashtbl.update raised_all (of_solver n) ~f:(function
        | None -> point
        | Some point' -> Int.max point point'));
    (* Drop any printing-only ceiling that the raised floors already exceed. *)
    List.iter ceilings ~f:(fun (node, max_point) ->
      let key = of_solver node in
      let floor_point =
        Hashtbl.find raised_all key |> Option.value ~default:0
      in
      if floor_point <= max_point
      then
        Hashtbl.update t.ceilings key ~f:(function
          | None -> max_point
          | Some existing -> Int.min existing max_point));
    let base = Mode_node.Table.create () in
    Hashtbl.iteri raised_all ~f:(fun ~key ~data ->
      if Hashtbl.mem t.solver key then Hashtbl.set base ~key ~data);
    { t with floors; base }
;;

let domain t node =
  List.range ~start:`exclusive (lower t node) ~stop:`inclusive (upper t node)
;;

let raised t x p =
  match raised_opt t x p with
  | Some raised -> raised
  | None ->
    raise_s
      [%message
        "Mode_closure: a raise beyond the upper bound"
          (x : Mode_node.t)
          (p : int)]
;;

(* [x]'s raise to [p], as the nodes raised and their points. *)
let raised_alist t x p = Hashtbl.to_alist (raised t x p)

let raise t x p y =
  if p <= lower t x
  then lower t y
  else (
    match Hashtbl.find (raised t x p) y with
    | Some point -> Int.max point (lower t y)
    | None -> lower t y)
;;

let reached t x =
  List.concat_map (domain t x) ~f:(fun p ->
    Hashtbl.to_alist (raised t x p)
    |> List.filter_map ~f:(fun (y, point) ->
      Option.some_if (point > lower t y) y))
  |> List.dedup_and_sort ~compare:Mode_node.compare
;;

let raise_many t seeds =
  Mode.Var.Node.raised
    ~floors:t.shared
    (List.map seeds ~f:(fun (n, p) -> solver_node t n, p) @ t.floors)
  |> Option.bind ~f:(fun raised ->
    if not (within_ceilings t raised)
    then None
    else (
      let table = Mode_node.Table.create () in
      List.iter raised ~f:(fun (n, point) ->
        Hashtbl.update table (of_solver n) ~f:(function
          | None -> point
          | Some point' -> Int.max point point'));
      Some
        (fun y ->
          Int.max (lower t y) (Hashtbl.find table y |> Option.value ~default:0))))
;;
