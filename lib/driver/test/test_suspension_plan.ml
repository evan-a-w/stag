open! Import

(* The plan of every coroutine literal of [source], outermost first. *)
let plans ?(binders = false) source =
  match Source_helpers.typecheck source with
  | None -> ()
  | Some checked ->
    let stamps = Stamp_counter.create () in
    let rec go (expr : Typed.Expr.t) =
      (match expr.desc with
       | Coroutine
           { id; arg; body; unboxed_closure; reached; instances; held; _ } ->
         let plan =
           Suspension_plan.create
             ~id
             ~arg
             ~body
             ~reached
             ~instances:
               (Typed.Expr.Instance_slot.held_idents_exn instances held)
             ~unboxed_closure
             ~stamps
             ~level:0
         in
         print_s (Suspension_plan.summary plan);
         if binders
         then (
           let bound =
             List.concat_map (Suspension_plan.blocks plan) ~f:(fun block ->
               block.params
               @ List.filter_map block.stmts ~f:(function
                 | Let { ident; _ }
                 | Let_mut { ident; _ }
                 | Let_binding { ident; _ } -> Some ident
                 | Drop _ -> None))
           in
           print_s
             [%message
               ""
                 ~binders:(List.length bound : int)
                 ~distinct:(Set.length (Typed.Ident.Set.of_list bound) : int)])
       | _ -> ());
      Typed.Expr.iter_children expr ~f:(fun _ child -> go child)
    in
    List.iter
      (Source_helpers.members checked)
      ~f:(fun (member : Typed.Toplevel.t) -> go member.body)
;;

let%expect_test "straight-line yields" =
  plans
    {|
let co = fun (a : int) =>
  let b = yield a in
  let c = yield (id b) in
  id a
|};
  [%expect
    {|
    ((blocks (b0 ($arg) (Match ((a) b1))) (b1 () (Suspend b2))
      (b2 ($resumed) (let b) (Suspend b3)) (b3 ($resumed) (let c) Return))
     (live (b2 (a)) (b3 (a))) (captures ()))
    |}]
;;

let%expect_test "a yielding local function and a match" =
  plans
    {|
let co = fun (n : int) =>
  let loop i =
    match eq i n with
    | true -> i
    | false -> let j = yield i in loop j
  in
  loop 0
|};
  [%expect
    {|
    ((blocks (b0 ($arg) (Match ((n) b1))) (b1 () (Jump b2))
      (b2 (i) (Match (() b3) (() b4))) (b3 () (Jump b5)) (b4 () (Suspend b6))
      (b5 ($matched) (Jump b7)) (b6 ($resumed) (let j) (Jump b2))
      (b7 ($returned) Return))
     (live (b6 (n))) (captures ()))
    |}]
;;

let%expect_test "yield_from, a handler and a mutable local" =
  plans
    {|
exception E
let co = fun (x : int) =>
  let mut child = fun (y : int) => yield y; y in
  let mut total = x in
  match yield_from (&child) x with
  | r -> total <- r; total
  | exception E -> total
|};
  [%expect
    {|
    ((blocks (b0 ($arg) (Match ((x) b1)))
      (b1 () (let_mut child) (let_mut total) (Jump b4)) (b2 () (Jump b8))
      (b3 () (Jump b8)) (b4 () (Jump b5) (handlers (b3)))
      (b5 ($arg) (Match (($yielded) b6) (($returned) b7)) (handlers (b3)))
      (b6 () (Suspend b5) (handlers (b3)))
      (b7 () (Match ((r) b2)) (handlers (b3))) (b8 ($matched) Return))
     (live (b5 (child total))) (captures ()))
    ((blocks (b0 ($arg) (Match ((y) b1))) (b1 () (Suspend b2))
      (b2 ($resumed) drop Return))
     (live (b2 (y))) (captures ()))
    |}]
;;

let%expect_test "a helper inlined twice binds idents of its own each time" =
  plans
    ~binders:true
    {|
let co = fun (x : int) =>
  let twice y = (let a = yield y in a) in
  let first = twice x in
  twice first
|};
  [%expect
    {|
    ((blocks (b0 ($arg) (Match ((x) b1))) (b1 () (Jump b2)) (b2 (y) (Suspend b3))
      (b3 ($resumed) (let a) (Jump b4)) (b4 ($returned) (let first) (Jump b5))
      (b5 (y) (Suspend b6)) (b6 ($resumed) (let a) (Jump b7))
      (b7 ($returned) Return))
     (live (b3 ()) (b6 ())) (captures ()))
    ((binders 10) (distinct 10))
    |}]
;;

let%expect_test "a yielded-from place's operands are bound once" =
  plans
    {|
let co (ps : array[ptr[(unit =[int]=> int)['k]]]) = fun (_ : unit) =>
  yield_from (&ps.[Array.length ps].*) ()
|};
  [%expect
    {|
    ((blocks (b0 ($arg) (Match (() b1))) (b1 () (let $t) (Jump b2))
      (b2 ($arg) (Match (($yielded) b3) (($returned) b4))) (b3 () (Suspend b2))
      (b4 () Return))
     (live (b2 ($t))) (captures (ps)))
    |}]
;;
