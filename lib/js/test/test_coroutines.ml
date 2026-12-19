open! Import
open Test_helpers

let%expect_test "yield, bidirectional resume, yielding local tail-recursive \
                 lets"
  =
  check_same
    {|
let gen n = fun (init_step : int) =>
  let loop i step_size =
    match Int.lt i n with
    | true ->
      let delta = yield i in
      loop (Int.add i delta) delta
    | false -> "finished"
  in
  loop 0 init_step

let _ =
  let mut c = gen 10 in
  let go step_size =
    match resume (&c) step_size with
    | Yield v ->
      print_endline (String.append "Y:" (Int.to_string v));
      go (Int.add step_size 1)
    | Return s ->
      print_endline (String.append "R:" s)
  in
  go 1;
  (* Bidirectional summer coroutine *)
  let summer = fun (first : int) =>
    let loop total =
      let next = yield total in
      match Int.equal next 0 with
      | true -> total
      | false -> loop (Int.add total next)
    in
    loop first
  in
  let mut s = summer in
  let show st =
    match st with
    | Yield n -> print_endline (String.append "y:" (Int.to_string n))
    | Return n -> print_endline (String.append "r:" (Int.to_string n))
  in
  show (resume (&s) 10);
  show (resume (&s) 5);
  show (resume (&s) 7);
  show (resume (&s) 0)
|};
  [%expect
    {|
    Y:0
    Y:2
    Y:5
    Y:9
    R:finished
    y:10
    y:15
    y:22
    r:22
    |}]
;;

let%expect_test "yield_from runs child coroutine to completion" =
  check_same
    {|
let count from upto = fun (_ : unit) =>
  let loop i =
    match Int.lt i upto with
    | true -> yield i; loop (Int.add i 1)
    | false -> Int.mul i 10
  in
  loop from

let combined = fun (_ : unit) =>
  let a = yield_from (count 1 4) () in
  yield 100;
  let b = yield_from (count 5 7) () in
  Int.add a b

let _ =
  let mut c = combined in
  let go _ =
    match resume (&c) () with
    | Yield n -> print_endline (Int.to_string n); go ()
    | Return r -> print_endline (String.append "ret:" (Int.to_string r))
  in
  go ()
|};
  [%expect {|
    1
    2
    3
    100
    5
    6
    ret:110
    |}]
;;

let%expect_test "exception handlers across yield, escaping exception -> Done, \
                 Coroutine_done & Coroutine_running"
  =
  check_same
    {|
exception Stop of int

let with_handler = fun (_ : int) =>
  match
    let _ = yield 1 in
    let x = yield 2 in
    match Int.lt x 0 with
    | true -> raise (Stop x)
    | false -> Int.mul x 10
  with
  | v -> v
  | exception Stop n ->
    let _ = yield 999 in
    Int.neg n

let escaping = fun (_ : unit) =>
  yield 1;
  raise (Failure "oops");
  0

let attempts : ptr[list[unit -> unit]] = Ptr.make []

let run_all (fs : list[unit -> unit]) =
  match fs with
  | [] -> ()
  | Cons *(f, fs) -> f (); run_all fs

let reentrant_co = fun (_ : unit) =>
  run_all attempts.*;
  yield 1;
  2

let attempt (what : string) (f : unit -> unit) =
  match f () with
  | () -> print_endline (String.append what ": ok")
  | exception Coroutine_running ->
    print_endline (String.append what ": Coroutine_running")

let _ =
  let mut c = with_handler in
  let show st =
    match st with
    | Yield n -> print_endline (String.append "Y:" (Int.to_string n))
    | Return n -> print_endline (String.append "R:" (Int.to_string n))
  in
  show (resume (&c) 0);
  show (resume (&c) 0);
  show (resume (&c) (-7));
  show (resume (&c) 0);
  (* Resuming after Done raises Coroutine_done *)
  (match resume (&c) 0 with
   | _ -> print_endline "WRONG"
   | exception Coroutine_done -> print_endline "done_caught");
  (* Escaping exception transitions frame to Done *)
  let mut e = escaping in
  show (resume (&e) ());
  (match resume (&e) () with
   | _ -> print_endline "WRONG"
   | exception Failure msg -> print_endline (String.append "esc:" msg));
  (match resume (&e) () with
   | _ -> print_endline "WRONG"
   | exception Coroutine_done -> print_endline "esc_now_done");
  (* Re-entrant resume / copy / free raises Coroutine_running *)
  let rc = Ptr.make reentrant_co in
  attempts.* <-
    [ (fun _ -> attempt "resume" (fun _ -> match resume rc () with | _ -> ()))
    ; (fun _ -> attempt "copy" (fun _ -> free (copy rc.*)))
    ; (fun _ -> attempt "free" (fun _ -> free rc.*))
    ];
  show (resume rc ())
|};
  [%expect
    {|
    Y:1
    Y:2
    Y:999
    R:7
    done_caught
    Y:1
    esc:oops
    esc_now_done
    resume: Coroutine_running
    copy: Coroutine_running
    free: Coroutine_running
    Y:1
    |}]
;;

let%expect_test "unboxed closures (=>>)" =
  check_same
    {|
let make_adder k = fun (x : int) =>> Int.add k x

let apply_twice {F : Fn_mut with type arg = int with type ret = int}
    (f : ptr[F.t] @ local) x =
  F.call f (F.call f x)

let _ =
  let mut f = make_adder 10 in
  print_endline (Int.to_string (call (&f) 5));
  print_endline (Int.to_string (call (&f) 20));
  print_endline (Int.to_string (apply_twice (&f) 3))
|};
  [%expect {|
    15
    30
    23
    |}]
;;

let%expect_test "Copy & Free of suspended coroutine frames (multi-shot \
                 divergence)"
  =
  check_same
    {|
let stateful = fun (init : int) =>
  let mut acc = init in
  let a = yield acc in
  acc <- Int.add acc a;
  let b = yield acc in
  acc <- Int.add acc b;
  acc

let _ =
  let mut c1 = stateful in
  (match resume (&c1) 10 with
   | Yield n -> print_endline (String.append "start:" (Int.to_string n))
   | Return _ -> ());
  (* Fork suspended coroutine into an independent copy *)
  let mut c2 = copy c1 in
  (* Advance c1 with +5, +100 *)
  (match resume (&c1) 5 with
   | Yield n -> print_endline (String.append "c1_y:" (Int.to_string n))
   | Return _ -> ());
  (match resume (&c1) 100 with
   | Yield _ -> ()
   | Return n -> print_endline (String.append "c1_r:" (Int.to_string n)));
  (* Advance c2 with +1000, +2000 — must NOT see c1's mutations *)
  (match resume (&c2) 1000 with
   | Yield n -> print_endline (String.append "c2_y:" (Int.to_string n))
   | Return _ -> ());
  (match resume (&c2) 2000 with
   | Yield _ -> ()
   | Return n -> print_endline (String.append "c2_r:" (Int.to_string n)));
  (* Free a suspended frame *)
  let mut c3 = stateful in
  let _ = resume (&c3) 1 in
  free c3;
  print_endline "freed"
|};
  [%expect
    {|
    start:10
    c1_y:15
    c1_r:115
    c2_y:1010
    c2_r:3010
    freed
    |}]
;;

let%expect_test "coroutine block with two matches and local sharing top-level \
                 name"
  =
  check_same
    {|
let helper x = Int.add x 100

let co = fun (n : int) =>
  let a =
    match Int.gt n 0 with
    | true -> 10
    | false -> 20
  in
  let b =
    match Int.equal (Int.rem n 2) 0 with
    | true -> 1
    | false -> 2
  in
  let from_top = helper (Int.add a b) in
  let k = yield from_top in
  let helper = Int.mul k 3 in
  Int.add from_top helper

let _ =
  let mut c = co in
  (match resume (&c) 4 with
   | Yield v -> print_endline (Int.to_string v)
   | Return _ -> ());
  (match resume (&c) 7 with
   | Yield _ -> ()
   | Return v -> print_endline (Int.to_string v))
|};
  [%expect {|
    111
    132
    |}]
;;

let%expect_test "coroutine Free order matches Treewalk (captures before live \
                 locals)"
  =
  check_same
    {|
type tracked = { tag : string }

implicit module Free_tracked : Free with type t = tracked = struct
  type t = tracked
  let free x = print_endline (String.append "free:" x.tag)
end

let make_co (cap : tracked) = fun (_ : unit) =>
  let live = { tag = "live_local" } in
  let _ = yield () in
  (cap, live)

let _ =
  let mut c = make_co { tag = "captured" } in
  let _ = resume (&c) () in
  free c
|};
  [%expect {|
    free:captured
    free:live_local
    |}]
;;

let%expect_test "a wildcard let of a value after a yield" =
  check_same
    {|
let mk (n : int) : (unit =[int]=> int)[_] =
  fun (_ : unit) =>
    let x = n in
    yield x;
    let _ = 0 in
    yield (Int.add x 1);
    x

let _ =
  let mut c = mk 5 in
  let show _ =
    match resume (&c) () with
    | Yield v -> print_endline (String.append "yield " (Int.to_string v))
    | Return v -> print_endline (String.append "return " (Int.to_string v))
  in
  show ();
  show ();
  show ()
|};
  [%expect {|
    yield 5
    yield 6
    return 5
    |}]
;;
