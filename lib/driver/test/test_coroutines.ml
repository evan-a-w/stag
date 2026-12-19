open! Import

let run source = File_check.check ~run:true source

let%expect_test "a generator" =
  run
    {|
let gen (n : int) = fun (_ : unit) =>
  let loop i =
    match Int.lt i n with
    | true -> let _ = yield i in loop (Int.add i 1)
    | false -> "done"
  in
  loop 0

let main _ =
  let mut c = gen 3 in
  let go _ =
    match resume (&c) () with
    | Yield i -> print_endline (Int.to_string i); go ()
    | Return s -> print_endline s
  in
  go ()

let _ = main ()
|};
  [%expect
    {|
    module A : sig
      val gen : int -> (unit =[int]=> string)[<coroutine at a.stag:2:20-8:8>]
      val main : 'a -> unit
      val _ : unit
    end
    --- output ---
    0
    1
    2
    done
    |}]
;;

let%expect_test "bidirectional yield: each resume's argument is the yield's \
                 value"
  =
  run
    {|
let summer = fun (first : int) =>
  let loop total =
    let next = yield total in
    match Int.equal next 0 with
    | true -> total
    | false -> loop (Int.add total next)
  in
  loop first

let show (s : step[int, int]) =
  match s with
  | Yield i -> print_endline (String.append "yield " (Int.to_string i))
  | Return i -> print_endline (String.append "return " (Int.to_string i))

let _ =
  let mut c = summer in
  show (resume (&c) 1);
  show (resume (&c) 2);
  show (resume (&c) 3);
  show (resume (&c) 0)
|};
  [%expect
    {|
    module A : sig
      val summer : (int =[int]=> int)[<coroutine at a.stag:2:13-9:12>]
      val show : step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    yield 1
    yield 3
    yield 6
    return 6
    |}]
;;

let%expect_test "yield_from runs a child to completion" =
  run
    {|
let count (from : int) (upto : int) = fun (_ : unit) =>
  let loop i =
    match Int.lt i upto with
    | true -> yield i; loop (Int.add i 1)
    | false -> Int.mul i 10
  in
  loop from

let both = fun (_ : unit) =>
  let a = yield_from (count 0 2) () in
  let mut inner = count 5 7 in
  let b = yield_from (&inner) () in
  Int.add a b

let _ =
  let mut c = both in
  let go _ =
    match resume (&c) () with
    | Yield i -> print_endline (Int.to_string i); go ()
    | Return s -> print_endline (String.append "return " (Int.to_string s))
  in
  go ()
|};
  [%expect
    {|
    module A : sig
      val count : int -> int -> (unit =[int]=> int)[<coroutine at a.stag:2:38-8:11>]
      val both : (unit =[int]=> int)[<coroutine at a.stag:10:11-14:13>]
      val _ : unit
    end
    --- output ---
    0
    1
    5
    6
    return 90
    |}]
;;

let%expect_test "an unboxed closure yields its body's value each resume" =
  run
    {|
let _ =
  let mut total = 0 in
  let mut add = fun (n : int) =>> (total <- Int.add total n; total) in
  let get (s : step[int, never]) =
    match s with
    | Yield i -> i
  in
  print_endline (Int.to_string (get (resume (&add) 3)));
  print_endline (Int.to_string (get (resume (&add) 4)))
|};
  [%expect
    {|
    module A : sig
      val _ : unit
    end
    --- output ---
    3
    7
    |}]
;;

let%expect_test "done, running, and escaping exceptions" =
  run
    {|
let once = fun (_ : unit) => (match false with | true -> yield 0 | false -> ()); 1

let raises = fun (_ : unit) =>
  yield 1;
  raise (Failure "boom")

let report (f : unit -> string) =
  print_endline (match f () with | s -> s | exception Coroutine_done -> "Coroutine_done" | exception Coroutine_running -> "Coroutine_running" | exception Failure m -> String.append "Failure " m)

let _ =
  let mut c = once in
  report (fun _ -> match resume (&c) () with | Yield _ -> "yield" | Return _ -> "return");
  report (fun _ -> match resume (&c) () with | Yield _ -> "yield" | Return _ -> "return");
  let mut r = raises in
  report (fun _ -> match resume (&r) () with | Yield _ -> "yield" | Return _ -> "return");
  report (fun _ -> match resume (&r) () with | Yield _ -> "yield" | Return _ -> "return");
  report (fun _ -> match resume (&r) () with | Yield _ -> "yield" | Return _ -> "return")
|};
  [%expect
    {|
    module A : sig
      val once : (unit =[int]=> int)[<coroutine at a.stag:2:11-82>]
      val raises : (unit =[int]=> 'a)[<coroutine at a.stag:4:13-6:24>]
      val report : (unit -> string) -> unit
      val _ : unit
    end
    --- output ---
    return
    Coroutine_done
    yield
    Failure boom
    Coroutine_done
    |}]
;;

let%expect_test "an exception handler is kept across a yield" =
  run
    {|
let guarded = fun (_ : unit) =>
  match (yield 1; raise (Failure "inside"); 0) with
  | n -> n
  | exception Failure m -> print_endline (String.append "caught " m); 7

let _ =
  let mut c = guarded in
  (match resume (&c) () with
   | Yield i -> print_endline (String.append "yield " (Int.to_string i))
   | Return _ -> ());
  match resume (&c) () with
  | Yield _ -> ()
  | Return i -> print_endline (String.append "return " (Int.to_string i))
|};
  [%expect
    {|
    module A : sig
      val guarded : (unit =[int]=> int)[<coroutine at a.stag:2:14-5:71>]
      val _ : unit
    end
    --- output ---
    yield 1
    caught inside
    return 7
    |}]
;;

let%expect_test "nothing local to the body is live across a yield" =
  run
    {|
let bad = fun (_ : unit) =>
  let x @ local = Ptr.make 1 in
  yield 0;
  x.*
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-9:
    4 |   yield 0;
          ^^^^^^^
    Error: This is local, because it is annotated local (at a.stag:3:10-15), but must be at most global, because x is live across this suspension of the coroutine (at a.stag:4:2-9)
    |}];
  run
    {|
let bad_borrow = fun (_ : unit) =>
  let mut x = 1 in
  let p = &x in
  yield 0;
  p.*
|};
  [%expect
    {|
    File "a.stag", line 5, characters 2-9:
    5 |   yield 0;
          ^^^^^^^
    Error: This is local, because it is the address of x, which may be in its region (at a.stag:4:10-12), then it is the address of x (at a.stag:4:10-12), but must be at most global, because p is live across this suspension of the coroutine (at a.stag:5:2-9)
    |}];
  run
    {|
let ok = fun (_ : unit) =>
  let mut x = 1 in
  let p = &x in
  let v = p.* in
  yield v;
  x
|};
  [%expect
    {|
    module A : sig
      val ok : (unit =[int]=> int)[<coroutine at a.stag:2:9-7:3>]
    end
    --- output ---
    |}]
;;

let%expect_test "a frame may not hold itself by value" =
  run
    {|
let make (_ : unit) = fun (_ : unit) =>
  let mut inner = make () in
  yield 0;
  yield_from (&inner) ()
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-9:
    4 |   yield 0;
          ^^^^^^^
    Error: This coroutine's frame would contain itself: `inner`, of type (unit =[int]=> 'a)[<coroutine at a.stag:2:22-5:24>], is live across a suspension and holds the coroutine by value. Keep it behind a `box` or `ptr`
    |}];
  run
    {|
let make (_ : unit) = fun (_ : unit) =>
  let inner = Box.make (make ()) in
  yield 0;
  let _ = inner in
  1
|};
  [%expect
    {|
    module A : sig
      val make : unit -> (unit =[int]=> int)[<coroutine at a.stag:2:22-6:3>]
    end
    --- output ---
    |}]
;;

let%expect_test "a user combinator: fuse" =
  run
    {|
type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

(* Holds its coroutines by value: of sized types, its parameters. *)
implicit module Fuse_co
  ['a, 'b]
  {A : Coroutine with type t = 'a}
  {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse['a, 'b]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse['a, 'b]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    match c.*.in_second with
    | false ->
      (match A.resume (&c.*.a) x with
       | Yield y -> Yield y
       | Return _ ->
         c.*.in_second <- true;
         B.resume (&c.*.b) x)
    | true -> B.resume (&c.*.b) x
end

let count (from : int) (upto : int) = fun (_ : unit) =>
  let loop i =
    match Int.lt i upto with
    | true -> yield i; loop (Int.add i 1)
    | false -> "end"
  in
  loop from

let outer = fun (_ : unit) =>
  let mut f = { a = count 0 2; b = count 10 12; in_second = false } in
  let r = yield_from (&f) () in
  print_endline (String.append "fused returned " r);
  0

let _ =
  let mut f = { a = count 0 2; b = count 5 7; in_second = false } in
  let show (s : step[int, string]) =
    match s with
    | Yield i -> print_endline (Int.to_string i)
    | Return s -> print_endline s
  in
  show (resume (&f) ());
  show (f ());
  show (f ());
  show (f ());
  show (f ());
  let mut o = outer in
  let go _ =
    match o () with
    | Yield i -> print_endline (Int.to_string i); go ()
    | Return n -> print_endline (Int.to_string n)
  in
  go ()
|};
  [%expect
    {|
    module A : sig
      type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }
      implicit module Fuse_co ['a, 'b] {A : Coroutine with type t = 'a} {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield} : Coroutine with type t = fuse['a, 'b] with type arg = A.arg with type yield = A.yield with type ret = B.ret
      val count : int -> int -> (unit =[int]=> string)[<coroutine at a.stag:30:38-36:11>]
      val outer : (unit =[int]=> int)[<coroutine at a.stag:38:12-42:3>]
      val _ : unit
    end
    --- output ---
    0
    1
    5
    6
    end
    0
    1
    10
    11
    fused returned end
    0
    |}]
;;

let%expect_test "overloaded application" =
  run
    {|
let apply f x = f x
let twice (f : int -> int) = f (f 1)

let _ =
  let mut total = 0 in
  let mut add = fun (n : int) =>> (total <- Int.add total n; total) in
  let _ = add 3 in
  print_endline (Int.to_string (add 4));
  let mut co = fun (n : int) => (let m = yield n in Int.add m 1) in
  (match co 4 with
   | Yield n -> print_endline (String.append "yield " (Int.to_string n))
   | Return _ -> ());
  let p = &co in
  (match p 10 with
   | Yield _ -> ()
   | Return n -> print_endline (String.append "return " (Int.to_string n)));
  print_endline (Int.to_string (apply (fun x -> Int.add x 1) 1));
  print_endline (Int.to_string (twice (fun x -> Int.mul x 3)))
|};
  [%expect
    {|
    module A : sig
      val apply : ('a -> 'b) -> 'a -> 'b
      val twice : (int -> int) -> int
      val _ : unit
    end
    --- output ---
    7
    yield 4
    return 11
    2
    9
    |}];
  run {|let x = 1 2|};
  [%expect
    {|
    File "a.stag", line 1, characters 8-9:
    1 | let x = 1 2
                ^
    Error: This expression has type int, which is not a function nor callable: it cannot be applied
    |}];
  run
    {|
let f _ =
  let co = fun (n : int) => (let m = yield n in Int.add m 1) in
  co 4
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-4:
    4 |   co 4
          ^^
    Error: `co`, of type (int =[int]=> int)[<coroutine at a.stag:3:11-60>], changes as it is called, but it is immutable: bind it with `let mut` to call it
    |}]
;;

let%expect_test "generic callables" =
  run
    {|
let sum3 {F : Fn_mut with type arg = int with type ret = int} (f : ptr[F.t] @ local) =
  let a = call f 1 in
  let b = call f 2 in
  let c = call f 3 in
  Int.add a (Int.add b c)

let _ =
  let mut double = fun (x : int) -> Int.mul x 2 in
  print_endline (Int.to_string (sum3 (&double)));
  let mut acc = 0 in
  let mut running = fun (x : int) =>> (acc <- Int.add acc x; acc) in
  print_endline (Int.to_string (sum3 (&running)))
|};
  [%expect
    {|
    module A : sig
      val sum3 : {F : Fn_mut with type arg = int with type ret = int} -> ptr[F.t] @ local -> int
      val _ : unit
    end
    --- output ---
    12
    10
    |}]
;;

let%expect_test "copying a frame forks it" =
  run
    {|
let counter (start : int) = fun (_ : unit) =>
  let loop i = yield i; loop (Int.add i 1) in
  loop start

let show (s : step[int, 'a]) =
  match s with
  | Yield i -> print_endline (Int.to_string i)
  | Return _ -> print_endline "return"

let _ =
  let mut a = counter 0 in
  show (a ());
  show (a ());
  let mut b = copy a in
  show (a ());
  show (a ());
  show (b ());
  free b
|};
  [%expect
    {|
    module A : sig
      val counter : int -> (unit =[int]=> 'a)[<coroutine at a.stag:2:28-4:12>]
      val show : step[int, 'a] -> unit
      val _ : unit
    end
    --- output ---
    0
    1
    2
    3
    2
    |}]
;;

let%expect_test "copying a frame inside yield_from and a handler" =
  run
    {|
let inner = fun (_ : unit) => yield 1; yield 2; 3

let outer = fun (_ : unit) =>
  let mut c = inner in
  match (let r = yield_from (&c) () in yield r; raise (Failure "boom")) with
  | n -> n
  | exception Failure m -> print_endline (String.append "caught " m); 0

let show (s : step[int, int]) =
  match s with
  | Yield i -> print_endline (String.append "yield " (Int.to_string i))
  | Return i -> print_endline (String.append "return " (Int.to_string i))

let _ =
  let mut a = outer in
  show (a ());
  let mut b = copy a in
  show (a ());
  show (a ());
  show (a ());
  print_endline "-- fork --";
  show (b ());
  show (b ());
  show (b ())
|};
  [%expect
    {|
    module A : sig
      val inner : (unit =[int]=> int)[<coroutine at a.stag:2:12-49>]
      val outer : (unit =[int]=> int)[<coroutine at a.stag:4:12-8:71>]
      val show : step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    yield 1
    yield 2
    yield 3
    caught boom
    return 0
    -- fork --
    yield 2
    yield 3
    caught boom
    return 0
    |}]
;;

let%expect_test "a suspended recursive initialiser prevents automatic Copy" =
  run
    {|
let f _ =
  let mut co = fun (_ : int) =>
    let p = ((yield 1), fun (n : int) -> match n with 0 -> 0 | _ -> (match p with (x, h) -> Int.add x (h (Int.sub n 1)))) in
    (match p with (_, h) -> h 2)
  in
  copy co
|};
  [%expect
    {|
    File "a.stag", line 7, characters 2-6:
    7 |   copy co
          ^^^^
    Error: No implicit `Copy` for (int =[int]=> int)[<coroutine at a.stag:3:15-5:32>]: the coroutine can suspend while initialising a recursive value whose closures share its unfinished cell
    |}]
;;

let%expect_test "a destructor cannot invoke a closure over an unfinished cell" =
  let check h =
    run
      (sprintf
         {|
type thunk = { run : int -> int }
type pair = { h : thunk; x : int }
implicit module Thunk : Free with type t = thunk = struct
  type t = thunk
  let free (t : t @ local) = print_endline (Int.to_string (t.run 1))
end
let make = fun (i : int) =>
  let p = { h = %s; x = yield 1 } in
  p.h.run 3
let _ =
  let mut c = make in
  (match resume (&c) 0 with Yield _ -> () | Return _ -> ());
  free c
|}
         h)
  in
  check "{ run = fun (n : int) -> Int.add n p.x }";
  [%expect
    {|
    File "a.stag", line 14, characters 2-6:
    14 |   free c
           ^^^^
    Error: No implicit `Free` for (int =[int]=> int)[<coroutine at a.stag:8:11-10:11>]: freeing a value held by the coroutine could access an unfinished recursive cell
    |}];
  check
    "(match i with 0 -> { run = fun (n : int) -> Int.add n p.x } | _ -> let _ \
     = yield 0 in { run = fun n -> n })";
  [%expect
    {|
    File "a.stag", line 14, characters 2-6:
    14 |   free c
           ^^^^
    Error: No implicit `Free` for (int =[int]=> int)[<coroutine at a.stag:8:11-10:11>]: freeing a value held by the coroutine could access an unfinished recursive cell
    |}]
;;

let%expect_test "frames without Copy" =
  run
    {|
let f _ =
  let mut n = 0 in
  let mut co = fun (_ : unit) => (n <- Int.add n 1; yield n; 0) in
  copy co
|};
  [%expect
    {|
    File "a.stag", line 5, characters 2-6:
    5 |   copy co
          ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<coroutine at a.stag:4:15-63>]: the coroutine captures a `let mut` from outside, whose cell a copy would share
    |}];
  run
    {|
let f (p : ptr[int]) =
  let mut co = fun (_ : unit) => (yield 0; p.*) in
  copy co
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-6:
    4 |   copy co
          ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<coroutine at a.stag:3:15-47>]: in what the frame holds (1): raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`)
    |}]
;;

let%expect_test "a type-erased runner over an abstract frame" =
  run
    {|
module type Runner = sig
  type k
  val mut co : (unit =[int]=> bool)[k]
  val step : ptr[(unit =[int]=> bool)[k]] @ local -> step[int, bool]
  val snapshot : ptr[(unit =[int]=> bool)[k]] @ local -> box[(unit =[int]=> bool)[k]]
  val restore : ptr[(unit =[int]=> bool)[k]] @ local -> box[(unit =[int]=> bool)[k]] -> unit
  val drop : box[(unit =[int]=> bool)[k]] -> unit
end

let runner {C : Copy with type t = (unit =[int]=> bool)['k]} (co : C.t)
  : (module Runner) =
  (module struct
    let mut co = co
    let step (c : ptr[C.t] @ local) = c ()
    let snapshot (c : ptr[C.t] @ local) = Box.make (copy c.*)
    let restore (dst : ptr[C.t] @ local) (src : box[C.t]) =
      free dst.*;
      dst.* <- copy src.*
    let drop (c : box[C.t]) = free c.*
  end : Runner)

let make (limit : int) =
  runner
    (fun (_ : unit) =>
      let loop i =
        match Int.equal i limit with
        | true -> true
        | false -> yield i; loop (Int.add i 1)
      in
      loop 0)

let show (s : step[int, bool]) =
  match s with
  | Yield i -> print_endline (Int.to_string i)
  | Return _ -> print_endline "done"

let drive (r : (module Runner)) =
  let module R = (val r) in
  show (R.step (&R.co));
  let saved = R.snapshot (&R.co) in
  show (R.step (&R.co));
  show (R.step (&R.co));
  print_endline "-- restored --";
  R.restore (&R.co) saved;
  show (R.step (&R.co));
  show (R.step (&R.co));
  R.restore (&R.co) saved;
  show (R.step (&R.co));
  R.drop saved

let _ = drive (make 2)
|};
  [%expect
    {|
    module A : sig
      module type Runner = sig
        type k
        val mut co : (unit =[int]=> bool)[k]
        val step : ptr[(unit =[int]=> bool)[k]] @ local -> step[int, bool]
        val snapshot : ptr[(unit =[int]=> bool)[k]] @ local -> box[(unit =[int]=> bool)[k]]
        val restore : ptr[(unit =[int]=> bool)[k]] @ local -> @(local) box[(unit =[int]=> bool)[k]] -> unit
        val drop : box[(unit =[int]=> bool)[k]] -> unit
      end
      val runner : {C : Copy with type t = (unit =[int]=> bool)['a]} -> (unit =[int]=> bool)['a] -> (module Runner)
      val make : int -> (module Runner)
      val show : step[int, bool] -> unit
      val drive : (module Runner) -> unit
      val _ : unit
    end
    --- output ---
    0
    1
    done
    -- restored --
    1
    done
    1
    |}]
;;

let%expect_test "a package's abstract type is what its values give it" =
  run
    {|
module type S = sig
  type k
  val co : (unit =[int]=> int)[k]
end
module M : S = struct
  let co = fun (_ : unit) => 1
end
let p = (module struct let co = fun (_ : unit) => 2 end : S)
let f {C : Copy} (x : C.t) = (module struct let co = fun (_ : unit) => 2 end : S)
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type k
        val co : (unit =[int]=> int)[k]
      end
      module M : sig
        val co : (unit =[int]=> int)[k]
      end
      val p : (module S)
      val f : {C : Copy} -> C.t -> (module S)
    end
    --- output ---
    |}]
;;

let%expect_test "a borrowed read: local results are not kept across a yield" =
  let source ~use =
    sprintf
      {|
let read_local (p : ptr[int])
  : (unit =[int]=> ptr[int] @ local read_only)[_] =
  fun (_ : unit) => yield 0; p

let a = Ptr.make 3
let b = Ptr.make 4

let total = fun (_ : unit) =>
  let x = yield_from (read_local a) () in
  %s

let _ =
  let mut t = total in
  let show s =
    match s with
    | Yield _ -> print_endline "yield"
    | Return n -> print_endline (Int.to_string n)
  in
  show (t ());
  show (t ());
  show (t ())
|}
      use
  in
  run
    (source
       ~use:
         {|let nonrec x = x.* in
  let y = yield_from (read_local b) () in
  Int.add x y.*|});
  [%expect
    {|
    module A : sig
      val read_local : ptr[int] -> (unit =[int]=> ptr[int] @ local read_only)[<coroutine at a.stag:4:2-30>]
      val a : ptr[int]
      val b : ptr[int]
      val total : (unit =[int]=> int)[<coroutine at a.stag:9:12-13:15>]
      val _ : unit
    end
    --- output ---
    yield
    yield
    7
    |}];
  run
    (source ~use:{|let y = yield_from (read_local b) () in
  Int.add x.* y.*|});
  [%expect
    {|
    File "a.stag", line 11, characters 10-38:
    11 |   let y = yield_from (read_local b) () in
                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is regional, because it is annotated local read_only (at a.stag:3:30-45), then it is what the coroutine run by [yield_from] returns (at a.stag:10:10-38), but must be at most global, because x is live across this suspension of the coroutine (at a.stag:11:10-38)
    |}]
;;

let%expect_test "a running frame is not resumed, copied or freed" =
  run
    {|
let attempts : ptr[list[unit -> unit]] = Ptr.make []

let run_all (fs : list[unit -> unit]) =
  match fs with
  | [] -> ()
  | Cons *(f, fs) -> f (); run_all fs

let co = fun (_ : unit) =>
  run_all attempts.*;
  yield 1;
  2

let attempt (what : string) (f : unit -> unit) =
  match f () with
  | () -> print_endline (String.append what ": ok")
  | exception Coroutine_running -> print_endline (String.append what ": Coroutine_running")

let _ =
  let c = Ptr.make co in
  attempts.* <-
    [ (fun _ -> attempt "resume" (fun _ -> match resume c () with | _ -> ()))
    ; (fun _ -> attempt "copy" (fun _ -> free (copy c.*)))
    ; (fun _ -> attempt "free" (fun _ -> free c.*))
    ];
  (match resume c () with
   | Yield n -> print_endline (Int.to_string n)
   | Return _ -> ());
  run_all attempts.*
|};
  [%expect
    {|
    module A : sig
      val attempts : ptr[list[unit -> unit]]
      val run_all : list[unit -> unit] -> unit
      val co : (unit =[int]=> int)[<coroutine at a.stag:9:9-12:3>]
      val attempt : string -> (unit -> unit) -> unit
      val _ : unit
    end
    --- output ---
    resume: Coroutine_running
    copy: Coroutine_running
    free: Coroutine_running
    1
    resume: ok
    copy: ok
    free: ok
    |}]
;;

let%expect_test "resuming an unsized abstract frame through a pointer" =
  run
    {|
module type Gen = sig
  type k : unsized
  val co : ptr[(unit =[int]=> unit)[k]]
end

let pack (n : int) : (module Gen) =
  (module struct
    let co = Ptr.make (fun (_ : unit) => yield n; yield (Int.add n 1); ())
  end : Gen)

let _ =
  let module G = (val pack 5) in
  let show s =
    match s with
    | Yield i -> print_endline (Int.to_string i)
    | Return () -> print_endline "done"
  in
  show (G.co ());
  show (resume G.co ());
  show (G.co ())
|};
  [%expect
    {|
    module A : sig
      module type Gen = sig
        type k : unsized
        val co : ptr[(unit =[int]=> unit)[k]]
      end
      val pack : int -> (module Gen)
      val _ : unit
    end
    --- output ---
    5
    6
    done
    |}]
;;

let%expect_test "a yielded-from place's operands are evaluated once" =
  run
    {|
let counter = Ptr.make 0

let tick (s : string) =
  print_endline s;
  counter.* <- Int.add counter.* 1

let child = fun (_ : unit) => yield 1; yield 2; 3

let cells = [| Ptr.make child; Ptr.make child |]

let get_ptr _ = tick "get_ptr"; Ptr.make child

let next_i _ = tick "next_i"; 1

let by_deref = fun (_ : unit) => yield_from (&(get_ptr ()).*) ()

let by_index = fun (_ : unit) => yield_from (&cells.[next_i ()].*) ()

let drain (name : string) (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append name (Int.to_string n))
  | Return n -> print_endline (String.append name (String.append " returned " (Int.to_string n)))

let _ =
  let mut a = by_deref in
  drain "deref " (a ());
  drain "deref " (a ());
  drain "deref " (a ());
  let mut b = by_index in
  drain "index " (b ());
  drain "index " (b ());
  drain "index " (b ())
|};
  [%expect
    {|
    module A : sig
      val counter : ptr[int]
      val tick : string -> unit
      val child : (unit =[int]=> int)[<coroutine at a.stag:8:12-49>]
      val cells : array[ptr[(unit =[int]=> int)[<coroutine at a.stag:8:12-49>]]]
      val get_ptr : 'a -> ptr[(unit =[int]=> int)[<coroutine at a.stag:8:12-49>]]
      val next_i : 'a -> int
      val by_deref : (unit =[int]=> int)[<coroutine at a.stag:16:15-64>]
      val by_index : (unit =[int]=> int)[<coroutine at a.stag:18:15-69>]
      val drain : string -> step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    get_ptr
    deref 1
    deref 2
    deref  returned 3
    next_i
    index 1
    index 2
    index  returned 3
    |}]
;;

let%expect_test "frames holding each other by value" =
  run
    {|
let a (_ : unit) = fun (_ : unit) =>
  let mut child = b () in
  yield_from (&child) ()

let b (_ : unit) = fun (_ : unit) =>
  let mut child = a () in
  yield_from (&child) ()
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-24:
    4 |   yield_from (&child) ()
          ^^^^^^^^^^^^^^^^^^^^^^
    Error: This coroutine's frame would contain itself: `child`, of type (unit =['a]=> 'b)[<coroutine at a.stag:6:19-8:24>], is live across a suspension and holds the coroutine by value. Keep it behind a `box` or `ptr`
    File "a.stag", line 8, characters 2-24:
    8 |   yield_from (&child) ()
          ^^^^^^^^^^^^^^^^^^^^^^
    Error: This coroutine's frame would contain itself: `child`, of type (unit =['a]=> 'b)[<coroutine at a.stag:2:19-4:24>], is live across a suspension and holds the coroutine by value. Keep it behind a `box` or `ptr`
    |}];
  run
    {|
let a (n : int) = fun (_ : unit) =>
  let child = Ptr.make (b (Int.sub n 1)) in
  match Int.equal n 0 with
  | true -> 0
  | false -> yield n; yield_from child ()

let b (n : int) = fun (_ : unit) =>
  let child = Box.make (a n) in
  yield_from (Ptr.make child.*) ()

let _ =
  let mut c = a 2 in
  let show s =
    match s with
    | Yield n -> print_endline (Int.to_string n)
    | Return n -> print_endline (String.append "return " (Int.to_string n))
  in
  show (c ());
  show (c ());
  show (c ())
|};
  [%expect
    {|
    module A : sig
      val a : int -> (unit =[int]=> int)[<coroutine at a.stag:2:18-6:41>]
      val b : int -> (unit =[int]=> int)[<coroutine at a.stag:8:18-10:34>]
      val _ : unit
    end
    --- output ---
    2
    1
    return 0
    |}]
;;

let%expect_test "an over-applied yielding local function" =
  run
    {|
let co = fun (x : int) =>
  let f x = (let _ = yield x in fun y -> Int.add x y) in
  f 1 2

let _ =
  let mut c = co in
  (match c 0 with
   | Yield n -> print_endline (Int.to_string n)
   | Return n -> print_endline (Int.to_string n));
  match c 0 with
  | Yield n -> print_endline (Int.to_string n)
  | Return n -> print_endline (String.append "returned " (Int.to_string n))
|};
  [%expect
    {|
    module A : sig
      val co : (int =[int]=> int)[<coroutine at a.stag:2:9-4:7>]
      val _ : unit
    end
    --- output ---
    1
    returned 3
    |}]
;;

let%expect_test "a yielding helper inlined twice" =
  run
    {|
let co = fun (x : int) =>
  let twice y = (let a = yield y in let b = yield a in Int.add a b) in
  let first = twice x in
  let second = twice first in
  Int.add first second

let _ =
  let mut c = co in
  let show s =
    match s with
    | Yield n -> print_endline (String.append "yield " (Int.to_string n))
    | Return n -> print_endline (String.append "return " (Int.to_string n))
  in
  show (c 1);
  show (c 10);
  show (c 20);
  show (c 100);
  show (c 200)
|};
  [%expect
    {|
    module A : sig
      val co : (int =[int]=> int)[<coroutine at a.stag:2:9-6:22>]
      val _ : unit
    end
    --- output ---
    yield 1
    yield 10
    yield 30
    yield 100
    return 330
    |}]
;;

let%expect_test "evaluation order around suspensions" =
  run
    {|
type r = { a : int; b : int; c : int }

let say (s : string) (n : int) = print_endline s; n

let pair (a : int) (b : int) = Int.add (Int.mul a 10) b

let apps = fun (_ : int) => pair (yield 1) (yield 2)

let record = fun (_ : int) =>
  let r = { a = say "a" 1; b = yield (say "b" 2); c = say "c" 3 } in
  Int.add r.a (Int.add r.b r.c)

let arr = fun (_ : int) =>
  let xs = [| 0; 0; 0 |] in
  xs.[say "index" 1] <- yield (say "value" 7);
  xs.[1]

let run_all (name : string) (c : ptr[(int =[int]=> int)['k]] @ local) =
  let go (i : int) =
    match c (say (String.append name " resume") i) with
    | Yield n -> print_endline (String.append "yield " (Int.to_string n)); go (Int.add i 1)
    | Return n -> print_endline (String.append "return " (Int.to_string n))
  in
  go 5 [@nontail]

let _ =
  let mut a = apps in
  run_all "apps" (&a);
  let mut r = record in
  run_all "record" (&r);
  let mut x = arr in
  run_all "arr" (&x)
|};
  [%expect
    {|
    module A : sig
      type r = { a : int; b : int; c : int }
      val say : string -> int -> int
      val pair : int -> int -> int
      val apps : (int =[int]=> int)[<coroutine at a.stag:8:11-52>]
      val record : (int =[int]=> int)[<coroutine at a.stag:10:13-12:31>]
      val arr : (int =[int]=> int)[<coroutine at a.stag:14:10-17:8>]
      val run_all : string -> ptr[(int =[int]=> int)['a]] @ local -> unit
      val _ : unit
    end
    --- output ---
    apps resume
    yield 1
    apps resume
    yield 2
    apps resume
    return 67
    record resume
    a
    b
    yield 2
    record resume
    c
    return 10
    arr resume
    index
    value
    yield 7
    arr resume
    return 6
    |}]
;;

let%expect_test "a frame's Copy and Free call those of what it holds" =
  run
    {|
type res = { id : int }

let copies = Ptr.make 0

implicit module Res_copy : Copy with type t = res = struct
  type t = res
  let free (r : res @ local) =
    print_endline (String.append "free " (Int.to_string r.id))
  let copy (r : res) =
    copies.* <- Int.add copies.* 1;
    print_endline (String.append "copy " (Int.to_string r.id));
    { id = Int.add r.id 100 }
end

let holder (n : int) = fun (_ : unit) =>
  let r = { id = n } in
  yield r.id;
  let inner = fun (_ : unit) => (let s = { id = Int.add n 1 } in yield s.id; s.id) in
  let mut c = inner in
  let got = yield_from (&c) () in
  Int.add r.id got

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = holder 1 in
  print_endline "-- copy at start";
  free (copy a);
  show (a ());
  print_endline "-- copy after the first yield";
  let mut b = copy a in
  show (b ());
  print_endline "-- copy inside yield_from";
  let mut c = copy b in
  show (c ());
  print_endline "-- free a suspended frame, then a done one";
  free b;
  free c;
  print_endline (String.append "copies " (Int.to_string copies.*))
|};
  [%expect
    {|
    module A : sig
      type res = { id : int }
      val copies : ptr[int]
      implicit module Res_copy : Copy with type t = res
      val holder : int -> (unit =[int]=> int)[<coroutine at a.stag:16:23-22:18>]
      val show : step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    -- copy at start
    yield 1
    -- copy after the first yield
    copy 1
    yield 2
    -- copy inside yield_from
    copy 101
    copy 2
    return 303
    -- free a suspended frame, then a done one
    free 101
    free 2
    copies 3
    |}]
;;

let%expect_test "a sealed frame has no Copy or Free" =
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_]
end = struct
  let make (n : int) = fun (_ : unit) => (let r = Box.make n in yield r.*; Int.add r.* 1)
end

module B : sig
  val make : int -> (unit =[int]=> int)[_]
end = struct
  let make = A.make
end

let _ =
  let mut a = B.make 5 in
  let show s =
    match s with
    | Yield n -> print_endline (Int.to_string n)
    | Return n -> print_endline (String.append "return " (Int.to_string n))
  in
  show (a ());
  let mut b = copy a in
  show (a ());
  show (b ());
  free b
|};
  [%expect
    {|
    File "a.stag", line 22, characters 14-18:
    22 |   let mut b = copy a in
                       ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<frame 0 of A.B.make>]: the coroutine's frame is sealed by a signature, which does not say it allows `Copy` (as `[_ : Copy]` would)
    File "a.stag", line 25, characters 2-6:
    25 |   free b
           ^^^^
    Error: No implicit `Free` for (unit =[int]=> int)[<frame 0 of A.B.make>]: the coroutine's frame is sealed by a signature, which does not say it allows `Free` (as `[_ : Free]` would)
    |}];
  (* As in another file, which sees only the interface. *)
  File_check.check_files
    [ ( "a.stag"
      , {|
let make (n : int) = fun (_ : unit) => yield n; Int.add n 1
|} )
    ; "a.stagi", {|val make : int -> (unit =[int]=> int)[_]|}
    ; "c.stag", {|let f _ = let mut a = A.make 5 in copy a|}
    ];
  [%expect
    {|
    File "c.stag", line 1, characters 34-38:
    1 | let f _ = let mut a = A.make 5 in copy a
                                          ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<frame 0 of A.make>]: the coroutine's frame is sealed by a signature, which does not say it allows `Copy` (as `[_ : Copy]` would)
    |}]
;;

let%expect_test "a frame sealed [_ : Copy] is copied as its implementation's" =
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
  val wrap : 'a -> (unit =[int]=> 'a)[_ : Copy]
  val freed : int -> (unit =[int]=> int)[_ : Free]
end = struct
  let make (n : int) = fun (_ : unit) => (let r = Box.make n in yield r.*; Int.add r.* 1)
  let wrap (x : 'a) = fun (_ : unit) => (yield 0; x)
  let freed (n : int) = fun (_ : unit) => (yield n; n)
end

(* Sealed again, through [A]'s seal. *)
module B : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
end = struct
  let make = A.make
end

let show s =
  match s with
  | Yield n -> print_endline (Int.to_string n)
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = B.make 5 in
  show (a ());
  let mut b = copy a in
  show (a ());
  show (b ());
  free b;
  let mut w = A.wrap "w" in
  let _ = w () in
  let mut w2 = copy w in
  (match w2 () with
   | Return s -> print_endline s
   | Yield _ -> ());
  free w;
  let mut f = A.freed 3 in
  show (f ());
  free f
|};
  [%expect
    {|
    module A : sig
      module A : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.A.make : Copy>]
        val wrap : 'a -> (unit =[int]=> 'a)[<frame 0 of A.A.wrap : Copy>]
        val freed : int -> (unit =[int]=> int)[<frame 0 of A.A.freed : Free>]
      end
      module B : sig
        val make : int -> (unit =[int]=> int)[<frame 0 of A.B.make : Copy>]
      end
      val show : step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    5
    return 6
    return 6
    w
    3
    |}];
  (* [_ : Free] allows freeing, not copying. *)
  run
    {|
module A : sig
  val freed : int -> (unit =[int]=> int)[_ : Free]
end = struct
  let freed (n : int) = fun (_ : unit) => (yield n; n)
end

let f _ = let mut a = A.freed 5 in copy a
|};
  [%expect
    {|
    File "a.stag", line 8, characters 35-39:
    8 | let f _ = let mut a = A.freed 5 in copy a
                                           ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<frame 0 of A.A.freed : Free>]: the coroutine's frame is sealed by a signature, which does not say it allows `Copy` (as `[_ : Copy]` would)
    |}];
  (* As in another file, which sees only the interface. *)
  File_check.check_files
    ~run:true
    [ ( "a.stag"
      , {|
let make (n : int) = fun (_ : unit) => (let r = Box.make n in yield r.*; Int.add r.* 1)
|}
      )
    ; "a.stagi", {|val make : int -> (unit =[int]=> int)[_ : Copy]|}
    ; ( "c.stag"
      , {|
let _ =
  let mut a = A.make 5 in
  let _ = a () in
  let mut b = copy a in
  match a (), b () with
  | Return x, Return y -> print_endline (Int.to_string (Int.add x y))
  | _ -> ()
|}
      )
    ];
  [%expect
    {|
    module A : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of A.make : Copy>]
    end
    module C : sig
      val _ : unit
    end
    --- output ---
    12
    |}]
;;

let%expect_test "a frame sealed [_ : Copy] must allow it" =
  (* Its implementation holds a closure across a suspension. *)
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Copy]
  val shared : int -> (unit =[int]=> int)[_ : Free]
end = struct
  let make (n : int) = fun (_ : unit) =>
    let f (x : int) = Int.add x n in
    yield 0;
    f 1
  let shared (n : int) = fun (_ : unit) => (yield n; n)
end
|};
  [%expect
    {|
    File "a.stag", line 3, characters 2-49:
    3 |   val make : int -> (unit =[int]=> int)[_ : Copy]
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The signature says the frame of make's coroutine type number 1 allows [Copy], but its implementation's frame does not: in what the frame holds (1): closures and code values have automatic `Free` but not automatic `Copy`
    |}];
  (* Only a signature says what users may do with a frame it seals, and only
     with one it gives. *)
  run {|
let id (c : (unit =[int]=> int)[_ : Copy]) = c
|};
  [%expect
    {|
    File "a.stag", line 2, characters 12-41:
    2 | let id (c : (unit =[int]=> int)[_ : Copy]) = c
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: A frame's ability, as in [(a =[y]=> r)[_ : Copy]], is only allowed in a signature, where it says what users may do with the frame it seals
    |}];
  run
    {|
module A : sig
  val run : (unit =[int]=> int)[_ : Copy] -> int
end = struct
  let run _ = 1
end
|};
  [%expect
    {|
    File "a.stag", line 3, characters 12-41:
    3 |   val run : (unit =[int]=> int)[_ : Copy] -> int
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: A frame's ability, as in [(a =[y]=> r)[_ : Copy]], is only allowed on a frame the signature seals: one its value gives, not one it takes
    |}];
  run
    {|
module A : sig
  val make : int -> (unit =[int]=> int)[_ : Clone]
end = struct
  let make (n : int) = fun (_ : unit) => (yield n; n)
end
|};
  [%expect
    {|
    File "a.stag", line 3, characters 44-49:
    3 |   val make : int -> (unit =[int]=> int)[_ : Clone]
                                                    ^^^^^
    Error: A sealed frame allows `Copy` or `Free`, not `Clone`
    |}]
;;

let%expect_test "an inferred interface says what a frame allows" =
  match
    Source_helpers.check_files
      [ ( "a.stag"
        , {|
let make (n : int) = fun (_ : unit) => (let r = Box.make n in yield r.*; Int.add r.* 1)
let wrap (x : 'a) = fun (_ : unit) => (yield 0; x)
let closure (n : int) = fun (_ : unit) =>
  let f (x : int) = Int.add x n in
  yield 0;
  f 1
let mut_cell (_ : unit) =
  let mut n = 0 in
  let c = fun (_ : unit) => (yield n; n <- 1; n) in
  c
|}
        )
      ]
  with
  | None -> ()
  | Some t ->
    print_string
      (Option.value_exn
         (Stag_driver.Interface_file.print
            (Source_helpers.checked t)
            ~path:[ "A" ]));
    [%expect
      {|
      default %apply.Stag.Sig.const_vals
      val make : int @ _ -> (unit @ _ =[int @ _]=> int @ _)[_ : Copy] @ _
      val wrap : 'a @ 'm0 -> (unit @ _ =[int @ _]=> 'a @ exclave('m0))[_ : Copy] @ exclave('m0)
      val closure : int @ _ -> (unit @ _ =[int @ _]=> int @ _)[_ : Free] @ _
      val mut_cell : unit @ _ -> (unit @ _ =[int @ _]=> int @ _)[_ : Free] @ _[>= nonportable]
      |}]
;;

let%expect_test "with type of an unsized type to an unsized variable" =
  run
    {|
module type S = sig
  type k : unsized
  val get : ptr[(unit =[int]=> unit)[k]] -> int
end

let use {M : S with type k = 'k} (p : ptr[(unit =[int]=> unit)['k]]) : int
  with 'k : unsized = M.get p
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type k : unsized
        val get : ptr[(unit =[int]=> unit)[k]] -> int
      end
      val use : {M : S with type k = 'a} -> ptr[(unit =[int]=> unit)['a]] -> int with 'a : unsized
    end
    --- output ---
    |}]
;;

let%expect_test "calling a callable place" =
  run
    {|
type holder['k] = { co : (unit =[int]=> int)['k] }

module type Gen = sig
  type k
  val mut co : (unit =[int]=> int)[k]
end

let gen (n : int) = fun (_ : unit) => yield n; yield (Int.add n 1); Int.add n 2

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (Int.to_string n)
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut r = { co = gen 0 } in
  show (r.co ());
  let p = Ptr.make (gen 10) in
  show (p.* ());
  show (p ());
  let mut c = gen 20 in
  show ((&c) ());
  let module R = (val (module struct let mut co = gen 30 end : Gen)) in
  show (R.co ());
  show (r.co ())
|};
  [%expect
    {|
    module A : sig
      type holder['a] = { co : (unit =[int]=> int)['a] }
      module type Gen = sig
        type k
        val mut co : (unit =[int]=> int)[k]
      end
      val gen : int -> (unit =[int]=> int)[<coroutine at a.stag:9:20-79>]
      val show : step[int, int] -> unit
      val _ : unit
    end
    --- output ---
    0
    10
    11
    20
    30
    1
    |}];
  run
    {|
let gen (n : int) = fun (_ : unit) => yield n; n
let mut top = gen 100
let f _ = top ()
|};
  [%expect
    {|
    File "a.stag", line 4, characters 10-13:
    4 | let f _ = top ()
                  ^^^
    Error: This has no address to take: only a local variable's address can be taken, not a toplevel's
    |}];
  run
    {|
type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

(* Holds its coroutines by value: of sized types, its parameters. *)
implicit module Fuse_co
  ['a, 'b]
  {A : Coroutine with type t = 'a}
  {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse['a, 'b]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse['a, 'b]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    match c.*.in_second with
    | false ->
      (match A.resume (&c.*.a) x with
       | Yield y -> Yield y
       | Return _ ->
         c.*.in_second <- true;
         B.resume (&c.*.b) x)
    | true -> B.resume (&c.*.b) x
end

let one (n : int) = fun (_ : unit) => yield n; n

let _ =
  let mut f = { a = one 1; b = one 2; in_second = false } in
  let show (s : step[int, int]) =
    match s with
    | Yield i -> print_endline (Int.to_string i)
    | Return n -> print_endline (String.append "return " (Int.to_string n))
  in
  show (f ());
  show (f ());
  show (f ())
|};
  [%expect
    {|
    module A : sig
      type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }
      implicit module Fuse_co ['a, 'b] {A : Coroutine with type t = 'a} {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield} : Coroutine with type t = fuse['a, 'b] with type arg = A.arg with type yield = A.yield with type ret = B.ret
      val one : int -> (unit =[int]=> int)[<coroutine at a.stag:30:20-48>]
      val _ : unit
    end
    --- output ---
    1
    2
    return 2
    |}]
;;

let%expect_test "a generic Fn_mut over an unsized frame" =
  run
    {|
module type Gen = sig
  type k : unsized
  val co : ptr[(unit =[int]=> unit)[k]]
end

let pack (n : int) : (module Gen) =
  (module struct
    let co = Ptr.make (fun (_ : unit) => yield n; yield (Int.add n 1); ())
  end : Gen)

let sum2 {F : Fn_mut with type arg = unit with type ret = step[int, unit]} (f : ptr[F.t] @ local) =
  let a = match call f () with | Yield n -> n | Return () -> 0 in
  let b = match call f () with | Yield n -> n | Return () -> 0 in
  Int.add a b

let _ =
  let module G = (val pack 5) in
  print_endline (Int.to_string (sum2 G.co))

|};
  [%expect
    {|
    module A : sig
      module type Gen = sig
        type k : unsized
        val co : ptr[(unit =[int]=> unit)[k]]
      end
      val pack : int -> (module Gen)
      val sum2 : {F : Fn_mut with type arg = unit with type ret = step[int, unit]} -> ptr[F.t] @ local -> int
      val _ : unit
    end
    --- output ---
    11
    |}];
  run {|type bad['a : unsized] = Bad of ptr['a]|};
  [%expect
    {|
    File "a.stag", line 1, characters 9-21:
    1 | type bad['a : unsized] = Bad of ptr['a]
                 ^^^^^^^^^^^^
    Error: The parameter 'a of type A.bad can't be declared unsized: only an implicit module's type parameters can
    |}]
;;

let print_frame_args source =
  Option.iter (Source_helpers.typecheck source) ~f:(fun t ->
    List.iter (Source_helpers.members t) ~f:(fun member ->
      match Type.canonical_ty member.scheme with
      | TArrow (_, ret, _) ->
        (match Type.canonical_ty ret with
         | TCoroutine { frame; _ } ->
           (match Type.canonical_ty frame with
            | TFrame { args; _ } ->
              print_s
                [%sexp
                  (Typed.Toplevel_ident.to_string member.ident : string)
                  , (List.map args ~f:Type.to_string_hum : string list)]
            | _ -> ())
         | _ -> ())
      | _ -> ()))
;;

let%expect_test "a frame's arguments include the variables only its live \
                 locals mention"
  =
  (* [o]'s ['a] is in neither the argument, yield and return types nor a
     capture: each instance of [holder] has a frame of its own ['a], which
     nothing determines, so it has no [Copy] or [Free]. *)
  let source =
    {|
let none (_ : unit) : option['a] = None
let is_some (o : option['a]) = match o with | None -> 0 | Some _ -> 1

let holder (n : int) = fun (_ : unit) =>
  let o = none () in
  yield n;
  is_some o
|}
  in
  print_frame_args source;
  [%expect {| (holder (unit int int int 'a)) |}];
  run (source ^ {|
let _ =
  let mut a = holder 1 in
  free a
|});
  [%expect
    {|
    File "a.stag", line 12, characters 2-6:
    12 |   free a
           ^^^^
    Error: No implicit `Free` for (unit =[int]=> int)[<coroutine at a.stag:5:23-8:11>]: in what the frame holds (1): via Option_free, missing Free for '_a
    |}]
;;

let%expect_test "an over-applied yielding function runs before its extra \
                 arguments"
  =
  run
    {|
let side (n : int) = print_endline (String.append "side " (Int.to_string n)); n

let co = fun (_ : int) =>
  let f x = (let _ = yield x in fun y -> Int.add x y) in
  let a = f 1 (side 10) in
  let b = f 2 (yield 100) in
  Int.add a b

let _ =
  let mut c = co in
  let go _ =
    match c 5 with
    | Yield n -> print_endline (String.append "yield " (Int.to_string n)); go ()
    | Return n -> print_endline (String.append "returned " (Int.to_string n))
  in
  go ()
|};
  [%expect
    {|
    module A : sig
      val side : int -> int
      val co : (int =[int]=> int)[<coroutine at a.stag:4:9-8:13>]
      val _ : unit
    end
    --- output ---
    yield 1
    side 10
    yield 2
    yield 100
    returned 18
    |}]
;;

let%expect_test "a callable field's type is that its own check finds" =
  (* The field is looked into in a probe that is rolled back: the error is of
     [b.v]'s type as checked, [int]. *)
  run {|
type cell['a] = { v : 'a }
let g (b : cell[int]) = b.v 1
|};
  [%expect
    {|
    File "a.stag", line 3, characters 24-27:
    3 | let g (b : cell[int]) = b.v 1
                                ^^^
    Error: This expression has type int, which is not a function nor callable: it cannot be applied
    |}];
  run {|
type cell['a] = { v : 'a }
let g (b : cell[int -> int]) = b.v 1
|};
  [%expect
    {|
    module A : sig
      type cell['a] = { v : 'a }
      val g : cell[int -> int] -> int
    end
    --- output ---
    |}]
;;

let%expect_test "a callable whose result its argument determines" =
  (* [ret] is determined by [t]: an output, which [c 5] improves. *)
  run
    {|
type counter = { start : int }

implicit module Counter_fn_mut : Fn_mut with type t = counter with type arg = int with type ret = string = struct
  type t = counter
  type arg = int
  type ret = string
  let call (c : ptr[t] @ local) (x : arg) : ret = Int.to_string (Int.add c.*.start x)
end

let _ =
  let mut c = { start = 10 } in
  let s = c 5 in
  print_endline s
|};
  [%expect
    {|
    module A : sig
      type counter = { start : int }
      implicit module Counter_fn_mut : Fn_mut with type t = counter with type arg = int with type ret = string
      val _ : unit
    end
    --- output ---
    15
    |}]
;;

let%expect_test "an implicit functor with type parameters, applied" =
  (* Its body is checked for the application with its parameters instantiated
     afresh: what its arguments are determines them. *)
  run
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

type wrap['a] = { inner : 'a }

implicit module Wrap_show ['a] {S : Show with type t = 'a}
  : Show with type t = wrap['a] = struct
  type t = wrap['a]
  let show (w : t) : string = String.append "wrap " (S.show w.inner)
end

let show {S : Show} (x : S.t) = S.show x

let _ = print_endline (show { inner = { inner = 3 } })
|};
  [%expect
    {|
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      implicit module Int_show : Show with type t = int
      type wrap['a] = { inner : 'a }
      implicit module Wrap_show ['a] {S : Show with type t = 'a} : Show with type t = wrap['a]
      val show : {S : Show} -> S.t -> string
      val _ : unit
    end
    --- output ---
    wrap wrap 3
    |}]
;;

let%expect_test "a component's frames are checked when it finishes, not \
                 another's"
  =
  (* [b] is checked, and finishes, while [a] is: [a]'s literal, whose [child] is
     only known to hold its own frame once [a]'s type is, is not checked then. *)
  run
    {|
let a (_ : unit) =
  let co = fun (_ : unit) =>
    let mut child = a () in
    yield_from (&child) ()
  in
  let _ = b () in
  co

let b (_ : unit) = 0
|};
  [%expect
    {|
    File "a.stag", line 5, characters 4-26:
    5 |     yield_from (&child) ()
            ^^^^^^^^^^^^^^^^^^^^^^
    Error: This coroutine's frame would contain itself: `child`, of type (unit =['a]=> 'b)[<coroutine at a.stag:3:11-5:26>], is live across a suspension and holds the coroutine by value. Keep it behind a `box` or `ptr`
    |}];
  (* Nor are [b]'s variables those [a]'s frame holds: [a] stays polymorphic. *)
  run
    {|
let none (_ : unit) : option['a] = None

let a (x : 'a) =
  let co = fun (_ : unit) =>
    let o = none () in
    yield x;
    match o with
    | None -> x
    | Some y -> y
  in
  let _ = b () in
  co

let b (_ : unit) = 0

let _ =
  let mut i = a 1 in
  let mut s = a "s" in
  let _ = i () in
  let _ = s () in
  ()
|};
  [%expect
    {|
    module A : sig
      val none : unit -> option['a]
      val a : 'a -> (unit =['a]=> 'a)[<coroutine at a.stag:5:11-10:17>]
      val b : unit -> int
      val _ : unit
    end
    --- output ---
    |}]
;;

let%expect_test "a frame's instance does not make its holder's variables weak" =
  run
    {|
let mk (x : 'a) = fun (_ : unit) => yield x; x

let g (x : 'a) = fun (_ : unit) =>
  let mut c = mk x in
  let _ = c () in
  yield 0;
  let _ = c () in
  1

let h (x : 'b) =
  let mut c = g 1 in
  let _ = c () in
  free c;
  x

let _ =
  let mut a = g 1 in
  let mut b = g "s" in
  let _ = a () in
  let _ = b () in
  free a;
  free b;
  let _ = h 1 in
  let _ = h "s" in
  ()
|};
  [%expect
    {|
    module A : sig
      val mk : 'a -> (unit =['a]=> 'a)[<coroutine at a.stag:2:18-46>]
      val g : 'a -> (unit =[int]=> int)[<coroutine at a.stag:4:17-9:3>]
      val h : 'a -> 'a
      val _ : unit
    end
    --- output ---
    |}]
;;

let%expect_test "a frame's extension has each variable once" =
  (* [c]'s [let] does not generalise ['a] (it is not of a value), so it stays in
     the frame's own variables until [co]'s does. *)
  print_frame_args
    {|
let same (x : 'a) = x
let none (_ : unit) : option['a] = None
let is_some (o : option['a]) = match o with | None -> 0 | Some _ -> 1

let h (_ : unit) =
  let co =
    let c = same (fun (_ : unit) => let o = none () in yield 1; is_some o) in
    c
  in
  co
|};
  [%expect {| (h (unit int int 'a)) |}]
;;

let%expect_test "an unboxed closure's call is never a coroutine's" =
  (* [Unboxed_closure_fn_mut] is the instance for [f]'s type: the call's
     [step[int, never]] does not fit its [ret], an error rather than
     [Fn_mut_of_coroutine]'s. *)
  run
    {|
let _ =
  let mut f = fun (_ : unit) =>> 1 in
  let x : step[int, never] = f () in
  ()
|};
  [%expect
    {|
    File "a.stag", line 4, characters 29-33:
    4 |   let x : step[int, never] = f () in
                                     ^^^^
    Error: No implicit `Fn_mut` for t = (unit =[int]=> never)[<coroutine at a.stag:3:14-34>], arg = unit, ret = step[int, never]: Unboxed_closure_fn_mut is the instance, which determines arg = unit, ret = int
    |}];
  run
    {|
let _ =
  let mut f = fun (_ : unit) =>> 1 in
  let x : int = f () in
  let y : step[int, never] = resume (&f) () in
  print_endline (Int.to_string x);
  match y with
  | Yield i -> print_endline (Int.to_string i)
|};
  [%expect
    {|
    module A : sig
      val _ : unit
    end
    --- output ---
    1
    1
    |}]
;;

let%expect_test "a callee sealed abstract is not a function" =
  run
    {|
module M : sig
  type t
  val f : t
end = struct
  type t = int -> int
  let f (x : int) = Int.add x 1
end

let _ = M.f 1
|};
  [%expect
    {|
    File "a.stag", line 10, characters 8-11:
    10 | let _ = M.f 1
                 ^^^
    Error: This has no address to take: only a local variable's address can be taken, not a toplevel's
    |}];
  run
    {|
module M : sig
  type t = int -> int
  val f : t
end = struct
  type t = int -> int
  let f (x : int) = Int.add x 1
end

let _ = print_endline (Int.to_string (M.f 1))
|};
  [%expect
    {|
    module A : sig
      module M : sig
        type t = int -> int
        val f : t
      end
      val _ : unit
    end
    --- output ---
    2
    |}]
;;

let%expect_test "an applied implicit functor's parameters, by identity" =
  (* Its body's own annotation ['a] in a local function is the functor's; a mode
     parameter is instantiated too. *)
  run
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

type wrap['a] = { inner : 'a }

implicit module Wrap_show ['a, 'm : mode] {S : Show with type t = 'a}
  : Show with type t = wrap['a] = struct
  type t = wrap['a]
  let get (w : wrap['a]) : 'a = w.inner
  let show (w : t) : string = String.append "wrap " (S.show (get w))
end

let show {S : Show} (x : S.t) = S.show x

let _ = print_endline (show { inner = { inner = 3 } })
|};
  [%expect
    {|
    module A : sig
      module type Show = sig
        type t
        val show : t -> string
      end
      implicit module Int_show : Show with type t = int
      type wrap['a] = { inner : 'a }
      implicit module Wrap_show ['a, 'm0 : mode] {S : Show with type t = 'a} : Show with type t = wrap['a]
      val show : {S : Show} -> S.t -> string
      val _ : unit
    end
    --- output ---
    wrap wrap 3
    |}]
;;

let%expect_test "a frame holding a closure over its own [let mut]" =
  (* The cell is the frame's, on the heap as a closure captures it: a copy
     sharing it would not be independent, so the frame has no [Copy]. *)
  run
    {|
let co = fun (_ : unit) =>
  let mut n = 0 in
  let bump (_ : unit) = n <- Int.add n 1; n in
  yield (bump ());
  bump ()

let _ =
  let mut a = co in
  let _ = a () in
  let mut b = copy a in
  let show s =
    match s with
    | Yield i -> print_endline (Int.to_string i)
    | Return i -> print_endline (Int.to_string i)
  in
  show (a ());
  show (b ())
|};
  [%expect
    {|
    File "a.stag", line 11, characters 14-18:
    11 |   let mut b = copy a in
                       ^^^^
    Error: No implicit `Copy` for (unit =[int]=> int)[<coroutine at a.stag:2:9-6:9>]: in what the frame holds (1): closures and code values have automatic `Free` but not automatic `Copy`
    |}]
;;

let%expect_test "polymorphic locals' captures are held across yields" =
  run
    {|
let gen (n : int) = fun (_ : unit) =>
  let x = Box.make (Int.add n 1) in
  let pair y = (y, x) in
  yield 0;
  match pair true with
  | (_, b) -> b.*

let _ =
  let mut c = gen 41 in
  let show s =
    match s with
    | Yield y -> print_endline (String.append "yield " (Int.to_string y))
    | Return r -> print_endline (String.append "return " (Int.to_string r))
  in
  show (c ());
  let mut d = copy c in
  let _ = Array.make 1000 (Box.make 7) in
  show (c ());
  show (d ())

let outer (n : int) =
  let x = Box.make (Int.mul n 2) in
  let pair y = (y, x) in
  fun (_ : unit) =>
    yield 1;
    match pair "s" with
    | (_, b) -> b.*

let _x =
  let mut c = outer 21 in
  match (c (), c ()) with
  | (Yield a, Return b) -> print_endline (Int.to_string (Int.add a b))
  | _ -> print_endline "wrong"

let make (v : 'a) (k : int) =
  let tag (y : 'b) = (y, v, k) in
  fun (_ : unit) =>
    yield k;
    match tag 0 with
    | (_, w, k2) -> (w, k2)

let _y =
  let mut a = make "first" 5 in
  let mut b = make 3 9 in
  match (a (), b (), a (), b ()) with
  | (Yield x, Yield y, Return (s, k1), Return (i, k2)) ->
    print_endline (String.append s (Int.to_string (Int.add x (Int.add y (Int.add i (Int.add k1 k2))))))
  | _ -> print_endline "wrong"
|};
  [%expect
    {|
    module A : sig
      val gen : int -> (unit =[int]=> int)[<coroutine at a.stag:2:20-7:17>]
      val _ : unit
      val outer : int -> (unit =[int]=> int)[<coroutine at a.stag:25:2-28:19>]
      val _x : unit
      val make : 'a -> int -> (unit =[int]=> 'a * int)[<coroutine at a.stag:38:2-41:27>]
      val _y : unit
    end
    --- output ---
    yield 0
    return 42
    return 42
    43
    first31
    |}]
;;

let%expect_test "yield within region_ or exclave_ is rejected" =
  run
    {|
let a = fun (_ : unit) => region_ (yield 1; 2)
let b = fun (_ : unit) => let _ = region_ (yield 1; 1) in 3
let c = fun (x : int) => let y = yield x in region_ (Int.add y 1)

let p = Ptr.make 5

let e (_ : unit) : (unit =[int]=> ptr[int] @ local read_only)[_] =
  fun (_ : unit) => exclave_ (yield 1; &p.*)

let read_after (_ : unit) : (unit =[int]=> ptr[int] @ local read_only)[_] =
  fun (_ : unit) => yield 1; &p.*
|};
  [%expect
    {|
    File "a.stag", line 2, characters 35-42:
    2 | let a = fun (_ : unit) => region_ (yield 1; 2)
                                           ^^^^^^^
    Error: `yield` cannot be within `region_` (at a.stag:2:26-46): the region would be left at the suspension, while what it holds is still in use when the coroutine resumes
    File "a.stag", line 3, characters 43-50:
    3 | let b = fun (_ : unit) => let _ = region_ (yield 1; 1) in 3
                                                   ^^^^^^^
    Error: `yield` cannot be within `region_` (at a.stag:3:34-54): the region would be left at the suspension, while what it holds is still in use when the coroutine resumes
    File "a.stag", line 9, characters 20-44:
    9 |   fun (_ : unit) => exclave_ (yield 1; &p.*)
                            ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: [exclave_] ends the function's region, so must be the function's result, in tail position
    |}]
;;

let%expect_test "a let's own polymorphism, not an enclosing one's, makes it \
                 polymorphic in a frame"
  =
  run
    {|
let make (v : 'a) = fun (_ : unit) => let b = v in let p = (b, 1) in yield 0; match p with | (x, _) -> x

let size_of_val (x : 'a) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let _ =
  let mut i = make 5 in
  let mut s = make "str" in
  print_endline (Int.to_string (size_of_val i));
  print_endline (Int.to_string (size_of_val s));
  let _ = i () in
  let mut j = copy i in
  let _ = s () in
  match (i (), j (), s ()) with
  | (Return a, Return b, Return c) ->
    print_endline (String.append c (Int.to_string (Int.add a b)))
  | _ -> print_endline "wrong"
|};
  [%expect
    {|
    module A : sig
      val make : 'a -> (unit =[int]=> 'a)[<coroutine at a.stag:2:20-104>]
      val size_of_val : 'a -> int
      val _ : unit
    end
    --- output ---
    40
    32
    str10
    |}]
;;

let%expect_test "a polymorphic capture's instances in a resume are its own" =
  run
    {|
let f (n : int) =
  let x = Box.make n in
  let r = &x in
  let poly y = (y, x) in
  let direct = match poly true with | (_, b) -> b.* in
  let mut g = fun (_ : unit) =>
    yield direct;
    match poly "s" with
    | (_, b) -> b.*
  in
  match (g (), g ()) with
  | (Yield a, Return b) -> Int.add (Int.add a b) r.*.*
  | _ -> 0

let _ = print_endline (Int.to_string (f 4))
|};
  [%expect
    {|
    module A : sig
      val f : int -> int
      val _ : unit
    end
    --- output ---
    12
    |}]
;;

let%expect_test "copies of a spliced literal in one run, and a copy holding \
                 other values"
  =
  run
    {|
let step_value (s : step[int, int]) =
  match s with
  | Yield y -> Int.mul y 100
  | Return r -> r

let with_splice (k : <int>{}) =
  .< fun (x : int) => let y = yield (Int.add x .~k) in Int.add y .~k >.

let held (x : <'a>{}) =
  .< fun (_ : unit) => let v = .~x in yield 0; v >.

let twice _ : int =
  Stag.Code.run
    .< let mut c = .~(with_splice .< 1000 >.) in
       let mut d = .~(with_splice .< 5 >.) in
       let a = step_value (resume (&c) 2) in
       let b = step_value (resume (&d) 3) in
       let e = step_value (resume (&c) 1) in
       let f = step_value (resume (&d) 1) in
       Int.add (Int.add a b) (Int.add e f) >.

let typed _ : string =
  Stag.Code.run
    .< let mut i = .~(held .< 41 >.) in
       let mut s = .~(held .< "s" >.) in
       let _ = i () in
       let _ = s () in
       match (i (), s ()) with
       | (Return n, Return t) -> String.append t (Int.to_string n)
       | _ -> "wrong" >.

let _ =
  print_endline (Int.to_string (twice ()));
  print_endline (typed ())
|};
  [%expect
    {|
    module A : sig
      val step_value : step[int, int] -> int
      val with_splice : <int>{} -> <(int =[int]=> int)[<coroutine at a.stag:8:5-68>]>{..'a}
      val held : <'a>{} -> <(unit =[int]=> 'a)[<coroutine at a.stag:11:5-48>]>{..'b}
      val twice : 'a -> int
      val typed : 'a -> string
      val _ : unit
    end
    --- output ---
    102007
    s41
    |}];
  run
    {|
let with_splice k =
  .< fun (x : int) => let y = yield (Int.add x .~k) in Int.add y .~k >.

let local _ : int =
  Stag.Code.run
    .< let k = 7 in
       let mut c = .~(with_splice .< k >.) in
       match resume (&c) 2 with
       | Yield y -> y
       | Return r -> r >.

let _ = print_endline (Int.to_string (local ()))
|};
  [%expect
    {|
    module A : sig
      val with_splice : <int>{x?'a : immut int; y?'b : immut int; ..'c} -> <(int =[int]=> int)[<coroutine at a.stag:3:5-68>]>{..'d} where ..'c <= {..'d} except [x; y] under [closure]
      val local : 'a -> int
      val _ : unit
    end
    Error: a.stag:3:5-68: This copy of the coroutine at a.stag:3:5-68 holds other values than it, as code spliced into it refers to locals of the code it is in: its frame would differ from the coroutine's
    --- output ---
    |}]
;;
