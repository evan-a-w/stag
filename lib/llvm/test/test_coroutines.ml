open! Import
open Test_helpers

(* The programs of [lib/driver/test/test_coroutines.ml] that run, on every
   backend. *)

let%expect_test "a generator" =
  diff_source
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
  [%expect {|
    0
    1
    2
    done
    |}]
;;

let%expect_test "bidirectional yield: each resume's argument is the yield's \
                 value"
  =
  diff_source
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
  [%expect {|
    yield 1
    yield 3
    yield 6
    return 6
    |}]
;;

let%expect_test "yield_from runs a child to completion" =
  diff_source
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
  [%expect {|
    0
    1
    5
    6
    return 90
    |}]
;;

let%expect_test "an unboxed closure yields its body's value each resume" =
  diff_source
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
  [%expect {|
    3
    7
    |}]
;;

let%expect_test "done, running, and escaping exceptions" =
  diff_source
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
    return
    Coroutine_done
    yield
    Failure boom
    Coroutine_done
    |}]
;;

let%expect_test "an exception handler is kept across a yield" =
  diff_source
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
  [%expect {|
    yield 1
    caught inside
    return 7
    |}]
;;

let%expect_test "nothing local to the body is live across a yield (3)" =
  diff_source
    {|
let ok = fun (_ : unit) =>
  let mut x = 1 in
  let p = &x in
  let v = p.* in
  yield v;
  x
|};
  [%expect {| |}]
;;

let%expect_test "a frame may not hold itself by value (2)" =
  diff_source
    {|
let make (_ : unit) = fun (_ : unit) =>
  let inner = Box.make (make ()) in
  yield 0;
  let _ = inner in
  1
|};
  [%expect {| |}]
;;

let%expect_test "a user combinator: fuse" =
  diff_source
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

let%expect_test "overloaded application (1)" =
  diff_source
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
  [%expect {|
    7
    yield 4
    return 11
    2
    9
    |}]
;;

let%expect_test "generic callables" =
  diff_source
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
  [%expect {|
    12
    10
    |}]
;;

let%expect_test "copying a frame forks it" =
  diff_source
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
  [%expect {|
    0
    1
    2
    3
    2
    |}]
;;

let%expect_test "copying a frame inside yield_from and a handler" =
  diff_source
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

let%expect_test "a type-erased runner over an abstract frame" =
  diff_source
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
  diff_source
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
  [%expect {| |}]
;;

let%expect_test "a running frame is not resumed, copied or freed" =
  diff_source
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
  diff_source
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
  [%expect {|
    5
    6
    done
    |}]
;;

let%expect_test "a yielded-from place's operands are evaluated once" =
  diff_source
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

let%expect_test "frames holding each other by value (2)" =
  diff_source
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
  [%expect {|
    2
    1
    return 0
    |}]
;;

let%expect_test "an over-applied yielding local function" =
  diff_source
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
  [%expect {|
    1
    returned 3
    |}]
;;

let%expect_test "a yielding helper inlined twice" =
  diff_source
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
    yield 1
    yield 10
    yield 30
    yield 100
    return 330
    |}]
;;

let%expect_test "evaluation order around suspensions" =
  diff_source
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
  diff_source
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

let%expect_test "with type of an unsized type to an unsized variable" =
  diff_source
    {|
module type S = sig
  type k : unsized
  val get : ptr[(unit =[int]=> unit)[k]] -> int
end

let use {M : S with type k = 'k} (p : ptr[(unit =[int]=> unit)['k]]) : int
  with 'k : unsized = M.get p
|};
  [%expect {| |}]
;;

let%expect_test "calling a callable place (1)" =
  diff_source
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
  [%expect {|
    0
    10
    11
    20
    30
    1
    |}]
;;

let%expect_test "calling a callable place (3)" =
  diff_source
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
  [%expect {|
    1
    2
    return 2
    |}]
;;

let%expect_test "a generic Fn_mut over an unsized frame (1)" =
  diff_source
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
  [%expect {| 11 |}]
;;

let%expect_test "an over-applied yielding function runs before its extra \
                 arguments"
  =
  diff_source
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
    yield 1
    side 10
    yield 2
    yield 100
    returned 18
    |}]
;;

let%expect_test "a callable field's type is that its own check finds (2)" =
  diff_source
    {|
type cell['a] = { v : 'a }
let g (b : cell[int -> int]) = b.v 1
|};
  [%expect {| |}]
;;

let%expect_test "a callable whose result its argument determines" =
  diff_source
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
  [%expect {| 15 |}]
;;

let%expect_test "an implicit functor with type parameters, applied" =
  diff_source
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
  [%expect {| wrap wrap 3 |}]
;;

let%expect_test "a component's frames are checked when it finishes, not \
                 another's (2)"
  =
  diff_source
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
  [%expect {| |}]
;;

let%expect_test "a frame's instance does not make its holder's variables weak" =
  diff_source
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
  [%expect {| |}]
;;

let%expect_test "an unboxed closure's call is never a coroutine's (2)" =
  diff_source
    {|
let _ =
  let mut f = fun (_ : unit) =>> 1 in
  let x : int = f () in
  let y : step[int, never] = resume (&f) () in
  print_endline (Int.to_string x);
  match y with
  | Yield i -> print_endline (Int.to_string i)
|};
  [%expect {|
    1
    1
    |}]
;;

let%expect_test "a callee sealed abstract is not a function (2)" =
  diff_source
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
  [%expect {| 2 |}]
;;

let%expect_test "an applied implicit functor's parameters, by identity" =
  diff_source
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
  [%expect {| wrap wrap 3 |}]
;;

let%expect_test "a borrowed read returns a local read-only pointer" =
  diff_source
    {|
let read_local (p : ptr[int])
  : (unit =[int]=> ptr[int] @ local read_only)[_] =
  fun (_ : unit) => yield 0; p

let a = Ptr.make 3
let b = Ptr.make 4

let total = fun (_ : unit) =>
  let x = yield_from (read_local a) () in
  let nonrec x = x.* in
  let y = yield_from (read_local b) () in
  Int.add x y.*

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
|};
  [%expect {|
    yield
    yield
    7
    |}]
;;

let%expect_test "yielding tail-recursive loops run in constant stack" =
  diff_source
    {|let counter = fun (n : int) =>
  let loop i acc =
    match Int.lt i n with
    | true ->
      (match Int.equal (Int.rem i 25000) 0 with
       | true -> let _ = yield i in loop (Int.add i 1) (Int.add acc i)
       | false -> loop (Int.add i 1) (Int.add acc 1))
    | false -> acc
  in
  loop 0 0

let _ =
  let mut c = counter in
  let go (k : int) =
    match resume (&c) 100000 with
    | Yield i -> print_endline (String.append "yield " (Int.to_string i)); go (Int.add k 1)
    | Return s -> print_endline (String.append "resumes " (Int.to_string k)); print_endline (String.append "return " (Int.to_string s))
  in
  go 0

let every = fun (_ : unit) =>
  let loop i =
    match Int.lt i 60000 with
    | true -> yield i; loop (Int.add i 1)
    | false -> i
  in
  loop 0

let _second =
  let mut c = every in
  let go (total : int) =
    match resume (&c) () with
    | Yield i -> go (Int.add total i)
    | Return n -> print_endline (Int.to_string n); print_endline (Int.to_string total)
  in
  go 0
|};
  [%expect
    {|
    yield 0
    yield 25000
    yield 50000
    yield 75000
    resumes 4
    return 249996
    60000
    1799970000
    |}]
;;

let%expect_test "suspended frames keep their heap values across collections" =
  diff_source
    {|type node = { value : int; label : string }

let build (n : int) (acc : list[node]) =
  match Int.equal n 0 with
  | true -> acc
  | false -> build (Int.sub n 1) (Cons (Box.make ({ value = n; label = Int.to_string n }, acc)))

let sum (l : list[node]) (acc : int) =
  match l with
  | Nil -> acc
  | Cons *(n, rest) -> sum rest (Int.add acc n.value)

let churn (rounds : int) =
  let go i acc =
    match Int.equal i 0 with
    | true -> acc
    | false -> go (Int.sub i 1) (Int.add acc (sum (build 200 Nil) 0))
  in
  go rounds 0

let holder (seed : int) = fun (_ : int) =>
  let kept = build 50 Nil in
  let boxed = Box.make (Int.mul seed 3) in
  let name = String.append "seed-" (Int.to_string seed) in
  let add (x : int) = Int.add x seed in
  let loop i total =
    match Int.lt i 20 with
    | true ->
      let _ = churn 20 in
      let fresh = build (Int.add i 1) Nil in
      let got = yield (add (sum kept 0)) in
      loop (Int.add i 1) (Int.add total (Int.add got (sum fresh 0)))
    | false -> String.append name (Int.to_string (Int.add total boxed.*))
  in
  loop 0 0

let _ =
  let mut a = holder 7 in
  let mut b = holder 11 in
  let go (i : int) =
    let ra = resume (&a) i in
    let rb = resume (&b) i in
    match ra, rb with
    | Yield x, Yield y -> (match Int.equal (Int.rem i 5) 0 with | true -> print_endline (Int.to_string (Int.add x y)) | false -> ()); go (Int.add i 1)
    | Return s, Return t -> print_endline s; print_endline t
    | _, _ -> print_endline "mismatch"
  in
  go 0
|};
  [%expect
    {|
    2568
    2568
    2568
    2568
    seed-71771
    seed-111783
    |}]
;;

let%expect_test "Stag.Layout.size_of of concrete frames" =
  diff_source
    {|let gen (n : int) = fun (_ : unit) =>
  let b = Box.make n in
  let s = Int.to_string n in
  yield b.*;
  let t = String.append s "!" in
  yield n;
  t

let pair = fun (x : int) =>
  let y = yield x in
  Int.add x y

let size_of_val (x : 'a) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let _ =
  print_endline (Int.to_string (size_of_val (gen 1)));
  print_endline (Int.to_string (size_of_val pair));
  print_endline (Int.to_string (size_of_val (Some pair)))
|};
  [%expect {|
    32
    24
    24
    |}]
;;

let%expect_test "quoted coroutines and lifted frames in Stag.Code.run" =
  diff_source
    ~runtime_codegen:true
    {|let pair = fun (x : int) =>
  let y = yield x in
  Int.add x y

let step_value (s : step[int, int]) =
  match s with
  | Yield y -> Int.mul y 100
  | Return r -> r

let quoted _ : int =
  Stag.Code.run .<
    let c0 = fun (x : int) => let y = yield (Int.add x 1) in Int.mul x y in
    let mut c = c0 in
    let a = step_value (resume (&c) 3) in
    let b = step_value (resume (&c) 4) in
    Int.add a b
  >.

let lifted _ : int =
  Stag.Code.run .<
    let mut c = pair in
    let a = step_value (resume (&c) 5) in
    let b = step_value (resume (&c) 6) in
    Int.add a b
  >.

let _ =
  print_endline (Int.to_string (quoted ()));
  print_endline (Int.to_string (lifted ()))
|};
  [%expect {|
    412
    511
    |}]
;;

let%expect_test "frames lifted into code, splices in quoted coroutines, erasure"
  =
  diff_source
    ~runtime_codegen:true
    {|let step_value (s : step[int, int]) =
  match s with
  | Yield y -> Int.mul y 100
  | Return r -> r

let counter (start : int) : (unit =[int]=> never)[_] = fun (_ : unit) =>
  let loop i =
    yield i;
    loop (Int.add i 1)
  in
  loop start

(* A suspended frame lifted into the program at compile time. *)
let lifted_frame =
  .~(let frozen @ portable = counter 5 in
     .< frozen >.)

(* A coroutine erased to syntax at compile time. *)
let erased =
  .~(Stag.Code.erase .< fun (x : int) => let y = yield (Int.mul x 2) in Int.sub y x >.)

let with_splice (k : <int>{}) =
  .< fun (x : int) => let y = yield (Int.add x .~k) in Int.add y .~k >.

let run_spliced _ : int =
  Stag.Code.run
    .< let mut c = .~(with_splice .< 1000 >.) in
       let a = step_value (resume (&c) 2) in
       let b = step_value (resume (&c) 3) in
       Int.add a b >.

let run_captured (n : int) : int =
  let frozen @ portable = counter n in
  Stag.Code.run
    .< let mut d = frozen in
       match resume (&d) () with
       | Yield y -> y
       | Return _ -> 0 >.

let _ =
  let mut l = lifted_frame in
  let show (s : step[int, never]) =
    match s with
    | Yield y -> print_endline (Int.to_string y)
  in
  show (resume (&l) ());
  show (resume (&l) ());
  let mut e = erased in
  print_endline (Int.to_string (step_value (resume (&e) 7)));
  print_endline (Int.to_string (step_value (resume (&e) 10)));
  print_endline (Int.to_string (run_spliced ()));
  print_endline (Int.to_string (run_captured 40))
|};
  [%expect {|
    5
    6
    1400
    3
    101203
    40
    |}]
;;

let%expect_test "polymorphic locals' captures are held across yields, copies \
                 and collections"
  =
  diff_source
    {|let gen (n : int) = fun (_ : unit) =>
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
  [%expect {|
    yield 0
    return 42
    return 42
    43
    first31
    |}]
;;

let%expect_test "a literal's copies in code at different frame arguments" =
  diff_source
    ~runtime_codegen:true
    {|let both _ : int * string =
  Stag.Code.run
    .< let mk x = fun (_ : unit) => yield x; x in
       let mut a = mk 1 in
       let mut b = mk "s" in
       match (a (), b ()) with
       | (Yield i, Yield s) -> (i, s)
       | _ -> (0, "wrong") >.

let _ =
  match both () with
  | (i, s) -> print_endline (String.append s (Int.to_string i))
|};
  [%expect {| s1 |}]
;;

let%expect_test "a conditionally yielding loop runs in constant space" =
  diff_source
    {|let count (n : int) = fun (_ : unit) =>
  let loop i acc =
    match Int.equal i 0 with
    | true -> acc
    | false ->
      (match Int.equal (Int.rem i 1000) 0 with
       | true -> yield i
       | false -> ());
      let cell = Box.make i in
      loop (Int.sub i 1) (Int.add acc cell.*)
  in
  loop n 0

let _ =
  let mut c = count 200000 in
  let drain _ =
    let go k =
      match c () with
      | Yield _ -> go (Int.add k 1)
      | Return r -> print_endline (String.append (Int.to_string k) (String.append " " (Int.to_string r)))
    in
    go 0
  in
  drain ()
|};
  [%expect {| 200 20000100000 |}]
;;

let%expect_test "a let's own polymorphism, not an enclosing one's, makes it \
                 polymorphic in a frame"
  =
  diff_source
    {|let make (v : 'a) = fun (_ : unit) => let b = v in let p = (b, 1) in yield 0; match p with | (x, _) -> x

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
  [%expect {|
    40
    32
    str10
    |}]
;;

let%expect_test "a polymorphic capture's instances in a resume are its own" =
  diff_source
    {|let f (n : int) =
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
  [%expect {| 12 |}]
;;

let%expect_test "copies of a spliced literal in one run" =
  diff_source
    ~runtime_codegen:true
    {|let step_value (s : step[int, int]) =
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
  [%expect {|
    102007
    s41
    |}]
;;

let%expect_test "a sized abstract frame type inferred for a sealed module" =
  diff_source
    {|module M : sig
  type k
  val mk : int -> (int =[int]=> int)[k]
end = struct
  let mk (n : int) = fun (x : int) => yield (Int.add x n); n
end

let _ =
  let mut c = M.mk 1 in
  (match c 2 with
   | Yield y -> print_endline (Int.to_string y)
   | Return _ -> print_endline "return");
  match c 3 with
  | Yield _ -> print_endline "yield"
  | Return n -> print_endline (Int.to_string n)
|};
  [%expect {|
    3
    1
    |}]
;;

let%expect_test "a coroutine holding one of a generic type is copied by its \
                 Copy"
  =
  diff_source
    {|
let use_copy {W : Copy with type t = (unit =[int]=> bool)['w]} (w : W.t) =
  let mut a = copy w in
  let mut b = w in
  let first = match resume (&a) () with Yield n -> n | Return _ -> -1 in
  let second = match resume (&a) () with Yield n -> n | Return _ -> -1 in
  let original = match resume (&b) () with Yield n -> n | Return _ -> -1 in
  print_endline (String.concat ", " [Int.to_string first; Int.to_string second; Int.to_string original]);
  free a;
  free b

let wrap {C : Copy with type t = (unit =[int]=> 'a)['k]} (body : C.t) =
  let wrapped = fun (_ : unit) =>
    let mut b = copy body in
    let _ = yield_from (&b) () in
    yield 100;
    true
  in
  use_copy wrapped

(* Not a literal at the call: specialising [wrap] for a literal's inline
   instance is a gap (docs/plans.md). *)
let inner = fun (_ : unit) => yield 5; "s"
let _ = wrap inner
|};
  [%expect {| 5, 100, 5 |}]
;;

let%expect_test "an implicit functor's Copy of a record holding a generic \
                 coroutine"
  =
  diff_source
    {|
type wrap['b] = { body : 'b; finished : bool }

implicit module Wrap_copy ['b] {B : Copy with type t = 'b} : Copy with type t = wrap['b] = struct
  type t = wrap['b]
  let free (w : t @ local) = B.free w.body
  let copy (w : t) = { body = B.copy w.body; finished = w.finished }
end

let dup {W : Copy with type t = 'w} (w : 'w) = copy w

let node {C : Copy with type t = (unit =[int]=> 'a)['k]} (body : C.t) =
  let w = dup { body = body; finished = false } in
  let mut b = w.body in
  let n = match resume (&b) () with Yield n -> n | Return _ -> -1 in
  let mut o = body in
  let m = match resume (&o) () with Yield n -> n | Return _ -> -1 in
  Int.add (Int.mul n 10) m

let main (_ : unit) = print_int (node (fun (_ : unit) => yield 7; "s"))
let _ = main ()
|};
  [%expect {| 77 |}]
;;

let%expect_test "an obligation of a specialisation within specialisations" =
  diff_source
    {|
let dup {W : Copy with type t = 'w} (w : 'w) = copy w
let node {C : Copy with type t = 'x} (body : C.t) = dup body
let main (_ : unit) =
  let mut c = node (fun (_ : unit) => yield 3; "s") in
  match resume (&c) () with
  | Yield n -> print_int n
  | Return s -> print_endline s
let _ = main ()
|};
  [%expect {| 3 |}]
;;

let%expect_test "a partial application of a primitive across a yield_from \
                 keeps the frame copyable"
  =
  diff_source
    {|
let child = fun (_ : unit) =>
  yield 1;
  2

let body = fun (_ : unit) =>
  Int.add 1000 (yield_from child ())

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = body in
  show (resume (&a) ());
  let mut b = copy a in
  show (resume (&a) ());
  show (resume (&b) ());
  free a;
  free b
|};
  [%expect {|
    yield 1
    return 1002
    return 1002
    |}]
;;

let%expect_test "yield_from of a hand-written Coroutine keeps the frame \
                 copyable"
  =
  diff_source
    {|
type once = { started : bool }

implicit module Once_copy : Copy with type t = once = struct
  type t = once
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end

implicit module Once : Coroutine with type t = once with type arg = unit
    with type yield = int with type ret = string = struct
  type t = once
  type arg = unit
  type yield = int
  type ret = string
  let resume (c : ptr[t] @ local) (_ : unit) : step[int, string] =
    match c.*.started with
    | false -> c.*.started <- true; Yield 1
    | true -> Return "done"
end

let body = fun (_ : unit) =>
  let s = yield_from { started = false } () in
  String.append s "!"

let show (s : step[int, string]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return s -> print_endline (String.append "return " s)

let _ =
  let mut a = body in
  show (resume (&a) ());
  let mut b = copy a in
  show (resume (&a) ());
  show (resume (&b) ());
  free a;
  free b
|};
  [%expect {|
    yield 1
    return done!
    return done!
    |}]
;;

let%expect_test "a match on a never-returning generic coroutine's step needs \
                 no Return arm"
  =
  diff_source
    {|
let f {F : Free with type t = (unit =[int]=> never)['k]} (p : ptr[F.t] @ local) : int =
  match resume p () with
  | Yield y -> y

let forever = fun (_ : unit) =>
  let mut n = 0 in
  let loop (_ : unit) =
    n <- Int.add n 1;
    yield n;
    loop ()
  in
  loop ()

let _ =
  let mut c = forever in
  print_int (f (&c));
  print_int (f (&c));
  free c
|};
  [%expect {| 12 |}]
;;

let%expect_test "a frame sealed [_ : Copy] copies through its implementation" =
  diff_source
    {|
module Gen : sig
  val count : int -> (unit =[int]=> int)[_ : Copy]
  val wrap : string -> (unit =[int]=> string)[_ : Copy]
end = struct
  let count (n : int) = fun (_ : unit) =>
    let loop (i : int) =
      match Int.lt i n with
      | true -> yield i; i
      | false -> n
    in
    let a = loop 0 in
    let b = loop 1 in
    Int.add a b
  let wrap (x : string) = fun (_ : unit) =>
    yield 7;
    x
end

let step (c : ptr[_] @ local) =
  match resume c () with
  | Yield y -> print_endline (Core.String.concat "" ["yield "; Int.to_string y])
  | Return r -> print_endline (Core.String.concat "" ["return "; Int.to_string r])

let body = fun (_ : unit) =>
  let x = yield_from (Gen.count 3) () in
  let y = yield_from (Gen.wrap "s") () in
  Int.add x (Core.String.length y)

let _ =
  let mut a = body in
  step (&a);
  let mut b = copy a in
  step (&a);
  step (&a);
  step (&a);
  step (&b);
  step (&b);
  step (&b)
|};
  [%expect
    {|
    yield 0
    yield 1
    yield 7
    return 2
    yield 1
    yield 7
    return 2
    |}]
;;
