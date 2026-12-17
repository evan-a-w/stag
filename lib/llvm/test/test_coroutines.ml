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
