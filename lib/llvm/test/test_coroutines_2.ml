open! Import
open Test_helpers

(* The programs of [lib/driver/test/test_coroutines.ml] that run, on every
   backend. *)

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
