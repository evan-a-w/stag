open! Import
open Test_helpers

(* The programs of [lib/driver/test/test_coroutines.ml] that run, on every
   backend. *)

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
    ~js:true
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
    let mut b = body in
    let _ = yield_from (&b) () in
    yield 100;
    true
  in
  use_copy wrapped

let _ = wrap (fun (_ : unit) => yield 5; "s")
|};
  [%expect {| 5, 100, 5 |}]
;;

let%expect_test "an implicit functor's Copy of a record holding a generic \
                 coroutine"
  =
  diff_source
    ~js:true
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
    ~js:true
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
    ~js:true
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
    ~js:true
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
    ~js:true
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
    ~js:true
    {|
module Gen : sig
  val count : int -> (unit =[int]=> int)[_ : Copy]
  val wrap : 'a -> (unit =[int]=> 'a)[_ : Copy]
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
  let wrap (x : 'a) = fun (_ : unit) =>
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
