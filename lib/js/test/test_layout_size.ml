open! Import
open Test_helpers

(* [Stag.Layout.size_of] gives the bytes of a value as each backend represents
   it ([Js_size] on JavaScript, its native layout elsewhere). Polymorphic code
   that sizes its type variables takes the sizes at run time on JavaScript
   ([Layout_needs]). *)

let%expect_test "sizes of concrete types" =
  check_each
    {|
type pair = { a : int; b : bool }
type shape = Dot | Circle of int | Rect of int * int

let show (n : int) = print_endline (Int.to_string n)

let _ =
  show (Stag.Layout.size_of (type int));
  show (Stag.Layout.size_of (type bool));
  show (Stag.Layout.size_of (type char));
  show (Stag.Layout.size_of (type unit));
  show (Stag.Layout.size_of (type string));
  show (Stag.Layout.size_of (type pair));
  show (Stag.Layout.size_of (type (int * pair)));
  show (Stag.Layout.size_of (type shape));
  show (Stag.Layout.size_of (type option[int]));
  show (Stag.Layout.size_of (type array[int]))
|};
  [%expect
    {|
    treewalk:
    8
    1
    1
    0
    8
    16
    24
    24
    16
    8
    js:
    8
    8
    8
    8
    8
    40
    72
    48
    40
    8
    |}]
;;

let%expect_test "polymorphic code sizing its type variables, directly and \
                 through its callees"
  =
  check_each
    {|
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let both (x : 'a) (y : 'b) : int = Int.add (size_of_val x) (size_of_val y)
let pair_size (x : 'a) : int = size_of_val (x, x)

let count_down (n : int) (x : 'a) (acc : int) : int =
  match n with
  | 0 -> acc
  | _ -> count_down (Int.sub n 1) x (Int.add acc (size_of_val x))

let show (n : int) = print_endline (Int.to_string n)

let _ =
  show (size_of_val 1);
  show (size_of_val (1, true));
  show (both 1 "s");
  show (both (Some 1) ());
  show (pair_size 1);
  show (pair_size (1, 2));
  show (count_down 3 (1, 2) 0);
  show (count_down 2 'c' 0);
  let co = fun (_ : unit) => (yield 0; size_of_val 'c') in
  show (size_of_val co)
|};
  [%expect
    {|
    treewalk:
    8
    16
    16
    16
    16
    32
    48
    2
    16
    js:
    8
    40
    16
    48
    40
    104
    120
    16
    88
    |}]
;;

let%expect_test "frames hold the values of their implicit parameters' members" =
  check_each
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end

let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let plain (_ : unit) = fun (_ : unit) => (yield 0; 1)
let uses_none {C : Copy} (_ : C.t) = fun (_ : unit) => (yield 0; 1)
let uses_copy {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; 2)

let _ =
  let c = { id = 1 } in
  print_endline (Int.to_string (size_of_val (plain ())));
  print_endline (Int.to_string (size_of_val (uses_none c)));
  print_endline (Int.to_string (size_of_val (uses_copy c)))
|};
  [%expect
    {|
    treewalk:
    16
    32
    40
    js:
    88
    104
    136
    |}]
;;

(* Polymorphic code that sizes its type variables takes the sizes at run time:
   generalised locals, values, closures, partial application, coroutines,
   implicit and functor arguments all pass them. *)

let size_of_val =
  {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
|}
;;

let%expect_test "a generalised local function" =
  check_each
    (size_of_val
     ^ {|
let f (n : int) : int =
  let sz x = size_of_val x in
  Int.add n (Int.add (sz 1) (sz (1, 2)))

let _ = show (f 0)
|}
    );
  [%expect {|
    treewalk:
    24
    js:
    48
    |}]
;;

let%expect_test "a generalised local function in polymorphic code" =
  check_each
    (size_of_val
     ^ {|
let g (x : 'a) : int =
  let sz y = size_of_val y in
  Int.add (sz x) (sz (x, 1))

let _ = show (g true); show (g (1, 2))
|}
    );
  [%expect {|
    treewalk:
    17
    40
    js:
    48
    112
    |}]
;;

let%expect_test "generalised toplevel values" =
  check_each
    (size_of_val
     ^ {|
let sv = size_of_val
let sv2 = fun x -> size_of_val x
let _ = show (sv 1); show (sv (1, 2)); show (sv2 true); show (sv2 (1, 'c'))
|}
    );
  [%expect
    {|
    treewalk:
    8
    16
    1
    16
    js:
    8
    40
    8
    40
    |}]
;;

let%expect_test "a generalised toplevel value, eta expanded" =
  check_each
    (size_of_val
     ^ {|
let sv2 = fun x -> size_of_val x
let _ = show (sv2 true); show (sv2 (1, 'c'))
|}
    );
  [%expect {|
    treewalk:
    1
    16
    js:
    8
    40
    |}]
;;

let%expect_test "higher order uses and partial application" =
  check_each
    (size_of_val
     ^ {|
let apply (f : 'a -> int) (x : 'a) : int = f x
let twice (x : 'a) : int = apply size_of_val x
let pick (b : bool) : (int * int) -> int = match b with | true -> size_of_val | false -> fun (_ : int * int) -> 0
let add_size (x : 'a) (y : int) : int = Int.add y (size_of_val x)

let _ =
  show (apply size_of_val (1, 2));
  show (twice (1, true));
  show ((pick true) (3, 4));
  let partial = add_size (1, 2) in
  show (partial 1);
  show (apply (add_size 'c') 5)
|}
    );
  [%expect
    {|
    treewalk:
    16
    16
    16
    17
    6
    js:
    40
    40
    40
    41
    13
    |}]
;;

let%expect_test "a functor's types" =
  check_each
    {|let show (n : int) = print_endline (Int.to_string n)
module type T = sig type t val v : t end
module F (X : T) = struct
  let size (_ : unit) : int = Stag.Layout.size_of (type X.t : Stag.Type.t[X.t])
  let size_pair (_ : 'a) : int = Stag.Layout.size_of (type (X.t * 'a) : Stag.Type.t[X.t * 'a])
end
module A = F (struct type t = int * int let v = (1, 2) end)
module B = F (struct type t = bool let v = true end)
let _ = show (A.size ()); show (B.size ()); show (A.size_pair 'c'); show (B.size_pair (1, 2))
|};
  [%expect
    {|
    treewalk:
    16
    1
    24
    24
    js:
    40
    8
    72
    72
    |}]
;;

let%expect_test "a coroutine sizing its captures' types" =
  check_each
    (size_of_val
     ^ {|
let mk (x : 'a) = fun (_ : unit) => (yield (size_of_val x); size_of_val (x, x))
let drive (co : unit =[int]=> int) =
  let mut c = co in
  match resume &c () with
  | Yield y -> (show y; match resume &c () with | Yield _ -> show (-1) | Return r -> show r)
  | Return r -> show r
let _ = drive (mk 1); drive (mk (1, 2))
|}
    );
  [%expect
    {|
    treewalk:
    8
    16
    16
    32
    js:
    8
    40
    40
    104
    |}]
;;

let%expect_test "an implicit argument's type" =
  check_each
    {|let show (n : int) = print_endline (Int.to_string n)
type counted = { id : int ; w : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
let size_c {C : Copy} (_ : C.t) : int = Stag.Layout.size_of (type C.t : Stag.Type.t[C.t])
let _ = show (size_c { id = 1; w = 2 })
|};
  [%expect {|
    treewalk:
    16
    js:
    40
    |}]
;;

let%expect_test "a polymorphic function in a record" =
  check_each
    (size_of_val
     ^ {|
type sizer['a] = { f : 'a -> int }
let mk (_ : unit) : sizer['a] = { f = size_of_val }
let use (s : sizer['a]) (x : 'a) = s.f x
let _ = show (use (mk ()) 1); show (use (mk ()) (1, 2))
|}
    );
  [%expect {|
    treewalk:
    8
    16
    js:
    8
    40
    |}]
;;

let%expect_test "a type no instance fixes is an error, at the use" =
  let source =
    {|let show (n : int) = print_endline (Int.to_string n)
let sz (_ : unit) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ = show (sz ())
|}
  in
  print_s [%message "treewalk" ~_:(run_treewalk source : string Or_error.t)];
  print_s
    [%message
      "js" ~_:(Or_error.ignore_m (compile_source source) : unit Or_error.t)];
  [%expect
    {|
    (treewalk
     (Error
      ("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
       test.stag:2:26-73)))
    (js
     (Error
      ("Stag.Layout.size_of: the JavaScript backend can't size this type"
       (loc test.stag:2:47-54) (ty '_a) (error (Unresolved_ty 16)))))
    |}]
;;

let%expect_test "sizes through mutual recursion, loops, closures, local values \
                 and coroutine bindings"
  =
  check_each
    (size_of_val
     ^ {|
let even (n : int) (x : 'a) : int =
  match n with 0 -> size_of_val x | _ -> odd (Int.sub n 1) x
let odd (n : int) (x : 'a) : int =
  match n with 0 -> size_of_val (x, x) | _ -> even (Int.sub n 1) x

let count (n : int) (x : 'a) : int =
  let go (n : int) (acc : int) : int =
    match n with
    | 0 -> acc
    | _ -> go (Int.sub n 1) (Int.add acc (size_of_val (x, n)))
  in
  go n 0

let closures (x : 'a) : (unit -> int) * (int -> int) =
  (fun (_ : unit) -> size_of_val x), (fun (y : int) -> size_of_val (x, y))

let local_value (x : 'a) : int =
  let sizes = size_of_val in
  Int.add (sizes x) (sizes (1, 2))

let in_coroutine (x : 'a) =
  fun (_ : unit) =>
    let sz y = size_of_val (x, y) in
    yield (sz 1);
    sz 2

let drive (co : unit =[int]=> int) =
  let mut c = co in
  match resume &c () with
  | Yield y -> (show y; match resume &c () with | Yield _ -> show (-1) | Return r -> show r)
  | Return r -> show r

let _ =
  show (even 3 true);
  show (even 4 (1, 2));
  show (count 3 (1, 2));
  (match closures (1, 2) with (f, g) -> (show (f ()); show (g 1)));
  show (local_value 'c');
  drive (in_coroutine true)
|}
    );
  [%expect
    {|
    treewalk:
    2
    16
    72
    16
    24
    17
    16
    16
    js:
    40
    40
    216
    40
    72
    48
    40
    40
    |}]
;;

let%expect_test "sizes of an enclosing function's variables in local functions" =
  check_each
    (size_of_val
     ^ {|
let count (n : int) (x : 'a) : int =
  let go (n : int) (acc : int) : int =
    match n with
    | 0 -> acc
    | _ -> go (Int.sub n 1) (Int.add acc (size_of_val (x, n)))
  in
  go n 0

let in_coroutine (x : 'a) =
  fun (_ : unit) =>
    let sz y = size_of_val (x, y) in
    yield (sz 1);
    sz 2

let drive (co : unit =[int]=> int) =
  let mut c = co in
  match resume &c () with
  | Yield y -> (show y; match resume &c () with | Yield _ -> show (-1) | Return r -> show r)
  | Return r -> show r

let _ = show (count 3 (1, 2)); drive (in_coroutine true)
|}
    );
  [%expect
    {|
    treewalk:
    72
    16
    16
    js:
    216
    40
    40
    |}]
;;
