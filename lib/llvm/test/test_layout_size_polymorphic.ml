open! Import
open Test_helpers

(* The natively compiled and interpreted sizes polymorphic code reads, as
   [Stag_js]'s tests of the same programs read on JavaScript. *)

let size_of_val =
  {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
|}
;;

let%expect_test "a generalised local function" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
let f (n : int) : int =
  let sz x = size_of_val x in
  Int.add n (Int.add (sz 1) (sz (1, 2)))

let _ = show (f 0)
|}
    );
  [%expect {| 24 |}]
;;

let%expect_test "a generalised local function in polymorphic code" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
let g (x : 'a) : int =
  let sz y = size_of_val y in
  Int.add (sz x) (sz (x, 1))

let _ = show (g true); show (g (1, 2))
|}
    );
  [%expect {|
    17
    40
    |}]
;;

let%expect_test "generalised toplevel values" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
let sv = size_of_val
let sv2 = fun x -> size_of_val x
let _ = show (sv 1); show (sv (1, 2)); show (sv2 true); show (sv2 (1, 'c'))
|}
    );
  [%expect {|
    8
    16
    1
    16
    |}]
;;

let%expect_test "a generalised toplevel value, eta expanded" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
let sv2 = fun x -> size_of_val x
let _ = show (sv2 true); show (sv2 (1, 'c'))
|}
    );
  [%expect {|
    1
    16
    |}]
;;

let%expect_test "higher order uses and partial application" =
  diff_source
    ~test_o2:false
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
  [%expect {|
    16
    16
    16
    17
    6
    |}]
;;

let%expect_test "a functor's types" =
  diff_source
    ~test_o2:false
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
  [%expect {|
    16
    1
    24
    24
    |}]
;;

let%expect_test "a coroutine sizing its captures' types" =
  diff_source
    ~test_o2:false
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
  [%expect {|
    8
    16
    16
    32
    |}]
;;

let%expect_test "an implicit argument's type" =
  diff_source
    ~test_o2:false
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
  [%expect {| 16 |}]
;;

let%expect_test "a polymorphic function in a record" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
type sizer['a] = { f : 'a -> int }
let mk (_ : unit) : sizer['a] = { f = size_of_val }
let use (s : sizer['a]) (x : 'a) = s.f x
let _ = show (use (mk ()) 1); show (use (mk ()) (1, 2))
|}
    );
  [%expect {|
    8
    16
    |}]
;;

let%expect_test "a type no instance fixes is an error, at the use" =
  let source =
    {|let show (n : int) = print_endline (Int.to_string n)
let sz (_ : unit) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ = show (sz ())
|}
  in
  let _, tw_err = run_treewalk_source source in
  print_s [%message (tw_err : Error.t option)];
  let native =
    Or_error.try_with (fun () ->
      ignore (lower_source_exn source : Core_ir.Program.t))
  in
  print_s [%message (native : unit Or_error.t)];
  [%expect
    {|
    (tw_err
     (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
       test.stag:2:26-73)))
    (native
     (Error
      ("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
    |}]
;;

let%expect_test "sizes through mutual recursion, closures and local values" =
  diff_source
    ~test_o2:false
    (size_of_val
     ^ {|
let even (n : int) (x : 'a) : int =
  match n with 0 -> size_of_val x | _ -> odd (Int.sub n 1) x
let odd (n : int) (x : 'a) : int =
  match n with 0 -> size_of_val (x, x) | _ -> even (Int.sub n 1) x

let closures (x : 'a) : (unit -> int) * (int -> int) =
  (fun (_ : unit) -> size_of_val x), (fun (y : int) -> size_of_val (x, y))

let local_value (x : 'a) : int =
  let sizes = size_of_val in
  Int.add (sizes x) (sizes (1, 2))

let _ =
  show (even 3 true);
  show (even 4 (1, 2));
  (match closures (1, 2) with (f, g) -> (show (f ()); show (g 1)));
  show (local_value 'c')
|}
    );
  [%expect {|
    2
    16
    16
    24
    17
    |}]
;;

(* Native code can't yet size a type of an enclosing function's variables in a
   local function it doesn't generalise them in (Treewalk and JavaScript can). *)
let%expect_test "sizes of an enclosing function's variables in local functions" =
  let source =
    size_of_val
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
  in
  let tw_out, tw_err = run_treewalk_source source in
  print_endline tw_out;
  print_s [%message (tw_err : Error.t option)];
  let native =
    Or_error.try_with (fun () ->
      ignore (lower_source_exn source : Core_ir.Program.t))
  in
  print_s [%message (native : unit Or_error.t)];
  [%expect
    {|
    72
    16
    16

    (tw_err ())
    (native
     (Error
      ("Stag.Layout.size_of's type is unconstrained: annotate it"
       (ty "'a * int"))))
    |}]
;;
