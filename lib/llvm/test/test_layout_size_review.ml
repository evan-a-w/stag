open! Import
open Test_helpers

(* As [Stag_js]'s [test_layout_size_review]: the programs on the interpreters
   and natively compiled. *)

let errors source =
  let treewalk =
    Or_error.try_with (fun () -> run_treewalk_source source)
    |> Or_error.bind ~f:(fun (out, error) ->
      match error with
      | None -> Ok out
      | Some error -> Error error)
  in
  let native =
    Or_error.try_with (fun () ->
      ignore (lower_source_exn source : Core_ir.Program.t))
  in
  print_s [%message (treewalk : string Or_error.t) (native : unit Or_error.t)]
;;

let%expect_test "r10_presence" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let f1 x = match x with `A -> size_of_val x | `B (a, b, c) -> Int.add a (Int.add b (Int.add c (size_of_val x)))
let f2 x = Int.add (f1 x) 0
let only_a = `A
let _ = show (f1 `A); show (f1 (`B (1, 2, 3))); show (f2 `A);
  show (f1 only_a)
|};
  [%expect {|
    32
    38
    32
    32
    |}]
;;

let%expect_test "r11_presence" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let f (r : {`x?'p : int * int * int; `y : int}) : int = size_of_val r
let _ = show (f {`y = 1}); show (f {`x = (1, 2, 3); `y = 2})
|};
  [%expect {|
    8
    32
    |}]
;;

let%expect_test "r12_implicit" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
module type Sizer = sig
  type t
  val size_with : t -> int
end
type trip = { a : int; b : int; c : int }
implicit module Trip_sizer : Sizer with type t = trip = struct
  type t = trip
  let size_with (x : t) : int = size_of_val (x, x)
end
let use {S : Sizer} (x : S.t) (y : 'a) : int =
  let local z = Int.add (S.size_with x) (size_of_val (x, y, z)) in
  Int.add (local 1) (local (1, 2))
let ct {C : Copy} (x : C.t) : int =
  let k z = size_of_val (C.copy x, z) in
  Int.add (k true) (k (1, 2, 3))
let _ = show (use { a = 1; b = 2; c = 3 } 'c'); show (use { a = 1; b = 2; c = 3 } (1, 2)); show (ct 5); show (ct (1, 2))
|};
  [%expect {|
    184
    200
    48
    64
    |}]
;;

let%expect_test "r13_fcm" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
module type S = sig
  val f : 'a -> int
end
module M = struct let f (x : 'a) : int = Int.add 1 (size_of_val x) end
module F (X : S) = struct
  let g (y : 'b) : int = Int.add (X.f y) (X.f (y, y))
end
module A = F (M)
let _ = show (A.g 1); show (A.g (1, 2, 3))
|};
  [%expect {|
    26
    74
    |}]
;;

let%expect_test "r14_top_values" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let pv = size_of_val
let pv2 = pv
let pv3 = fun x -> Int.add (pv2 x) (pv (x, x))
let w = pv3 (1, 2)
let mk_co = fun x -> fun (_ : unit) => (yield (pv3 x); pv2 x)
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) : unit =
    match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let _ = show w; show (pv3 true); show (pv2 (1, 2, 3)); drive (mk_co 'c'); drive (mk_co (1, 2))
|};
  [%expect {|
    48
    3
    24
    3
    1
    48
    16
    |}]
;;

let%expect_test "r15_co_wild" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let co (x : 'a) =
  fun (_ : unit) =>
    let _ = size_of_val in
    yield (size_of_val x);
    let k = size_of_val in
    yield (k (x, x));
    k 1
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) : unit =
    match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let _ = drive (co (1, 2))
|};
  [%expect {|
    16
    32
    8
    |}]
;;

let%expect_test "r15b_co_nowild" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let co (x : 'a) =
  fun (_ : unit) =>
    yield (size_of_val x);
    let k = size_of_val in
    yield (k (x, x));
    k 1
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) : unit =
    match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let _ = drive (co (1, 2))
|};
  [%expect {|
    16
    32
    8
    |}]
;;

let%expect_test "r16_local_module" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let f (x : 'a) : int =
  let module M = struct
    let g y = size_of_val (x, y)
    let h = size_of_val
  end in
  Int.add (Int.add (M.g 1) (M.g (1, 2))) (Int.add (M.h 'c') (M.h (x, x)))
let _ = show (f 1); show (f (1, 2, 3))
|};
  [%expect {|
    57
    121
    |}]
;;

let%expect_test "r17_implicit_functor" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
module type Sizer = sig
  type t
  val sz : t -> int
end
implicit module Int_s : Sizer with type t = int = struct
  type t = int
  let sz (x : t) : int = size_of_val x
end
implicit module Pair_s {E : Sizer} : Sizer with type t = E.t * E.t = struct
  type t = E.t * E.t
  let sz (x : t) : int = match x with (a, b) -> Int.add (E.sz a) (Int.add (size_of_val x) (Stag.Layout.size_of (type E.t : Stag.Type.t[E.t])))
end
let total {S : Sizer} (x : S.t) (y : 'b) : int =
  let k z = Int.add (S.sz x) (size_of_val (x, y, z)) in
  Int.add (k 1) (k (1, 2))
let _ = show (total 1 'c'); show (total (1, 2) 'c'); show (total ((1, 2), (3, 4)) (1, 2, 3))
|};
  [%expect {|
    72
    136
    296
    |}]
;;

let%expect_test "r18_rows" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let f r = Int.add r.`x (size_of_val r)
let g r = let k y = size_of_val ({`z = y | r}) in Int.add (k 1) (k (1, 2))
let v x = match x with `A -> 1 | _ -> size_of_val x
let _ = show (f {`x = 1}); show (f {`x = 1; `y = (1, 2, 3)}); show (g {`x = 1}); show (g {`a = 'c'; `b = 1});
  show (v (`A : [`A | `C])); show (v (`B (1, 2, 3) : [`A | `B of int * int * int]))
|};
  [%expect {|
    9
    33
    40
    56
    1
    32
    |}]
;;

let%expect_test "r19_staged" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let pair : int * int =
  .~(let sz x = size_of_val x in .< (sz 1, sz (1, 2)) >.)
let direct : int = .~(.< size_of_val (1, 2) >.)
let _ = (match pair with (a, b) -> (show a; show b)); show direct
|};
  [%expect {|
    8
    16
    16
    |}]
;;

let%expect_test "r1_nested_owners" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let outer (x : 'a) : int =
  let inner y : int = Int.add (size_of_val (x, y)) (size_of_val y) in
  let deeper z =
    let f w : int = Int.add (size_of_val (z, w, x)) (inner w) in
    Int.add (f 1) (f (1, 2))
  in
  Int.add (Int.mul 1000 (deeper true)) (Int.add (inner 'c') (inner (1, 2, 3)))
let _ = show (outer 1); show (outer (1, 2)); show (outer (1, (2, 3)))
|};
  [%expect {|
    120073
    152089
    184105
    |}]
;;

let%expect_test "r20_many_needs" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let many (x : 'a) : int =
  let _ = show (size_of_val (x, x)) in
  let _ = show (size_of_val ((x, x), x)) in
  let _ = show (size_of_val (((x, x), x), x)) in
  let _ = show (size_of_val ((((x, x), x), x), x)) in
  let _ = show (size_of_val (((((x, x), x), x), x), x)) in
  let _ = show (size_of_val ((((((x, x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((x, x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((x, x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((x, x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((x, x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((x, x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val (((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  let _ = show (size_of_val ((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((((x, x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x), x)) in
  0
let _ = show (many 1)
|};
  [%expect
    {|
    16
    24
    32
    40
    48
    56
    64
    72
    80
    88
    96
    104
    112
    120
    128
    136
    144
    152
    160
    168
    176
    184
    192
    200
    208
    216
    224
    232
    240
    248
    256
    264
    272
    280
    288
    296
    304
    312
    320
    328
    336
    344
    352
    360
    368
    376
    384
    392
    400
    408
    416
    424
    432
    440
    448
    456
    464
    472
    480
    488
    496
    504
    512
    520
    528
    536
    0
    |}]
;;

let%expect_test "r2_hof" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
type box_r['a] = { f : 'a -> int ; v : 'a }
let wrap (x : 'a) : box_r['a] = { f = size_of_val ; v = x }
let run (b : box_r['a]) : int = b.f b.v
let poly_list (x : 'a) : l2[int] = map2 size_of_val (C (x, Box.make (C (x, Box.make N))))
let mk_thunk (x : 'a) : unit -> int = fun (_ : unit) -> Int.add (size_of_val x) (size_of_val (x, x))
let add3 (x : 'a) (y : 'b) (z : int) : int = Int.add z (Int.add (size_of_val x) (size_of_val y))
let _ =
  show (run (wrap 1)); show (run (wrap (1, 2)));
  l2_show (poly_list (1, 2, 3));
  let t = mk_thunk (1, 2) in show (t ()); show (t ());
  let p = add3 (1, 2) in
  let q = p (1, 2, 3) in
  show (q 0);
  let r = map2 (add3 'c') (C ((1,2), Box.make N)) in
  l2_show (map2 (fun g -> g 1) r)
|};
  [%expect {|
    8
    16
    24
    24
    48
    48
    40
    18
    |}]
;;

let%expect_test "r3_mutual_tail" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let rec_loop (n : int) (x : 'a) : fl =
  let go (n : int) (acc : fl) : fl =
    match n with
    | 0 -> acc
    | _ -> go (Int.sub n 1) (FCons ((fun (_ : unit) -> Int.add n (size_of_val (x, n))), Box.make acc))
  in
  go n FNil
let top_loop (n : int) (x : 'a) (y : 'b) (acc : fl) : fl =
  match n with
  | 0 -> acc
  | _ -> top_loop (Int.sub n 1) x y (FCons ((fun (_ : unit) -> Int.add (Int.mul 1000 (size_of_val x)) (size_of_val (y, n))), Box.make acc))
let local_gen_loop (x : 'a) : fl =
  let go n z acc =
    match n with
    | 0 -> acc
    | _ -> go (Int.sub n 1) z (FCons ((fun (_ : unit) -> Int.add (size_of_val z) (size_of_val (x, z))), Box.make acc))
  in
  FCons ((fun (_ : unit) -> 0), Box.make (go 2 (1, 2, 3) (go 2 true FNil)))
let _ =
  fl_show (rec_loop 3 (1, 2));
  fl_show (top_loop 2 1 (1, 2, 3) FNil);
  fl_show (local_gen_loop (1, 2))
|};
  [%expect
    {|
    25
    26
    27
    8032
    8032
    0
    64
    64
    25
    25
    |}]
;;

let%expect_test "r4_coroutine" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) : unit =
    match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let co1 (x : 'a) =
  let sz y : int = size_of_val (x, y) in
  fun (_ : unit) =>
    yield (sz 1);
    let inner z : int = Int.add (sz z) (size_of_val z) in
    yield (inner (1, 2));
    yield (inner 'c');
    sz (1, 2, 3)
let co2 (x : 'a) =
  fun (_ : unit) =>
    let g y : int = size_of_val (y, x) in
    yield (g 1);
    let h = g in
    yield (h (1, 2));

    g x
let co3 (x : 'a) =
  let mk y = fun (_ : unit) => (yield (size_of_val (x, y)); size_of_val y) in
  mk
let _ = drive (co1 1); drive (co1 (1, 2)); drive (co2 (1, 2, 3));
  drive ((co3 (1, 2)) true); drive ((co3 (1, 2)) (1, 2, 3))
|};
  [%expect
    {|
    16
    40
    17
    32
    24
    48
    25
    40
    32
    40
    48
    24
    1
    40
    24
    |}]
;;

let%expect_test "r5_values" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let poly_v = size_of_val
let poly_pair = fun y -> (size_of_val y, size_of_val (y, y))
type t2['a] = A of 'a | B
let opt_size = fun (x : 'a) -> Stag.Layout.size_of (type t2['a] : Stag.Type.t[t2['a]])
let local_val (x : 'a) : int =
  let lv = poly_v in
  let lp = poly_pair in
  match lp x with (a, b) -> Int.add (Int.add a b) (Int.add (lv 1) (lv (x, 1)))
let _ = show (poly_v 1); show (poly_v (1, 2));
  (match poly_pair (1, 2, 3) with (a, b) -> (show a; show b));
  show (opt_size 1); show (opt_size (1, 2, 3));
  show (local_val (1, 2)); show (local_val true)
|};
  [%expect {|
    8
    16
    24
    48
    16
    32
    80
    27
    |}]
;;

let%expect_test "r6_functor_impl" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
module type T = sig type t val v : t end
module F (X : T) = struct
  let size_pair (_ : 'a) : int = Stag.Layout.size_of (type (X.t * 'a) : Stag.Type.t[X.t * 'a])
  let local (x : 'a) : int =
    let g y : int = Int.add (size_pair y) (size_pair (x, y)) in
    Int.add (g 1) (g (1, 2))
end
module A = F (struct type t = int * int let v = (1, 2) end)
module B = F (struct type t = bool let v = true end)
let _ = show (A.local 'c'); show (B.local (1, 2, 3))
|};
  [%expect {|
    128
    128
    |}]
;;

let%expect_test "r7_wildcard" =
  errors
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let f (u : unit) : int = let _ = size_of_val in 7
let g (x : 'a) : int = let _ = (fun y -> size_of_val (x, y)) in 8
let _ = show (f ()); show (g 1)
|};
  [%expect
    {|
    ((treewalk (Ok  "7\
                   \n8\
                   \n"))
     (native
      (Error
       ("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "unit * '_a")))))
    |}]
;;

let%expect_test "r7a" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let f (u : unit) : int = let _ = size_of_val in 7
let _ = show (f ())
|};
  [%expect {| 7 |}]
;;

let%expect_test "r7b" =
  errors
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let g (x : 'a) : int = let _ = (fun y -> size_of_val (x, y)) in 8
let _ = show (g 1)
|};
  [%expect
    {|
    ((treewalk (Ok "8\n"))
     (native
      (Error
       ("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "unit * '_a")))))
    |}]
;;

let%expect_test "r7b_top_wildcard" =
  errors
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ = size_of_val
let h = (show 3; 4)
let _ = show h
|};
  [%expect
    {|
    ((treewalk
      (Error
       ("Typecheck error"
        (failed.errors (((Duplicate_toplevel _) @ test.stag:5:4-5))))))
     (native
      (Error
       ("Typecheck error"
        (failed.errors (((Duplicate_toplevel _) @ test.stag:5:4-5)))))))
    |}]
;;

let%expect_test "r7c" =
  errors
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let g (x : 'a) : int = let k = (fun y -> size_of_val (x, y)) in Int.add (k true) (k (1, 2))
let _ = show (g 1); show (g (1,2,3))
|};
  [%expect
    {|
    ((treewalk
      (Error
       ("Typecheck error"
        (failed.errors
         (((Unification_error
            (Type_mismatch (TCon bool ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:8:84-90))))))
     (native
      (Error
       ("Typecheck error"
        (failed.errors
         (((Unification_error
            (Type_mismatch (TCon bool ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:8:84-90)))))))
    |}]
;;

let%expect_test "r8_effect_value" =
  errors
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let f (x : 'a) : int =
  let v = (show 5; fun y -> Int.add (size_of_val y) (size_of_val x)) in
  Int.add (v 1) (v (1, 2))
let g = (show 6; fun y -> size_of_val y)
let _ = show (f true); show (g 1); show (g (1, 2))
|};
  [%expect
    {|
    ((treewalk
      (Error
       ("Typecheck error"
        (failed.errors
         (((Unification_error
            (Type_mismatch (TCon int ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:6:19-25)
          ((Unification_error
            (Type_mismatch (TCon int ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:8:43-49))))))
     (native
      (Error
       ("Typecheck error"
        (failed.errors
         (((Unification_error
            (Type_mismatch (TCon int ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:6:19-25)
          ((Unification_error
            (Type_mismatch (TCon int ()) (TTuple ((TCon int ()) (TCon int ())))
             Structural_mismatch))
           @ test.stag:8:43-49)))))))
    |}]
;;

let%expect_test "r9_modes" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let f (x : 'a) : int =
  let v = fun y -> size_of_val (y, x) in
  let a = v (fun (z : int) -> z) in
  let b = v (fun (z : int) -> Int.add z 1) in
  Int.add a b
let _ = show (f 1)
|};
  [%expect {| 32 |}]
;;

let%expect_test "pre_existing_rec_local_value" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
type fl = FNil | FCons of (unit -> int) * box[fl]
let fl_show (l : fl) : unit = match l with FNil -> () | FCons (f, r) -> (show (f ()); fl_show r.*)
type l2['a] = N | C of 'a * box[l2['a]]
let map2 (f : 'a -> 'b) (l : l2['a]) : l2['b] = match l with N -> N | C (x, r) -> C (f x, Box.make (map2 f r.*))
let l2_show (l : l2[int]) : unit = match l with N -> () | C (x, r) -> (show x; l2_show r.*)
let f (x : 'a) : int =
  let v = fun n y -> match n with 0 -> size_of_val (x, y) | _ -> Int.add 1 (v (Int.sub n 1) y) in
  Int.add (v 2 1) (v 1 3)
let tv = fun n y -> match n with 0 -> size_of_val y | _ -> Int.add 1 (tv (Int.sub n 1) y)
let co (x : 'a) =
  fun (_ : unit) =>
    let _ = size_of_val in
    yield (size_of_val x);
    let k = size_of_val in
    yield (k (x, x));
    k 1
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) : unit =
    match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let _ = show (f true); show (tv 2 (1, 2)); drive (co (1, 2))
|};
  [%expect {|
    35
    18
    16
    32
    8
    |}]
;;

let%expect_test "recursive local closures across suspension" =
  diff_source
    ~js:true
    {|let show (n : int) = print_endline (Int.to_string n)
let before (x : int) =
  fun (_ : unit) =>
    yield 7;
    let p = (x, fun (n : int) -> match n with 0 -> 0 | _ -> (match p with (a, h) -> Int.add a (h (Int.sub n 1)))) in
    yield (match p with (_, h) -> h 2);
    (match p with (_, h) -> h 3)
let captured (x : int) =
  fun (_ : unit) =>
    let a = Int.add x 1 in
    yield 6;
    let h (n : int) = match n with 0 -> a | _ -> h (Int.sub n 1) in
    yield (h 1);
    h 2
let during (x : int) =
  fun (_ : unit) =>
    let p = ((yield 8; x), fun (n : int) -> match n with 0 -> 0 | _ -> (match p with (a, h) -> Int.add a (h (Int.sub n 1)))) in
    (match p with (_, h) -> h 2)
let after (x : int) =
  fun (_ : unit) =>
    let p = ((fun (n : int) -> match n with 0 -> 0 | _ -> (match p with (h, a) -> Int.add a (h (Int.sub n 1)))), (yield 9; x)) in
    (match p with (h, _) -> h 2)
let drive (co : unit =[int]=> int) =
  let mut c = co in
  let loop (u : unit) = match resume &c () with
    | Yield y -> (show y; loop ())
    | Return r -> show r
  in loop ()
let _ = drive (captured 4); drive (before 5); drive (during 6); drive (after 7)
|};
  [%expect
    {|
    6
    5
    5
    7
    10
    15
    8
    12
    9
    14
    |}]
;;

let%expect_test "unfinished recursive cells are single-assignment and own no \
                 value"
  =
  diff_source
    ~js:true
    {|type pair = { h : int -> int; x : int }
let show (n : int) = print_endline (Int.to_string n)
implicit module Pair : Free with type t = pair = struct
  type t = pair
  let free (v : t @ local) = print_endline "free"; show v.x
end
implicit module Guard : Free with type t = bool = struct
  type t = bool
  let free (_ : t @ local) = print_endline "unexpected guard"
end
implicit module Placeholder : Free with type t = unit = struct
  type t = unit
  let free (_ : t @ local) = print_endline "unexpected placeholder"
end
let make = fun (_ : int) =>
  let p = { h = (fun (n : int) -> match n with 0 -> 0 | _ -> Int.add p.x (p.h (Int.sub n 1))); x = yield 1 } in
  yield (p.h 2);
  p.h 3
let step (c : ptr[_] @ local) n =
  match resume c n with
  | Yield x -> show x
  | Return x -> show x
  | exception Coroutine_done -> print_endline "done"
let _ =
  let mut first = make in
  step (&first) 0;
  free first;
  let mut a = make in
  step (&a) 0;
  let mut b = a in
  step (&a) 3;
  step (&b) 7;
  step (&a) 0;
  let mut c = make in
  step (&c) 0;
  step (&c) 5;
  free c
|};
  [%expect {|
    1
    1
    6
    done
    9
    1
    10
    free
    5
  |}]
;;

let%expect_test "cancelling nested recursive initialisers frees only the ready \
                 cell"
  =
  diff_source
    ~js:true
    {|
type pair = { h : int -> int; x : int }
implicit module Pair : Free with type t = pair = struct
  type t = pair
  let free (v : t @ local) = print_endline (Int.to_string v.x)
end
let make = fun (_ : int) =>
  let outer = { h = fun n -> Int.add outer.x n; x =
    let inner = { h = fun n -> Int.add inner.x n; x = yield 1 } in
    let y = yield 2 in inner.h y }
  in outer.h 0
let _ =
  let mut c = make in
  (match resume (&c) 0 with Yield _ -> () | Return _ -> ());
  (match resume (&c) 7 with Yield _ -> () | Return _ -> ());
  free c
|};
  [%expect {| 7 |}]
;;

let%expect_test "self_referencing_values" =
  diff_source
    ~test_o2:false
    {|let show (n : int) = print_endline (Int.to_string n)
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let f (x : int) : int =
  let v : int -> int = fun n -> match n with 0 -> x | _ -> Int.add 1 (v (Int.sub n 1)) in
  v 3
let g (x : int) : int =
  let p = (x, fun (n : int) -> match n with 0 -> 0 | _ -> (match p with (a, h) -> Int.add a (h (Int.sub n 1)))) in
  match p with (_, h) -> h 2
let k (x : 'b) : int =
  let w : int -> 'a -> int = fun n y -> match n with 0 -> Int.add (size_of_val y) (size_of_val x) | _ -> w (Int.sub n 1) y in
  Int.add (w 2 1) (w 1 3)
let tp = (3, fun (n : int) -> match n with 0 -> 0 | _ -> (match tp with (a, h) -> Int.add a (h (Int.sub n 1))))
let tv : int -> int = fun n -> match n with 0 -> 0 | _ -> Int.add 2 (tv (Int.sub n 1))
let co (x : int) =
  fun (_ : unit) =>
    let q = (x, fun (n : int) -> match n with 0 -> 0 | _ -> (match q with (a, h) -> Int.add a (h (Int.sub n 1)))) in
    yield (match q with (_, h) -> h 2);
    (match q with (_, h) -> h 3)
let drive (co : unit =[int]=> int) =
  let mut c = co in
  match resume &c () with
  | Yield y -> (show y; match resume &c () with | Yield _ -> show (-1) | Return r -> show r)
  | Return r -> show r
let _ = show (f 1); show (g 5); show (k true); (match tp with (_, h) -> show (h 2)); show (tv 3); drive (co 4)
|};
  [%expect {|
    4
    10
    18
    6
    6
    8
    12
    |}]
;;
