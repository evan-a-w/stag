open! Import
open Test_helpers

let%expect_test "let mut, ptr, box, &place, nested Store copy-on-write & eval \
                 order"
  =
  check_same
    {|
type inner = { a : int; b : int }
type outer = { inner : inner; tag : string }

let _ =
  let mut x = 10 in
  x <- Int.add x 5;
  print_endline (Int.to_string x);
  (* Address of local mut & mutation through pointer *)
  let p = &x in
  p.* <- 42;
  print_endline (Int.to_string x);
  print_endline (Int.to_string p.*);
  (* Mutable variable captured by closure *)
  let mut count = 0 in
  let inc _ =
    count <- Int.add count 1;
    count
  in
  print_endline (Int.to_string (inc ()));
  print_endline (Int.to_string (inc ()));
  print_endline (Int.to_string count);
  (* Eval order in Store: place evaluated before value *)
  let mut r = { inner = { a = 1; b = 2 }; tag = "orig" } in
  let snap = r in
  let get_ptr _ =
    print_endline "place";
    &r
  in
  (get_ptr ()).*.inner.b <- (print_endline "val"; 99);
  print_endline (Int.to_string snap.inner.b);
  print_endline (Int.to_string r.inner.b);
  (* Eval order in tuple with mutation *)
  let mut z = 1 in
  let pair = (z, (z <- 2; z)) in
  match pair with
  | (a, b) ->
    print_endline (String.append (Int.to_string a) (String.append "," (Int.to_string b)))
|};
  [%expect
    {|
    15
    42
    42
    1
    2
    2
    place
    val
    2
    99
    1,2
    |}]
;;

let%expect_test "offset, Offset.compose, Ptr.at, Box.at" =
  check_same
    {|
type leaf = { v : int; w : int }
type node = { left : leaf; right : leaf }

let _ =
  let o1 : offset[node, leaf] = (.right) in
  let o2 : offset[leaf, int] = (.w) in
  let o = Offset.compose o1 o2 in
  let p = Ptr.make { left = { v = 1; w = 2 }; right = { v = 3; w = 4 } } in
  print_endline (Int.to_string (Ptr.at p o).*);
  (Ptr.at p o).* <- 400;
  print_endline (Int.to_string p.*.right.w);
  let b = Box.make { left = { v = 10; w = 20 }; right = { v = 30; w = 40 } } in
  let b_sub = Box.at b o in
  print_endline (Int.to_string b_sub.*);
  (* Poly record offsets *)
  let op = Offset.compose (.`a) (.`b) in
  let pp = Ptr.make { `a = { `b = 77; `c = 88 }; `d = 99 } in
  print_endline (Int.to_string pp.*.@op);
  pp.*.@op <- 777;
  print_endline (Int.to_string pp.*.`a.`b)
|};
  [%expect {|
    4
    400
    40
    77
    777
    |}]
;;

let%expect_test "Array ops and Go-slice &a.[i] aliasing after push/pop/clear" =
  check_same
    {|
let _ =
  let a = [| 10; 20 |] in
  let p0 = &a.[0] in
  let p1 = &a.[1] in
  p0.* <- 11;
  print_endline (Int.to_string a.[0]);
  (* Pop leaves element readable via pointer; push reuses slot *)
  (match Array.pop a with
   | Some v -> print_endline (Int.to_string v)
   | None -> print_endline "none");
  print_endline (Int.to_string p1.*);
  Array.push a 99;
  print_endline (Int.to_string p1.*);
  (* Grow triggers reallocation; old pointer detaches from array *)
  Array.push a 30;
  Array.push a 40;
  Array.push a 50;
  p0.* <- 999;
  print_endline (Int.to_string a.[0]);
  print_endline (Int.to_string p0.*);
  print_endline (Int.to_string (Array.length a));
  (* Copy is independent, clear resets length *)
  let c = Array.copy a in
  c.[0] <- 555;
  print_endline (Int.to_string a.[0]);
  print_endline (Int.to_string c.[0]);
  Array.clear a;
  print_endline (Int.to_string (Array.length a));
  let m = Array.make 3 7 in
  print_endline (Int.to_string (Int.add m.[0] (Int.add m.[1] m.[2])))
|};
  [%expect
    {|
    11
    20
    20
    99
    11
    999
    5
    11
    555
    0
    21
    |}]
;;

let%expect_test "toplevel mut and lazy cross-reference init order" =
  check_same
    {|
let mut counter = 0

let bump _ =
  counter <- Int.add counter 1;
  counter

let a =
  let n = bump () in
  print_endline (String.append "a:" (Int.to_string n));
  n

let b =
  let n = bump () in
  print_endline (String.append "b:" (Int.to_string n));
  Int.add a n

let _ =
  print_endline (Int.to_string b);
  print_endline (Int.to_string counter)
|};
  [%expect {|
    a:1
    b:2
    3
    2
    |}]
;;
