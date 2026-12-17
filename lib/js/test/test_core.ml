open! Import
open Test_helpers

let%expect_test "literals, int64 wrapping/div/rem/bitwise/unsigned, strings & \
                 chars"
  =
  check_same
    {|
let show_b b = match b with true -> "true" | false -> "false"

let _ =
  let min_i64 = Int.sub (-9223372036854775807) 1 in
  let max_i64 = 9223372036854775807 in
  print_endline (Int.to_string (Int.add max_i64 1));
  print_endline (Int.to_string (Int.sub min_i64 1));
  print_endline (Int.to_string (Int.neg min_i64));
  print_endline (Int.to_string (Int.mul max_i64 2));
  print_endline (Int.to_string (Int.div min_i64 (-1)));
  print_endline (Int.to_string (Int.rem min_i64 (-1)));
  print_endline (Int.to_string (Int.div (-7) 2));
  print_endline (Int.to_string (Int.rem (-7) 2));
  print_endline (Int.to_string (Int.band 240 60));
  print_endline (Int.to_string (Int.bor 240 15));
  print_endline (Int.to_string (Int.bxor 255 15));
  print_endline (Int.to_string (Int.bnot 0));
  print_endline (show_b (Int.ult 1 (-1)));
  print_endline (show_b (Int.ugt (-1) 1));
  print_endline (Int.to_string (Unsafe.Int.lsl 1 63));
  print_endline (Int.to_string (Unsafe.Int.lsr (-1) 60));
  print_endline (Int.to_string (Unsafe.Int.asr (-16) 2));
  print_endline (Int.to_string (Unsafe.Int.udiv (-1) 2));
  print_endline (Int.to_string (Unsafe.Int.urem (-1) 10));
  print_endline (Int.to_string (Int.of_string_exn "-12345"));
  let s = String.append "ab" (String.append (Char.to_string (Char.of_code 255)) "cd") in
  print_endline (Int.to_string (String.length s));
  print_endline (Int.to_string (Char.code (String.get s 2)));
  print_endline (Int.to_string (String.length (String.sub s 1 2)));
  print_endline (show_b (String.equal "abc" "abc"));
  print_endline (Int.to_string (String.compare "abc" "abd"));
  print_endline (show_b (Char.equal 'a' (Char.of_code 97)));
  print_endline (show_b (Bool.not (Bool.equal true false)))
|};
  [%expect
    {|
    -9223372036854775808
    9223372036854775807
    -9223372036854775808
    -2
    -9223372036854775808
    0
    -3
    -1
    48
    255
    240
    -1
    true
    true
    -9223372036854775808
    15
    -4
    9223372036854775807
    5
    -12345
    5
    255
    2
    true
    -1
    true
    true
    |}]
;;

let%expect_test "ADTs, nominal & poly records/variants, update/extend/restrict" =
  check_same
    {|
type tree['a] = Leaf of 'a | Node of box[tree['a] * tree['a]]
type point = { x : int; y : int; label : string }

let sum_tree t =
  match t with
  | Leaf n -> n
  | Node *(l, r) -> Int.add (sum_tree l) (sum_tree r)

let _ =
  let t = Node (Box.make (Leaf 10, Node (Box.make (Leaf 20, Leaf 12)))) in
  print_endline (Int.to_string (sum_tree t));
  (* Nominal record eval order & update *)
  let p = { y = (print_endline "y"; 2); x = (print_endline "x"; 1); label = "pt" } in
  let p2 = { p with x = (print_endline "upd_x"; 99) } in
  print_endline (String.append (Int.to_string p.x) (String.append "," (Int.to_string p2.x)));
  print_endline (String.append p2.label (Int.to_string p2.y));
  (* Poly records: extend (fields before base), update (base before fields), restrict *)
  let r1 = { `a = 1; `b = 2 } in
  let r2 = { `c = (print_endline "ext_c"; 3) | (print_endline "ext_base"; r1) } in
  let r3 = { (print_endline "upd_base"; r2) with `b = (print_endline "upd_b"; 20) } in
  let r4 = r3 \ `a in
  print_endline (Int.to_string (Int.add r4.`b r4.`c));
  (* Poly variants *)
  let show_pv v =
    match v with
    | `None -> "none"
    | `Int n -> String.append "int:" (Int.to_string n)
    | `Pair (a, b) -> String.append (Int.to_string a) (String.append "+" (Int.to_string b))
  in
  print_endline (show_pv `None);
  print_endline (show_pv (`Int 7));
  print_endline (show_pv (`Pair (3, 4)));
  (* Poly records with Object.prototype property names *)
  let proto_rec = { `toString = 10; `constructor = 20; `valueOf = 30 } in
  let proto_upd = { proto_rec with `toString = 100 } in
  print_endline
    (Int.to_string
       (Int.add proto_upd.`toString (Int.add proto_upd.`constructor proto_upd.`valueOf)))
|};
  [%expect
    {|
    42
    y
    x
    upd_x
    1,99
    pt2
    ext_c
    ext_base
    upd_base
    upd_b
    23
    none
    int:7
    3+4
    150
    |}]
;;

let%expect_test "pattern matching: Or, Array open/closed, Poly_record rest, \
                 Deref, nested refutable"
  =
  check_same
    {|
type expr = Lit of int | Add of box[expr * expr] | Neg of box[expr]

let classify xs =
  match xs with
  | Cons *(0, Cons *(x, Nil)) -> String.append "zero_pair:" (Int.to_string x)
  | Cons *(x, Cons *(y, _)) -> String.append "two:" (Int.to_string (Int.add x y))
  | Cons *(x, Nil) -> String.append "one:" (Int.to_string x)
  | Nil -> "empty"

let classify_arr a =
  match a with
  | [||] -> "empty"
  | [| x |] -> String.append "one:" (Int.to_string x)
  | [| 0; y; .. |] -> String.append "zero_open:" (Int.to_string y)
  | [| x; y; .. |] -> String.append "open:" (Int.to_string (Int.add x y))

let or_test v =
  match v with
  | (`A x | `B x) -> Int.mul x 10
  | `C (1, x) | `C (2, x) -> Int.add x 100
  | `C (_, x) -> x

let poly_rest_test r =
  match r with
  | { `a = x; ..rest } ->
    Int.add x (Int.add rest.`b rest.`c)

let _ =
  print_endline (classify []);
  print_endline (classify [5]);
  print_endline (classify [0; 9]);
  print_endline (classify [3; 4; 5]);
  print_endline (classify_arr [||]);
  print_endline (classify_arr [| 7 |]);
  print_endline (classify_arr [| 0; 8; 99 |]);
  print_endline (classify_arr [| 3; 4; 5 |]);
  print_endline (Int.to_string (or_test (`A 2)));
  print_endline (Int.to_string (or_test (`B 3)));
  print_endline (Int.to_string (or_test (`C (1, 5))));
  print_endline (Int.to_string (or_test (`C (2, 6))));
  print_endline (Int.to_string (or_test (`C (9, 7))));
  print_endline (Int.to_string (poly_rest_test { `a = 1; `b = 20; `c = 300 }))
|};
  [%expect
    {|
    empty
    one:5
    zero_pair:9
    two:7
    empty
    one:7
    zero_open:8
    open:7
    20
    30
    105
    106
    7
    321
    |}]
;;

let%expect_test "closures, currying, partial application, higher-order prims, \
                 loop-captured closures"
  =
  check_same
    {|
let add3 a b c = Int.add (Int.add a b) c

let apply_twice f x = f (f x)

(* Tail-recursive loop that creates closures capturing the loop parameter [n] *)
let make_adders n =
  let loop k acc =
    match Int.equal k 0 with
    | true -> acc
    | false -> loop (Int.sub k 1) (Cons (Box.make ((fun x -> Int.add k x), acc)))
  in
  loop n []

let _ =
  let f1 = add3 (print_endline "eval_a"; 10) in
  let f2 = f1 (print_endline "eval_b"; 20) in
  print_endline (Int.to_string (f2 5));
  print_endline (Int.to_string (f2 6));
  (* Higher-order prim *)
  let add5 = Int.add 5 in
  print_endline (Int.to_string (apply_twice add5 3));
  let add_fn = Int.add in
  print_endline (Int.to_string (add_fn 100 23));
  (* Closures capturing loop parameters *)
  let adders = make_adders 4 in
  let run_all fs =
    match fs with
    | Nil -> ()
    | Cons *(f, rest) ->
      print_endline (Int.to_string (f 100));
      run_all rest
  in
  run_all adders
|};
  [%expect
    {|
    eval_a
    eval_b
    35
    36
    13
    123
    101
    102
    103
    104
    |}]
;;

let%expect_test "guaranteed PTC: 100k self-tail-recursion and 50k mutual \
                 tail-recursion"
  =
  check_same
    {|
let sum_to n =
  let loop i acc =
    match Int.equal i 0 with
    | true -> acc
    | false -> loop (Int.sub i 1) (Int.add acc i)
  in
  loop n 0

let is_even n =
  match Int.equal n 0 with
  | true -> true
  | false -> is_odd (Int.sub n 1)

let is_odd n =
  match Int.equal n 0 with
  | true -> false
  | false -> is_even (Int.sub n 1)

let _ =
  print_endline (Int.to_string (sum_to 100000));
  print_endline (match is_even 50000 with true -> "even" | false -> "odd");
  print_endline (match is_odd 50001 with true -> "odd" | false -> "even")
|};
  [%expect {|
    5000050000
    even
    odd
    |}]
;;

let%expect_test "self-TCO with captured parameter and nested constructor/tuple \
                 pattern"
  =
  check_same
    {|
type wrap = W of (int * int)

let run n acc =
  let snap = fun _ -> n in
  match W (n, 1) with
  | W (0, _) -> acc
  | W (k, d) ->
    let _ = snap in
    run (Int.sub k d) (Cons (Box.make (snap, acc)))

let call_all fs =
  match fs with
  | Nil -> ()
  | Cons *(f, rest) ->
    print_endline (Int.to_string (f ()));
    call_all rest

let _ = call_all (run 4 [])
|};
  [%expect {|
    1
    2
    3
    4
    |}]
;;

let%expect_test "argv and stdin host I/O in compiled Stag programs" =
  check_same
    ~argv:[ "alpha"; "beta"; "gamma" ]
    {|
let _ =
  print_endline (String.concat "|" (argv ()))
|};
  [%expect {| alpha|beta|gamma |}];
  let res =
    run_js
      ~stdin:"first\nsecond\r\n"
      {|
let read_all _ =
  match read_line () with
  | None -> print_endline "EOF"
  | Some line ->
    print_endline (String.append "LINE:" line);
    read_all ()

let _ = read_all ()
|}
  in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 0) (stdout  "LINE:first\
                           \nLINE:second\
                           \nEOF\
                           \n") (stderr ""))
    |}]
;;

let%expect_test "generated JS readability snippet" =
  let body =
    compile_body_only
      {|
let fact n =
  let loop k acc =
    match Int.le k 1 with
    | true -> acc
    | false -> loop (Int.sub k 1) (Int.mul k acc)
  in
  loop n 1

let _ = print_endline (Int.to_string (fact 5))
|}
  in
  print_string body;
  [%expect
    {|
    function fact(n) {
      function loop(k, acc) {
        while (true) {
          if (k <= 1n) {
            return acc;
          } else {
            const $a0 = $intSub(k, 1n);
            const $t1 = $intMul(k, acc);
            k = $a0;
            acc = $t1;
            continue;
          }
        }
      }
      return new $Bounce(loop, [n, 1n]);
    }
    let $st__ = 0;
    let _;
    let $err__;
    function $force__($fromMain) {
      if ($st__ === 2) {
        return _;
      }
      if ($st__ === 3) {
        if ($fromMain) {
          throw $err__;
        }
        if ($err__ instanceof $Exn) {
          $runtimeError("Initialization of _ raised " + $formatExnBrief($err__));
        }
        throw $err__;
      }
      if ($st__ === 1) {
        $runtimeError("_ is used before its value is defined (a value may not depend on itself)");
      }
      $st__ = 1;
      try {
        _ = $printEndline($intToString($run(fact(5n))));
        $st__ = 2;
        return _;
      } catch ($e) {
        $st__ = 3;
        $err__ = $e;
        if ($fromMain) {
          throw $e;
        }
        if ($e instanceof $Exn) {
          $runtimeError("Initialization of _ raised " + $formatExnBrief($e));
        }
        throw $e;
      }
    }
    $runMain(() => {
      $force__(true);
    });
    |}]
;;
