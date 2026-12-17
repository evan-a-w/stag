open! Import
open Test_helpers

(* [Stag.Layout.size_of] gives the bytes of a value as each backend represents
   it ([Js_size] on JavaScript, its native layout elsewhere). Polymorphic code
   that sizes its type variables is emitted once per instance on JavaScript. *)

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
