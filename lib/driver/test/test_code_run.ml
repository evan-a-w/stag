open! Import

let check = File_check.check

let%expect_test "running code" =
  check
    ~run:true
    {|
let run = Stag.Code.run
let gen n = .< fun x -> Int.add x n >.
let add2 = run (gen 2)
let shown = print_int (add2 40)
|};
  [%expect
    {|
    module A : sig
      val run : <'a>{} -> 'a
      val gen : int -> <int -> int>{..'a}
      val add2 : int -> int
      val shown : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "only closed code can be run" =
  check {|let f = .~(.< Stag.Code.run .< x >. >.)|};
  check {|let f y = Stag.Code.run (forget y in .< y >.)|};
  [%expect
    {|
    File "a.stag", line 1, characters 28-35:
    1 | let f = .~(.< Stag.Code.run .< x >. >.)
                                    ^^^^^^^
    Error: The row {`x : '_a; ..'_b} is incompatible with the row {}
    The label x is missing.
    File "a.stag", line 1, characters 37-44:
    1 | let f y = Stag.Code.run (forget y in .< y >.)
                                             ^^^^^^^
    Error: The row {`y : '_a; ..'_b} is incompatible with the row {}
    The label y is missing.
    |}]
;;

let%expect_test "run's result is nonportable" =
  check
    {|
let f (g @ portable) = g
let h = f (Stag.Code.run .< fun x -> x >.)
|};
  [%expect
    {|
    File "a.stag", line 3, characters 8-42:
    3 | let h = f (Stag.Code.run .< fun x -> x >.)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at a.stag:3:10-42), then it is passed to a function (at a.stag:3:8-42), but must be at most portable, because it is annotated portable (at a.stag:2:11-19)
    |}]
;;

let%expect_test "run in a toplevel splice runs at compile time" =
  check
    ~run:true
    {|
let generated = .~(Stag.Code.run .< .< 6 >. >.)
let shown = print_int generated
|};
  [%expect
    {|
    module A : sig
      val generated : int
      val shown : unit
    end
    --- output ---
    6
    |}]
;;
