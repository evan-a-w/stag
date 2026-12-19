open! Import

let%expect_test "non-tail recursion exceeds the bound (treewalk)" =
  Tail_calls.non_tail_recursion
    ~interpreter:Treewalk.interpreter
    ~interpreter_name:"treewalk";
  [%expect
    {|
    1000
    300000
    ("non-tail recursion (treewalk)" (short_within_bound true)
     (long_within_bound false))
    |}]
;;
