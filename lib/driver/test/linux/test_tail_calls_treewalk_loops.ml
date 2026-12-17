open! Import

let%expect_test "tail calls run in constant memory (treewalk)" =
  Tail_calls.tail_loops
    ~interpreter:Treewalk.interpreter
    ~interpreter_name:"treewalk";
  [%expect
    {|
    100000
    100000
    10000000
    10000000
    ("tail loops (treewalk)" (short_within_bound true) (long_within_bound true))
    |}]
;;
