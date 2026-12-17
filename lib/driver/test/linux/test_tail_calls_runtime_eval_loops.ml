open! Import

let%expect_test "tail calls run in constant memory (runtime_eval)" =
  Tail_calls.tail_loops
    ~interpreter:Runtime_eval.interpreter
    ~interpreter_name:"runtime_eval";
  [%expect
    {|
    100000
    100000
    10000000
    10000000
    ("tail loops (runtime_eval)" (short_within_bound true)
     (long_within_bound true))
    |}]
;;
