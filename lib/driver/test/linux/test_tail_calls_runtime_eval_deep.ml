open! Import

let%expect_test "non-tail recursion exceeds the bound (runtime_eval)" =
  Tail_calls.non_tail_recursion
    ~interpreter:Runtime_eval.interpreter
    ~interpreter_name:"runtime_eval";
  [%expect
    {|
    1000
    300000
    ("non-tail recursion (runtime_eval)" (short_within_bound true)
     (long_within_bound false))
    |}]
;;
