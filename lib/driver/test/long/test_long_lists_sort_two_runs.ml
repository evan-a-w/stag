open! Import

let%expect_test "sorting a million elements in two runs" =
  Long_lists.run Sort_two_runs;
  [%expect {| sort two runs 1000000 (1 2 3) (1000000) |}]
;;
