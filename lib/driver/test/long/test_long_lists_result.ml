open! Import

let%expect_test "Result.all of a million elements" =
  Long_lists.run Result;
  [%expect {| Result.all 1000000 (1 2 3) (1000000) |}]
;;
