open! Import

let%expect_test "sorting scrambled elements" =
  Long_lists.run Sort_scrambled;
  [%expect {| sort scrambled 100000 (0 1 2) (100002) |}]
;;
