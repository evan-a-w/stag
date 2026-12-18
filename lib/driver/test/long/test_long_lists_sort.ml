open! Import

let%expect_test "sorting a million elements, reversed, and scrambled ones" =
  Long_lists.run Sort;
  [%expect
    {|
    sort reversed 1000000 (1 2 3) (1000000)
    sort scrambled 100000 (0 1 2) (100002)
    |}]
;;
