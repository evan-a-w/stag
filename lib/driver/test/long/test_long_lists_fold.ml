open! Import

let%expect_test "fold_right, zip and unzip of a million elements" =
  Long_lists.run Fold;
  [%expect {|
    500000500000
    zip, unzip 1000000 (1 2 3) (1000000)
    |}]
;;
