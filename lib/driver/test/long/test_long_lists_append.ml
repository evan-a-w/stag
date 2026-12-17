open! Import

let%expect_test "append and concat_map of a million elements" =
  Long_lists.run Append;
  [%expect
    {|
    append 2000000 (1 2 3) (1000000)
    concat_map 1000000 (1 2 3) (1000000)
    |}]
;;
