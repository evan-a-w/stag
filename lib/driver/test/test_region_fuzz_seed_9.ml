open! Import

let%expect_test "no allocation is used after its region ends: seed 9" =
  Region_fuzz.print_seed 9;
  [%expect
    {| ((seed 9) (outcomes ((ran 683) (rejected 817))) (regions 3160)) |}]
;;
