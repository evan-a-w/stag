open! Import

let%expect_test "no allocation is used after its region ends: seed 7" =
  Region_fuzz.print_seed 7;
  [%expect
    {| ((seed 7) (outcomes ((ran 708) (rejected 792))) (regions 3289)) |}]
;;
