open! Import

let%expect_test "no allocation is used after its region ends: seed 8" =
  Region_fuzz.print_seed 8;
  [%expect
    {| ((seed 8) (outcomes ((ran 733) (rejected 767))) (regions 3490)) |}]
;;
