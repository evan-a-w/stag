open! Import

let%expect_test "Core.Sexp parses as Parsexp: shard 2" =
  Core_sexp_check.check_inputs ~shard:2 ~shards:3;
  [%expect
    {| 0 sexps of 0 bytes (0 printed on several lines), 606 inputs, 1212 results, 0 mismatches |}]
;;
