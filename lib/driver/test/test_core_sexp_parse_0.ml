open! Import

let%expect_test "Core.Sexp parses as Parsexp: shard 0" =
  Core_sexp_check.check_inputs ~shard:0 ~shards:3;
  [%expect
    {| 0 sexps of 0 bytes (0 printed on several lines), 607 inputs, 1214 results, 0 mismatches |}]
;;
