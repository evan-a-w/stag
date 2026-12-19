open! Import

let%expect_test "native differential parity: tests/*.stag, shard 0" =
  Native_differential.tests_shard ~shard:0 ~shards:4;
  [%expect
    {|
    ("tests/*.stag native parity, shard 0 of 4"
     (results
      ((arrays.stag (Matched (9 501))) (basics.stag (Matched (12 223)))
       (core_sexp_conv.stag (Matched (10 1011)))
       (core_shadowing.stag (Matched (2 14)))
       (core_string.stag (Matched (10 524)))
       (functor_instances.stag (Matched (2 13)))
       (functor_interfaces.stag (Matched (1 4))) (sealing.stag (Matched (4 14))))))
    |}]
;;
