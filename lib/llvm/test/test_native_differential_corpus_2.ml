open! Import

let%expect_test "native differential parity: tests/*.stag, shard 2" =
  Native_differential.tests_shard ~shard:2 ~shards:4;
  [%expect
    {|
    ("tests/*.stag native parity, shard 2 of 4"
     (results
      ((core_basics.stag (Matched (6 2314))) (core_map.stag (Matched (10 544)))
       (evaluation.stag (Matched (9 174)))
       (functor_splices.stag (Matched (5 161))) (functors.stag (Matched (9 73)))
       (splice_scope.stag (Matched (8 37))))))
    |}]
;;
