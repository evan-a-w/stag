open! Import

let%expect_test "native differential parity: tests/*.stag, shard 1" =
  Native_differential.tests_shard ~shard:1 ~shards:4;
  [%expect
    {|
    ("tests/*.stag native parity, shard 1 of 4"
     (results
      ((core_exn.stag (Matched (4 1088))) (core_list.stag (Matched (18 1112)))
       (core_lru.stag (Matched (8 273))) (list_literals.stag (Matched (4 86))))))
    |}]
;;
