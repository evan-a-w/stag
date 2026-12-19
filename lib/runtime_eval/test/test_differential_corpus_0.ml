open! Import

let%expect_test "differential corpus: tests/*.stag, shard 0" =
  Differential.corpus_shard ~shard:0 ~shards:4;
  [%expect
    {|
    ("tests/*.stag differential" (shard 0) (shards 4)
     (summaries
      ((arrays.stag (Ok (9 7))) (basics.stag (Ok (12 8)))
       (core_sexp_conv.stag (Ok (10 55))) (core_shadowing.stag (Ok (2 3)))
       (core_string.stag (Ok (10 7))) (functor_instances.stag (Ok (2 22)))
       (functor_interfaces.stag (Ok (1 6))) (sealing.stag (Ok (4 15))))))
    |}]
;;
