open! Import

let%expect_test "differential corpus: tests/*.stag, shard 2" =
  Differential.corpus_shard ~shard:2 ~shards:4;
  [%expect
    {|
    ("tests/*.stag differential" (shard 2) (shards 4)
     (summaries
      ((core_basics.stag (Ok (6 4))) (core_map.stag (Ok (10 27)))
       (evaluation.stag (Ok (9 35))) (functor_splices.stag (Ok (5 122)))
       (functors.stag (Ok (9 46))) (splice_scope.stag (Ok (8 44))))))
    |}]
;;
