open! Import

let%expect_test "differential corpus: tests/*.stag, shard 1" =
  Differential.corpus_shard ~shard:1 ~shards:4;
  [%expect
    {|
    ("tests/*.stag differential" (shard 1) (shards 4)
     (summaries
      ((core_exn.stag (Ok (4 5))) (core_list.stag (Ok (18 9)))
       (core_lru.stag (Ok (8 13))) (list_literals.stag (Ok (4 3))))))
    |}]
;;
