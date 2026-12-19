open! Import

let%expect_test "differential corpus: tests/*.stag, shard 3" =
  Differential.corpus_shard ~shard:3 ~shards:4;
  [%expect
    {|
    ("tests/*.stag differential" (shard 3) (shards 4)
     (summaries
      ((code_run.stag (Ok (14 17))) (core_derive_copy.stag (Ok (5 21)))
       (core_derive_sexp.stag (Ok (31 269))) (core_option.stag (Ok (8 8)))
       (core_sexp.stag (Ok (15 8))) (functor_signatures.stag (Ok (1 6)))
       (interfaces.stag (Ok (1 6))) (places.stag (Ok (23 9))))))
    |}]
;;
