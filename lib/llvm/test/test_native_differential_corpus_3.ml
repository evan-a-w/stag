open! Import

let%expect_test "native differential parity: tests/*.stag, shard 3" =
  Native_differential.tests_shard ~shard:3 ~shards:4;
  [%expect
    {|
    ("tests/*.stag native parity, shard 3 of 4"
     (results
      ((code_run.stag (Matched (14 251)))
       (core_derive_copy.stag (Matched (5 43)))
       (core_derive_sexp.stag (Matched (31 4186)))
       (core_option.stag (Matched (8 423))) (core_sexp.stag (Matched (15 4519)))
       (functor_signatures.stag (Matched (1 5)))
       (interfaces.stag (Matched (1 4))) (places.stag (Matched (23 225))))))
    |}]
;;
