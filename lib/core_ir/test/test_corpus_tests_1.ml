open! Import

let%expect_test "whole-corpus lowering and verification: tests/*.stag, shard 1" =
  Corpus_lowering.tests_shard ~shard:1 ~shards:2;
  [%expect
    {|
    ("tests/*.stag, shard 1 of 2"
     (results
      ((code_run.stag
        "ERROR: code_run.stag:63:15-45: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)")
       (core_derive_copy.stag "Ok (323 fns)")
       (core_derive_sexp.stag "Ok (4091 fns)") (core_exn.stag "Ok (784 fns)")
       (core_list.stag "Ok (1193 fns)") (core_lru.stag "Ok (604 fns)")
       (core_option.stag "Ok (463 fns)") (core_sexp.stag "Ok (871 fns)")
       (functor_signatures.stag "Ok (23 fns)") (interfaces.stag "Ok (14 fns)")
       (list_literals.stag "Ok (201 fns)") (places.stag "Ok (75 fns)"))))
    |}]
;;
