open! Import

let%expect_test "whole-corpus lowering and verification: tests/*.stag, shard 0" =
  Corpus_lowering.tests_shard ~shard:0 ~shards:2;
  [%expect
    {|
    ("tests/*.stag, shard 0 of 2"
     (results
      ((arrays.stag "Ok (269 fns)") (basics.stag "Ok (61 fns)")
       (core_basics.stag "Ok (445 fns)") (core_map.stag "Ok (1001 fns)")
       (core_sexp_conv.stag "Ok (2321 fns)") (core_shadowing.stag "Ok (427 fns)")
       (core_string.stag "Ok (552 fns)") (evaluation.stag "Ok (135 fns)")
       (functor_instances.stag "Ok (69 fns)")
       (functor_interfaces.stag "Ok (19 fns)")
       (functor_splices.stag "Ok (1185 fns)") (functors.stag "Ok (131 fns)")
       (sealing.stag "Ok (59 fns)")
       (splice_scope.stag
        "ERROR: splice_scope.stag:22:12-36: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)"))))
    |}]
;;
