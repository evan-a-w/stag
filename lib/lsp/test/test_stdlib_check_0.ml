open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude: shard 0" =
  Prelude_checkout.open_shard ~shard:0 ~shards:4;
  [%expect
    {|
    opened stag/stdlib/prelude/prelude.stag
    opened stag/stdlib/core/copy_free_derive.stag
    opened stag/stdlib/core/lru.stag
    opened stag/stdlib/core/sexp.stag
    opened stag/stdlib/core/string.stag
    opened stag/stdlib/core/copy_free_derive.stagi
    opened stag/stdlib/core/lru.stagi
    opened stag/stdlib/core/sexp.stagi
    opened stag/stdlib/core/string.stagi
    |}]
;;
