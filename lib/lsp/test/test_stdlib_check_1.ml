open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude: shard 1" =
  Prelude_checkout.open_shard ~shard:1 ~shards:4;
  [%expect
    {|
    opened stag/stdlib/core/bool.stag
    opened stag/stdlib/core/free.stag
    opened stag/stdlib/core/map.stag
    opened stag/stdlib/core/sexp_derive.stag
    opened stag/stdlib/core/bool.stagi
    opened stag/stdlib/core/free.stagi
    opened stag/stdlib/core/map.stagi
    opened stag/stdlib/core/sexp_derive.stagi
    |}]
;;
