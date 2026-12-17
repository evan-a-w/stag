open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude: shard 2" =
  Prelude_checkout.open_shard ~shard:2 ~shards:4;
  [%expect
    {|
    opened stag/stdlib/core/char.stag
    opened stag/stdlib/core/int.stag
    opened stag/stdlib/core/option.stag
    opened stag/stdlib/core/sexp_parser.stag
    opened stag/stdlib/core/char.stagi
    opened stag/stdlib/core/int.stagi
    opened stag/stdlib/core/option.stagi
    opened stag/stdlib/core/sexp_parser.stagi
    |}]
;;
