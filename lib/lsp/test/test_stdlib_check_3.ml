open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude: shard 3" =
  Prelude_checkout.open_shard ~shard:3 ~shards:4;
  [%expect
    {|
    opened stag/stdlib/core/copy.stag
    opened stag/stdlib/core/list.stag
    opened stag/stdlib/core/result.stag
    opened stag/stdlib/core/sexp_printer.stag
    opened stag/stdlib/core/copy.stagi
    opened stag/stdlib/core/list.stagi
    opened stag/stdlib/core/result.stagi
    opened stag/stdlib/core/sexp_printer.stagi
    |}]
;;
