open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude" =
  Client.with_server ~files:Prelude_checkout.checkout (fun client ->
    List.iter Prelude_checkout.stdlib_files ~f:(fun file ->
      Client.did_open client file;
      printf "opened %s\n" file);
    [%expect
      {|
      opened stag/stdlib/prelude/prelude.stag
      opened stag/stdlib/core/bool.stag
      opened stag/stdlib/core/char.stag
      opened stag/stdlib/core/copy.stag
      opened stag/stdlib/core/copy_free_derive.stag
      opened stag/stdlib/core/free.stag
      opened stag/stdlib/core/int.stag
      opened stag/stdlib/core/list.stag
      opened stag/stdlib/core/lru.stag
      opened stag/stdlib/core/map.stag
      opened stag/stdlib/core/option.stag
      opened stag/stdlib/core/result.stag
      opened stag/stdlib/core/sexp.stag
      opened stag/stdlib/core/sexp_derive.stag
      opened stag/stdlib/core/sexp_parser.stag
      opened stag/stdlib/core/sexp_printer.stag
      opened stag/stdlib/core/string.stag
      opened stag/stdlib/core/bool.stagi
      opened stag/stdlib/core/char.stagi
      opened stag/stdlib/core/copy.stagi
      opened stag/stdlib/core/copy_free_derive.stagi
      opened stag/stdlib/core/free.stagi
      opened stag/stdlib/core/int.stagi
      opened stag/stdlib/core/list.stagi
      opened stag/stdlib/core/lru.stagi
      opened stag/stdlib/core/map.stagi
      opened stag/stdlib/core/option.stagi
      opened stag/stdlib/core/result.stagi
      opened stag/stdlib/core/sexp.stagi
      opened stag/stdlib/core/sexp_derive.stagi
      opened stag/stdlib/core/sexp_parser.stagi
      opened stag/stdlib/core/sexp_printer.stagi
      opened stag/stdlib/core/string.stagi
      |}])
;;
