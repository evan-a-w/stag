open! Import

let%expect_test "the prelude's sources check cleanly, as the prelude" =
  Client.with_server ~files:Prelude_checkout.checkout (fun client ->
    List.iter Prelude_checkout.stdlib_files ~f:(fun file ->
      Client.did_open client file;
      printf "opened %s\n" file);
    [%expect
      {|
      opened stag/stdlib/prelude/prelude.stag
      opened stag/stdlib/core/bitset.stag
      opened stag/stdlib/core/bool.stag
      opened stag/stdlib/core/buffer.stag
      opened stag/stdlib/core/bytes.stag
      opened stag/stdlib/core/char.stag
      opened stag/stdlib/core/copy.stag
      opened stag/stdlib/core/copy_free_derive.stag
      opened stag/stdlib/core/deque.stag
      opened stag/stdlib/core/doubly_linked.stag
      opened stag/stdlib/core/free.stag
      opened stag/stdlib/core/graph.stag
      opened stag/stdlib/core/hash_set.stag
      opened stag/stdlib/core/hashtbl.stag
      opened stag/stdlib/core/heap.stag
      opened stag/stdlib/core/int.stag
      opened stag/stdlib/core/intern.stag
      opened stag/stdlib/core/list.stag
      opened stag/stdlib/core/lru.stag
      opened stag/stdlib/core/map.stag
      opened stag/stdlib/core/memo.stag
      opened stag/stdlib/core/multimap.stag
      opened stag/stdlib/core/nonempty_list.stag
      opened stag/stdlib/core/option.stag
      opened stag/stdlib/core/ordered_map.stag
      opened stag/stdlib/core/queue.stag
      opened stag/stdlib/core/result.stag
      opened stag/stdlib/core/seq.stag
      opened stag/stdlib/core/set.stag
      opened stag/stdlib/core/sexp.stag
      opened stag/stdlib/core/sexp_derive.stag
      opened stag/stdlib/core/sexp_parser.stag
      opened stag/stdlib/core/sexp_printer.stag
      opened stag/stdlib/core/stack.stag
      opened stag/stdlib/core/string.stag
      opened stag/stdlib/core/trie.stag
      opened stag/stdlib/core/union_find.stag
      opened stag/stdlib/core/vec.stag
      opened stag/stdlib/core/worklist.stag
      opened stag/stdlib/core/bitset.stagi
      opened stag/stdlib/core/bool.stagi
      opened stag/stdlib/core/buffer.stagi
      opened stag/stdlib/core/bytes.stagi
      opened stag/stdlib/core/char.stagi
      opened stag/stdlib/core/copy.stagi
      opened stag/stdlib/core/copy_free_derive.stagi
      opened stag/stdlib/core/deque.stagi
      opened stag/stdlib/core/doubly_linked.stagi
      opened stag/stdlib/core/free.stagi
      opened stag/stdlib/core/graph.stagi
      opened stag/stdlib/core/hash_set.stagi
      opened stag/stdlib/core/hashtbl.stagi
      opened stag/stdlib/core/heap.stagi
      opened stag/stdlib/core/int.stagi
      opened stag/stdlib/core/intern.stagi
      opened stag/stdlib/core/list.stagi
      opened stag/stdlib/core/lru.stagi
      opened stag/stdlib/core/map.stagi
      opened stag/stdlib/core/memo.stagi
      opened stag/stdlib/core/multimap.stagi
      opened stag/stdlib/core/nonempty_list.stagi
      opened stag/stdlib/core/option.stagi
      opened stag/stdlib/core/ordered_map.stagi
      opened stag/stdlib/core/queue.stagi
      opened stag/stdlib/core/result.stagi
      opened stag/stdlib/core/seq.stagi
      opened stag/stdlib/core/set.stagi
      opened stag/stdlib/core/sexp.stagi
      opened stag/stdlib/core/sexp_derive.stagi
      opened stag/stdlib/core/sexp_parser.stagi
      opened stag/stdlib/core/sexp_printer.stagi
      opened stag/stdlib/core/stack.stagi
      opened stag/stdlib/core/string.stagi
      opened stag/stdlib/core/trie.stagi
      opened stag/stdlib/core/union_find.stagi
      opened stag/stdlib/core/vec.stagi
      opened stag/stdlib/core/worklist.stagi
      |}])
;;
