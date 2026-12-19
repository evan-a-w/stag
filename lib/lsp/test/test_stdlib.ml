open! Import
open Prelude_checkout

let%expect_test "errors in the prelude's sources are located in them" =
  Client.with_server ~files:checkout (fun client ->
    let list = "stag/stdlib/core/list.stag" in
    Client.did_open client list;
    Client.did_change
      client
      list
      ~version:2
      (String.substr_replace_first
         (contents list)
         ~pattern:"Int.succ"
         ~with_:"Int.succc");
    [%expect
      {|
      diagnostics stag/stdlib/core/list.stag (version 2):
        15:32-15:41 error: Unbound value Int.succc
      |}];
    Client.did_change client list ~version:3 (contents list);
    [%expect {| diagnostics stag/stdlib/core/list.stag (version 3): none |}];
    let int = "stag/stdlib/core/int.stag" in
    Client.did_open client int;
    Client.did_change
      client
      int
      ~version:2
      (String.substr_replace_first
         (contents int)
         ~pattern:"let succ"
         ~with_:"let succc");
    [%expect
      {|
      diagnostics stag/stdlib/core/bitset.stag:
        10:17-10:25 error: Unbound value Int.succ
        65:22-65:30 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/bytes.stag:
        30:12-30:20 error: Unbound value Int.succ
        50:12-50:20 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/deque.stag:
        23:16-23:24 error: Unbound value Int.succ
        39:14-39:22 error: Unbound value Int.succ
        45:14-45:22 error: Unbound value Int.succ
        93:12-93:20 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/doubly_linked.stag:
        45:16-45:24 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/graph.stag:
        71:14-71:22 error: Unbound value Int.succ
        141:14-141:22 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/hashtbl.stag:
        64:16-64:24 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/heap.stag:
        40:15-40:23 error: Unbound value Int.succ
        44:18-44:26 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/int.stagi:
        21:4-21:8 error: The value succ of the signature is not defined by the module
      diagnostics stag/stdlib/core/list.stag (version 3):
        15:32-15:40 error: Unbound value Int.succ
        82:24-82:32 error: Unbound value Int.succ
        113:34-113:42 error: Unbound value Int.succ
        130:14-130:22 error: Unbound value Int.succ
        175:14-175:22 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/nonempty_list.stag:
        14:15-14:23 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/sexp.stag:
        49:28-49:36 error: Unbound value Int.succ
        50:33-50:41 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/sexp_derive.stag:
        396:55-396:63 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/sexp_parser.stag:
        46:31-46:39 error: Unbound value Int.succ
        85:18-85:26 error: Unbound value Int.succ
        172:25-172:33 error: Unbound value Int.succ
        199:15-199:23 error: Unbound value Int.succ
        223:25-223:33 error: Unbound value Int.succ
        231:25-231:33 error: Unbound value Int.succ
        232:26-232:34 error: Unbound value Int.succ
        233:27-233:35 error: Unbound value Int.succ
        255:31-255:39 error: Unbound value Int.succ
        265:24-265:32 error: Unbound value Int.succ
        266:30-266:38 error: Unbound value Int.succ
        279:54-279:62 error: Unbound value Int.succ
        280:24-280:32 error: Unbound value Int.succ
        281:27-281:35 error: Unbound value Int.succ
        293:15-293:23 error: Unbound value Int.succ
        317:30-317:38 error: Unbound value Int.succ
        324:32-324:40 error: Unbound value Int.succ
        325:33-325:41 error: Unbound value Int.succ
        333:15-333:23 error: Unbound value Int.succ
        340:31-340:39 error: Unbound value Int.succ
        341:38-341:46 error: Unbound value Int.succ
        345:38-345:46 error: Unbound value Int.succ
        345:54-345:62 error: Unbound value Int.succ
        357:30-357:38 error: Unbound value Int.succ
        359:18-359:26 error: Unbound value Int.succ
        364:45-364:53 error: Unbound value Int.succ
        368:40-368:48 error: Unbound value Int.succ
        369:29-369:37 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/sexp_printer.stag:
        51:41-51:49 error: Unbound value Int.succ
        63:22-63:30 error: Unbound value Int.succ
        67:28-67:36 error: Unbound value Int.succ
        159:9-159:17 error: Unbound value Int.succ
        175:63-175:71 error: Unbound value Int.succ
        175:75-175:83 error: Unbound value Int.succ
        186:68-186:76 error: Unbound value Int.succ
        191:77-191:85 error: Unbound value Int.succ
        196:68-196:76 error: Unbound value Int.succ
        210:71-210:79 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/string.stag:
        57:23-57:31 error: Unbound value Int.succ
        72:24-72:32 error: Unbound value Int.succ
        120:23-120:31 error: Unbound value Int.succ
        132:29-132:37 error: Unbound value Int.succ
        157:15-157:23 error: Unbound value Int.succ
        157:28-157:36 error: Unbound value Int.succ
        158:30-158:38 error: Unbound value Int.succ
        176:30-176:38 error: Unbound value Int.succ
        199:28-199:36 error: Unbound value Int.succ
        204:14-204:22 error: Unbound value Int.succ
        204:27-204:35 error: Unbound value Int.succ
        213:39-213:47 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/trie.stag:
        17:36-17:44 error: Unbound value Int.succ
        46:21-46:29 error: Unbound value Int.succ
        65:36-65:44 error: Unbound value Int.succ
      diagnostics stag/stdlib/core/vec.stag:
        49:12-49:20 error: Unbound value Int.succ
      |}];
    Client.did_change client int ~version:3 (contents int);
    let prelude = "stag/stdlib/prelude/prelude.stag" in
    Client.did_open client prelude;
    Client.did_change
      client
      prelude
      ~version:2
      ("let x = Prim.Nope.nope\n" ^ contents prelude);
    [%expect
      {|
      diagnostics stag/stdlib/core/bitset.stag: none
      diagnostics stag/stdlib/core/bytes.stag: none
      diagnostics stag/stdlib/core/deque.stag: none
      diagnostics stag/stdlib/core/doubly_linked.stag: none
      diagnostics stag/stdlib/core/graph.stag: none
      diagnostics stag/stdlib/core/hashtbl.stag: none
      diagnostics stag/stdlib/core/heap.stag: none
      diagnostics stag/stdlib/core/int.stagi: none
      diagnostics stag/stdlib/core/list.stag (version 3): none
      diagnostics stag/stdlib/core/nonempty_list.stag: none
      diagnostics stag/stdlib/core/sexp.stag: none
      diagnostics stag/stdlib/core/sexp_derive.stag: none
      diagnostics stag/stdlib/core/sexp_parser.stag: none
      diagnostics stag/stdlib/core/sexp_printer.stag: none
      diagnostics stag/stdlib/core/string.stag: none
      diagnostics stag/stdlib/core/trie.stag: none
      diagnostics stag/stdlib/core/vec.stag: none
      diagnostics stag/stdlib/prelude/prelude.stag (version 2):
        0:8-0:22 error: Unbound value Prim.Nope.nope
      |}])
;;

let%expect_test "programs in a checkout: prims are the prelude's, definitions \
                 in its sources"
  =
  let a =
    "let x = Prim.String.length \"a\"\n\
     let y = Core.List.length (Core.List.singleton 1)\n"
  in
  Client.with_server
    ~files:(checkout @ [ "stag/tests/a.stag", a; "elsewhere/b.stag", a ])
    (fun client ->
      Client.did_open client "stag/tests/a.stag";
      Client.did_open client "elsewhere/b.stag";
      [%expect
        {|
         diagnostics stag/tests/a.stag (version 1):
           0:8-0:12 error: Unbound module Prim
         diagnostics elsewhere/b.stag (version 1):
           0:8-0:12 error: Unbound module Prim
         |}];
      let b =
        "let y = Core.List.length (Core.List.singleton 1)\n\
         let z = Some 1\n\
         let f (x : Core.Sexp.t) = x\n"
      in
      Client.did_change client "stag/tests/a.stag" ~version:2 b;
      Client.did_change client "elsewhere/b.stag" ~version:2 b;
      [%expect
        {|
         diagnostics stag/tests/a.stag (version 2): none
         diagnostics elsewhere/b.stag (version 2): none
         |}];
      let definitions file =
        let line, character = position b "length" in
        Client.print_definition client file ~line ~character;
        Client.print_declaration client file ~line ~character;
        let line, character = position b "Some" in
        Client.print_definition client file ~line ~character;
        Client.print_declaration client file ~line ~character;
        let line, character = position b "Sexp.t" ~offset:5 in
        Client.print_definition client file ~line ~character;
        Client.print_declaration client file ~line ~character
      in
      definitions "stag/tests/a.stag";
      definitions "elsewhere/b.stag";
      [%expect
        {|
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        2:21 -> stag/stdlib/core/sexp.stag 3:5-3:6
        2:21 -> stag/stdlib/core/sexp.stagi 1:5-1:6
        0:18 no definition
        0:18 no declaration
        1:8 no definition
        1:8 no declaration
        2:21 no definition
        2:21 no declaration
        |}])
;;
