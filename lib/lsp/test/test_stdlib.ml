open! Import

(* A stag checkout of the embedded prelude's sources, under [stag/]. *)
let checkout =
  ("stag/stag-stdlib", "")
  :: List.map
       (Prelude.Sources.files Prelude.Sources.embedded)
       ~f:(fun { path; contents } ->
         ( "stag/" ^ Option.value_exn (Stdlib_checkout.checkout_path path)
         , contents ))
;;

let stdlib_files = List.tl_exn checkout |> List.map ~f:fst

(* The line and character of the first [pattern] in [contents], plus [offset]. *)
let position ?(offset = 0) contents pattern =
  let index = String.substr_index_exn contents ~pattern + offset in
  let before = String.prefix contents index in
  let line = String.count before ~f:(Char.equal '\n') in
  let character =
    match String.rindex before '\n' with
    | Some newline -> index - newline - 1
    | None -> index
  in
  line, character
;;

let contents file = List.Assoc.find_exn checkout file ~equal:String.equal

let at ?offset client file pattern ~f =
  let line, character = position ?offset (contents file) pattern in
  f client file ~line ~character
;;

let%expect_test "the prelude's sources check cleanly, as the prelude" =
  Client.with_server ~files:checkout (fun client ->
    List.iter stdlib_files ~f:(fun file ->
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
      |}];
    let prelude = "stag/stdlib/prelude/prelude.stag" in
    let list = "stag/stdlib/core/list.stag" in
    at client prelude "Intrinsic.raise" ~f:Client.print_hover;
    at client prelude "Intrinsic.raise" ~offset:10 ~f:Client.print_hover;
    at client list "Int.succ" ~offset:4 ~f:Client.print_hover;
    at client list "Int.succ" ~offset:4 ~f:Client.print_definition;
    at client list "Int.succ" ~offset:4 ~f:Client.print_declaration;
    at client list "let length" ~offset:4 ~f:Client.print_hover;
    at client list "let length" ~offset:4 ~f:Client.print_declaration;
    [%expect
      {|
      68:12 68:12-68:27 ```stag raise : exn -> 'a ```
      68:22 68:12-68:27 ```stag raise : exn -> 'a ```
      15:36 15:32-15:40 ```stag Core.Int.succ : int -> int ```
      15:36 -> stag/stdlib/core/int.stag 22:4-22:8
      15:36 -> stag/stdlib/core/int.stagi 21:4-21:8
      11:4 11:4-11:10 ```stag Core.List.length : list['a] -> int ```
      11:4 -> stag/stdlib/core/list.stagi 3:4-3:10
      |}])
;;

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
        395:55-395:63 error: Unbound value Int.succ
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

let watched_change client file =
  Client.notify
    client
    "workspace/didChangeWatchedFiles"
    (`Assoc
      [ ( "changes"
        , `List
            [ `Assoc [ "uri", `String (Client.uri client file); "type", `Int 2 ]
            ] )
      ])
;;

let%expect_test "programs outside a checkout: definitions are in the server's \
                 checkout, if it matches the embedded prelude"
  =
  let b =
    "let y = Core.List.length (Core.List.singleton 1)\nlet z = Some 1\n"
  in
  let definitions client =
    let line, character = position b "length" in
    Client.print_definition client "elsewhere/b.stag" ~line ~character;
    Client.print_declaration client "elsewhere/b.stag" ~line ~character;
    let line, character = position b "Some" in
    Client.print_definition client "elsewhere/b.stag" ~line ~character;
    Client.print_declaration client "elsewhere/b.stag" ~line ~character
  in
  Client.with_server
    ~files:(checkout @ [ "elsewhere/b.stag", b ])
    ~executable:"stag/_build/default/bin/main.exe"
    (fun client ->
      Client.did_open client "elsewhere/b.stag";
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}];
      let list = "stag/stdlib/core/list.stag" in
      Client.did_open client list;
      Client.did_change client list ~version:2 ("\n" ^ contents list);
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 no definition
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}];
      Client.did_change client list ~version:3 (contents list);
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}];
      let list_i = "stag/stdlib/core/list.stagi" in
      Client.did_open client list_i;
      Client.did_change client list_i ~version:2 ("\n" ^ contents list_i);
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}];
      Client.did_change client list_i ~version:3 (contents list_i);
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 -> stag/stdlib/core/list.stag 11:4-11:10
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}]);
  Client.with_server
    ~files:
      (List.map checkout ~f:(fun (file, contents) ->
         ( file
         , if String.equal file "stag/stdlib/core/list.stag"
           then "\n" ^ contents
           else contents ))
       @ [ "elsewhere/b.stag", b ])
    ~executable:"stag/bin/stag"
    (fun client ->
      Client.did_open client "elsewhere/b.stag";
      [%expect {| |}];
      definitions client;
      [%expect
        {|
        0:18 no definition
        0:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        1:8 -> stag/stdlib/prelude/prelude.stag 14:25-14:29
        |}]);
  let sexp_program =
    "let f (x : Core.Sexp.t) = x\n\
     let y = Core.List.length Nil\n\
     let z = Some 1\n"
  in
  Client.with_server
    ~files:
      (List.map checkout ~f:(fun (file, contents) ->
         ( file
         , if String.equal file "stag/stdlib/core/sexp.stag"
              || String.equal file "stag/stdlib/prelude/prelude.stag"
           then "\n" ^ contents
           else contents ))
       @ [ "elsewhere/b.stag", sexp_program ])
    ~executable:"stag/bin/stag"
    (fun client ->
      Client.did_open client "elsewhere/b.stag";
      [%expect {| |}];
      let line, character = position sexp_program "Sexp.t" ~offset:5 in
      Client.print_definition client "elsewhere/b.stag" ~line ~character;
      Client.print_declaration client "elsewhere/b.stag" ~line ~character;
      let line, character = position sexp_program "length" in
      Client.print_definition client "elsewhere/b.stag" ~line ~character;
      Client.print_declaration client "elsewhere/b.stag" ~line ~character;
      let line, character = position sexp_program "Some" in
      Client.print_definition client "elsewhere/b.stag" ~line ~character;
      Client.print_declaration client "elsewhere/b.stag" ~line ~character;
      [%expect
        {|
        0:21 no definition
        0:21 -> stag/stdlib/core/sexp.stagi 1:5-1:6
        1:18 -> stag/stdlib/core/list.stag 11:4-11:10
        1:18 -> stag/stdlib/core/list.stagi 3:4-3:10
        2:8 no definition
        2:8 no declaration
        |}])
;;

let%expect_test "programs in a checkout see its sources, with unsaved edits, \
                 whatever they are"
  =
  let b =
    "let y = Core.List.length_plus_one Nil\nlet z = Core.List.length Nil\n"
  in
  let list = "stag/stdlib/core/list.stag" in
  Client.with_server
    ~files:
      (checkout
       @ [ "stag/tests/b.stag", b; "stag/_build/default/tests/b.stag", b ])
    (fun client ->
      Client.did_open client "stag/tests/b.stag";
      Client.did_open client "stag/_build/default/tests/b.stag";
      [%expect
        {|
         diagnostics stag/tests/b.stag (version 1):
           0:8-0:33 error: Unbound value Core.List.length_plus_one
         diagnostics stag/_build/default/tests/b.stag (version 1):
           0:8-0:33 error: Unbound value Core.List.length_plus_one
         |}];
      Client.did_open client list;
      Client.did_change
        client
        list
        ~version:2
        ("let length_plus_one l = Int.succ (length l)\n" ^ contents list);
      [%expect
        {|
        diagnostics stag/tests/b.stag (version 1):
          0:8-0:33 error: Unbound value Core.List.length_plus_one (the signature of Core.List hides it)
        |}];
      let list_i = "stag/stdlib/core/list.stagi" in
      Client.did_open client list_i;
      Client.did_change
        client
        list_i
        ~version:2
        (contents list_i ^ "val length_plus_one : list['a] @ _ -> int @ _\n");
      [%expect {| diagnostics stag/tests/b.stag (version 1): none |}];
      let line, character = position b "length_plus_one" in
      Client.print_definition client "stag/tests/b.stag" ~line ~character;
      Client.print_hover client "stag/tests/b.stag" ~line ~character;
      let line, character = position b "length Nil" in
      Client.print_definition client "stag/tests/b.stag" ~line ~character;
      [%expect
        {|
         0:18 -> stag/stdlib/core/list.stag 0:4-0:19
         0:18 0:8-0:33 ```stag prelude.Core.List.length_plus_one : list['_a] -> int ```
         1:18 -> stag/stdlib/core/list.stag 12:4-12:10
         |}]);
  let c = "let y = Core.Extra.plus_one 1\n" in
  Client.with_server
    ~files:(checkout @ [ "stag/tests/c.stag", c ])
    (fun client ->
      Client.did_open client "stag/tests/c.stag";
      [%expect
        {|
         diagnostics stag/tests/c.stag (version 1):
           0:8-0:18 error: Unbound module Core.Extra
         |}];
      Out_channel.write_all
        (Client.path client "stag/stdlib/core/extra.stag")
        ~data:"let plus_one = Int.succ\n";
      watched_change client "stag/stdlib/core/extra.stag";
      [%expect {| diagnostics stag/tests/c.stag (version 1): none |}];
      let line, character = position c "plus_one" in
      Client.print_definition client "stag/tests/c.stag" ~line ~character;
      [%expect {| 0:19 -> stag/stdlib/core/extra.stag 0:4-0:12 |}];
      Sys_unix.remove (Client.path client "stag/stdlib/core/extra.stag");
      watched_change client "stag/stdlib/core/extra.stag";
      [%expect
        {|
         diagnostics stag/tests/c.stag (version 1):
           0:8-0:18 error: Unbound module Core.Extra
         |}];
      Out_channel.write_all
        (Client.path client "stag/stdlib/core/bad-name.stag")
        ~data:"let x = 1\n";
      watched_change client "stag/stdlib/core/bad-name.stag";
      [%expect
        {|
         diagnostics stag/stdlib/core/bad-name.stag:
           0:0-0:0 error: bad-name.stag is not a valid module file name: it should be a letter followed by letters, digits, _ and ', then .stag
         diagnostics stag/tests/c.stag (version 1):
           0:0-0:0 error: This file is not checked: its checkout's prelude has errors
         |}];
      Sys_unix.remove (Client.path client "stag/stdlib/core/bad-name.stag");
      watched_change client "stag/stdlib/core/bad-name.stag";
      Out_channel.write_all
        (Client.path client "stag/stdlib/core/broken.stag")
        ~data:"let x =\n";
      watched_change client "stag/stdlib/core/broken.stag";
      [%expect
        {|
         diagnostics stag/tests/c.stag (version 1):
           0:8-0:18 error: Unbound module Core.Extra
         diagnostics stag/stdlib/core/bad-name.stag: none
         diagnostics stag/stdlib/core/broken.stag:
           1:0-1:0 error: Expected an expression, found end of file
         diagnostics stag/tests/c.stag (version 1):
           0:0-0:0 error: This file is not checked: its checkout's prelude has errors
         |}];
      Out_channel.write_all
        (Client.path client "stag/stdlib/core/broken.stag")
        ~data:"let x = Int.nope\nlet z = Extra.nope\n";
      watched_change client "stag/stdlib/core/broken.stag";
      [%expect
        {|
         diagnostics stag/tests/c.stag (version 1):
           0:8-0:18 error: Unbound module Core.Extra
         diagnostics stag/stdlib/core/broken.stag: none
         |}])
;;

let%expect_test "a symlinked checkout is its canonical path" =
  let b = "let y = Core.List.length Nil\n" in
  Client.with_server
    ~files:(checkout @ [ "elsewhere/b.stag", b ])
    ~symlinks:[ "link", "stag" ]
    ~executable:"link/bin/stag"
    (fun client ->
      Client.did_open client "elsewhere/b.stag";
      let line, character = position b "length" in
      Client.print_definition client "elsewhere/b.stag" ~line ~character;
      [%expect {| 0:18 -> stag/stdlib/core/list.stag 11:4-11:10 |}];
      let list = "stag/stdlib/core/list.stag" in
      Client.did_open client "link/stdlib/core/list.stag";
      Client.did_change
        client
        "link/stdlib/core/list.stag"
        ~version:2
        ("\n" ^ contents list);
      Client.print_definition client "elsewhere/b.stag" ~line ~character;
      [%expect {| 0:18 no definition |}];
      let line, character =
        position ("\n" ^ contents list) "let length" ~offset:4
      in
      Client.print_hover client "link/stdlib/core/list.stag" ~line ~character;
      Client.print_definition
        client
        "link/stdlib/core/list.stag"
        ~line
        ~character;
      [%expect
        {|
         12:4 12:4-12:10 ```stag Core.List.length : list['a] -> int ```
         12:4 -> link/stdlib/core/list.stag 12:4-12:10
         |}])
;;

let%expect_test "two checkouts" =
  let program = "let x = Core.List.length_plus_one Nil\n" in
  let other =
    List.map checkout ~f:(fun (file, contents) ->
      ( "other/" ^ String.chop_prefix_exn file ~prefix:"stag/"
      , if String.equal file "stag/stdlib/core/list.stag"
        then contents ^ "let length_plus_one l = Int.succ (length l)\n"
        else if String.equal file "stag/stdlib/core/list.stagi"
        then contents ^ "val length_plus_one : list['a] @ _ -> int @ _\n"
        else contents ))
  in
  Client.with_server
    ~files:
      (checkout
       @ other
       @ [ "stag/tests/a.stag", program; "other/tests/a.stag", program ])
    (fun client ->
      Client.did_open client "stag/tests/a.stag";
      Client.did_open client "other/tests/a.stag";
      Client.did_open client "other/stdlib/core/list.stag";
      [%expect
        {|
         diagnostics stag/tests/a.stag (version 1):
           0:8-0:33 error: Unbound value Core.List.length_plus_one
         |}];
      let line, character = position program "length_plus_one" in
      Client.print_definition client "other/tests/a.stag" ~line ~character;
      [%expect {| 0:18 -> other/stdlib/core/list.stag 421:4-421:19 |}])
;;

let%expect_test "definitions of the prelude's types, constructors and fields" =
  let a =
    "let f (x : option[int]) = x\n\
     let e : Core.Sexp.Parse_error.t = { message = \"\"; offset = 0; line = 0; \
     col = 0 }\n\
     let m = e.message\n\
     let t : Core.Sexp.t = Core.Sexp.Atom \"a\"\n"
  in
  Client.with_server
    ~files:(checkout @ [ "stag/tests/a.stag", a ])
    (fun client ->
      Client.did_open client "stag/tests/a.stag";
      [%expect {| |}];
      List.iter
        [ "option"; "Parse_error.t"; "message ="; ".message"; "Sexp.t"; "Atom" ]
        ~f:(fun pattern ->
          let offset =
            match pattern with
            | "Parse_error.t" | "Sexp.t" -> String.length pattern - 1
            | ".message" -> 1
            | _ -> 0
          in
          let line, character = position a pattern ~offset in
          Client.print_hover client "stag/tests/a.stag" ~line ~character;
          Client.print_definition client "stag/tests/a.stag" ~line ~character);
      [%expect
        {|
        0:11 0:11-0:17 ```stag type option ```
        0:11 -> stag/stdlib/prelude/prelude.stag 14:5-14:11
        1:30 1:8-1:31 ```stag type Core.Sexp.Parse_error.t ```
        1:30 -> stag/stdlib/core/sexp.stag 44:7-44:8
        1:36 1:36-1:43 ```stag prelude.Core.Sexp.Parse_error.message : string ```
        1:36 -> stag/stdlib/core/sexp.stag 44:12-44:19
        2:10 2:10-2:17 ```stag prelude.Core.Sexp.Parse_error.message : string ```
        2:10 -> stag/stdlib/core/sexp.stag 44:12-44:19
        3:18 3:8-3:19 ```stag type Core.Sexp.t ```
        3:18 -> stag/stdlib/core/sexp.stag 3:5-3:6
        3:32 3:22-3:36 ```stag prelude.Core.Sexp.Atom : Core.Sexp.t ```
        3:32 -> stag/stdlib/core/sexp.stag 3:9-3:13
        |}])
;;

let%expect_test "semantic tokens of a source of the prelude" =
  Client.with_server ~files:checkout (fun client ->
    Client.did_open client "stag/stdlib/core/bool.stag";
    Client.print_semantic_tokens client "stag/stdlib/core/bool.stag";
    [%expect
      {|
      0:0+3 Keyword "let"
      0:4+3 Function (declaration) "not"
      0:8+1 Operator "="
      0:10+4 Namespace "Prim"
      0:15+4 Namespace "Bool"
      0:20+3 Function "not"
      1:0+3 Keyword "let"
      1:4+5 Function (declaration) "equal"
      1:10+1 Operator "="
      1:12+4 Namespace "Prim"
      1:17+4 Namespace "Bool"
      1:22+5 Function "equal"
      3:0+3 Keyword "let"
      3:4+7 Function (declaration) "compare"
      3:12+1 Parameter (declaration) "a"
      3:14+1 Parameter (declaration) "b"
      3:16+1 Operator "="
      4:2+5 Keyword "match"
      4:9+1 Variable "a"
      4:12+1 Variable "b"
      4:15+4 Keyword "with"
      5:2+1 Operator "|"
      5:4+5 Keyword "false"
      5:11+4 Keyword "true"
      5:16+2 Operator "->"
      5:19+2 Number "-1"
      6:2+1 Operator "|"
      6:4+4 Keyword "true"
      6:10+5 Keyword "false"
      6:16+2 Operator "->"
      6:19+1 Number "1"
      7:2+1 Operator "|"
      7:6+2 Operator "->"
      7:9+1 Number "0"
      9:0+3 Keyword "let"
      9:4+9 Function (declaration) "to_string"
      9:14+1 Parameter (declaration) "b"
      9:16+1 Operator "="
      10:2+5 Keyword "match"
      10:8+1 Variable "b"
      10:10+4 Keyword "with"
      11:2+1 Operator "|"
      11:4+4 Keyword "true"
      11:9+2 Operator "->"
      11:12+6 String "\"true\""
      12:2+1 Operator "|"
      12:4+5 Keyword "false"
      12:10+2 Operator "->"
      12:13+7 String "\"false\""
      14:0+3 Keyword "let"
      14:4+9 Function (declaration) "of_string"
      14:14+1 Parameter (declaration) "s"
      14:16+1 Operator "="
      15:2+5 Keyword "match"
      15:8+1 Variable "s"
      15:10+4 Keyword "with"
      16:2+1 Operator "|"
      16:4+6 String "\"true\""
      16:11+2 Operator "->"
      16:14+4 Enum_member "Some"
      16:19+4 Keyword "true"
      17:2+1 Operator "|"
      17:4+7 String "\"false\""
      17:12+2 Operator "->"
      17:15+4 Enum_member "Some"
      17:20+5 Keyword "false"
      18:2+1 Operator "|"
      18:6+2 Operator "->"
      18:9+4 Enum_member "None"
      20:0+3 Keyword "let"
      20:4+13 Function (declaration) "of_string_exn"
      20:18+1 Parameter (declaration) "s"
      20:20+1 Operator "="
      21:2+5 Keyword "match"
      21:8+9 Function "of_string"
      21:18+1 Variable "s"
      21:20+4 Keyword "with"
      22:2+1 Operator "|"
      22:4+4 Enum_member "Some"
      22:9+1 Variable (declaration) "b"
      22:11+2 Operator "->"
      22:14+1 Variable "b"
      23:2+1 Operator "|"
      23:4+4 Enum_member "None"
      23:9+2 Operator "->"
      24:4+5 Function "raise"
      25:7+7 Enum_member "Failure"
      26:10+6 Namespace "String"
      26:17+6 Function "concat"
      26:24+2 String "\"\""
      26:28+37 String "\"Bool.of_string_exn: invalid bool \\\"\""
      26:67+1 Variable "s"
      26:70+4 String "\"\\\"\""
      |}])
;;

let%expect_test "stag, stag-build and the server agree on the prelude a \
                 program in a checkout sees, and a project's stanzas are \
                 inputs of its checks"
  =
  let main = "let x = Int.add only_in_checkout Lib.V.v\n" in
  Client.with_server
    ~files:
      (List.map checkout ~f:(fun (file, contents) ->
         ( file
         , if String.equal file "stag/stdlib/prelude/prelude.stag"
           then contents ^ "let only_in_checkout = 1\n"
           else contents ))
       @ [ "stag/proj/stag-project", ""
         ; "stag/proj/app/stag", "(executable (name app))"
         ; "stag/proj/app/main.stag", main
         ; "stag/proj/lib/stag", "(library (name lib))"
         ; "stag/proj/lib/v.stag", "let v = 1\n"
         ; "elsewhere/b.stag", main
         ])
    (fun client ->
      List.iter
        [ "stag/proj/app/main.stag"; "elsewhere/b.stag" ]
        ~f:(fun file ->
          print_s
            [%sexp
              (file : string)
              , (Pipeline_config.Prelude_choice.of_paths
                   [ Client.path client file ]
                 |> function
                 | Pipeline_config.Prelude_choice.Embedded -> "embedded"
                 | Checkout _ -> "checkout"
                 : string)]);
      [%expect
        {|
        (stag/proj/app/main.stag checkout)
        (elsewhere/b.stag embedded)
        |}];
      let build () =
        match Project.load ~root:(Client.path client "stag/proj") () with
        | Error diagnostics -> print_s [%sexp (diagnostics : Diagnostic.t list)]
        | Ok project ->
          let target = Option.value_exn (Project.find project "app") in
          (match
             Program.check
               ~output:ignore
               ~limits:Limits.unlimited
               project
               target
             |> Result.map_error ~f:List.return
             |> Result.bind ~f:(fun (_, checked) ->
               Stag_build.Pipeline.Checked.to_result checked)
           with
           | Ok (_ : Stag_driver.Driver.t) -> print_endline "checks"
           | Error diagnostics ->
             List.iter diagnostics ~f:(fun diagnostic ->
               print_string
                 (Diagnostic.to_string_hum ~contents:(Fn.const None) diagnostic)))
      in
      build ();
      [%expect
        {|
        File "app/main.stag", line 1, characters 33-36:
        Error: Unbound module Lib
        |}];
      Client.did_open client "stag/proj/app/main.stag";
      Client.did_open client "elsewhere/b.stag";
      [%expect
        {|
        diagnostics stag/proj/app/main.stag (version 1):
          0:33-0:36 error: Unbound module Lib
        diagnostics elsewhere/b.stag (version 1):
          0:16-0:32 error: Unbound value only_in_checkout
          0:33-0:36 error: Unbound module Lib
        |}];
      let checked =
        Stag_lsp.Checker.check
          ~limits:Limits.unlimited
          ~contents:(Fn.const None)
          (Client.path client "stag/proj/app/main.stag")
      in
      List.iter checked.depends_on ~f:(fun path ->
        print_endline (Client.relativize client path));
      [%expect
        {|
        stag/proj/stag-project
        stag/proj/app/stag
        stag/proj/lib/stag
        stag/stdlib/prelude/prelude.stag
        stag/stdlib/core/bitset.stag
        stag/stdlib/core/bitset.stagi
        stag/stdlib/core/bool.stag
        stag/stdlib/core/bool.stagi
        stag/stdlib/core/buffer.stag
        stag/stdlib/core/buffer.stagi
        stag/stdlib/core/bytes.stag
        stag/stdlib/core/bytes.stagi
        stag/stdlib/core/char.stag
        stag/stdlib/core/char.stagi
        stag/stdlib/core/copy.stag
        stag/stdlib/core/copy.stagi
        stag/stdlib/core/copy_free_derive.stag
        stag/stdlib/core/copy_free_derive.stagi
        stag/stdlib/core/deque.stag
        stag/stdlib/core/deque.stagi
        stag/stdlib/core/doubly_linked.stag
        stag/stdlib/core/doubly_linked.stagi
        stag/stdlib/core/free.stag
        stag/stdlib/core/free.stagi
        stag/stdlib/core/graph.stag
        stag/stdlib/core/graph.stagi
        stag/stdlib/core/hash_set.stag
        stag/stdlib/core/hash_set.stagi
        stag/stdlib/core/hashtbl.stag
        stag/stdlib/core/hashtbl.stagi
        stag/stdlib/core/heap.stag
        stag/stdlib/core/heap.stagi
        stag/stdlib/core/int.stag
        stag/stdlib/core/int.stagi
        stag/stdlib/core/intern.stag
        stag/stdlib/core/intern.stagi
        stag/stdlib/core/list.stag
        stag/stdlib/core/list.stagi
        stag/stdlib/core/lru.stag
        stag/stdlib/core/lru.stagi
        stag/stdlib/core/map.stag
        stag/stdlib/core/map.stagi
        stag/stdlib/core/memo.stag
        stag/stdlib/core/memo.stagi
        stag/stdlib/core/multimap.stag
        stag/stdlib/core/multimap.stagi
        stag/stdlib/core/nonempty_list.stag
        stag/stdlib/core/nonempty_list.stagi
        stag/stdlib/core/option.stag
        stag/stdlib/core/option.stagi
        stag/stdlib/core/ordered_map.stag
        stag/stdlib/core/ordered_map.stagi
        stag/stdlib/core/queue.stag
        stag/stdlib/core/queue.stagi
        stag/stdlib/core/result.stag
        stag/stdlib/core/result.stagi
        stag/stdlib/core/seq.stag
        stag/stdlib/core/seq.stagi
        stag/stdlib/core/set.stag
        stag/stdlib/core/set.stagi
        stag/stdlib/core/sexp.stag
        stag/stdlib/core/sexp.stagi
        stag/stdlib/core/sexp_derive.stag
        stag/stdlib/core/sexp_derive.stagi
        stag/stdlib/core/sexp_parser.stag
        stag/stdlib/core/sexp_parser.stagi
        stag/stdlib/core/sexp_printer.stag
        stag/stdlib/core/sexp_printer.stagi
        stag/stdlib/core/stack.stag
        stag/stdlib/core/stack.stagi
        stag/stdlib/core/string.stag
        stag/stdlib/core/string.stagi
        stag/stdlib/core/trie.stag
        stag/stdlib/core/trie.stagi
        stag/stdlib/core/union_find.stag
        stag/stdlib/core/union_find.stagi
        stag/stdlib/core/vec.stag
        stag/stdlib/core/vec.stagi
        stag/stdlib/core/worklist.stag
        stag/stdlib/core/worklist.stagi
        |}];
      let stanza = "(executable (name app) (libraries lib))" in
      Out_channel.write_all
        (Client.path client "stag/proj/app/stag")
        ~data:stanza;
      build ();
      [%expect {| checks |}])
;;

let%expect_test "stdlib .stagi files support hover, definition, symbols, \
                 semantic tokens and diagnostics"
  =
  Client.with_server ~files:checkout (fun client ->
    let bool_i = "stag/stdlib/core/bool.stagi" in
    let int_i = "stag/stdlib/core/int.stagi" in
    let sexp_i = "stag/stdlib/core/sexp.stagi" in
    Client.did_open client bool_i;
    Client.did_open client int_i;
    Client.did_open client sexp_i;
    [%expect {| |}];
    at client int_i "val succ" ~offset:4 ~f:Client.print_hover;
    at client int_i "val succ" ~offset:4 ~f:Client.print_definition;
    at client sexp_i "Of_sexp_error.t" ~offset:14 ~f:Client.print_hover;
    at client sexp_i "Of_sexp_error.t" ~offset:14 ~f:Client.print_definition;
    [%expect
      {|
      21:4 21:4-21:8 ```stag Core.Int.succ : int -> int ```
      21:4 -> stag/stdlib/core/int.stag 22:4-22:8
      14:41 14:27-14:42 ```stag type Core.Sexp.Of_sexp_error.t ```
      14:41 -> stag/stdlib/core/sexp.stag 17:7-17:8
      |}];
    (match
       Client.request
         client
         "textDocument/documentSymbol"
         (Client.text_document client bool_i)
     with
     | None -> print_endline "none"
     | Some json ->
       let symbols =
         match json with
         | `List items ->
           List.map items ~f:(fun item ->
             let sym = Lsp_types.DocumentSymbol.t_of_yojson item in
             let kind =
               match sym.kind with
               | Function -> "Function"
               | Variable -> "Variable"
               | Module -> "Module"
               | Interface -> "Interface"
               | Class -> "Class"
               | Enum -> "Enum"
               | Struct -> "Struct"
               | Constructor -> "Constructor"
               | other ->
                 Yojson.Safe.to_string (Lsp_types.SymbolKind.yojson_of_t other)
             in
             sym.name, kind)
         | _ -> []
       in
       print_s [%sexp (symbols : (string * string) list)]);
    [%expect
      {|
      ((not Function) (equal Function) (compare Function) (to_string Function)
       (of_string Function) (of_string_exn Function))
      |}];
    Client.print_semantic_tokens client bool_i;
    [%expect
      {|
      0:0+7 Variable "default"
      0:8+6 Macro "%apply"
      0:15+4 Namespace "Stag"
      0:20+3 Namespace "Sig"
      0:24+10 Function "const_vals"
      1:0+3 Keyword "val"
      1:4+3 Function (declaration) "not"
      1:10+4 Type "bool"
      1:15+1 Operator "@"
      1:19+2 Operator "->"
      1:22+4 Type "bool"
      2:0+3 Keyword "val"
      2:4+5 Function (declaration) "equal"
      2:12+4 Type "bool"
      2:17+1 Operator "@"
      2:21+2 Operator "->"
      2:25+4 Type "bool"
      2:30+1 Operator "@"
      2:34+2 Operator "->"
      2:37+4 Type "bool"
      2:43+1 Operator "@"
      2:47+1 Operator ">"
      2:48+1 Operator "="
      2:50+2 Variable "gc"
      3:0+3 Keyword "val"
      3:4+7 Function (declaration) "compare"
      3:14+4 Type "bool"
      3:19+1 Operator "@"
      3:23+2 Operator "->"
      3:26+4 Type "bool"
      3:31+1 Operator "@"
      3:35+2 Operator "->"
      3:38+3 Type "int"
      3:42+1 Operator "@"
      4:0+3 Keyword "val"
      4:4+9 Function (declaration) "to_string"
      4:16+4 Type "bool"
      4:21+1 Operator "@"
      4:25+2 Operator "->"
      4:28+6 Type "string"
      4:35+1 Operator "@"
      5:0+3 Keyword "val"
      5:4+9 Function (declaration) "of_string"
      5:16+6 Type "string"
      5:23+1 Operator "@"
      5:27+2 Operator "->"
      5:30+6 Type "option"
      5:37+4 Type "bool"
      5:43+1 Operator "@"
      6:0+3 Keyword "val"
      6:4+13 Function (declaration) "of_string_exn"
      6:20+6 Type "string"
      6:27+1 Operator "@"
      6:31+2 Operator "->"
      6:34+4 Type "bool"
      6:39+1 Operator "@"
      |}];
    Client.did_change
      client
      bool_i
      ~version:2
      (String.substr_replace_first
         (contents bool_i)
         ~pattern:"val not : bool @ _ -> bool"
         ~with_:"val not : string -> bool");
    [%expect
      {|
      diagnostics stag/stdlib/core/bool.stagi (version 2):
        1:0-1:24 error: The value not has type bool -> bool, which is not as general as the type string -> bool of the signature
          related stag/stdlib/core/bool.stag 0:0-0:23: The module defines it here
      diagnostics stag/stdlib/core/option.stag:
        7:25-7:36 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/result.stag:
        7:26-7:35 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/sexp.stag:
        561:51-561:69 error: This expression has type bool but an expression was expected of type string
        562:52-562:70 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/sexp_parser.stag:
        33:30-33:58 error: This expression has type bool but an expression was expected of type string
        121:26-121:54 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/sexp_printer.stag:
        48:20-48:42 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/string.stag:
        63:26-63:63 error: This expression has type bool but an expression was expected of type string
      diagnostics stag/stdlib/core/string.stagi:
        21:0-21:78 error: The value exists has type (char -> string) -> string -> bool, which is not as general as the type (char -> bool) -> string -> bool of the signature
          related stag/stdlib/core/string.stag 63:0-63:63: The module defines it here
      |}];
    Client.did_change client bool_i ~version:3 (contents bool_i);
    [%expect
      {|
      diagnostics stag/stdlib/core/bool.stagi (version 3): none
      diagnostics stag/stdlib/core/option.stag: none
      diagnostics stag/stdlib/core/result.stag: none
      diagnostics stag/stdlib/core/sexp.stag: none
      diagnostics stag/stdlib/core/sexp_parser.stag: none
      diagnostics stag/stdlib/core/sexp_printer.stag: none
      diagnostics stag/stdlib/core/string.stag: none
      diagnostics stag/stdlib/core/string.stagi: none
      |}])
;;
