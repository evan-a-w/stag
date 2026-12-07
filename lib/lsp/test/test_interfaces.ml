open! Import

let project =
  [ "stag-project", ""
  ; "lib/stag", "(library (name lib))"
  ; ( "lib/counter.stag"
    , {|type t = int
let make (n : int) : t = n
let get (t : t) = t
let secret = 1
|}
    )
  ; "lib/counter.stagi", {|type t
val make : int -> t
val get : t -> int
|}
  ; "app/stag", "(executable (name app) (libraries lib))"
  ; ( "app/main.stag"
    , {|let c : Lib.Counter.t = Lib.Counter.make 1
let n = Lib.Counter.get c
|}
    )
  ]
;;

let%expect_test "hover and definitions through a file's interface" =
  Client.with_server ~files:project (fun client ->
    Client.did_open client "app/main.stag";
    [%expect {| |}];
    List.iter
      [ 0, 20; 0, 36; 1, 21 ]
      ~f:(fun (line, character) ->
        Client.print_hover client "app/main.stag" ~line ~character;
        Client.print_definition client "app/main.stag" ~line ~character);
    [%expect
      {|
      0:20 0:8-0:21 ```stag type Lib.Counter.t ```
      0:20 -> lib/counter.stag 0:5-0:6
      0:36 0:24-0:40 ```stag Lib.Counter.make : int -> Lib.Counter.t ```
      0:36 -> lib/counter.stag 1:4-1:8
      1:21 1:8-1:23 ```stag Lib.Counter.get : Lib.Counter.t -> int ```
      1:21 -> lib/counter.stag 2:4-2:7
      |}];
    Client.did_open client "lib/counter.stagi";
    [%expect {| |}];
    List.iter
      [ 1, 18; 1, 5; 2, 5 ]
      ~f:(fun (line, character) ->
        Client.print_hover client "lib/counter.stagi" ~line ~character;
        Client.print_definition client "lib/counter.stagi" ~line ~character);
    [%expect
      {|
      1:18 1:18-1:19 ```stag type Lib.Counter.t ```
      1:18 -> lib/counter.stag 0:5-0:6
      1:5 1:4-1:8 ```stag Lib.Counter.make : int -> Lib.Counter.t ```
      1:5 -> lib/counter.stag 1:4-1:8
      2:5 2:4-2:7 ```stag Lib.Counter.get : Lib.Counter.t -> int ```
      2:5 -> lib/counter.stag 2:4-2:7
      |}])
;;

let%expect_test "diagnostics of an interface" =
  Client.with_server
    ~files:
      [ "a.stag", "let x = 1\nlet y = 2\n"
      ; "a.stagi", "val x : string\n[%%generated]\n"
      ]
    (fun client ->
      Client.did_open client "a.stagi";
      [%expect
        {|
        diagnostics a.stagi (version 1):
          0:0-0:14 error: The value x has type int, which is not as general as the type string of the signature
            related a.stag 0:0-0:9: The module defines it here
          1:0-1:13 error: This [%%generated] block is out of date: its correction is written to the .corrected file
        |}];
      Client.did_open client "a.stag";
      [%expect {| |}])
;;

let%expect_test "hover and definitions through a library's interface" =
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/counter.stag", "let make (n : int) = n\nlet hidden = 1\n"
      ; "lib/lib.stagi", "module Counter : sig\n  val make : int -> int\nend\n"
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; ( "app/main.stag"
        , "let c = Lib.Counter.make 1\nlet d = Lib.Counter.hidden\n" )
      ]
    (fun client ->
      Client.did_open client "app/main.stag";
      Client.print_hover client "app/main.stag" ~line:0 ~character:21;
      Client.print_definition client "app/main.stag" ~line:0 ~character:21;
      Client.did_open client "lib/lib.stagi";
      Client.print_hover client "lib/lib.stagi" ~line:1 ~character:7;
      Client.print_definition client "lib/lib.stagi" ~line:1 ~character:7;
      [%expect
        {|
        diagnostics app/main.stag (version 1):
          1:8-1:26 error: Unbound value Lib.Counter.hidden (the signature of Lib.Counter hides it)
        0:21 0:8-0:24 ```stag Lib.Counter.make : int -> int ```
        0:21 -> lib/counter.stag 0:4-0:8
        1:7 1:6-1:10 ```stag Lib.Counter.make : int -> int ```
        1:7 -> lib/counter.stag 0:4-0:8
        |}])
;;

let%expect_test "semantic tokens and document symbols for .stagi files" =
  let print_symbols client file =
    match
      Client.request
        client
        "textDocument/documentSymbol"
        (Client.text_document client file)
    with
    | None -> print_endline "none"
    | Some json -> Client.print_json client json
  in
  Client.with_server ~files:project (fun client ->
    Client.did_open client "lib/counter.stagi";
    print_endline "-- tokens --";
    Client.print_semantic_tokens client "lib/counter.stagi";
    print_endline "-- symbols --";
    print_symbols client "lib/counter.stagi";
    [%expect
      {|
      -- tokens --
      0:0+4 Keyword "type"
      0:5+1 Type (declaration) "t"
      1:0+3 Keyword "val"
      1:4+4 Function (declaration) "make"
      1:11+3 Type "int"
      1:15+2 Operator "->"
      1:18+1 Type "t"
      2:0+3 Keyword "val"
      2:4+3 Function (declaration) "get"
      2:10+1 Type "t"
      2:12+2 Operator "->"
      2:15+3 Type "int"
      -- symbols --
      [
        {
          "children": [],
          "kind": 5,
          "name": "t",
          "range": {
            "start": { "line": 0, "character": 0 },
            "end": { "line": 0, "character": 6 }
          },
          "selectionRange": {
            "start": { "line": 0, "character": 5 },
            "end": { "line": 0, "character": 6 }
          }
        },
        {
          "children": [],
          "kind": 12,
          "name": "make",
          "range": {
            "start": { "line": 1, "character": 0 },
            "end": { "line": 1, "character": 19 }
          },
          "selectionRange": {
            "start": { "line": 1, "character": 4 },
            "end": { "line": 1, "character": 8 }
          }
        },
        {
          "children": [],
          "kind": 12,
          "name": "get",
          "range": {
            "start": { "line": 2, "character": 0 },
            "end": { "line": 2, "character": 18 }
          },
          "selectionRange": {
            "start": { "line": 2, "character": 4 },
            "end": { "line": 2, "character": 7 }
          }
        }
      ]
      |}])
;;

let%expect_test "orphan library .stagi with syntax error still seals the \
                 library"
  =
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/counter.stag", "let make (n : int) = n\nlet hidden = 1\n"
      ; "lib/lib.stagi", "module Counter : sig\n  val make : int -> int\nend\n"
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; ( "app/main.stag"
        , "let c = Lib.Counter.make 1\nlet d = Lib.Counter.hidden\n" )
      ]
    (fun client ->
      Client.did_open client "app/main.stag";
      Client.did_open client "lib/lib.stagi";
      [%expect
        {|
        diagnostics app/main.stag (version 1):
          1:8-1:26 error: Unbound value Lib.Counter.hidden (the signature of Lib.Counter hides it)
        |}];
      (* Introducing a syntax error after [module Counter] keeps [Lib] sealed by
         the recovered items before the error: [hidden] stays hidden. *)
      Client.did_change
        client
        "lib/lib.stagi"
        ~version:2
        "module Counter : sig\n  val make : int -> int\nend\nval broken = (\n";
      [%expect
        {|
        diagnostics lib/lib.stagi (version 2):
          3:11-3:12 error: Expected `:`, found `=`
        |}])
;;

let%expect_test "curried arrow in .stagi is classified as Function" =
  let print_symbols client file =
    match
      Client.request
        client
        "textDocument/documentSymbol"
        (Client.text_document client file)
    with
    | None -> print_endline "none"
    | Some json -> Client.print_json client json
  in
  Client.with_server
    ~files:
      [ "a.stag", "let f (x : int) (y : int) = Int.add x y\n"
      ; "a.stagi", "val f : int -> @(local) int -> int\n"
      ]
    (fun client ->
      Client.did_open client "a.stagi";
      print_endline "-- tokens --";
      Client.print_semantic_tokens client "a.stagi";
      print_endline "-- symbols --";
      print_symbols client "a.stagi";
      [%expect
        {|
        -- tokens --
        0:0+3 Keyword "val"
        0:4+1 Function (declaration) "f"
        0:8+3 Type "int"
        0:12+2 Operator "->"
        0:15+1 Operator "@"
        0:17+5 Variable "local"
        0:24+3 Type "int"
        0:28+2 Operator "->"
        0:31+3 Type "int"
        -- symbols --
        [
          {
            "children": [],
            "kind": 12,
            "name": "f",
            "range": {
              "start": { "line": 0, "character": 0 },
              "end": { "line": 0, "character": 34 }
            },
            "selectionRange": {
              "start": { "line": 0, "character": 4 },
              "end": { "line": 0, "character": 5 }
            }
          }
        ]
        |}])
;;
