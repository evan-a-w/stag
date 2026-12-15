open! Import

let print_symbols client file =
  match
    Client.request
      client
      "textDocument/documentSymbol"
      (Client.text_document client file)
  with
  | None -> print_endline "none"
  | Some json -> Client.print_json client json
;;

let%expect_test "LSP symbols, semantic tokens, hover, definition, and \
                 declaration on macros"
  =
  let lib_stagi =
    {|default %apply.Stag.Sig.const_vals
val answer : int
val%apply.Stag.Sig.id inc : int -> int
|}
  in
  let lib_stag =
    {|let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]

let wrap_expr (e : Stag.Expr.t) : Stag.Expr.t = e

let answer = 41

let%apply.id_top inc x =
  let%apply.wrap_expr y = Int.add x 1 in
  y
|}
  in
  let rest_stag =
    {|let id_all (ts : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] = ts

%%apply.id_all
let value = Lib.M.inc Lib.M.answer
|}
  in
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/m.stagi", lib_stagi
      ; "lib/m.stag", lib_stag
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; "app/main.stag", rest_stag
      ]
    (fun client ->
      Client.did_open client "lib/m.stagi";
      Client.did_open client "lib/m.stag";
      Client.did_open client "app/main.stag";
      print_endline "-- m.stagi symbols --";
      print_symbols client "lib/m.stagi";
      print_endline "-- m.stagi tokens --";
      Client.print_semantic_tokens client "lib/m.stagi";
      print_endline "-- m.stagi hover --";
      Client.print_hover client "lib/m.stagi" ~line:0 ~character:25;
      Client.print_hover client "lib/m.stagi" ~line:1 ~character:5;
      Client.print_hover client "lib/m.stagi" ~line:2 ~character:23;
      print_endline "-- m.stag symbols --";
      print_symbols client "lib/m.stag";
      print_endline "-- m.stag hover --";
      Client.print_hover client "lib/m.stag" ~line:6 ~character:11;
      Client.print_hover client "lib/m.stag" ~line:6 ~character:18;
      Client.print_hover client "lib/m.stag" ~line:7 ~character:13;
      print_endline "-- m.stag definition --";
      Client.print_definition client "lib/m.stag" ~line:6 ~character:11;
      Client.print_definition client "lib/m.stag" ~line:7 ~character:13;
      print_endline "-- m.stag declaration --";
      Client.print_declaration client "lib/m.stag" ~line:6 ~character:18;
      print_endline "-- main.stag tokens --";
      Client.print_semantic_tokens client "app/main.stag";
      print_endline "-- main.stag hover & def --";
      Client.print_hover client "app/main.stag" ~line:2 ~character:9;
      Client.print_definition client "app/main.stag" ~line:2 ~character:9;
      Client.print_hover client "app/main.stag" ~line:3 ~character:5;
      [%expect
        {|
        -- m.stagi symbols --
        [
          {
            "children": [],
            "kind": 13,
            "name": "answer",
            "range": {
              "start": { "line": 1, "character": 0 },
              "end": { "line": 1, "character": 16 }
            },
            "selectionRange": {
              "start": { "line": 1, "character": 4 },
              "end": { "line": 1, "character": 10 }
            }
          },
          {
            "children": [],
            "kind": 12,
            "name": "inc",
            "range": {
              "start": { "line": 2, "character": 0 },
              "end": { "line": 2, "character": 38 }
            },
            "selectionRange": {
              "start": { "line": 2, "character": 22 },
              "end": { "line": 2, "character": 25 }
            }
          }
        ]
        -- m.stagi tokens --
        0:0+7 Variable "default"
        0:8+6 Macro "%apply"
        0:15+4 Namespace "Stag"
        0:20+3 Namespace "Sig"
        0:24+10 Function "const_vals"
        1:0+3 Keyword "val"
        1:4+6 Variable (declaration) "answer"
        1:13+3 Type "int"
        2:0+3 Keyword "val"
        2:3+6 Macro "%apply"
        2:10+4 Namespace "Stag"
        2:15+3 Namespace "Sig"
        2:19+2 Function "id"
        2:22+3 Function (declaration) "inc"
        2:28+3 Type "int"
        2:32+2 Operator "->"
        2:35+3 Type "int"
        -- m.stagi hover --
        0:25 0:15-0:34 ```stag prelude.Stag.Sig.const_vals : Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t] ```
        1:5 1:4-1:10 ```stag Lib.M.answer : int ```
        2:23 2:22-2:25 ```stag Lib.M.inc : int -> int ```
        -- m.stag symbols --
        [
          {
            "children": [],
            "kind": 12,
            "name": "id_top",
            "range": {
              "start": { "line": 0, "character": 0 },
              "end": { "line": 0, "character": 64 }
            },
            "selectionRange": {
              "start": { "line": 0, "character": 4 },
              "end": { "line": 0, "character": 10 }
            }
          },
          {
            "children": [],
            "kind": 12,
            "name": "wrap_expr",
            "range": {
              "start": { "line": 2, "character": 0 },
              "end": { "line": 2, "character": 49 }
            },
            "selectionRange": {
              "start": { "line": 2, "character": 4 },
              "end": { "line": 2, "character": 13 }
            }
          },
          {
            "children": [],
            "kind": 13,
            "name": "answer",
            "range": {
              "start": { "line": 4, "character": 0 },
              "end": { "line": 4, "character": 15 }
            },
            "selectionRange": {
              "start": { "line": 4, "character": 4 },
              "end": { "line": 4, "character": 10 }
            }
          },
          {
            "children": [],
            "kind": 12,
            "name": "inc",
            "range": {
              "start": { "line": 6, "character": 0 },
              "end": { "line": 8, "character": 3 }
            },
            "selectionRange": {
              "start": { "line": 6, "character": 17 },
              "end": { "line": 6, "character": 20 }
            }
          }
        ]
        -- m.stag hover --
        6:11 6:10-6:16 ```stag Lib.M.id_top : Stag.Toplevel.t -> list[Stag.Toplevel.t] ```
        6:18 6:17-6:20 ```stag Lib.M.inc : int -> int ```
        7:13 7:12-7:21 ```stag Lib.M.wrap_expr : Stag.Expr.t -> Stag.Expr.t ```
        -- m.stag definition --
        6:11 -> lib/m.stag 0:4-0:10
        7:13 -> lib/m.stag 2:4-2:13
        -- m.stag declaration --
        6:18 -> lib/m.stagi 2:22-2:25
        -- main.stag tokens --
        0:0+3 Keyword "let"
        0:4+6 Function (declaration) "id_all"
        0:12+2 Parameter (declaration) "ts"
        0:17+4 Type "list"
        0:22+4 Namespace "Stag"
        0:27+8 Namespace "Toplevel"
        0:36+1 Type "t"
        0:42+4 Type "list"
        0:47+4 Namespace "Stag"
        0:52+8 Namespace "Toplevel"
        0:61+1 Type "t"
        0:64+1 Operator "="
        0:66+2 Variable "ts"
        2:0+7 Macro "%%apply"
        2:8+6 Function "id_all"
        3:0+3 Keyword "let"
        3:4+5 Variable (declaration) "value"
        3:10+1 Operator "="
        3:12+3 Namespace "Lib"
        3:16+1 Namespace "M"
        3:18+3 Function "inc"
        3:22+3 Namespace "Lib"
        3:26+1 Namespace "M"
        3:28+6 Variable "answer"
        -- main.stag hover & def --
        2:9 2:8-2:14 ```stag Main.id_all : list[Stag.Toplevel.t] -> list[Stag.Toplevel.t] ```
        2:9 -> app/main.stag 0:4-0:10
        3:5 3:4-3:9 ```stag Main.value : int ```
        |}])
;;

let%expect_test "LSP hover and definition on let%apply binder and complex \
                 macro expr"
  =
  let m_stag =
    {|type cfg = { wrap : Stag.Toplevel.t -> list[Stag.Toplevel.t] }
let id_top (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [tl]
let cfg = { wrap = id_top }
let wrap_expr (e : Stag.Expr.t) : Stag.Expr.t = e

let%apply.(cfg.wrap) inc x =
  let%apply.wrap_expr y = Int.add x 1 in
  y
|}
  in
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "app/stag", "(executable (name app))"
      ; "app/m.stag", m_stag
      ]
    (fun client ->
      Client.did_open client "app/m.stag";
      print_endline "-- hover cfg.wrap field in macro expr --";
      Client.print_hover client "app/m.stag" ~line:5 ~character:16;
      print_endline "-- def cfg.wrap field in macro expr --";
      Client.print_definition client "app/m.stag" ~line:5 ~character:16;
      print_endline "-- hover let%apply binder y --";
      Client.print_hover client "app/m.stag" ~line:6 ~character:22;
      print_endline "-- hover let%apply use y --";
      Client.print_hover client "app/m.stag" ~line:7 ~character:2;
      print_endline "-- def let%apply use y --";
      Client.print_definition client "app/m.stag" ~line:7 ~character:2;
      [%expect
        {|
        -- hover cfg.wrap field in macro expr --
        5:16 5:15-5:19 ```stag M.wrap : Stag.Toplevel.t -> list[Stag.Toplevel.t] ```
        -- def cfg.wrap field in macro expr --
        5:16 -> app/m.stag 0:13-0:17
        -- hover let%apply binder y --
        6:22 6:22-6:23 ```stag y : int ```
        -- hover let%apply use y --
        7:2 7:2-7:3 ```stag y : int ```
        -- def let%apply use y --
        7:2 -> app/m.stag 6:22-6:23
        |}])
;;
