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

let%expect_test "LSP symbols and semantic tokens on coroutines" =
  let co_stag =
    {|type co['k] = (int @ local =[string @ global]=> bool @ local)['k]
type fn_u = (int => string)[_]
let gen = fun x =>
  let r = yield x in
  yield_from c r
let add = fun (a, b) =>> Int.add a b
|}
  in
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/co.stag", co_stag
      ]
    (fun client ->
      Client.did_open client "lib/co.stag";
      print_endline "-- symbols --";
      print_symbols client "lib/co.stag";
      print_endline "-- semantic tokens --";
      Client.print_semantic_tokens client "lib/co.stag";
      [%expect
        {|
        diagnostics lib/co.stag (version 1):
          0:14-0:65 error: Unsupported: coroutine types are not yet supported in the typechecker
          1:12-1:30 error: Unsupported: unboxed arrow types are not yet supported in the typechecker
          2:10-4:16 error: Unsupported: coroutine expressions are not yet supported in the typechecker
          5:10-5:36 error: Unsupported: unboxed closure expressions are not yet supported in the typechecker
        -- symbols --
        [
          {
            "children": [],
            "kind": 5,
            "name": "co",
            "range": {
              "start": { "line": 0, "character": 0 },
              "end": { "line": 0, "character": 65 }
            },
            "selectionRange": {
              "start": { "line": 0, "character": 5 },
              "end": { "line": 0, "character": 7 }
            }
          },
          {
            "children": [],
            "kind": 5,
            "name": "fn_u",
            "range": {
              "start": { "line": 1, "character": 0 },
              "end": { "line": 1, "character": 30 }
            },
            "selectionRange": {
              "start": { "line": 1, "character": 5 },
              "end": { "line": 1, "character": 9 }
            }
          },
          {
            "children": [],
            "kind": 12,
            "name": "gen",
            "range": {
              "start": { "line": 2, "character": 0 },
              "end": { "line": 4, "character": 16 }
            },
            "selectionRange": {
              "start": { "line": 2, "character": 4 },
              "end": { "line": 2, "character": 7 }
            }
          },
          {
            "children": [],
            "kind": 12,
            "name": "add",
            "range": {
              "start": { "line": 5, "character": 0 },
              "end": { "line": 5, "character": 36 }
            },
            "selectionRange": {
              "start": { "line": 5, "character": 4 },
              "end": { "line": 5, "character": 7 }
            }
          }
        ]
        -- semantic tokens --
        0:0+4 Keyword "type"
        0:5+2 Type (declaration) "co"
        0:8+2 Type_parameter "'k"
        0:12+1 Operator "="
        0:15+3 Type "int"
        0:19+1 Operator "@"
        0:21+5 Variable "local"
        0:27+1 Operator "="
        0:29+6 Type "string"
        0:36+1 Operator "@"
        0:38+6 Variable "global"
        0:45+2 Operator "=>"
        0:48+4 Type "bool"
        0:53+1 Operator "@"
        0:55+5 Variable "local"
        0:62+2 Type_parameter "'k"
        1:0+4 Keyword "type"
        1:5+4 Type (declaration) "fn_u"
        1:10+1 Operator "="
        1:13+3 Type "int"
        1:17+2 Operator "=>"
        1:20+6 Type "string"
        2:0+3 Keyword "let"
        2:4+3 Function (declaration) "gen"
        2:8+1 Operator "="
        2:10+3 Keyword "fun"
        2:14+1 Parameter (declaration) "x"
        2:16+2 Operator "=>"
        3:2+3 Keyword "let"
        3:6+1 Variable (declaration) "r"
        3:8+1 Operator "="
        3:10+5 Keyword "yield"
        3:16+1 Variable "x"
        3:18+2 Keyword "in"
        4:2+10 Keyword "yield_from"
        4:13+1 Variable "c"
        4:15+1 Variable "r"
        5:0+3 Keyword "let"
        5:4+3 Function (declaration) "add"
        5:8+1 Operator "="
        5:10+3 Keyword "fun"
        5:15+1 Parameter (declaration) "a"
        5:18+1 Parameter (declaration) "b"
        5:21+3 Operator "=>>"
        5:25+3 Namespace "Int"
        5:29+3 Variable "add"
        5:33+1 Variable "a"
        5:35+1 Variable "b"
        |}])
;;
