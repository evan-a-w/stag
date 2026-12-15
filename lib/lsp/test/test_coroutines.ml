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
type fn_u['k] = (int => string)['k]
let gen = fun x =>
  let r = yield x in
  let mut c = fun (y : int) => (yield y; 1) in
  yield_from (&c) r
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
      print_endline "-- hovers --";
      List.iter
        [ 2, 4; 2, 10; 3, 10; 4, 6; 5, 2; 6, 4 ]
        ~f:(fun (line, character) ->
          Client.print_hover client "lib/co.stag" ~line ~character);
      [%expect
        {|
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
              "end": { "line": 1, "character": 35 }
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
              "end": { "line": 5, "character": 19 }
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
              "start": { "line": 6, "character": 0 },
              "end": { "line": 6, "character": 36 }
            },
            "selectionRange": {
              "start": { "line": 6, "character": 4 },
              "end": { "line": 6, "character": 7 }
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
        1:10+2 Type_parameter "'k"
        1:14+1 Operator "="
        1:17+3 Type "int"
        1:21+2 Operator "=>"
        1:24+6 Type "string"
        1:32+2 Type_parameter "'k"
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
        4:2+3 Keyword "let"
        4:6+3 Keyword "mut"
        4:10+1 Function (declaration) "c"
        4:12+1 Operator "="
        4:14+3 Keyword "fun"
        4:19+1 Parameter (declaration) "y"
        4:23+3 Type "int"
        4:28+2 Operator "=>"
        4:32+5 Keyword "yield"
        4:38+1 Variable "y"
        4:41+1 Number "1"
        4:44+2 Keyword "in"
        5:2+10 Keyword "yield_from"
        5:14+1 Operator "&"
        5:15+1 Variable "c"
        5:18+1 Variable "r"
        6:0+3 Keyword "let"
        6:4+3 Function (declaration) "add"
        6:8+1 Operator "="
        6:10+3 Keyword "fun"
        6:15+1 Parameter (declaration) "a"
        6:18+1 Parameter (declaration) "b"
        6:21+3 Operator "=>>"
        6:25+3 Namespace "Int"
        6:29+3 Function "add"
        6:33+1 Variable "a"
        6:35+1 Variable "b"
        -- hovers --
        2:4 2:4-2:7 ```stag Lib.Co.gen : (int =[int]=> int)[<coroutine at lib/co.stag:3:10-6:19>] ```
        2:10 2:10-5:19 ```stag (int =[int]=> int)[<coroutine at lib/co.stag:3:10-6:19>] ```
        3:10 3:10-3:17 ```stag int ```
        4:6 4:2-5:19 ```stag int ```
        5:2 5:2-5:19 ```stag int ```
        6:4 6:4-6:7 ```stag Lib.Co.add : (int * int => int)[<coroutine at lib/co.stag:7:10-36>] ```
        |}])
;;
