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

let%expect_test "textDocument/declaration jumps to .stagi and falls back to \
                 .stag"
  =
  let files =
    [ "stag-project", ""
    ; "lib/stag", "(library (name lib))"
    ; ( "lib/shapes.stagi"
      , {|type point = { x : int; y : int }
type shape = Circle of int | Rect of point
exception Bad of string
module type S = sig
  type t
  val get : t -> int
end
module Sub : sig
  val value : int
end
val area : shape -> int
|}
      )
    ; ( "lib/shapes.stag"
      , {|type point = { x : int; y : int }
type shape = Circle of int | Rect of point
exception Bad of string
module type S = sig
  type t
  val get : t -> int
end
module Sub = struct
  let value = 42
  let hidden = 0
end
let helper (n : int) = Int.add n Sub.hidden
let area (s : shape) =
  match s with
  | Circle r -> helper (Int.mul r r)
  | Rect p -> Int.mul p.x p.y
|}
      )
    ; "lib/plain.stag", "type t = int\nlet id (x : t) = x\n"
    ; "app/stag", "(executable (name app) (libraries lib))"
    ; ( "app/main.stag"
      , {|let p : Lib.Shapes.point = { x = 2; y = 3 }
let s = Lib.Shapes.Rect p
let a = Lib.Shapes.area s
let v = Lib.Shapes.Sub.value
let bad (_ : unit) = raise (Lib.Shapes.Bad "oops")
module Impl : Lib.Shapes.S = struct
  type t = int
  let get x = x
end
let plain_val : Lib.Plain.t = Lib.Plain.id a
|}
      )
    ]
  in
  let print_def_decl client file positions =
    List.iter positions ~f:(fun (line, character) ->
      printf "def  ";
      Client.print_definition client file ~line ~character;
      printf "decl ";
      Client.print_declaration client file ~line ~character)
  in
  Client.with_server ~files (fun client ->
    Client.did_open client "app/main.stag";
    Client.did_open client "lib/shapes.stag";
    Client.did_open client "lib/shapes.stagi";
    [%expect {| |}];
    print_endline "-- call sites in app/main.stag --";
    print_def_decl
      client
      "app/main.stag"
      [ 0, 20 (* Lib.Shapes.point *)
      ; 0, 29 (* record field x *)
      ; 1, 20 (* variant ctor Lib.Shapes.Rect *)
      ; 1, 24 (* toplevel var p in app/main.stag, no .stagi *)
      ; 2, 20 (* val Lib.Shapes.area *)
      ; 3, 24 (* nested module val Lib.Shapes.Sub.value *)
      ; 4, 40 (* exception Lib.Shapes.Bad *)
      ; 5, 25 (* module type Lib.Shapes.S *)
      ; 9, 26 (* Lib.Plain.t, no .stagi *)
      ; 9, 41 (* Lib.Plain.id, no .stagi *)
      ];
    [%expect
      {|
      -- call sites in app/main.stag --
      def  0:20 -> lib/shapes.stag 0:5-0:10
      decl 0:20 -> lib/shapes.stagi 0:5-0:10
      def  0:29 -> lib/shapes.stag 0:15-0:16
      decl 0:29 -> lib/shapes.stagi 0:15-0:16
      def  1:20 -> lib/shapes.stag 1:29-1:33
      decl 1:20 -> lib/shapes.stagi 1:29-1:33
      def  1:24 -> app/main.stag 0:4-0:5
      decl 1:24 -> app/main.stag 0:4-0:5
      def  2:20 -> lib/shapes.stag 12:4-12:8
      decl 2:20 -> lib/shapes.stagi 10:4-10:8
      def  3:24 -> lib/shapes.stag 8:6-8:11
      decl 3:24 -> lib/shapes.stagi 8:6-8:11
      def  4:40 -> lib/shapes.stag 2:10-2:13
      decl 4:40 -> lib/shapes.stagi 2:10-2:13
      def  5:25 -> lib/shapes.stag 3:12-3:13
      decl 5:25 -> lib/shapes.stagi 3:12-3:13
      def  9:26 -> lib/plain.stag 0:5-0:6
      decl 9:26 -> lib/plain.stag 0:5-0:6
      def  9:41 -> lib/plain.stag 1:4-1:6
      decl 9:41 -> lib/plain.stag 1:4-1:6
      |}];
    print_endline "-- binders and internals in lib/shapes.stag --";
    print_def_decl
      client
      "lib/shapes.stag"
      [ 0, 6 (* type point binder *)
      ; 0, 15 (* field x binder *)
      ; 1, 14 (* ctor Circle binder *)
      ; 2, 11 (* exception Bad binder *)
      ; 3, 12 (* module type S binder *)
      ; 7, 8 (* module Sub binder *)
      ; 8, 7 (* let value binder *)
      ; 9, 7 (* unexported let hidden binder *)
      ; 11, 5 (* unexported let helper binder *)
      ; 11, 31 (* local param n *)
      ; 11, 39 (* unexported Sub.hidden call *)
      ; 12, 5 (* exported let area binder *)
      ; 14, 16 (* unexported helper call *)
      ; 15, 22 (* local pattern var p *)
      ; 15, 24 (* field p.x *)
      ];
    [%expect
      {|
      -- binders and internals in lib/shapes.stag --
      def  0:6 -> lib/shapes.stag 0:5-0:10
      decl 0:6 -> lib/shapes.stagi 0:5-0:10
      def  0:15 -> lib/shapes.stag 0:15-0:16
      decl 0:15 -> lib/shapes.stagi 0:15-0:16
      def  1:14 -> lib/shapes.stag 1:13-1:19
      decl 1:14 -> lib/shapes.stagi 1:13-1:19
      def  2:11 -> lib/shapes.stag 2:10-2:13
      decl 2:11 -> lib/shapes.stagi 2:10-2:13
      def  3:12 -> lib/shapes.stag 3:12-3:13
      decl 3:12 -> lib/shapes.stagi 3:12-3:13
      def  7:8 -> lib/shapes.stag 7:7-7:10
      decl 7:8 -> lib/shapes.stagi 7:7-7:10
      def  8:7 -> lib/shapes.stag 8:6-8:11
      decl 8:7 -> lib/shapes.stagi 8:6-8:11
      def  9:7 -> lib/shapes.stag 9:6-9:12
      decl 9:7 -> lib/shapes.stag 9:6-9:12
      def  11:5 -> lib/shapes.stag 11:4-11:10
      decl 11:5 -> lib/shapes.stag 11:4-11:10
      def  11:31 -> lib/shapes.stag 11:12-11:13
      decl 11:31 -> lib/shapes.stag 11:12-11:13
      def  11:39 -> lib/shapes.stag 9:6-9:12
      decl 11:39 -> lib/shapes.stag 9:6-9:12
      def  12:5 -> lib/shapes.stag 12:4-12:8
      decl 12:5 -> lib/shapes.stagi 10:4-10:8
      def  14:16 -> lib/shapes.stag 11:4-11:10
      decl 14:16 -> lib/shapes.stag 11:4-11:10
      def  15:22 -> lib/shapes.stag 15:9-15:10
      decl 15:22 -> lib/shapes.stag 15:9-15:10
      def  15:24 -> lib/shapes.stag 0:15-0:16
      decl 15:24 -> lib/shapes.stagi 0:15-0:16
      |}];
    print_endline "-- declarations in lib/shapes.stagi --";
    print_def_decl
      client
      "lib/shapes.stagi"
      [ 0, 15 (* field x in .stagi *)
      ; 1, 14 (* ctor Circle in .stagi *)
      ; 2, 11 (* exception Bad in .stagi *)
      ; 3, 12 (* module type S in .stagi *)
      ; 7, 8 (* module Sub in .stagi *)
      ; 10, 5 (* val area in .stagi *)
      ];
    [%expect
      {|
      -- declarations in lib/shapes.stagi --
      def  0:15 -> lib/shapes.stag 0:15-0:16
      decl 0:15 -> lib/shapes.stagi 0:15-0:16
      def  1:14 -> lib/shapes.stag 1:13-1:19
      decl 1:14 -> lib/shapes.stagi 1:13-1:19
      def  2:11 -> lib/shapes.stag 2:10-2:13
      decl 2:11 -> lib/shapes.stagi 2:10-2:13
      def  3:12 -> lib/shapes.stagi 3:12-3:13
      decl 3:12 -> lib/shapes.stagi 3:12-3:13
      def  7:8 -> lib/shapes.stag 7:7-7:10
      decl 7:8 -> lib/shapes.stagi 7:7-7:10
      def  10:5 -> lib/shapes.stag 12:4-12:8
      decl 10:5 -> lib/shapes.stagi 10:4-10:8
      |}])
;;

let%expect_test "textDocument/declaration: library .stagi, module vs library \
                 precedence, and inline sig"
  =
  let print_def_decl client file positions =
    List.iter positions ~f:(fun (line, character) ->
      printf "def  ";
      Client.print_definition client file ~line ~character;
      printf "decl ";
      Client.print_declaration client file ~line ~character)
  in
  print_endline "-- library .stagi only --";
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/counter.stag", "let make (n : int) = n\n"
      ; "lib/lib.stagi", "module Counter : sig\n  val make : int -> int\nend\n"
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; "app/main.stag", "let c = Lib.Counter.make 1\n"
      ]
    (fun client ->
      Client.did_open client "app/main.stag";
      Client.did_open client "lib/lib.stagi";
      print_def_decl client "app/main.stag" [ 0, 21 ];
      print_def_decl client "lib/lib.stagi" [ 0, 8; 1, 7 ]);
  [%expect
    {|
    -- library .stagi only --
    def  0:21 -> lib/counter.stag 0:4-0:8
    decl 0:21 -> lib/lib.stagi 1:6-1:10
    def  0:8 -> lib/counter.stag 0:0-0:0
    decl 0:8 -> lib/lib.stagi 0:7-0:14
    def  1:7 -> lib/counter.stag 0:4-0:8
    decl 1:7 -> lib/lib.stagi 1:6-1:10
    |}];
  print_endline
    "-- both module .stagi and library .stagi (module .stagi wins) --";
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; "lib/counter.stag", "let make (n : int) = n\n"
      ; "lib/counter.stagi", "val make : int -> int\n"
      ; "lib/lib.stagi", "module Counter : sig\n  val make : int -> int\nend\n"
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; "app/main.stag", "let c = Lib.Counter.make 1\n"
      ]
    (fun client ->
      Client.did_open client "app/main.stag";
      Client.did_open client "lib/counter.stag";
      print_def_decl client "app/main.stag" [ 0, 21 ];
      print_def_decl client "lib/counter.stag" [ 0, 5 ]);
  [%expect
    {|
    -- both module .stagi and library .stagi (module .stagi wins) --
    def  0:21 -> lib/counter.stag 0:4-0:8
    decl 0:21 -> lib/counter.stagi 0:4-0:8
    def  0:5 -> lib/counter.stag 0:4-0:8
    decl 0:5 -> lib/counter.stagi 0:4-0:8
    |}];
  print_endline "-- inline module sealing signature in .stag --";
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module M : sig
  val x : int
end = struct
  let x = 1
end
let y = M.x
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      print_def_decl client "a.stag" [ 3, 6; 5, 10 ]);
  [%expect
    {|
    -- inline module sealing signature in .stag --
    def  3:6 -> a.stag 3:6-3:7
    decl 3:6 -> a.stag 1:6-1:7
    def  5:10 -> a.stag 3:6-3:7
    decl 5:10 -> a.stag 1:6-1:7
    |}]
;;

let%expect_test "server advertises declarationProvider capability" =
  let sent = Queue.create () in
  let server =
    Server.create ~limits:Server.default_limits ~send:(Queue.enqueue sent) ()
  in
  Server.handle
    server
    (Request
       (Jsonrpc.Request.create
          ~id:(`Int 1)
          ~method_:"initialize"
          ~params:
            (Jsonrpc.Structured.t_of_yojson
               (`Assoc [ "capabilities", `Assoc [] ]))
          ()));
  Queue.iter sent ~f:(function
    | Response { result = Ok json; _ } ->
      let init = Lsp_types.InitializeResult.t_of_yojson json in
      let has_decl =
        match init.capabilities.declarationProvider with
        | Some (`Bool true) -> true
        | _ -> false
      in
      print_s [%message (has_decl : bool)]
    | _ -> ());
  [%expect {| (has_decl true) |}]
;;

let%expect_test "textDocument/declaration does not conflate implicit params or \
                 module types with sibling modules"
  =
  let print_def_decl client file positions =
    List.iter positions ~f:(fun (line, character) ->
      printf "def  ";
      Client.print_definition client file ~line ~character;
      printf "decl ";
      Client.print_declaration client file ~line ~character)
  in
  print_endline "-- implicit module parameter vs top-level module M --";
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "app/stag", "(executable (name app))"
      ; "app/m.stagi", "type t\n"
      ; "app/m.stag", "type t = int\n"
      ; ( "app/use.stag"
        , {|module type S = sig
  type t
end
module M : sig
  type t
end = struct
  type t = int
end
let f {M : S} (x : M.t) = x
|}
        )
      ]
    (fun client ->
      Client.did_open client "app/use.stag";
      print_def_decl client "app/use.stag" [ 8, 21 (* M.t in let f {M : S} *) ]);
  [%expect
    {|
    -- implicit module parameter vs top-level module M --
    def  8:21 no definition
    decl 8:21 no declaration
    |}];
  print_endline "-- module type S vs sibling module S --";
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module type S = sig
  type t
  val x : int
  module Inner : sig
    val y : int
  end
end
module S : sig
  type t
  val x : string
  module Inner : sig
    val y : string
  end
end = struct
  type t = int
  let x = "hi"
  module Inner = struct
    let y = "inner"
  end
end
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      print_def_decl
        client
        "a.stag"
        [ 1, 7 (* type t inside module type S *)
        ; 2, 6 (* val x inside module type S *)
        ; 3, 10 (* module Inner inside module type S *)
        ; 4, 8 (* val y inside module type S.Inner *)
        ; 9, 6 (* val x inside module S *)
        ; 10, 10 (* module Inner inside module S *)
        ; 11, 8 (* val y inside module S.Inner *)
        ; 14, 7 (* type t impl inside module S *)
        ; 15, 6 (* let x impl inside module S *)
        ; 16, 10 (* module Inner impl inside module S *)
        ; 17, 8 (* let y impl inside module S.Inner *)
        ]);
  [%expect
    {|
    -- module type S vs sibling module S --
    def  1:7 no definition
    decl 1:7 no declaration
    def  2:6 no definition
    decl 2:6 no declaration
    def  3:10 no definition
    decl 3:10 no declaration
    def  4:8 no definition
    decl 4:8 no declaration
    def  9:6 -> a.stag 15:6-15:7
    decl 9:6 -> a.stag 9:6-9:7
    def  10:10 -> a.stag 16:9-16:14
    decl 10:10 -> a.stag 10:9-10:14
    def  11:8 -> a.stag 17:8-17:9
    decl 11:8 -> a.stag 11:8-11:9
    def  14:7 -> a.stag 14:7-14:8
    decl 14:7 -> a.stag 8:7-8:8
    def  15:6 -> a.stag 15:6-15:7
    decl 15:6 -> a.stag 9:6-9:7
    def  16:10 -> a.stag 16:9-16:14
    decl 16:10 -> a.stag 10:9-10:14
    def  17:8 -> a.stag 17:8-17:9
    decl 17:8 -> a.stag 11:8-11:9
    |}]
;;

let%expect_test "module type S with self type ref does not collide with \
                 sibling module S"
  =
  let print_def_decl client file positions =
    List.iter positions ~f:(fun (line, character) ->
      printf "def  ";
      Client.print_definition client file ~line ~character;
      printf "decl ";
      Client.print_declaration client file ~line ~character)
  in
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module type S = sig
  type t
  val f : t -> t
end
module S : sig
  type t
  val f : t -> t
end = struct
  type t = int
  let f (x : t) = x
end
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      print_def_decl
        client
        "a.stag"
        [ 2, 10 (* first t in val f : t -> t inside module type S *)
        ; 2, 15 (* second t in val f : t -> t inside module type S *)
        ; 6, 10 (* first t in val f : t -> t inside sealed module S *)
        ; 6, 15 (* second t in val f : t -> t inside sealed module S *)
        ]);
  [%expect
    {|
    def  2:10 no definition
    decl 2:10 no declaration
    def  2:15 no definition
    decl 2:15 no declaration
    def  6:10 -> a.stag 8:7-8:8
    decl 6:10 -> a.stag 5:7-5:8
    def  6:15 -> a.stag 8:7-8:8
    decl 6:15 -> a.stag 5:7-5:8
    |}]
;;

let%expect_test "signature splice include .~e: symbols, tokens, hover, and \
                 definition"
  =
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|let gen (_ : unit) : list[Stag.Sig_item.t] =
  [Stag.Sig_item.Val {`name = "generated_val"; `mut_ = false; `ty = Stag.Type_expr.con "int" []}]

module M : sig
  include .~(gen ())
end = struct
  let generated_val = 42
end

let use_it = M.generated_val
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      print_endline "-- symbols --";
      Option.iter
        (Client.request
           client
           "textDocument/documentSymbol"
           (Client.text_document client "a.stag"))
        ~f:(Client.print_json client);
      print_endline "-- semantic tokens --";
      Client.print_semantic_tokens client "a.stag";
      print_endline "-- hover --";
      Client.print_hover client "a.stag" ~line:4 ~character:13;
      Client.print_hover client "a.stag" ~line:9 ~character:16;
      print_endline "-- definition --";
      Client.print_definition client "a.stag" ~line:4 ~character:13;
      Client.print_definition client "a.stag" ~line:9 ~character:16);
  [%expect
    {|
    -- symbols --
    [
      {
        "children": [],
        "kind": 12,
        "name": "gen",
        "range": {
          "start": { "line": 0, "character": 0 },
          "end": { "line": 1, "character": 97 }
        },
        "selectionRange": {
          "start": { "line": 0, "character": 4 },
          "end": { "line": 0, "character": 7 }
        }
      },
      {
        "children": [
          {
            "children": [],
            "kind": 13,
            "name": "generated_val",
            "range": {
              "start": { "line": 6, "character": 2 },
              "end": { "line": 6, "character": 24 }
            },
            "selectionRange": {
              "start": { "line": 6, "character": 6 },
              "end": { "line": 6, "character": 19 }
            }
          }
        ],
        "kind": 2,
        "name": "M",
        "range": {
          "start": { "line": 3, "character": 0 },
          "end": { "line": 7, "character": 3 }
        },
        "selectionRange": {
          "start": { "line": 3, "character": 7 },
          "end": { "line": 3, "character": 8 }
        }
      },
      {
        "children": [],
        "kind": 13,
        "name": "use_it",
        "range": {
          "start": { "line": 9, "character": 0 },
          "end": { "line": 9, "character": 28 }
        },
        "selectionRange": {
          "start": { "line": 9, "character": 4 },
          "end": { "line": 9, "character": 10 }
        }
      }
    ]
    -- semantic tokens --
    0:0+3 Keyword "let"
    0:4+3 Function (declaration) "gen"
    0:13+4 Type "unit"
    0:21+4 Type "list"
    0:26+4 Namespace "Stag"
    0:31+8 Namespace "Sig_item"
    0:40+1 Type "t"
    0:43+1 Operator "="
    1:3+4 Namespace "Stag"
    1:8+8 Namespace "Sig_item"
    1:17+3 Enum_member "Val"
    1:22+5 Property "`name"
    1:28+1 Operator "="
    1:30+15 String "\"generated_val\""
    1:47+5 Property "`mut_"
    1:53+1 Operator "="
    1:55+5 Keyword "false"
    1:62+3 Property "`ty"
    1:66+1 Operator "="
    1:68+4 Namespace "Stag"
    1:73+9 Namespace "Type_expr"
    1:83+3 Function "con"
    1:87+5 String "\"int\""
    3:0+6 Keyword "module"
    3:7+1 Namespace (declaration) "M"
    3:11+3 Keyword "sig"
    4:2+7 Keyword "include"
    4:10+2 Macro ".~"
    4:13+3 Function "gen"
    5:0+3 Keyword "end"
    5:4+1 Operator "="
    5:6+6 Keyword "struct"
    6:2+3 Keyword "let"
    6:6+13 Variable (declaration) "generated_val"
    6:20+1 Operator "="
    6:22+2 Number "42"
    7:0+3 Keyword "end"
    9:0+3 Keyword "let"
    9:4+6 Variable (declaration) "use_it"
    9:11+1 Operator "="
    9:13+1 Namespace "M"
    9:15+13 Variable "generated_val"
    -- hover --
    4:13 4:13-4:16 ```stag A.gen : unit -> list[Stag.Module_type.Item.t] ```
    9:16 9:13-9:28 ```stag A.M.generated_val : int ```
    -- definition --
    4:13 -> a.stag 0:4-0:7
    9:16 -> a.stag 6:6-6:19
    |}]
;;
