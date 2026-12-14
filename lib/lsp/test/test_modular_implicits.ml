open! Import

let symbol_kind_name : Lsp_types.SymbolKind.t -> string = function
  | Module -> "Module"
  | Interface -> "Interface"
  | Function -> "Function"
  | Variable -> "Variable"
  | Class -> "Class"
  | Enum -> "Enum"
  | EnumMember -> "EnumMember"
  | Struct -> "Struct"
  | Field -> "Field"
  | Constructor -> "Constructor"
  | Event -> "Event"
  | other -> Yojson.Safe.to_string (Lsp_types.SymbolKind.yojson_of_t other)
;;

let print_symbols client file =
  let rec summarize (sym : Lsp_types.DocumentSymbol.t) =
    let children =
      List.map (Option.value sym.children ~default:[]) ~f:summarize
    in
    let kind = symbol_kind_name sym.kind in
    let label =
      match sym.detail with
      | None -> kind
      | Some detail -> sprintf "%s(%s)" kind detail
    in
    match children with
    | [] -> [%sexp (sym.name : string), (label : string)]
    | _ ->
      [%sexp (sym.name : string), (label : string), (children : Sexp.t list)]
  in
  match
    Client.request
      client
      "textDocument/documentSymbol"
      (Client.text_document client file)
  with
  | None -> print_endline "none"
  | Some (`List items) ->
    List.iter items ~f:(fun item ->
      print_s (summarize (Lsp_types.DocumentSymbol.t_of_yojson item)))
  | Some json -> Client.print_json client json
;;

let%expect_test "semantic tokens and document symbols for modular implicits" =
  let source =
    {|module type Clone = sig
  type t
  val copy : t -> t
end

implicit module Int_copy : Clone with type t = int = struct
  type t = int
  let copy x = x
end

implicit module Shallow = Int_copy

let clone {M : Clone} (x : M.t) = M.copy x

let use (r : {`a : int; ..'r} with ..'r : Copy) =
  let implicit module P = Int_copy in
  clone {P} r.`a
|}
  in
  Client.with_server
    ~files:[ "a.stag", source ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      Client.print_semantic_tokens client "a.stag";
      [%expect
        {|
        0:0+6 Keyword "module"
        0:7+4 Keyword "type"
        0:12+5 Interface (declaration) "Clone"
        0:18+1 Operator "="
        0:20+3 Keyword "sig"
        1:2+4 Keyword "type"
        1:7+1 Type (declaration) "t"
        2:2+3 Keyword "val"
        2:6+4 Function (declaration) "copy"
        2:13+1 Type "t"
        2:15+2 Operator "->"
        2:18+1 Type "t"
        3:0+3 Keyword "end"
        5:0+8 Keyword "implicit"
        5:9+6 Keyword "module"
        5:16+8 Namespace (declaration) "Int_copy"
        5:27+5 Interface "Clone"
        5:33+4 Keyword "with"
        5:38+4 Keyword "type"
        5:43+1 Type (declaration) "t"
        5:45+1 Operator "="
        5:47+3 Type "int"
        5:51+1 Operator "="
        5:53+6 Keyword "struct"
        6:2+4 Keyword "type"
        6:7+1 Type (declaration) "t"
        6:9+1 Operator "="
        6:11+3 Type "int"
        7:2+3 Keyword "let"
        7:6+4 Function (declaration) "copy"
        7:11+1 Parameter (declaration) "x"
        7:13+1 Operator "="
        7:15+1 Variable "x"
        8:0+3 Keyword "end"
        10:0+8 Keyword "implicit"
        10:9+6 Keyword "module"
        10:16+7 Namespace (declaration) "Shallow"
        10:24+1 Operator "="
        10:26+8 Namespace "Int_copy"
        12:0+3 Keyword "let"
        12:4+5 Function (declaration) "clone"
        12:11+1 Namespace (declaration) "M"
        12:15+5 Interface "Clone"
        12:23+1 Parameter (declaration) "x"
        12:27+1 Namespace "M"
        12:29+1 Type "t"
        12:32+1 Operator "="
        12:34+1 Namespace "M"
        12:36+4 Function "copy"
        12:41+1 Variable "x"
        14:0+3 Keyword "let"
        14:4+3 Function (declaration) "use"
        14:9+1 Parameter (declaration) "r"
        14:14+2 Property "`a"
        14:19+3 Type "int"
        14:24+2 Operator ".."
        14:26+2 Type_parameter "'r"
        14:30+4 Keyword "with"
        14:35+2 Operator ".."
        14:37+2 Type_parameter "'r"
        14:42+4 Interface "Copy"
        14:48+1 Operator "="
        15:2+3 Keyword "let"
        15:6+8 Keyword "implicit"
        15:15+6 Keyword "module"
        15:22+1 Namespace (declaration) "P"
        15:24+1 Operator "="
        15:26+8 Namespace "Int_copy"
        15:35+2 Keyword "in"
        16:2+5 Function "clone"
        16:9+1 Namespace "P"
        16:12+1 Variable "r"
        16:14+2 Property "`a"
        |}];
      print_symbols client "a.stag";
      [%expect
        {|
        (Clone Interface ((t Class) (copy Function)))
        (Int_copy "Module(implicit)" ((t Class) (copy Function)))
        (Shallow "Module(implicit)")
        (clone Function)
        (use Function)
        |}])
;;

let%expect_test "interface semantic tokens and document symbols for implicit \
                 module"
  =
  let iface =
    {|implicit module Int_copy : Copy with type t = int
implicit module Array_copy ['a] {E : Copy with type t = 'a} : Copy with type t = array['a]
val copy : {C : Copy} -> C.t @ local -> C.t
val clone_row : {`a : int; ..'r} -> {`a : int; ..'r} with ..'r : Core.Copy
|}
  in
  Client.with_server
    ~files:[ "a.stagi", iface ]
    (fun client ->
      Client.did_open client "a.stagi";
      [%expect
        {|
        diagnostics a.stagi (version 1):
          0:0-0:0 error: The interface a.stagi has no implementation: a.stag is not given
        |}];
      Client.print_semantic_tokens client "a.stagi";
      [%expect
        {|
        0:0+8 Keyword "implicit"
        0:9+6 Keyword "module"
        0:16+8 Namespace (declaration) "Int_copy"
        0:27+4 Interface "Copy"
        0:32+4 Keyword "with"
        0:37+4 Keyword "type"
        0:42+1 Type (declaration) "t"
        0:44+1 Operator "="
        0:46+3 Type "int"
        1:0+8 Keyword "implicit"
        1:9+6 Keyword "module"
        1:16+10 Namespace (declaration) "Array_copy"
        1:28+2 Type_parameter "'a"
        1:33+1 Namespace (declaration) "E"
        1:37+4 Interface "Copy"
        1:42+4 Keyword "with"
        1:47+4 Keyword "type"
        1:52+1 Type (declaration) "t"
        1:54+1 Operator "="
        1:56+2 Type_parameter "'a"
        1:62+4 Interface "Copy"
        1:67+4 Keyword "with"
        1:72+4 Keyword "type"
        1:77+1 Type (declaration) "t"
        1:79+1 Operator "="
        1:81+5 Type "array"
        1:87+2 Type_parameter "'a"
        2:0+3 Keyword "val"
        2:4+4 Function (declaration) "copy"
        2:12+1 Namespace (declaration) "C"
        2:16+4 Interface "Copy"
        2:22+2 Operator "->"
        2:25+1 Namespace "C"
        2:27+1 Type "t"
        2:29+1 Operator "@"
        2:31+5 Variable "local"
        2:37+2 Operator "->"
        2:40+1 Namespace "C"
        2:42+1 Type "t"
        3:0+3 Keyword "val"
        3:4+9 Function (declaration) "clone_row"
        3:17+2 Property "`a"
        3:22+3 Type "int"
        3:27+2 Operator ".."
        3:29+2 Type_parameter "'r"
        3:33+2 Operator "->"
        3:37+2 Property "`a"
        3:42+3 Type "int"
        3:47+2 Operator ".."
        3:49+2 Type_parameter "'r"
        3:53+4 Keyword "with"
        3:58+2 Operator ".."
        3:60+2 Type_parameter "'r"
        3:65+4 Namespace "Core"
        3:70+4 Interface "Copy"
        |}];
      print_symbols client "a.stagi";
      [%expect
        {|
        (Int_copy "Module(implicit)")
        (Array_copy "Module(implicit)")
        (copy Function)
        (clone_row Function)
        |}])
;;

let print_at client file positions =
  List.iter positions ~f:(fun (line, character) ->
    Client.print_hover client file ~line ~character;
    Client.print_definition client file ~line ~character)
;;

let%expect_test "hover and definitions inside implicit modules and implicit \
                 functors"
  =
  let source =
    {|module type Clone = sig
  type t
  val copy : t -> t
end

implicit module Int_copy : Clone with type t = int = struct
  type t = int
  let copy x = x
end

implicit module Pair_copy ['a] {E : sig
  include Clone with type t = 'a
  val tag : t -> int
end} : sig
  include Clone with type t = 'a * 'a
  val tag : t -> int
end = struct
  type t = 'a * 'a
  let copy p = match p with a, b -> (E.copy a, E.copy b)
  let tag p = match p with a, _ -> E.tag a
end

let r = Int_copy.copy 42
|}
  in
  Client.with_server
    ~files:[ "a.stag", source ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      print_at
        client
        "a.stag"
        [ 7, 6 (* let copy in Int_copy *)
        ; 7, 11 (* param x in Int_copy.copy *)
        ; 12, 6 (* val tag in implicit param E sig *)
        ; 15, 6 (* val tag in Pair_copy result sig *)
        ; 18, 6 (* let copy in Pair_copy *)
        ; 18, 39 (* E.copy in Pair_copy *)
        ; 19, 6 (* let tag in Pair_copy *)
        ; 19, 37 (* E.tag in Pair_copy *)
        ; 22, 17 (* Int_copy.copy use *)
        ];
      [%expect
        {|
        7:6 7:6-7:10 ```stag A.Int_copy.copy : 'a -> 'a ```
        7:6 -> a.stag 7:6-7:10
        7:11 7:11-7:12 ```stag x : 'a ```
        7:11 -> a.stag 7:11-7:12
        12:6 12:6-12:9 ```stag A.Pair_copy.E.tag : 'a -> int ```
        12:6 -> a.stag 12:6-12:9
        15:6 15:6-15:9 ```stag A.Pair_copy.tag : 'a * 'a -> int ```
        15:6 -> a.stag 19:6-19:9
        18:6 18:6-18:10 ```stag A.Pair_copy.copy : 'a * 'b -> 'a * 'b ```
        18:6 -> a.stag 18:6-18:10
        18:39 18:37-18:43 ```stag A.Pair_copy.E.copy : 'a -> 'a ```
        18:39 no definition
        19:6 19:6-19:9 ```stag A.Pair_copy.tag : 'a * 'b -> int ```
        19:6 -> a.stag 19:6-19:9
        19:37 19:35-19:40 ```stag A.Pair_copy.E.tag : 'a -> int ```
        19:37 -> a.stag 12:6-12:9
        22:17 22:8-22:21 ```stag A.Int_copy.copy : int -> int ```
        22:17 -> a.stag 7:6-7:10
        |}])
;;

let%expect_test "hover and definitions for implicit modules in interfaces \
                 (.stagi)"
  =
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; ( "lib/cloner.stag"
        , {|module type Clone = sig
  type t
  val copy : t -> t
end

implicit module Int_copy : sig
  include Clone with type t = int
  val extra : t -> int
end = struct
  type t = int
  let copy x = x
  let extra x = x
end
|}
        )
      ; ( "lib/cloner.stagi"
        , {|module type Clone = sig
  type t
  val copy : t -> t
end

implicit module Int_copy : sig
  include Clone with type t = int
  val extra : t -> int
end
|}
        )
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; ( "app/main.stag"
        , {|let a = Lib.Cloner.Int_copy.copy 1
let b = Lib.Cloner.Int_copy.extra 2
|}
        )
      ]
    (fun client ->
      Client.did_open client "lib/cloner.stagi";
      [%expect {| |}];
      print_at
        client
        "lib/cloner.stagi"
        [ 7, 6 (* val extra in .stagi implicit module *) ];
      [%expect
        {|
        7:6 7:6-7:11 ```stag Lib.Cloner.Int_copy.extra : int -> int ```
        7:6 -> lib/cloner.stag 11:6-11:11
        |}];
      Client.did_open client "app/main.stag";
      [%expect {| |}];
      print_at
        client
        "app/main.stag"
        [ 0, 29 (* Lib.Cloner.Int_copy.copy *)
        ; 1, 30 (* Lib.Cloner.Int_copy.extra *)
        ];
      [%expect
        {|
        0:29 0:8-0:32 ```stag Lib.Cloner.Int_copy.copy : int -> int ```
        0:29 -> lib/cloner.stag 10:6-10:10
        1:30 1:8-1:33 ```stag Lib.Cloner.Int_copy.extra : int -> int ```
        1:30 -> lib/cloner.stag 11:6-11:11
        |}])
;;
