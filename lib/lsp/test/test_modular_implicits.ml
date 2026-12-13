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
    {|module type Copy = sig
  type t
  val copy : t -> t
end

implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let copy x = x
end

implicit module Shallow = Ptr.Shallow_copy

let zero {M : Monoid} = M.zero

let use (r : {`a : int; ..'r} with ..'r : Core.Copy) =
  let implicit module P = Int_copy in
  copy {P} r
|}
  in
  Client.with_server
    ~files:[ "a.stag", source ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect
        {|
        diagnostics a.stag (version 1):
          5:0-8:3 error: Modular implicits are not implemented in the typechecker yet
          10:0-10:42 error: Modular implicits are not implemented in the typechecker yet
          12:0-12:30 error: Modular implicits are not implemented in the typechecker yet
          12:24-12:25 error: Unbound module M
          14:13-14:51 error: Modular implicits are not implemented in the typechecker yet
          15:26-15:34 error: Unbound module Int_copy
        |}];
      Client.print_semantic_tokens client "a.stag";
      [%expect
        {|
        0:0+6 Keyword "module"
        0:7+4 Keyword "type"
        0:12+4 Interface (declaration) "Copy"
        0:17+1 Operator "="
        0:19+3 Keyword "sig"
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
        5:27+4 Interface "Copy"
        5:32+4 Keyword "with"
        5:37+4 Keyword "type"
        5:42+1 Type (declaration) "t"
        5:44+1 Operator "="
        5:46+3 Type "int"
        5:50+1 Operator "="
        5:52+6 Keyword "struct"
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
        10:26+3 Namespace "Ptr"
        10:30+12 Namespace "Shallow_copy"
        12:0+3 Keyword "let"
        12:4+4 Function (declaration) "zero"
        12:10+1 Namespace (declaration) "M"
        12:14+6 Interface "Monoid"
        12:22+1 Operator "="
        12:24+1 Namespace "M"
        12:26+4 Variable "zero"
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
        14:42+4 Namespace "Core"
        14:47+4 Interface "Copy"
        14:53+1 Operator "="
        15:2+3 Keyword "let"
        15:6+8 Keyword "implicit"
        15:15+6 Keyword "module"
        15:22+1 Namespace (declaration) "P"
        15:24+1 Operator "="
        15:26+8 Namespace "Int_copy"
        15:35+2 Keyword "in"
        16:2+4 Variable "copy"
        16:8+1 Namespace "P"
        16:11+1 Variable "r"
        |}];
      print_symbols client "a.stag";
      [%expect
        {|
        (Copy Interface ((t Class) (copy Function)))
        (Int_copy "Module(implicit)" ((t Class) (copy Function)))
        (Shallow "Module(implicit)")
        (zero Function)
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
