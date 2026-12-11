open! Import

let print_at client file positions =
  List.iter positions ~f:(fun (line, character) ->
    Client.print_hover client file ~line ~character;
    Client.print_definition client file ~line ~character)
;;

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
    match children with
    | [] -> [%sexp (sym.name : string), (kind : string)]
    | _ ->
      [%sexp (sym.name : string), (kind : string), (children : Sexp.t list)]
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

let%expect_test "document symbols for all module constructs, external and let \
                 mut"
  =
  let source =
    {|module type S = sig
  type t
  val x : t
  module type Inner = sig
    val y : int
  end
end

module Sealed : S = struct
  type t = int
  let x = 1
  module type Inner = sig
    val y : int
  end
end

module Alias = Sealed

module F (X : S) : sig
  val z : X.t
end = struct
  let z = X.x
end

module Applied = F (Sealed)

external c_abs : int -> int = "labs"

let mut counter = 0
|}
  in
  Client.with_server
    ~files:[ "a.stag", source ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      print_symbols client "a.stag";
      [%expect
        {|
      (S Interface ((t Class) (x Variable) (Inner Interface ((y Variable)))))
      (Sealed Module ((t Class) (x Variable) (Inner Interface ((y Variable)))))
      (Alias Module)
      (F Module ((z Variable)))
      (Applied Module)
      (c_abs Function)
      (counter Variable)
      |}])
;;

let%expect_test "module type hover, definition and semantic tokens" =
  let source =
    {|module type S = sig
  type t
  val x : t
end

module Container = struct
  module type T = sig
    type u
    val y : u
  end
end

module M : S = struct
  type t = int
  let x = 1
end

module F (X : S) (Y : Container.T) : sig
  module type Local = sig
    val z : X.t
  end
  module Sub : Local
end = struct
  module type Local = sig
    val z : X.t
  end
  module Sub = struct
    let z = X.x
  end
end

module type Refined = sig
  module Sub : S
end with type Sub.t = int

module type With_mod = sig
  module Sub : S
end with module Sub = M

module type F_sig = functor (Arg : S) -> sig
  val v : Arg.t
end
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
        [ 0, 12 (* module type S decl *)
        ; 2, 6 (* val x inside module type S *)
        ; 6, 14 (* Container.T decl *)
        ; 12, 11 (* M : S *)
        ; 17, 14 (* X : S *)
        ; 17, 32 (* Container.T *)
        ; 18, 14 (* Local decl in sig *)
        ; 21, 15 (* Sub : Local ref in sig *)
        ; 32, 15 (* Sub : S in Refined *)
        ; 39, 35 (* Arg : S in F_sig *)
        ; 40, 6 (* val v inside module type F_sig *)
        ];
      [%expect
        {|
      0:12 0:12-0:13 ```stag module type A.S ```
      0:12 -> a.stag 0:12-0:13
      2:6 2:6-2:7 ```stag A.S.x : A.S.t ```
      2:6 no definition
      6:14 6:14-6:15 ```stag module type A.Container.T ```
      6:14 -> a.stag 6:14-6:15
      12:11 12:11-12:12 ```stag module type A.S ```
      12:11 -> a.stag 0:12-0:13
      17:14 17:14-17:15 ```stag module type A.S ```
      17:14 -> a.stag 0:12-0:13
      17:32 17:22-17:33 ```stag module type A.Container.T ```
      17:32 -> a.stag 6:14-6:15
      18:14 18:14-18:19 ```stag module type A.F.Local ```
      18:14 -> a.stag 18:14-18:19
      21:15 21:15-21:20 ```stag module type A.F.Local ```
      21:15 -> a.stag 18:14-18:19
      32:15 32:15-32:16 ```stag module type A.S ```
      32:15 -> a.stag 0:12-0:13
      39:35 39:35-39:36 ```stag module type A.S ```
      39:35 -> a.stag 0:12-0:13
      40:6 40:6-40:7 ```stag A.F_sig.v : A.F_sig.Arg.t ```
      40:6 no definition
      |}];
      Client.print_semantic_tokens client "a.stag";
      [%expect
        {|
      0:0+6 Keyword "module"
      0:7+4 Keyword "type"
      0:12+1 Interface (declaration) "S"
      0:14+1 Operator "="
      0:16+3 Keyword "sig"
      1:2+4 Keyword "type"
      1:7+1 Type (declaration) "t"
      2:2+3 Keyword "val"
      2:6+1 Variable (declaration) "x"
      2:10+1 Type "t"
      3:0+3 Keyword "end"
      5:0+6 Keyword "module"
      5:7+9 Namespace (declaration) "Container"
      5:17+1 Operator "="
      5:19+6 Keyword "struct"
      6:2+6 Keyword "module"
      6:9+4 Keyword "type"
      6:14+1 Interface (declaration) "T"
      6:16+1 Operator "="
      6:18+3 Keyword "sig"
      7:4+4 Keyword "type"
      7:9+1 Type (declaration) "u"
      8:4+3 Keyword "val"
      8:8+1 Variable (declaration) "y"
      8:12+1 Type "u"
      9:2+3 Keyword "end"
      10:0+3 Keyword "end"
      12:0+6 Keyword "module"
      12:7+1 Namespace (declaration) "M"
      12:11+1 Interface "S"
      12:13+1 Operator "="
      12:15+6 Keyword "struct"
      13:2+4 Keyword "type"
      13:7+1 Type (declaration) "t"
      13:9+1 Operator "="
      13:11+3 Type "int"
      14:2+3 Keyword "let"
      14:6+1 Variable (declaration) "x"
      14:8+1 Operator "="
      14:10+1 Number "1"
      15:0+3 Keyword "end"
      17:0+6 Keyword "module"
      17:7+1 Namespace (declaration) "F"
      17:10+1 Namespace (declaration) "X"
      17:14+1 Interface "S"
      17:18+1 Namespace (declaration) "Y"
      17:22+9 Namespace "Container"
      17:32+1 Interface "T"
      17:37+3 Keyword "sig"
      18:2+6 Keyword "module"
      18:9+4 Keyword "type"
      18:14+5 Interface (declaration) "Local"
      18:20+1 Operator "="
      18:22+3 Keyword "sig"
      19:4+3 Keyword "val"
      19:8+1 Variable (declaration) "z"
      19:12+1 Namespace "X"
      19:14+1 Type "t"
      20:2+3 Keyword "end"
      21:2+6 Keyword "module"
      21:9+3 Namespace (declaration) "Sub"
      21:15+5 Interface "Local"
      22:0+3 Keyword "end"
      22:4+1 Operator "="
      22:6+6 Keyword "struct"
      23:2+6 Keyword "module"
      23:9+4 Keyword "type"
      23:14+5 Interface (declaration) "Local"
      23:20+1 Operator "="
      23:22+3 Keyword "sig"
      24:4+3 Keyword "val"
      24:8+1 Variable (declaration) "z"
      24:12+1 Namespace "X"
      24:14+1 Type "t"
      25:2+3 Keyword "end"
      26:2+6 Keyword "module"
      26:9+3 Namespace (declaration) "Sub"
      26:13+1 Operator "="
      26:15+6 Keyword "struct"
      27:4+3 Keyword "let"
      27:8+1 Variable (declaration) "z"
      27:10+1 Operator "="
      27:12+1 Namespace "X"
      27:14+1 Variable "x"
      28:2+3 Keyword "end"
      29:0+3 Keyword "end"
      31:0+6 Keyword "module"
      31:7+4 Keyword "type"
      31:12+7 Interface (declaration) "Refined"
      31:20+1 Operator "="
      31:22+3 Keyword "sig"
      32:2+6 Keyword "module"
      32:9+3 Namespace (declaration) "Sub"
      32:15+1 Interface "S"
      33:0+3 Keyword "end"
      33:4+4 Keyword "with"
      33:9+4 Keyword "type"
      33:14+3 Namespace "Sub"
      33:18+1 Type (declaration) "t"
      33:20+1 Operator "="
      33:22+3 Type "int"
      35:0+6 Keyword "module"
      35:7+4 Keyword "type"
      35:12+8 Interface (declaration) "With_mod"
      35:21+1 Operator "="
      35:23+3 Keyword "sig"
      36:2+6 Keyword "module"
      36:9+3 Namespace (declaration) "Sub"
      36:15+1 Interface "S"
      37:0+3 Keyword "end"
      37:4+4 Keyword "with"
      37:9+6 Keyword "module"
      37:16+3 Namespace "Sub"
      37:20+1 Operator "="
      37:22+1 Namespace "M"
      39:0+6 Keyword "module"
      39:7+4 Keyword "type"
      39:12+5 Interface (declaration) "F_sig"
      39:18+1 Operator "="
      39:20+7 Keyword "functor"
      39:29+3 Namespace (declaration) "Arg"
      39:35+1 Interface "S"
      39:38+2 Operator "->"
      39:41+3 Keyword "sig"
      40:2+3 Keyword "val"
      40:6+1 Variable (declaration) "v"
      40:10+3 Namespace "Arg"
      40:14+1 Type "t"
      41:0+3 Keyword "end"
      |}])
;;

let%expect_test "offset literals, .@,\
                \ external, sealed module alias, forget, let mut, places and \
                 arrays"
  =
  let source =
    {|type inner = { b : int }
type outer = { a : inner }

let off = (.a.b)
let poly_off = (.`x.`y)

let read_via_offset (r : outer) =
  let mut cell = r in
  let p = &cell in
  let q = &p.*.@(.a.b) in
  q.* <- Int.add q.* 1;
  cell.a.b

external c_abs : int -> int = "labs"
let abs_res = c_abs (Int.neg 3)

module Orig = struct
  let v = 10
  let secret = 20
end

module Restricted : sig
  val v : int
end = Orig

let use_restricted = Restricted.v

let forget_test (x : int) =
  forget x in
  .< x >.

let arr_test _ =
  let a = [| 1; 2; 3 |] in
  a.[0] <- Int.add a.[1] a.[2];
  a.[0]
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
        [ 3, 10 (* (.a.b) whole offset *)
        ; 3, 12 (* a in (.a.b) *)
        ; 3, 14 (* b in (.a.b) *)
        ; 9, 18 (* a in &p.*.@(.a.b) *)
        ; 9, 20 (* b in &p.*.@(.a.b) *)
        ; 13, 9 (* external c_abs decl *)
        ; 14, 15 (* c_abs use *)
        ; 22, 6 (* val v in sealed module alias *)
        ; 25, 32 (* Restricted.v use *)
        ; 27, 4 (* let forget_test (body starts with forget) *)
        ];
      [%expect
        {|
      3:10 3:10-3:16 ```stag offset[A.outer, int] ```
      3:10 no definition
      3:12 3:12-3:13 ```stag A.a : A.inner ```
      3:12 -> a.stag 1:15-1:16
      3:14 3:14-3:15 ```stag A.b : int ```
      3:14 -> a.stag 0:15-0:16
      9:18 9:18-9:19 ```stag A.a : A.inner ```
      9:18 -> a.stag 1:15-1:16
      9:20 9:20-9:21 ```stag A.b : int ```
      9:20 -> a.stag 0:15-0:16
      13:9 13:9-13:14 ```stag A.c_abs : int -> int ```
      13:9 -> a.stag 13:9-13:14
      14:15 14:14-14:19 ```stag A.c_abs : int -> int ```
      14:15 -> a.stag 13:9-13:14
      22:6 22:6-22:7 ```stag A.Restricted.v : int ```
      22:6 no definition
      25:32 25:21-25:33 ```stag A.Orig.v : int ```
      25:32 -> a.stag 17:6-17:7
      27:4 27:4-27:15 ```stag A.forget_test : int -> <'a>{x : 'a; ..'b} ```
      27:4 -> a.stag 27:4-27:15
      |}];
      Client.print_semantic_tokens client "a.stag";
      [%expect
        {|
      0:0+4 Keyword "type"
      0:5+5 Type (declaration) "inner"
      0:11+1 Operator "="
      0:15+1 Property (declaration) "b"
      0:19+3 Type "int"
      1:0+4 Keyword "type"
      1:5+5 Type (declaration) "outer"
      1:11+1 Operator "="
      1:15+1 Property (declaration) "a"
      1:19+5 Type "inner"
      3:0+3 Keyword "let"
      3:4+3 Variable (declaration) "off"
      3:8+1 Operator "="
      3:11+1 Namespace "."
      3:12+1 Property "a"
      3:14+1 Property "b"
      4:0+3 Keyword "let"
      4:4+8 Variable (declaration) "poly_off"
      4:13+1 Operator "="
      4:17+2 Property "`x"
      4:20+2 Property "`y"
      6:0+3 Keyword "let"
      6:4+15 Function (declaration) "read_via_offset"
      6:21+1 Parameter (declaration) "r"
      6:25+5 Type "outer"
      6:32+1 Operator "="
      7:2+3 Keyword "let"
      7:6+3 Keyword "mut"
      7:10+4 Variable (declaration) "cell"
      7:15+1 Operator "="
      7:17+1 Variable "r"
      7:19+2 Keyword "in"
      8:2+3 Keyword "let"
      8:6+1 Variable (declaration) "p"
      8:8+1 Operator "="
      8:10+1 Operator "&"
      8:11+4 Variable "cell"
      8:16+2 Keyword "in"
      9:2+3 Keyword "let"
      9:6+1 Variable (declaration) "q"
      9:8+1 Operator "="
      9:10+1 Operator "&"
      9:11+1 Variable "p"
      9:17+1 Namespace "."
      9:18+1 Property "a"
      9:20+1 Property "b"
      9:23+2 Keyword "in"
      10:2+1 Variable "q"
      10:6+2 Operator "<-"
      10:9+3 Namespace "Int"
      10:13+3 Function "add"
      10:17+1 Variable "q"
      10:21+1 Number "1"
      11:2+4 Variable "cell"
      11:7+1 Property "a"
      11:9+1 Property "b"
      13:0+8 Keyword "external"
      13:9+5 Function (declaration) "c_abs"
      13:17+3 Type "int"
      13:21+2 Operator "->"
      13:24+3 Type "int"
      13:28+1 Operator "="
      13:30+6 String "\"labs\""
      14:0+3 Keyword "let"
      14:4+7 Variable (declaration) "abs_res"
      14:12+1 Operator "="
      14:14+5 Function "c_abs"
      14:21+3 Namespace "Int"
      14:25+3 Function "neg"
      14:29+1 Number "3"
      16:0+6 Keyword "module"
      16:7+4 Namespace (declaration) "Orig"
      16:12+1 Operator "="
      16:14+6 Keyword "struct"
      17:2+3 Keyword "let"
      17:6+1 Variable (declaration) "v"
      17:8+1 Operator "="
      17:10+2 Number "10"
      18:2+3 Keyword "let"
      18:6+6 Variable (declaration) "secret"
      18:13+1 Operator "="
      18:15+2 Number "20"
      19:0+3 Keyword "end"
      21:0+6 Keyword "module"
      21:7+10 Namespace (declaration) "Restricted"
      21:20+3 Keyword "sig"
      22:2+3 Keyword "val"
      22:6+1 Variable (declaration) "v"
      22:10+3 Type "int"
      23:0+3 Keyword "end"
      23:4+1 Operator "="
      23:6+4 Namespace "Orig"
      25:0+3 Keyword "let"
      25:4+14 Variable (declaration) "use_restricted"
      25:19+1 Operator "="
      25:21+10 Namespace "Restricted"
      25:32+1 Variable "v"
      27:0+3 Keyword "let"
      27:4+11 Function (declaration) "forget_test"
      27:17+1 Parameter (declaration) "x"
      27:21+3 Type "int"
      27:26+1 Operator "="
      28:2+6 Keyword "forget"
      28:9+1 Variable "x"
      28:11+2 Keyword "in"
      29:2+2 Macro ".<"
      29:5+1 Variable "x"
      29:7+2 Macro ">."
      31:0+3 Keyword "let"
      31:4+8 Function (declaration) "arr_test"
      31:15+1 Operator "="
      32:2+3 Keyword "let"
      32:6+1 Variable (declaration) "a"
      32:8+1 Operator "="
      32:13+1 Number "1"
      32:16+1 Number "2"
      32:19+1 Number "3"
      32:24+2 Keyword "in"
      33:2+1 Variable "a"
      33:5+1 Number "0"
      33:8+2 Operator "<-"
      33:11+3 Namespace "Int"
      33:15+3 Function "add"
      33:19+1 Variable "a"
      33:22+1 Number "1"
      33:25+1 Variable "a"
      33:28+1 Number "2"
      34:2+1 Variable "a"
      34:5+1 Number "0"
      |}])
;;

let%expect_test "semantic tokens for functor-application paths" =
  let source =
    {|module F (X : sig type t val x : t end) = struct
  type box = Box of X.t
  let make (v : X.t) : box = Box v
end

module A = struct
  type t = int
  let x = 1
end

module FA = F (A)
let v : F(A).box = FA.make 1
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
      0:7+1 Namespace (declaration) "F"
      0:10+1 Namespace (declaration) "X"
      0:14+3 Keyword "sig"
      0:18+4 Keyword "type"
      0:23+1 Type (declaration) "t"
      0:25+3 Keyword "val"
      0:29+1 Variable (declaration) "x"
      0:33+1 Type "t"
      0:35+3 Keyword "end"
      0:40+1 Operator "="
      0:42+6 Keyword "struct"
      1:2+4 Keyword "type"
      1:7+3 Type (declaration) "box"
      1:11+1 Operator "="
      1:13+3 Enum_member (declaration) "Box"
      1:17+2 Keyword "of"
      1:20+1 Namespace "X"
      1:22+1 Type "t"
      2:2+3 Keyword "let"
      2:6+4 Function (declaration) "make"
      2:12+1 Parameter (declaration) "v"
      2:16+1 Namespace "X"
      2:18+1 Type "t"
      2:23+3 Type "box"
      2:27+1 Operator "="
      2:29+3 Enum_member "Box"
      2:33+1 Variable "v"
      3:0+3 Keyword "end"
      5:0+6 Keyword "module"
      5:7+1 Namespace (declaration) "A"
      5:9+1 Operator "="
      5:11+6 Keyword "struct"
      6:2+4 Keyword "type"
      6:7+1 Type (declaration) "t"
      6:9+1 Operator "="
      6:11+3 Type "int"
      7:2+3 Keyword "let"
      7:6+1 Variable (declaration) "x"
      7:8+1 Operator "="
      7:10+1 Number "1"
      8:0+3 Keyword "end"
      10:0+6 Keyword "module"
      10:7+2 Namespace (declaration) "FA"
      10:10+1 Operator "="
      10:12+1 Namespace "F"
      10:15+1 Namespace "A"
      11:0+3 Keyword "let"
      11:4+1 Variable (declaration) "v"
      11:8+1 Namespace "F"
      11:10+1 Namespace "A"
      11:13+3 Type "box"
      11:17+1 Operator "="
      11:19+2 Namespace "FA"
      11:22+4 Function "make"
      11:27+1 Number "1"
      |}])
;;

let%expect_test "coexisting module and module type with the same name stay \
                 separated in hover and definition"
  =
  let source =
    {|module S = struct
  let x = "a"
end

module type S = sig
  val x : int
end

module type T = sig
  val x : int
end

module T : sig
  val x : bool
end = struct
  let x = true
end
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
        [ 1, 6 (* let x in module S *)
        ; 5, 6 (* val x in module type S *)
        ; 9, 6 (* val x in module type T *)
        ; 13, 6 (* val x in sealed module T's signature *)
        ; 15, 6 (* let x in sealed module T's implementation *)
        ];
      [%expect
        {|
      1:6 1:6-1:7 ```stag A.S.x : string ```
      1:6 -> a.stag 1:6-1:7
      5:6 5:6-5:7 ```stag A.S.x : int ```
      5:6 no definition
      9:6 9:6-9:7 ```stag A.T.x : int ```
      9:6 no definition
      13:6 13:6-13:7 ```stag A.T.x : bool ```
      13:6 -> a.stag 15:6-15:7
      15:6 15:6-15:7 ```stag A.T.x : bool ```
      15:6 -> a.stag 15:6-15:7
      |}])
;;
