open! Import

let print_at client file positions =
  List.iter positions ~f:(fun (line, character) ->
    Client.print_hover client file ~line ~character;
    Client.print_definition client file ~line ~character)
;;

let%expect_test "first-class module types, pack, unpack, and local modules: \
                 hover and definition"
  =
  let source =
    {|module type S = sig
  type t
  val x : box[t]
  val f : box[t] -> int
end

module M = struct
  type t = int
  let x = Box.make 10
  let f (a : box[t]) = Int.add a.* x.*
end

let p_named : (module S) = (module M : S)
let p_inferred : (module S) = (module M)
let p_with : (module S with type t = int) = (module M : S with type t = int)
let p_struct =
  (module struct
    type t = int
    let x = Box.make 1
    let f (a : box[t]) = Int.add a.* x.*
  end : S)

let use_unpack (e : (module S)) =
  let module U = (val e) in
  let b : box[U.t] = U.x in
  U.f b

let use_unpack_annot e =
  let module U = (val e : S) in
  U.f U.x

let use_let_mod_annot e =
  let module U : S = (val e) in
  U.f U.x

let use_let_mod_static (_ : unit) =
  let module L : S = M in
  L.f L.x

let use_let_mod_struct (_ : unit) =
  let module L = struct
    type t = int
    let x : t = 7
  end in
  let y : L.t = L.x in
  y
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
        [ 12, 22 (* S in (module S) *)
        ; 12, 28 (* module in (module M : S) *)
        ; 12, 39 (* S in (module M : S) *)
        ; 13, 31 (* module in (module M) *)
        ; 14, 21 (* S in (module S with type t = int) *)
        ; 14, 37 (* int in (module S with type t = int) *)
        ; 16, 3 (* module in (module struct ... end : S) *)
        ; 17, 13 (* int inside local struct *)
        ; 18, 8 (* x binder inside local struct *)
        ; 19, 8 (* f binder inside local struct *)
        ; 19, 11 (* a param inside local struct *)
        ; 19, 19 (* t annot inside local struct *)
        ; 19, 37 (* x ref inside local struct *)
        ; 20, 8 (* S on (module struct ... end : S) *)
        ; 22, 28 (* S in param (e : (module S)) *)
        ; 23, 13 (* U binder in let module U = (val e) *)
        ; 23, 18 (* val in (val e) *)
        ; 23, 22 (* e in (val e) *)
        ; 24, 6 (* b : box[U.t] *)
        ; 24, 10 (* box in box[U.t] *)
        ; 24, 14 (* U.t in box[U.t] *)
        ; 24, 21 (* U.x *)
        ; 25, 2 (* U.f *)
        ; 28, 13 (* U binder in let module U = (val e : S) *)
        ; 28, 18 (* val in (val e : S) *)
        ; 28, 26 (* S in (val e : S) *)
        ; 32, 13 (* U binder in let module U : S = (val e) *)
        ; 32, 17 (* S in let module U : S = (val e) *)
        ; 36, 13 (* L binder in let module L : S = M *)
        ; 36, 17 (* S in let module L : S = M *)
        ; 37, 2 (* L.f on static local module *)
        ; 40, 13 (* L binder in let module L = struct ... end *)
        ; 44, 10 (* L.t on local struct *)
        ; 44, 16 (* L.x on local struct *)
        ];
      [%expect
        {|
        12:22 12:22-12:23 ```stag module type A.S ```
        12:22 -> a.stag 0:12-0:13
        12:28 12:27-12:41 ```stag (module A.S) ```
        12:28 no definition
        12:39 12:39-12:40 ```stag module type A.S ```
        12:39 -> a.stag 0:12-0:13
        13:31 13:30-13:40 ```stag (module A.S) ```
        13:31 no definition
        14:21 14:21-14:22 ```stag module type A.S ```
        14:21 -> a.stag 0:12-0:13
        14:37 14:37-14:40 ```stag type int ```
        14:37 no definition
        16:3 16:2-20:10 ```stag (module A.S) ```
        16:3 no definition
        17:13 17:13-17:16 ```stag type int ```
        17:13 no definition
        18:8 18:8-18:9 ```stag x : box[int] ```
        18:8 -> a.stag 18:8-18:9
        19:8 19:8-19:9 ```stag f : box[int] -> int ```
        19:8 -> a.stag 19:8-19:9
        19:11 19:11-19:12 ```stag a : box[int] ```
        19:11 -> a.stag 19:11-19:12
        19:19 19:19-19:20 ```stag type t ```
        19:19 -> a.stag 17:9-17:10
        19:37 19:37-19:38 ```stag x : box[int] ```
        19:37 -> a.stag 18:8-18:9
        20:8 20:8-20:9 ```stag module type A.S ```
        20:8 -> a.stag 0:12-0:13
        22:28 22:28-22:29 ```stag module type A.S ```
        22:28 -> a.stag 0:12-0:13
        23:13 23:13-23:14 ```stag module U : A.S ```
        23:13 -> a.stag 23:13-23:14
        23:18 23:17-23:24 ```stag (module A.S) ```
        23:18 no definition
        23:22 23:22-23:23 ```stag e : (module A.S) ```
        23:22 -> a.stag 22:16-22:17
        24:6 24:6-24:7 ```stag b : box[U.t] ```
        24:6 -> a.stag 24:6-24:7
        24:10 24:10-24:13 ```stag type box ```
        24:10 no definition
        24:14 24:14-24:17 ```stag type U.t ```
        24:14 no definition
        24:21 24:21-24:24 ```stag U.x : box[U.t] ```
        24:21 -> a.stag 23:13-23:14
        25:2 25:2-25:5 ```stag U.f : box[U.t] -> int ```
        25:2 -> a.stag 23:13-23:14
        28:13 28:13-28:14 ```stag module U : A.S ```
        28:13 -> a.stag 28:13-28:14
        28:18 28:17-28:28 ```stag (module A.S) ```
        28:18 no definition
        28:26 28:26-28:27 ```stag module type A.S ```
        28:26 -> a.stag 0:12-0:13
        32:13 32:13-32:14 ```stag module U : A.S ```
        32:13 -> a.stag 32:13-32:14
        32:17 32:17-32:18 ```stag module type A.S ```
        32:17 -> a.stag 0:12-0:13
        36:13 36:13-36:14 ```stag module L : A.S ```
        36:13 -> a.stag 36:13-36:14
        36:17 36:17-36:18 ```stag module type A.S ```
        36:17 -> a.stag 0:12-0:13
        37:2 37:2-37:5 ```stag A.M.f : box[L.t] -> int ```
        37:2 -> a.stag 9:6-9:7
        40:13 40:13-40:14 ```stag module L ```
        40:13 -> a.stag 40:13-40:14
        44:10 44:10-44:13 ```stag type L.t ```
        44:10 -> a.stag 41:9-41:10
        44:16 44:16-44:19 ```stag x : int ```
        44:16 -> a.stag 42:8-42:9
        |}])
;;

let%expect_test "first-class module mutable values, exceptions, and variants: \
                 hover and definition"
  =
  let source =
    {|module type S = sig
  type v = Tag of int | Empty
  val mut n : int
  exception Boom of int
  val x : v
end

let use (p : (module S)) =
  let module M = (val p) in
  let cur = M.n in
  M.n <- Int.add cur 1;
  let ptr = &M.n in
  let _ = ptr.* in
  let e = M.Boom 42 in
  match M.x with
  | M.Tag k -> k
  | M.Empty ->
    (match raise e with
     | exception (M.Boom code) -> code
     | _ -> 0)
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
        [ 8, 13 (* M binder *)
        ; 9, 12 (* M.n read *)
        ; 10, 2 (* M.n assign *)
        ; 11, 12 (* & in &M.n *)
        ; 11, 13 (* M.n in &M.n *)
        ; 13, 10 (* M.Boom construct *)
        ; 15, 4 (* M.Tag pattern *)
        ; 18, 18 (* M.Boom exception pattern *)
        ];
      [%expect
        {|
        8:13 8:13-8:14 ```stag module M : A.S ```
        8:13 -> a.stag 8:13-8:14
        9:12 9:12-9:15 ```stag M.n : int ```
        9:12 -> a.stag 8:13-8:14
        10:2 10:2-10:5 ```stag M.n : int ```
        10:2 -> a.stag 8:13-8:14
        11:12 11:12-11:16 ```stag ptr[int] ```
        11:12 no definition
        11:13 11:13-11:16 ```stag M.n : int ```
        11:13 -> a.stag 8:13-8:14
        13:10 13:10-13:16 ```stag M.Boom : exn ```
        13:10 -> a.stag 8:13-8:14
        15:4 15:4-15:9 ```stag M.Tag : M.v ```
        15:4 no definition
        18:18 18:18-18:24 ```stag M.Boom : exn ```
        18:18 -> a.stag 8:13-8:14
        |}])
;;

let%expect_test "first-class modules semantic tokens" =
  let source =
    {|module type S = sig
  type t : unsized
  val x : box[t]
  val f : box[t] -> int
end

module M = struct
  type t = int
  let x = Box.make 1
  let f (a : box[t]) = Int.add a.* x.*
end

let p1 : (module S) = (module M : S)
let p2 : (module S with type t = int) = (module M)
let p3 = (module struct type t = int let x = Box.make 1 let f (a : box[t]) = a.* end : S)

let use (e : (module S)) =
  let module U : S = (val e : S) in
  let b : box[U.t] = U.x in
  U.f b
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
        0:12+1 Interface (declaration) "S"
        0:14+1 Operator "="
        0:16+3 Keyword "sig"
        1:2+4 Keyword "type"
        1:7+1 Type (declaration) "t"
        1:11+7 Variable "unsized"
        2:2+3 Keyword "val"
        2:6+1 Variable (declaration) "x"
        2:10+3 Type "box"
        2:14+1 Type "t"
        3:2+3 Keyword "val"
        3:6+1 Function (declaration) "f"
        3:10+3 Type "box"
        3:14+1 Type "t"
        3:17+2 Operator "->"
        3:20+3 Type "int"
        4:0+3 Keyword "end"
        6:0+6 Keyword "module"
        6:7+1 Namespace (declaration) "M"
        6:9+1 Operator "="
        6:11+6 Keyword "struct"
        7:2+4 Keyword "type"
        7:7+1 Type (declaration) "t"
        7:9+1 Operator "="
        7:11+3 Type "int"
        8:2+3 Keyword "let"
        8:6+1 Variable (declaration) "x"
        8:8+1 Operator "="
        8:10+3 Namespace "Box"
        8:14+4 Function "make"
        8:19+1 Number "1"
        9:2+3 Keyword "let"
        9:6+1 Function (declaration) "f"
        9:9+1 Parameter (declaration) "a"
        9:13+3 Type "box"
        9:17+1 Type "t"
        9:21+1 Operator "="
        9:23+3 Namespace "Int"
        9:27+3 Function "add"
        9:31+1 Variable "a"
        9:35+1 Variable "x"
        10:0+3 Keyword "end"
        12:0+3 Keyword "let"
        12:4+2 Variable (declaration) "p1"
        12:10+6 Keyword "module"
        12:17+1 Interface "S"
        12:20+1 Operator "="
        12:23+6 Keyword "module"
        12:30+1 Namespace "M"
        12:34+1 Interface "S"
        13:0+3 Keyword "let"
        13:4+2 Variable (declaration) "p2"
        13:10+6 Keyword "module"
        13:17+1 Interface "S"
        13:19+4 Keyword "with"
        13:24+4 Keyword "type"
        13:29+1 Type (declaration) "t"
        13:31+1 Operator "="
        13:33+3 Type "int"
        13:38+1 Operator "="
        13:41+6 Keyword "module"
        13:48+1 Namespace "M"
        14:0+3 Keyword "let"
        14:4+2 Variable (declaration) "p3"
        14:7+1 Operator "="
        14:10+6 Keyword "module"
        14:17+6 Keyword "struct"
        14:24+4 Keyword "type"
        14:29+1 Type (declaration) "t"
        14:31+1 Operator "="
        14:33+3 Type "int"
        14:37+3 Keyword "let"
        14:41+1 Variable (declaration) "x"
        14:43+1 Operator "="
        14:45+3 Namespace "Box"
        14:49+4 Function "make"
        14:54+1 Number "1"
        14:56+3 Keyword "let"
        14:60+1 Function (declaration) "f"
        14:63+1 Parameter (declaration) "a"
        14:67+3 Type "box"
        14:71+1 Type "t"
        14:75+1 Operator "="
        14:77+1 Variable "a"
        14:81+3 Keyword "end"
        14:87+1 Interface "S"
        16:0+3 Keyword "let"
        16:4+3 Function (declaration) "use"
        16:9+1 Parameter (declaration) "e"
        16:14+6 Keyword "module"
        16:21+1 Interface "S"
        16:25+1 Operator "="
        17:2+3 Keyword "let"
        17:6+6 Keyword "module"
        17:13+1 Namespace (declaration) "U"
        17:17+1 Interface "S"
        17:19+1 Operator "="
        17:22+3 Keyword "val"
        17:26+1 Variable "e"
        17:30+1 Interface "S"
        17:33+2 Keyword "in"
        18:2+3 Keyword "let"
        18:6+1 Variable (declaration) "b"
        18:10+3 Type "box"
        18:14+1 Namespace "U"
        18:16+1 Type "t"
        18:19+1 Operator "="
        18:21+1 Namespace "U"
        18:23+1 Variable "x"
        18:25+2 Keyword "in"
        19:2+1 Namespace "U"
        19:4+1 Function "f"
        19:6+1 Variable "b"
        |}])
;;

let%expect_test "unsized first-class modules: Package_addr hover and definition"
  =
  let source =
    {|module type UNSIZED_BOX = sig
  type t : unsized
  val x : t
  val mut y : t
  val n : int
  val read : ptr[t] @ read_only -> int
  val bump : ptr[t] -> int
end

let id_ptr (p : ptr['a] @ 'm) : ptr['a] @ 'm with 'a : unsized = p

let use_unsized (e : (module UNSIZED_BOX)) =
  let module U = (val e) in
  let px = id_ptr (&U.x) in
  let py = id_ptr (&U.y) in
  let pn = &U.n in
  Int.add (U.read px) (Int.add (U.bump py) pn.*)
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
        [ 1, 7 (* t in type t : unsized *)
        ; 9, 4 (* id_ptr *)
        ; 13, 19 (* & in &U.x *)
        ; 13, 22 (* U.x in &U.x *)
        ; 14, 19 (* & in &U.y *)
        ; 14, 22 (* U.y in &U.y *)
        ; 15, 11 (* & in &U.n *)
        ; 15, 14 (* U.n in &U.n *)
        ];
      [%expect
        {|
        1:7 1:7-1:8 ```stag type t ```
        1:7 no definition
        9:4 9:4-9:10 ```stag A.id_ptr : ptr['a] -> ptr['a] ```
        9:4 -> a.stag 9:4-9:10
        13:19 13:18-13:24 ```stag ptr[U.t] ```
        13:19 no definition
        13:22 13:20-13:23 ```stag U.x : U.t ```
        13:22 -> a.stag 12:13-12:14
        14:19 14:18-14:24 ```stag ptr[U.t] ```
        14:19 no definition
        14:22 14:20-14:23 ```stag U.y : U.t ```
        14:22 -> a.stag 12:13-12:14
        15:11 15:11-15:15 ```stag ptr[int] ```
        15:11 no definition
        15:14 15:12-15:15 ```stag U.n : int ```
        15:14 -> a.stag 12:13-12:14
        |}])
;;
