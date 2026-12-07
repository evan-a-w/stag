open! Import

let print_at client file positions =
  List.iter positions ~f:(fun (line, character) ->
    Client.print_hover client file ~line ~character;
    Client.print_definition client file ~line ~character)
;;

let%expect_test "hover and definitions inside a functor body and inline \
                 signatures"
  =
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module F (O : sig
  type t
  val x : t
end) : sig
  val y : O.t
  val id : O.t -> O.t
end = struct
  let id (a : O.t) : O.t = a
  let y : O.t = id O.x
end
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      print_at
        client
        "a.stag"
        [ 2, 6 (* val x in param sig *)
        ; 4, 6 (* val y in result sig *)
        ; 4, 12 (* O.t in result sig *)
        ; 7, 6 (* let id *)
        ; 7, 10 (* param a *)
        ; 7, 16 (* O.t in param annot *)
        ; 7, 27 (* a in body *)
        ; 8, 6 (* let y *)
        ; 8, 12 (* O.t in y annot *)
        ; 8, 16 (* id call *)
        ; 8, 21 (* O.x in body *)
        ];
      [%expect
        {|
        2:6 2:6-2:7 ```stag A.F.O.x : A.F.O.t ```
        2:6 -> a.stag 2:6-2:7
        4:6 4:6-4:7 ```stag A.F.y : A.F.O.t ```
        4:6 -> a.stag 8:6-8:7
        4:12 4:10-4:13 ```stag type O.t ```
        4:12 no definition
        7:6 7:6-7:8 ```stag A.F.id : A.F.O.t -> A.F.O.t ```
        7:6 -> a.stag 7:6-7:8
        7:10 7:10-7:11 ```stag a : A.F.O.t ```
        7:10 -> a.stag 7:10-7:11
        7:16 7:14-7:17 ```stag type A.F.O.t ```
        7:16 -> a.stag 1:7-1:8
        7:27 7:27-7:28 ```stag a : A.F.O.t ```
        7:27 -> a.stag 7:10-7:11
        8:6 8:6-8:7 ```stag A.F.y : A.F.O.t ```
        8:6 -> a.stag 8:6-8:7
        8:12 8:10-8:13 ```stag type A.F.O.t ```
        8:12 -> a.stag 1:7-1:8
        8:16 8:16-8:18 ```stag A.F.id : A.F.O.t -> A.F.O.t ```
        8:16 -> a.stag 7:6-7:8
        8:21 8:19-8:22 ```stag A.F.O.x : A.F.O.t ```
        8:21 -> a.stag 2:6-2:7
        |}])
;;

(* [Type_env.record_reference] keys type references by [Loc.t], so [O.t]
   annotations inside [F] still reflect the last checked instantiation; value
   and expression hovers inside [F] stay abstract. *)
let%expect_test "instantiating a functor preserves value hover inside its \
                 body, and instance uses jump to the functor"
  =
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module F (O : sig
  type t
  val x : t
end) = struct
  type box = Box of O.t
  let y : O.t = O.x
  let wrap (v : O.t) : box = Box v
end

module Int_arg = struct
  type t = int
  let x = 1
end

module Str_arg = struct
  type t = string
  let x = "hi"
end

module M1 = F (Int_arg)
module M2 = F (Str_arg)

let a = M1.y
let b : M2.box = M2.wrap M2.y
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      print_at
        client
        "a.stag"
        [ 5, 6 (* let y inside F *)
        ; 5, 12 (* O.t inside F *)
        ; 5, 18 (* O.x inside F *)
        ; 6, 6 (* let wrap inside F *)
        ; 6, 16 (* O.t in wrap *)
        ; 22, 11 (* M1.y *)
        ; 23, 12 (* M2.box *)
        ; 23, 22 (* M2.wrap *)
        ; 23, 28 (* M2.y *)
        ];
      [%expect
        {|
        5:6 5:6-5:7 ```stag A.F.y : A.F.O.t ```
        5:6 -> a.stag 5:6-5:7
        5:12 5:10-5:13 ```stag type A.Str_arg.t ```
        5:12 -> a.stag 15:7-15:8
        5:18 5:16-5:19 ```stag A.F.O.x : A.F.O.t ```
        5:18 -> a.stag 2:6-2:7
        6:6 6:6-6:10 ```stag A.F.wrap : A.F.O.t -> A.F.box ```
        6:6 -> a.stag 6:6-6:10
        6:16 6:16-6:19 ```stag type A.Str_arg.t ```
        6:16 -> a.stag 15:7-15:8
        22:11 22:8-22:12 ```stag A.F(A.Int_arg).y : int ```
        22:11 -> a.stag 5:6-5:7
        23:12 23:8-23:14 ```stag type A.F(A.Str_arg).box ```
        23:12 -> a.stag 4:7-4:10
        23:22 23:17-23:24 ```stag A.F(A.Str_arg).wrap : string -> A.F(A.Str_arg).box ```
        23:22 -> a.stag 6:6-6:10
        23:28 23:25-23:29 ```stag A.F(A.Str_arg).y : string ```
        23:28 -> a.stag 5:6-5:7
        |}])
;;

let%expect_test "hover and definitions in a functor interface (.stagi)" =
  Client.with_server
    ~files:
      [ "stag-project", ""
      ; "lib/stag", "(library (name lib))"
      ; ( "lib/box.stag"
        , {|module F (O : sig
  type t
  val x : t
end) = struct
  type t = Wrap of O.t
  let y = O.x
  let make (v : O.t) : t = Wrap v
end
|}
        )
      ; ( "lib/box.stagi"
        , {|module F (O : sig
  type t
  val x : t
end) : sig
  type t = Wrap of O.t
  val y : O.t
  val make : O.t -> t
end
|}
        )
      ; "app/stag", "(executable (name app) (libraries lib))"
      ; ( "app/main.stag"
        , {|module M = Lib.Box.F (struct
  type t = int
  let x = 42
end)
let r = M.make M.y
|}
        )
      ]
    (fun client ->
      Client.did_open client "lib/box.stagi";
      [%expect {| |}];
      print_at
        client
        "lib/box.stagi"
        [ 2, 6 (* val x in param sig *)
        ; 4, 21 (* O.t in type decl *)
        ; 5, 6 (* val y in result sig *)
        ; 5, 12 (* O.t in val y *)
        ; 6, 6 (* val make in result sig *)
        ; 6, 15 (* O.t in val make *)
        ; 6, 20 (* t in val make *)
        ];
      [%expect
        {|
        2:6 2:6-2:7 ```stag Lib.Box.F.O.x : O.t ```
        2:6 -> lib/box.stag 2:6-2:7
        4:21 4:19-4:22 ```stag type O.t ```
        4:21 no definition
        5:6 5:6-5:7 ```stag Lib.Box.F.y : O.t ```
        5:6 -> lib/box.stag 5:6-5:7
        5:12 5:10-5:13 ```stag type O.t ```
        5:12 no definition
        6:6 6:6-6:10 ```stag Lib.Box.F.make : O.t -> t ```
        6:6 -> lib/box.stag 6:6-6:10
        6:15 6:13-6:16 ```stag type O.t ```
        6:15 no definition
        6:20 6:20-6:21 ```stag type t ```
        6:20 no definition
        |}];
      Client.did_open client "app/main.stag";
      [%expect {| |}];
      print_at
        client
        "app/main.stag"
        [ 2, 6 (* let x inside struct arg *)
        ; 4, 11 (* M.make *)
        ; 4, 17 (* M.y *)
        ];
      [%expect
        {|
        2:6 2:6-2:7 ```stag Main.M#1.x : int ```
        2:6 -> app/main.stag 2:6-2:7
        4:11 4:8-4:14 ```stag Lib.Box.F(Main.M#1).make : int -> Lib.Box.F(Main.M#1).t ```
        4:11 -> lib/box.stag 6:6-6:10
        4:17 4:15-4:18 ```stag Lib.Box.F(Main.M#1).y : int ```
        4:17 -> lib/box.stag 5:6-5:7
        |}])
;;

let%expect_test "hover and definitions in a nested functor signature" =
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module Outer : sig
  module F (O : sig
    type t
    val x : t
  end) : sig
    val y : O.t
  end
end = struct
  module F (O : sig
    type t
    val x : t
  end) = struct
    let y = O.x
  end
end
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      print_at
        client
        "a.stag"
        [ 3, 8 (* val x in sealed functor param *)
        ; 5, 8 (* val y in sealed functor result *)
        ; 12, 8 (* let y in impl functor body *)
        ; 12, 14 (* O.x in impl functor body *)
        ];
      [%expect
        {|
        3:8 3:8-3:9 ```stag A.Outer.F.O.x : O.t ```
        3:8 -> a.stag 10:8-10:9
        5:8 5:8-5:9 ```stag A.Outer.F.y : O.t ```
        5:8 -> a.stag 12:8-12:9
        12:8 12:8-12:9 ```stag A.Outer.F.y : A.Outer.F.O.t ```
        12:8 -> a.stag 12:8-12:9
        12:14 12:12-12:15 ```stag A.Outer.F.O.x : A.Outer.F.O.t ```
        12:14 -> a.stag 10:8-10:9
        |}])
;;
