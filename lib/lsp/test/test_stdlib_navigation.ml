open! Import
open Prelude_checkout

let%expect_test "hover, definition and declaration in the prelude's sources" =
  Client.with_server ~files:checkout (fun client ->
    Client.did_open client "stag/stdlib/prelude/prelude.stag";
    Client.did_open client "stag/stdlib/core/list.stag";
    let prelude = "stag/stdlib/prelude/prelude.stag" in
    let list = "stag/stdlib/core/list.stag" in
    at client prelude "Intrinsic.raise" ~f:Client.print_hover;
    at client prelude "Intrinsic.raise" ~offset:10 ~f:Client.print_hover;
    at client list "Int.succ" ~offset:4 ~f:Client.print_hover;
    at client list "Int.succ" ~offset:4 ~f:Client.print_definition;
    at client list "Int.succ" ~offset:4 ~f:Client.print_declaration;
    at client list "let length" ~offset:4 ~f:Client.print_hover;
    at client list "let length" ~offset:4 ~f:Client.print_declaration;
    [%expect
      {|
      68:12 68:12-68:27 ```stag raise : exn -> 'a ```
      68:22 68:12-68:27 ```stag raise : exn -> 'a ```
      15:36 15:32-15:40 ```stag Core.Int.succ : int -> int ```
      15:36 -> stag/stdlib/core/int.stag 22:4-22:8
      15:36 -> stag/stdlib/core/int.stagi 21:4-21:8
      11:4 11:4-11:10 ```stag Core.List.length : list['a] -> int ```
      11:4 -> stag/stdlib/core/list.stagi 3:4-3:10
      |}])
;;
