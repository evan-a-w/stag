open! Import

let%expect_test "definitions through a module alias" =
  Client.with_server
    ~files:
      [ ( "a.stag"
        , {|module M = struct
  type t = A
  let x = 1
end
module N = M
let y : N.t = N.A
let z = N.x
|}
        )
      ]
    (fun client ->
      Client.did_open client "a.stag";
      [%expect {| |}];
      List.iter
        [ 5, 10; 5, 16; 6, 10 ]
        ~f:(fun (line, character) ->
          Client.print_hover client "a.stag" ~line ~character;
          Client.print_definition client "a.stag" ~line ~character);
      [%expect
        {|
        5:10 5:8-5:11 ```stag type A.M.t ```
        5:10 -> a.stag 1:7-1:8
        5:16 5:14-5:17 ```stag A.M.A : A.M.t ```
        5:16 -> a.stag 1:11-1:12
        6:10 6:8-6:11 ```stag A.M.x : int ```
        6:10 -> a.stag 2:6-2:7
        |}])
;;
