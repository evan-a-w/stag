open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a module type is seen from before it, as a type is" =
  show
    {|
type holder = { r : (module R) }
let f (m : (module R)) = m
module type R = sig
  val x : int
end
|};
  [%expect
    {|
    type holder = { r : (module R) }
    val f : (module R) @ 'm0 -> (module R) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    module type R = sig
      val x : int
    end
    |}]
;;

let%expect_test "a module type includes one declared after it" =
  show
    {|
module type A = sig include B val y : int end
module type B = sig val x : int end
module M : A = struct let x = 1 let y = 2 end
|};
  [%expect
    {|
    module type A = sig
      val x : int
      val y : int
    end
    module type B = sig
      val x : int
    end
    module M : sig
      val x : int
      val y : int
    end
    |}]
;;

let%expect_test "a cycle of module types is an error" =
  show {|
module type A = sig include B end
module type B = sig include A end
|};
  [%expect {| The module type A is defined in terms of itself |}]
;;

let%expect_test "a module type declared after its use, shadowing an outer one" =
  show
    {|
module type S = sig val x : int end
module P = struct
  module M : S = struct let x = 1 end
  module type S = sig val y : int end
end
|};
  [%expect
    {| The module type S here is the one declared after it (at t.stag:5:14-15), not S: rename one of them |}]
;;
