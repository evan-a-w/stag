open! Import
open Source_helpers

let%expect_test "signatures are parsed but not yet checked" =
  check
    {|
module type S = sig
  type t
  val x : t
end
module M : S = struct
  type t = int
  let x = 1
end
|};
  [%expect
    {|
    (Signatures_unsupported @ t.stag:2:0-5:3)
    (Signatures_unsupported @ t.stag:6:0-9:3)
    |}]
;;
