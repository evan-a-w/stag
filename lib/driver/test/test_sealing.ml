open! Import
open Source_helpers

let%expect_test "a module type sealing a module, used by name" =
  check
    {|
module type S = sig
  type t
  val x : t
  val show : t -> int
end
module M : S = struct
  type t = int
  let x = 1
  let show t = Int.add t 1
end
let y = M.show M.x
|};
  [%expect {|
    module M : sig
      type t = int
      val x : int
      val show : int -> int
    end
    val y : int
    |}]
;;

let%expect_test "abstract types are opaque outside" =
  check
    {|
module M : sig
  type t
  val x : t
end = struct
  type t = int
  let x = 1
end
let y = Int.add M.x 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:9:16-19)
    |}]
;;

let%expect_test "hidden items" =
  check
    {|
module M : sig
  val x : int
end = struct
  let x = 1
  let hidden = 2
  type u = A
end
let y = M.hidden
let z = M.A
|};
  [%expect
    {|
    ((Not_in_scope M.hidden) @ t.stag:9:8-16)
    ((Unbound_constructor M.A) @ t.stag:10:8-11)
    |}]
;;

let%expect_test "missing items and mismatches" =
  check
    {|
module M : sig
  type t
  type v = A | B
  val x : int
  val id : 'a -> 'a
  val s : string
end = struct
  type v = A | C
  let id x = Int.add x 1
  let s = 1
end
|};
  [%expect
    {|
    ((Signature_missing (kind type) (name t)) @ t.stag:3:7-8)
    ((Signature_type_mismatch v) @ t.stag:4:2-16)
    ((Signature_missing (kind value) (name x)) @ t.stag:5:6-7)
    ((Signature_value_mismatch (name id) (got "int -> int")
      (expected "'a -> 'a"))
     @ t.stag:6:2-19)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:7:2-16)
    |}]
;;

let%expect_test "val mut" =
  check
    {|
module M : sig
  val mut a : int
  val b : int
end = struct
  let mut a = 1
  let mut b = 2
end
let f (u : unit) = M.a <- 3
let g (u : unit) = M.b <- 3
|};
  [%expect {| ((Signature_immutable M.b) @ t.stag:10:19-27) |}]
;;

let%expect_test "unsupported signature items" =
  check {|
module M : sig
  exception E
end = struct
  exception E
end
|};
  [%expect {| (Signatures_unsupported @ t.stag:2:11-4:3) |}]
;;
