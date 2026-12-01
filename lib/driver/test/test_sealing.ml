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
  [%expect
    {|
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
    ((Signature_value_mismatch (name s) (got int) (expected string)) @
     t.stag:7:2-16)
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

let%expect_test "abstraction: aliases of abstract types" =
  check
    {|
module M : sig
  type t
  type v = list[t]
  val x : v
end = struct
  type t = int
  type v = list[t]
  let x = [1]
end
let y : list[int] = M.x
let z : M.v = [1]
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:11:20-23)
    ((Unification_error
      (Type_mismatch (TCon M.t ()) (TCon int ()) (Base_types_not_equal M.t int)))
     @ t.stag:12:14-17)
    |}]
;;

let%expect_test "abstraction: fields and constructors" =
  check
    {|
module M : sig
  type t
  type r = { f : t }
  type c = C of t
  val r : r
  val c : c
end = struct
  type t = int
  type r = { f : t }
  type c = C of t
  let r = { f = 1 }
  let c = C 2
end
let a = Int.add M.r.f 1
let b = match M.c with | M.C n -> Int.add n 1
let c = M.C 3
let d = { M.f = 3 }
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:15:16-21)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:16:42-43)
    ((Unification_error
      (Type_mismatch (TCon M.t ()) (TCon int ()) (Base_types_not_equal M.t int)))
     @ t.stag:17:12-13)
    ((Unification_error
      (Type_mismatch (TCon M.t ()) (TCon int ()) (Base_types_not_equal M.t int)))
     @ t.stag:18:16-17)
    |}]
;;

let%expect_test "abstraction: values and polymorphism" =
  check
    {|
module M : sig
  type t
  val make : int -> t
  val id : 'a -> 'a
  val pair : t -> list[t]
end = struct
  type t = int
  let make n = n
  let id x = x
  let pair x = [x; 1]
end
let a = Int.add (M.id (M.make 1)) 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:13:22-32)
    |}]
;;

let%expect_test "abstraction: legitimate uses" =
  check
    {|
module M : sig
  type t
  type v = list[t]
  type r = { f : t }
  type c = C of t
  val make : int -> t
  val show : t -> int
  val id : 'a -> 'a
end = struct
  type t = int
  type v = list[t]
  type r = { f : t }
  type c = C of t
  let make n = n
  let show t = t
  let id x = x
end
let a : M.v = [M.make 1]
let b = M.show (M.id (match M.C (M.make 1) with | M.C n -> n))
let c = M.show { M.f = M.make 2 }.f
|};
  [%expect
    {|
    module M : sig
      type t = int
      type v = list[int]
      type r = { f : int }
      type c = C of int
      val make : 'a -> 'a
      val show : 'a -> 'a
      val id : 'a -> 'a
    end
    val a : list[M.t]
    val b : int
    val c : int
    |}]
;;

let%expect_test "abstraction: members of abstract types are hidden, even when \
                 the type is known"
  =
  check
    {|
module M : sig
  type r
  val r : r
end = struct
  type r = { f : int }
  let r = { f = 1 }
end
let a = M.r.f
let b = M.r.M.f
|};
  [%expect
    {|
    ((Unbound_field M.f) @ t.stag:9:12-13)
    ((Unbound_field M.f) @ t.stag:10:12-15)
    |}]
;;

let%expect_test "signature names resolve where the signature is written" =
  check
    {|
type u = int
module type S = sig
  type t
  val x : u
  val y : t
end
module M : S = struct
  type u = bool
  type t = string
  let x = 1
  let y = "y"
end
let a = Int.add M.x 1
module N : S = struct
  type u = bool
  type t = string
  let x = true
  let y = "y"
end
|};
  [%expect
    {| ((Signature_value_mismatch (name x) (got bool) (expected u)) @ t.stag:5:2-11) |}]
;;

let%expect_test "type items match up to aliases and renaming" =
  check
    {|
type i = int
module M : sig
  type t = i
  type l['a] = list['a]
  type c['a] = A of 'a | B of t
  type r['a] = { f : 'a; g : t }
end = struct
  type t = int
  type l['b] = list['b]
  type c['b] = A of 'b | B of i
  type r['b] = { f : 'b; g : int }
end
module N : sig
  type t = i
  type l['a] = list['a]
  type c['a] = A of 'a | B of t
  type d['a] = A of 'a | C of t
  type r['a] = { f : 'a; g : t }
  type p['a, 'b] = 'a * 'b
end = struct
  type t = bool
  type l['b] = list[int]
  type c['b] = A of 'b | B of 'b
  type d['b] = D of 'b | F of t
  type r['b] = { f : 'b; h : t }
  type p['a, 'b] = 'b * 'a
end
|};
  [%expect
    {|
    ((Signature_type_mismatch t) @ t.stag:15:2-12)
    ((Signature_type_mismatch l) @ t.stag:16:2-23)
    ((Signature_type_mismatch c) @ t.stag:17:2-31)
    ((Signature_type_mismatch d) @ t.stag:18:2-31)
    ((Signature_type_mismatch r) @ t.stag:19:2-32)
    ((Signature_type_mismatch p) @ t.stag:20:2-26)
    |}]
;;
