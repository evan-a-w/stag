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
    module type S = sig
      type t
      val x : t
      val show : t -> int
    end
    module M : sig
      type t
      val x : t
      val show : t -> int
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
    ((Hidden_by_signature (error (Not_in_scope M.hidden)) (module_ M)) @
     t.stag:9:8-16)
    ((Hidden_by_signature (error (Unbound_constructor M.A)) (module_ M)) @
     t.stag:10:8-11)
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
    ((Signature_type_mismatch (name v) (defined_at t.stag:9:2-16)) @
     t.stag:4:2-16)
    ((Signature_missing (kind value) (name x)) @ t.stag:5:6-7)
    ((Signature_value_mismatch (name id) (got "int -> int") (expected "'a -> 'a")
      (defined_at t.stag:10:2-24))
     @ t.stag:6:2-19)
    ((Signature_value_mismatch (name s) (got int) (expected string)
      (defined_at t.stag:11:2-11))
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
  [%expect {|
    module M : sig
      exception E
    end
    |}]
;;

let%expect_test "abstraction: aliases of abstract types" =
  check
    {|
module M : sig
  type t
  type v = list[t]
  val x : v @@ portable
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
      type t
      type v = list[t]
      type r = { f : t }
      type c = C of t
      val make : int -> t
      val show : t -> int
      val id : 'a -> 'a
    end
    val a : M.v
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
    ((Hidden_by_signature (error (Unbound_field M.f)) (module_ M)) @
     t.stag:9:12-13)
    ((Hidden_by_signature (error (Unbound_field M.f)) (module_ M)) @
     t.stag:10:12-15)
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
    {|
    ((Signature_value_mismatch (name x) (got bool) (expected int)
      (defined_at t.stag:18:2-14))
     @ t.stag:5:2-11)
    |}]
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
    ((Signature_type_mismatch (name t) (defined_at t.stag:22:2-15)) @
     t.stag:15:2-12)
    ((Signature_type_mismatch (name l) (defined_at t.stag:23:2-24)) @
     t.stag:16:2-23)
    ((Signature_type_mismatch (name c) (defined_at t.stag:24:2-32)) @
     t.stag:17:2-31)
    ((Signature_type_mismatch (name d) (defined_at t.stag:25:2-31)) @
     t.stag:18:2-31)
    ((Signature_type_mismatch (name r) (defined_at t.stag:26:2-32)) @
     t.stag:19:2-32)
    ((Signature_type_mismatch (name p) (defined_at t.stag:27:2-26)) @
     t.stag:20:2-26)
    |}]
;;

let%expect_test "row and mode parameters match up to renaming" =
  check
    {|
type i = int
module M : sig
  type x[{..'r}] = {`x : i; ..'r}
  type f['p : mode] = { f : i @ local 'p -> i }
  type g['p : mode, 'q : mode] = { g : i @ 'p -> i @ 'q }
end = struct
  type x[{..'s}] = {`x : int; ..'s}
  type f['m : mode] = { f : int @ local 'm -> int }
  type g['a : mode, 'b : mode] = { g : int @ 'a -> int @ 'b }
end
module N : sig
  type x[{..'r}] = {`x : i; ..'r}
  type y[{..'r}, {..'s}] = {`x : i; ..'r}
  type f['p : mode] = { f : i @ local 'p -> i }
  type g['p : mode, 'q : mode] = { g : i @ 'p -> i @ 'q }
  type h['p : mode] = { h : i @ 'p -> i }
end = struct
  type x[{..'s}] = {`x : bool; ..'s}
  type y[{..'r}, {..'s}] = {`x : int; ..'s}
  type f['m : mode] = { f : int @ local -> int }
  type g['a : mode, 'b : mode] = { g : int @ 'a -> int @ 'a }
  type h['p : mode] = { h : int @ local -> int }
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name x) (defined_at t.stag:19:2-36)) @
     t.stag:13:2-33)
    ((Signature_type_mismatch (name y) (defined_at t.stag:20:2-43)) @
     t.stag:14:2-41)
    ((Signature_type_mismatch (name f) (defined_at t.stag:21:2-48)) @
     t.stag:15:2-47)
    ((Signature_type_mismatch (name g) (defined_at t.stag:22:2-61)) @
     t.stag:16:2-57)
    ((Signature_type_mismatch (name h) (defined_at t.stag:23:2-48)) @
     t.stag:17:2-41)
    |}]
;;

let%expect_test "field and constructor modalities match up to renaming" =
  check
    {|
module M : sig
  type b['a, 'm : mode] = Wrap of 'a @@ 'm
  type r['m : mode] = { r : int @@ 'm }
  type p = { p : int @@ portable global }
end = struct
  type b['x, 'n : mode] = Wrap of 'x @@ 'n
  type r['k : mode] = { r : int @@ 'k }
  type p = { p : int @@ global portable }
end
module N : sig
  type r['m : mode, 'n : mode] = { r : int @@ 'm }
  type p = { p : int @@ portable }
end = struct
  type r['a : mode, 'b : mode] = { r : int @@ 'b }
  type p = { p : int @@ global }
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name r) (defined_at t.stag:15:2-50)) @
     t.stag:12:2-50)
    ((Signature_type_mismatch (name p) (defined_at t.stag:16:2-32)) @
     t.stag:13:2-34)
    |}]
;;

let%expect_test "outside uses take modes from the signature" =
  check
    {|
module M : sig
  val k : string @@ const
  val s : string @@ nonportable
  val f : string -> string @@ portable
end = struct
  let k = "k"
  let s = "s"
  let f x = x
end
let a @ const = M.k
let b @ const = M.s
let c @ const = M.f
let d @ portable = M.f
let mut cell = "c"
module N : sig
  val mut w : string @@ const
end = struct
  let mut w @ const = "w"
end
let set u = N.w <- cell
let set_ok u = N.w <- "ok"
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m83) (axis stage) (lower Nonportable) (upper Const)
       (lower_because
        (("the signature gives M.s mode nonportable" t.stag:4:20-31)
         ("M.s is used" t.stag:12:16-19)))
       (upper_because
        (("it is annotated const" t.stag:12:8-13)
         ("it is bound by an annotated let" t.stag:12:8-13)))))
     @ t.stag:12:16-19)
    ((Mode_error
      ("Mode mismatch" (var m87) (axis stage) (lower Portable) (upper Const)
       (lower_because
        (("the signature gives M.f mode portable" t.stag:5:30-38)
         ("M.f is used" t.stag:13:16-19)))
       (upper_because
        (("it is annotated const" t.stag:13:8-13)
         ("it is bound by an annotated let" t.stag:13:8-13)))))
     @ t.stag:13:16-19)
    ((Mode_error
      ("Mode mismatch" (var m104) (axis stage) (lower Nonportable) (upper Const)
       (lower_because
        (("cell is mutable" t.stag:21:19-23)
         ("it is assigned to N.w" t.stag:21:12-23)))
       (upper_because (("it is annotated const" t.stag:19:14-19)))))
     @ t.stag:21:12-23)
    |}]
;;

let%expect_test "implementations must be at least as permissive as the \
                 signature"
  =
  check
    {|
module M : sig
  val f : string -> string @@ const
  val g : string -> string @@ const
  val mut m : string @@ portable
  val v : string @@ 'm
  val mut n : string @@ const
end = struct
  let mut n @ portable = "n"
  let mut cnt = "a"
  let f = let c = cnt in fun x -> String.append x c
  let g x = x
  let mut m = "a"
  let v = "v"
end
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m116) (axis stage) (lower Nonportable) (upper Const)
       (lower_because
        (("M.cnt is mutable" t.stag:11:18-21) ("c is bound" t.stag:11:10-51)
         ("M.f is used" t.stag:3:2-35)))
       (upper_because
        (("the signature gives f mode const (the value's mode needs no modality)"
          t.stag:3:30-35)))))
     @ t.stag:3:30-35)
    ((Mode_error
      ("Mode mismatch" (var m116) (axis provenance) (lower Gc) (upper Static)
       (lower_because
        (("M.cnt is mutable" t.stag:11:18-21)
         ("c is captured by a closure" t.stag:11:50-51)
         ("the closure is made at run time, unless it is [const]"
          t.stag:11:25-51)
         ("the closure is made" t.stag:11:25-51) ("M.f is used" t.stag:3:2-35)))
       (upper_because
        (("the signature gives f mode static (the value's mode needs no modality)"
          t.stag:3:30-35)))))
     @ t.stag:3:30-35)
    ((Invalid_mode "a signature item's modality can't be a variable") @
     t.stag:6:20-22)
    ((Mode_error
      ("Mode mismatch" (var m131) (axis stage) (lower Portable) (upper Const)
       (lower_because
        (("it is annotated portable" t.stag:9:14-22)
         ("the values n holds are read at the signature's mode" t.stag:7:2-29)))
       (upper_because
        (("the signature gives n mode const (the value's mode needs `@@ static`)"
          t.stag:7:24-29)))))
     @ t.stag:7:2-29)
    |}]
;;

let%expect_test "the modality hint is of the mode a nested seal gives" =
  check
    {|
module O : sig
  module I : sig val r : ptr[int] end
end = struct
  module I : sig val r : ptr[int] @@ read_only end = struct
    let r = Ptr.make 1
  end
end
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m79) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives O.I.r mode read_only" t.stag:5:37-46)
         ("O.I.r is used" t.stag:3:17-33)))
       (upper_because
        (("the signature gives r mode writable (the value's mode needs `@@ read_only`)"
          t.stag:3:25-33)))))
     @ t.stag:3:25-33)
    |}]
;;

let%expect_test "the signature output shows a sealed module as seen from \
                 outside"
  =
  check
    {|
module M : sig
  type t
  type u = A | B
  val k : string @@ const
  val p : string -> string @@ portable
  val mut m : int
  val x : t
end = struct
  type t = string
  type u = A | B
  let k = "k"
  let p s = s
  let mut m = 0
  let x = "x"
  let hidden = 1
end
|};
  [%expect
    {|
    module M : sig
      type t
      type u = A | B
      val k : string
      val p : string -> string
      val mut m : int
      val x : t
    end
    |}]
;;

let%expect_test "include splices a module type's items" =
  check
    {|
type u = int
module type S = sig
  type t
  val x : t
  val u : u
end
module M : sig
  include S
  val show : t -> int
end = struct
  type t = int
  let x = 1
  let u = 2
  let show t = Int.add t 1
end
let y = M.show M.x
let z = Int.add M.u 1
|};
  [%expect
    {|
    type u = int
    module type S = sig
      type t
      val x : t
      val u : u
    end
    module M : sig
      type t
      val x : t
      val u : u
      val show : t -> int
    end
    val y : int
    val z : int
    |}]
;;

let%expect_test "non-local names resolve where the module type is written" =
  check
    {|
module A = struct
  type t = int
  module type S = sig
    val x : t
  end
end
type t = string
module M : A.S = struct
  let x = 1
end
let y = Int.add M.x 1
|};
  [%expect
    {|
    module A : sig
      type t = int
      module type S = sig
        val x : t
      end
    end
    type t = string
    module M : sig
      val x : A.t
    end
    val y : int
    |}]
;;

let%expect_test "with type" =
  check
    {|
module type S = sig
  type t
  type box['a]
  val x : t
  val box : box[int] @@ portable
end
module M : S with type t = int with type box['a] = list['a] = struct
  type t = int
  type box['a] = list['a]
  let x = 1
  let box = [1]
end
let y = Int.add M.x 1
let z : list[int] = M.box
|};
  [%expect
    {|
    module type S = sig
      type t
      type box['a]
      val x : t
      val box : box[int] @@ portable
    end
    module M : sig
      type t = int
      type box['a] = list['a]
      val x : t
      val box : box[int]
    end
    val y : int
    val z : list[int]
    |}]
;;

let%expect_test "with type on a nested module's type" =
  check
    {|
module type S = sig
  module Inner : sig
    type t
    val x : t
  end
end
module M : S with type Inner.t = int = struct
  module Inner = struct
    type t = int
    let x = 1
  end
end
let y = Int.add M.Inner.x 1
module N : S with type Nope.t = int = struct
  module Inner = struct
    type t = int
    let x = 1
  end
end
module O : S with type Inner.t = string = struct
  module Inner = struct
    type t = int
    let x = 1
  end
end
|};
  [%expect
    {|
    ((Invalid_constraint "The signature has no module Nope") @ t.stag:15:11-35)
    ((Signature_type_mismatch (name t) (defined_at t.stag:23:4-16)) @
     t.stag:21:11-39)
    |}]
;;

let%expect_test "with type errors" =
  check
    {|
module type S = sig
  type t
  type u = int
end
module M : S with type v = int = struct
  type t = int
  type u = int
end
module N : S with type u = int = struct
  type t = int
  type u = int
end
module O : S with type t['a] = int = struct
  type t = int
  type u = int
end
module P : S with type t = nope = struct
  type t = int
  type u = int
end
module Q : S with type t = string = struct
  type t = int
  type u = int
end
|};
  [%expect
    {|
    ((Invalid_constraint "The signature has no type v") @ t.stag:6:11-30)
    ((Invalid_constraint
      "The type u can't be constrained: the signature already defines it")
     @ t.stag:10:11-30)
    ((Invalid_constraint "The type t has 0 parameters in the signature, not 1") @
     t.stag:14:11-34)
    ((Unbound_type nope) @ t.stag:18:27-31)
    ((Signature_type_mismatch (name t) (defined_at t.stag:23:2-14)) @
     t.stag:22:11-33)
    |}]
;;

let%expect_test "with type checks the kinds of the parameters" =
  check
    {|
module type S = sig
  type t['a]
  type u[{..'r}]
  val x : t[int]
end
module M : S with type t['p : mode] = int = struct
  type t['p : mode] = int
  type u[{..'r}] = int
  let x = 1
end
module N : S with type t['a] = int = struct
  type t['a] = int
  type u[{..'r}] = int
  let x = 1
end
let n : int = N.x
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:8:2-25)) @
     t.stag:3:2-12)
    ((Invalid_constraint
      "The parameters of type t have different kinds in the signature")
     @ t.stag:7:11-41)
    |}]
;;

let%expect_test "with module strengthens to the module's types" =
  check
    {|
module Key = struct
  type t = int
  type map['a] = list['a]
end
module type S = sig
  module K : sig
    type t
    type map['a]
  end
  val k : K.t
end
module M : S with module K = Key = struct
  module K = struct
    type t = int
    type map['a] = list['a]
  end
  let k = 1
end
let y = Int.add M.k 1
module N : S = struct
  module K = struct
    type t = int
    type map['a] = list['a]
  end
  let k = 1
end
let z = Int.add N.k 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon N.K.t ())
       (Base_types_not_equal int N.K.t)))
     @ t.stag:28:16-19)
    |}]
;;

let%expect_test "with module of a view strengthens to the view's types" =
  check
    {|
module M = struct type t = int end
module V : sig type t end = M
module type S = sig module A : sig type t end end
module X : S with module A = V = struct module A = V end
let from_view (x : V.t) : X.A.t = x
let from_target (x : M.t) : X.A.t = x
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon V.t ()) (TCon int ()) (Base_types_not_equal V.t int)))
     @ t.stag:7:36-37)
    |}]
;;

let%expect_test "with module of a view is not its target" =
  check
    {|
module M = struct type t = int end
module V : sig type t end = M
module type S = sig module A : sig type t end end
module X : S with module A = V = struct module A = M end
let leak (x : int) : X.A.t = x
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:2:18-30)) @
     t.stag:5:11-30)
    ((Unification_error
      (Type_mismatch (TCon V.t ()) (TCon int ()) (Base_types_not_equal V.t int)))
     @ t.stag:6:29-30)
    |}]
;;

let%expect_test "with module errors" =
  check
    {|
module Key = struct
  type t = int
end
module type S = sig
  module K : sig
    type t
  end
end
module M : S with module J = Key = struct
  module K = struct
    type t = int
  end
end
module N : S with module K = Nope = struct
  module K = struct
    type t = int
  end
end
module O : S with module K = Key = struct
  module K = struct
    type t = string
  end
end
|};
  [%expect
    {|
    ((Invalid_constraint "The signature has no module J") @ t.stag:10:11-32)
    ((Unbound_module Nope) @ t.stag:15:29-33)
    ((Signature_type_mismatch (name t) (defined_at t.stag:22:4-19)) @
     t.stag:20:11-32)
    |}]
;;

let%expect_test "unbound module types and names in signatures" =
  check
    {|
module M : Nope = struct
  let x = 1
end
module N : sig
  val x : nope
  val y : int
end = struct
  let x = 1
  let y = 2
end
module type S = sig
  include Nope2
end
|};
  [%expect
    {|
    ((Unbound_module_type Nope) @ t.stag:2:11-15)
    ((Unbound_type nope) @ t.stag:6:10-14)
    ((Unbound_module_type Nope2) @ t.stag:13:10-15)
    |}]
;;

let%expect_test "nested modules, exceptions and module types from outside" =
  check
    {|
module M : sig
  module Sub : sig
    type t
    val make : int -> t
    val get : t -> int
  end
  exception E of int
  module type S = sig
    val v : int
  end
end = struct
  module Sub = struct
    type t = int
    let make x = x
    let get x = x
    let hidden = 1
  end
  exception E of int
  module type S = sig
    val v : int
  end
end
module X : M.S = struct
  let v = 3
end
let a = M.Sub.get (M.Sub.make 1)
let b = raise (M.E 1)
let c = match () with
  | () -> 1
  | exception M.E n -> n
let d = X.v
|};
  [%expect
    {|
    module M : sig
      module Sub : sig
        type t
        val make : int -> t
        val get : t -> int
      end
      exception E of int
      module type S = sig
        val v : int
      end
    end
    module X : sig
      val v : int
    end
    val a : int
    val b : '_a
    val c : int
    val d : int
    |}];
  check
    {|
module M : sig
  module Sub : sig
    type t
    val make : int -> t
  end
end = struct
  module Sub = struct
    type t = int
    let make x = x
    let hidden = 1
  end
end
let a = Int.add (M.Sub.make 1) 1
let b = M.Sub.hidden
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.Sub.t ())
       (Base_types_not_equal int M.Sub.t)))
     @ t.stag:14:16-30)
    ((Hidden_by_signature (error (Not_in_scope M.Sub.hidden)) (module_ M.Sub)) @
     t.stag:15:8-20)
    |}]
;;

let%expect_test "missing and mismatched nested items" =
  check
    {|
module M : sig
  module Sub : sig
    val x : int
  end
  module Gone : sig end
  exception E of int
  exception F
  exception G of int
  module type S = sig val v : int end
  module type T = sig val v : int end
end = struct
  module Sub = struct
    let x = true
  end
  exception E of bool
  exception G of int * int
  module type S = sig val v : bool end
end
|};
  [%expect
    {|
    ((Signature_value_mismatch (name x) (got bool) (expected int)
      (defined_at t.stag:14:4-16))
     @ t.stag:4:4-15)
    ((Signature_missing (kind module) (name Gone)) @ t.stag:6:9-13)
    ((Signature_exception_mismatch (name E) (defined_at t.stag:16:2-21)) @
     t.stag:7:2-20)
    ((Signature_missing (kind exception) (name F)) @ t.stag:8:12-13)
    ((Signature_exception_mismatch (name G) (defined_at t.stag:17:2-26)) @
     t.stag:9:2-20)
    ((Signature_module_type_mismatch (name S) (defined_at t.stag:18:2-38)) @
     t.stag:10:2-37)
    ((Signature_missing (kind "module type") (name T)) @ t.stag:11:14-15)
    |}]
;;

let%expect_test "a signature naming its own module sees it sealed" =
  check
    {|
module M : sig
  type t
  val x : M.t
end = struct
  type t = int
  let x = 1
end
|};
  [%expect {|
    module M : sig
      type t
      val x : t
    end
    |}]
;;

let%expect_test "a signature's cyclic abbreviation is reported, not dropped" =
  check
    {|
module M : sig type t = t  val x : t end = struct type t = int  let x = 1 end
|};
  [%expect {| ((Cyclic_type_alias M.t) @ t.stag:2:20-21) |}]
;;

let%expect_test "a value's type is shown as seen through its seals" =
  check
    {|
module M : sig type t  val x : t end = struct type t = int  let x = 42 end
module A = M
module B : sig type t = int  val x : int end = A
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:2:15-21)) @
     t.stag:4:15-27)
    ((Signature_value_mismatch (name x) (got M.t) (expected int)
      (defined_at t.stag:2:23-32))
     @ t.stag:4:29-40)
    |}]
;;

let%expect_test "a spliced module matches its signature" =
  check
    {|
module M : sig module Sub : sig val x : int end end = struct
  module Sub = .~([ Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1) ])
end
let x : int = M.Sub.x
|};
  check
    {|
module M : sig module Sub : sig val y : int end end = struct
  module Sub = .~([ Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1) ])
end
|};
  [%expect
    {|
    module M : sig
      module Sub : sig
        val x : int
      end
    end
    val x : int
    ((Signature_missing (kind value) (name y)) @ t.stag:2:36-37)
    |}]
;;
