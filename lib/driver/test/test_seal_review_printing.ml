open! Import
open Source_helpers

let%expect_test "printed signatures name types by their aliases" =
  check
    {|
type t = int
type pair['a] = 'a * 'a
let mk (x : int) : t = x
let get (x : t) : int = x
let swap (p : pair[t]) : pair[t] = p
let plain (x : int) = x
module M : sig
  type t
  type u = t
  val mk : int -> u
end = struct
  type t = int
  type u = t
  let mk (x : int) : u = x
end
let m = M.mk 1
|};
  [%expect
    {|
    type t = int
    type pair['a] = 'a * 'a
    val mk : int -> t
    val get : t -> int
    val swap : pair[t] -> pair[t]
    val plain : int -> int
    module M : sig
      type t
      type u = t
      val mk : int -> u
    end
    val m : M.u
    |}]
;;

let%expect_test "a manifest type of a sealed module is printed as the \
                 signature writes it"
  =
  check
    {|
module O : sig
  module P : sig type q end
  type pq = P.q
  type r = R of P.q
  type s = { f : P.q }
end = struct
  module P = struct type q = int end
  type pq = P.q
  type r = R of P.q
  type s = { f : P.q }
end
module O2 : sig
  module P : sig type q end
  type pq = P.q
end = struct
  module P = struct type q = int end
  type pq = int
end
|};
  [%expect
    {|
    module O : sig
      module P : sig
        type q
      end
      type pq = P.q
      type r = R of P.q
      type s = { f : P.q }
    end
    module O2 : sig
      module P : sig
        type q
      end
      type pq = P.q
    end
    |}]
;;

let%expect_test "a signature declaring a name twice is an error" =
  check
    {|
module type S = sig
  type t
  val x : t
end
module M : sig
  val mut x : int
  val x : int
  type t = int
  type t
  exception E
  exception E of int
  module N : sig end
  module N : sig end
  include S
end = struct
  let mut x = 1
  type t = int
  exception E
  module N = struct end
end
module type T = sig
  type u
  type u = int
end
|};
  [%expect
    {|
    ((Duplicate_signature_item (Value x)) @ t.stag:8:2-13)
    ((Duplicate_signature_item (Type t)) @ t.stag:10:2-8)
    ((Duplicate_signature_item (Exception E)) @ t.stag:12:2-20)
    ((Duplicate_signature_item (Module N)) @ t.stag:14:2-20)
    ((Duplicate_signature_item (Type t)) @ t.stag:15:2-11)
    ((Duplicate_signature_item (Value x)) @ t.stag:15:2-11)
    ((Duplicate_signature_item (Type u)) @ t.stag:24:2-14)
    |}]
;;

let%expect_test "a modality of a pointer in a declaration is printed" =
  check
    {|
type cell['a, 'p : mode] = { v : ptr['a @@ 'p] }
type c2['p : mode] = C of ptr[int @@ 'p]
type c3['a, 'p : mode] = ptr['a @@ 'p]
type c4['a] = ptr['a @@ external]
let get (c : cell[int, external]) = c.v
|};
  [%expect
    {|
    type cell['a, 'm0 : mode] = { v : ptr['a @@ 'm0] }
    type c2['m0 : mode] = C of ptr[int @@ 'm0]
    type c3['a, 'm0 : mode] = ptr['a @@ 'm0]
    type c4['a] = ptr['a @@ external]
    val get : cell[int, external] -> ptr[int @@ external]
    |}]
;;

let%expect_test "prelude types in a module type within a module type" =
  check
    {|
module type S = sig
  module type T = sig
    val x : int
    type t = list[option[int]]
  end
  val y : int
end
|};
  [%expect
    {|
    module type S = sig
      module type T = sig
        val x : int
        type t = list[option[int]]
      end
      val y : int
    end
    |}]
;;
