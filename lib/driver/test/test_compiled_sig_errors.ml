open! Import
open Source_helpers

(* A type path through a functor application in a signature sees the
   application's result as its signature makes it, as at top level. *)

let hiding_functor =
  {|
module F (X : sig end) = struct
  module Sub : sig end = struct type h = int end
end
|}
;;

let%expect_test "a type its signature hides, through an application in a \
                 module type"
  =
  check
    (hiding_functor
     ^ {|
module type T = sig
  module A : sig end
  type u = F(A).Sub.h
end
|}
    );
  [%expect
    {|
    ((Hidden_by_signature (error (Unbound_type "F(A).Sub.h"))
      (module_ "F(T.A).Sub"))
     @ t.stag:8:11-21)
    |}]
;;

let%expect_test "the same at top level" =
  check (hiding_functor ^ {|
module A = struct end
type u = F(A).Sub.h
|});
  [%expect
    {|
    ((Hidden_by_signature (error (Unbound_type "F(A).Sub.h"))
      (module_ "F(A).Sub"))
     @ t.stag:7:9-19)
    |}]
;;

let%expect_test "a module sealed with a module type naming a hidden type can't \
                 make it its own"
  =
  check
    (hiding_functor
     ^ {|
module type T = sig
  module A : sig end
  type u = F(A).Sub.h
end
module M : T = struct module A = struct end type u = int end
let x : M.u = 1
|}
    );
  [%expect
    {|
    ((Hidden_by_signature (error (Unbound_type "F(A).Sub.h"))
      (module_ "F(T.A).Sub"))
     @ t.stag:8:11-21)
    |}]
;;

let%expect_test "a type a functor's result signature hides" =
  check
    {|
module F (X : sig end) : sig type k end = struct type k = int type h = int end
module type T = sig
  module A : sig end
  type u = F(A).h
end
module M : T = struct module A = struct end type u = int end
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Unbound_type "F(A).h")) (module_ "F(T.A)")) @
     t.stag:5:11-17)
    |}]
;;

let%expect_test "a type a functor's result lacks" =
  check
    {|
module F (X : sig end) = struct type k = int end
module type T = sig
  module A : sig end
  type u = F(A).h
end
|};
  [%expect {| ((Unbound_type "F(A).h") @ t.stag:5:11-17) |}]
;;

let%expect_test "a visible type through an application is the application's" =
  check
    {|
module F (X : sig end) = struct
  module Sub : sig type h end = struct type h = int end
  type k = int
end
module type T = sig
  module A : sig end
  type u = F(A).Sub.h
  type v = F(A).k
end
module M : T = struct
  module A = struct end
  type u = F(A).Sub.h
  type v = int
end
module N : T = struct module A = struct end type u = int type v = int end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name u) (defined_at t.stag:16:44-56)) @
     t.stag:8:2-21)
    |}]
;;

(* A type of a signature that failed to elaborate is still declared, its uses
   explained by its error. *)

let%expect_test "a failed type of a functor's parameter in a signature" =
  check
    {|
module M : sig
  module F (X : sig type t = nope end) : sig type u = X.t end
end = struct
  module F (X : sig type t = int end) = struct type u = X.t end
end
|};
  [%expect {| ((Unbound_type nope) @ t.stag:3:29-33) |}]
;;

let%expect_test "a failed type of a functor's parameter" =
  check {|
module F (X : sig type t = nope end) = struct type u = X.t end
|};
  [%expect {| ((Unbound_type nope) @ t.stag:2:27-31) |}]
;;

let%expect_test "a failed type of a named module type of a parameter" =
  check
    {|
module type S = sig type t = nope end
module F (X : S) = struct type u = X.t end
|};
  [%expect {| ((Unbound_type nope) @ t.stag:2:29-33) |}]
;;

let%expect_test "a failed type of a sealed module" =
  check
    {|
module M : sig type t = nope val x : t end = struct type t = int let x = 1 end
type u = M.t
module N : sig type v = M.t end = struct type v = M.t end
|};
  [%expect {| ((Unbound_type nope) @ t.stag:2:24-28) |}]
;;

(* A signature defined in terms of itself fails, rather than standing for no
   items. *)

(* As in OCaml, a module's signature doesn't see the module. *)
let%expect_test "a functor's result signature applying the functor" =
  check
    {|
module F (X : sig type t end) : sig type u = F(X).u end = struct type u = int end
module G = F(struct type t = int end)
let x : G.u = 1
|};
  [%expect {| ((Unbound_module F) @ t.stag:2:45-51) |}]
;;

let%expect_test "a signature naming its module through its enclosing module" =
  check
    {|
module Outer = struct
  module M : sig type t = Outer.M.t end = struct type t = int end
end
|};
  [%expect {| ((Signature_cycle Outer.M) @ t.stag:3:26-35) |}]
;;

let%expect_test "a signature naming its module through an application" =
  check
    {|
module F (X : sig end) = struct
  module M : sig type t = F(X).M.t end = struct type t = int end
end
|};
  [%expect {| ((Signature_cycle "F(F.X).M") @ t.stag:3:26-34) |}]
;;

(* A seal's errors are reported once, by its own check, however often it is used
   before it. *)

let%expect_test "a seal used before its check" =
  check
    {|
let y = M.x
let z = M.x
module M : sig val x : int type t = nope end = struct let x = 1 type t = int end
type u = M.t
|};
  [%expect {| ((Unbound_type nope) @ t.stag:4:36-40) |}]
;;

let%expect_test "a functor's parameter seal used by applications" =
  check
    {|
module F (X : sig type t = nope2 end) = struct type u = X.t end
module G = F(struct type t = int end)
module H = F(struct type t = int end)
|};
  [%expect {| ((Unbound_type nope2) @ t.stag:2:27-32) |}]
;;

(* [with module] constrains only types: the module the signature seals provides
   the rest. *)

let%expect_test "with module needs only the types of the module it names" =
  check
    {|
module P = struct type t = int end
module type S = sig module M : sig type t val v : t exception E end end
module X : S with module M = P = struct
  module M = struct type t = int let v = 1 exception E end
end
let n : int = X.M.v
|};
  [%expect
    {|
    module P : sig
      type t = int
    end
    module type S = sig
      module M : sig
        type t
        val v : t
        exception E
      end
    end
    module X : sig
      module M : sig
        type t = P.t
        val v : t
        exception E
      end
    end
    val n : int
    |}]
;;

let%expect_test "with module checks the types of the module it names" =
  check
    {|
module B = struct type t = int end
module type U = sig module A : sig type t type z end end with module A = B
|};
  [%expect {| ((Signature_missing (kind type) (name z)) @ t.stag:3:16-74) |}]
;;
