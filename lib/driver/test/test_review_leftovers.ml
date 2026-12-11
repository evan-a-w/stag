open! Import
open Source_helpers

(* An application through a seal is checked against the seal's functor type,
   whatever the implementation's arity. *)
let%expect_test "an application with the wrong arity for its seal" =
  check
    {|
module M : sig module F (X : sig end) (Y : sig end) : sig end end = struct
  module F (X : sig end) = struct end
end
module A = struct end
module B = M.F(A)
|};
  [%expect
    {|
    ((Functor_signature_mismatch (name F) (reason "it takes 1 arguments, not 2"))
     @ t.stag:2:15-61)
    ((Functor_arity (functor_ M.F) (expected 2) (got 1)) @ t.stag:6:11-14)
    |}]
;;

(* A functor type describes a functor, never a structure: sealing one by it, or
   passing one for a functor-typed parameter, is an error. *)
let%expect_test "a structure sealed by a functor type" =
  check
    {|
module type FR = functor (Y : sig end) -> sig val v : int end
module M : FR = struct let v = 1 end
|};
  [%expect
    {| ((Invalid_constraint "A structure is not a functor") @ t.stag:3:7-8) |}]
;;

let%expect_test "a functor's body sealed by a functor type" =
  check
    {|
module type FR = functor (Y : sig end) -> sig val v : int end
module F (X : sig end) : FR = struct let v = 1 end
|};
  [%expect
    {| ((Invalid_constraint "A structure is not a functor") @ t.stag:3:7-8) |}]
;;

let%expect_test "an alias to a structure sealed by a functor type" =
  check
    {|
module type FR = functor (Y : sig end) -> sig val v : int end
module S = struct let v = 1 end
module M : FR = S
|};
  [%expect
    {|
    ((Functor_signature_mismatch (name S) (reason "it is not a functor")) @
     t.stag:4:7-8)
    |}]
;;

let%expect_test "a structure passed for a functor-typed parameter" =
  check
    {|
module type FR = functor (Y : sig end) -> sig val v : int end
module S = struct let v = 1 end
module P (X : FR) = struct end
module Q = P(S)
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ P) (param X)
      (error
       (Functor_signature_mismatch (name S) (reason "it is not a functor"))))
     @ t.stag:5:11-12)
    |}]
;;

(* A functor's body is a structure, so it can't be the functor its signature's
   result says. *)
let%expect_test "a functor with a body whose signature's result is a functor" =
  check
    {|
module type FR = functor (Y : sig end) -> sig val v : int end
module R : sig module F (X : sig end) : FR end = struct
  module F (X : sig end) = struct
    module G (Y : sig end) = struct let v = 3 end
  end
end
|};
  [%expect
    {|
    ((Functor_signature_mismatch (name F) (reason "its result is not a functor"))
     @ t.stag:3:15-42)
    |}]
;;

(* Aliases in a functor's result resolve through its parameters' signatures and
   functor applications, so the module they name is checked. *)
let%expect_test "aliases through applications in a functor's result" =
  check
    {|
module G (Y : sig end) = struct module N = struct type t = string end end
module type S = sig module H (Y : sig end) : sig module N : sig type t end end end
module Impl : sig
  module F (X : S) : sig module K : sig end module M = X.H(K).N  module L = X.H(G(X)).N end
end = struct
  module F (X : S) = struct
    module K = struct end
    module M = X.H(K).N
    module L = X.H(G(X)).N
  end
end
module Ok : sig
  module F (X : S) : sig module K : sig end module M : sig type t end end
end = Impl
module Bad : sig
  module F (X : S) : sig module K : sig end module M : sig type t = int end end
end = Impl
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:3:64-70))))
     @ t.stag:17:2-79)
    |}]
;;

(* A mode's reason names a value by its program path, never a signature's
   internal [Self]. *)
let%expect_test "the modes a signature gives values of functor parameters" =
  check
    {|
module type P = sig val p : ptr[int] @@ read_only end
module F (X : P) = struct let w _ = X.p.* <- 1 end
module type R = sig module G (Y : P) : sig val q : ptr[int] @@ read_only end end
module H (Z : R) = struct
  module A = struct let p = Ptr.make 1 end
  module B = Z.G(A)
  let w _ = B.q.* <- 1
end
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m72) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives F.X.p mode read_only" t.stag:2:40-49)
         ("F.X.p is used" t.stag:3:36-39)
         ("it is read from a pointer's cell, which may hold it" t.stag:3:36-41)
         ("it is dereferenced" t.stag:3:36-41)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:3:36-41)))))
     @ t.stag:3:36-41)
    ((Mode_error
      ("Mode mismatch" (var m96) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives H.Z.G(H.A).q mode read_only" t.stag:4:63-72)
         ("H.Z.G(H.A).q is used" t.stag:8:12-15)
         ("it is read from a pointer's cell, which may hold it" t.stag:8:12-17)
         ("it is dereferenced" t.stag:8:12-17)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:8:12-17)))))
     @ t.stag:8:12-17)
    |}]
;;

(* No path projects a functor's members: a type of its result shadowed in a
   nested signature is named through the functor's application. *)
let%expect_test "a functor's shadowed result type" =
  check
    {|
module F (X : sig end) (Y : sig end) : sig
  type t
  module N : sig type t  type u end with type u = t
end = struct
  type t = int
  module N = struct type t = bool  type u = int end
end
module type R = sig
  module G (X : sig end) : sig
    type t
    module N : sig type t  type u end with type u = t
  end
end
|};
  [%expect
    {|
    module F (X : sig end) (Y : sig end) : sig
      type t
      module N : sig
        type t
        type u = F(X)(Y).t
      end
    end
    module type R = sig
      module G (X : sig end) : sig
        type t
        module N : sig
          type t
          type u = G(X).t
        end
      end
    end
    |}]
;;
