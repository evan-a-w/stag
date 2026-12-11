open! Import
open Source_helpers

let elt =
  {|
module type S = sig
  type t
  val x : t
end
module A = struct type t = int let x = 1 end
module B = struct type t = int let x = 2 end
|}
;;

let%expect_test "a seal in a functor's body naming the parameter" =
  run
    (elt
     ^ {|
module F (O : S) = struct
  module M : sig
    type u
    val make : O.t -> u
    val get : u -> O.t
  end = struct
    type u = O.t
    let make x = x
    let get x = x
  end
  module N : sig
    val get : O.t
  end = struct
    let get = O.x
  end
end
module FA = F (A)
module FA2 = F (A)
module FB = F (B)
let same (x : FA.M.u) : FA2.M.u = x
let v = FA.M.get (FA.M.make 3)
let w = FB.N.get
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module A : sig
      type t = int
      val x : int
    end
    module B : sig
      type t = int
      val x : int
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module M : sig
        type u
        val make : O.t -> u
        val get : u -> O.t
      end
      module N : sig
        val get : O.t
      end
    end
    module FA = F(A)
    module FA2 = F(A)
    module FB = F(B)
    val same : FA.M.u -> FA.M.u
    val v : A.t
    val w : B.t
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    (B.x 2)
    ("F(A).M.make" <fun>)
    ("F(A).M.get" <fun>)
    ("F(A).N.get" 1)
    ("F(B).M.make" <fun>)
    ("F(B).M.get" <fun>)
    ("F(B).N.get" 2)
    (same <fun>)
    (v 3)
    (w 2)
    |}]
;;

let%expect_test "an instance's sealed types are abstract, and its own" =
  check
    (elt
     ^ {|
module F (O : S) = struct
  module M : sig
    type u
    val make : O.t -> u
  end = struct
    type u = O.t
    let make x = x
  end
end
module FA = F (A)
module FB = F (B)
let to_int (x : FA.M.u) : int = x
let cross (x : FA.M.u) : FB.M.u = x
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon "F(A).M.u" ())
       (Base_types_not_equal int "F(A).M.u")))
     @ t.stag:20:32-33)
    ((Unification_error
      (Type_mismatch (TCon "F(B).M.u" ()) (TCon "F(A).M.u" ())
       (Base_types_not_equal "F(B).M.u" "F(A).M.u")))
     @ t.stag:21:34-35)
    |}]
;;

let%expect_test "a seal in a functor's body constrained by the parameter" =
  run
    (elt
     ^ {|
module type T = sig
  type u
  val y : u
end
module F (O : S) = struct
  module M : T with type u = O.t = struct
    type u = O.t
    let y = O.x
  end
end
module FA = F (A)
let v : int = FA.M.y
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module A : sig
      type t = int
      val x : int
    end
    module B : sig
      type t = int
      val x : int
    end
    module type T = sig
      type u
      val y : u
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module M : sig
        type u = O.t
        val y : O.t
      end
    end
    module FA = F(A)
    val v : int
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    (B.x 2)
    ("F(A).M.y" 1)
    (v 1)
    |}]
;;

let%expect_test "an instance sees an argument a seal around its application \
                 hides"
  =
  run
    (elt
     ^ {|
module H (O : S) = struct type t = O.t let x = O.x end
module N : sig end = struct
  module J = H (struct type t = int let x = 3 end)
  let y = J.x
end
module N2 : sig val y : int end = struct
  module K = struct type t = int let x = 4 end
  module J = H (K)
  let y = J.x
end
module N3 : sig
  module K : sig type t val x : t end
  module J : sig type t val x : t end
end = struct
  module K = struct type t = int let x = 5 end
  module J = H (K)
end
let z : N3.J.t = N3.J.x
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module A : sig
      type t = int
      val x : int
    end
    module B : sig
      type t = int
      val x : int
    end
    module H (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t
      val x : O.t
    end
    module N : sig end
    module N2 : sig
      val y : int
    end
    module N3 : sig
      module K : sig
        type t
        val x : t
      end
      module J : sig
        type t
        val x : t
      end
    end
    val z : N3.J.t
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    (B.x 2)
    (N.J#1.x 3)
    ("H(N.J#1).x" 3)
    (N.y 3)
    (N2.K.x 4)
    ("H(N2.K).x" 4)
    (N2.y 4)
    (N3.K.x 5)
    ("H(N3.K).x" 5)
    (z 5)
    |}]
;;

let%expect_test "each application checks its argument, though the instance was \
                 made where a weaker signature was seen"
  =
  run
    {|
module type S_small = sig type t end
module type S_big = sig type t val compare : t -> t -> int end
module A = struct type t = int end
module M : sig module F (X : S_big) : sig type u end end = struct
  module F (X : S_small) = struct type u = X.t end
  module Internal = F (A)
end
module Bad = M.F (A)
let f (x : M.F(A).u) = x
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ M.F) (param X)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:9:13-16)
    ((Functor_argument_mismatch (functor_ M.F) (param X)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:10:11-19)
    |}]
;;

let%expect_test "re-sealing a view of a functor checks the view's result" =
  check
    {|
module Impl = struct module F (O : sig type t end) = struct let x = 42 end end
module V1 : sig module F (O : sig type t end) : sig val x : int end end = Impl
module V2 : sig module F (O : sig type t end) : sig val x : string end end = V1
module A = struct type t = int end
module M = V2.F (A)
let main = M.x
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error
       (Signature_value_mismatch (name x) (got int) (expected string)
        (defined_at t.stag:3:52-63))))
     @ t.stag:4:16-70)
    |}]
;;

let%expect_test "a seal's functor's parameter must accept the constrained one" =
  check
    {|
module type S_weak = sig val f : 'a @ 'm -> 'a @ global with 'a : pointer_free end
module type S_strong = sig val f : 'a @ 'm -> 'a @ global end
module Impl : sig
  module F (X : S_weak) : sig val g : ptr[int] @ local -> ptr[int] @ global end
end = struct
  module F (X : S_strong) = struct let g (p @ local) = X.f p end
end
|};
  [%expect
    {|
    ((Functor_signature_param_mismatch (name F) (param X) (impl_param X)
      (error
       (Signature_value_mismatch (name f)
        (got "'a @ _ -> 'a with 'a : pointer_free") (expected "'a @ 'm0 -> 'a")
        (defined_at t.stag:2:25-78))))
     @ t.stag:5:2-79)
    |}]
;;

let%expect_test "a functor's result signature doesn't see through a seal" =
  check
    {|
module Secret : sig type t  val x : t  val id : int -> int end = struct
  type t = int  let x = 42  let id a = a
end
module F (O : sig type t end) : sig
  module S : sig val x : int  val id : string -> string end
end = struct
  module S = Secret
end
module A = struct type t = int end
module M = F (A)
let leak_int : int = M.S.x
let leak_str : string = M.S.id "hi"
|};
  [%expect
    {|
    ((Signature_value_mismatch (name x) (got Secret.t) (expected int)
      (defined_at t.stag:2:28-37))
     @ t.stag:6:17-28)
    ((Signature_value_mismatch (name id) (got "int -> int")
      (expected "string -> string") (defined_at t.stag:2:39-58))
     @ t.stag:6:30-55)
    |}];
  check
    {|
module F (O : sig type t end) : sig
  module S : sig val x : int  val id : string -> string end
end = struct
  module S : sig type t  val x : t  val id : int -> int end = struct
    type t = int  let x = 42  let id a = a
  end
end
module A = struct type t = int end
module M = F (A)
let leak_int : int = M.S.x
let leak_str : string = M.S.id "hi"
|};
  [%expect
    {|
    ((Signature_value_mismatch (name x) (got F.S.t) (expected int)
      (defined_at t.stag:5:25-34))
     @ t.stag:3:17-28)
    ((Signature_value_mismatch (name id) (got "int -> int")
      (expected "string -> string") (defined_at t.stag:5:36-55))
     @ t.stag:3:30-55)
    |}]
;;

let%expect_test "a mode-polymorphic functor matches its own signature" =
  check
    {|
module type S = sig val f : 'a @ 'm -> 'a @ 'm end
module Impl : sig module F (X : S) : sig val g : int -> int end end = struct
  module F (X : S) = struct let g x = X.f x end
end
module Use (Y : S) = struct
  module G = Impl.F (Y)
  let r = G.g 41
end
|};
  [%expect
    {|
    module type S = sig
      val f : 'a -> 'a
    end
    module Impl : sig
      module F (X : sig
        val f : 'a -> 'a
      end) : sig
        val g : int -> int
      end
    end
    module Use (Y : sig
      val f : 'a -> 'a
    end) : sig
      module G = Impl.F(Y)
      val r : int
    end
    |}]
;;

let%expect_test "a functor's result signature sees a sealed module's abstract \
                 types"
  =
  check
    {|
module Secret : sig type t val x : t end = struct type t = int let x = 1 end
module F (O : sig type t end) : sig module S : sig type t = int val x : t end end = struct module S = Secret end
module G (O : sig type t end) : sig module S : sig type t = int val x : t end end = struct
  module S : sig type t val x : t end = struct type t = int let x = 1 end
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:2:20-26)) @
     t.stag:3:51-63)
    ((Signature_type_mismatch (name t) (defined_at t.stag:5:17-23)) @
     t.stag:4:51-63)
    |}]
;;

let%expect_test "re-sealing a view of a functor sees its abstract types" =
  check
    {|
module Impl = struct module F (O : sig type t end) = struct type u = int let x = 42 end end
module V1 : sig module F (O : sig type t end) : sig type u val x : u end end = Impl
module V2 : sig module F (O : sig type t end) : sig type u = int val x : u end end = V1
module V3 : sig module F (O : sig type t end) : sig val x : int end end = V1
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:3:52-58))))
     @ t.stag:4:16-78)
    ((Functor_signature_result_mismatch (name F)
      (error
       (Signature_value_mismatch (name x) (got "V1.F(O).u") (expected int)
        (defined_at t.stag:3:59-68))))
     @ t.stag:5:16-67)
    |}]
;;

let%expect_test "matching through a seal keeps its modality" =
  check
    {|
module type S = sig val p : ptr[int] @@ read_only end
module Impl = struct module F (O : sig type t end) = struct let p = Ptr.make 1 end end
module V1 : sig module F (O : sig type t end) : S end = Impl
module V2 : sig module F (O : sig type t end) : sig val p : ptr[int] end end = V1
module F (O : sig type t end) : sig module S : sig val p : ptr[int] end end = struct
  module S : S = struct let p = Ptr.make 1 end
end
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m89) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives V1.F(O).p mode read_only" t.stag:2:40-49)
         ("V1.F(O).p is given the signature's mode" t.stag:5:52-68)))
       (upper_because
        (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
          t.stag:5:60-68)))))
     @ t.stag:5:52-68)
    ((Mode_error
      ("Mode mismatch" (var m94) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives F.S.p mode read_only" t.stag:2:40-49)
         ("F.S.p is used" t.stag:6:51-67)))
       (upper_because
        (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
          t.stag:6:59-67)))))
     @ t.stag:6:59-67)
    |}]
;;

let%expect_test "a functor's parameter is matched with its signature's \
                 modalities"
  =
  check
    {|
module Impl : sig module F (X : sig val p : ptr[int] @@ read_only end) : sig end end = struct
  module F (X : sig val p : ptr[int] end) = struct let w _ = X.p.* <- 1 end
end
module Ok_ : sig module F (X : sig val p : ptr[int] end) : sig end end = struct
  module F (X : sig val p : ptr[int] @@ read_only end) = struct let r _ = X.p.* end
end
module Mut : sig module F (X : sig val mut c : int end) : sig end end = struct
  module F (X : sig val c : int end) = struct let r _ = X.c end
end
module Mut2 : sig module F (X : sig val c : int end) : sig end end = struct
  module F (X : sig val mut c : int end) = struct let r _ = X.c <- 1 end
end
|};
  [%expect
    {|
    ((Functor_signature_param_mismatch (name F) (param X) (impl_param X)
      (error
       (Mode_error
        ("Mode mismatch" (var m108) (axis access) (lower Read_only)
         (upper Writable)
         (lower_because
          (("the signature gives X.p mode read_only" t.stag:2:56-65)
           ("X.p is given the signature's mode" t.stag:3:20-36)))
         (upper_because
          (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
            t.stag:3:28-36)))))))
     @ t.stag:2:18-80)
    ((Functor_signature_param_mismatch (name F) (param X) (impl_param X)
      (error (Signature_not_mutable (name c) (defined_at t.stag:11:36-47))))
     @ t.stag:11:18-62)
    |}]
;;

let%expect_test "passing a submodule of a sealed module doesn't leak enclosing \
                 seals"
  =
  check
    {|
module Secret : sig
  type t
  val x : t
  val f : int -> int
  val p : ptr[int] @@ read_only
  module Pub : sig end
end = struct
  type t = int
  let x = 42
  let f a = a
  let p = Ptr.make 1
  module Pub = struct end
end
module F (X : sig end) = struct
  let y = Secret.x
  let g = Secret.f
  let p2 = Secret.p
end
module M = F (Secret.Pub)
let leaked_int : int = M.y
let leaked_poly : string = M.g "hi"
let main _ = M.p2.* <- 99
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon Secret.t ())
       (Base_types_not_equal int Secret.t)))
     @ t.stag:21:23-26)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:22:27-35)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:22:31-35)
    ((Mode_error
      ("Mode mismatch" (var m124) (axis access) (lower Read_only)
       (upper Writable)
       (lower_because
        (("the signature gives Secret.p mode read_only" t.stag:6:22-31)
         ("Secret.p is used" t.stag:18:11-19)
         ("F(Secret.Pub).p2 is used" t.stag:23:13-17)
         ("it is read from a pointer's cell, which may hold it" t.stag:23:13-19)
         ("it is dereferenced" t.stag:23:13-19)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:23:13-19)))))
     @ t.stag:23:13-19)
    |}];
  (* Stronger attack 1: accessing Secret.Pub's own sealed members from outside
     Secret. *)
  check
    {|
module Secret : sig
  module Pub : sig
    type t
    val x : t
    val id : int -> int
    val p : ptr[int] @@ read_only
  end
end = struct
  module Pub = struct
    type t = int
    let x = 42
    let id a = a
    let p = Ptr.make 1
  end
end
module F (X : sig end) = struct
  let y = Secret.Pub.x
  let g = Secret.Pub.id
  let p2 = Secret.Pub.p
end
module M = F (Secret.Pub)
let leaked_int : int = M.y
let leaked_poly : string = M.g "hi"
let main _ = M.p2.* <- 99
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon Secret.Pub.t ())
       (Base_types_not_equal int Secret.Pub.t)))
     @ t.stag:23:23-26)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:24:27-35)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:24:31-35)
    ((Mode_error
      ("Mode mismatch" (var m124) (axis access) (lower Read_only)
       (upper Writable)
       (lower_because
        (("the signature gives Secret.Pub.p mode read_only" t.stag:7:24-33)
         ("Secret.Pub.p is used" t.stag:20:11-23)
         ("F(Secret.Pub).p2 is used" t.stag:25:13-17)
         ("it is read from a pointer's cell, which may hold it" t.stag:25:13-19)
         ("it is dereferenced" t.stag:25:13-19)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:25:13-19)))))
     @ t.stag:25:13-19)
    |}];
  (* Stronger attack 2: applying F(K) inside N3 must not unseal a direct N3.K
     access. *)
  check
    {|
module N3 : sig
  module K : sig val id : int -> int end
end = struct
  module K = struct let id a = a end
  module Inside = F (K)
end
module F (X : sig val id : int -> int end) = struct
  let g = N3.K.id
end
module Out = F (N3.K)
let leaked : string = Out.g "hi"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:12:22-32)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:12:28-32)
    |}]
;;

let%expect_test "functor applications in signatures check their arguments" =
  check
    {|
module type S = sig type t  val x : t end
module F (O : S) = struct type u = O.t  let v = O.x end
module Bad = struct type t = int end
module type T = sig val z : F(Bad).u end
module M : T = struct let z = 1 end
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:5:28-36)
    |}];
  check
    {|
module type S = sig type t  val x : t end
module F (O : S) = struct type u = O.t end
module Bad = struct type t = int end
module type T = sig val z : F(Bad).u end
module M : T = struct let z = 1 end
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:5:28-36)
    |}];
  (* Also when the argument is a sibling module of the signature. *)
  check
    {|
module type S = sig type t  val x : t end
module F (O : S) = struct type u = O.t end
module type T = sig
  module X : sig type t end
  val z : F(X).u
end
module M : T = struct
  module X = struct type t = int end
  let z = 1
end
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:6:10-16)
    |}]
;;

let%expect_test "functor application in a signature preserves described-view \
                 seals"
  =
  run
    {|
module Real = struct type t = int  let x = 1 end
module Holder : sig module Sub : sig type t  val x : t end end = struct
  module Sub = Real
end
module F (O : sig type t  val x : t end) = struct type u = O.t  let y = O.x end
module type T = sig val f : F(Holder.Sub).u -> int end
module Good : T = struct let f (x : Holder.Sub.t) : int = 0 end
let res = Good.f Holder.Sub.x
|};
  [%expect
    {|
    module Real : sig
      type t = int
      val x : int
    end
    module Holder : sig
      module Sub : sig
        type t
        val x : t
      end
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      type u = O.t
      val y : O.t
    end
    module type T = sig
      val f : F(Holder.Sub).u -> int
    end
    module Good : sig
      val f : Holder.Sub.t -> int
    end
    val res : int
    -- evaluated at compile time
    -- evaluated
    (Real.x 1)
    (Good.f <fun>)
    (res 0)
    |}]
;;

let%expect_test "sharing a re-sealed functor" =
  run
    {|
module Impl = struct
  module F (O : sig type t end) = struct type u = int  let x = 1 end
end
module V1 : sig
  module F (O : sig type t end) : sig type u  val x : u end
end = Impl
module V2 : sig
  module F (O : sig type t end) : sig type u = V1.F(O).u  val x : u end
end = V1
module A = struct type t = int end
module M1 = V1.F (A)
module M2 = V2.F (A)
let same (x : M1.u) : M2.u = x
let v = same M1.x
|};
  [%expect
    {|
    module Impl : sig
      module F (O : sig
        type t
      end) : sig
        type u = int
        val x : int
      end
    end
    module V1 : sig
      module F (O : sig
        type t
      end) : sig
        type u
        val x : u
      end
    end
    module V2 : sig
      module F (O : sig
        type t
      end) : sig
        type u = V1.F(O).u
        val x : V1.F(O).u
      end
    end
    module A : sig
      type t = int
    end
    module M1 = V1.F(A)
    module M2 = V2.F(A)
    val same : M1.u -> M1.u
    val v : M1.u
    -- evaluated at compile time
    -- evaluated
    ("Impl.F(A).x" 1)
    (same <fun>)
    (v 1)
    |}];
  run
    {|
module V1 : sig
  module F (O : sig type t end) : sig type u  val x : u end
end = struct
  module F (O : sig type t end) = struct type u = int  let x = 1 end
end
module V2 : sig
  module F (O : sig type t end) : sig type u = V1.F(O).u  val x : u end
end = V1
module A = struct type t = int end
module M1 = V1.F (A)
module M2 = V2.F (A)
let same (x : M2.u) : M1.u = x
let v = same M2.x
|};
  [%expect
    {|
    module V1 : sig
      module F (O : sig
        type t
      end) : sig
        type u
        val x : u
      end
    end
    module V2 : sig
      module F (O : sig
        type t
      end) : sig
        type u = V1.F(O).u
        val x : V1.F(O).u
      end
    end
    module A : sig
      type t = int
    end
    module M1 = V1.F(A)
    module M2 = V2.F(A)
    val same : M1.u -> M1.u
    val v : M1.u
    -- evaluated at compile time
    -- evaluated
    ("V1.F(A).x" 1)
    (same <fun>)
    (v 1)
    |}]
;;

let%expect_test "structural module type equivalence for functors and modalities"
  =
  check
    {|
module type F_sig = functor (O : sig type t end) -> sig type u = O.t end
module M : sig module type T = F_sig end = struct
  module type T = functor (X : sig type t end) -> sig type u = X.t end
end
module V : sig module type T = F_sig end = M
|};
  [%expect
    {|
    module type F_sig = functor (O : sig
      type t
    end) -> sig
      type u = O.t
    end
    module M : sig
      module type T = functor (O : sig
        type t
      end) -> sig
        type u = O.t
      end
    end
    module V : sig
      module type T = functor (O : sig
        type t
      end) -> sig
        type u = O.t
      end
    end
    |}];
  (* Multi-parameter alpha-renaming, modality order normalization, and poly val
     alpha-renaming. *)
  check
    {|
module type S1 = sig
  val id : 'a -> 'a
  val p : ptr[int] @@ global nonportable
end
module type S2 = sig
  val id : 'b -> 'b
  val p : ptr[int] @@ nonportable global
end
module M : sig module type T = S1 end = struct
  module type T = S2
end
module type Pair_sig =
  functor (A : sig type t end) -> functor (B : sig type t end) ->
    sig type u = A.t * B.t end
module P : sig module type T = Pair_sig end = struct
  module type T =
    functor (X : sig type t end) -> functor (Y : sig type t end) ->
      sig type u = X.t * Y.t end
end
|};
  [%expect
    {|
    module type S1 = sig
      val id : 'a -> 'a
      val p : ptr[int]
    end
    module type S2 = sig
      val id : 'a -> 'a
      val p : ptr[int]
    end
    module M : sig
      module type T = sig
        val id : 'a -> 'a
        val p : ptr[int]
      end
    end
    module type Pair_sig = functor (A : sig
      type t
    end) (B : sig
      type t
    end) -> sig
      type u = A.t * B.t
    end
    module P : sig
      module type T = functor (A : sig
        type t
      end) (B : sig
        type t
      end) -> sig
        type u = A.t * B.t
      end
    end
    |}];
  (* Negative cases: wrong param, wrong result, swapped two-param references. *)
  check
    {|
module type F_sig = functor (O : sig type t end) -> sig type u = O.t end
module Bad_res : sig module type T = F_sig end = struct
  module type T = functor (X : sig type t end) -> sig type u = int end
end
module Bad_param : sig module type T = F_sig end = struct
  module type T = functor (X : sig type t  val x : t end) -> sig type u = X.t end
end
module type Pair_sig =
  functor (A : sig type t end) -> functor (B : sig type t end) ->
    sig type u = A.t * B.t end
module Bad_swap : sig module type T = Pair_sig end = struct
  module type T =
    functor (X : sig type t end) -> functor (Y : sig type t end) ->
      sig type u = Y.t * X.t end
end
|};
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:4:2-70)) @
     t.stag:3:21-42)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:7:2-81)) @
     t.stag:6:23-44)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:13:2-15:32)) @
     t.stag:12:22-46)
    |}]
;;

let%expect_test "with module checks manifest types of the constrained module" =
  check
    {|
module type S = sig module M : sig type t = int end end
module IntMod = struct type t = int end
module StrMod = struct type t = string end
module Abs : sig type t end = struct type t = int end
module Empty = struct end

module Good : S with module M = IntMod = struct module M = IntMod end
module Bad_alias : S with module M = StrMod = struct module M = IntMod end
module type Bad_sig = S with module M = StrMod
module type Bad_abs = S with module M = Abs
module type Bad_empty = S with module M = Empty
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:4:23-38)) @
     t.stag:9:19-43)
    ((Signature_type_mismatch (name t) (defined_at t.stag:4:23-38)) @
     t.stag:10:22-46)
    ((Signature_type_mismatch (name t) (defined_at t.stag:5:17-23)) @
     t.stag:11:22-43)
    ((Unbound_type Empty.t) @ t.stag:12:42-47)
    |}]
;;

let%expect_test "pending seals and views drain applications to cached instances"
  =
  check
    {|
module type Weak = sig type t end
module type Strong = sig type t  val x : t end
module A = struct type t = int end
module Impl = struct
  module F (O : Weak) = struct type u = O.t end
end
(* Populate cache for Impl.F(A) first. *)
module Cached = Impl.F (A)
(* A view re-seals F with a stronger parameter signature, then a seal uses V.F(A). *)
module V : sig
  module F (O : Strong) : sig type u = O.t end
end = Impl
module type T = sig val z : V.F(A).u end
module Use : T = struct let z = 1 end
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ V.F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:14:28-36)
    |}]
;;

let%expect_test "cached functor instance does not leak seal in either \
                 declaration order"
  =
  (* Order 1: Secret applies F(Pub) inside its seal before M = F(Secret.Pub)
     outside. Inside Secret, Inner sees Pub.t as ptr[int]; outside Secret, M
     sees Secret.Pub.t as abstract, while nominal types of F(Secret.Pub) remain
     shared. *)
  run
    {|
module F (X : sig type t  val x : t end) = struct
  type box = Box of X.t
  type wrap = { v : X.t }
  let y = X.x
  let b = Box X.x
  let r = { v = X.x }
end
module Secret : sig
  module Pub : sig
    type t
    val x : t
    val get : unit -> int
  end
  val escaped : F(Pub).box
  val inner_val : int
end = struct
  let cell = Ptr.make 7
  module Pub = struct
    type t = ptr[int]
    let x = cell
    let get _ = cell.*
  end
  module Inner = F (Pub)
  let ok_val : int = Inner.y.*
  let ok_rec : int = Inner.r.v.*
  let ok_var : int = match Inner.b with Inner.Box p -> p.*
  let escaped = Inner.b
  let inner_val = Int.add ok_val (Int.add ok_rec ok_var)
end
module M = F (Secret.Pub)
let ok_shared : M.box = Secret.escaped
let main = (Secret.inner_val, Secret.Pub.get ())
|};
  [%expect
    {|
    module F (X : sig
      type t
      val x : t
    end) : sig
      type box = Box of X.t
      type wrap = { v : X.t }
      val y : X.t
      val b : box
      val r : wrap
    end
    module Secret : sig
      module Pub : sig
        type t
        val x : t
        val get : unit -> int
      end
      val escaped : M.box
      val inner_val : int
    end
    module M = F(Secret.Pub)
    val ok_shared : M.box
    val main : int * int
    -- evaluated at compile time
    -- evaluated
    (Secret.cell (Ptr 7))
    (Secret.Pub.x (Ptr 7))
    (Secret.Pub.get <fun>)
    ("F(Secret.Pub).y" (Ptr 7))
    ("F(Secret.Pub).b" ("F(Secret.Pub).Box" (Ptr 7)))
    ("F(Secret.Pub).r" ("F(Secret.Pub).wrap" (v (Ptr 7))))
    (Secret.ok_val 7)
    (Secret.ok_rec 7)
    (Secret.ok_var 7)
    (Secret.escaped ("F(Secret.Pub).Box" (Ptr 7)))
    (Secret.inner_val 21)
    (ok_shared ("F(Secret.Pub).Box" (Ptr 7)))
    (main (Tuple 21 7))
    |}];
  check
    {|
module F (X : sig type t  val x : t end) = struct
  type box = Box of X.t
  type wrap = { v : X.t }
  let y = X.x
  let b = Box X.x
  let r = { v = X.x }
end
module Secret : sig
  module Pub : sig
    type t
    val x : t
    val get : unit -> int
  end
end = struct
  let cell = Ptr.make 0
  module Pub = struct
    type t = ptr[int]
    let x = cell
    let get _ = cell.*
  end
  module Inner = F (Pub)
  let ok : int = Inner.y.*
end
module M = F (Secret.Pub)
let bad_val : ptr[int] = M.y
let bad_mut _ = M.y.* <- 999
let bad_rec _ = M.r.v.*
let bad_var _ = match M.b with M.Box p -> p.*
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch
       (TCon ptr
        ((ATy (TCon int ())) (AMode ((stage Nonportable) (provenance Gc)))))
       (TCon Secret.Pub.t ()) (Base_types_not_equal ptr Secret.Pub.t)))
     @ t.stag:26:25-28)
    ((Unification_error
      (Type_mismatch (TCon Secret.Pub.t ())
       (TCon ptr ((ATy (TVar (Unbound 63 1))) (AMode (Var 127))))
       (Base_types_not_equal Secret.Pub.t ptr)))
     @ t.stag:27:16-21)
    ((Unification_error
      (Type_mismatch (TCon Secret.Pub.t ())
       (TCon ptr ((ATy (TVar (Unbound 68 1))) (AMode (Var 137))))
       (Base_types_not_equal Secret.Pub.t ptr)))
     @ t.stag:28:16-23)
    ((Unification_error
      (Type_mismatch (TCon Secret.Pub.t ())
       (TCon ptr ((ATy (TVar (Unbound 76 1))) (AMode (Var 148))))
       (Base_types_not_equal Secret.Pub.t ptr)))
     @ t.stag:29:42-45)
    |}];
  (* Order 2: M = F(Secret.Pub) appears BEFORE Secret. Inside Secret, Inner.y
     still sees Pub.t as ptr[int], while outside Secret, M.y remains abstract. *)
  run
    {|
module F (X : sig type t  val x : t end) = struct
  let y = X.x
end
module M = F (Secret.Pub)
module Secret : sig
  module Pub : sig
    type t
    val x : t
    val get : unit -> int
  end
  val inner_val : int
end = struct
  let cell = Ptr.make 42
  module Pub = struct
    type t = ptr[int]
    let x = cell
    let get _ = cell.*
  end
  module Inner = F (Pub)
  let inner_val : int = Inner.y.*
end
let ok_outer : Secret.Pub.t = M.y
let main = (Secret.inner_val, Secret.Pub.get ())
|};
  [%expect
    {|
    module F (X : sig
      type t
      val x : t
    end) : sig
      val y : X.t
    end
    module M = F(Secret.Pub)
    module Secret : sig
      module Pub : sig
        type t
        val x : t
        val get : unit -> int
      end
      val inner_val : int
    end
    val ok_outer : Secret.Pub.t
    val main : int * int
    -- evaluated at compile time
    -- evaluated
    (Secret.cell (Ptr 42))
    (Secret.Pub.x (Ptr 42))
    ("F(Secret.Pub).y" (Ptr 42))
    (Secret.Pub.get <fun>)
    (Secret.inner_val 42)
    (ok_outer (Ptr 42))
    (main (Tuple 42 42))
    |}];
  check
    {|
module F (X : sig type t  val x : t end) = struct
  let y = X.x
end
module M = F (Secret.Pub)
module Secret : sig
  module Pub : sig
    type t
    val x : t
  end
end = struct
  let cell = Ptr.make 0
  module Pub = struct
    type t = ptr[int]
    let x = cell
  end
  module Inner = F (Pub)
  let ok : int = Inner.y.*
end
let bad : ptr[int] = M.y
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch
       (TCon ptr
        ((ATy (TCon int ())) (AMode ((stage Nonportable) (provenance Gc)))))
       (TCon Secret.Pub.t ()) (Base_types_not_equal ptr Secret.Pub.t)))
     @ t.stag:20:21-24)
    |}]
;;

let%expect_test "duplicate functor parameter names and result submodule \
                 collisions are rejected cleanly"
  =
  (* Repro A: non-injective renaming with duplicate parameter names. *)
  check
    {|
module type T = sig type t end
module Bad : sig
  module type F = functor (X : T) (X : T) -> sig val f : X.t -> int end
end = struct
  module type F = functor (Y : T) (X : T) -> sig val f : Y.t -> int end
end
|};
  [%expect {| ((Duplicate_signature_item (Module X)) @ t.stag:4:35-36) |}];
  (* Repro B1: sealing a functor with duplicate parameter names does not ICE. *)
  check
    {|
module type T = sig type t end
module Bad_dup : sig
  module F : functor (X : T) (X : T) -> sig val f : X.t -> int end
end = struct
  module F (X : T) (Y : T) = struct let f _ = 0 end
end
|};
  [%expect {| ((Duplicate_signature_item (Module X)) @ t.stag:4:30-31) |}];
  (* Repro B2: functor parameter colliding with result submodule does not ICE. *)
  check
    {|
module type T = sig type t end
module Bad_collide : sig
  module F : functor (X : T) -> sig
    module X : sig type t end
    val f : X.t -> int
  end
end = struct
  module F (X : T) = struct
    let f _ = 0
  end
end
|};
  [%expect {| ((Duplicate_signature_item (Module X)) @ t.stag:5:4-29) |}];
  (* Functor parameter signature declaring a functor with duplicate params does
     not ICE. *)
  check
    {|
module type T = sig type t end
module G (P : sig
  module F : functor (A : T) (A : T) -> sig type t end
end) = struct
  type u = int
end
|};
  [%expect {| ((Duplicate_signature_item (Module A)) @ t.stag:4:30-31) |}]
;;

let%expect_test "with module checks manifest types against functor parameters \
                 and signature-only modules"
  =
  check
    {|
module type S_int = sig module M : sig type t = int end end
module type Bad_param =
  functor (X : sig type t = string end) -> S_int with module M = X
module type Bad_abs_param =
  functor (X : sig type t end) -> S_int with module M = X
module type Bad_sig_mod = sig
  module A : sig type t = string end
  module B : S_int with module M = A
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:4:19-34)) @
     t.stag:4:43-66)
    ((Signature_type_mismatch (name t) (defined_at t.stag:6:19-25)) @
     t.stag:6:34-57)
    ((Signature_type_mismatch (name t) (defined_at t.stag:8:17-32)) @
     t.stag:9:13-36)
    |}];
  check
    {|
module type S_int = sig module M : sig type t = int end end
module type Good_param =
  functor (X : sig type t = int end) -> S_int with module M = X
module type Good_abs_self =
  functor (X : sig type t end) ->
    sig module M : sig type t = X.t end end with module M = X
|};
  [%expect
    {|
    module type S_int = sig
      module M : sig
        type t = int
      end
    end
    module type Good_param = functor (X : sig
      type t = int
    end) -> sig
      module M : sig
        type t = int
      end
    end
    module type Good_abs_self = functor (X : sig
      type t
    end) -> sig
      module M : sig
        type t = X.t
      end
    end
    |}]
;;

let%expect_test "open_type_for_viewpoint respects inner seal manifest" =
  check
    {|
module F (X : sig type b  val x : b end) = struct
  let y = X.x
end
module Outer : sig
  val ok_outer : int
end = struct
  module Secret : sig
    module Pub : sig
      type a
      type b = a
      val x : b
      val get : unit -> int
    end
  end = struct
    let cell = Ptr.make 0
    module Pub = struct
      type a = ptr[int]
      type b = ptr[int]
      let x = cell
      let get _ = cell.*
    end
  end
  module M = F (Secret.Pub)
  let ok : Secret.Pub.a = M.y
  let bad _ = M.y.* <- 999
  let ok_outer = Secret.Pub.get ()
end
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon Outer.Secret.Pub.a ())
       (TCon ptr ((ATy (TVar (Unbound 57 1))) (AMode (Var 106))))
       (Base_types_not_equal Outer.Secret.Pub.a ptr)))
     @ t.stag:26:14-19)
    |}]
;;

let%expect_test "open_type_for_viewpoint preserves Fixed mode arguments" =
  check
    {|
module F (X : sig
  type cell['a, 'p : mode]
  val x : cell[int, external]
end) = struct
  let y = X.x
end
module Secret : sig
  module Pub : sig
    type cell['a, 'p : mode]
    val x : cell[int, external]
  end
end = struct
  module Pub = struct
    type cell['a, 'p : mode] = ptr['a @@ 'p]
    let x : ptr[int @@ external] = Ptr.make 0
  end
  module Inner = F (Pub)
  let ok : ptr[int @@ external] = Inner.y
  let bad : ptr[int @@ gc] = Inner.y
end
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch
       (TCon ptr
        ((ATy (TCon int ())) (AMode ((stage Nonportable) (provenance Gc)))))
       (TCon ptr
        ((ATy (TCon int ())) (AMode ((stage Nonportable) (provenance External)))))
       (Modes
        ("Modes unequal" (axis provenance) (first Gc) (second External)
         (because "the types are unified")))))
     @ t.stag:20:29-36)
    |}]
;;

let%expect_test "open_type_for_viewpoint ties knot on cyclic alias types" =
  check
    {|
module F (X : sig type t  val x : t end) = struct
  type r = X.t * ptr[r]
  let mk (f : unit -> r) : r = (X.x, Ptr.make (f ()))
  let v : r =
    let go _ : r = mk go in
    go ()
end
module Secret : sig
  module Pub : sig
    type t
    val x : t
  end
  val sum : int
end = struct
  let cell = Ptr.make 5
  module Pub = struct
    type t = ptr[int]
    let x = cell
  end
  module Inner = F (Pub)
  let sum =
    match Inner.v with
    | (p1, n1) ->
      (match n1.* with
       | (p2, n2) ->
         (match n2.* with
          | (p3, n3) ->
            (match n3.* with
             | (p4, _) -> Int.add p1.* (Int.add p2.* (Int.add p3.* p4.*)))))
end
|};
  [%expect
    {|
    module F (X : sig
      type t
      val x : t
    end) : sig
      type r = X.t * ptr[r]
      val mk : (unit -> X.t * ptr[(X.t * ptr['a] as 'a)]) -> X.t * ptr[(X.t * ptr['b] as 'b)]
      val v : X.t * ptr[(X.t * ptr['a] as 'a)]
    end
    module Secret : sig
      module Pub : sig
        type t
        val x : t
      end
      val sum : int
    end
    |}]
;;

let%expect_test "with module reports missing submodules, missing abstract \
                 types, and wrong-arity abstract types on functor parameters \
                 and signature-only modules"
  =
  check
    {|
module type S_sub = sig
  module M : sig
    module Sub : sig
      type t = int
    end
  end
end
module type S_abs = sig
  module M : sig
    type t
  end
end
module type Bad_missing_sub =
  functor (X : sig end) -> S_sub with module M = X
module type Bad_missing_abs =
  functor (X : sig end) -> S_abs with module M = X
module type Bad_arity_abs =
  functor (X : sig type t['a] end) -> S_abs with module M = X
module type Bad_sig_missing_sub = sig
  module A : sig end
  module B : S_sub with module M = A
end
module type Bad_sig_missing_abs = sig
  module A : sig end
  module B : S_abs with module M = A
end
module type Bad_sig_arity_abs = sig
  module A : sig type t['a] end
  module B : S_abs with module M = A
end
|};
  [%expect
    {|
    ((Signature_missing (kind module) (name Sub)) @ t.stag:15:27-50)
    ((Signature_missing (kind type) (name t)) @ t.stag:17:27-50)
    ((Signature_type_mismatch (name t) (defined_at t.stag:19:19-29)) @
     t.stag:19:38-61)
    ((Signature_missing (kind module) (name Sub)) @ t.stag:22:13-36)
    ((Signature_missing (kind type) (name t)) @ t.stag:26:13-36)
    ((Signature_type_mismatch (name t) (defined_at t.stag:29:17-27)) @
     t.stag:30:13-36)
    |}]
;;

let%expect_test "functor inline result seal does not treat parameters as \
                 result submodules"
  =
  check
    {|
module type T = sig type t end
module F (X : T) : sig module X : T end = struct end
module G (X : T) : sig module X = X end = struct end
|};
  [%expect
    {|
    ((Signature_missing (kind module) (name X)) @ t.stag:3:30-31)
    ((Module_alias_cycle G.X) @ t.stag:4:34-35)
    |}]
;;

let%expect_test "with module on inline functor result seals and dependent \
                 parameters reports missing types, missing submodules, and \
                 arity mismatches"
  =
  check
    {|
module type T_both = sig
  module M : sig
    type t
    module Sub : sig
      type u
    end
  end
end
module type T_arity = sig
  module M : sig
    type t['a]
  end
end
module F_missing (X : sig end) : T_both with module M = X = struct
  module M = X
end
module F_arity (X : sig type t end) : T_arity with module M = X = struct
  module M = X
end
module F_dep (X : sig end) (Y : T_both with module M = X) = struct end
|};
  [%expect
    {|
    ((Signature_missing (kind type) (name t)) @ t.stag:15:33-57)
    ((Signature_missing (kind module) (name Sub)) @ t.stag:15:33-57)
    ((Signature_type_mismatch (name t) (defined_at t.stag:18:24-30)) @
     t.stag:18:38-63)
    ((Signature_missing (kind type) (name t)) @ t.stag:21:32-56)
    ((Signature_missing (kind module) (name Sub)) @ t.stag:21:32-56)
    |}]
;;

let%expect_test "with module on declared target with submodule alias to \
                 concrete module"
  =
  check
    {|
module Real = struct
  type t = int
  let x = 1
end
module type S = sig
  module Sub = Real
end
module type T = sig
  module M : sig
    module Sub : sig
      type t
    end
  end
end
module type U = functor (X : S) -> T with module M = X
module F (X : S) : T with module M = X = struct
  module M = X
end
module A = struct
  module Sub = Real
end
module R = F (A)
let x : R.M.Sub.t = 1
module B : S = struct
  module Sub = Real
end
module R2 = F (B)
let y : R2.M.Sub.t = 1
|};
  [%expect
    {|
    module Real : sig
      type t = int
      val x : int
    end
    module type S = sig
      module Sub = Real
    end
    module type T = sig
      module M : sig
        module Sub : sig
          type t
        end
      end
    end
    module type U = functor (X : sig
      module Sub = Real
    end) -> sig
      module M : sig
        module Sub : sig
          type t = Real.t
        end
      end
    end
    module F (X : sig
      module Sub = Real
    end) : sig
      module M : sig
        module Sub : sig
          type t = Real.t
        end
      end
    end
    module A : sig
      module Sub = Real
    end
    module R = F(A)
    val x : Real.t
    module B : sig
      module Sub = Real
    end
    module R2 = F(B)
    val y : Real.t
    |}];
  (* Negative cases: concrete alias target missing type, wrong arity, or
     manifest mismatch. *)
  check
    {|
module Real_empty = struct end
module Real_arity = struct type t['a] = 'a end
module Real_int = struct type t = int end
module type S_empty = sig module Sub = Real_empty end
module type S_arity = sig module Sub = Real_arity end
module type S_int = sig module Sub = Real_int end
module type T_abs = sig
  module M : sig
    module Sub : sig
      type t
    end
  end
end
module type T_manifest = sig
  module M : sig
    module Sub : sig
      type t = string
    end
  end
end
module type U_missing = functor (X : S_empty) -> T_abs with module M = X
module type U_arity = functor (X : S_arity) -> T_abs with module M = X
module type U_manifest = functor (X : S_int) -> T_manifest with module M = X
|};
  [%expect
    {|
    ((Signature_missing (kind type) (name t)) @ t.stag:22:49-72)
    ((Signature_type_mismatch (name t) (defined_at t.stag:3:27-42)) @
     t.stag:23:47-70)
    ((Signature_type_mismatch (name t) (defined_at t.stag:4:25-37)) @
     t.stag:24:48-76)
    |}];
  (* Sealed concrete alias target hides non-exported types, and chained
     submodule aliases resolve through to their target. *)
  check
    {|
module Real2 = struct type t = int end
module Real_nested = struct module Inner = Real2 end
module Real_sealed : sig type t end = struct
  type t = int
  type secret = int
end
module type S_nested = sig module Sub = Real_nested end
module type S_sealed = sig module Sub = Real_sealed end
module type T_nested = sig
  module M : sig
    module Sub : sig
      module Inner : sig type t end
    end
  end
end
module type T_secret = sig
  module M : sig
    module Sub : sig
      type t
      type secret
    end
  end
end
module F_nested (X : S_nested) : T_nested with module M = X = struct
  module M = X
end
module R_nested = F_nested (struct module Sub = Real_nested end)
let ok : R_nested.M.Sub.Inner.t = 1
module type U_secret = functor (X : S_sealed) -> T_secret with module M = X
|};
  [%expect
    {| ((Signature_missing (kind type) (name secret)) @ t.stag:30:49-75) |}]
;;

let%expect_test "open external alias in a seal does not weaken sibling seals \
                 aliasing the same target or its submodules"
  =
  (* Repro 1: Restricted = Ext alongside Open = Ext *)
  check
    {|
module Ext = struct
  type t = int
  let secret = 1
end
module S : sig
  module Open = Ext
  module Restricted : sig type t end
end = struct
  module Open = Ext
  module Restricted = Ext
end
let ok_val = S.Open.secret
let ok_ty : S.Open.t = 1
let bad_val = S.Restricted.secret
let bad_ty : S.Restricted.t = 1
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope S.Restricted.secret))
      (module_ S.Restricted))
     @ t.stag:15:14-33)
    ((Unification_error
      (Type_mismatch (TCon S.Restricted.t ()) (TCon int ())
       (Base_types_not_equal S.Restricted.t int)))
     @ t.stag:16:30-31)
    |}];
  (* Repro 2: Restricted = Ext.Sub alongside Open = Ext *)
  check
    {|
module Ext = struct
  module Sub = struct
    type u = int
    let secret = 1
  end
end
module S : sig
  module Open = Ext
  module Restricted : sig type u end
end = struct
  module Open = Ext
  module Restricted = Ext.Sub
end
let ok_val = S.Open.Sub.secret
let ok_ty : S.Open.Sub.u = 1
let bad_val = S.Restricted.secret
let bad_ty : S.Restricted.u = 1
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope S.Restricted.secret))
      (module_ S.Restricted))
     @ t.stag:17:14-33)
    ((Unification_error
      (Type_mismatch (TCon S.Restricted.u ()) (TCon int ())
       (Base_types_not_equal S.Restricted.u int)))
     @ t.stag:18:30-31)
    |}];
  (* Repro 3: A : sig module Sub : sig type u end end = Ext alongside Open = Ext *)
  check
    {|
module Ext = struct
  module Sub = struct
    type u = int
    let secret = 1
  end
end
module S : sig
  module Open = Ext
  module A : sig
    module Sub : sig
      type u
    end
  end
end = struct
  module Open = Ext
  module A = Ext
end
let ok_val = S.Open.Sub.secret
let ok_ty : S.Open.Sub.u = 1
let bad_val = S.A.Sub.secret
let bad_ty : S.A.Sub.u = 1
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope S.A.Sub.secret))
      (module_ S.A.Sub))
     @ t.stag:21:14-28)
    ((Unification_error
      (Type_mismatch (TCon S.A.Sub.u ()) (TCon int ())
       (Base_types_not_equal S.A.Sub.u int)))
     @ t.stag:22:25-26)
    |}];
  (* Repro 4: Restricted = Open (sig end) alongside Open = Ext *)
  check
    {|
module Ext = struct
  type secret_t = int
  let secret = 1
end
module S : sig
  module Open = Ext
  module Restricted : sig end
end = struct
  module Open = Ext
  module Restricted = Open
end
let ok_val = S.Open.secret
let ok_ty : S.Open.secret_t = 1
let bad_val = S.Restricted.secret
let bad_ty : S.Restricted.secret_t = 1
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope S.Restricted.secret))
      (module_ S.Restricted))
     @ t.stag:15:14-33)
    ((Hidden_by_signature (error (Unbound_type S.Restricted.secret_t))
      (module_ S.Restricted))
     @ t.stag:16:13-34)
    |}];
  (* Repro 5: Restricted = Open (sig type t end) alongside Open = Ext *)
  check
    {|
module Ext = struct
  type t = int
  let secret = 1
end
module S : sig
  module Open = Ext
  module Restricted : sig type t end
end = struct
  module Open = Ext
  module Restricted = Open
end
let ok_val = S.Open.secret
let ok_ty : S.Open.t = 1
let bad_val = S.Restricted.secret
let bad_ty : S.Restricted.t = 1
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope S.Restricted.secret))
      (module_ S.Restricted))
     @ t.stag:15:14-33)
    ((Unification_error
      (Type_mismatch (TCon S.Restricted.t ()) (TCon int ())
       (Base_types_not_equal S.Restricted.t int)))
     @ t.stag:16:30-31)
    |}]
;;

let%expect_test "external module alias in signature cannot bypass seals on \
                 target submodules"
  =
  (* Sealed enclosing module restricts Sub to sig type t end *)
  check
    {|
module Real = struct
  type t = int
  let secret = 1
end
module A : sig module Sub : sig type t end end = struct
  module Sub = Real
end
module B : sig module Sub = Real end = A
let leak_val = B.Sub.secret
let leak_ty : B.Sub.t = 1
|};
  [%expect
    {|
    ((Signature_module_alias_mismatch (name Sub) (expected <Real>)) @
     t.stag:9:15-32)
    ((Hidden_by_signature (error (Not_in_scope B.Sub.secret)) (module_ A.Sub)) @
     t.stag:10:15-27)
    ((Unification_error
      (Type_mismatch (TCon A.Sub.t ()) (TCon int ())
       (Base_types_not_equal A.Sub.t int)))
     @ t.stag:11:24-25)
    |}];
  (* Sealed submodule view inside A *)
  check
    {|
module Real = struct
  type t = int
  let secret = 1
end
module A = struct
  module Sub : sig type t end = Real
end
module B : sig module Sub = Real end = A
let leak_val = B.Sub.secret
let leak_ty : B.Sub.t = 1
|};
  [%expect
    {|
    ((Signature_module_alias_mismatch (name Sub) (expected <Real>)) @
     t.stag:9:15-32)
    ((Hidden_by_signature (error (Not_in_scope B.Sub.secret)) (module_ A.Sub)) @
     t.stag:10:15-27)
    ((Unification_error
      (Type_mismatch (TCon A.Sub.t ()) (TCon int ())
       (Base_types_not_equal A.Sub.t int)))
     @ t.stag:11:24-25)
    |}];
  (* Functor parameter expecting module Sub = Real given sealed A *)
  check
    {|
module Real = struct
  type t = int
  let secret = 1
end
module A : sig module Sub : sig type t end end = struct
  module Sub = Real
end
module F (X : sig module Sub = Real end) = struct
  let v = X.Sub.secret
  let t_val : X.Sub.t = 1
end
module R = F (A)
|};
  [%expect
    {|
    ((Signature_module_alias_mismatch (name Sub) (expected <Real>)) @
     t.stag:9:18-35)
    |}];
  (* Hidden submodule in A: B fails signature match and cannot leak Real.secret *)
  check
    {|
module Real = struct
  type t = int
  let secret = 1
end
module A : sig end = struct
  module Sub = Real
end
module B : sig module Sub = Real end = A
let x = B.Sub.secret
|};
  [%expect
    {|
    ((Signature_missing (kind module) (name Sub)) @ t.stag:9:22-25)
    ((Hidden_by_signature (error (Not_in_scope B.Sub.secret)) (module_ A)) @
     t.stag:10:8-20)
    |}]
;;

let%expect_test "functor member inside a sealed module matches its signature" =
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Foo : sig module M : HAS_F end = struct
  module M = struct
    module G (X : S) = struct let y = X.x  let secret = 1 end
  end
end
module Check : HAS_F = Foo.M
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module type HAS_F = sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module Foo : sig
      module M : sig
        module G (X : sig
          type t
          val x : t
        end) : sig
          val y : X.t
        end
      end
    end
    module Check : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    |}];
  (* Doubly nested outer seals also don't hide a signature's functor's
     parameters. *)
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Outer : sig
  module Foo : sig module M : HAS_F end
end = struct
  module Foo = struct
    module M = struct
      module G (X : S) = struct let y = X.x  let secret = 1 end
    end
  end
end
module Check : HAS_F = Outer.Foo.M
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module type HAS_F = sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module Outer : sig
      module Foo : sig
        module M : sig
          module G (X : sig
            type t
            val x : t
          end) : sig
            val y : X.t
          end
        end
      end
    end
    module Check : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    |}];
  (* Soundness: Foo's seal still hides secret on Foo.M.G. *)
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Foo : sig module M : HAS_F end = struct
  module M = struct
    module G (X : S) = struct let y = X.x  let secret = 1 end
  end
end
module Bad : sig
  module G (X : S) : sig val y : X.t  val secret : int end
end = Foo.M
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name G)
      (error (Signature_missing (kind value) (name secret))))
     @ t.stag:10:2-58)
    |}]
;;

let%expect_test "multi-hop sealed aliases and re-exported functor parameters" =
  (* Sealed functor re-exporting its own parameter. *)
  check
    {|
module type S = sig type t  val v : t end
module Box : sig
  module F (X : S) : sig module M : S end
end = struct
  module F (X : S) : sig module M : S end = struct
    module M = X
  end
end
|};
  [%expect
    {|
    module type S = sig
      type t
      val v : t
    end
    module Box : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        module M : sig
          type t
          val v : t
        end
      end
    end
    |}];
  (* 2-hop sealed alias chain inside a sealed functor. *)
  check
    {|
module type S = sig type t  val v : t end
module Base = struct type t = int  let v = 1 end
module Box : sig
  module F (X : S) : sig module M : S end
end = struct
  module F (X : S) : sig module M : S end = struct
    module A : S = Base
    module M = A
  end
end
|};
  [%expect
    {|
    module type S = sig
      type t
      val v : t
    end
    module Base : sig
      type t = int
      val v : int
    end
    module Box : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        module M : sig
          type t
          val v : t
        end
      end
    end
    |}];
  (* Unsealed alias to a sealed module containing a functor preserves the seal. *)
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Base = struct
  module G (X : S) = struct let y = X.x  let secret = 1 end
end
module A : HAS_F = Base
module B = A
module Check : HAS_F = B
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module type HAS_F = sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module Base : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
        val secret : int
      end
    end
    module A : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module B = A
    module Check : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    |}];
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Base = struct
  module G (X : S) = struct let y = X.x  let secret = 1 end
end
module A : HAS_F = Base
module B = A
module Bad : sig
  module G (X : S) : sig val y : X.t  val secret : int end
end = B
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name G)
      (error (Signature_missing (kind value) (name secret))))
     @ t.stag:10:2-58)
    |}];
  (* 2-hop sealed alias chain to a functor. *)
  check
    {|
module type S = sig type t  val x : t end
module type HAS_F = sig module G (X : S) : sig val y : X.t end end
module Base = struct
  module G (X : S) = struct let y = X.x end
end
module A : HAS_F = Base
module B : HAS_F = A
module Check : HAS_F = B
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module type HAS_F = sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module Base : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module A : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module B : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    module Check : sig
      module G (X : sig
        type t
        val x : t
      end) : sig
        val y : X.t
      end
    end
    |}]
;;

(* A functor's result aliasing a module its signature only describes (a
   parameter, a submodule of one, or a module of the result) is matched as that
   module's signature describes it. *)

let aliasing_impl =
  {|
module type S = sig type t  val x : t end
module type S2 = sig module Sub : S end
module Impl : sig
  module F (X : S) : sig module A = X end
  module G (X : S) (Y : S) : sig module A = X end
  module H (X : S2) : sig module A = X.Sub end
  module K (X : S) : sig module B : S  module A = B end
end = struct
  module F (X : S) = struct module A = X end
  module G (X : S) (Y : S) = struct module A = X end
  module H (X : S2) = struct module A = X.Sub end
  module K (X : S) = struct module B = X  module A = B end
end
|}
;;

let%expect_test "a sealed functor's result aliasing its parameter" =
  check
    (aliasing_impl
     ^ {|
module Ok : sig
  module F (X : S) : sig module A : sig type t = X.t  val x : t end end
  module G (X : S) (Y : S) : sig module A : sig type t = X.t  val x : t end end
  module H (X : S2) : sig module A : sig type t = X.Sub.t  val x : t end end
  module K (X : S) : sig module B : S  module A : sig type t = B.t  val x : t end end
end = Impl
module Same : sig
  module F (X : S) : sig module A = X end
  module H (X : S2) : sig module A = X.Sub end
end = Impl
module Y = struct type t = string  let x = "hello" end
module FY = Ok.F(Y)
let y : string = FY.A.x
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module type S2 = sig
      module Sub : sig
        type t
        val x : t
      end
    end
    module Impl : sig
      module F (X : sig
        type t
        val x : t
      end) : sig
        module A = X
      end
      module G (X : sig
        type t
        val x : t
      end) (Y : sig
        type t
        val x : t
      end) : sig
        module A = X
      end
      module H (X : sig
        module Sub : sig
          type t
          val x : t
        end
      end) : sig
        module A = X.Sub
      end
      module K (X : sig
        type t
        val x : t
      end) : sig
        module B : sig
          type t
          val x : t
        end
        module A = B
      end
    end
    module Ok : sig
      module F (X : sig
        type t
        val x : t
      end) : sig
        module A : sig
          type t = X.t
          val x : X.t
        end
      end
      module G (X : sig
        type t
        val x : t
      end) (Y : sig
        type t
        val x : t
      end) : sig
        module A : sig
          type t = X.t
          val x : X.t
        end
      end
      module H (X : sig
        module Sub : sig
          type t
          val x : t
        end
      end) : sig
        module A : sig
          type t = X.Sub.t
          val x : X.Sub.t
        end
      end
      module K (X : sig
        type t
        val x : t
      end) : sig
        module B : sig
          type t
          val x : t
        end
        module A : sig
          type t = B.t
          val x : B.t
        end
      end
    end
    module Same : sig
      module F (X : sig
        type t
        val x : t
      end) : sig
        module A = X
      end
      module H (X : sig
        module Sub : sig
          type t
          val x : t
        end
      end) : sig
        module A = X.Sub
      end
    end
    module Y : sig
      type t = string
      val x : string
    end
    module FY = Ok.F(Y)
    val y : string
    |}];
  check
    (aliasing_impl
     ^ {|
module Bad_f : sig
  module F (X : S) : sig module A : sig type t = int  val x : t end end
end = Impl
module Bad_g : sig
  module G (X : S) (Y : S) : sig module A : sig type t = Y.t  val x : t end end
end = Impl
module Bad_h : sig
  module H (X : S2) : sig module A : sig type t = int  val x : t end end
end = Impl
module Bad_k : sig
  module K (X : S) : sig module B : S  module A : sig type t = int  val x : t end end
end = Impl
module Bad_alias : sig
  module G (X : S) (Y : S) : sig module A = Y end
end = Impl
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:17:2-71)
    ((Functor_signature_result_mismatch (name G)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:20:2-79)
    ((Functor_signature_result_mismatch (name H)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:23:2-72)
    ((Functor_signature_result_mismatch (name K)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:26:2-85)
    ((Functor_signature_result_mismatch (name G)
      (error (Signature_module_alias_mismatch (name A) (expected <Y>))))
     @ t.stag:29:2-49)
    |}]
;;

let%expect_test "a string can't be used as an int through a functor's result \
                 aliasing its parameter"
  =
  run
    {|
module type S = sig type t  val x : t end
module type R0 = sig module F (X : S) : sig module A = X end end
module type R = sig module F (X : S) : sig module A : sig type t = int  val x : t end end end
module Impl : R0 = struct module F (X : S) = struct module A = X end end
module M : R = Impl
module Y = struct type t = string  let x = "hello" end
module FY = M.F(Y)
let n : int = add FY.A.x 1
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:4:20-89)
    |}]
;;
