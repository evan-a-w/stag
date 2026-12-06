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
      val f : 'a @ 'm -> 'a @ 'm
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
      ("Mode mismatch" (var m112) (axis access) (lower Read_only)
       (upper Writable)
       (lower_because
        (("the signature gives Impl.F(O).p mode read_only" t.stag:2:40-49)
         ("Impl.F(O).p is used" t.stag:5:52-68)))
       (upper_because
        (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
          t.stag:5:60-68)))))
     @ t.stag:5:60-68)
    ((Mode_error
      ("Mode mismatch" (var m116) (axis access) (lower Read_only)
       (upper Writable)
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
        ("Mode mismatch" (var m154) (axis access) (lower Read_only)
         (upper Writable)
         (lower_because
          (("the signature gives X.p mode read_only" t.stag:2:56-65)
           ("X.p is used" t.stag:3:20-36)))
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
      ("Mode mismatch" (var m122) (axis access) (lower Read_only)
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
      ("Mode mismatch" (var m122) (axis access) (lower Read_only)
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
     @ t.stag:8:7-8)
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
      val p : ptr[int] @@ global nonportable
    end
    module type S2 = sig
      val id : 'b -> 'b
      val p : ptr[int] @@ nonportable global
    end
    module M : sig
      module type T = sig
        val id : 'a -> 'a
        val p : ptr[int] @@ global nonportable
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
