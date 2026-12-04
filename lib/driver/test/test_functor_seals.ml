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
       (Signature_value_mismatch (name x) (got "Impl.F#sig3(O).u") (expected int)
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
        (("the signature gives Impl.F#sig3(Impl.F#sig2.O).p mode read_only"
          t.stag:2:40-49)
         ("Impl.F#sig3(Impl.F#sig2.O).p is used" t.stag:5:52-68)))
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
          (("the signature gives Impl.F#sig1.X.p mode read_only" t.stag:2:56-65)
           ("Impl.F#sig1.X.p is used" t.stag:3:20-36)))
         (upper_because
          (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
            t.stag:3:28-36)))))))
     @ t.stag:2:18-80)
    ((Functor_signature_param_mismatch (name F) (param X) (impl_param X)
      (error (Signature_not_mutable (name c) (defined_at t.stag:11:36-47))))
     @ t.stag:11:18-62)
    |}]
;;
