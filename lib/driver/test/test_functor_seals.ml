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
