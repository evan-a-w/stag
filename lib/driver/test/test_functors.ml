open! Import
open Source_helpers

let ord =
  {|
module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = add a b
end
|}
;;

let%expect_test "a functor's body is checked with its parameter abstract" =
  check
    (ord
     ^ {|
module Bad (O : ORD) = struct
  let x : int = O.compare
  let y (a : O.t) : int = a
end
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ())
       (TArrow (TCon Bad.O.t ()) (TArrow (TCon Bad.O.t ()) (TCon int ())))
       Structural_mismatch))
     @ t.stag:12:16-25)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon Bad.O.t ())
       (Base_types_not_equal int Bad.O.t)))
     @ t.stag:13:26-27)
    |}]
;;

let%expect_test "arguments are matched against the parameters' signatures" =
  check
    (ord
     ^ {|
module Make (O : ORD) = struct
  let max a b = O.compare a b
end
module No_compare = struct
  type t = int
end
module Wrong = struct
  type t = int
  let compare (a : int) (b : string) = 0
end
module A = Make (No_compare)
module B = Make (Wrong)
module C = Make (Int_ord) (Int_ord)
module D = Int_ord (Int_ord)
module E = Make (Missing)
|}
    );
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ Make) (param O)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:21:11-15)
    ((Functor_argument_mismatch (functor_ Make) (param O)
      (error
       (Signature_value_mismatch (name compare) (got "int -> string -> int")
        (expected "int -> int -> int") (defined_at t.stag:19:2-40))))
     @ t.stag:22:11-15)
    ((Functor_arity (functor_ Make) (expected 1) (got 2)) @ t.stag:23:11-15)
    ((Not_a_functor Int_ord) @ t.stag:24:11-18)
    ((Unbound_module Missing) @ t.stag:25:11-15)
    |}]
;;

let set =
  ord
  ^ {|
module type SET = sig
  type elt
  type t
  val empty : t
  val add : elt -> t -> t
end
module Make (O : ORD) : SET with type elt = O.t = struct
  type elt = O.t
  type t = list[elt]
  let empty = Nil
  let add x s = Cons (Box.make (x, s))
end
|}
;;

let%expect_test "applications to the same paths share their types" =
  check
    (set
     ^ {|
module S = Make (Int_ord)
module T = Make (Int_ord)
module I = Int_ord
module U = Make (I)
let a : T.t = S.add 1 S.empty
let b : Make(Int_ord).t = U.add 2 a
let c : Make(I).elt = 3
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module type SET = sig
      type elt
      type t
      val empty : t
      val add : elt -> t -> t
    end
    module Make (O : sig
      type t
      val compare : t -> t -> int
    end) : sig
      type elt = O.t
      type t
      val empty : t
      val add : O.t -> t -> t
    end
    module S = Make(Int_ord)
    module T = Make(Int_ord)
    module I = Int_ord
    module U = Make(Int_ord)
    val a : S.t
    val b : S.t
    val c : int
    |}]
;;

let%expect_test "a sealed result's types are abstract" =
  check (set ^ {|
module S = Make (Int_ord)
let a : S.t = 1
|});
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon "Make(Int_ord).t" ()) (TCon int ())
       (Base_types_not_equal "Make(Int_ord).t" int)))
     @ t.stag:25:14-15)
    |}]
;;

let%expect_test "applications to structures are generative" =
  check
    (set
     ^ {|
module S = Make (struct type t = int let compare (a : int) (b : int) = 0 end)
module T = Make (struct type t = int let compare (a : int) (b : int) = 0 end)
let a : S.t = S.add 1 S.empty
let b : T.t = a
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon "Make(T#1).t" ()) (TCon "Make(S#1).t" ())
       (Base_types_not_equal "Make(T#1).t" "Make(S#1).t")))
     @ t.stag:27:14-15)
    |}]
;;

let%expect_test "several parameters, which later ones may refer to" =
  check
    (ord
     ^ {|
module type CONV = sig
  type src
  type dst
  val conv : src -> dst
end
module Compose (A : CONV) (B : CONV with type src = A.dst) = struct
  let conv x = B.conv (A.conv x)
end
module Int_of_int = struct
  type src = int
  type dst = int
  let conv (x : int) = add x 1
end
module Twice = Compose (Int_of_int) (Int_of_int)
module Anon = functor (A : CONV) -> functor (B : CONV) -> struct
  let a = A.conv
end
module Applied = Anon (Int_of_int) (Int_of_int)
let r = Twice.conv 1
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module type CONV = sig
      type src
      type dst
      val conv : src -> dst
    end
    module Compose (A : sig
      type src
      type dst
      val conv : src -> dst
    end) (B : sig
      type src = A.dst
      type dst
      val conv : A.dst -> dst
    end) : sig
      val conv : A.src -> B.dst
    end
    module Int_of_int : sig
      type src = int
      type dst = int
      val conv : int -> int
    end
    module Twice = Compose(Int_of_int)(Int_of_int)
    module Anon (A : sig
      type src
      type dst
      val conv : src -> dst
    end) (B : sig
      type src
      type dst
      val conv : src -> dst
    end) : sig
      val a : A.src -> A.dst
    end
    module Applied = Anon(Int_of_int)(Int_of_int)
    val r : Int_of_int.dst
    |}]
;;

let%expect_test "functors in signatures" =
  check
    (ord
     ^ {|
module type MAKER = functor (O : ORD) -> sig
  val compare : O.t -> O.t -> int
end
module Lib : sig
  module Make (O : ORD) : sig
    val compare : O.t -> O.t -> int
  end
  module Other : MAKER
  module Wrong (A : ORD) (B : ORD) : sig end
  module Not : MAKER
end = struct
  module Make (O : ORD) = struct
    let compare = O.compare
  end
  module Other (O : ORD) = struct
    let compare = O.compare
  end
  module Wrong (A : ORD) = struct end
  module Not = struct end
end
module M = Lib.Make (Int_ord)
let r = M.compare 1 2
|}
    );
  [%expect
    {|
    ((Functor_signature_mismatch (name Wrong)
      (reason "it takes 1 arguments, not 2"))
     @ t.stag:19:2-44)
    ((Functor_signature_mismatch (name Not) (reason "it is not a functor")) @
     t.stag:20:2-20)
    |}]
;;

let%expect_test "a functor is not a module" =
  check
    (ord
     ^ {|
module Make (O : ORD) = struct
  let x = 1
end
module A = Make
let y = Make.x
|}
    );
  [%expect
    {|
    ((Functor_as_module Make) @ t.stag:14:11-15)
    ((Functor_as_module Make) @ t.stag:15:8-14)
    |}]
;;

let%expect_test "a functor's body can't name the functor's members through it" =
  check
    (ord
     ^ {|
module Make (O : ORD) = struct
  let a = Make.b
  module N = struct let c = Make.b end
  let b = "late"
end
|}
    );
  [%expect
    {|
    ((Functor_as_module Make) @ t.stag:12:10-16)
    ((Functor_as_module Make) @ t.stag:13:28-34)
    |}]
;;

let%expect_test "a sealed module's functors print as the module's" =
  check
    (ord
     ^ {|
module type MAKER = functor (O : ORD) -> sig
  val compare : O.t -> O.t -> int
end
module Lib : sig
  module Make (O : ORD) : sig
    val compare : O.t -> O.t -> int
  end
  module Other : MAKER
end = struct
  module Make (O : ORD) = struct
    let compare = O.compare
  end
  module Other (O : ORD) = struct
    let compare = O.compare
  end
end
module M = Lib.Other (Int_ord)
let r = M.compare 1 2
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module type MAKER = functor (O : sig
      type t
      val compare : t -> t -> int
    end) -> sig
      val compare : O.t -> O.t -> int
    end
    module Lib : sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        val compare : O.t -> O.t -> int
      end
      module Other (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        val compare : O.t -> O.t -> int
      end
    end
    module M = Lib.Other(Int_ord)
    val r : int
    |}]
;;

let%expect_test "a sealed argument is matched through its seal" =
  check
    {|
module type T = sig type t val x : t end
module A = struct type t = int let x = 1 end
module V : T = A
module W : T = V
module V2 : sig type t end = A
module F (O : T) = struct type u = O.t end
module G (O : T with type t = int) = struct type u = O.t end
module FV = F (V)
module FW = F (W)
module FA = F (A)
let a : FA.u = 1
let b : FV.u = V.x
let c : FW.u = W.x
let d : FV.u = 1
module F2 = F (V2)
module G1 = G (V)
module G2 = G (A)
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon V.t ()) (TCon int ()) (Base_types_not_equal V.t int)))
     @ t.stag:15:15-16)
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:16:12-13)
    ((Functor_argument_mismatch (functor_ G) (param O)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:17:12-13)
    |}]
;;

let sealed_functor =
  {|
module type U = sig type t val v : t end
module type S = sig
  module F (X : U) : sig type u val mk : X.t -> u val get : u -> int end
end
module A = struct type t = int let v = 5 end
module Impl = struct
  module F (X : U) = struct
    type u = int
    let mk (x : X.t) = 7
    let get (u : u) = u
  end
end
module M1 : S = Impl
module M2 : S = Impl
|}
;;

let%expect_test "a functor is applied through a seal's view of it" =
  run
    (sealed_functor
     ^ {|
module P = M1.F (A)
module Q = M2.F (A)
module M3 : S = M1
module R = M3.F (A)
let p = P.get (P.mk A.v)
let p' : M1.F(A).u = P.mk A.v
let r = R.get (R.mk 1)
|}
    );
  [%expect
    {|
    module type U = sig
      type t
      val v : t
    end
    module type S = sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        type u
        val mk : X.t -> u
        val get : u -> int
      end
    end
    module A : sig
      type t = int
      val v : int
    end
    module Impl : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        type u = int
        val mk : X.t -> int
        val get : int -> int
      end
    end
    module M1 : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        type u
        val mk : X.t -> u
        val get : u -> int
      end
    end
    module M2 : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        type u
        val mk : X.t -> u
        val get : u -> int
      end
    end
    module P = M1.F(A)
    module Q = M2.F(A)
    module M3 : sig
      module F (X : sig
        type t
        val v : t
      end) : sig
        type u
        val mk : X.t -> u
        val get : u -> int
      end
    end
    module R = M3.F(A)
    val p : int
    val p' : P.u
    val r : int
    -- evaluated at compile time
    -- evaluated
    (A.v 5)
    ("Impl.F(A).mk" <fun>)
    ("Impl.F(A).get" <fun>)
    (p 7)
    (p' 7)
    (r 7)
    |}]
;;

let%expect_test "a view's instance is abstract, and distinct from another \
                 view's"
  =
  check
    (sealed_functor
     ^ {|
module P = M1.F (A)
let a : int = P.mk A.v
let b : M2.F(A).u = P.mk A.v
let c : Impl.F(A).u = P.mk A.v
module Q = M1.F (Impl)
module R = M1.F
module T = M1.F (A) (A)
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon "M1.F(A).u" ())
       (Base_types_not_equal int "M1.F(A).u")))
     @ t.stag:18:14-22)
    ((Unification_error
      (Type_mismatch (TCon "M2.F(A).u" ()) (TCon "M1.F(A).u" ())
       (Base_types_not_equal "M2.F(A).u" "M1.F(A).u")))
     @ t.stag:19:20-28)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon "M1.F(A).u" ())
       (Base_types_not_equal int "M1.F(A).u")))
     @ t.stag:20:22-30)
    ((Functor_argument_mismatch (functor_ M1.F) (param X)
      (error (Signature_missing (kind type) (name t))))
     @ t.stag:21:11-15)
    ((Functor_argument_mismatch (functor_ M1.F) (param X)
      (error (Signature_missing (kind value) (name v))))
     @ t.stag:21:11-15)
    ((Functor_as_module M1.F) @ t.stag:22:11-15)
    ((Functor_arity (functor_ M1.F) (expected 1) (got 2)) @ t.stag:23:11-15)
    |}]
;;

let%expect_test "an instance's values have its functor's body's abstract types" =
  check
    {|
module type T = sig type t val g : t -> t end
module A = struct type t = int let g x = x end
module F (O : T) = struct
  type u = Mk of O.t
  let h x = O.g x
  let k = h
  let mk x = Mk (h x)
  module N = struct let n x = h x end
end
module M = F (A)
let i : int = M.h 1
let j : int = M.k 2
let u : M.u = M.mk 3
let n : int = M.N.n 4
let s : string = M.h "str"
let s' : string = M.N.n "str"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:16:17-26)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:16:21-26)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:17:18-29)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:17:24-29)
    |}]
;;

let growing =
  {|
module type T = sig type t end
module A = struct type t = int end
|}
;;

let%expect_test "a functor applying itself to growing arguments in types is \
                 accepted"
  =
  check
    (growing
     ^ {|
module F (O : T) = struct
  type t = O.t
  module P = struct type t = list[O.t] end
  module G = F (P)
  module H = F (struct type t = O.t end)
  type u = Mk of O.t
  module Q = struct type t = u end
  type v = F(Q).u
  type w = F(F(O)).t
end
module M = F (A)
let w : M.w = 1
let g : M.G.t = Cons (Box.make (1, Nil))
let v (x : M.v) : M.v = x
let gg : M.G.G.G.t = Nil
|}
    );
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module F (O : sig
      type t
    end) : sig
      type t = O.t
      module P : sig
        type t = list[O.t]
      end
      module G = F(P)
      module H : sig
        type t = O.t
        module P : sig
          type t = list[O.t]
        end
        type u = Mk of O.t
        module Q : sig
          type t = u
        end
        type v = F(F(F(O).H#1).Q).u
        type w = O.t
      end
      type u = Mk of O.t
      module Q : sig
        type t = u
      end
      type v = F(Q).u
      type w = O.t
    end
    module M = F(A)
    val w : int
    val g : list[A.t]
    val v : F(F(A).Q).u -> F(F(A).Q).u
    val gg : list[list[list[A.t]]]
    |}]
;;

let%expect_test "applying a functor to growing arguments in mutually recursive \
                 functors terminates"
  =
  check
    (growing
     ^ {|
module F (O : T) = struct
  module P = struct type t = list[O.t] end
  module G (X : T) = struct
    module H = F (struct type t = list[X.t] end)
  end
  module I = G (P)
end
module M = F (A)
|}
    );
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module F (O : sig
      type t
    end) : sig
      module P : sig
        type t = list[O.t]
      end
      module G (X : sig
        type t
      end) : sig
        module H : sig
          module P : sig
            type t = list[list[X.t]]
          end
          module G (X : sig
            type t
          end) : sig end
          module I : sig end
        end
      end
      module I = G(P)
    end
    module M = F(A)
    |}]
;;

let%expect_test "run-time code needing infinitely many instances is an error" =
  check
    (growing
     ^ {|
module F (O : T) = struct
  module P = struct type t = list[O.t] end
  module G = F (P)
  let h (x : O.t) = x
  let k x = G.h x
end
module M = F (A)
let r : int = M.h 1
|}
    );
  [%expect
    {| ((Functor_instantiated_infinitely "F(F(A).P).h") @ t.stag:9:12-15) |}]
;;

let%expect_test "a functor's body using such values checks when not applied" =
  check
    (growing
     ^ {|
module F (O : T) = struct
  module P = struct type t = list[O.t] end
  module G = F (P)
  let h (x : O.t) = x
  let k x = G.h x
end
|}
    );
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module F (O : sig
      type t
    end) : sig
      module P : sig
        type t = list[O.t]
      end
      module G = F(P)
      val h : O.t -> O.t
      val k : list[O.t] -> list[O.t]
    end
    |}]
;;

let%expect_test "re-sealing a view of a functor matches the view's signature" =
  check
    (sealed_functor
     ^ {|
module type Manifest = sig
  module F (X : U) : sig type u = int val mk : X.t -> u end
end
module type Fewer_params = sig
  module F (X : sig type t end) : sig type u end
end
module Direct : Manifest = Impl
module Again : S = M1
module Leak : Manifest = M1
module Wider : Fewer_params = M1
module P = Again.F (A)
let p : int = P.get (P.mk A.v)
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:4:25-31))))
     @ t.stag:18:2-59)
    ((Functor_signature_param_mismatch (name F) (param X) (impl_param X)
      (error (Signature_missing (kind value) (name v))))
     @ t.stag:21:2-48)
    |}]
;;

let%expect_test "an argument containing the instance by value is reported once" =
  check
    {|
module type T = sig type t end
module F (O : T) = struct
  type u = Mk of O.t
  let mk (x : O.t) = Mk x
  let get x = match x with Mk y -> y
end
module A = struct type t = F(A).u end
module M = F (A)
let w (x : M.u) = match x with M.Mk _ -> 1
|};
  [%expect {| ((Infinite_type_layout "F(A).u") @ t.stag:4:7-8) |}]
;;

let%expect_test "a functor application in a value's path" =
  check
    {|
module type T = sig type t end
module F (O : T) = struct let v = 1 end
module A = struct type t = int end
let v = F(A).v
let w = F (A)
module M = F (A)
let x = M.v
|};
  [%expect
    {|
    ((Functor_application_in_value_path F) @ t.stag:5:8-9)
    ((Functor_application_in_value_path F) @ t.stag:6:8-9)
    |}]
;;

let%expect_test "every application in an instance's path prints as written" =
  check
    {|
module A = struct end
module F (X : sig end) = struct module G (Y : sig end) = struct type t = int end end
module FA = F (A)
module FG = FA.G (Core.List)
module FG2 = FA.G (FA)
|};
  [%expect
    {|
    module A : sig end
    module F (X : sig end) : sig
      module G (Y : sig end) : sig
        type t = int
      end
    end
    module FA = F(A)
    module FG = F(A).G(Core.List)
    module FG2 = F(A).G(F(A))
    |}]
;;

let%expect_test "functors nested in module types print their parameters' paths \
                 as written"
  =
  check
    {|
module type S = sig module F (O : sig type t end) : sig val id : O.t -> O.t end end
module type T = sig
  module type G = functor (P : sig type t end) (P2 : sig val p : P.t end) -> sig
    val f : P.t -> P.t
    module H (Q : sig type u end) : sig val g : P.t -> Q.u end
  end
end
|};
  [%expect
    {|
    module type S = sig
      module F (O : sig
        type t
      end) : sig
        val id : O.t -> O.t
      end
    end
    module type T = sig
      module type G = functor (P : sig
        type t
      end) (P2 : sig
        val p : P.t
      end) -> sig
        val f : P.t -> P.t
        module H (Q : sig
          type u
        end) : sig
          val g : P.t -> Q.u
        end
      end
    end
    |}]
;;

let%expect_test "functor applications in module types name parameters and \
                 paths through modules"
  =
  check
    {|
module type T = sig type t end
module A = struct type t = int end
module F (X : T) = struct type u = X.t end
module Outer = struct module F (X : T) = struct type u = X.t end end
module type S1 = functor (X : T) -> sig module M = F(X) end
module type S2 = functor (X : T) -> sig val f : Outer.F(X).u -> X.t end
module type S3 = sig val f : Outer.F(A).u -> int end
module W : sig module G : S2 end = struct
  module G (X : T) = struct let f (x : Outer.F(X).u) : X.t = x end
end
module WA = W.G (A)
module M3 : S3 = struct let f (x : int) = x end
let y : int = WA.f 1
|};
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module F (X : sig
      type t
    end) : sig
      type u = X.t
    end
    module Outer : sig
      module F (X : sig
        type t
      end) : sig
        type u = X.t
      end
    end
    module type S1 = functor (X : sig
      type t
    end) -> sig
      module M = F(X)
    end
    module type S2 = functor (X : sig
      type t
    end) -> sig
      val f : Outer.F(X).u -> X.t
    end
    module type S3 = sig
      val f : Outer.F(A).u -> int
    end
    module W : sig
      module G (X : sig
        type t
      end) : sig
        val f : X.t -> X.t
      end
    end
    module WA = W.G(A)
    module M3 : sig
      val f : int -> int
    end
    val y : int
    |}]
;;

let%expect_test "a functor application in a type's path names its arguments \
                 from where it is printed"
  =
  check
    {|
module type S = sig type t end
module Box (X : S) = struct
  type b = B of X.t
  let mk (x : X.t) = B x
end
module F (X : S) : sig type t = Box(X).b end = struct type t = Box(X).b end
module A = struct type t = int end
module P = struct
  module BA = Box (A)
  let mk (n : int) : Box(A).b = BA.mk n
end
module Q = struct
  module BA = Box (A)
  let mk = BA.mk
  let wrapped (n : int) : Box(A).b = mk n
end
let unaliased = Q.wrapped 0
module Inner = struct
  module Box : sig end = struct end
  let x : .Box(A).b = P.mk 1
  module type T = sig val x : .Box(A).b end
  module type U = sig module A : sig end val y : .Box(.A).b end
end
module Inner2 = struct
  module A = struct end
  let z : Box(.A).b = P.mk 2
  module type W = sig val z : Box(.A).b end
end
module type V = sig val x : Box(A).b end
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module Box (X : sig
      type t
    end) : sig
      type b = B of X.t
      val mk : X.t -> b
    end
    module F (X : sig
      type t
    end) : sig
      type t = Box(X).b
    end
    module A : sig
      type t = int
    end
    module P : sig
      module BA = Box(A)
      val mk : int -> BA.b
    end
    module Q : sig
      module BA = Box(A)
      val mk : A.t -> BA.b
      val wrapped : int -> BA.b
    end
    val unaliased : Box(A).b
    module Inner : sig
      module Box : sig end
      val x : .Box(A).b
      module type T = sig
        val x : .Box(A).b
      end
      module type U = sig
        module A : sig end
        val y : .Box(.A).b
      end
    end
    module Inner2 : sig
      module A : sig end
      val z : Box(.A).b
      module type W = sig
        val z : Box(.A).b
      end
    end
    module type V = sig
      val x : Box(A).b
    end
    |}]
;;

let applied_in_sig =
  {|
module type T = sig type t end
module F (X : T) = struct type u = U of X.t end
module C = struct type t = int end
module type S1 = sig
  module F : sig end
  module X : T
  type v = .F(X).u
end
module type S2 = sig
  module A : T
  module B = A
  type v = F(B).u
  module Sub : sig type w = F(B).u end
end
|}
;;

let%expect_test "a functor application in a signature applies to its modules \
                 and aliases"
  =
  check
    (applied_in_sig
     ^ {|
module M1 : S1 = struct
  module X = struct type t = string end
  type v = .F(X).u
  module F = struct end
end
module M2 : S2 = struct
  module A = struct type t = int end
  module B = A
  type v = F(B).u
  module Sub = struct type w = F(B).u end
end
module M3 : S2 = struct
  module A = struct type t = int end
  module B = A
  type v = F(A).u
  module Sub = struct type w = F(A).u end
end
|}
    );
  [%expect
    {|
    module type T = sig
      type t
    end
    module F (X : sig
      type t
    end) : sig
      type u = U of X.t
    end
    module C : sig
      type t = int
    end
    module type S1 = sig
      module F : sig end
      module X : sig
        type t
      end
      type v = .F(X).u
    end
    module type S2 = sig
      module A : sig
        type t
      end
      module B = A
      type v = F(A).u
      module Sub : sig
        type w = F(A).u
      end
    end
    module M1 : sig
      module F : sig end
      module X : sig
        type t
      end
      type v = .F(X).u
    end
    module M2 : sig
      module A : sig
        type t
      end
      module B = A
      type v = F(A).u
      module Sub : sig
        type w = F(A).u
      end
    end
    module M3 : sig
      module A : sig
        type t
      end
      module B = A
      type v = F(A).u
      module Sub : sig
        type w = F(A).u
      end
    end
    |}]
;;

let%expect_test "a functor application in a signature is matched by the \
                 module's"
  =
  check
    (applied_in_sig
     ^ {|
module Bad1 : S1 = struct
  module X = struct type t = string end
  type v = .F(C).u
  module F = struct end
end
module Bad2 : S2 = struct
  module A = struct type t = int end
  module B = A
  type v = int
  module Sub = struct type w = F(B).u end
end
module Bad3 : S2 = struct
  module A = struct type t = int end
  module B = A
  type v = F(B).u
  module Sub = struct type w = F(C).u end
end
|}
    );
  [%expect
    {|
    ((Signature_type_mismatch (name v) (defined_at t.stag:19:2-18)) @
     t.stag:8:2-18)
    ((Signature_type_mismatch (name v) (defined_at t.stag:25:2-14)) @
     t.stag:13:2-17)
    ((Signature_type_mismatch (name w) (defined_at t.stag:32:22-37)) @
     t.stag:14:19-34)
    |}]
;;

let%expect_test "chained applications" =
  check
    {|
module type S = sig type t end
module IntM = struct type t = int end
module StrM = struct type t = string end
module F (A : S) = struct
  module G (B : S) = struct
    type u = A.t * B.t
    let pair (a : A.t) (b : B.t) : u = a, b
  end
end
type x = F(IntM).G(StrM).u
module H = F(IntM).G(StrM)
let p : x = H.pair 1 "a"
let q : int * string = p
module K = F (IntM).G (StrM)
let r : K.u = p
let s : F(StrM).G(IntM).u = "a", 1
let t : F(StrM).G(IntM).u = 1, "a"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:18:28-34)
    |}]
;;

let%expect_test "chained applications through a seal" =
  check
    {|
module type S = sig type t end
module IntM = struct type t = int end
module StrM = struct type t = string end
module Impl = struct
  module F (A : S) = struct
    module G (B : S) = struct
      type u = A.t * B.t
      let make (a : A.t) (b : B.t) : u = a, b
    end
  end
end
module V : sig
  module F (A : S) : sig
    module G (B : S) : sig type u val make : A.t -> B.t -> u end
  end
end = Impl
module W = V.F(IntM).G(StrM)
let a : V.F(IntM).G(StrM).u = W.make 1 "a"
let b : V.F(IntM).G(IntM).u = W.make 1 "a"
let c : int * string = W.make 1 "a"
let d : Impl.F(IntM).G(StrM).u = 1, "a"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon "V.F(IntM).G(IntM).u" ())
       (TCon "V.F(IntM).G(StrM).u" ())
       (Base_types_not_equal "V.F(IntM).G(IntM).u" "V.F(IntM).G(StrM).u")))
     @ t.stag:20:30-42)
    ((Unification_error
      (Type_mismatch (TTuple ((TCon int ()) (TCon string ())))
       (TCon "V.F(IntM).G(StrM).u" ()) Structural_mismatch))
     @ t.stag:21:23-35)
    |}]
;;

let%expect_test "an argument's enclosing seal still hides the module's other \
                 members from the instance"
  =
  check
    {|
module Secret : sig
  type t  val x : t  val f : int -> int  val p : ptr[int] @@ read_only
  module Pub : sig end
end = struct
  type t = int  let x = 42  let f a = a  let p = Ptr.make 1
  module Pub = struct end
end
module F (X : sig end) = struct
  let y = Secret.x  let g = Secret.f  let p2 = Secret.p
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
     @ t.stag:13:23-26)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:14:27-35)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:14:31-35)
    ((Mode_error
      ("Mode mismatch" (var m124) (axis access) (lower Read_only)
       (upper Writable)
       (lower_because
        (("the signature gives Secret.p mode read_only" t.stag:3:61-70)
         ("Secret.p is used" t.stag:10:47-55)
         ("F(Secret.Pub).p2 is used" t.stag:15:13-17)
         ("it is read from a pointer's cell, which may hold it" t.stag:15:13-19)
         ("it is dereferenced" t.stag:15:13-19)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:15:13-19)))))
     @ t.stag:15:13-19)
    |}]
;;

let%expect_test "an instance's parameters are not its members" =
  let functor_ =
    {|
module type S = sig type t  val x : t end
module A = struct type t = int  let x = 3 end
module F (O : S) = struct
  let y = O.x
  module P = O
end
module M = F (A)
module N = struct module I = F (A) end
|}
  in
  check
    (functor_
     ^ {|
let a : int = M.y
let b : int = M.P.x
let z = M.O.x
let w : M.O.t = 3
module Q = M.O
let n = N.I.O.x
let f : F(A).O.t = 3
|}
    );
  [%expect
    {|
    ((Unbound_module M.O) @ t.stag:13:8-11)
    ((Unbound_module M.O) @ t.stag:14:8-11)
    ((Unbound_module M.O) @ t.stag:15:11-14)
    ((Unbound_module N.I.O) @ t.stag:16:8-13)
    ((Unbound_module "F(A).O") @ t.stag:17:8-14)
    |}];
  check functor_;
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
    module F (O : sig
      type t
      val x : t
    end) : sig
      val y : O.t
      module P = O
    end
    module M = F(A)
    module N : sig
      module I = F(A)
    end
    |}]
;;

let%expect_test "functor applications inside expect tests and benches are \
                 checked"
  =
  check
    {|
module type S = sig type t  val x : t end
module F (O : S) = struct type u = O.t end
module Bad = struct type t = int end

let%expect_test "bypass" =
  let f (x : F(Bad).u) : int = x in
  print_int (f 42)

let%bench "bypass_bench" =
  let f (x : F(Bad).u) : int = x in
  let _ = f 42 in
  ()
|};
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:7:13-21)
    ((Functor_argument_mismatch (functor_ F) (param O)
      (error (Signature_missing (kind value) (name x))))
     @ t.stag:11:13-21)
    |}]
;;

let%expect_test "export inside functor bodies is rejected cleanly" =
  (* Unapplied functor using abstract parameter type X.t. *)
  check
    {|
module type S = sig type t  val x : t end
module F (X : S) = struct
  let f (a : X.t) : X.t = a [@@export "sym_abs"]
end
|};
  [%expect
    {|
    ((Invalid_export (symbol sym_abs)
      (reason "cannot export a binding from inside a functor"))
     @ t.stag:4:31-37)
    |}];
  (* Unapplied functor not using X.t. *)
  check
    {|
module type S = sig type t end
module F (X : S) = struct
  let f (n : int) : int = n [@@export "sym_plain"]
end
|};
  [%expect
    {|
    ((Invalid_export (symbol sym_plain)
      (reason "cannot export a binding from inside a functor"))
     @ t.stag:4:31-37)
    |}];
  (* Applied functor (once and twice): single Invalid_export, no
     Duplicate_export. *)
  check
    {|
module type S = sig type t end
module F (X : S) = struct
  let f (n : int) : int = n [@@export "sym_applied"]
end
module M1 = F (struct type t = int end)
module M2 = F (struct type t = string end)
|};
  [%expect
    {|
    ((Invalid_export (symbol sym_applied)
      (reason "cannot export a binding from inside a functor"))
     @ t.stag:4:31-37)
    |}];
  (* Nested submodule inside a functor body. *)
  check
    {|
module type S = sig type t end
module F (X : S) = struct
  module Inner = struct
    let f (n : int) : int = n [@@export "sym_nested"]
  end
end
module M = F (struct type t = int end)
|};
  [%expect
    {|
    ((Invalid_export (symbol sym_nested)
      (reason "cannot export a binding from inside a functor"))
     @ t.stag:5:33-39)
    |}];
  (* Top-level inline struct argument is NOT inside a functor body and stays
     allowed. *)
  check
    {|
module type S = sig val f : int -> int end
module F (X : S) = struct let y = X.f 1 end
module M = F (struct
  let f (n : int) : int = n [@@export "sym_top_arg"]
end)
|};
  [%expect
    {|
    module type S = sig
      val f : int -> int
    end
    module F (X : sig
      val f : int -> int
    end) : sig
      val y : int
    end
    module M : sig
      val y : int
    end
    |}]
;;
