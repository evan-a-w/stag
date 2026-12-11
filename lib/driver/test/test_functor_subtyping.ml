open! Import
open Source_helpers

(* A signature's functor item is matched against the implementation's functor as
   OCaml does: its parameters contravariantly, its result covariantly. *)

let ord =
  {|
module type ORD = sig
  type t
  val compare : t -> t -> int
end
module type SET = sig
  type elt
  type t
  val empty : t
  val add : elt -> t -> t
  val size : t -> int
end
module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = Int.sub a b
end
|}
;;

let%expect_test "a parameter may accept more than the signature's" =
  check
    (ord
     ^ {|
module L : sig
  module Make (X : ORD) : sig
    type t
    val v : t
  end
  module Wider (X : sig type t val compare : t -> t -> int val extra : int end)
    : sig type u end
end = struct
  module Make (O : sig type t end) = struct
    type t = int
    let v = 1
  end
  module Wider (O : ORD) = struct
    type u = O.t
  end
end
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module type SET = sig
      type elt
      type t
      val empty : t
      val add : elt -> t -> t
      val size : t -> int
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module L : sig
      module Make (X : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val v : t
      end
      module Wider (X : sig
        type t
        val compare : t -> t -> int
        val extra : int
      end) : sig
        type u
      end
    end
    |}]
;;

let%expect_test "a parameter must accept all the signature's does" =
  check
    (ord
     ^ {|
module L : sig
  module Make (X : sig type t end) : sig type t end
  module Typed (X : sig type t val compare : int end) : sig end
end = struct
  module Make (O : ORD) = struct
    type t = O.t
    let c = O.compare
  end
  module Typed (O : ORD) = struct end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_param_mismatch (name Make) (param X) (impl_param O)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:19:2-51)
    ((Functor_signature_param_mismatch (name Typed) (param X) (impl_param O)
      (error
       (Signature_value_mismatch (name compare) (got int)
        (expected "X.t -> X.t -> int") (defined_at t.stag:20:31-48))))
     @ t.stag:20:2-63)
    |}]
;;

let%expect_test "the result must match the signature's, the parameters \
                 substituted"
  =
  check
    (ord
     ^ {|
module L : sig
  module Good (X : ORD) : SET with type elt = X.t
  module Wrong_elt (X : ORD) : SET with type elt = X.t
  module Missing (X : ORD) : sig val v : X.t end
  module Exposed (X : ORD) : sig type t = X.t end
end = struct
  module Good (O : ORD) = struct
    type elt = O.t
    type t = list[elt]
    let empty = Nil
    let add x s = Cons (Box.make (x, s))
    let size (_ : t) = 0
  end
  module Wrong_elt (O : ORD) = struct
    type elt = int
    type t = int
    let empty = 0
    let add (_ : int) (s : int) = s
    let size (s : int) = s
  end
  module Missing (O : ORD) = struct end
  module Exposed (O : ORD) : sig type t end = struct
    type t = O.t
  end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name Wrong_elt)
      (error (Signature_type_mismatch (name elt) (defined_at t.stag:32:4-18))))
     @ t.stag:20:2-54)
    ((Functor_signature_result_mismatch (name Missing)
      (error (Signature_missing (kind value) (name v))))
     @ t.stag:21:2-48)
    ((Functor_signature_result_mismatch (name Exposed)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:39:33-39))))
     @ t.stag:22:2-49)
    |}]
;;

let%expect_test "multi-parameter functors are matched parameter by parameter" =
  check
    (ord
     ^ {|
module type PAIR = functor (A : ORD) -> functor (B : ORD) -> sig
  val f : A.t -> B.t -> int
end
module L : sig
  module Curried : PAIR
  module Wrong_second (A : ORD) (B : sig type t end) : sig
    val f : A.t -> B.t -> int
  end
  module Swapped (A : ORD) (B : ORD) : sig
    val f : A.t -> B.t -> int
  end
  module Dependent (A : ORD) (B : sig val x : A.t end) : sig
    val y : A.t
  end
end = struct
  module Curried (P : ORD) (Q : ORD) = struct
    let f (a : P.t) (b : Q.t) = Int.add (P.compare a a) (Q.compare b b)
  end
  module Wrong_second (P : ORD) (Q : ORD) = struct
    let f (a : P.t) (b : Q.t) = Q.compare b b
  end
  module Swapped (P : ORD) (Q : ORD) = struct
    let f (a : Q.t) (b : P.t) = 0
  end
  module Dependent (P : ORD) (Q : sig val x : P.t end) = struct
    let y = Q.x
  end
end
module C = L.Curried (Int_ord) (Int_ord)
let r = C.f 1 2
|}
    );
  [%expect
    {|
    ((Functor_signature_param_mismatch (name Wrong_second) (param B)
      (impl_param Q) (error (Signature_missing (kind value) (name compare))))
     @ t.stag:23:2-25:5)
    ((Functor_signature_result_mismatch (name Swapped)
      (error
       (Signature_value_mismatch (name f) (got "B.t -> A.t -> int")
        (expected "A.t -> B.t -> int") (defined_at t.stag:40:4-33))))
     @ t.stag:26:2-28:5)
    |}]
;;

let%expect_test "through the seal, applications see the signature's functor" =
  check
    (ord
     ^ {|
module L : sig
  module Make (X : ORD) : SET with type elt = X.t
  module Narrow (X : ORD) : sig type t val v : t end
end = struct
  module Make (O : ORD) = struct
    type elt = O.t
    type t = list[elt]
    let empty = Nil
    let add x s = Cons (Box.make (x, s))
    let size (s : t) =
      match s with
      | Nil -> 0
      | Cons _ -> 1
  end
  module Narrow (O : sig type t end) = struct
    type t = int
    let v = 1
  end
end
module S = L.Make (Int_ord)
module T = L.Make (Int_ord)
let a : L.Make(Int_ord).elt = 3
let b : S.t = S.add a S.empty
let c : T.t = b
module N = L.Narrow (Int_ord)
module Anonymous = L.Narrow (struct
  type t = int
  let compare (a : int) (b : int) = 0
end)
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module type SET = sig
      type elt
      type t
      val empty : t
      val add : elt -> t -> t
      val size : t -> int
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module L : sig
      module Make (X : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type elt = X.t
        type t
        val empty : t
        val add : X.t -> t -> t
        val size : t -> int
      end
      module Narrow (X : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val v : t
      end
    end
    module S = L.Make(Int_ord)
    module T = L.Make(Int_ord)
    val a : int
    val b : S.t
    val c : S.t
    module N = L.Narrow(Int_ord)
    module Anonymous : sig
      type t
      val v : t
    end
    |}];
  (* The signature's result keeps [t] abstract, and its parameter needs
     [compare], though the implementation's doesn't. *)
  check
    (ord
     ^ {|
module L : sig
  module Narrow (X : ORD) : sig type t val v : t end
end = struct
  module Narrow (O : sig type t end) = struct
    type t = int
    let v = 1
  end
end
module N = L.Narrow (Int_ord)
let x : int = N.v
module No_compare = struct type t = int end
module M = L.Narrow (No_compare)
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon "L.Narrow(Int_ord).t" ())
       (Base_types_not_equal int "L.Narrow(Int_ord).t")))
     @ t.stag:27:14-17)
    ((Functor_argument_mismatch (functor_ L.Narrow) (param X)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:29:11-19)
    |}]
;;

let%expect_test "applications through the seal run the implementation" =
  Option.iter
    (typecheck
       (ord
        ^ {|
module L : sig
  module Make (X : ORD) : SET with type elt = X.t
end = struct
  module Make (O : ORD) = struct
    type elt = O.t
    type t = list[elt]
    let empty = Nil
    let add x s = Cons (Box.make (x, s))
    let size s =
      match s with
      | Nil -> 0
      | Cons *(_, rest) -> Int.add 1 (size rest)
  end
end
module S = L.Make (Int_ord)
let n = S.size (S.add 1 (S.add 2 S.empty))
|}
       ))
    ~f:(fun t -> eval_and_print_values t);
  [%expect
    {|
    (Int_ord.compare <fun>)
    ("L.Make(Int_ord).empty" (Nil))
    ("L.Make(Int_ord).add" <fun>)
    ("L.Make(Int_ord).size" <fun>)
    (n 2)
    |}]
;;

let%expect_test "functor items of nested modules" =
  check
    (ord
     ^ {|
module L : sig
  module Inner : sig
    type key
    module Make (X : ORD) : sig val compare : X.t -> X.t -> int val k : key end
    module Bad (X : ORD) : sig val k : key end
  end
end = struct
  module Inner = struct
    type key = int
    module Make (O : ORD) = struct
      let compare = O.compare
      let k : key = 1
    end
    module Bad (O : sig val compare : int end) = struct
      let k = 1
    end
  end
end
module M = L.Inner.Make (Int_ord)
let r = M.compare 1 2
let k : L.Inner.key = M.k
|}
    );
  [%expect
    {|
    ((Functor_signature_param_mismatch (name Bad) (param X) (impl_param O)
      (error
       (Signature_value_mismatch (name compare) (got "X.t -> X.t -> int")
        (expected int) (defined_at t.stag:4:2-29))))
     @ t.stag:22:4-46)
    |}]
;;

let%expect_test "parameters' modes and modalities are matched contravariantly" =
  check
    (ord
     ^ {|
module L : sig
  module Ok (X : sig val p : ptr[int] end) : sig end
  module Bad (X : sig val p : ptr[int] @@ read_only end) : sig end
  module Takes (X : sig val f : ptr[int] @ local -> int end) : sig end
  module Takes_bad (X : sig val f : ptr[int] -> int end) : sig end
end = struct
  module Ok (O : sig val p : ptr[int] @@ read_only end) = struct end
  module Bad (O : sig val p : ptr[int] end) = struct end
  module Takes (O : sig val f : ptr[int] -> int end) = struct end
  module Takes_bad (O : sig val f : ptr[int] @ local -> int end) = struct end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_param_mismatch (name Bad) (param X) (impl_param O)
      (error
       (Mode_error
        ("Mode mismatch" (var m120) (axis access) (lower Read_only)
         (upper Writable)
         (lower_because
          (("the signature gives X.p mode read_only" t.stag:20:42-51)
           ("X.p is given the signature's mode" t.stag:25:22-38)))
         (upper_because
          (("the signature gives p mode writable (the value's mode needs `@@ read_only`)"
            t.stag:25:30-38)))))))
     @ t.stag:20:2-66)
    ((Functor_signature_param_mismatch (name Takes_bad) (param X) (impl_param O)
      (error
       (Signature_value_mismatch (name f) (got "ptr[int] -> int")
        (expected "ptr[int] @ local -> int") (defined_at t.stag:22:28-51))))
     @ t.stag:22:2-66)
    |}]
;;

let%expect_test "an interface file's functors" =
  File_check.check_files
    [ ( "a.stag"
      , {|module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Make (O : sig type t end) = struct
  type t = list[O.t]
  let empty = Nil
end
module Wrong (O : ORD) = struct
  let c = O.compare
end|}
      )
    ; ( "a.stagi"
      , {|module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Make (X : ORD) : sig
  type t
  val empty : t
end
module Wrong (X : sig type t end) : sig end|}
      )
    ; ( "b.stag"
      , {|module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = Int.sub a b
end
module S = A.Make (Int_ord)
let e : A.Make(Int_ord).t = S.empty
let x : list[int] = S.empty|}
      )
    ];
  [%expect
    {|
    File "a.stagi", line 9, characters 0-43:
    9 | module Wrong (X : sig type t end) : sig end
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The functor Wrong does not match its declaration in the signature: its parameter O must accept every module the signature's parameter X accepts, but X does not match O's signature: The value compare of the signature is not defined by the module
    File "b.stag", line 7, characters 20-27:
    7 | let x : list[int] = S.empty
                            ^^^^^^^
    Error: This expression has type A.Make(B.Int_ord).t but an expression was expected of type list[int]
    |}]
;;

let functor_type =
  {|
module type F = functor (X : sig type t end) -> sig type u = X.t end
module type G = F
module type H = G
|}
;;

let%expect_test "a functor type named through module type aliases" =
  check
    (functor_type
     ^ {|
module Wrong_g : sig module Make : G end = struct
  module Make (X : sig type t end) = struct type u = string end
end
module Wrong_h : sig module Make : H end = struct
  module Make (X : sig type t end) = struct type u = string end
end
module Right : sig module Make : H end = struct
  module Make (X : sig type t end) = struct type u = X.t end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name Make)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:7:44-59))))
     @ t.stag:6:21-36)
    ((Functor_signature_result_mismatch (name Make)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:10:44-59))))
     @ t.stag:9:21-36)
    |}]
;;

let%expect_test "a functor type named through aliases is accepted where it fits"
  =
  check
    (functor_type
     ^ {|
module Right : sig module Make : H end = struct
  module Make (X : sig type t end) = struct type u = X.t end
end
module type In_sig = sig
  module type F2 = functor (X : sig type t end) -> sig type u = X.t end
  module type G2 = F2
  module Make : G2
end
|}
    );
  [%expect
    {|
    module type F = functor (X : sig
      type t
    end) -> sig
      type u = X.t
    end
    module type G = functor (X : sig
      type t
    end) -> sig
      type u = X.t
    end
    module type H = functor (X : sig
      type t
    end) -> sig
      type u = X.t
    end
    module Right : sig
      module Make (X : sig
        type t
      end) : sig
        type u = X.t
      end
    end
    module type In_sig = sig
      module type F2 = functor (X : sig
        type t
      end) -> sig
        type u = X.t
      end
      module type G2 = functor (X : sig
        type t
      end) -> sig
        type u = X.t
      end
      module Make (X : sig
        type t
      end) : sig
        type u = X.t
      end
    end
    |}]
;;

let%expect_test "a functor type named through aliases is not a signature" =
  check
    (functor_type
     ^ {|
module type S = sig include H end
module type In_sig = sig
  module type F2 = functor (X : sig type t end) -> sig type u = X.t end
  module type G2 = F2
  include G2
end
|}
    );
  [%expect
    {|
    ((Invalid_constraint "A functor type is not a signature") @ t.stag:6:28-29)
    ((Invalid_constraint "A functor type is not a signature") @ t.stag:10:10-12)
    |}]
;;

let%expect_test "an aliased functor type's errors are reported once, at it" =
  check
    {|
module type F = functor (X : sig type t end) -> sig type u = Nope.t end
module type G = F
module type H = G
module W : sig module Make : H  module Make2 : G end = struct
  module Make (X : sig type t end) = struct type u = int end
  module Make2 (X : sig type t end) = struct type u = int end
end
|};
  [%expect {| ((Unbound_module Nope) @ t.stag:2:61-65) |}]
;;

let%expect_test "re-sealed functors are matched by their signatures, the \
                 application's types being its own"
  =
  check
    (ord
     ^ {|
module Impl = struct
  module Make (O : ORD) = struct type t = O.t  let make x = x  let get x = x end
end
module Box : sig
  module Make (O : ORD) : sig type t  val make : O.t -> t  val get : t -> O.t end
end = Impl
module type MAKER = sig
  module Make (O : ORD) : sig type t  val make : O.t -> t end
end
module type EXPOSED = sig
  module Make (O : ORD) : sig type t = O.t  val make : O.t -> t end
end
module type NAMED = sig
  module Make (O : ORD) : sig type t = Box.Make(O).t  val get : t -> O.t end
end
module type WIDER = sig
  module Make (O : sig type t end) : sig type t  val make : O.t -> t end
end
module Fine : MAKER = Box
module Named : NAMED = Box
module Exposed : EXPOSED = Box
module Wider : WIDER = Box
module N = Named.Make (Int_ord)
let ok (x : Box.Make(Int_ord).t) : N.t = x
let leak (x : int) : Fine.Make(Int_ord).t = x
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name Make)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:22:30-36))))
     @ t.stag:28:2-67)
    ((Functor_signature_param_mismatch (name Make) (param O) (impl_param O)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:34:2-72)
    ((Unification_error
      (Type_mismatch (TCon "Fine.Make(Int_ord).t" ()) (TCon int ())
       (Base_types_not_equal "Fine.Make(Int_ord).t" int)))
     @ t.stag:42:44-45)
    |}]
;;

(* As [test_functor_seals]'s, through a functor's parameter: the signature of a
   parameter's functor whose result aliases its own parameter. *)

let aliasing_sigs =
  {|
module type S = sig type t  val x : t end
module type S2 = sig module Sub : S end
module type R0 = sig
  module F (X : S) : sig module A = X end
  module G (X : S) (Y : S) : sig module A = X end
  module H (X : S2) : sig module A = X.Sub end
  module K (X : S) : sig module B : S  module A = B end
end
|}
;;

let%expect_test "a parameter's functor's result aliasing its parameter" =
  check
    (aliasing_sigs
     ^ {|
module P (I : R0) = struct
  module M : sig
    module F (X : S) : sig module A : sig type t = X.t  val x : t end end
    module G (X : S) (Y : S) : sig module A : sig type t = X.t  val x : t end end
    module H (X : S2) : sig module A : sig type t = X.Sub.t  val x : t end end
    module K (X : S) : sig module B : S  module A : sig type t = B.t  val x : t end end
  end = I
  module N : sig
    module F (X : S) : sig module A = X end
    module H (X : S2) : sig module A = X.Sub end
  end = I
end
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
    module type R0 = sig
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
    module P (I : sig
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
    end) : sig
      module M : sig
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
      module N : sig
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
    end
    |}];
  check
    (aliasing_sigs
     ^ {|
module P (I : R0) = struct
  module Bad_f : sig
    module F (X : S) : sig module A : sig type t = int  val x : t end end
  end = I
  module Bad_g : sig
    module G (X : S) (Y : S) : sig module A : sig type t = Y.t  val x : t end end
  end = I
  module Bad_h : sig
    module H (X : S2) : sig module A : sig type t = int  val x : t end end
  end = I
  module Bad_k : sig
    module K (X : S) : sig module B : S  module A : sig type t = int  val x : t end end
  end = I
end
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:13:4-73)
    ((Functor_signature_result_mismatch (name G)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:16:4-81)
    ((Functor_signature_result_mismatch (name H)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:19:4-74)
    ((Functor_signature_result_mismatch (name K)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:22:4-87)
    |}]
;;

let%expect_test "a signature's functor whose result aliases its parameter, \
                 matched against another signature"
  =
  check
    (aliasing_sigs
     ^ {|
module type R = sig
  module F (X : S) : sig module A : sig type t = int  val x : t end end
end
module P (I : R0) = struct module M : R = I end
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:2:20-26))))
     @ t.stag:12:2-71)
    |}]
;;

(* The matched side's equations hold where the other side's types are named: a
   signature's parameter's, contravariantly, and an implementation's result's,
   covariantly. *)

let equations =
  {|
module type A = sig type u = int  val y : u end
module type B = sig type u  val y : u end
module type S = sig type t  val x : t end
|}
;;

let%expect_test "a parameter accepting more sees the signature parameter's \
                 equations"
  =
  check
    (equations
     ^ {|
module L : sig
  module H (X : A) : sig end
  module I (X : A) : sig val z : int end
end = struct
  module H (Z : B) = struct end
  module I (Z : B) = struct let z = Z.y end
end
|}
    );
  [%expect
    {|
    module type A = sig
      type u = int
      val y : u
    end
    module type B = sig
      type u
      val y : u
    end
    module type S = sig
      type t
      val x : t
    end
    module L : sig
      module H (X : sig
        type u = int
        val y : int
      end) : sig end
      module I (X : sig
        type u = int
        val y : int
      end) : sig
        val z : int
      end
    end
    |}]
;;

let%expect_test "a parameter needing more is rejected, whichever its name" =
  check
    (equations
     ^ {|
module L : sig module H (X : B) : sig val z : int end end = struct
  module H (X : A) = struct let z = X.y end
end
module M : sig module H (Z : B) : sig val z : int end end = struct
  module H (X : A) = struct let z = X.y end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_param_mismatch (name H) (param X) (impl_param X)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:3:20-26))))
     @ t.stag:6:15-53)
    ((Functor_signature_param_mismatch (name H) (param Z) (impl_param X)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:3:20-26))))
     @ t.stag:9:15-53)
    |}]
;;

let%expect_test "a result's type of the parameter is not the parameter's \
                 equation when the parameter has none"
  =
  check
    (equations
     ^ {|
module M : sig module H (Z : B) : sig val z : Z.u end end = struct
  module H (Z : B) = struct let z = Z.y end
end
module N : sig module H (X : B) : sig val z : int end end = M
module O : sig module H (X : A) : sig val z : int end end = M
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name H)
      (error
       (Signature_value_mismatch (name z) (got X.u) (expected int)
        (defined_at t.stag:6:38-49))))
     @ t.stag:9:15-53)
    |}]
;;

let%expect_test "a sealed functor re-sealed by a weaker signature, and not by \
                 a stronger one"
  =
  check
    (equations
     ^ {|
module M : sig module F (Y : S) : S with type t = int end = struct
  module F (Y : S) = struct type t = int let x = 1 end
end
module N : sig module F (Y : S) : S end = M
module P : sig module F (Y : S) : S end = struct
  module F (Y : S) = struct type t = int let x = 1 end
end
module Q : sig module F (Y : S) : S with type t = int end = P
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:4:20-26))))
     @ t.stag:13:15-53)
    |}]
;;

let%expect_test "functor items of parameters and module types" =
  check
    (equations
     ^ {|
module type FSint = functor (Y : S) -> S with type t = int
module type FS = functor (Y : S) -> S
module type FA = sig module F : FSint end
module type FB = sig module F : FS end
module type GA = sig module F (Y : S) : sig type t = int  val x : t end end
module type GB = sig module F (Y : S) : sig type t  val x : t end end
module K (X : FA) = struct end
module L : sig
  module H (X : FA) : sig end
  module I (X : GA) : sig end
end = struct
  module H (X : FB) = struct end
  module I (X : GB) = struct end
end
module M : FA = struct module F (Y : S) = struct type t = int let x = 1 end end
module N : FB = M
module J (X : FB) = struct module R = K(X) end
|}
    );
  [%expect
    {|
    ((Functor_argument_mismatch (functor_ K) (param X)
      (error
       (Functor_signature_result_mismatch (name F)
        (error (Signature_type_mismatch (name t) (defined_at t.stag:4:20-26))))))
     @ t.stag:22:38-39)
    |}]
;;

let submodule_equations =
  {|
module type A = sig module Y : sig type t = int  val v : t end  module Z = Y end
module type B = sig module Y : sig type t  val v : t end  module Z = Y end
|}
;;

let%expect_test "a parameter accepting more sees the equations of the \
                 signature parameter's submodules and their aliases"
  =
  check
    (submodule_equations
     ^ {|
module L : sig
  module H (X : A) : sig val z : int end
  module I (X : A) : sig type t = int end
  module J (X : A) : sig type t = int end
end = struct
  module H (X : B) = struct let z = X.Y.v end
  module I (X : B) = struct type t = X.Y.t end
  module J (X : B) = struct type t = X.Z.t end
end
module M : sig
  module H (X : B) : sig val z : int end
  module I (X : B) : sig type t = int end
  module J (X : B) : sig type t = int end
end = struct
  module H (X : B) = struct let z = X.Y.v end
  module I (X : B) = struct type t = X.Y.t end
  module J (X : B) = struct type t = X.Z.t end
end
|}
    );
  [%expect
    {|
    ((Functor_signature_result_mismatch (name H)
      (error
       (Signature_value_mismatch (name z) (got X.Y.t) (expected int)
        (defined_at t.stag:19:28-41))))
     @ t.stag:15:2-40)
    ((Functor_signature_result_mismatch (name I)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:20:28-42))))
     @ t.stag:16:2-41)
    ((Functor_signature_result_mismatch (name J)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:21:28-42))))
     @ t.stag:17:2-41)
    |}]
;;

let%expect_test "dependent parameters are matched by position, not by name" =
  check
    {|
module type B = sig type u  val y : u end
module D : sig
  module H (X : B) (Y : sig type w = X.u end) : sig val g : X.u -> X.u end
end = struct
  module H (X : B) (Y : sig type w end) = struct let g (y : Y.w) = y end
end
module P : sig module H (X : B) (Y : B) : sig val g : X.u -> Y.u end end =
struct
  module H (X : B) (Y : B) = struct let g (y : Y.u) = y end
end
module Q : sig module H (X : B) (Y : B) : sig val g : X.u -> X.u end end =
struct
  module H (Y : B) (X : B) = struct let g (y : X.u) = y end
end
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name H)
      (error
       (Signature_value_mismatch (name g) (got "Y.u -> Y.u")
        (expected "X.u -> Y.u") (defined_at t.stag:10:36-55))))
     @ t.stag:8:15-68)
    ((Functor_signature_result_mismatch (name H)
      (error
       (Signature_value_mismatch (name g) (got "Y.u -> Y.u")
        (expected "X.u -> X.u") (defined_at t.stag:14:36-55))))
     @ t.stag:12:15-68)
    |}]
;;

let%expect_test "higher-order functors' parameters are matched contravariantly" =
  check
    {|
module type A = sig type u = int  val y : u end
module type B = sig type u  val y : u end
module type FA = functor (X : A) -> sig val v : int end
module type FB = functor (X : B) -> sig val v : X.u end
module Unsound : sig module G (F : FA) : sig end end = struct
  module G (F : FB) = struct end
end
module Sound : sig module G (F : FB) : sig end end = struct
  module G (F : FA) = struct end
end
|};
  [%expect
    {|
    ((Functor_signature_param_mismatch (name G) (param F) (impl_param F)
      (error
       (Functor_signature_param_mismatch (name F) (param X) (impl_param X)
        (error (Signature_type_mismatch (name u) (defined_at t.stag:3:20-26))))))
     @ t.stag:6:21-48)
    |}]
;;

let%expect_test "the signature parameter's equations do not reach past a seal \
                 in the result"
  =
  check
    {|
module type A = sig type u = int  val y : u end
module type B = sig type u  val y : u end
module Sealed : sig
  module H (X : A) : sig module M : sig type t = int  val v : t end end
end = struct
  module H (X : B) = struct
    module M : sig type t  val v : t end = struct type t = X.u let v = X.y end
  end
end
module Aliased : sig
  module H (X : A) : sig module M : sig type u = int  val y : int end end
end = struct
  module H (X : B) = struct module M = X end
end
module Own : sig
  module H (X : B) : sig module M : sig type u = int end end
end = struct
  module H (X : B) = struct module M = X end
end
module Resealed : sig module H (X : A) : sig module M : A end end = struct
  module H (X : B) = struct module M : B = X end
end
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name H)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:8:19-25))))
     @ t.stag:5:2-71)
    ((Functor_signature_result_mismatch (name H)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:3:20-26))))
     @ t.stag:17:2-60)
    ((Functor_signature_result_mismatch (name H)
      (error (Signature_type_mismatch (name u) (defined_at t.stag:3:20-26))))
     @ t.stag:21:22-61)
    |}]
;;
