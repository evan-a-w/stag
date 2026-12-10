open! Import
open Source_helpers

let%expect_test "a functor declared in a parameter's signature is typed by it" =
  check
    {|
module type T = sig type t end
module A = struct type t = int end
module type HO = sig
  module G (Y : T) : sig
    val x : int
    val f : Y.t -> Y.t
    val p : ptr[int] @@ read_only
    val pf : 'a -> 'a with 'a : pointer_free
  end
end
module F (O : HO) = struct
  module R = O.G (A)
  let x = R.x
  let f = R.f
  let read _ = R.p.*
  let pf x = R.pf x
end
|};
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module type HO = sig
      module G (Y : sig
        type t
      end) : sig
        val x : int
        val f : Y.t -> Y.t
        val p : ptr[int] @@ read_only
        val pf : 'a -> 'a with 'a : pointer_free
      end
    end
    module F (O : sig
      module G (Y : sig
        type t
      end) : sig
        val x : int
        val f : Y.t -> Y.t
        val p : ptr[int]
        val pf : 'a -> 'a with 'a : pointer_free
      end
    end) : sig
      module R = O.G(A)
      val x : int
      val f : A.t -> A.t
      val read : 'a -> int
      val pf : 'a -> 'a with 'a : pointer_free
    end
    |}];
  check
    {|
module type T = sig type t end
module A = struct type t = int end
module type HO = sig
  module G (Y : T) : sig
    val x : int
    val f : Y.t -> Y.t
    val p : ptr[int] @@ read_only
    val pf : 'a -> 'a with 'a : pointer_free
  end
end
module F (O : HO) = struct
  module R = O.G (A)
  let bad_x : string = R.x
  let bad_f : string = R.f 3
  let bad_write _ = R.p.* <- 99
  let bad_pf (q : ptr[int]) = R.pf q
end
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:14:23-26)
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:15:23-28)
    ((Mode_error
      ("Mode mismatch" (var m92) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives F.O.G(A).p mode read_only" t.stag:8:24-33)
         ("F.O.G(A).p is used" t.stag:16:20-23)
         ("it is read from a pointer's cell, which may hold it" t.stag:16:20-25)
         ("it is dereferenced" t.stag:16:20-25)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:16:20-25)))))
     @ t.stag:16:20-25)
    ((Unification_error
      (Bound_var
       ("Has pointers"
        (because
         (("its type turned out to be ptr[int], which has pointers"
           t.stag:17:35-36)))
        (bound
         ((reason ("it is annotated 'a : pointer_free" t.stag:9:13-44))
          (instance (t.stag:17:30-34)))))))
     @ t.stag:17:30-34)
    |}]
;;

let%expect_test "an instance of a functor declared in a parameter's signature" =
  run
    {|
module type T = sig type t end
module A = struct type t = int end
module type HO = sig module G (Y : T) : sig val p : ptr[int] @@ read_only end end
module F (O : HO) = struct
  module R = O.G (A)
  let read _ = R.p.*
end
module Impl = struct module G (Y : T) = struct let p = Ptr.make 5 end end
module I = F (Impl)
let main = I.read ()
|};
  [%expect
    {|
    module type T = sig
      type t
    end
    module A : sig
      type t = int
    end
    module type HO = sig
      module G (Y : sig
        type t
      end) : sig
        val p : ptr[int] @@ read_only
      end
    end
    module F (O : sig
      module G (Y : sig
        type t
      end) : sig
        val p : ptr[int]
      end
    end) : sig
      module R = O.G(A)
      val read : 'a -> int
    end
    module Impl : sig
      module G (Y : sig
        type t
      end) : sig
        val p : ptr[int]
      end
    end
    module I = F(Impl)
    val main : int
    -- evaluated at compile time
    -- evaluated
    ("Impl.G(A).p" (Ptr 5))
    ("F(Impl).read" <fun>)
    (main 5)
    |}]
;;

let%expect_test "a parameter's values are typed by its signature" =
  check
    {|
module type S = sig
  val mut p : ptr[int] @@ read_only
  val f : 'a @ 'm -> 'a @ 'm with 'a : pointer_free
  val g : 'a -> 'a with 'a : pointer_free
end
module F (X : S) = struct
  let w _ = X.p.* <- 1
  let f (q : ptr[int]) = X.f q
  let erased _ = (.~(Stag.Code.erase .< X.p >.)).* <- 3
  let erased_f (q : ptr[int]) = .~(Stag.Code.erase .< X.g >.) q
end
|};
  [%expect
    {|
    ((Mode_error
      ("Mode mismatch" (var m78) (axis access) (lower Read_only) (upper Writable)
       (lower_because
        (("the signature gives F.X.p mode read_only" t.stag:3:26-35)
         ("F.X.p is used" t.stag:8:12-15)
         ("it is read from a pointer's cell, which may hold it" t.stag:8:12-17)
         ("it is dereferenced" t.stag:8:12-17)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:8:12-17)))))
     @ t.stag:8:12-17)
    ((Unification_error
      (Bound_var
       ("Has pointers"
        (because
         (("its type turned out to be ptr[int], which has pointers"
           t.stag:9:29-30)))
        (bound
         ((reason ("it is annotated 'a : pointer_free" t.stag:4:10-51))
          (instance (t.stag:9:25-28)))))))
     @ t.stag:9:25-28)
    ((Mode_error
      ("Mode mismatch" (var m104) (axis access) (lower Read_only)
       (upper Writable)
       (lower_because
        (("the signature gives F.X.p mode read_only" t.stag:3:26-35)
         ("F.X.p is used" t.stag:10:17-48)
         ("it is read from a pointer's cell, which may hold it" t.stag:10:17-50)
         ("it is dereferenced" t.stag:10:17-50)))
       (upper_because
        (("it is stored to, so the pointer it is reached through is writable"
          t.stag:10:17-50)))))
     @ t.stag:10:17-50)
    ((Unification_error
      (Bound_var
       ("Has pointers"
        (because
         (("its type turned out to be ptr[int], which has pointers"
           t.stag:11:62-63)))
        (bound
         ((reason ("it is annotated 'a : pointer_free" t.stag:5:10-41))
          (instance (t.stag:11:32-61)))))))
     @ t.stag:11:32-61)
    |}];
  check
    {|
module type S = sig val g : 'a -> 'a with 'a : pointer_free end
module F (X : S) = struct let g x = X.g x end
|};
  [%expect
    {|
    module type S = sig
      val g : 'a -> 'a with 'a : pointer_free
    end
    module F (X : sig
      val g : 'a -> 'a with 'a : pointer_free
    end) : sig
      val g : 'a -> 'a with 'a : pointer_free
    end
    |}]
;;

let%expect_test "a sealed alias of a module holding a functor is checked" =
  let source =
    {|
module type ORD = sig type t  val compare : t -> t -> int end
module Sealed_box : sig
  module Make (O : ORD) : sig type t  val make : O.t -> t  val get : t -> O.t end
end = struct
  module Make (O : ORD) = struct type t = O.t  let make x = x  let get x = x end
end
module type MAKER = sig
  module Make (O : ORD) : sig type t  val make : O.t -> t end
end
module Int_ord = struct type t = int  let compare (a : int) b = Int.sub a b end
|}
  in
  check
    (source
     ^ {|
module Named : MAKER = Sealed_box
module N = Named.Make (Int_ord)
let a = N.make 3
|}
    );
  [%expect
    {|
    module type ORD = sig
      type t
      val compare : t -> t -> int
    end
    module Sealed_box : sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
        val get : t -> O.t
      end
    end
    module type MAKER = sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module Int_ord : sig
      type t = int
      val compare : int -> int -> int
    end
    module Named : sig
      module Make (O : sig
        type t
        val compare : t -> t -> int
      end) : sig
        type t
        val make : O.t -> t
      end
    end
    module N = Named.Make(Int_ord)
    val a : N.t
    |}];
  check
    (source
     ^ {|
module Named : MAKER = Sealed_box
module N = Named.Make (Int_ord)
module S = Sealed_box.Make (Int_ord)
let a = N.make 3
let b : S.t = a
let c = N.get a
module Bad : sig
  module Make (O : ORD) : sig type t  val get : t -> string end
end = Sealed_box
module Leak : sig
  module Make (O : ORD) : sig type t = O.t  val make : O.t -> t end
end = Sealed_box
module Leak2 : sig
  module Make (O : ORD) : sig val make : O.t -> O.t end
end = Sealed_box
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon "Sealed_box.Make(Int_ord).t" ())
       (TCon "Named.Make(Int_ord).t" ())
       (Base_types_not_equal "Sealed_box.Make(Int_ord).t"
        "Named.Make(Int_ord).t")))
     @ t.stag:17:14-15)
    ((Hidden_by_signature (error (Not_in_scope N.get))
      (module_ "Named.Make(Int_ord)"))
     @ t.stag:18:8-13)
    ((Functor_signature_result_mismatch (name Make)
      (error
       (Signature_value_mismatch (name get) (got "Sealed_box.Make(O).t -> O.t")
        (expected "Sealed_box.Make(O).t -> string") (defined_at t.stag:4:59-77))))
     @ t.stag:20:2-63)
    ((Functor_signature_result_mismatch (name Make)
      (error (Signature_type_mismatch (name t) (defined_at t.stag:4:30-36))))
     @ t.stag:23:2-67)
    ((Functor_signature_result_mismatch (name Make)
      (error
       (Signature_value_mismatch (name make) (got "O.t -> Sealed_box.Make(O).t")
        (expected "O.t -> O.t") (defined_at t.stag:4:38-57))))
     @ t.stag:26:2-55)
    |}]
;;
