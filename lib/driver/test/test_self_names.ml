open! Import
open Source_helpers

(* A module type's members are named relative to its [Self], which no written
   path names: where a nested signature shadows one, it is named through what
   binds the signature (the module type, the functor parameter, the functor's
   application), never by its internal id. *)

let%expect_test "a module type's shadowed type, from a nested module" =
  check
    {|
module type F7 = sig
  type t
  module N : sig type t  type u end with type u = t
end
type t = bool
module type F8 = sig
  type t
  module N : sig type t  type u  val v : u -> t end with type u = t
end
|};
  [%expect
    {|
    module type F7 = sig
      type t
      module N : sig
        type t
        type u = F7.t
      end
    end
    type t = bool
    module type F8 = sig
      type t
      module N : sig
        type t
        type u = F8.t
        val v : u -> t
      end
    end
    |}]
;;

let%expect_test "a module type's shadowed type, from a functor's result" =
  check
    {|
module type F6 = sig
  type t
  module G (Y : sig end) : sig type t  type u end with type u = t
end
module type F9 = sig
  type t
  module G (Y : sig type t  type u end with type u = t) : sig end
end
|};
  [%expect
    {|
    module type F6 = sig
      type t
      module G (Y : sig end) : sig
        type t
        type u = F6.t
      end
    end
    module type F9 = sig
      type t
      module G (Y : sig
        type t
        type u = F9.t
      end) : sig end
    end
    |}]
;;

let%expect_test "a functor result's shadowed type, from a module type in it" =
  check
    {|
module type R = sig
  module F (X : sig end) : sig
    type t
    module type K = sig type t  type u end with type u = t
  end
end
module F (X : sig end) : sig
  type t
  module N : sig type t  type u end with type u = t
end = struct
  type t = int
  module N = struct type t = bool  type u = int end
end
|};
  [%expect
    {|
    module type R = sig
      module F (X : sig end) : sig
        type t
        module type K = sig
          type t
          type u = F(X).t
        end
      end
    end
    module F (X : sig end) : sig
      type t
      module N : sig
        type t
        type u = F(X).t
      end
    end
    |}]
;;

let%expect_test "a nested module type's shadowed type" =
  check
    {|
module type Outer = sig
  module type K = sig
    type t
    module N : sig type t  type u end with type u = t
  end
end
|};
  [%expect
    {|
    module type Outer = sig
      module type K = sig
        type t
        module N : sig
          type t
          type u = K.t
        end
      end
    end
    |}]
;;

let%expect_test "an outer functor's parameter, in a nested functor's mismatch" =
  check
    {|
module type S = sig type t val x : t end
module type R = sig
  module type N = sig type q end
  module F (X : S) : sig module G (Y : N) : sig val v : Y.q -> X.t end end
end
module type R1 = sig
  module type N = sig type q end
  module F (X : S) : sig module G (Y : N) : sig val v : Y.q -> int end end
end
module P (A : R) = struct module Q : R1 = A end
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error
       (Functor_signature_result_mismatch (name G)
        (error
         (Signature_value_mismatch (name v) (got "Y.q -> X.t")
          (expected "Y.q -> int") (defined_at t.stag:5:48-66))))))
     @ t.stag:9:2-74)
    |}]
;;

let%expect_test "an outer functor's parameter, in a sealed functor's mismatch" =
  check
    {|
module type S = sig type t val x : t end
module Impl = struct
  module F (X : S) = struct
    module G (Y : sig type q end) = struct
      let v (y : Y.q) = X.x
    end
  end
end
module M : sig
  module F (X : S) : sig
    module G (Y : sig type q end) : sig val v : Y.q -> int end
  end
end = Impl
|};
  [%expect
    {|
    ((Functor_signature_result_mismatch (name F)
      (error
       (Functor_signature_result_mismatch (name G)
        (error
         (Signature_value_mismatch (name v) (got "Y.q -> X.t")
          (expected "Y.q -> int") (defined_at t.stag:6:6-27))))))
     @ t.stag:11:2-13:5)
    |}]
;;
