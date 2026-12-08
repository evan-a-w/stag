open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a module type's vals are checked where it is defined" =
  show {| module type S = sig val f : 'a -> 'a with ..'a : pointer_free end |};
  show {| module type S = sig val f : int with 'm <= _ end |};
  show {| module type S = sig val f : 'a -> 'a with 'b : pointer_free end |};
  show {| module type S = sig val f : list end |};
  show {| module type S = sig type t val f : t[int] end |};
  [%expect
    {|
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    The constrained variable 'b is not in the type
    The type list expects 1 argument(s), but is given 0
    The type t expects 0 argument(s), but is given 1
    |}]
;;

let%expect_test "nested and functor module types are checked too" =
  show
    {| module type T = sig module type U = sig val g : int with 'm <= _ end end |};
  show {| module type T = sig module M : sig val g : int with 'm <= _ end end |};
  show
    {| module type V = functor (X : sig val h : 'a -> 'a with 'b : pointer_free end) -> sig end |};
  show
    {| module type V = functor (X : sig end) -> sig val k : int with 'q <= _ end |};
  show
    {|
module M = struct
  module type S = sig val f : int with 'm <= _ end
end
|};
  show
    {|
module F (X : sig type t end) = struct
  module type S = sig val f : X.t[int] end
end
|};
  [%expect
    {|
    The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    The constrained variable 'b is not in the type
    The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    The type F.X.t expects 0 argument(s), but is given 1
    |}]
;;

let%expect_test "an error is shown once, however often the module type is used" =
  show
    {|
module type S = sig type t val f : t -> t with ..'a : pointer_free end
module F (X : S) = struct end
module M : S = struct type t = int let f x = x end
module N : S = struct type t = int let f x = x end
|};
  [%expect {| The constrained variable ..'a is not in the type |}]
;;

let%expect_test "well-formed module types check, and are shown as written" =
  show
    {|
module A = struct type u = int end
module type S = sig
  type t
  val f : t -> A.u
  module type N = sig val g : t end
end
module type T = S with type t = int
module type V = functor (X : S) -> sig type r = X.t val h : r end
module type W = sig include S val z : int end
module M : T = struct
  type t = int
  let f x = x
  module type N = sig val g : t end
end
|};
  [%expect
    {|
    module A : sig
      type u = int
    end
    module type S = sig
      type t
      val f : t -> A.u
      module type N = sig
        val g : t
      end
    end
    module type T = sig
      type t = int
      val f : t -> A.u
      module type N = sig
        val g : t
      end
    end
    module type V = functor (X : sig
      type t
      val f : t -> A.u
      module type N = sig
        val g : t
      end
    end) -> sig
      type r = X.t
      val h : r
    end
    module type W = sig
      type t
      val f : t -> A.u
      module type N = sig
        val g : t
      end
      val z : int
    end
    module M : sig
      type t = int
      val f : t -> A.u
      module type N = sig
        val g : t
      end
    end
    |}]
;;
