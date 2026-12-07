open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a module type's own name in it is the enclosing module's" =
  show
    {|
module type S = sig val x : int end
module B = struct module type S = S end
module C : B.S = struct let x = 1 end
module D : B.S = struct let y = 1 end
|};
  [%expect {| The value x of the signature is not defined by the module |}];
  show
    {|
module type S = sig val x : int end
module B : sig module type S = S end = struct module type S = S end
module C : B.S = struct let x = 1 end
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module B : sig
      module type S = sig
        val x : int
      end
    end
    module C : sig
      val x : int
    end
    |}];
  show {|
module B = struct module type S = S end
|};
  [%expect {| Unbound module type S |}]
;;

let%expect_test "self-references nested in signatures" =
  show
    {|
module type S = sig val x : int end
module type T = sig module type S = S module type U = S end
module B : T = struct
  module type S = sig val x : int end
  module type U = sig val x : int end
end
module C : B.U = struct let x = 1 end
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module type T = sig
      module type S = sig
        val x : int
      end
      module type U = sig
        val x : int
      end
    end
    module B : sig
      module type S = sig
        val x : int
      end
      module type U = sig
        val x : int
      end
    end
    module C : sig
      val x : int
    end
    |}];
  show
    {|
module type S = sig val x : int end
module B : sig
  module type S = S
  module M : S
end = struct
  module type S = S
  module M = struct let x = 1 end
end
let y = B.M.x
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module B : sig
      module type S = sig
        val x : int
      end
      module M : sig
        val x : int
      end
    end
    val y : int
    |}]
;;

let%expect_test "with module of a module type naming itself" =
  show
    {|
module type S = sig type t end
module Kk = struct type t = int end
module B = struct
  module type S = sig module K : S end with module K = Kk
end
module C : B.S = struct module K = Kk end
let f (x : C.K.t) : int = x
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module Kk : sig
      type t = int
    end
    module B : sig
      module type S = sig
        module K : sig
          type t = Kk.t
        end
      end
    end
    module C : sig
      module K : sig
        type t = Kk.t
      end
    end
    val f : C.K.t @ _ -> int @ _
    |}]
;;

let%expect_test "a signature's module types name its earlier ones" =
  show
    {|
module M : sig
  type a
  module type S = sig type t val x : t val y : a end
  module type U = S
  module N : S with type t = int
  include S
  module type W = S with type t = a
  module I : sig module J : U end
end = struct
  type a = int
  module type S = sig type t val x : t val y : a end
  module type U = S
  module N = struct type t = int let x = 1 let y = 2 end
  type t = int
  let x = 3
  let y = 4
  module type W = sig type t = a val x : t val y : a end
  module I = struct module J = struct type t = int let x = 5 let y = 6 end end
end
let n : int = M.N.x
let i : M.I.J.t = M.I.J.x
let wrong : int = M.I.J.x
|};
  [%expect
    {| This expression has type M.I.J.t but an expression was expected of type int |}];
  (* A module type sees only those before it: a later one, or itself, is the
     enclosing scope's. *)
  show
    {|
module type S = sig val outer : int end
module M : sig
  module N : S
  module type S = sig val inner : int end
  module type T = S
end = struct
  module N = struct let outer = 1 end
  module type S = sig val inner : int end
  module type T = sig val inner : int end
end
|};
  [%expect
    {|
    module type S = sig
      val outer : int
    end
    module M : sig
      module N : sig
        val outer : int
      end
      module type S = sig
        val inner : int
      end
      module type T = sig
        val inner : int
      end
    end
    |}]
;;

let%expect_test "a module type defined in terms of itself" =
  show
    {|
module M = struct module type S = sig module N : M.S end end
module U : M.S = struct module N = struct end end
|};
  [%expect
    {|
    Unbound module type M.S
    The module type M.S is defined in terms of itself
    |}];
  show
    {|
module M = struct module type F = functor (X : sig end) -> M.F end
module U : sig module H : M.F end = struct module H (X : sig end) = struct end end
|};
  [%expect
    {|
    Unbound module type M.F
    The module type M.F is defined in terms of itself
    |}];
  show
    {|
module M = struct
  module type F = functor (X : sig end) -> M.G
  module type G = functor (Y : sig end) -> M.F
end
module U : sig module H : M.G end = struct module H (X : sig end) (Y : sig end) = struct end end
|};
  [%expect
    {|
    Unbound module type M.G
    The module type M.G is defined in terms of itself
    |}]
;;
