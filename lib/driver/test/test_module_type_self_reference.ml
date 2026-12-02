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
