open! Import
open Source_helpers

let%expect_test "an alias of a submodule of a sealed module keeps the seal" =
  check
    {|
module M : sig
  module I : sig
    type t
    val x : t
  end
end = struct
  module I = struct
    type t = int
    let x = 1
    let hidden = 2
    let mut m = 0
  end
end
module A = M.I
let y : int = A.x
let h = A.hidden
let set (_ : unit) = A.m <- 4
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:16:14-17)
    ((Hidden_by_signature (error (Not_in_scope A.hidden)) (module_ M.I)) @
     t.stag:17:8-16)
    ((Hidden_by_signature (error (Not_in_scope A.m)) (module_ M.I)) @
     t.stag:18:21-29)
    |}]
;;

let%expect_test "an enclosing signature can't expose what a nested seal hides" =
  check
    {|
module M : sig
  module I : sig
    type t = int
    val get : t -> int
  end
end = struct
  module I : sig
    type t
    val get : t -> int
  end = struct
    type t = int
    let get t = t
  end
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:9:4-10)) @
     t.stag:4:4-16)
    |}];
  check
    {|
module M : sig
  module I : sig
    val secret : int
    val mut x : int
  end
end = struct
  module I : sig
    val x : int
  end = struct
    let secret = 42
    let mut x = 0
  end
end
let s = M.I.secret
let set (_ : unit) = M.I.x <- 3
|};
  [%expect
    {|
    ((Signature_missing (kind value) (name secret)) @ t.stag:4:8-14)
    ((Signature_not_mutable (name x) (defined_at t.stag:9:4-15)) @ t.stag:5:4-19)
    ((Hidden_by_signature (error (Not_in_scope M.I.secret)) (module_ M.I)) @
     t.stag:15:8-18)
    ((Signature_immutable M.I.x) @ t.stag:16:21-31)
    |}]
;;

let%expect_test "an enclosing signature may restate a nested seal" =
  check
    {|
module M : sig
  module I : sig
    type t
    val make : int -> t
    val get : t -> int
  end
  val mut n : int
end = struct
  module I : sig
    type t
    val make : int -> t
    val get : t -> int
  end = struct
    type t = int
    let make x = x
    let get t = t
  end
  let mut n = 0
end
let x = M.I.get (M.I.make 1)
let set (_ : unit) = M.n <- 2
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type t
        val make : int -> t
        val get : t -> int
      end
      val mut n : int
    end
    val x : int
    val set : unit -> unit
    |}]
;;

let%expect_test "a sealed alias of a sealed module can't widen it" =
  check
    {|
module M : sig
  type t
  val make : int -> t
  val get : t -> int
end = struct
  type t = int
  let make x = x
  let get x = x
end
module N : sig val get : int -> int end = M
|};
  [%expect
    {|
    ((Signature_value_mismatch (name get) (got "M.t -> int")
      (expected "int -> int") (defined_at t.stag:5:2-20))
     @ t.stag:11:15-35)
    |}];
  check
    {|
module M : sig val x : int end = struct let mut x = 0 end
module N : sig val mut x : int end = M
let set (_ : unit) = N.x <- 5
|};
  [%expect
    {|
    ((Signature_not_mutable (name x) (defined_at t.stag:2:15-26)) @
     t.stag:3:15-30)
    ((Signature_immutable N.x) @ t.stag:4:21-29)
    |}];
  check
    {|
module M : sig
  type t
  val make : int -> t
  val get : t -> int
end = struct
  type t = int
  let make x = x
  let get x = x
end
module N : sig
  type t = M.t
  val get : t -> int
end = M
let x = N.get (M.make 1)
|};
  [%expect
    {|
    module M : sig
      type t
      val make : int -> t
      val get : t -> int
    end
    module N : sig
      type t = M.t
      val get : t -> int
    end
    val x : int
    |}]
;;

let%expect_test "an exception's arguments are as its signature gives them" =
  check
    {|
module M : sig
  type t
  exception E of t
  val raise_it : unit -> unit
end = struct
  type t = int
  exception E of int
  let raise_it (_ : unit) = raise (E 1)
end
let f (_ : unit) : int =
  match M.raise_it () with
  | () -> 0
  | exception M.E n -> n
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:14:23-24)
    |}];
  check
    {|
module M : sig
  type t
  exception E of t
end = struct
  type t = int
  exception E of int
end
|};
  [%expect
    {|
    module M : sig
      type t
      exception E of t
    end
    |}]
;;

let%expect_test "an abstract type's parameters must be of the same kinds" =
  check {|
module M : sig type t['a] end = struct type t['m : mode] = int end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:2:39-62)) @
     t.stag:2:15-25)
    |}]
;;

let%expect_test "a signature's module implemented by an alias" =
  check
    {|
module M : sig
  module I : sig
    type t
    type u = int
    val x : t
  end
end = struct
  module J = struct
    type t = int
    type u = int
    let x = 1
  end
  module I = J
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type t
        type u = int
        val x : t
      end
    end
    |}]
;;

let%expect_test "an alias implementing a signature's module keeps its types \
                 abstract"
  =
  check
    {|
module M : sig
  module I : sig
    type t
    val x : t
  end
end = struct
  module J = struct
    type t = int
    let x = 1
  end
  module I = J
end
let y : int = M.I.x
let z : M.I.t = M.I.x
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:14:14-19)
    |}]
;;

let%expect_test "mode arguments in a signature's values" =
  check
    {|
type u['m : mode] = { f : int -> int @@ 'm }
module M : sig
  val x : u[portable]
end = struct
  let x : u[portable] = { f = fun y -> y }
end
|};
  [%expect
    {|
    type u['m0 : mode] = { f : (int -> int) @@ 'm0 }
    module M : sig
      val x : u[portable]
    end
    |}]
;;

let%expect_test "a signature's alias of a sibling module" =
  check
    {|
module M : sig
  module I : sig
    type t
    val x : t
  end
  module J = I
  module K = J
end = struct
  module I = struct
    type t = int
    let x = 1
    let hidden = 2
  end
  module J = I
  module K = I
end
let a : M.I.t = M.J.x
let b : M.K.t = M.I.x
let c : int = M.K.x
let d = M.J.hidden
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:20:14-19)
    ((Hidden_by_signature (error (Not_in_scope M.J.hidden)) (module_ M.I)) @
     t.stag:21:8-18)
    |}];
  check
    {|
module M : sig
  module I : sig
    type t
    val x : t
  end
  module J = I
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module J = struct
    type t = int
    let x = 1
  end
end
|};
  [%expect
    {| ((Signature_module_alias_mismatch (name J) (expected <M.I>)) @ t.stag:7:2-14) |}]
;;
