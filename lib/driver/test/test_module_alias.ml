open! Import
open Source_helpers

let%expect_test "an alias shares the aliased module's identity" =
  check
    {|
module M = struct
  type t = A | B
  type r = { x : int }
  exception E of int
  let f (t : t) = match t with A -> 1 | B -> 2
  module Sub = struct
    type u = int
    let g x = Int.add x 1
  end
end
module N = M
module S = M.Sub
let a : M.t = N.A
let b = Int.add (M.f N.B) (N.f M.A)
let c : M.r = { N.x = 1 }
let d = match N.E 1 with M.E n -> n | _ -> 0
let e : N.Sub.u = S.g 1
|};
  [%expect
    {|
    module M : sig
      type t = A | B
      type r = { x : int }
      exception E of int
      val f : t -> int
      module Sub : sig
        type u = int
        val g : int -> int
      end
    end
    module N = M
    module S = M.Sub
    val a : M.t
    val b : int
    val c : M.r
    val d : int
    val e : S.u
    |}]
;;

let%expect_test "aliases are order independent, also inside structs" =
  check
    {|
module A = struct
  module B = C.D
  let y = B.x
end
module C = struct
  module D = struct let x = 1 end
end
|};
  [%expect
    {|
    module A : sig
      module B = C.D
      val y : int
    end
    module C : sig
      module D : sig
        val x : int
      end
    end
    |}]
;;

let%expect_test "an alias of a sealed module sees only what the seal exposes" =
  check
    {|
module M : sig
  type t
  val x : t
  val show : t -> int
end = struct
  type t = int
  let x = 1
  let hidden = 2
  let show t = t
end
module N = M
let a : M.t = N.x
let b = N.show M.x
|};
  [%expect
    {|
    module M : sig
      type t
      val x : t
      val show : t -> int
    end
    module N = M
    val a : M.t
    val b : int
    |}];
  check
    {|
module M : sig type t val x : t end = struct
  type t = int
  let x = 1
  let hidden = 2
end
module N = M
let c = N.hidden
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope N.hidden)) (module_ M)) @
     t.stag:8:8-16)
    |}];
  check
    {|
module M : sig type t val x : t end = struct
  type t = int
  let x = 1
end
module N = M
let c = Int.add N.x 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.t ()) (Base_types_not_equal int M.t)))
     @ t.stag:7:16-19)
    |}];
  check
    {|
module M : sig end = struct
  module Sub = struct let x = 1 end
end
module N = M.Sub
|};
  [%expect {| ((Unbound_module M.Sub) @ t.stag:5:11-16) |}]
;;

let%expect_test "an alias inside a sealed module is hidden unless the \
                 signature has it"
  =
  check
    {|
module X : sig end = struct
  module N = M
end
module M = struct let x = 1 end
let y = X.N.x
|};
  [%expect {| ((Unbound_module X.N) @ t.stag:6:8-13) |}]
;;

let%expect_test "cycles" =
  check {|
module A = B
module B = A
|};
  [%expect {| ((Module_alias_cycle A) @ t.stag:2:11-12) |}];
  check {|
module A = A
|};
  [%expect {| ((Module_alias_cycle A) @ t.stag:2:11-12) |}];
  check {|
module A = struct
  module B = C
end
module C = A.B
let x = C.y
|};
  [%expect {| ((Module_alias_cycle A.B) @ t.stag:3:13-14) |}]
;;

let%expect_test "unbound targets" =
  check {|
module N = Nope
let x = N.y
|};
  [%expect {| ((Unbound_module Nope) @ t.stag:2:11-15) |}];
  check {|
module M = struct end
module N = M.Nope
|};
  [%expect {| ((Unbound_module M.Nope) @ t.stag:3:11-17) |}]
;;

let%expect_test "alias signature items" =
  check
    {|
module M = struct type t = int let x = 1 end
module X : sig
  module N = M
  val y : N.t
end = struct
  module N = M
  let y = 2
end
let a : int = Int.add X.N.x X.y
|};
  [%expect
    {|
    module M : sig
      type t = int
      val x : int
    end
    module X : sig
      module N = M
      val y : M.t
    end
    val a : int
    |}];
  check
    {|
module M = struct type t = int end
module O = struct type t = int end
module X : sig module N = M end = struct
  module N = O
end
|};
  [%expect
    {| ((Signature_module_alias_mismatch (name N) (expected <M>)) @ t.stag:4:15-27) |}];
  check
    {|
module M = struct type t = int end
module X : sig module N = M end = struct
  module N = struct type t = int end
end
|};
  [%expect
    {| ((Signature_module_alias_mismatch (name N) (expected <M>)) @ t.stag:3:15-27) |}];
  check
    {|
module M = struct type t = int end
module X : sig module N = M end = struct end
|};
  [%expect {| ((Signature_missing (kind module) (name N)) @ t.stag:3:22-23) |}]
;;

let%expect_test "an alias sealed by a signature" =
  check
    {|
module M = struct
  type t = int
  let x = 1
  let hidden = 2
end
module N : sig type t val x : t end = M
let y = N.x
|};
  [%expect
    {|
    module M : sig
      type t = int
      val x : int
      val hidden : int
    end
    module N : sig
      type t
      val x : t
    end
    val y : N.t
    |}];
  check
    {|
module M = struct type t = int let hidden = 2 end
module N : sig type t end = M
let y = N.hidden
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope N.hidden)) (module_ N)) @
     t.stag:4:8-16)
    |}];
  check
    {|
module M = struct type t = int end
module N : sig val x : int end = M
|};
  [%expect {| ((Signature_missing (kind value) (name x)) @ t.stag:3:19-20) |}]
;;

let%expect_test "aliases in code generated by declaration splices" =
  check
    {|
module M = struct let x = 1 end
include .~(.< struct
  module N = M
  let y = N.x
end >.)
module S = .~(.< struct
  module K = M
  let z = K.x
end >.)
let w = Int.add N.x S.K.x
|};
  [%expect
    {|
    module M : sig
      val x : int
    end
    module N = M
    val y : int
    module S : sig
      module K = M
      val z : int
    end
    val w : int
    |}]
;;

let%expect_test "a sealed alias is a fresh abstraction" =
  check
    {|
module M = struct
  type t = int
  type box['a] = Box of 'a
  let x = 1
  let mut count = 0
  let show (t : t) = t
  module Sub = struct type u = int let u = 2 end
end
module N : sig
  type t
  type box['a] = Box of 'a
  val x : t
  val mut count : int
  val show : t -> int
  module Sub : sig type u val u : u end
end = M
let a = N.show N.x
let b : N.box[int] = N.Box 1
let c : M.box[int] = M.Box 1
let set (_ : unit) = N.count <- 3
let d : N.Sub.u = N.Sub.u
|};
  [%expect
    {|
    module M : sig
      type t = int
      type box['a] = Box of 'a
      val x : int
      val mut count : int
      val show : t -> t
      module Sub : sig
        type u = int
        val u : int
      end
    end
    module N : sig
      type t
      type box['a] = Box of 'a
      val x : t
      val mut count : int
      val show : t -> int
      module Sub : sig
        type u
        val u : u
      end
    end
    val a : int
    val b : N.box[int]
    val c : M.box[int]
    val set : unit -> unit
    val d : N.Sub.u
    |}];
  check
    {|
module M = struct type t = int let x = 1 end
module N : sig type t val x : t end = M
let y = Int.add N.x 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon N.t ()) (Base_types_not_equal int N.t)))
     @ t.stag:4:16-19)
    |}];
  check
    {|
module M = struct type t = int let x = 1 end
module N : sig type t val x : t end = M
let y : M.t = N.x
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon N.t ()) (Base_types_not_equal int N.t)))
     @ t.stag:4:14-17)
    |}];
  check
    {|
module M = struct let x = 1 end
module N : sig val x : int end = M
let set (_ : unit) = N.x <- 2
|};
  [%expect {| ((Signature_immutable N.x) @ t.stag:4:21-29) |}];
  check
    {|
module M = struct module Sub = struct type u = int let u = 2 end end
module N : sig module Sub : sig type u val u : u end end = M
let y = Int.add N.Sub.u 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon N.Sub.u ())
       (Base_types_not_equal int N.Sub.u)))
     @ t.stag:4:16-23)
    |}]
;;

let%expect_test "an alias listed in a signature, of a hidden module" =
  check
    {|
module X : sig
  module N : sig val x : int end
end = struct
  module Hidden = struct let x = 1 let y = 2 end
  module N = Hidden
end
let a = X.N.x
|};
  [%expect
    {|
    module X : sig
      module N : sig
        val x : int
      end
    end
    val a : int
    |}];
  check
    {|
module X : sig
  module N : sig val x : int end
end = struct
  module Hidden = struct let x = 1 let y = 2 end
  module N = Hidden
end
let b = X.N.y
let c = X.Hidden.x
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope X.N.y)) (module_ X.N)) @
     t.stag:8:8-13)
    ((Unbound_module X.Hidden) @ t.stag:9:8-18)
    |}];
  check
    {|
module X : sig
  module N : sig val x : int end
end = struct
  module Hidden : sig end = struct let x = 1 end
  module N = Hidden
end
let a = X.N.x
|};
  [%expect
    {|
    ((Signature_missing (kind value) (name x)) @ t.stag:3:21-22)
    ((Hidden_by_signature (error (Not_in_scope X.N.x)) (module_ X.Hidden)) @
     t.stag:8:8-13)
    |}]
;;

let%expect_test "a sealed alias's variant is its own nominal type" =
  check
    {|
module M = struct type box['a] = Box of 'a end
module N : sig type box['a] = Box of 'a end = M
let c : M.box[int] = N.Box 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon M.box ((ATy (TCon int ()))))
       (TCon N.box ((ATy (TVar (Link (TCon int ()))))))
       (Base_types_not_equal M.box N.box)))
     @ t.stag:4:21-28)
    |}]
;;
