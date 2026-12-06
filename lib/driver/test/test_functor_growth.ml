open! Import
open Source_helpers

let pair =
  {|
module type S = sig
  type t
  val x : t
end
module A = struct type t = int let x = 1 end
module Pair (O : S) = struct
  type t = O.t * O.t
  let x = (O.x, O.x)
end
|}
;;

let%expect_test "a functor applied to a growing argument naming no member of \
                 its instance terminates"
  =
  run
    (pair
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  let y = O.x
end
module FA = F (A)
let y = FA.y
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
    module Pair (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t * O.t
      val x : O.t * O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module W = Pair(O)
      module R = F(Pair(O))
      val y : O.t
    end
    module FA = F(A)
    val y : A.t
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    ("Pair(A).x" (Tuple 1 1))
    ("F(A).y" 1)
    (y 1)
    |}]
;;

let%expect_test "... with no application of the functor" =
  check
    (pair
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  let y = O.x
end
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
    module Pair (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t * O.t
      val x : O.t * O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module W = Pair(O)
      module R = F(Pair(O))
      val y : O.t
    end
    |}]
;;

let%expect_test "values of an instance cut short are an error" =
  check
    (pair
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  let y = O.x
  let z = R.R.y
end
module FA = F (A)
let z = FA.z
|}
    );
  [%expect
    {| ((Functor_instantiated_infinitely "F(Pair(Pair(A))).y") @ t.stag:16:10-15) |}]
;;

let%expect_test "a type defined through ever larger instances is nested too \
                 deeply"
  =
  check
    (pair
     ^ {|
module F (O : S) = struct
  type u = F(Pair(O)).u
  let y = O.x
end
|}
    );
  [%expect {| ((Functor_applications_too_deep 100) @ t.stag:13:11-23) |}]
;;

let%expect_test "functors applying each other to growing arguments terminate" =
  run
    (pair
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = G (W)
  let y = O.x
end
module G (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  let y = O.x
end
module FA = F (A)
let y = FA.R.y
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
    module Pair (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t * O.t
      val x : O.t * O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module W = Pair(O)
      module R = G(Pair(O))
      val y : O.t
    end
    module G (O : sig
      type t
      val x : t
    end) : sig
      module W = Pair(O)
      module R = F(Pair(O))
      val y : O.t
    end
    module FA = F(A)
    val y : A.t * int
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    ("Pair(A).x" (Tuple 1 1))
    ("Pair(Pair(A)).x" (Tuple (Tuple 1 1) (Tuple 1 1)))
    ("G(Pair(A)).y" (Tuple 1 1))
    ("F(A).y" 1)
    (y (Tuple 1 1))
    |}]
;;

let%expect_test "three functors applying each other to growing arguments \
                 terminate"
  =
  run
    (pair
     ^ {|
module F (O : S) = struct
  module R = G (O)
  let y = O.x
end
module G (O : S) = struct
  module W = Pair (O)
  module R = H (W)
  let y = O.x
end
module H (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  let y = O.x
end
module FA = F (A)
let y = FA.R.R.y
let cut = FA.R.R.R.y
|}
    );
  [%expect
    {| ((Functor_instantiated_infinitely "F(Pair(Pair(A))).y") @ t.stag:28:10-20) |}]
;;

(* [F0] applies [F1] to its parameter, and so on: each application is in an
   instance made by the one before. *)
let chain n =
  pair
  ^ String.concat
      (List.init n ~f:(fun i ->
         sprintf
           "module F%d (O : S) = struct module R = F%d (O) let y = O.x end\n"
           (n - 1 - i)
           (n - i)))
  ^ sprintf "module F%d (O : S) = struct let y = O.x end\n" n
  ^ "module M = F0 (A)\nlet y = M.R.y\n"
;;

let%expect_test "instances nested up to the limit are accepted" =
  Option.iter (typecheck (chain 99)) ~f:(fun _ -> print_endline "accepted");
  [%expect {| accepted |}]
;;

let%expect_test "instances nested beyond the limit are an error" =
  Option.iter (typecheck (chain 100)) ~f:(fun _ -> print_endline "accepted");
  [%expect {| ((Functor_applications_too_deep 100) @ t.stag:11:39-43) |}]
;;

let%expect_test "a sealed module as an argument, applied further within the \
                 functor"
  =
  run
    {|
module type S = sig
  type t
  val x : t
end
module G (O : S) = struct
  let y = O.x
end
module F (O : S) = struct
  module GO = G (O)
  let z = GO.y
end
module A = struct type t = int let x = 3 end
module V : S = A
module W = V
module FV = F (V)
module FW = F (W)
let f (a : V.t) (b : W.t) = (a, b)
let p = f FV.z FW.GO.y
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module G (O : sig
      type t
      val x : t
    end) : sig
      val y : O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module GO = G(O)
      val z : O.t
    end
    module A : sig
      type t = int
      val x : int
    end
    module V : sig
      type t
      val x : t
    end
    module W = V
    module FV = F(V)
    module FW = F(V)
    val f : V.t -> V.t -> V.t * V.t
    val p : V.t * V.t
    -- evaluated at compile time
    -- evaluated
    (A.x 3)
    ("G(V).y" 3)
    ("F(V).z" 3)
    (f <fun>)
    (p (Tuple 3 3))
    |}]
;;

let%expect_test "an instance cut short as an argument is reported once, at the \
                 application"
  =
  check
    (pair
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  type t = O.t
  let x = O.x
end
module FA = F (A)
module H (X : S) = struct let z = X.x end
module HR = H (FA.R)
let z = HR.z
module type T = sig type t end
module K (X : T) = struct type u = X.t end
module KR = K (FA.R)
let k (v : KR.u) = v
|}
    );
  [%expect {| ((Functor_argument_cut FA.R) @ t.stag:20:12-13) |}]
;;

let%expect_test "a value needing itself through an instance is a cycle" =
  check
    (pair
     ^ {|
module F (O : S) = struct
  module R = F (A)
  let v = R.v
end
module FA = F (A)
let main = FA.v
|}
    );
  check
    (pair
     ^ {|
module F (O : S) = struct
  module R = F (O)
  let v = R.v
end
module FA = F (A)
let main = FA.v
|}
    );
  check
    (pair ^ {|
module F (O : S) = struct
  module R = F (O)
  let v = R.v
end
|});
  [%expect
    {|
    ((Toplevel_initialization_cycle ("F(A).v" "F(A).v")) @ t.stag:14:10-13)
    ((Toplevel_initialization_cycle ("F(F.O).v" "F(F.O).v")) @ t.stag:14:10-13)
    ((Toplevel_initialization_cycle ("F(F.O).v" "F(F.O).v")) @ t.stag:14:10-13)
    |}]
;;

let%expect_test "a cycle in a functor's body is reported once, as its own" =
  check
    (pair
     ^ {|
module F (O : S) = struct
  let v = w
  let w = v
end
module FA = F (A)
let main = FA.v
|}
    );
  [%expect
    {| ((Toplevel_initialization_cycle (F.w F.v F.w)) @ t.stag:14:10-11) |}]
;;

let%expect_test "a sealed module of a functor's body passed on to it is cut \
                 silently"
  =
  run
    (pair
     ^ {|
module F (O : S) = struct
  module N : S = struct type t = O.t * O.t let x = (O.x, O.x) end
  module R = F (N)
  let y = O.x
end
module I = F (A)
let main = print_int I.y
|}
    );
  run
    (pair
     ^ {|
module F (O : S) = struct
  module N : S with type t = O.t * O.t = struct type t = O.t * O.t let x = (O.x, O.x) end
  module R = F (N)
  let y = O.x
end
module I = F (A)
let main = print_int I.y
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
    module Pair (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t * O.t
      val x : O.t * O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module N : sig
        type t
        val x : t
      end
      module R = F(N)
      val y : O.t
    end
    module I = F(A)
    val main : unit
    -- evaluated at compile time
    -- evaluated
    1(A.x 1)
    ("F(A).N.x" (Tuple 1 1))
    ("F(A).y" 1)
    (main "()")
    module type S = sig
      type t
      val x : t
    end
    module A : sig
      type t = int
      val x : int
    end
    module Pair (O : sig
      type t
      val x : t
    end) : sig
      type t = O.t * O.t
      val x : O.t * O.t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      module N : sig
        type t = O.t * O.t
        val x : O.t * O.t
      end
      module R = F(N)
      val y : O.t
    end
    module I = F(A)
    val main : unit
    -- evaluated at compile time
    -- evaluated
    1(A.x 1)
    ("F(A).N.x" (Tuple 1 1))
    ("F(A).y" 1)
    (main "()")
    |}]
;;

let growing =
  {|
module type S = sig
  type t
  val x : t
  val f : t -> int
end
module type G = sig val get : unit -> int end
module Pair (O : S) = struct
  type t = O.t * O.t
  let x = (O.x, O.x)
  let f p = match p with a, _ -> O.f a
end
module One = struct type t = int let x = 1 let f y = y end
|}
;;

let%expect_test "a cut instance passed on by an instance's code is reported" =
  run
    (growing
     ^ {|
module Use (X : G) = struct let h _ = X.get () end
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  module U = Use (R)
  let get _ = O.f O.x
  let g _ = U.h ()
end
module I = F (One)
let main = print_int (I.g ())
|}
    );
  [%expect {| ((Functor_argument_cut R) @ t.stag:19:13-16) |}]
;;

let%expect_test "a cut instance bound under a seal is reported once, at the \
                 binding"
  =
  run
    (growing
     ^ {|
module F (O : S) = struct
  module W = Pair (O)
  module R = F (W)
  module Rv : G = R
  let get _ = O.f O.x
  let g _ = Rv.get ()
end
module I = F (One)
let main = print_int (I.g ())
|}
    );
  [%expect {| ((Functor_argument_cut R) @ t.stag:18:9-11) |}]
;;

let%expect_test "constant-argument recursive application is order-independent" =
  (* M above F: must not false-positive as growing recursion. *)
  run
    {|
module type S = sig type t  val x : int end
module A = struct type t = int  let x = 1 end
module Pair (O : S) = struct type t = O.t * O.t  let x = Int.add O.x 1 end
module M = F (A)
module F (X : S) = struct
  module P = Pair (A)
  module R = F (P)
  let v = X.x
end
let z = M.R.v
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : int
    end
    module A : sig
      type t = int
      val x : int
    end
    module Pair (O : sig
      type t
      val x : int
    end) : sig
      type t = O.t * O.t
      val x : int
    end
    module M = F(A)
    module F (X : sig
      type t
      val x : int
    end) : sig
      module P = Pair(A)
      module R = F(Pair(A))
      val v : int
    end
    val z : int
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    ("Pair(A).x" 2)
    ("F(Pair(A)).v" 2)
    ("F(A).v" 1)
    (z 2)
    |}];
  (* M below F: same result. *)
  run
    {|
module type S = sig type t  val x : int end
module A = struct type t = int  let x = 1 end
module Pair (O : S) = struct type t = O.t * O.t  let x = Int.add O.x 1 end
module F (X : S) = struct
  module P = Pair (A)
  module R = F (P)
  let v = X.x
end
module M = F (A)
let z = M.R.v
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : int
    end
    module A : sig
      type t = int
      val x : int
    end
    module Pair (O : sig
      type t
      val x : int
    end) : sig
      type t = O.t * O.t
      val x : int
    end
    module F (X : sig
      type t
      val x : int
    end) : sig
      module P = Pair(A)
      module R = F(Pair(A))
      val v : int
    end
    module M = F(A)
    val z : int
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    ("Pair(A).x" 2)
    ("F(Pair(A)).v" 2)
    ("F(A).v" 1)
    (z 2)
    |}]
;;
