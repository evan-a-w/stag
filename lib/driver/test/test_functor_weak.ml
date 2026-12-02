open! Import
open Source_helpers

let%expect_test "each instance has its own weak variables" =
  run
    {|
module type S = sig
  type t
  val x : t
end
module F (O : S) = struct
  let mut cell = None
  let mut last = None
  let set y = cell <- Some (O.x, y)
  let push y = last <- Some y
  let is_some _ = match cell with None -> false | Some _ -> true
  let get d = match cell with None -> d | Some (_, y) -> y
  let peek d = match last with None -> d | Some y -> y
end
module A = struct type t = int let x = 1 end
module B = struct type t = string let x = "b" end
module FA = F (A)
module FB = F (B)
module V : S = A
module FV = F (V)
let keep (v : V.t) = v
let a = FA.set 42; FA.push 3; (FA.is_some (), FA.get 0, FA.peek 0)
let b = FB.set "s"; FB.push "t"; (FB.get "", FB.peek "")
let v = FV.set (5, "five"); FV.get (0, "")
let c = match FV.cell with None -> None | Some (v, _) -> Some (keep v)
|};
  [%expect
    {|
    module type S = sig
      type t
      val x : t
    end
    module F (O : sig
      type t
      val x : t
    end) : sig
      val mut cell : option[O.t * '_a]
      val mut last : option['_a]
      val set : '_a -> unit
      val push : '_a -> unit
      val is_some : 'a -> bool
      val get : '_a -> '_a
      val peek : '_a -> '_a
    end
    module A : sig
      type t = int
      val x : int
    end
    module B : sig
      type t = string
      val x : string
    end
    module FA = F(A)
    module FB = F(B)
    module V : sig
      type t
      val x : t
    end
    module FV = F(V)
    val keep : V.t -> V.t
    val a : bool * int * int
    val b : string * string
    val v : int * string
    val c : option[V.t]
    -- evaluated at compile time
    -- evaluated
    (A.x 1)
    (B.x (String b))
    ("F(A).cell" (Some (Tuple 1 42)))
    ("F(A).last" (Some 3))
    ("F(A).set" <fun>)
    ("F(A).push" <fun>)
    ("F(A).is_some" <fun>)
    ("F(A).get" <fun>)
    ("F(A).peek" <fun>)
    ("F(B).cell" (Some (Tuple (String b) (String s))))
    ("F(B).last" (Some (String t)))
    ("F(B).set" <fun>)
    ("F(B).push" <fun>)
    ("F(B).is_some" <fun>)
    ("F(B).get" <fun>)
    ("F(B).peek" <fun>)
    ("F(V).cell" (Some (Tuple 1 (Tuple 5 (String five)))))
    ("F(V).last" (None))
    ("F(V).set" <fun>)
    ("F(V).push" <fun>)
    ("F(V).is_some" <fun>)
    ("F(V).get" <fun>)
    ("F(V).peek" <fun>)
    (keep <fun>)
    (a (Tuple true 42 3))
    (b (Tuple (String s) (String t)))
    (v (Tuple 5 (String five)))
    (c (Some 1))
    |}]
;;

let%expect_test "a functor's weak variables are not fixed by its instances' \
                 uses"
  =
  check
    {|
module type S = sig
  type t
end
module F (O : S) = struct
  let mut cell = None
  let set y = cell <- Some y
end
module A = struct type t = int end
module FA = F (A)
let u = FA.set 1
|};
  [%expect
    {|
    module type S = sig
      type t
    end
    module F (O : sig
      type t
    end) : sig
      val mut cell : option['_a]
      val set : '_a -> unit
    end
    module A : sig
      type t = int
    end
    module FA = F(A)
    val u : unit
    |}]
;;

let%expect_test "an instance's weak variables are fixed by its uses" =
  check
    {|
module type S = sig
  type t
end
module F (O : S) = struct
  let mut cell = None
  let set y = cell <- Some y
end
module A = struct type t = int end
module FA = F (A)
let u = FA.set 1
let w = FA.set "s"
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon string ())
       (Base_types_not_equal int string)))
     @ t.stag:12:15-18)
    |}]
;;
