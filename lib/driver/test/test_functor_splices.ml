open! Import
open Source_helpers

(* [gen ty] is code that tells whether [ty] is abstract: 1 if so, else "s". *)
let gen =
  {|
module type S = sig type t val n : int end
module A = struct type t = int let n = 3 end
module B = struct type t let n = 4 end
let abstract ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type.decl r with
     | None -> true
     | Some _ -> false)
  | _ -> false
let gen ty =
  match abstract ty with
  | true -> [Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1)]
  | false -> [Stag.Toplevel.let_ "x" [] (Stag.Expr.string "s")]
|}
;;

let%expect_test "a functor body's declaration splice is expanded once, for \
                 every instance"
  =
  run
    (gen
     ^ {|
module F (O : S) = struct
  include .~(gen (type O.t))
  let y = Int.add x 1
end
module M = F (A)
module N = F (B)
let main = (M.x, M.y, N.y)
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val n : int
    end
    module A : sig
      type t = int
      val n : int
    end
    module B : sig
      type t
      val n : int
    end
    val abstract : Stag.Type.t['a] -> bool
    val gen : Stag.Type.t['a] -> list[Stag.Toplevel.t]
    module F (O : sig
      type t
      val n : int
    end) : sig
      val x : int
      val y : int
    end
    module M = F(A)
    module N = F(B)
    val main : int * int * int
    -- evaluated at compile time
    (abstract <fun>)
    (gen <fun>)
    -- evaluated
    (A.n 3)
    (B.n 4)
    (abstract <fun>)
    (gen <fun>)
    ("F(A).x" 1)
    ("F(A).y" 2)
    ("F(B).x" 1)
    ("F(B).y" 2)
    (main (Tuple 1 2 2))
    |}]
;;

let%expect_test "a functor body's expression splices see its parameters' types \
                 abstract in every instance"
  =
  run
    (gen
     ^ {|
module F (O : S) = struct
  let a = .~(match abstract (type O.t) with true -> Stag.Expr.int 1 | false -> Stag.Expr.int 2)
  let b = .~(match abstract (type O.t) with true -> .<true>. | false -> .<false>.)
  let c (v : .~(Stag.Type.expr (type O.t))) : O.t = v
end
module M = F (A)
let main = (M.a, M.b, M.c 5)
|}
    );
  [%expect
    {|
    module type S = sig
      type t
      val n : int
    end
    module A : sig
      type t = int
      val n : int
    end
    module B : sig
      type t
      val n : int
    end
    val abstract : Stag.Type.t['a] -> bool
    val gen : Stag.Type.t['a] -> list[Stag.Toplevel.t]
    module F (O : sig
      type t
      val n : int
    end) : sig
      val a : int
      val b : bool
      val c : O.t -> O.t
    end
    module M = F(A)
    val main : int * bool * A.t
    -- evaluated at compile time
    (abstract <fun>)
    -- evaluated
    (A.n 3)
    (B.n 4)
    (abstract <fun>)
    (gen <fun>)
    ("F(A).a" 1)
    ("F(A).b" true)
    ("F(A).c" <fun>)
    (main (Tuple 1 true 5))
    |}]
;;

let%expect_test "a functor body's splice can't use its parameters' values" =
  run
    (gen
     ^ {|
module F (O : S) = struct
  let x = .~(Stag.Expr.int O.n)
  include .~([Stag.Toplevel.let_ "y" [] (Stag.Expr.int O.n)])
end
module M = F (A)
|}
    );
  [%expect
    {|
    ((Compile_time_use_of_param O) @ t.stag:18:27-30)
    ((Compile_time_use_of_param O) @ t.stag:19:55-58)
    |}]
;;
