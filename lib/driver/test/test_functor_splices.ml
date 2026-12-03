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
  if abstract ty
  then [Stag.Toplevel.let_ "x" [] (Stag.Expr.int 1)]
  else [Stag.Toplevel.let_ "x" [] (Stag.Expr.string "s")]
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
  [%expect {| |}]
;;

let%expect_test "a functor body's expression splices see its parameters' types \
                 abstract in every instance"
  =
  run
    (gen
     ^ {|
module F (O : S) = struct
  let a = .~(Stag.Expr.bool (abstract (type O.t)))
  let b = .~(if abstract (type O.t) then .<true>. else .<false>.)
  type u = .~(Stag.Type.expr (type O.t))
  let c (v : u) : O.t = v
end
module M = F (A)
let main = (M.a, M.b, M.c 5)
|}
    );
  [%expect {| |}]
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
  [%expect {| |}]
;;
