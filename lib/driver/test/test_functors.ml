open! Import
open Source_helpers

let ord =
  {|
module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = add a b
end
|}
;;

let%expect_test "a functor's body is checked with its parameter abstract" =
  check
    (ord
     ^ {|
module Bad (O : ORD) = struct
  let x : int = O.compare
  let y (a : O.t) : int = a
end
|});
  [%expect {|
    ((Unification_error
      (Type_mismatch (TCon int ())
       (TArrow (TCon Bad.O.t ()) (TArrow (TCon Bad.O.t ()) (TCon int ())))
       Structural_mismatch))
     @ t.stag:12:16-25)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon Bad.O.t ())
       (Base_types_not_equal int Bad.O.t)))
     @ t.stag:13:26-27)
    |}]
;;

let%expect_test "arguments are matched against the parameters' signatures" =
  check
    (ord
     ^ {|
module Make (O : ORD) = struct
  let max a b = O.compare a b
end
module No_compare = struct
  type t = int
end
module Wrong = struct
  type t = int
  let compare (a : int) (b : string) = 0
end
module A = Make (No_compare)
module B = Make (Wrong)
module C = Make (Int_ord) (Int_ord)
module D = Int_ord (Int_ord)
module E = Make (Missing)
|});
  [%expect {|
    ((Functor_argument_mismatch (functor_ Make) (param O)
      (error (Signature_missing (kind value) (name compare))))
     @ t.stag:21:11-15)
    ((Functor_argument_mismatch (functor_ Make) (param O)
      (error
       (Signature_value_mismatch (name compare) (got "int -> string -> int")
        (expected "int -> int -> int") (defined_at t.stag:19:2-40))))
     @ t.stag:22:11-15)
    ((Functor_arity (functor_ Make) (expected 1) (got 2)) @ t.stag:23:11-15)
    ((Not_a_functor Int_ord) @ t.stag:24:11-18)
    ((Unbound_module Missing) @ t.stag:25:11-15)
    |}]
;;
