open! Import

let%expect_test "a sealed alias's exceptions take their arguments from its seal"
  =
  let source =
    {|
module M = struct
  type t = int
  let x = 1
  exception E of t
end
module N : sig
  type t
  val x : t
  exception E of t
end = M
let raise_n (_ : unit) = raise (N.E N.x)
let caught (e : exn) = match e with
  | N.E v -> Some v
  | _ -> None
let same (e : exn) = match e with
  | M.E v -> Some v
  | _ -> None
|}
  in
  Source_helpers.check source;
  [%expect
    {|
    module M : sig
      type t = int
      val x : int
      exception E of int
    end
    module N : sig
      type t
      val x : t
      exception E of t
    end
    val raise_n : unit -> 'a
    val caught : exn -> option[N.t]
    val same : exn -> option[int]
    |}];
  Source_helpers.check (source ^ {|
let forged (y : int) = raise (N.E y)
|});
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon N.t ()) (TCon int ()) (Base_types_not_equal N.t int)))
     @ t.stag:20:34-35)
    |}];
  (* Matching [N.E] catches [M.E]: one exception, seen through [N]'s seal. *)
  File_check.check
    ~run:true
    (source
     ^ {|
let%expect_test "caught" =
  print_endline (match raise_n () with
    | () -> "returned"
    | exception M.E n -> Int.to_string n);
  print_endline (match raise_n () with
    | () -> "returned"
    | exception N.E _ -> "N.E")
|}
    );
  [%expect
    {xxx|
    module A : sig
      module M : sig
        type t = int
        val x : int
        exception E of int
      end
      module N : sig
        type t
        val x : t
        exception E of t
      end
      val raise_n : unit -> 'a
      val caught : exn -> option[N.t]
      val same : exn -> option[int]
    end
    --- output ---
    ((name (caught @ a.stag:20:16-24))
     (mismatches (((loc a.stag:26:31-31) (expected ()) (actual  "1\
                                                               \nN.E"))))
     (error ()))
    --- corrected ---

    module M = struct
      type t = int
      let x = 1
      exception E of t
    end
    module N : sig
      type t
      val x : t
      exception E of t
    end = M
    let raise_n (_ : unit) = raise (N.E N.x)
    let caught (e : exn) = match e with
      | N.E v -> Some v
      | _ -> None
    let same (e : exn) = match e with
      | M.E v -> Some v
      | _ -> None

    let%expect_test "caught" =
      print_endline (match raise_n () with
        | () -> "returned"
        | exception M.E n -> Int.to_string n);
      print_endline (match raise_n () with
        | () -> "returned"
        | exception N.E _ -> "N.E");
        [%expect {|
          1
          N.E
          |}]
    |xxx}]
;;

let reflect =
  {|[@@@warning "-non-exhaustive"]
let head ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> r
let show ty = match Stag.Type.decl (head ty) with
  | None -> "abstract"
  | Some _ -> "declared"
|}
;;

let%expect_test "reflection sees a sealed type as its position does" =
  Source_helpers.run
    ~eval:false
    (reflect
     ^ {|
module M : sig
  type t
  type a
  type u = C | D
  val inside : string
  val inside_a : string
end = struct
  type t = A | B of int
  type a = int
  type u = C | D
  let inside = .~(Stag.Expr.string (show (type t)))
  let inside_a = .~(Stag.Expr.string (show (type a)))
end
module O : sig
  module P : sig type t end
  val sibling : string
end = struct
  module P : sig type t end = struct type t = int end
  let sibling = .~(Stag.Expr.string (show (type P.t)))
end
let outside = .~(Stag.Expr.string (show (type M.t)))
let outside_a = .~(Stag.Expr.string (show (type M.a)))
let manifest = .~(Stag.Expr.string (show (type M.u)))
let nested = .~(Stag.Expr.string (show (type O.P.t)))
let shown = (M.inside, M.inside_a, O.sibling, outside, outside_a, manifest, nested)
include .~(let _ = shown in Nil)
|}
    );
  [%expect
    {|
    val head : Stag.Type.t['a] -> Stag.Type_ref.t
    val show : Stag.Type.t['a] -> string
    module M : sig
      type t
      type a
      type u = C | D
      val inside : string
      val inside_a : string
    end
    module O : sig
      module P : sig
        type t
      end
      val sibling : string
    end
    val outside : string
    val outside_a : string
    val manifest : string
    val nested : string
    val shown : string * string * string * string * string * string * string
    -- evaluated at compile time
    (head <fun>)
    (show <fun>)
    (M.inside (String declared))
    (M.inside_a (String declared))
    (O.sibling (String abstract))
    (outside (String abstract))
    (outside_a (String abstract))
    (manifest (String declared))
    (nested (String abstract))
    (shown
     (Tuple (String declared) (String declared) (String abstract)
      (String abstract) (String abstract) (String declared) (String abstract)))
    |}]
;;

let%expect_test "deriving for a sealed abstract type" =
  File_check.check
    {|
module M : sig
  type t
end = struct
  type t = A | B of int
end
include .~(Core.Sexp.derive (type M.t))
|};
  [%expect
    {|
    File "a.stag", line 7, characters 0-39:
    7 | include .~(Core.Sexp.derive (type M.t))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This declaration splice failed at compile time: Uncaught exception Failure "Sexp.derive: t is abstract"
    File "<core>/sexp_derive.stag", line 505, characters 14-77:
    505 |     | None -> raise (derive_failure (String.append type_name " is abstract"))
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The error was raised here
    |}]
;;

let%expect_test "a hidden constructor in spliced code" =
  File_check.check
    {|
module M : sig
  type t
end = struct
  type t = A | B of int
end
include .~(Cons (Box.make ((Stag.Toplevel.let_ "x" Nil (Stag.Expr.construct "M.A" Nil), Nil))))
|};
  [%expect
    {|
    File "a.stag", line 7, characters 0-95:
    7 | include .~(Cons (Box.make ((Stag.Toplevel.let_ "x" Nil (Stag.Expr.construct "M.A" Nil), Nil))))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: In the declaration `let x` generated by this splice: Unbound constructor M.A (the signature of A.M hides it)
    Note: The generated declaration is:
      let x = M.A
    |}];
  File_check.check
    {|
module M : sig
  type t
  val mk : int -> t
end = struct
  type t = A | B of int
  let mk (n : int) = B n
end
let f (x : M.t) = match x with A -> 1 | _ -> 2
|};
  [%expect
    {|
    File "a.stag", line 9, characters 31-32:
    9 | let f (x : M.t) = match x with A -> 1 | _ -> 2
                                       ^
    Error: Unbound constructor A.M.A (the signature of A.M hides it)
    |}]
;;

let%expect_test "a generated declaration's errors show it once" =
  File_check.check
    {|
include .~(Cons (Box.make ((Stag.Toplevel.let_ "x" Nil (Stag.Expr.Tuple (Cons (Box.make ((Stag.Expr.construct "Nope" Nil, Cons (Box.make ((Stag.Expr.construct "Nope2" Nil, Nil)))))))), Nil))))
let y = 1
|};
  [%expect
    {|
    File "a.stag", line 2, characters 0-192:
    2 | include .~(Cons (Box.make ((Stag.Toplevel.let_ "x" Nil (Stag.Expr.Tuple (Cons (Box.make ((Stag.Expr.construct "Nope" Nil, Cons (Box.make ((Stag.Expr.construct "Nope2" Nil, Nil)))))))), Nil))))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: In the declaration `let x` generated by this splice: Unbound constructor Nope
    Note: The generated declaration is:
      let x = (Nope, Nope2)
    File "a.stag", line 2, characters 0-192:
    2 | include .~(Cons (Box.make ((Stag.Toplevel.let_ "x" Nil (Stag.Expr.Tuple (Cons (Box.make ((Stag.Expr.construct "Nope" Nil, Cons (Box.make ((Stag.Expr.construct "Nope2" Nil, Nil)))))))), Nil))))
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: In the declaration `let x` generated by this splice: Unbound constructor Nope2
    |}]
;;
