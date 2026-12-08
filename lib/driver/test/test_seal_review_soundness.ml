open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a weakly polymorphic value doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val id : 'a -> 'a @@ nonportable
end = struct
  let id =
    let mut c = Nil in
    fun x -> (match c with [y] -> (c <- [x]; y) | _ -> (c <- [x]; x))
end
let a = M.id 1
let b = M.id "s"
|};
  [%expect
    {| The value id has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}]
;;

let%expect_test "a let mut's weak type doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val r : list['a] @@ portable
  val set_any : 'a -> unit
end = struct
  let mut r = Nil
  let set_any x = r <- [x]
end
|};
  [%expect
    {|
    The value r has type list['_a], which is not as general as the type list['a] of the signature
    This is nonportable, because M.r is mutable (at t.stag:3:2-30), but must be at most portable, because the signature gives r mode portable (the value's mode needs no modality) (at t.stag:3:22-30)
    The value set_any has type '_a -> unit, which is not as general as the type 'a -> unit of the signature
    |}];
  show
    {|
module M : sig
  val r : list[int]
  val set : int -> unit
end = struct
  let mut r = Nil
  let set x = r <- [x]
end
let a : list[int] = M.r
|};
  [%expect
    {|
    module M : sig
      val r : list[int]
      val set : int -> unit
    end
    val a : list[int]
    |}]
;;

let%expect_test "val mut types are monomorphic" =
  show
    {|
module M : sig
  val mut f : 'a -> 'a
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
let s = M.f "s"
|};
  [%expect
    {| The value f has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}];
  show
    {|
module M : sig
  val mut f : int -> int
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
|};
  [%expect
    {|
    module M : sig
      val mut f : int -> int
    end
    val g : 'a @ _ -> unit @ _
    |}]
;;

let%expect_test "reflection shows a sealed manifest type as its signature does" =
  Source_helpers.run
    ~eval:false
    {|[@@@warning "-non-exhaustive"]
let head ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> r
let name (e : Stag.Type_expr.t) =
  match e with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> Stag.Type_ref.name r
  | _ -> "other"
let kind (d : Stag.Type.Decl.t) = d.kind
let show ty =
  match Stag.Type.decl (head ty) with
  | None -> "abstract"
  | Some d ->
    (match kind d with
     | Stag.Type.Kind.Alias e -> name e
     | _ -> "declared")
module O : sig
  module P : sig type q end
  type pq = P.q
  type r = { f : P.q }
  val inside : string
end = struct
  module P = struct type q = list[string] end
  type pq = list[string]
  type r = { f : list[string] }
  let inside = .~(Stag.Expr.string (show (type pq)))
end
let pq = .~(Stag.Expr.string (show (type O.pq)))
let q = .~(Stag.Expr.string (show (type O.P.q)))
let field =
  .~(match Stag.Type.decl (head (type O.r)) with
     | Some { kind = Stag.Type.Kind.Record [(_, e)]; _ } ->
       Stag.Expr.string (name e)
     | _ -> Stag.Expr.string "none")
let shown = (O.inside, pq, q, field)
include .~(let _ = shown in Nil)
|};
  [%expect
    {|
    val head : Stag.Type.t['a] -> Stag.Type_ref.t
    val name : Stag.Type_expr.t -> string
    val kind : Stag.Type.Decl.t -> Stag.Type.Kind.t
    val show : Stag.Type.t['a] -> string
    module O : sig
      module P : sig
        type q
      end
      type pq = P.q
      type r = { f : P.q }
      val inside : string
    end
    val pq : string
    val q : string
    val field : string
    val shown : string * string * string * string
    -- evaluated at compile time
    (head <fun>)
    (name <fun>)
    (kind <fun>)
    (show <fun>)
    (O.inside (String list))
    (pq (String q))
    (q (String abstract))
    (field (String q))
    (shown (Tuple (String list) (String q) (String abstract) (String q)))
    |}]
;;

let check = Source_helpers.check

let%expect_test "a signature's module implemented by an alias of a module \
                 outside the seal is abstract"
  =
  let m =
    {|
module Outside = struct
  type t = int
  let mk (x : int) : t = x
end
module M : sig
  module J : sig
    type t
    val mk : int -> t
  end
end = struct
  module J = Outside
  let inside : J.t = 5
end
|}
  in
  check m;
  [%expect
    {|
    module Outside : sig
      type t = int
      val mk : int -> t
    end
    module M : sig
      module J : sig
        type t
        val mk : int -> t
      end
    end
    |}];
  check (m ^ "let forged : M.J.t = 5\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon M.J.t ()) (TCon int ())
       (Base_types_not_equal M.J.t int)))
     @ t.stag:15:21-22)
    |}];
  check (m ^ "let leak (x : M.J.t) : Outside.t = x\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.J.t ())
       (Base_types_not_equal int M.J.t)))
     @ t.stag:15:35-36)
    |}];
  check (m ^ "let made : M.J.t = M.J.mk 5\n");
  [%expect
    {|
    module Outside : sig
      type t = int
      val mk : int -> t
    end
    module M : sig
      module J : sig
        type t
        val mk : int -> t
      end
    end
    val made : M.J.t
    |}]
;;

let%expect_test "two signature modules describing one module keep their own \
                 abstraction"
  =
  let m =
    {|
module M : sig
  module I : sig
    type t
    val mk : int -> t
  end
  module J : sig
    type t = int
    val mk : int -> t
  end
end = struct
  module I = struct
    type t = int
    let mk x = x
  end
  module J = I
end
|}
  in
  check m;
  [%expect
    {|
    module M : sig
      module I : sig
        type t
        val mk : int -> t
      end
      module J : sig
        type t = int
        val mk : int -> t
      end
    end
    |}];
  check (m ^ "let leak (x : M.I.t) : int = x\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:18:29-30)
    |}];
  check (m ^ "let ok (x : M.J.t) : int = x\nlet j : int = M.J.mk 1\n");
  [%expect
    {|
    module M : sig
      module I : sig
        type t
        val mk : int -> t
      end
      module J : sig
        type t = int
        val mk : int -> t
      end
    end
    val ok : M.J.t -> int
    val j : int
    |}];
  check (m ^ "let i : int = M.I.mk 1\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:18:14-22)
    |}]
;;

let%expect_test "a signature's module equal to a sibling's abstract type" =
  let m =
    {|
module type S = sig
  type t
  val zero : t
end
module M : sig
  module A : S
  module B : S with type t = A.t
end = struct
  module A = struct
    type t = int
    let zero = 0
  end
  module B = A
end
|}
  in
  check m;
  [%expect
    {|
    module type S = sig
      type t
      val zero : t
    end
    module M : sig
      module A : sig
        type t
        val zero : t
      end
      module B : sig
        type t = A.t
        val zero : t
      end
    end
    |}];
  check (m ^ "let same : M.A.t = M.B.zero\nlet leak : int = M.B.zero\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.A.t ())
       (Base_types_not_equal int M.A.t)))
     @ t.stag:17:17-25)
    |}]
;;

let%expect_test "nested seals repeating a signature of an alias" =
  check
    {|
module O : sig
  module M : sig
    module I : sig type t val mk : int -> t end
    module J : sig type t = int end
  end
end = struct
  module M : sig
    module I : sig type t val mk : int -> t end
    module J : sig type t = int end
  end = struct
    module I = struct type t = int let mk (x : int) : t = x end
    module J = I
  end
end
let j : O.M.J.t = 1
let i : O.M.I.t = 1
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon O.M.I.t ()) (TCon int ())
       (Base_types_not_equal O.M.I.t int)))
     @ t.stag:17:18-19)
    |}]
;;

let%expect_test "a signature's mode variable doesn't match a weak one" =
  show
    {|
let mut keep = ""
module M : sig
  val mut cb : string @ 'm -> unit @@ nonportable
end = struct
  let mut cb = fun (x : string) -> ()
end
let set _ = M.cb <- (fun x -> keep <- x)
let leak (x @ local) = M.cb x
|};
  [%expect
    {| The value cb has type string @ '_m0 -> unit @ '_m1, which is not as general as the type string @ 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: the function types are unified) |}];
  show
    {|
module M : sig
  val cb : string @ 'm -> unit @@ nonportable
end = struct
  let mut cb = fun (x : string) -> ()
end
|};
  [%expect
    {| The value cb has type string @ '_m0 -> unit @ '_m1, which is not as general as the type string @ 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: a function is used at a type with other modes) |}];
  show
    {|
module M : sig
  val mut cb : string -> unit @@ nonportable
end = struct
  let mut cb = fun (x : string) -> ()
end
let set _ = M.cb <- (fun x -> ())
|};
  [%expect
    {|
    module M : sig
      val mut cb : string -> unit
    end
    val set : 'a @ _ -> unit @ _
    |}]
;;

let%expect_test "a val's default modality is what values computed at run time \
                 have"
  =
  show
    {|
module A : sig val n : int end = struct let mut n = 1 end
module B : sig val n : int end = struct let n = Int.add 1 2 end
module C : sig val l : list[int] end = struct let l = [1; 2] end
module D : sig val s : string end = struct let s = String.append "a" "b" end
module E : sig
  type t
  val mk : int -> t
  val d : t
end = struct
  type t = int
  let mk (x : int) : t = x
  let d = mk 5
end
|};
  [%expect
    {|
    module A : sig
      val n : int
    end
    module B : sig
      val n : int
    end
    module C : sig
      val l : list[int]
    end
    module D : sig
      val s : string
    end
    module E : sig
      type t
      val mk : int -> t
      val d : t
    end
    |}];
  show
    {|
module F : sig val n : int @@ portable end = struct let mut n = 1 end
|};
  [%expect
    {| This is nonportable, because F.n is mutable (at t.stag:2:15-38), but must be at most portable, because the signature gives n mode portable (the value's mode needs no modality) (at t.stag:2:30-38) |}];
  show
    {|
module F : sig val n : int @@ const end = struct let n = Int.add 1 2 end
module G : sig val s : string @@ portable end = struct
  let s = String.append "a" "b"
end
|};
  [%expect
    {|
    This is portable, because it applies a function (at t.stag:2:57-68), then F.n is used (at t.stag:2:15-35), but must be at most const, because the signature gives n mode const (the value's mode needs `@@ portable`) (at t.stag:2:30-35)
    This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:4:10-31), then G.s is used (at t.stag:3:15-41), but must be at most portable, because the signature gives s mode portable (the value's mode needs no modality) (at t.stag:3:33-41)
    |}]
;;

let%expect_test "an exception exported through views takes the same arguments \
                 through each"
  =
  check
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module I = struct type a = int let x = 1 exception E of a end
  module J = I
end
|};
  [%expect
    {|
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    |}];
  check
    {|
module M : sig
  module I : sig type a = int exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module I = struct type a = int exception E of a end
  module J = I
end
module W = struct
  module P = struct type t = int exception F of t end
  module Q : sig type t = int exception F of t end = P
  module R : sig type t exception F of t end = P
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type a = int
        exception E of a
      end
      module J : sig
        type a = int
        exception E of a
      end
    end
    module W : sig
      module P : sig
        type t = int
        exception F of t
      end
      module Q : sig
        type t = int
        exception F of t
      end
      module R : sig
        type t
        exception F of t
      end
    end
    |}]
;;

let agree source =
  Option.iter
    (Source_helpers.typecheck source)
    ~f:(fun (_ : Source_helpers.t) -> print_endline "ok")
;;

let%expect_test "an exception's views compare records, variants, code types \
                 and declarations' row and mode parameters by their entries"
  =
  let views arg ~decls =
    sprintf
      {|
module M : sig
  module I : sig %s exception E of %s end
  module J : sig %s exception E of %s end
end = struct
  module I = struct %s exception E of %s end
  module J = I
end
|}
      decls
      arg
      decls
      arg
      decls
      arg
  in
  agree (views "{`x : int}" ~decls:"");
  agree (views "[`A | `B]" ~decls:"");
  agree (views "<int>{}" ~decls:"");
  agree (views "{`y : int; `x : string}" ~decls:"");
  agree (views "t" ~decls:"type t = { x : int }");
  agree (views "t[{`x : int}]" ~decls:"type t[{..'r}] = A of {`a : int; ..'r}");
  agree
    (views "t[int, portable]" ~decls:"type t['a, 'm : mode] = A of 'a @@ 'm");
  [%expect {|
    ok
    ok
    ok
    ok
    ok
    ok
    ok
    |}];
  (* The same, with an abstract type in a record, is still a conversion. *)
  agree
    {|
module M : sig
  module I : sig type a exception E of {`x : a} end
  module J : sig type a = int exception E of {`x : a} end
end = struct
  module I = struct type a = int exception E of {`x : a} end
  module J = I
end
|};
  [%expect
    {|
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    |}]
;;

let%expect_test "an exception's views are checked from every enclosing module" =
  agree
    {|
module Outer : sig val x : int end = struct
  module M : sig
    module I : sig type a val x : a exception E of a end
    module J : sig type a = int exception E of a end
  end = struct
    module I = struct type a = int let x = 1 exception E of a end
    module J = I
  end
  let x = 1
end
|};
  [%expect
    {|
    ((Exception_views_differ (name Outer.M.J.E) (other Outer.M.I.E)
      (viewpoint Outer) (described true))
     @ t.stag:5:42-43)
    |}]
;;

let%expect_test "a type's parameters stay distinct past the third" =
  show
    {|
module M : sig
  type t['a, 'b, 'c, 'd] = 'a * 'b * 'c * 'd
  val make : 'a -> 'b -> 'c -> t['a, 'b, 'c, 'd]
end = struct
  type t['a, 'b, 'c, 'd] = 'a * 'b * 'c * 'a
  let make a b c = (a, b, c, a)
end
let coerce (x : 'a) : 'd = match M.make x 0 0 with (_, _, _, d) -> d
|};
  [%expect {| The type t does not match its declaration in the signature |}];
  show
    {|
module M : sig
  type t['a, 'b, 'c, 'd, 'e] = 'a * 'b * 'c * 'd * 'e
end = struct
  type t['a, 'b, 'c, 'd, 'e] = 'a * 'b * 'c * 'd * 'b
end
|};
  [%expect {| The type t does not match its declaration in the signature |}]
;;

let%expect_test "type variables in records, variants and rows stay general" =
  show
    {|
module M : sig
  val make : 'a -> {`x : 'b}
end = struct
  let make a = {`x = a}
end
|};
  [%expect
    {| The value make has type 'a -> {`x : 'a}, which is not as general as the type 'a -> {`x : 'b} of the signature |}];
  show
    {|
module M : sig
  val make : 'a -> [`A of 'b]
end = struct
  let make a = `A a
end
|};
  [%expect
    {| The value make has type 'a -> [`A of 'a; ..'b], which is not as general as the type 'a -> [`A of 'b] of the signature |}];
  show
    {|
module M : sig
  val f : {..'r} -> {..'s}
end = struct
  let f r = r
end
|};
  [%expect
    {| The value f has type 'a -> 'a, which is not as general as the type {..'a} -> {..'b} of the signature |}];
  show
    {|
module M : sig
  val f : {`x : 'a; `y : 'b} -> 'a
end = struct
  let f r = r.`x
end
|};
  [%expect
    {|
    module M : sig
      val f : {`x : 'a; `y : 'b} -> 'a
    end
    |}]
;;

let%expect_test "a weak mode within a record or code doesn't match a \
                 signature's"
  =
  show
    {|
module M : sig
  val cb : {`f : string @ 'm -> unit} @@ nonportable
end = struct
  let mut cb = {`f = fun (x : string) -> ()}
end
|};
  [%expect
    {| The value cb has type {`f : string @ '_m0 -> unit @ '_m1}, which is not as general as the type {`f : string @ 'm0 -> unit} of the signature (a mode variable is constrained by an outer binding: x is passed to the function (at t.stag:5:21-43)) |}];
  show
    {|
module M : sig
  val cb : [`F of string @ 'm -> unit] @@ nonportable
end = struct
  let mut cb = `F (fun (x : string) -> ())
end
|};
  [%expect
    {| The value cb has type [`F of string @ '_m0 -> unit @ '_m1; ..'_a], which is not as general as the type [`F of string @ 'm0 -> unit] of the signature (a mode variable is constrained by an outer binding: x is passed to the function (at t.stag:5:18-42)) |}];
  show
    {|
module M : sig
  val cb : <string @ 'm -> unit>{} @@ nonportable
end = struct
  let mut cb = .< fun (x : string) -> () >.
end
|};
  [%expect
    {| The value cb has type <(string @ '_m1 -> unit @ '_m2) @ '_m0>{..'_a}, which is not as general as the type <string @ 'm0 -> unit>{} of the signature (a mode variable is constrained by an outer binding: a function is used at a type with other modes) |}]
;;

let%expect_test "a val's modality bounds a let mut's reads" =
  show
    {|
module M : sig
  val x : string @@ portable
  val flip : unit -> unit
end = struct
  let mut x = "before"
  let flip _ = x <- "after"
end
|};
  [%expect
    {| This is nonportable, because M.x is mutable (at t.stag:3:2-28), but must be at most portable, because the signature gives x mode portable (the value's mode needs `@@ static`) (at t.stag:3:20-28) |}];
  show
    {|
module M : sig
  val mut x : string @@ portable
end = struct
  let mut x = "before"
end
|};
  [%expect {|
    module M : sig
      val mut x : string
    end
    |}]
;;

let%expect_test "a signature's mode variable unified with a weak variable \
                 isn't general"
  =
  show
    {|
module M : sig
  val c : ptr[option[ptr[int] @ 'm -> unit]]
end = struct
  let c = Ptr.make None
end
|};
  [%expect
    {| The value c has type ptr[option['_a]], which is not as general as the type ptr[option[ptr[int] @ 'm0 -> unit]] of the signature |}];
  show
    {|
module M : sig
  val a : array[ptr[int] @ 'm -> unit]
end = struct
  let a = [| |]
end
|};
  [%expect
    {| The value a has type array['_a], which is not as general as the type array[ptr[int] @ 'm0 -> unit] of the signature |}];
  show
    {|
module M : sig
  val mut cb : [`F of int | `G of ptr[int] @ 'm -> unit]
end = struct
  let mut cb = `F 1
end
|};
  [%expect
    {| The value cb has type [`F of int; ..'_a], which is not as general as the type [`F of int | `G of ptr[int] @ 'm0 -> unit] of the signature |}];
  show
    {|
module M : sig
  val c : ptr[option[box[int] @ 'm -> unit]]
end = struct
  let c = Ptr.make None
end
|};
  [%expect
    {| The value c has type ptr[option['_a]], which is not as general as the type ptr[option[box[int] @ 'm0 -> unit]] of the signature |}];
  (* Modes written as points are no variables. *)
  show
    {|
module M : sig
  val c : ptr[option[ptr[int] -> unit]]
  val mut cb : [`F of int | `G of ptr[int] @ read_only -> unit]
  val a : array[box[int] @ local -> unit]
end = struct
  let c = Ptr.make None
  let mut cb = `F 1
  let a = [| |]
end
|};
  [%expect
    {|
    module M : sig
      val c : ptr[option[ptr[int] -> unit]]
      val mut cb : [`F of int | `G of ptr[int] @ read_only -> unit]
      val a : array[box[int] @ local -> unit]
    end
    |}]
;;

let%expect_test "a signature's mode variable constrained through a weak \
                 variable outside its type isn't general"
  =
  (* The weak variable is of [cell], not of [step]'s type. *)
  show
    {|
module M : sig
  val step : (ptr[int] @ 'm -> unit) -> ptr[int] @ 'm -> unit with portable <= 'm
end = struct
  let mut cell = fun (p : ptr[int]) -> ()
  let step f p = let old = cell in cell <- (fun q -> f q); old p
end
let p = Ptr.make 0
let ro : ptr[int] @ read_only = p
let main = M.step (fun (q : ptr[int]) -> q.* <- 42) p; M.step (fun _ -> ()) ro; print_int p.*
|};
  [%expect
    {| The value step has type (ptr[int] @ 'm1 -> unit @ _) @ 'm0 -> @('m2) ptr[int] @ 'm3 -> unit @ _ with stage('m0) <= stage('m2) and provenance('m0) <= provenance('m2) and 'm0 <= global and portable <= 'm1 and gc <= 'm2 and stage('m3) <= stage('m1) and provenance('m3) <= provenance('m1) and meet(locality('m3), regional) <= locality('m1) and access('m3) <= access('m1), which is not as general as the type (ptr[int] @ 'm0 -> unit) -> ptr[int] @ 'm0 -> unit with portable <= 'm0 of the signature (a mode variable is constrained by an outer binding: p is passed to the function (at t.stag:6:17-64), then p is used (at t.stag:6:63-64), then its type turned out to be ptr[int], which has pointers, then it is passed to a function (at t.stag:6:59-64)) |}];
  show
    {|
module M : sig
  val set : (box[int] @ 'm -> unit) -> unit with portable <= 'm
  val call : box[int] @ 'm -> unit
end = struct
  let mut cell = fun (b : box[int]) -> ()
  let set f = cell <- (fun b -> f b)
  let call b = cell b
end
let saved : ptr[option[box[int]]] = Ptr.make None
let make_escape _ = let b @ local = stack_ (Box.make 999) in let _ = M.call b in ()
let clobber _ = let x @ local = stack_ (Box.make 111) in let y @ local = stack_ (Box.make 222) in Int.add x.* y.*
let main = M.set (fun (b : box[int]) -> saved.* <- Some b); make_escape (); let _ = clobber () in match saved.* with None -> print_endline "none" | Some b -> print_int b.*
|};
  [%expect
    {|
    The value set has type (box[int] @ 'm1 -> unit @ _) @ 'm0 -> unit @ _ with 'm0 <= global and portable <= 'm1, which is not as general as the type (box[int] @ 'm0 -> unit) -> unit with portable <= 'm0 of the signature (a mode variable is constrained by an outer binding: b is passed to the function (at t.stag:7:22-36), then b is used (at t.stag:7:34-35), then it is passed to a function (at t.stag:7:32-35))
    The value call has type box[int] @ _ -> unit @ _, which is not as general as the type box[int] @ 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: b is passed to the function (at t.stag:8:15-21), then b is used (at t.stag:8:20-21), then its type turned out to be box[int], which has pointers, then it is passed to a function (at t.stag:8:15-21))
    |}];
  (* Strings, through an external value. *)
  show
    {|
module M : sig
  val set : (string @ 'm -> unit) -> unit with portable <= 'm
  val call : string @ 'm -> unit
end = struct
  let mut cell = fun (s : string) -> ()
  let set f = cell <- (fun s -> f s)
  let call s = cell s
end
let ext : string @ nonportable external = "hello"
let main = M.set (fun (s : string) -> print_endline s); M.call ext
|};
  [%expect
    {|
    The value set has type (string @ 'm1 -> unit @ _) @ 'm0 -> unit @ _ with 'm0 <= global and portable <= 'm1, which is not as general as the type (string @ 'm0 -> unit) -> unit with portable <= 'm0 of the signature (a mode variable is constrained by an outer binding: s is passed to the function (at t.stag:7:22-36), then s is used (at t.stag:7:34-35), then it is passed to a function (at t.stag:7:32-35))
    The value call has type string @ _ -> unit @ _, which is not as general as the type string @ 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: s is passed to the function (at t.stag:8:15-21), then s is used (at t.stag:8:20-21), then its type turned out to be string, which has pointers, then it is passed to a function (at t.stag:8:15-21))
    |}];
  (* [set] polymorphic, [call] fixed: [call]'s read_only argument reaches
     [set]'s callbacks. *)
  show
    {|
module M : sig
  val set : (ptr[int] @ 'm -> unit) -> unit with portable <= 'm
  val call : ptr[int] @ read_only -> unit
end = struct
  let mut cell = fun (p : ptr[int] @ read_only) -> ()
  let set f = cell <- (fun p -> f p)
  let call p = cell p
end
|};
  [%expect
    {| The value set has type (ptr[int] @ 'm1 -> unit @ _) @ 'm0 -> unit @ _ with 'm0 <= global and portable <= 'm1, which is not as general as the type (ptr[int] @ 'm0 -> unit) -> unit with portable <= 'm0 of the signature (a mode variable is constrained by an outer binding: p is passed to the function (at t.stag:7:22-36), then p is used (at t.stag:7:34-35), then it is passed to a function (at t.stag:7:32-35)) |}];
  (* Without the weak variable, the same shapes match. *)
  show
    {|
module M : sig
  val step : (ptr[int] @ 'm -> unit) -> ptr[int] @ 'm -> unit with portable <= 'm
  val call : ptr[int] @ read_only -> unit
end = struct
  let step f p = f p
  let mut cell = fun (p : ptr[int] @ read_only) -> ()
  let call p = cell p
end
|};
  [%expect
    {|
    module M : sig
      val step : (ptr[int] @ 'm0 -> unit) -> ptr[int] @ 'm0 -> unit with portable <= 'm0
      val call : ptr[int] @ read_only -> unit
    end
    |}]
;;
