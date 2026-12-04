Code erased from a quote names what it refers to by canonical name. Spliced
elsewhere, those names are seen through the seals between there and their
declarations, as a path written there would be: abstract types stay
abstract, modalities apply, and hidden or immutable-in-the-signature
bindings can't be used or assigned.

  $ cat > secret.stag <<'X'
  > module Secret : sig
  >   type t
  >   val x : t
  >   val ro : ptr[int] @@ read_only
  >   val get_private_mut : unit -> int
  >   val q : <int>{}
  > end = struct
  >   type t = int
  >   let x = 42
  >   let ro = Ptr.make 0
  >   let mut private_c = 10
  >   let get_private_mut _ = private_c
  >   let q = .< (x, ro, private_c); 0 >.
  > end
  > let extract _ =
  >   match Stag.Code.erase Secret.q with
  >   | Stag.Expr.Seq *(Stag.Expr.Tuple [ Stag.Expr.Var (rx, _); Stag.Expr.Var (rro, _); Stag.Expr.Var (rc, _) ], _) -> (rx, rro, rc)
  >   | _ -> raise (Failure "unexpected")
  > let leaked_int : int = .~(match extract () with (rx, _, _) -> Stag.Expr.Var (rx, Stag.Annot.none))
  > let write_ro _ = .~(match extract () with (_, rro, _) -> Stag.Expr.Store (Ptr.make (Stag.Expr.Deref (Ptr.make (Stag.Expr.Var (rro, Stag.Annot.none))), Stag.Expr.int 999)))
  > let mutate_private _ = .~(match extract () with (_, _, rc) -> Stag.Expr.Assign (Ptr.make (rc, Stag.Expr.int 777)))
  > let main =
  >   print_int leaked_int; print_string " ";
  >   write_ro (); print_int Secret.ro.*; print_string " ";
  >   mutate_private (); print_int (Secret.get_private_mut ()); print_endline ""
  > X
  $ stag run secret.stag 2>&1 | grep Error
  Error: In the expression this splice gave: This expression has type Secret.Secret.t but an expression was expected of type int
  Error: In the expression this splice gave: This is read_only, because the signature gives Secret.Secret.ro mode read_only (at secret.stag:4:23-32), then Secret.Secret.ro is used (at secret.stag:20:17-171), then it is read from a pointer's cell, which may hold it (at secret.stag:20:17-171), then it is dereferenced (at secret.stag:20:17-171), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at secret.stag:20:17-171)
  Error: In the expression this splice gave: Unbound value Secret.Secret.private_c (the signature of Secret.Secret hides it)

One module's refs to what its signature hides, spliced by the other files.
Within the module itself, they work.

  $ cat > m.stag <<'X'
  > module S : sig
  >   type t
  >   type r
  >   type v
  >   exception Hidden_exn
  >   val q : <int>{}
  >   val code_mut : <unit>{}
  >   val get : unit -> int
  >   val refs : unit -> list[Stag.Expr.t]
  >   val types : unit -> list[Stag.Type_expr.t]
  > end = struct
  >   type t = int
  >   type r = { f : int }
  >   type v = A of int
  >   type hidden = H
  >   exception Hidden_exn
  >   exception Private_exn
  >   let helper _ = 1
  >   let mut c = 0
  >   let q = .< Int.add (helper ()) 1 >.
  >   let code_mut = .< c <- 5 >.
  >   let get _ = c
  >   let refs _ = [
  >     Stag.Code.erase .< helper () >.;
  >     Stag.Code.erase .< A 1 >.;
  >     Stag.Code.erase .< (fun (x : r) -> x.f) >.;
  >     Stag.Code.erase .< raise Private_exn >.;
  >     Stag.Code.erase .< H >.;
  >   ]
  >   let types _ = [ Stag.Type.expr (type t); Stag.Type.expr (type hidden); Stag.Type.expr (type r) ]
  >   (* Inside, the refs keep working. *)
  >   let inside : int = .~(Core.List.hd_exn (refs ()))
  > end
  > X
  $ stag check m.stag 2>&1 | grep Error
  [1]

  $ for i in 0 1 2 3 4; do
  >   echo "let x = .~(Core.List.nth_exn (M.S.refs ()) $i)" > hidden.stag
  >   stag check m.stag hidden.stag 2>&1 | grep Error
  > done
  Error: In the expression this splice gave: Unbound value M.S.helper (the signature of M.S hides it)
  Error: In the expression this splice gave: Unbound constructor M.S.A (the signature of M.S hides it)
  Error: In the expression this splice gave: Unbound record field M.S.f (the signature of M.S hides it)
  Error: In the expression this splice gave: Unbound constructor M.S.Private_exn (the signature of M.S hides it)
  Error: In the expression this splice gave: Unbound constructor M.S.H (the signature of M.S hides it)
  $ cat > hidden_type.stag <<'X'
  > let y = .~(Stag.Expr.Annotated (Ptr.make (Stag.Code.erase .< raise (Failure "no") >., { `ty = Some (Core.List.nth_exn (M.S.types ()) 1); `mode = None })))
  > X
  $ stag check m.stag hidden_type.stag 2>&1 | grep Error
  Error: In the expression this splice gave: Unbound type M.S.hidden (the signature of M.S hides it)

What the signature exposes is usable, at the signature's types.

  $ cat > exposed.stag <<'X'
  > let a = .~M.S.q
  > let main = print_int a; print_endline ""
  > X
  $ stag run m.stag exposed.stag
  2

A member exposed through an alias of a module the signature hides is
visible by that alias, as the alias's types, constructors and fields.

  $ cat > alias_al3.stag <<'X'
  > module A : sig
  >   module N : sig type t val x : t val f : t -> int exception E of t end
  > end = struct
  >   module M = struct type t = int let x = 1 let f y = y exception E of t end
  >   module N = M
  > end
  > let refs _ = [ Stag.Code.erase .< A.N.f >.; Stag.Code.erase .< raise (A.N.E A.N.x) >. ]
  > let tys _ = [ Stag.Type.expr (type A.N.t) ]
  > let g = .~(Core.List.nth_exn (refs ()) 0)
  > let h (_ : unit) : int = .~(Core.List.nth_exn (refs ()) 1)
  > let k = .~(Stag.Expr.Annotated (Ptr.make (Stag.Code.erase .< A.N.x >., { `ty = Some (Core.List.nth_exn (tys ()) 0); `mode = None })))
  > let l : int = g k
  > X
  $ stag check alias_al3.stag 2>&1 | grep Error
  [1]

  $ cat > alias_s4.stag <<'X'
  > module A : sig
  >   module N : sig
  >     type r = { f : int }  type v = C of int
  >     val mk_r : unit -> r  val mk_v : unit -> v
  >     val q_f : <int>{}  val q_c : <int>{}
  >   end
  > end = struct
  >   module M = struct
  >     type r = { f : int }  type v = C of int
  >     let mk_r _ = { f = 42 }  let mk_v _ = C 99
  >     let q_f = .< (mk_r ()).f >.
  >     let q_c = .< match mk_v () with C x -> x >.
  >   end
  >   module N = M
  > end
  > let ok_f : int = .~(Stag.Code.erase A.N.q_f)
  > let ok_c : int = .~(Stag.Code.erase A.N.q_c)
  > X
  $ stag check alias_s4.stag 2>&1 | grep Error
  [1]

A ref written through an alias names the member by that path, so of two views
of one hidden module, each ref is seen through the view it was written
through: its types, constructors and exceptions are that view's.

  $ cat > two_views.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t  val show : t -> int end
  >   module B : sig type t  val x : t  exception E of t  val show : t -> int end
  > end = struct
  >   module M = struct type t = int  let x = 42  exception E of t  let show y = y end
  >   module A = M
  >   module B = M
  > end
  > let a : Outer.A.t = .~(Stag.Code.erase .< Outer.A.x >.)
  > let b : Outer.B.t = .~(Stag.Code.erase .< Outer.B.x >.)
  > let caught : int = .~(Stag.Code.erase .< match raise (Outer.B.E Outer.B.x) with () -> 0 | exception Outer.B.E y -> Outer.B.show y >.)
  > let main = print_int (Outer.A.show a); print_int (Outer.B.show b); print_int caught; print_endline ""
  > X
  $ stag run two_views.stag
  424242

  $ cat > two_views_mixed.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t end
  >   module B : sig type t  val x : t end
  > end = struct
  >   module M = struct type t = int  let x = 42 end
  >   module A = M
  >   module B = M
  > end
  > let b : Outer.B.t = .~(Stag.Code.erase .< Outer.A.x >.)
  > X
  $ stag check two_views_mixed.stag 2>&1 | grep Error
  Error: In the expression this splice gave: This expression has type Two_views_mixed.Outer.A.t but an expression was expected of type Two_views_mixed.Outer.B.t

Code checked inside the hidden module names its members canonically, without
views. Views are not attached to values at run time, so erasing code obtained
through one of two disagreeing views leaves its refs ambiguous; typed code
(.~q, Stag.Code.run q) is unaffected because it uses its quote's viewpoint.

  $ cat > two_views_inside.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t  val q : <t>{} end
  >   module B : sig type t  val x : t  val q : <t>{} end
  > end = struct
  >   module M = struct type t = int  let x = 42  let q = .< x >. end
  >   module A = M
  >   module B = M
  > end
  > let a : Outer.A.t = .~(Stag.Code.erase Outer.B.q)
  > let b : Outer.B.t = .~(Stag.Code.erase Outer.B.q)
  > X
  $ stag check two_views_inside.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The reference to Two_views_inside.Outer.M.x, which a signature hides here, is ambiguous: the views Two_views_inside.Outer.A, Two_views_inside.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to Two_views_inside.Outer.M.x, which a signature hides here, is ambiguous: the views Two_views_inside.Outer.A, Two_views_inside.Outer.B each expose it differently, and nothing says which it is seen through

A ref written inside the sealed module through an alias still works there,
and outside through another alias of the view.

  $ cat > alias_inside.stag <<'X'
  > module Outer : sig
  >   module B : sig type t  val x : t end
  > end = struct
  >   module M = struct type t = int  let x = 42 end
  >   module B = M
  >   let r = .< B.x >.
  >   let inside : int = .~(Stag.Code.erase r)
  > end
  > module P = Outer.B
  > let o : Outer.B.t = .~(Stag.Code.erase .< P.x >.)
  > X
  $ stag check alias_inside.stag 2>&1 | grep Error
  [1]

A [let mut] the signature declares [val] can't be assigned.

  $ cat > immutable.stag <<'X'
  > module M : sig
  >   val c : int
  >   val q : <unit>{}
  > end = struct
  >   let mut c = 0
  >   let q = .< c <- 1 >.
  > end
  > let e _ = match Stag.Code.erase M.q with Stag.Expr.Assign *(r, _) -> r | _ -> raise (Failure "x")
  > let set _ = .~(Stag.Expr.Assign (Ptr.make (e (), Stag.Expr.int 5)))
  > X
  $ stag check immutable.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The variable <Immutable.M.c> is not mutable outside its module: its signature has [val], not [val mut]

Reflection sees a hidden type as abstract: [Stag.Type.decl] gives [None],
but a type exposed by an alias, as the signature gives it.

  $ cat > reflect_c2.stag <<'X'
  > module M : sig val ty : unit -> Stag.Type_expr.t end = struct
  >   type secret = { pin : int }
  >   let ty _ = Stag.Type.expr (type secret)
  > end
  > let leaked : string = .~(
  >   match M.ty () with
  >   | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
  >     (match Stag.Type.decl r with
  >      | None -> Stag.Expr.string "NONE"
  >      | Some d -> (match d.kind with Stag.Type.Kind.Record [(f, _)] -> Stag.Expr.string (Stag.Field_ref.name f) | _ -> Stag.Expr.string "OTHER"))
  >   | _ -> Stag.Expr.string "UNEXPECTED")
  > let main = print_endline leaked
  > X
  $ stag run reflect_c2.stag
  NONE

  $ cat > reflect_c.stag <<'X'
  > module A : sig
  >   module N : sig type r = { f : int } val ty : unit -> Stag.Type_expr.t end
  > end = struct
  >   module M = struct type r = { f : int } let ty _ = Stag.Type.expr (type r) end
  >   module N = M
  > end
  > let shown : string = .~(
  >   match A.N.ty () with
  >   | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
  >     (match Stag.Type.decl r with
  >      | None -> Stag.Expr.string "NONE"
  >      | Some d -> (match d.kind with Stag.Type.Kind.Record [(f, _)] -> Stag.Expr.string (Stag.Field_ref.name f) | _ -> Stag.Expr.string "OTHER"))
  >   | _ -> Stag.Expr.string "UNEXPECTED")
  > let main = print_endline shown
  > X
  $ stag run reflect_c.stag
  f

Also across a file's interface.

  $ cat > a.stagi <<'X'
  > val ty : unit -> Stag.Type_expr.t
  > X
  $ cat > a.stag <<'X'
  > type secret = { pin : int }
  > let ty _ = Stag.Type.expr (type secret)
  > X
  $ cat > b.stag <<'X'
  > let leaked : string = .~(
  >   match A.ty () with
  >   | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
  >     (match Stag.Type.decl r with
  >      | None -> Stag.Expr.string "NONE"
  >      | Some _ -> Stag.Expr.string "SOME")
  >   | _ -> Stag.Expr.string "UNEXPECTED")
  > let main = print_endline leaked
  > X
  $ stag run a.stagi a.stag b.stag
  NONE

Across files, a ref written through an alias names it by its root path too.

  $ cat > views.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t end
  >   module B : sig type t  val x : t  val show : t -> int end
  > end = struct
  >   module M = struct type t = int  let x = 7  let show y = y end
  >   module A = M
  >   module B = M
  > end
  > let q = .< Outer.B.x >.
  > X
  $ cat > user.stag <<'X'
  > let b : Views.Outer.B.t = .~(Stag.Code.erase Views.q)
  > let main = print_int (Views.Outer.B.show b); print_endline ""
  > X
  $ stag run views.stag user.stag
  7

When two views disagree (one declares [c] immutable, the other mutable; each
has its own abstract [t]), erasing code quoted inside the hidden module is
rejected as ambiguous regardless of which view it was obtained through or
signature order. Typed code (`.~q`, `Stag.Code.run q`) uses its quote's
viewpoint and is unaffected.

  $ cat > two_views_order.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val c : int  val x : t end
  >   module B : sig
  >     type t  val mut c : int  val x : t
  >     val q : <unit>{}  val qx : <t>{}  val get : unit -> int  val show : t -> int
  >   end
  > end = struct
  >   module M = struct
  >     type t = int  let mut c = 0  let x = 42
  >     let q = .< c <- 5 >.  let qx = .< x >.  let get _ = c  let show y = y
  >   end
  >   module A = M
  >   module B = M
  > end
  > let set _ = .~(Stag.Code.erase Outer.B.q)
  > let b : Outer.B.t = .~(Stag.Code.erase Outer.B.qx)
  > X
  $ stag check two_views_order.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The reference to Two_views_order.Outer.M.c, which a signature hides here, is ambiguous: the views Two_views_order.Outer.A, Two_views_order.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to Two_views_order.Outer.M.x, which a signature hides here, is ambiguous: the views Two_views_order.Outer.A, Two_views_order.Outer.B each expose it differently, and nothing says which it is seen through

  $ cat > two_views_order_a.stag <<'X'
  > module Outer : sig
  >   module A : sig val c : int  val q : <unit>{} end
  >   module B : sig val mut c : int  val q : <unit>{} end
  > end = struct
  >   module M = struct let mut c = 0  let q = .< c <- 5 >. end
  >   module A = M
  >   module B = M
  > end
  > let set _ = .~(Stag.Code.erase Outer.A.q)
  > X
  $ stag check two_views_order_a.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The reference to Two_views_order_a.Outer.M.c, which a signature hides here, is ambiguous: the views Two_views_order_a.Outer.A, Two_views_order_a.Outer.B each expose it differently, and nothing says which it is seen through

  $ cat > two_views_typed.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val c : int  val x : t end
  >   module B : sig
  >     type t  val mut c : int  val x : t
  >     val q : <unit>{}  val qx : <t>{}  val get : unit -> int  val show : t -> int
  >   end
  > end = struct
  >   module M = struct
  >     type t = int  let mut c = 0  let x = 42
  >     let q = .< c <- 5 >.  let qx = .< x >.  let get _ = c  let show y = y
  >   end
  >   module A = M
  >   module B = M
  > end
  > let set _ = .~Outer.B.q
  > let b : Outer.B.t = .~Outer.B.qx
  > let main = set (); print_int (Outer.B.get ()); print_string " "; print_int (Outer.B.show b); print_endline ""
  > X
  $ stag run two_views_typed.stag
  5 42
  $ stag compile two_views_typed.stag -o two_views_typed && ./two_views_typed
  5 42

Code erased without views on its refs is resolved statically through the
exposing views: if two views expose a member through different signatures,
splicing the erased code is ambiguous regardless of how the code value was
obtained (directly, via a function, or in any container). Typed code in the
same containers (including pointers and arrays) works via its quote's
viewpoint.

  $ cat > two_views_ambiguous.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t end
  >   module B : sig type t  val x : t end
  >   val gen : unit -> Stag.Expr.t
  > end = struct
  >   module M = struct type t = int  let x = 42 end
  >   module A = M
  >   module B = M
  >   let gen _ = Stag.Code.erase .< M.x >.
  > end
  > let b : Outer.B.t = .~(Outer.gen ())
  > X
  $ stag check two_views_ambiguous.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The reference to Two_views_ambiguous.Outer.M.x, which a signature hides here, is ambiguous: the views Two_views_ambiguous.Outer.A, Two_views_ambiguous.Outer.B each expose it differently, and nothing says which it is seen through

  $ cat > view_code_containers_erased.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t  val mk : unit -> <t>{} end
  >   module B : sig
  >     type t
  >     type code_t
  >     type rec_t = { q : <t>{} }
  >     val x : t
  >     val mk : unit -> <t>{}
  >     val mk2 : unit -> unit -> <t>{}
  >     val pair : <t>{} * int
  >     val rec_ : rec_t
  >     val opt : option[<t>{}]
  >     val boxed : box[<t>{}]
  >     val ptr_ : ptr[<t>{}]
  >     val arr : array[<t>{}]
  >     val abs_code : code_t
  >     val erase_abs : code_t -> Stag.Expr.t
  >   end
  > end = struct
  >   module M = struct
  >     type t = int
  >     type code_t = <t>{}
  >     type rec_t = { q : <t>{} }
  >     let x = 42
  >     let mk _ = .< x >.
  >     let mk2 _ = fun _ -> .< x >.
  >     let pair = (.< x >., 1)
  >     let rec_ = { q = .< x >. }
  >     let opt = Some .< x >.
  >     let boxed = Box.make .< x >.
  >     let ptr_ = Ptr.make .< x >.
  >     let arr = [| .< x >. |]
  >     let abs_code = .< x >.
  >     let erase_abs c = Stag.Code.erase c
  >   end
  >   module A = M
  >   module B = M
  > end
  > let b1 : Outer.B.t = .~(Stag.Code.erase (Outer.B.mk ()))
  > let b2 : Outer.B.t = .~(let f = Outer.B.mk in Stag.Code.erase (f ()))
  > let b3 : Outer.B.t = .~(Stag.Code.erase (Outer.B.mk2 () ()))
  > let b4 : Outer.B.t = .~(match Outer.B.pair with (q, _) -> Stag.Code.erase q)
  > let b5 : Outer.B.t = .~(Stag.Code.erase Outer.B.rec_.q)
  > let b6 : Outer.B.t = .~(match Outer.B.opt with Some q -> Stag.Code.erase q | None -> Stag.Expr.int 0)
  > let b7 : Outer.B.t = .~(Stag.Code.erase Outer.B.boxed.*)
  > let b8 : Outer.B.t = .~(Stag.Code.erase Outer.B.ptr_.*)
  > let b9 : Outer.B.t = .~(Stag.Code.erase Outer.B.arr.[0])
  > let b10 : Outer.B.t = .~(Outer.B.erase_abs Outer.B.abs_code)
  > X
  $ stag check view_code_containers_erased.stag 2>&1 | grep Error
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through
  Error: In the expression this splice gave: The reference to View_code_containers_erased.Outer.M.x, which a signature hides here, is ambiguous: the views View_code_containers_erased.Outer.A, View_code_containers_erased.Outer.B each expose it differently, and nothing says which it is seen through

  $ cat > view_code_containers.stag <<'X'
  > module Outer : sig
  >   module A : sig type t  val x : t  val mk : unit -> <t>{} end
  >   module B : sig
  >     type t
  >     type rec_t = { q : <t>{} }
  >     val x : t
  >     val to_int : t -> int
  >     val mk : unit -> <t>{}
  >     val mk2 : unit -> unit -> <t>{}
  >     val pair : <t>{} * int
  >     val rec_ : rec_t
  >     val opt : option[<t>{}]
  >     val boxed : box[<t>{}]
  >     val ptr_ : ptr[<t>{}]
  >     val arr : array[<t>{}]
  >   end
  > end = struct
  >   module M = struct
  >     type t = int
  >     type rec_t = { q : <t>{} }
  >     let x = 42
  >     let to_int n = n
  >     let mk _ = .< x >.
  >     let mk2 _ = fun _ -> .< x >.
  >     let pair = (.< x >., 1)
  >     let rec_ = { q = .< x >. }
  >     let opt = Some .< x >.
  >     let boxed = Box.make .< x >.
  >     let ptr_ = Ptr.make .< x >.
  >     let arr = [| .< x >. |]
  >   end
  >   module A = M
  >   module B = M
  > end
  > let b1 : Outer.B.t = .~(Outer.B.mk ())
  > let b2 : Outer.B.t = .~(let f = Outer.B.mk in f ())
  > let b3 : Outer.B.t = .~(Outer.B.mk2 () ())
  > let b4 : Outer.B.t = .~(match Outer.B.pair with (q, _) -> q)
  > let b5 : Outer.B.t = .~(Outer.B.rec_.q)
  > let b6 : Outer.B.t = .~(match Outer.B.opt with Some q -> q | None -> raise (Failure "none"))
  > let b7 : Outer.B.t = .~(Outer.B.boxed.*)
  > let b8 : Outer.B.t = .~(Outer.B.ptr_.*)
  > let b9 : Outer.B.t = .~(Outer.B.arr.[0])
  > let main =
  >   print_int (Outer.B.to_int b1); print_string " ";
  >   print_int (Outer.B.to_int b2); print_string " ";
  >   print_int (Outer.B.to_int b3); print_string " ";
  >   print_int (Outer.B.to_int b4); print_string " ";
  >   print_int (Outer.B.to_int b5); print_string " ";
  >   print_int (Outer.B.to_int b6); print_string " ";
  >   print_int (Outer.B.to_int b7); print_string " ";
  >   print_int (Outer.B.to_int b8); print_string " ";
  >   print_int (Outer.B.to_int b9); print_endline ""
  > X
  $ stag run view_code_containers.stag
  42 42 42 42 42 42 42 42 42
  $ stag compile view_code_containers.stag -o view_code_containers && ./view_code_containers
  42 42 42 42 42 42 42 42 42

Transparent aliases are not views: code naming a private alias of another
module refers to that module's members, which are visible wherever the code
is spliced.

  $ cat > private_alias.stag <<'X'
  > module M : sig val gen : unit -> Stag.Expr.t  val gen_sexp : unit -> Stag.Expr.t end = struct
  >   module L = Core.List
  >   module S = Core.Sexp
  >   let gen _ = Stag.Code.erase .< L.length [1; 2; 3] >.
  >   let gen_sexp _ = Stag.Code.erase .< S.Atom "hi" >.
  > end
  > let n = .~(M.gen ())
  > let s = .~(M.gen_sexp ())
  > let main = print_int n; print_string " "; print_endline (Core.Sexp.to_string s)
  > X
  $ stag run private_alias.stag
  3 hi

Typed code is encapsulated as a closure is: spliced or run outside the
module that checked it, it may still assign the [let mut] its signature
hides.

  $ cat > code_mut.stag <<'X'
  > module S : sig val code_mut : <unit>{}  val get : unit -> int end = struct
  >   let mut c = 0
  >   let code_mut = .< c <- 5 >.
  >   let get _ = c
  > end
  > let set _ = .~S.code_mut
  > let main = set (); print_int (S.get ()); print_endline ""
  > X
  $ stag run code_mut.stag
  5

  $ cat > code_mut_run.stag <<'X'
  > module S : sig val code_mut : <unit>{}  val get : unit -> int end = struct
  >   let mut c = 0
  >   let code_mut = .< c <- 7 >.
  >   let get _ = c
  > end
  > let main = Stag.Code.run S.code_mut; print_int (S.get ()); print_endline ""
  > X
  $ stag run code_mut_run.stag
  7

Reflection sees a type as abstract if any seal it is seen through declares it
abstract, however deep.

  $ cat > reflect_nested.stag <<'X'
  > module O : sig module I : sig type t end end = struct
  >   module I : sig type t = A | B end = struct type t = A | B end
  > end
  > let s : string = .~(
  >   match Stag.Type.expr (type O.I.t) with
  >   | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
  >     (match Stag.Type.decl r with
  >      | None -> Stag.Expr.string "abstract"
  >      | Some _ -> Stag.Expr.string "visible")
  >   | _ -> Stag.Expr.string "UNEXPECTED")
  > let main = print_endline s
  > X
  $ stag run reflect_nested.stag
  abstract

Nested views fold innermost to outermost (both written directly and when an
outer view is attached to code containing an inner view of a sibling module).

  $ cat > nested_views.stag <<'X'
  > module Outer = struct
  >   module Inner = struct type t = int let mut x = 42 end
  >   module A : sig type t val x : t end = Inner
  > end
  > module V : sig
  >   module Inner : sig type t = int val mut x : int end
  >   module A : sig type t val x : t end
  > end = Outer
  > let erased_as_int : int = .~(Stag.Code.erase .< V.A.x >.)
  > X
  $ stag check nested_views.stag 2>&1 | grep Error
  Error: In the expression this splice gave: This expression has type Nested_views.V.A.t but an expression was expected of type int

  $ cat > nested_views_ok.stag <<'X'
  > module Outer = struct
  >   module Inner = struct type t = int let mut x = 42 end
  >   module A : sig type t val x : t end = Inner
  > end
  > module V : sig
  >   module A : sig type t val x : t end
  > end = Outer
  > let erased_as_t : V.A.t = .~(Stag.Code.erase .< V.A.x >.)
  > module S : sig
  >   module V : sig
  >     module A : sig type t val x : t val to_int : t -> int end
  >     val q : <A.t>{}
  >   end
  > end = struct
  >   module Other = struct type t = int let mut x = 42 let to_int n = n end
  >   module Outer = struct
  >     module A : sig type t = int val mut x : int val to_int : t -> int end = Other
  >     let q = .< A.x >.
  >   end
  >   module V : sig module A : sig type t val x : t val to_int : t -> int end val q : <A.t>{} end = Outer
  > end
  > let erased_direct : S.V.A.t = .~(Stag.Code.erase .< S.V.A.x >.)
  > let typed_inner : S.V.A.t = .~S.V.q
  > let main = print_int (S.V.A.to_int erased_direct); print_string " "; print_int (S.V.A.to_int typed_inner); print_endline ""
  > X
  $ stag run nested_views_ok.stag
  42 42
  $ stag compile nested_views_ok.stag -o nested_views_ok && ./nested_views_ok
  42 42

Fields and offsets through views at different module depths (both shallower
and deeper than their target) resolve once without re-applying stale views.

  $ cat > field_view_depth.stag <<'X'
  > module M : sig
  >   module View : sig type r = { f : int } val make : int -> r val q : <r -> int>{} val qo : <offset[r, int]>{} end
  > end = struct
  >   module Deep = struct
  >     module Inner = struct
  >       type r = { f : int }
  >       let make x = { f = x }
  >       let q = .< fun (x : r) -> x.f >.
  >       let qo = .< (.f) >.
  >     end
  >   end
  >   module View = Deep.Inner
  > end
  > module M2 : sig
  >   module Deep : sig module View : sig type r = { f : int } val make : int -> r val q : <r -> int>{} end end
  > end = struct
  >   module Inner = struct
  >     type r = { f : int }
  >     let make x = { f = x }
  >     let q = .< fun (x : r) -> x.f >.
  >   end
  >   module Deep = struct
  >     module View = Inner
  >   end
  > end
  > let g = .~(Stag.Code.erase M.View.q)
  > let o = .~(Stag.Code.erase M.View.qo)
  > let g2 = .~(Stag.Code.erase M2.Deep.View.q)
  > let main =
  >   print_int (g (M.View.make 42)); print_string " ";
  >   print_int (g2 (M2.Deep.View.make 43)); print_string " ";
  >   let p = Ptr.make (M.View.make 44) in
  >   print_int p.*.@o; print_endline ""
  > X
  $ stag run field_view_depth.stag
  42 43 44
  $ stag compile field_view_depth.stag -o field_view_depth && ./field_view_depth
  42 43 44

Quoting outside a seal preserves its modalities ([@@ read_only],
[@@ nonportable]) in splices, [Stag.Code.run], and across [.stagi] boundaries,
while code quoted inside the seal retains its inner viewpoint.

  $ cat > seal_modality_splice.stag <<'X'
  > module Secret : sig
  >   val ro : ptr[int] @@ read_only
  > end = struct
  >   let ro = Ptr.make 0
  > end
  > let hack _ = (.~(.< Secret.ro >.)).* <- 999
  > let main = hack (); print_int Secret.ro.*; print_endline ""
  > X
  $ stag check seal_modality_splice.stag 2>&1 | grep Error
  Error: This is read_only, because the signature gives Seal_modality_splice.Secret.ro mode read_only (at seal_modality_splice.stag:2:23-32), then Seal_modality_splice.Secret.ro is used (at seal_modality_splice.stag:6:20-29), then the code types are unified, then it is the value of the spliced code (at seal_modality_splice.stag:6:13-34), then it is read from a pointer's cell, which may hold it (at seal_modality_splice.stag:6:13-36), then it is dereferenced (at seal_modality_splice.stag:6:13-36), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at seal_modality_splice.stag:6:13-36)

  $ cat > seal_modality_run.stag <<'X'
  > module Secret : sig
  >   val ro : ptr[int] @@ read_only
  > end = struct
  >   let ro = Ptr.make 0
  > end
  > let main = (Stag.Code.run .< Secret.ro >.).* <- 999; print_int Secret.ro.*; print_endline ""
  > X
  $ stag run seal_modality_run.stag 2>&1 | grep -i -E 'error|read_only'
  Error: This is read_only, because the signature gives Seal_modality_run.Secret.ro mode read_only (at seal_modality_run.stag:2:23-32), then Seal_modality_run.Secret.ro is used (at seal_modality_run.stag:6:29-38), then Stag.Code.run gives it, then the function returns it (at seal_modality_run.stag:6:11-42), then it is read from a pointer's cell, which may hold it (at seal_modality_run.stag:6:11-44), then it is dereferenced (at seal_modality_run.stag:6:11-44), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at seal_modality_run.stag:6:11-44)

A toplevel the code refers to by symbol is read where the code runs, so is
nonportable there whatever its signature gives:

  $ cat > seal_modality_nonportable.stag <<'X'
  > module Secret : sig
  >   val f : (int -> int) @@ nonportable
  > end = struct
  >   let f x = Int.add x 1
  > end
  > let embed (g @ portable) = .< g >.
  > let q = embed (.~(.< Secret.f >.))
  > X
  $ stag check seal_modality_nonportable.stag 2>&1 | grep Error
  Error: This is nonportable, because Seal_modality_nonportable.Secret.f is read where the code runs (at seal_modality_nonportable.stag:7:21-29), then the code types are unified, then it is the value of the spliced code (at seal_modality_nonportable.stag:7:14-34), then it is passed to a function (at seal_modality_nonportable.stag:7:8-34), but must be at most portable, because it is annotated portable (at seal_modality_nonportable.stag:6:15-23)

The signature's modality stays on the value code spliced into a toplevel gives:

  $ cat > seal_modality_bound.stag <<'X'
  > module Secret : sig
  >   val ro : ptr[int] @@ read_only
  > end = struct
  >   let ro = Ptr.make 0
  > end
  > let q = .~(.< Secret.ro >.)
  > let main = q.* <- 1
  > X
  $ stag check seal_modality_bound.stag 2>&1 | grep Error
  Error: This is read_only, because the signature gives Seal_modality_bound.Secret.ro mode read_only (at seal_modality_bound.stag:2:23-32), then Seal_modality_bound.Secret.ro is used (at seal_modality_bound.stag:6:14-23), then the code types are unified, then it is the value of the spliced code (at seal_modality_bound.stag:6:8-27), then Seal_modality_bound.q is used (at seal_modality_bound.stag:7:11-12), then it is read from a pointer's cell, which may hold it (at seal_modality_bound.stag:7:11-14), then it is dereferenced (at seal_modality_bound.stag:7:11-14), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at seal_modality_bound.stag:7:11-14)

  $ cat > seal_modality_sub.stag <<'X'
  > module Secret : sig
  >   val ro : ptr[int] @@ read_only
  >   val write_x : <unit>{ x : ptr[int] }
  > end = struct
  >   let ro = Ptr.make 0
  >   let write_x = .< x.* <- 999 >.
  > end
  > let hack _ = .~(Secret.write_x).{x = Secret.ro}
  > X
  $ stag check seal_modality_sub.stag 2>&1 | grep -A1 Error
  Error: The row {x : immut ptr[int] @ read_only} is incompatible with the row {x : immut ptr[int]}
  The modes of x don't match: This is read_only, because the signature gives Seal_modality_sub.Secret.ro mode read_only (at seal_modality_sub.stag:2:23-32), then Seal_modality_sub.Secret.ro is used (at seal_modality_sub.stag:8:37-46), then it is substituted into spliced code (at seal_modality_sub.stag:8:37-46), then the code types are unified, but must be at most writable, because its type is written without a mode (at seal_modality_sub.stag:3:28-36)

[Erase] applies an assignment target's views only to the LHS, not the RHS.

  $ cat > assign_views_no_leak.stag <<'X'
  > module S : sig
  >   module View1 : sig val mut x : int  val get_x : unit -> int end
  >   module View2 : sig val y : int end
  > end = struct
  >   module M = struct let mut x = 1  let y = 42  let get_x _ = x end
  >   module View1 = M
  >   module View2 = M
  > end
  > let erased _ = .~(Stag.Code.erase .< S.View1.x <- S.View2.y >.)
  > let main = erased (); print_int (S.View1.get_x ()); print_endline ""
  > X
  $ stag run assign_views_no_leak.stag
  42
  $ stag compile assign_views_no_leak.stag -o assign_views_no_leak && ./assign_views_no_leak
  42

  $ cat > assign_views_type_preserved.stag <<'X'
  > module S : sig
  >   module View1 : sig val mut x : int  val y : int end
  >   module View2 : sig type t  val y : t end
  > end = struct
  >   module M = struct type t = int  let mut x = 1  let y = 42 end
  >   module View1 = M
  >   module View2 = M
  > end
  > let erased _ = .~(Stag.Code.erase .< S.View1.x <- S.View2.y >.)
  > X
  $ stag check assign_views_type_preserved.stag 2>&1 | grep Error
  Error: This expression has type Assign_views_type_preserved.S.View2.t but an expression was expected of type int

Typed code re-checks from its quote's viewpoint while preserving abstract and
nominal view types across splices and [Stag.Code.run].

  $ cat > typed_code_abstract.stag <<'X'
  > module Secret : sig
  >   type t
  >   val make : int -> t
  >   val q : <t>{}
  >   val add1 : <int>{ y : t }
  >   val to_int : t -> int
  > end = struct
  >   type t = int
  >   let make n = n
  >   let x : t = 42
  >   let q = .< x >.
  >   let add1 = .< Int.add y 1 >.
  >   let to_int n = n
  > end
  > let main =
  >   print_int (Secret.to_int (Stag.Code.run Secret.q)); print_string " ";
  >   print_int (Secret.to_int .~Secret.q); print_string " ";
  >   let v = Secret.make 41 in
  >   print_int .~(Secret.add1).{y = v}; print_endline ""
  > X
  $ stag run typed_code_abstract.stag
  42 42 42

  $ cat > typed_code_abstract_splice.stag <<'X'
  > module Secret : sig
  >   type t
  >   val make : int -> t
  >   val q : <t>{}
  >   val add1 : <int>{ y : t }
  >   val to_int : t -> int
  > end = struct
  >   type t = int
  >   let make n = n
  >   let x : t = 42
  >   let q = .< x >.
  >   let add1 = .< Int.add y 1 >.
  >   let to_int n = n
  > end
  > let main =
  >   print_int (Secret.to_int .~Secret.q); print_string " ";
  >   let v = Secret.make 41 in
  >   print_int .~(Secret.add1).{y = v}; print_endline ""
  > X
  $ stag compile typed_code_abstract_splice.stag -o typed_code_abstract_splice && ./typed_code_abstract_splice
  42 42

  $ cat > typed_code_abstract_leak.stag <<'X'
  > module Secret : sig
  >   type t
  >   val q : <t>{}
  > end = struct
  >   type t = int
  >   let x : t = 42
  >   let q = .< x >.
  > end
  > let bad : int = .~Secret.q
  > X
  $ stag check typed_code_abstract_leak.stag 2>&1 | grep Error
  Error: This expression has type Typed_code_abstract_leak.Secret.t but an expression was expected of type int

  $ cat > typed_code_view_nominal.stag <<'X'
  > module M = struct
  >   type r = { f : int }
  >   let x = { f = 42 }
  >   let q = .< x >.
  > end
  > module V : sig
  >   type r = { f : int }
  >   val x : r
  >   val q : <r>{}
  > end = M
  > let c : <V.r>{} = .< V.x >.
  > let main =
  >   let r1 = Stag.Code.run c in
  >   let r2 = .~(.< V.x >.) in
  >   let r3 = Stag.Code.run V.q in
  >   let r4 = .~V.q in
  >   print_int r1.f; print_string " ";
  >   print_int r2.f; print_string " ";
  >   print_int r3.f; print_string " ";
  >   print_int r4.f; print_endline ""
  > X
  $ stag run typed_code_view_nominal.stag
  42 42 42 42

  $ cat > typed_code_view_nominal_splice.stag <<'X'
  > module M = struct
  >   type r = { f : int }
  >   let x = { f = 42 }
  >   let q = .< x >.
  > end
  > module V : sig
  >   type r = { f : int }
  >   val x : r
  >   val q : <r>{}
  > end = M
  > let main =
  >   let r2 = .~(.< V.x >.) in
  >   let r4 = .~V.q in
  >   print_int r2.f; print_string " ";
  >   print_int r4.f; print_endline ""
  > X
  $ stag compile typed_code_view_nominal_splice.stag -o typed_code_view_nominal_splice && ./typed_code_view_nominal_splice
  42 42

A type completely hidden by a seal (omitted from its signature) is distinct
from a transparent type: values of it may flow out through polymorphism while
the hidden type stays opaque outside the seal.

  $ cat > hidden_type_poly.stag <<'X'
  > module Secret : sig
  >   val use_hidden : <int>{}
  >   val q_apply : <('a -> 'b) -> 'a -> 'b>{}
  > end = struct
  >   type hidden = int
  >   let x : hidden = 42
  >   let to_int (v : hidden) = v
  >   let q_apply = .< fun f y -> f y >.
  >   let use_hidden = .< (.~q_apply) to_int x >.
  > end
  > let n = .~Secret.use_hidden
  > let main =
  >   print_int n; print_string " ";
  >   print_int (Stag.Code.run Secret.use_hidden); print_endline ""
  > X
  $ stag run hidden_type_poly.stag
  42 42
  $ stag compile -runtime-codegen hidden_type_poly.stag -o hidden_type_poly && ./hidden_type_poly
  42 42
