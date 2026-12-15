Code erased from a quote inside a sealed module names what it refers to by
canonical name. Spliced elsewhere, those names are seen through the seals
between there and their declarations, as a path written there would be:
abstract types stay abstract, modalities apply, and hidden or
immutable-in-the-signature bindings can't be used or assigned. Erasing a
sealed module's quote from outside the seal produces an opaque
[Stag.Expr.Sealed] expression, so its private references cannot even be
extracted.

  $ cat > secret.stag <<'X'
  > module Secret : sig
  >   type t
  >   val x : t
  >   val ro : ptr[int] @@ read_only
  >   val get_private_mut : unit -> int
  >   val q : <int>{}
  >   val erased_q : unit -> Stag.Expr.t
  > end = struct
  >   type t = int
  >   let x = 42
  >   let ro = Ptr.make 0
  >   let mut private_c = 10
  >   let get_private_mut _ = private_c
  >   let q = .< (x, ro, private_c); 0 >.
  >   let erased_q _ = Stag.Code.erase q
  > end
  > let outside_is_opaque =
  >   match Stag.Code.erase Secret.q with
  >   | Stag.Expr.Sealed _ -> true
  >   | _ -> false
  > let extract _ =
  >   match Secret.erased_q () with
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
  Error: In the expression this splice gave: This is read_only, because the signature gives Secret.Secret.ro mode read_only (at secret.stag:4:23-32), then Secret.Secret.ro is used (at secret.stag:26:17-171), then it is read from a pointer's cell, which may hold it (at secret.stag:26:17-171), then it is dereferenced (at secret.stag:26:17-171), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at secret.stag:26:17-171)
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

Erasing code obtained through one of two disagreeing views from outside the
seal preserves the quote's viewpoint and sealed type ([Outer.B.t]) opaquely:
splicing at [Outer.B.t] succeeds, while splicing at [Outer.A.t] is rejected
as a type mismatch.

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
  Error: This expression has type Two_views_inside.Outer.B.t but an expression was expected of type Two_views_inside.Outer.A.t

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

A [let mut] the signature declares [val] can't be assigned through raw erased
syntax (and erasing [M.q] from outside [M] is opaque so its ref cannot be
extracted).

  $ cat > immutable.stag <<'X'
  > module M : sig
  >   val c : int
  >   val q : <unit>{}
  >   val erased_q : unit -> Stag.Expr.t
  > end = struct
  >   let mut c = 0
  >   let q = .< c <- 1 >.
  >   let erased_q _ = Stag.Code.erase q
  > end
  > let e _ = match M.erased_q () with Stag.Expr.Assign *(r, _) -> r | _ -> raise (Failure "x")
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
