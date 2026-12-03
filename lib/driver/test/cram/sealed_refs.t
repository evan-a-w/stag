Code erased from a quote names what it refers to by canonical name. Spliced
elsewhere, those names are seen through the seals between there and their
declarations, as a path written there would be.

Inside the sealed module the quote was written in, they work as written; from
outside, abstract types stay abstract, modalities apply, and hidden or
immutable-in-the-signature bindings can't be used or assigned.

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
  $ stag run secret.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: This expression has type Secret.Secret.t but an expression was expected of type int
  Error: In the expression this splice gave: This is read_only, because the signature gives Secret.Secret.ro mode read_only (at secret.stag:4:23-32), then Secret.Secret.ro is used (at secret.stag:20:17-171), then it is read from a pointer's cell, which may hold it (at secret.stag:20:17-171), then it is dereferenced (at secret.stag:20:17-171), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at secret.stag:20:17-171)
  Error: In the expression this splice gave: Unbound value Secret.Secret.private_c (the signature of Secret.Secret hides it)

Hidden values, constructors, fields, exceptions and types are unbound.

  $ cat > hidden0.stag <<'X'
  > module M : sig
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
  > let x0 = .~(Core.List.nth_exn (M.refs ()) 0)
  > X
  $ stag check hidden0.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound value Hidden0.M.helper (the signature of Hidden0.M hides it)

  $ cat > hidden1.stag <<'X'
  > module M : sig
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
  > let x1 = .~(Core.List.nth_exn (M.refs ()) 1)
  > X
  $ stag check hidden1.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound constructor Hidden1.M.A (the signature of Hidden1.M hides it)

  $ cat > hidden2.stag <<'X'
  > module M : sig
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
  > let x2 = .~(Core.List.nth_exn (M.refs ()) 2)
  > X
  $ stag check hidden2.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound record field Hidden2.M.f (the signature of Hidden2.M hides it)

  $ cat > hidden3.stag <<'X'
  > module M : sig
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
  > let x3 = .~(Core.List.nth_exn (M.refs ()) 3)
  > X
  $ stag check hidden3.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound constructor Hidden3.M.Private_exn (the signature of Hidden3.M hides it)

  $ cat > hidden4.stag <<'X'
  > module M : sig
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
  > let x4 = .~(Core.List.nth_exn (M.refs ()) 4)
  > X
  $ stag check hidden4.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound constructor Hidden4.M.H (the signature of Hidden4.M hides it)

  $ cat > hidden_type.stag <<'X'
  > module M : sig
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
  > let y1 = .~(Stag.Expr.Annotated (Ptr.make (Stag.Code.erase .< raise (Failure "no") >., { `ty = Some (Core.List.nth_exn (M.types ()) 1); `mode = None })))
  > X
  $ stag check hidden_type.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: Unbound type Hidden_type.M.hidden (the signature of Hidden_type.M hides it)

Within the module, and for what its signature exposes, they work.

  $ cat > inside.stag <<'X'
  > module M : sig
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
  $ stag check inside.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  [1]

A member exposed through an alias of a module the signature hides is
visible by that alias.

  $ cat > aliased.stag <<'X'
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
  $ stag check aliased.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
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
  $ stag check immutable.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: The variable <Immutable.M.c> is not mutable outside its module: its signature has [val], not [val mut]

