Erasing code from outside [Outer] preserves its quote viewpoint and sealed
type (just as [.~q] does), regardless of signature order.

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
  > let main = set (); print_int (Outer.B.get ()); print_string " "; print_int (Outer.B.show b); print_endline ""
  > X
  $ stag run two_views_order.stag
  5 42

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
  [1]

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
