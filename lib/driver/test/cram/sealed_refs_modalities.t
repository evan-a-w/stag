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
