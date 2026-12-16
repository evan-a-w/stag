Gaps found using the sink library: implicit instances across seals and
libraries.


A sealed abstract type in an implicit argument's constraint, the library known by its interface (gap G):

  $ mkdir -p g/p g/t
  $ touch g/stag-project
  $ cat > g/p/eng.stag <<'X'
  > module Req = struct
  >   type t = Need of int
  > end
  > 
  > type req = Req.t
  > 
  > let run {C : Copy with type t = (unit =[req]=> 'a)['k]} (c : C.t) : 'a =
  >   let co = Ptr.make (C.copy c) in
  >   let loop _ =
  >     match resume co () with
  >     | Yield _ -> loop ()
  >     | Return v -> v
  >   in
  >   loop ()
  > X
  $ cat > g/p/eng.stagi <<'X'
  > type req
  > val run : {C : Copy with type t = (unit =[req]=> 'a)['k]} -> C.t -> 'a
  > X
  $ echo '(library (name p))' > g/p/stag
  $ echo '(test (name pt) (libraries p))' > g/t/stag
  $ cat > g/t/t.stag <<'X'
  > let%expect_test "sealed" =
  >   print_int (P.Eng.run (fun (_ : unit) => 3));
  >   [%expect {| 3 |}]
  > X
  $ (cd g && stag-build test)

The same through a generative functor's sealed result (gap G):

  $ mkdir -p gf/p gf/t
  $ touch gf/stag-project
  $ cat > gf/p/brand.stag <<'X'
  > module Req = struct
  >   type t = Need of int
  > end
  > 
  > let drive {C : Copy with type t = (unit =[Req.t]=> 'a)['k]} (c : C.t) : 'a =
  >   let co = Ptr.make (C.copy c) in
  >   let loop _ =
  >     match resume co () with
  >     | Yield _ -> loop ()
  >     | Return v -> v
  >   in
  >   loop ()
  > 
  > module type S = sig
  >   type req
  >   val run : {C : Copy with type t = (unit =[req]=> 'a)['k]} -> C.t -> 'a
  > end
  > 
  > module Make (X : sig end) : S = struct
  >   type req = Req.t
  >   let run {C : Copy with type t = (unit =[req]=> 'a)['k]} (c : C.t) : 'a = drive {C} c
  > end
  > X
  $ echo '(library (name p))' > gf/p/stag
  $ echo '(test (name pt) (libraries p))' > gf/t/stag
  $ cat > gf/t/t.stag <<'X'
  > module A = P.Brand.Make (struct end)
  > 
  > let%expect_test "brand" =
  >   print_int (A.run (fun (_ : unit) => 3));
  >   [%expect {| 3 |}]
  > X
  $ (cd gf && stag-build test)

Copying a frame holding an array of a type whose Copy is a parametric implicit module of an interface (gap E):

  $ mkdir -p e/g e/h
  $ touch e/stag-project
  $ cat > e/g/a.stag <<'X'
  > let make (inputs : array[H.H.t[int]]) =
  >   H.H.node (fun (_ : unit) =>
  >     let loop (i : int) (acc : int) =
  >       match Int.lt i (Array.length inputs) with
  >       | false -> acc
  >       | true ->
  >         let x = yield_from (H.H.read inputs.[i]) () in
  >         loop (Int.add i 1) (Int.add acc x)
  >     in
  >     loop 0 0)
  > X
  $ echo '(library (name g) (libraries h))' > e/g/stag
  $ cat > e/h/h.stag <<'X'
  > type t['a] = Handle.t['a]
  > let read (n : t['a]) = fun (_ : unit) =>
  >   yield 0;
  >   n.cell.*
  > let node {C : Copy with type t = (unit =[int]=> 'a)['k]} (body : C.t) : C.t = C.copy body
  > X
  $ cat > e/h/handle.stag <<'X'
  > type t['a] = {cell : ptr['a]}
  > 
  > implicit module Copy ['a] : Copy with type t = t['a] = struct
  >   type nonrec t = t['a]
  >   let free (_ : t @ local) = ()
  >   let copy (x : t) = x
  > end
  > X
  $ cat > e/h/handle.stagi <<'X'
  > type t['a] = {cell : ptr['a]}
  > 
  > implicit module Copy ['a] : Copy with type t = t['a]
  > X
  $ echo '(library (name h))' > e/h/stag
  $ (cd e && stag-build build)
