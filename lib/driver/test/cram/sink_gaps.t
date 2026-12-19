Gaps found using the sink library: implicit instances across seals and
libraries.


A local implicit argument shadows the static module of the same name.
The functor sees its own lexical bindings, and its parameter's type is
the argument's type.

  $ cat > local_functor.stag <<'X'
  > type counted = { id : int }
  > implicit module Counted : Copy with type t = counted = struct
  >   type t = counted
  >   let free (_ : t @ local) = ()
  >   let copy (x : t) = { id = Int.add x.id 10 }
  > end
  > module C = struct end
  > module type S = sig type t val copy : t -> t val free : t @ local -> unit end
  > let factor = 7
  > module Wrap (X : S) = struct
  >   let twice (x : X.t) =
  >     let y = X.copy x in X.free y; let z = X.copy x in X.free z; factor
  > end
  > let run {C : Copy} (x : C.t) =
  >   let factor = 11 in
  >   let module W = Wrap(C) in Int.add factor (W.twice x)
  > let inside {C : Copy} (x : C.t) =
  >   fun (_ : unit) => (yield 0; let module W = Wrap(C) in W.twice x)
  > let outside {C : Copy} (x : C.t) =
  >   let module W = Wrap(C) in let r = W.twice x in fun (_ : unit) => (yield 0; r)
  > let finish (co : (unit =[int]=> int)['k]) =
  >   let mut co = co in
  >   let _ = resume (&co) () in
  >   match resume (&co) () with
  >   | Return v -> print_endline (Int.to_string v)
  >   | Yield _ -> ()
  > let _ =
  >   print_endline (Int.to_string (run { id = 1 }));
  >   finish (inside { id = 1 });
  >   finish (outside { id = 1 })
  > X
  $ stag run local_functor.stag
  18
  7
  7
  $ stag compile local_functor.stag -o local_functor.exe && ./local_functor.exe
  18
  7
  7
  $ stag compile --target=js local_functor.stag -o local_functor.mjs && node local_functor.mjs
  18
  7
  7

A projected functor result uses the local argument. Nested calls in the
argument finish before the enclosing application begins.

  $ cat > projected.stag <<'X'
  > module type S = sig val x : int end
  > module A = struct let x = 11 end
  > module F (X : S) = struct
  >   let x = Int.add X.x 1
  >   module Y = struct let x = X.x end
  > end
  > let _ =
  >   let module A = struct let x = 23 end in
  >   let module B = F(A).Y in
  >   let module C = F(F(A)) in
  >   print_endline (Int.to_string B.x);
  >   print_endline (Int.to_string C.x)
  > X
  $ stag run projected.stag
  23
  25

A recursive call can copy its result once the generic frame is inferred.

  $ cat > recursive.stag <<'X'
  > type counted = { id : int }
  > implicit module Counted : Copy with type t = counted = struct
  >   type t = counted
  >   let free (_ : t @ local) = ()
  >   let copy (x : t) = { id = Int.add x.id 10 }
  > end
  > let f {C : Copy with type t = counted} (x : counted) (n : int) =
  >   let co = fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; x.id) in
  >   (match n with 0 -> () | _ -> g ());
  >   co
  > let g (_ : unit) =
  >   let mut co = f {Counted} { id = 1 } 0 in
  >   let _ = resume (&co) () in
  >   let mut co2 = copy co in
  >   let a = match resume (&co) () with Return v -> v | Yield v -> v in
  >   let b = match resume (&co2) () with Return v -> v | Yield v -> v in
  >   free co2;
  >   print_endline (Int.to_string (Int.add a b))
  > let _ = g ()
  > X
  $ stag run recursive.stag
  12
  $ stag compile recursive.stag -o recursive.exe && ./recursive.exe
  12
  $ stag compile --target=js recursive.stag -o recursive.mjs && node recursive.mjs
  12

A sealed and an unsealed call share the generic choice regardless of which
call first creates the specialisation.

  $ cat > choices.inc <<'X'
  > module type Show = sig type t val show : t -> string end
  > implicit module Any_show ['a] : Show with type t = 'a = struct
  >   type t = 'a
  >   let show (_ : t) = "any"
  > end
  > implicit module Int_show : Show with type t = int = struct
  >   type t = int
  >   let show (_ : t) = "int"
  > end
  > let render {C : Copy} (x : C.t) : string =
  >   let show {S : Show with type t = 'b} (y : 'b) = S.show y in
  >   show x
  > module M : sig
  >   type t
  >   implicit module CT : Copy with type t = t
  >   val mk : int -> t
  >   val inner : unit -> string
  > end = struct
  >   type t = int
  >   implicit module CT : Copy with type t = int = struct
  >     type t = int
  >     let free (_ : t @ local) = ()
  >     let copy (x : t) = x
  >   end
  >   let mk (x : int) = x
  >   let inner (_ : unit) = render {CT} (mk 1)
  > end
  > X
  $ cp choices.inc inner_first.stag
  $ cp choices.inc outer_first.stag
  $ echo 'let _ = print_endline (M.inner ()); print_endline (render {M.CT} (M.mk 2))' >> inner_first.stag
  $ echo 'let _ = print_endline (render {M.CT} (M.mk 2)); print_endline (M.inner ())' >> outer_first.stag
  $ stag run inner_first.stag
  any
  any
  $ stag run outer_first.stag
  any
  any

A chain of specialisations inherits the caller's view of a sealed type.

  $ cat > chain.stag <<'X'
  > let f0 {C : Copy} (x : C.t) : C.t = C.copy x
  > X
  $ i=1
  $ while [ "$i" -le 20 ]; do
  >   echo "let f$i {C : Copy} (x : C.t) : C.t = f$((i-1)) {C} x" >> chain.stag
  >   i=$((i+1))
  > done
  $ cat >> chain.stag <<'X'
  > module M : sig
  >   type t
  >   implicit module CT : Copy with type t = t
  >   val inner : unit -> int
  > end = struct
  >   type t = int
  >   implicit module CT : Copy with type t = int = struct
  >     type t = int
  >     let free (_ : t @ local) = ()
  >     let copy (x : t) = x
  >   end
  >   let inner (_ : unit) = f20 {CT} 1
  > end
  > let _ = print_endline (Int.to_string (M.inner ()))
  > X
  $ stag run chain.stag
  1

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

Each application's abstract type is its own, also where the implicit's
specialisation checks the coroutine's type against the functor's: a
coroutine yielding `A.req` can't be run by `B.run`, from another library:

  $ mkdir -p gf2/p gf2/t
  $ touch gf2/stag-project
  $ sed -e 's/^  type req$/  type req\n  val need : int -> req/' -e 's/^  type req = Req.t$/  type req = Req.t\n  let need (n : int) = Req.Need n/' gf/p/brand.stag > gf2/p/brand.stag
  $ grep -c need gf2/p/brand.stag
  2
  $ echo '(library (name p))' > gf2/p/stag
  $ echo '(test (name pt) (libraries p))' > gf2/t/stag
  $ cat > gf2/t/t.stag <<'X'
  > module A = P.Brand.Make (struct end)
  > module B = P.Brand.Make (struct end)
  > 
  > let%expect_test "own" =
  >   print_int (A.run (fun (_ : unit) => yield (A.need 1); 3));
  >   [%expect {| 3 |}]
  > 
  > let%expect_test "another's" =
  >   print_int (B.run (fun (_ : unit) => yield (A.need 1); 3));
  >   [%expect {| |}]
  > X
  $ (cd gf2 && stag-build test)
  File "t/t.stag", line 9, characters 19-58:
  9 |   print_int (B.run (fun (_ : unit) => yield (A.need 1); 3));
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression has type P.Brand.Make(T.A#1).req but an expression was expected of type P.Brand.Make(T.B#1).req
  [1]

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

A library's units are checked after the units their paths name, so an
interface (`brand.stagi`) or a module type path can name a unit whose name
sorts later (`sigs`):

  $ mkdir -p j/p j/t
  $ touch j/stag-project
  $ echo '(library (name p))' > j/p/stag
  $ echo '(test (name pt) (libraries p))' > j/t/stag
  $ cat > j/p/sigs.stag <<'X'
  > module type S = sig
  >   val v : int
  > end
  > module type Brand = sig
  >   module type S = S
  >   module M : S
  > end
  > type foo = int
  > X
  $ cat > j/p/brand.stag <<'X'
  > module type S = Sigs.S
  > module M : S = struct let v = 3 end
  > type bar = Sigs.foo
  > X
  $ cat > j/p/brand.stagi <<'X'
  > include Sigs.Brand
  > X
  $ cat > j/t/t.stag <<'X'
  > let%expect_test "j" = print_int P.Brand.M.v; [%expect {| 3 |}]
  > X
  $ (cd j && stag-build test)

A value may refer to any unit, so a unit whose values refer back to one
that depends on it is no cycle:

  $ cat > j/p/sigs.stag <<'X'
  > module type S = sig
  >   val v : int
  > end
  > module type Brand = sig
  >   module type S = S
  >   module M : S
  > end
  > type foo = int
  > let w (_ : unit) = Brand.M.v
  > X
  $ cat > j/t/t.stag <<'X'
  > let%expect_test "j" = print_int (P.Sigs.w ()); [%expect {| 3 |}]
  > X
  $ (cd j && stag-build test)

A function that seals a type passes an implicit constrained by it on to
another unit's function with an interface (gap G2): the caller's equation
for its own type holds when the callee is specialised, but users of the
sealed unit still can't see it:

  $ mkdir -p g2/p g2/t
  $ touch g2/stag-project
  $ echo '(library (name p))' > g2/p/stag
  $ echo '(test (name pt) (libraries p))' > g2/t/stag
  $ cat > g2/p/areq.stag <<'X'
  > module Req = struct
  >   type t = Need of int
  > end
  > X
  $ cat > g2/p/bdrv.stag <<'X'
  > let run {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} (c : C.t) : 'a =
  >   let co = Ptr.make (C.copy c) in
  >   let loop _ =
  >     match resume co () with
  >     | Yield _ -> loop ()
  >     | Return v -> v
  >   in
  >   loop ()
  > X
  $ cat > g2/p/bdrv.stagi <<'X'
  > val run : {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} -> C.t -> 'a
  > X
  $ cat > g2/p/eng.stag <<'X'
  > module Req = Areq.Req
  > type req = Req.t
  > let need (n : int) : req = Req.Need n
  > let run {C : Copy with type t = (unit =[req]=> 'a)['k]} (c : C.t) : 'a =
  >   Bdrv.run {C} c
  > X
  $ cat > g2/p/eng.stagi <<'X'
  > type req
  > val need : int -> req
  > val run : {C : Copy with type t = (unit =[req]=> 'a)['k]} -> C.t -> 'a
  > X
  $ cat > g2/t/t.stag <<'X'
  > let%expect_test "sealed" =
  >   print_int (P.Eng.run (fun (_ : unit) => (yield P.Eng.need 1; 3)));
  >   [%expect {| 3 |}]
  > X
  $ (cd g2 && stag-build test)
  $ cat > g2/t/t.stag <<'X'
  > let%expect_test "sealed" =
  >   print_int (P.Eng.run (fun (_ : unit) => (yield P.Areq.Req.Need 1; 3)));
  >   [%expect {| 3 |}]
  > X
  $ (cd g2 && stag-build test)
  File "t/t.stag", line 2, characters 23-71:
  2 |   print_int (P.Eng.run (fun (_ : unit) => (yield P.Areq.Req.Need 1; 3)));
                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression has type P.Areq.Req.t but an expression was expected of type P.Eng.req
  [1]

The callee passes the implicit on once more, from inside its own unit (gap
G3): the equation still holds there, as the callee's specialisation sees
what its caller sees.

  $ mkdir -p g3/p g3/t
  $ touch g3/stag-project
  $ echo '(library (name p))' > g3/p/stag
  $ echo '(test (name pt) (libraries p))' > g3/t/stag
  $ cp g2/p/areq.stag g3/p/
  $ cat > g3/p/bdrv.stag <<'X'
  > module type R = sig
  >   val step : unit -> bool
  > end
  > 
  > let make {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} (c : C.t) : (module R) =
  >   (module struct
  >     let co = Ptr.make (C.copy c)
  >     let step (_ : unit) =
  >       match resume co () with
  >       | Yield (Areq.Req.Need n) -> print_int n; false
  >       | Return _ -> true
  >   end : R)
  > 
  > let run {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} (c : C.t) : unit =
  >   let module M = (val make {C} c : R) in
  >   let loop _ =
  >     match M.step () with
  >     | false -> loop ()
  >     | true -> ()
  >   in
  >   loop ()
  > X
  $ cat > g3/p/bdrv.stagi <<'X'
  > module type R = sig
  >   val step : unit -> bool
  > end
  > 
  > val make : {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} -> C.t -> (module R)
  > val run : {C : Copy with type t = (unit =[Areq.Req.t]=> 'a)['k]} -> C.t -> unit
  > X
  $ cat > g3/p/eng.stag <<'X'
  > module Req = Areq.Req
  > type req = Req.t
  > let need (n : int) : req = Req.Need n
  > let run {C : Copy with type t = (unit =[req]=> 'a)['k]} (c : C.t) : unit =
  >   Bdrv.run {C} c
  > X
  $ cat > g3/p/eng.stagi <<'X'
  > type req
  > val need : int -> req
  > val run : {C : Copy with type t = (unit =[req]=> 'a)['k]} -> C.t -> unit
  > X
  $ cat > g3/t/t.stag <<'X'
  > let%expect_test "sealed" =
  >   P.Eng.run (fun (_ : unit) => (yield P.Eng.need 1; yield P.Eng.need 2; 3));
  >   print_endline " done";
  >   [%expect {| 12 done |}]
  > X
  $ (cd g3 && stag-build test)
  $ (cd g3 && stag-build test -compiled)

A type made abstract by re-exporting it through a sealed module (Incr's
[Reader.t] over [Graph.Reader.t]), passed on to an implicit-taking function of
the same library that resolves [Coroutine] for it (gap G4): the
specialisation sees the argument's types as the call that made it does,
through the implementation's seal.

  $ mkdir -p g4/p g4/t
  $ touch g4/stag-project
  $ echo '(library (name p))' > g4/p/stag
  $ cat > g4/p/graph.stag <<'X'
  > module Reader = struct
  >   type t = { n : int }
  > end
  > type req = int
  > X
  $ cat > g4/p/runners.stag <<'X'
  > let run {C : Copy with type t = (Graph.Reader.t =[Graph.req]=> 'a)['k]} (body : C.t) : 'a =
  >   let mut co = C.copy body in
  >   let r : Graph.Reader.t = { Graph.Reader.n = 1 } in
  >   let go (_ : unit) =
  >     match resume &co r with
  >     | Yield _ -> go ()
  >     | Return v -> v
  >   in
  >   go ()
  > X
  $ cat > g4/p/incr.stagi <<'X'
  > module Reader : sig
  >   type t
  > end
  > type req
  > val get : Reader.t -> int
  > val node : {C : Copy with type t = (Reader.t =[req]=> 'a)['k]} -> C.t -> 'a
  > X
  $ cat > g4/p/incr.stag <<'X'
  > module Reader = Graph.Reader
  > type req = Graph.req
  > let get (r : Reader.t) = r.n
  > let node {C : Copy with type t = (Reader.t =[req]=> 'a)['k]} (body : C.t) : 'a =
  >   Runners.run {C} body
  > X
  $ echo '(test (name pt) (libraries p))' > g4/t/stag
  $ cat > g4/t/t.stag <<'X'
  > module I = P.Incr
  > let%expect_test "re-exported abstract reader" =
  >   print_int (I.node (fun (r : I.Reader.t) => Int.add (I.get r) 2));
  >   [%expect {| 3 |}]
  > X
  $ (cd g4 && stag-build test)
  $ (cd g4 && stag-build test -compiled)
  $ (cd g4 && stag-build test -js)

The gaps' libraries compiled to JavaScript, each run by an executable:

  $ js () { mkdir -p $1/x && echo "(executable (name main) (libraries $2))" > $1/x/stag && cat > $1/x/main.stag && (cd $1 && stag-build compile main --target=js -o main.mjs && node main.mjs); }
  $ js g p <<'X'
  > let _ = print_int (P.Eng.run (fun (_ : unit) => 3)); print_endline ""
  > X
  3
  $ js gf p <<'X'
  > module A = P.Brand.Make (struct end)
  > let _ = print_int (A.run (fun (_ : unit) => 3)); print_endline ""
  > X
  3
  $ js gf2 p <<'X'
  > module A = P.Brand.Make (struct end)
  > let _ = print_int (A.run (fun (_ : unit) => yield (A.need 1); 3)); print_endline ""
  > X
  3
  $ js e 'g h' <<'X'
  > let _ =
  >   let cells = [| {H.Handle.cell = Ptr.make 1}; {H.Handle.cell = Ptr.make 2} |] in
  >   let co = Ptr.make (G.A.make cells) in
  >   let loop _ =
  >     match resume co () with
  >     | Yield _ -> loop ()
  >     | Return v -> v
  >   in
  >   print_int (loop ()); print_endline ""
  > X
  3
  $ js j p <<'X'
  > let _ = print_int (P.Sigs.w ()); print_int P.Brand.M.v; print_endline ""
  > X
  33
  $ js g2 p <<'X'
  > let _ = print_int (P.Eng.run (fun (_ : unit) => (yield P.Eng.need 1; 3))); print_endline ""
  > X
  3
  $ js g3 p <<'X'
  > let _ =
  >   P.Eng.run (fun (_ : unit) => (yield P.Eng.need 1; yield P.Eng.need 2; 3));
  >   print_endline " done"
  > X
  12 done
