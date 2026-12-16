Reproducers from an independent review of sealed `[_ : Copy]` frames across
libraries. The expectations are the correct behaviour: a separately checked
dependent (the library known by its interface) behaves as the whole program.

  $ touch stag-project
  $ mkdir gen bin
  $ echo '(library (name gen))' > gen/stag
  $ echo '(executable (name main) (libraries gen))' > bin/stag

A library functor with a sealed result, applied in a dependent that knows the
library by its interface only:

  $ cat > gen/g.stag <<'X'
  > module type S = sig
  >   val make : int -> (unit =[int]=> int)[_ : Copy]
  > end
  > module F (X : S) : S = struct
  >   let make (n : int) = X.make (Int.add n 1)
  > end
  > X
  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   module type S = sig
  >     val make : int -> (unit =[int]=> int)[_ : Copy]
  >   end
  >   module F (X : S) : S
  > end
  > X
  $ cat > bin/main.stag <<'X'
  > type u = U of int
  > module M : Gen.G.S = struct
  >   implicit module U_copy : Copy with type t = u = struct
  >     type t = u
  >     let free (_ : t @ local) = print_endline "M free"
  >     let copy (x : t) = (print_endline "M copy"; x)
  >   end
  >   let make (n : int) = fun (_ : unit) =>
  >     let p = U n in
  >     yield 0;
  >     match p with U k -> k
  > end
  > module R = Gen.G.F (M)
  > let main =
  >   let mut a = R.make 4 in
  >   let _ = a () in
  >   let mut b = copy a in
  >   (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  >   free a;
  >   free b
  > X
  $ stag-build build -explain
  gen: checked
  main: checked without gen/g.stag
  $ stag-build exec main
  M copy
  5
  M free
  $ rm gen/gen.stagi
  $ stag-build build -explain
  gen: checked
  main: checked
  $ stag-build exec main
  M copy
  5
  M free

The functor's result resealed in the dependent (`module R : S = F (M)`), in
both modes:

  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   module type S = sig
  >     val make : int -> (unit =[int]=> int)[_ : Copy]
  >   end
  >   module F (X : S) : S
  > end
  > X
  $ sed -e 's/^module R = Gen.G.F (M)$/module R : Gen.G.S = Gen.G.F (M)/' bin/main.stag > bin/main.stag.new
  $ mv bin/main.stag.new bin/main.stag
  $ grep 'module R' bin/main.stag
  module R : Gen.G.S = Gen.G.F (M)
  $ stag-build build -explain
  gen: checked
  main: checked without gen/g.stag
  $ stag-build exec main
  M copy
  5
  M free
  $ rm gen/gen.stagi
  $ stag-build build -explain
  gen: checked
  main: checked
  $ stag-build exec main
  M copy
  5
  M free

A frame of a plain (non-functor) module known by its interface only is copied
through the instance its interface declares, checked without its code:

  $ cat > gen/g.stag <<'X'
  > let make (n : int) = fun (_ : unit) => (yield 0; n)
  > X
  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   val make : int -> (unit =[int]=> int)[_ : Copy]
  > end
  > X
  $ cat > bin/main.stag <<'X'
  > let main =
  >   let mut a = Gen.G.make 4 in
  >   let _ = a () in
  >   let mut b = copy a in
  >   (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  >   free a;
  >   free b
  > X
  $ stag-build build -explain
  gen: checked
  main: checked without gen/g.stag
  $ stag-build exec main
  4
