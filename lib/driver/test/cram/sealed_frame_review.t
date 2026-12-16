Reproducers from a review of sealed `[_ : Copy]` frames across libraries. The
expectations are the correct behaviour.

A library's interface seals a module alias (`module Ms = M` in the
implementation): the seal records the witness under `M.make`'s frame, while
users see `Ms.make`'s, whose instance is never built:

  $ touch stag-project
  $ mkdir gen bin
  $ echo '(library (name gen))' > gen/stag
  $ cat > gen/g.stag <<'X'
  > module type S = sig
  >   val make : int -> (unit =[int]=> int)[_ : Copy]
  > end
  > type u = U of int
  > module M = struct
  >   implicit module U_copy : Copy with type t = u = struct
  >     type t = u
  >     let free (_ : t @ local) = print_endline "M free"
  >     let copy (x : t) = (print_endline "M's copy"; x)
  >   end
  >   let make (n : int) = fun (_ : unit) =>
  >     let p = U n in
  >     yield 0;
  >     match p with U k -> Int.add k 1
  > end
  > module Ms = M
  > module F (X : S) = struct
  >   let dup (n : int) =
  >     let mut a = X.make n in
  >     let _ = a () in
  >     let mut b = copy a in
  >     (match b () with Return n -> print_endline (Int.to_string n) | Yield _ -> ());
  >     free a;
  >     free b
  > end
  > X
  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   module type S = sig
  >     val make : int -> (unit =[int]=> int)[_ : Copy]
  >   end
  >   type u = U of int
  >   module M : sig
  >     val make : int -> (unit =[int]=> int)[_]
  >   end
  >   module Ms : S
  >   module F (X : S) : sig
  >     val dup : int -> unit
  >   end
  > end
  > X
  $ echo '(executable (name main) (libraries gen))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > let main =
  >   let mut a = Gen.G.Ms.make 4 in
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
  M's copy
  5
  M free

A dependent applying the library's functor to the library's unsealed module:
the frame is copied with the module's own instance, not one the application
sees (the library has no interface):

  $ rm gen/gen.stagi
  $ cat > bin/main.stag <<'X'
  > module User = struct
  >   implicit module User_copy : Copy with type t = Gen.G.u = struct
  >     type t = Gen.G.u
  >     let free (_ : t @ local) = print_endline "user free"
  >     let copy (x : t) = (print_endline "user copy"; x)
  >   end
  >   module R = Gen.G.F (Gen.G.M)
  > end
  > let main = User.R.dup 4
  > X
  $ stag-build build -explain
  gen: checked
  main: checked
  $ stag-build exec main
  M's copy
  5
  M free
