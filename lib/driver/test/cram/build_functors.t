A library's functors, declared in its interface, are stubbed for its
dependents: they apply the interface's functor (its parameters, its result),
and run the implementation's.

  $ touch stag-project
  $ mkdir sets bin
  $ echo '(library (name sets))' > sets/stag
  $ cat > sets/make.stag <<'X'
  > module type ORD = sig
  >   type t
  >   val compare : t -> t -> int
  > end
  > module F (O : sig type t end) = struct
  >   type elt = O.t
  >   type t = list[elt]
  >   let empty = Nil
  >   let add x s = Cons (Box.make (x, s))
  >   let size s = match s with Nil -> 0 | Cons _ -> 1
  > end
  > X
  $ cat > sets/sets.stagi <<'X'
  > module Make : sig
  >   module type ORD = sig
  >     type t
  >     val compare : t -> t -> int
  >   end
  >   module F (X : ORD) : sig
  >     type elt = X.t
  >     type t
  >     val empty : t
  >     val add : elt -> t -> t
  >     val size : t -> int
  >   end
  > end
  > X
  $ echo '(executable (name main) (libraries sets))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > module Int_ord = struct
  >   type t = int
  >   let compare (a : int) (b : int) = Int.sub a b
  > end
  > module S = Sets.Make.F (Int_ord)
  > let main = print_int (S.size (S.add 1 S.empty))
  > X
  $ stag-build build -explain
  sets: checked
  main: checked without sets/make.stag
  $ stag-build build -explain
  sets: checked
  main: up to date
  $ stag-build exec main
  1

The interface's result keeps [t] abstract, and its parameter needs [compare]:

  $ cat > bin/main.stag <<'X'
  > module No_compare = struct type t = int end
  > module S = Sets.Make.F (No_compare)
  > let forged : list[int] = S.empty
  > X
  $ stag-build build -explain
  sets: checked
  main: checked as the whole program
  File "bin/main.stag", line 2, characters 11-22:
  2 | module S = Sets.Make.F (No_compare)
                 ^^^^^^^^^^^
  Error: The argument for the parameter X of Sets.Make.F does not match its signature: The value compare of the signature is not defined by the module
  File "bin/main.stag", line 3, characters 25-32:
  3 | let forged : list[int] = S.empty
                               ^^^^^^^
  Error: This expression has type Sets.Make.F(Main.No_compare).t but an expression was expected of type list[int]
  [1]

An implementation whose functor doesn't match the interface's is the library's
error:

  $ cat > sets/make.stag <<'X'
  > module type ORD = sig
  >   type t
  >   val compare : t -> t -> int
  > end
  > module F (O : sig type t val hash : t -> int end) = struct
  >   type elt = O.t
  >   type t = list[elt]
  >   let empty = Nil
  >   let add x s = Cons (Box.make (x, s))
  >   let size s = match s with Nil -> 0 | Cons _ -> 1
  > end
  > X
  $ stag-build build -explain
  File "sets/sets.stagi", lines 6-12, characters 2-5:
   6 |   module F (X : ORD) : sig
   7 |     type elt = X.t
   8 |     type t
     | ...
  11 |     val size : t -> int
  12 |   end
  Error: The functor F does not match its declaration in the signature: its parameter O must accept every module the signature's parameter X accepts, but X does not match O's signature: The value hash of the signature is not defined by the module
  [1]

An instance's values have the types of its functor's body, checked with its
parameters abstract, the parameters' types renamed to the arguments': as its
dependents see them through the interface, so the whole program agrees:

  $ rm -r sets
  $ mkdir poly
  $ echo '(library (name poly))' > poly/stag
  $ cat > poly/apply.stag <<'X'
  > module type T = sig type t val g : t -> t end
  > module F (O : T) = struct let h x = O.g x end
  > X
  $ cat > poly/poly.stagi <<'X'
  > module Apply : sig
  >   module type T = sig type t val g : t -> t end
  >   module F (O : T) : sig val h : O.t -> O.t end
  > end
  > X
  $ echo '(executable (name main) (libraries poly))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > module A = struct type t = int let g x = x end
  > module M = Poly.Apply.F (A)
  > let main = print_int (M.h 1)
  > X
  $ stag-build build -explain
  poly: checked
  main: checked without poly/apply.stag
  $ stag-build exec main
  1
  $ cat > bin/main.stag <<'X'
  > module A = struct type t = int let g x = x end
  > module M = Poly.Apply.F (A)
  > let main = print_string (M.h "str")
  > X
  $ stag-build build -explain
  poly: checked
  main: checked as the whole program
  File "bin/main.stag", line 3, characters 24-35:
  3 | let main = print_string (M.h "str")
                              ^^^^^^^^^^^
  Error: This expression has type int but an expression was expected of type string
  File "bin/main.stag", line 3, characters 29-34:
  3 | let main = print_string (M.h "str")
                                   ^^^^^
  Error: This expression has type string but an expression was expected of type int
  [1]
  $ rm poly/poly.stagi
  $ stag-build build -explain
  poly: checked
  File "bin/main.stag", line 3, characters 24-35:
  3 | let main = print_string (M.h "str")
                              ^^^^^^^^^^^
  Error: This expression has type int but an expression was expected of type string
  File "bin/main.stag", line 3, characters 29-34:
  3 | let main = print_string (M.h "str")
                                   ^^^^^
  Error: This expression has type string but an expression was expected of type int
  [1]

Interface stubs preserve value modalities (such as [@@ read_only]) on both
plain modules and functors:

  $ rm -r poly
  $ mkdir mylib
  $ echo '(library (name mylib))' > mylib/stag
  $ cat > mylib/m.stag <<'X'
  > let p = Ptr.make 1
  > module F (O : sig type t end) = struct
  >   let q = Ptr.make 2
  > end
  > X
  $ cat > mylib/mylib.stagi <<'X'
  > module M : sig
  >   val p : ptr[int] @@ read_only
  >   module F (O : sig type t end) : sig
  >     val q : ptr[int] @@ read_only
  >   end
  > end
  > X
  $ echo '(executable (name main) (libraries mylib))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > module A = struct type t = int end
  > module Inst = Mylib.M.F (A)
  > let main =
  >   Mylib.M.p.* <- 99;
  >   Inst.q.* <- 88
  > X
  $ stag-build build -explain
  mylib: checked
  main: checked as the whole program
  File "bin/main.stag", line 4, characters 2-13:
  4 |   Mylib.M.p.* <- 99;
        ^^^^^^^^^^^
  Error: This is read_only, because the signature gives Mylib.M.p mode read_only (at mylib/mylib.stagi:2:22-31), then Mylib.M.p is used (at bin/main.stag:4:2-11), then it is read from a pointer's cell, which may hold it (at bin/main.stag:4:2-13), then it is dereferenced (at bin/main.stag:4:2-13), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at bin/main.stag:4:2-13)
  File "bin/main.stag", line 5, characters 2-10:
  5 |   Inst.q.* <- 88
        ^^^^^^^^
  Error: This is read_only, because the signature gives Mylib.M.F(Main.A).q mode read_only (at mylib/mylib.stagi:4:24-33), then Mylib.M.F(Main.A).q is used (at bin/main.stag:5:2-8), then it is read from a pointer's cell, which may hold it (at bin/main.stag:5:2-10), then it is dereferenced (at bin/main.stag:5:2-10), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at bin/main.stag:5:2-10)
  [1]

A library interface exporting a functor with staging code-type [where] bounds
seals the library and executes its spliced code:

  $ rm -r mylib
  $ mkdir staged
  $ echo '(library (name staged))' > staged/stag
  $ cat > staged/power.stag <<'X'
  > module type Ring = sig
  >   type t
  >   val one : t
  >   val mul : t -> t -> t
  > end
  > module Make (R : Ring) = struct
  >   let power n x =
  >     match Int.equal n 0 with
  >     | true -> .< R.one >.
  >     | false -> .< R.mul .~x .~(power (Int.sub n 1) x) >.
  > end
  > X
  $ cat > staged/staged.stagi <<'X'
  > module Power : sig
  >   module type Ring = sig
  >     type t
  >     val one : t
  >     val mul : t -> t -> t
  >   end
  >   module Make (R : Ring) : sig
  >     val power
  >       : int -> <R.t>{..'a} -> <R.t>{..'b}
  >       where ..'a <= {..'b}
  >   end
  > end
  > X
  $ echo '(executable (name main) (libraries staged))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > module Int_ring = struct
  >   type t = int
  >   let one = 1
  >   let mul a b = Int.mul a b
  > end
  > module P = Staged.Power.Make (Int_ring)
  > let cube x = .~(P.power 3 .< x >.)
  > let main = print_int (cube 3)
  > X
  $ stag-build build -explain
  staged: checked
  main: checked as the whole program
  $ stag-build exec main
  27
