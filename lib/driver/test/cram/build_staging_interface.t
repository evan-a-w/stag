A library's interface can export staging combinators: the `where` bounds of
their code types say how the contexts of the code they are given flow into the
code they return, so a dependent, checked against the interface alone, uses
them as it would their implementation.

  $ touch stag-project
  $ mkdir staging bin
  $ echo '(library (name staging))' > staging/stag
  $ cat > staging/combinators.stag <<'X'
  > let power n x =
  >   match Int.equal n 0 with
  >   | true -> .< 1 >.
  >   | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
  > let app f x = .< .~f .~x >.
  > let with_y c = .< let y = 10 in .~c >.
  > X
  $ cat > staging/staging.stagi <<'X'
  > module Combinators : sig
  >   val power : int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
  >   val app : <'a -> 'b>{..'c} -> <'a>{..'d} -> <'b>{..'e} where ..'c <= {..'e}, ..'d <= {..'e}
  >   val with_y : <'a>{y?'b : immut int; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [y]
  > end
  > X
  $ echo '(executable (name main) (libraries staging))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > module C = Staging.Combinators
  > let cube = Stag.Code.run .< fun x -> .~(C.power 3 .< x >.) >.
  > let add = Stag.Code.run .< fun x -> .~(C.app .< Int.add x >. (C.with_y .< 1 >.)) >.
  > let main = print_int (cube 3); print_endline ""; print_int (add 4)
  > X
  $ stag-build build -explain
  staging: checked
  main: checked without staging/combinators.stag
  $ stag-build exec main
  27
  5

The bound carries the code's free variables through: open code given to
[power] gives open code, which can't be run.

  $ cat > bin/main.stag <<'X'
  > module C = Staging.Combinators
  > let bad = Stag.Code.run (C.power 2 .< forget z in z >.)
  > X
  $ stag-build build
  File "bin/main.stag", line 2, characters 35-54:
  2 | let bad = Stag.Code.run (C.power 2 .< forget z in z >.)
                                         ^^^^^^^^^^^^^^^^^^^
  Error: The row {} is incompatible with the row {`z : int; ..'_a}
  The label z is missing.
  [1]

Without the bound, the signature would claim [power]'s result is closed
whatever it is given, so it is rejected:

  $ cat > staging/staging.stagi <<'X'
  > module Combinators : sig
  >   val power : int -> <int>{..'a} -> <int>{..'b}
  > end
  > X
  $ stag-build build
  File "staging/staging.stagi", line 2, characters 2-47:
  2 |   val power : int -> <int>{..'a} -> <int>{..'b}
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value power has type int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}, which is not as general as the type int -> <int>{..'a} -> <int>{..'b} of the signature
  File "staging/combinators.stag", lines 1-4, characters 0-56:
  1 | let power n x =
  2 |   match Int.equal n 0 with
  3 |   | true -> .< 1 >.
  4 |   | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
  Note: The module defines it here
  [1]
