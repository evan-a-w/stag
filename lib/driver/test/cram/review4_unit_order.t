From an independent review of library unit ordering (gap J).

A local module named as a sibling unit is not that unit: [z]'s own [A] makes
no dependency on unit [a], so [a] (which needs [Z.S]) still comes after [z]:

  $ mkdir -p s/p s/t
  $ touch s/stag-project
  $ echo '(library (name p))' > s/p/stag
  $ echo '(test (name pt) (libraries p))' > s/t/stag
  $ cat > s/p/a.stag <<'X'
  > module type T = Z.S
  > module M : T = struct let v = 1 end
  > X
  $ cat > s/p/z.stag <<'X'
  > module A = struct type t = int end
  > type u = A.t
  > module type S = sig val v : int end
  > X
  $ cat > s/t/t.stag <<'X'
  > let%expect_test "s" = print_int P.A.M.v; [%expect {| 1 |}]
  > X
  $ (cd s && stag-build test)

A cycle between units through types:

  $ mkdir -p c/p c/t
  $ touch c/stag-project
  $ echo '(library (name p))' > c/p/stag
  $ echo '(test (name pt) (libraries p))' > c/t/stag
  $ cat > c/p/a.stag <<'X'
  > type t = Z.u
  > type w = int
  > X
  $ cat > c/p/z.stag <<'X'
  > type u = int
  > type v = A.w
  > X
  $ cat > c/t/t.stag <<'X'
  > let%expect_test "c" = print_int (1 : P.A.t); [%expect {| 1 |}]
  > X
  $ (cd c && stag-build test)

A unit's toplevel value computed from a later unit's (by name):

  $ mkdir -p v/p v/t
  $ touch v/stag-project
  $ echo '(library (name p))' > v/p/stag
  $ echo '(test (name pt) (libraries p))' > v/t/stag
  $ cat > v/p/a.stag <<'X'
  > let x = Int.add Z.y 1
  > X
  $ cat > v/p/z.stag <<'X'
  > let y = Int.add 2 1
  > X
  $ cat > v/t/t.stag <<'X'
  > let%expect_test "v" = print_int P.A.x; [%expect {| 4 |}]
  > X
  $ (cd v && stag-build test)

A functor application in a type path naming a later unit:

  $ mkdir -p f/p f/t
  $ touch f/stag-project
  $ echo '(library (name p))' > f/p/stag
  $ echo '(test (name pt) (libraries p))' > f/t/stag
  $ cat > f/p/a.stag <<'X'
  > module Arg = struct type t = int end
  > type t = Z.F(Arg).t
  > let x : t = 6
  > X
  $ cat > f/p/z.stag <<'X'
  > module F (X : sig type t end) = struct type t = X.t end
  > X
  $ cat > f/t/t.stag <<'X'
  > let%expect_test "f" = print_int P.A.x; [%expect {| 6 |}]
  > X
  $ (cd f && stag-build test)
