A module type isn't recursive: its own name in it is the enclosing module's,
as in OCaml. This used to loop forever, so each command has a timeout.

  $ cat > a.stag <<'X'
  > module type S = sig val x : int end
  > module B = struct module type S = S end
  > module C : B.S = struct let y = 1 end
  > X
  $ timeout 20 stag check a.stag 2>&1 | grep Error
  Error: The value x of the signature is not defined by the module

Module types defined in terms of each other are errors, not loops:

  $ check () { timeout 20 stag check "$1" 2>&1 | grep Error; }
  $ printf 'module N = struct module type T = N.T end\n' > c1.stag
  $ check c1.stag
  Error: Unbound module type N.T
  $ printf 'module type S = T\nmodule type T = S\n' > c2.stag
  $ check c2.stag
  Error: Unbound module type T
  $ printf 'module A = struct module type S = B.T end\nmodule B = struct module type T = A.S end\n' > c3.stag
  $ check c3.stag
  Error: Unbound module B
  $ printf 'module M = struct module type T = S end\nmodule type S = M.T\n' > c4.stag
  $ check c4.stag
  Error: Unbound module type S
  $ printf 'module M : sig module type T = M.T end = struct module type T = sig end end\n' > c5.stag
  $ check c5.stag
  Error: Unbound module M
  $ printf 'module type S = T\nmodule type T = S\nmodule X : S = struct end\n' > c6.stag
  $ check c6.stag
  Error: Unbound module type T
  Error: The module type C6.S is defined in terms of itself
  $ printf 'module A = struct module type S = B.T end\nmodule B = struct module type T = A.S end\nmodule X : A.S = struct end\n' > c7.stag
  $ check c7.stag
  Error: Unbound module B
  Error: The module type C7.A.S is defined in terms of itself

Through a .stagi, whose module types name its earlier ones, nested in a
signature too, and checked against the interface:

  $ touch stag-project
  $ mkdir lib bin
  $ echo '(library (name lib))' > lib/stag
  $ echo '(executable (name main) (libraries lib))' > bin/stag
  $ cat > lib/m.stag <<'X'
  > module type S = sig type t val x : t val show : t -> int end
  > module B = struct
  >   module type S = S
  >   module type T = sig module type S = S include S end
  > end
  > module type U = S
  > module N = struct type t = int let x = 1 let show (n : t) = n end
  > type t = int
  > let x = 2
  > let show (n : t) = n
  > module type W = S with type t = int
  > module P = struct type t = int let x = 3 let show (n : t) = n end
  > X
  $ cat > lib/m.stagi <<'X'
  > module type S = sig type t val x : t val show : t -> int end
  > module B : sig
  >   module type S = S
  >   module type T = sig module type S = S include S end
  > end
  > module type U = S
  > module N : U
  > include S
  > module type W = S with type t = int
  > module P : W
  > X
  $ cat > bin/main.stag <<'X'
  > module D : Lib.M.B.S = struct type t = int let x = 4 let show (n : t) = n end
  > let main =
  >   print_int (Int.add (Lib.M.N.show Lib.M.N.x) (Int.add (Lib.M.show Lib.M.x) (Int.add Lib.M.P.x (D.show D.x))))
  > X
  $ timeout 60 stag-build build -explain 2>&1
  lib: checked
  main: checked without lib/m.stag
  $ timeout 60 stag-build exec main
  10
