A module type isn't recursive: its own name in it is the enclosing module's,
as in OCaml. This used to loop forever, so each command has a timeout.

  $ cat > a.stag <<'X'
  > module type S = sig val x : int end
  > module B = struct module type S = S end
  > module C : B.S = struct let y = 1 end
  > X
  $ timeout 20 stag check a.stag 2>&1 | grep Error
  Error: The value x of the signature is not defined by the module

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
