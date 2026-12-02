An alias a signature describes is a view of its target. A file's .stagi and
its library's .stagi may both describe it:

  $ touch stag-project
  $ mkdir lib bin
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/m.stag <<'X'
  > module I = struct type t = int let mk (x : int) : t = x end
  > module J = I
  > X
  $ cat > lib/m.stagi <<'X'
  > module I : sig type t val mk : int -> t end
  > module J : sig type t = int end
  > X
  $ cat > lib/lib.stagi <<'X'
  > module M : sig
  >   module I : sig type t val mk : int -> t end
  >   module J : sig type t = int end
  > end
  > X
  $ echo '(executable (name main) (libraries lib))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > let j : Lib.M.J.t = 1
  > let main = print_int j
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/m.stag
  $ stag-build exec main
  1
