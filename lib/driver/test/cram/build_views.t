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

A view's variant is its own nominal type, as its signature declares it, over
the view's types: checked against the interface (build) or as the whole
program (exec), `J.Box` takes an int, and `J.b` is not `I.b`.

  $ cat > lib/m.stag <<'X'
  > module I = struct type a = int type b = Box of a end
  > module J = I
  > X
  $ cat > lib/m.stagi <<'X'
  > module I : sig type a type b = Box of a end
  > module J : sig type a = int type b = Box of a end
  > X
  $ rm lib/lib.stagi
  $ cat > bin/main.stag <<'X'
  > let v = Lib.M.J.Box 5
  > let main = match v with Lib.M.J.Box n -> print_int n
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/m.stag
  $ stag-build exec main
  5
  $ cat > bin/main.stag <<'X'
  > let eq (x : Lib.M.J.b) : Lib.M.I.b = x
  > X
  $ stag-build build -explain
  lib: checked
  main: checked as the whole program
  File "bin/main.stag", line 1, characters 37-38:
  1 | let eq (x : Lib.M.J.b) : Lib.M.I.b = x
                                           ^
  Error: This expression has type Lib.M.J.b but an expression was expected of type Lib.M.I.b
  [1]
  $ stag-build exec main
  File "bin/main.stag", line 1, characters 37-38:
  1 | let eq (x : Lib.M.J.b) : Lib.M.I.b = x
                                           ^
  Error: This expression has type Lib.M.J.b but an expression was expected of type Lib.M.I.b
  [1]

Quoting across a [.stagi] boundary preserves [@@ read_only] modalities and
abstract types from the [.stagi] interface.

  $ cat > lib/secret.stagi <<'X'
  > val ro : ptr[int] @@ read_only
  > type t
  > val q : <t>{}
  > val to_int : t -> int
  > X
  $ cat > lib/secret.stag <<'X'
  > let ro = Ptr.make 0
  > type t = int
  > let x : t = 42
  > let q = .< x >.
  > let to_int n = n
  > X
  $ cat > bin/main.stag <<'X'
  > let hack _ = (.~(.< Lib.Secret.ro >.)).* <- 999
  > let main = hack ()
  > X
  $ stag-build build 2>&1 | grep Error
  Error: This is read_only, because the signature gives Lib.Secret.ro mode read_only (at lib/secret.stagi:1:21-30), then Lib.Secret.ro is used (at bin/main.stag:1:20-33), then the code types are unified, then it is the value of the spliced code (at bin/main.stag:1:13-38), then it is read from a pointer's cell, which may hold it (at bin/main.stag:1:13-40), then it is dereferenced (at bin/main.stag:1:13-40), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at bin/main.stag:1:13-40)
  $ cat > bin/main.stag <<'X'
  > let main = print_int (Lib.Secret.to_int .~Lib.Secret.q); print_endline ""
  > X
  $ stag-build exec main
  42
