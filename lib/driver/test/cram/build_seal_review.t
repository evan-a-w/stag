A signature's arrows have the default curry: a function returning a local
closure can't be given further arguments in a tail call, through a .stagi as
without it. Checked against the interface (build) and as the whole program
(exec).

  $ touch stag-project
  $ mkdir lib bin
  $ echo '(library (name lib))' > lib/stag
  $ echo '(executable (name main) (libraries lib))' > bin/stag
  $ cat > lib/m.stag <<'X'
  > let f (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
  > X
  $ stag print-interface lib/m.stag | tee lib/m.stagi
  val f : int @ _ -> (int @ _ -> int @ _) @ 'm0 @@ const with local gc <= 'm0
  $ cat > bin/main.stag <<'X'
  > let call (a : int) = Lib.M.f a 2
  > let main = print_int (call 1)
  > X
  $ stag-build build -explain 2>&1 | grep -v '^ '
  lib: checked
  main: checked as the whole program
  File "bin/main.stag", line 1, characters 21-30:
  1 | let call (a : int) = Lib.M.f a 2
  Error: This is local, because it is annotated local gc <= 'm0 (at lib/m.stagi:1:60-75), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at bin/main.stag:1:21-30), but must be at most regional, because a function type fixes it, as the function types are unified
  $ stag-build exec main 2>&1 | grep -v '^ '
  File "bin/main.stag", line 1, characters 21-30:
  1 | let call (a : int) = Lib.M.f a 2
  Error: This is local, because it is annotated local gc <= 'm0 (at lib/m.stagi:1:60-75), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at bin/main.stag:1:21-30), but must be at most regional, because a function type fixes it, as the function types are unified
  $ cat > bin/main.stag <<'X'
  > let call (a : int) = Lib.M.f a 2 [@nontail]
  > let main = print_int (call 1)
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/m.stag
  $ stag-build exec main
  3

Inside the module a signature seals, an alias the signature describes is its
target, as in OCaml: `J.b` is `I.b` there. Outside, `J.b` is the signature's
own variant.

  $ cat > lib/v.stag <<'X'
  > module I = struct
  >   type b = Box of int | Empty
  >   let get (x : b) : int = match x with Box n -> n | Empty -> 0
  > end
  > module J = I
  > let use = I.get (J.Box 3)
  > X
  $ cat > lib/v.stagi <<'X'
  > module I : sig type b = Box of int | Empty val get : b -> int end
  > module J : sig type b = Box of int | Empty end
  > val use : int
  > X
  $ cat > bin/main.stag <<'X'
  > let main = print_int Lib.V.use
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/m.stag, lib/v.stag
  $ stag-build exec main
  3
  $ cat > bin/main.stag <<'X'
  > let main = print_int (Lib.V.I.get (Lib.V.J.Box 3))
  > X
  $ stag-build build -explain
  lib: checked
  main: checked as the whole program
  File "bin/main.stag", line 1, characters 34-49:
  1 | let main = print_int (Lib.V.I.get (Lib.V.J.Box 3))
                                        ^^^^^^^^^^^^^^^
  Error: This expression has type Lib.V.J.b but an expression was expected of type Lib.V.I.b
  [1]
  $ stag-build exec main
  File "bin/main.stag", line 1, characters 34-49:
  1 | let main = print_int (Lib.V.I.get (Lib.V.J.Box 3))
                                        ^^^^^^^^^^^^^^^
  Error: This expression has type Lib.V.J.b but an expression was expected of type Lib.V.I.b
  [1]

An error in a library's interface: the library is not reported checked.

  $ cat > lib/m.stagi <<'X'
  > val f : int -> missing
  > X
  $ stag-build build -explain 2>&1 | grep -v '^ '
  File "lib/m.stagi", line 1, characters 15-22:
  1 | val f : int -> missing
  Error: Unbound type missing

A `.stagi` can't hide an implementation's kind either:

  $ rm -rf lib/* bin/*.stag
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/k.stag <<'X'
  > let f (x : 'a with 'a : pointer_free) = x
  > X
  $ cat > lib/k.stagi <<'X'
  > val f : 'a @ local -> 'a
  > X
  $ cat > bin/main.stag <<'X'
  > let mut saved = Ptr.make 0
  > let main = saved <- Lib.K.f (stack_ (Ptr.make 5))
  > X
  $ stag-build build 2>&1 | grep Error
  Error: The value f has type 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1), which is not as general as the type 'a @ local -> 'a of the signature
