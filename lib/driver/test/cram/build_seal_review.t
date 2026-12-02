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
  val f : int -> (int -> int) @ 'm0 @@ const with local gc <= 'm0
  $ cat > bin/main.stag <<'X'
  > let call (a : int) = Lib.M.f a 2
  > let main = print_int (call 1)
  > X
  $ stag-build build -explain 2>&1 | grep -v '^ '
  lib: checked
  main: checked as the whole program
  File "bin/main.stag", line 1, characters 21-30:
  1 | let call (a : int) = Lib.M.f a 2
  Error: This is local, because it is annotated local gc <= 'm0 (at lib/m.stagi:1:48-63), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at bin/main.stag:1:21-30), but must be at most regional, because a function type fixes it, as the function types are unified
  $ stag-build exec main 2>&1 | grep -v '^ '
  File "bin/main.stag", line 1, characters 21-30:
  1 | let call (a : int) = Lib.M.f a 2
  Error: This is local, because it is annotated local gc <= 'm0 (at lib/m.stagi:1:48-63), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at bin/main.stag:1:21-30), but must be at most regional, because a function type fixes it, as the function types are unified
  $ cat > bin/main.stag <<'X'
  > let call (a : int) = Lib.M.f a 2 [@nontail]
  > let main = print_int (call 1)
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/m.stag
  $ stag-build exec main
  3
