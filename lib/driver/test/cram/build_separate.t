stag-build build checks each target against the interfaces of the libraries
it depends on: their implementations are left out, so a dependent is checked
again only when an interface (or its own sources) changes. -explain prints how
each target is checked.

  $ touch stag-project
  $ mkdir math bin
  $ echo '(library (name math))' > math/stag
  $ cat > math/ops.stag <<'X'
  > type t = int
  > let make (n : int) : t = n
  > let to_int (x : t) = x
  > X
  $ cat > math/math.stagi <<'X'
  > module Ops : sig
  >   type t
  >   val make : int -> t
  >   val to_int : t -> int
  > end
  > X
  $ echo '(executable (name main) (libraries math))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > let main = print_int (Math.Ops.to_int (Math.Ops.make 3))
  > X
  $ stag-build build -explain
  math: checked
  main: checked without math/ops.stag

Checked again, nothing changed, so main isn't checked:

  $ stag-build build -explain
  math: checked
  main: up to date

An implementation-only change rechecks the library, not its dependents:

  $ cat > math/ops.stag <<'X'
  > type t = int
  > let make (n : int) : t = Int.mul n 2
  > let to_int (x : t) = x
  > X
  $ stag-build build -explain
  math: checked
  main: up to date
  $ stag-build exec main
  6

A broken implementation is reported once, by the library, and its dependents
aren't checked:

  $ cat > math/ops.stag <<'X'
  > type t = int
  > let make (n : int) : t = "n"
  > let to_int (x : t) = x
  > X
  $ stag-build build -explain
  File "math/ops.stag", line 2, characters 25-28:
  2 | let make (n : int) : t = "n"
                               ^^^
  Error: This expression has type string but an expression was expected of type int
  [1]

Changing the interface rechecks the dependents:

  $ cat > math/ops.stag <<'X'
  > type t = int
  > let make (n : int) : t = n
  > let to_int (x : t) = x
  > let zero : t = 0
  > X
  $ cat > math/math.stagi <<'X'
  > module Ops : sig
  >   type t
  >   val make : int -> t
  >   val to_int : t -> int
  >   val zero : t
  > end
  > X
  $ stag-build build -explain
  math: checked
  main: checked without math/ops.stag

Dependents see only the interface: the abstract type can't be forged.

  $ cat > bin/main.stag <<'X'
  > let forge : Math.Ops.t = 1
  > X
  $ stag-build build -explain
  math: checked
  File "bin/main.stag", line 1, characters 25-26:
  1 | let forge : Math.Ops.t = 1
                               ^
  Error: This expression has type int but an expression was expected of type Math.Ops.t
  [1]

Code a dependent runs at compile time needs the implementation, so it is
checked as the whole program:

  $ cat > bin/main.stag <<'X'
  > let n = .~(let _ = Math.Ops.to_int (Math.Ops.make 1) in .<1>.)
  > X
  $ stag-build build -explain
  math: checked
  main: checked as the whole program
  $ stag-build build -explain
  math: checked
  main: checked as the whole program

Compile-time code hitting a concrete-typed stubbed value also falls back to the
whole program:

  $ cat > math/ops.stag <<'X'
  > type t = int
  > let make (n : int) : t = n
  > let to_int (x : t) = x
  > let zero : t = 0
  > let double (n : int) = Int.mul n 2
  > X
  $ cat > math/math.stagi <<'X'
  > module Ops : sig
  >   type t
  >   val make : int -> t
  >   val to_int : t -> int
  >   val zero : t
  >   val double : int -> int
  > end
  > X
  $ cat > bin/main.stag <<'X'
  > let n = .~(let _ = Math.Ops.double 3 in .<1>.)
  > X
  $ stag-build build -explain
  math: checked
  main: checked as the whole program

What it records is in _stag/checked, which promote leaves alone:

  $ ls _stag/checked
  main
  $ stag-build promote

A target whose closure allows C calls at compile time isn't cached: what they
return depends on the C libraries and whatever they read.

  $ cat > bin/main.stag <<'X'
  > let main = print_int (Math.Ops.to_int (Math.Ops.make 3))
  > X
  $ stag-build build -explain
  math: checked
  main: checked without math/ops.stag
  $ stag-build build -explain
  math: checked
  main: up to date
  $ echo '(library (name math) (compile_time_c_calls))' > math/stag
  $ stag-build build -explain
  math: checked
  main: checked without math/ops.stag
  $ stag-build build -explain
  math: checked
  main: checked without math/ops.stag

Type splices, generated declarations containing splices, and shape queries on
stubbed abstract types all fall back cleanly to whole-program checking:

  $ mkdir lib app
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/t.stag <<'X'
  > type abs = int
  > let int_ty (_ : unit) : Stag.Type_expr.t = Stag.Type.expr (type int)
  > X
  $ cat > lib/m.stag <<'X'
  > let double (n : int) = Int.mul n 2
  > X
  $ cat > lib/r.stag <<'X'
  > let run_code c = Stag.Code.run c
  > X
  $ cat > lib/lib.stagi <<'X'
  > module T : sig
  >   type abs
  >   val int_ty : unit -> Stag.Type_expr.t
  > end
  > module M : sig
  >   val double : int -> int
  > end
  > module R : sig
  >   val run_code : <'a>{} -> 'a
  > end
  > X
  $ echo '(executable (name app) (libraries lib))' > app/stag
  $ cat > app/main.stag <<'X'
  > let x : .~(Lib.T.int_ty ()) = 1
  > let main = print_int x
  > X
  $ stag-build build -explain
  lib: checked
  app: checked as the whole program
  math: checked
  main: checked without math/ops.stag
  $ stag-build exec app
  1

  $ cat > app/main.stag <<'X'
  > let splice_expr =
  >   Stag.Expr.Splice
  >     (Ptr.make
  >        { `expr = Stag.Code.erase .< let _ = Lib.M.double 3 in .< 1 >. >.
  >        ; `subs = None
  >        })
  > include .~(.< struct let n = .~splice_expr end >.)
  > let main = print_int n
  > X
  $ stag-build build -explain
  lib: checked
  app: checked as the whole program
  math: checked
  main: checked without math/ops.stag
  $ stag-build exec app
  1

  $ cat > app/main.stag <<'X'
  > exception E of Lib.T.abs
  > let n = .~(match () with | _ -> .< 1 >. | exception E _ -> .< 2 >.)
  > let main = print_int n
  > X
  $ stag-build build -explain
  lib: checked
  app: checked as the whole program
  math: checked
  main: checked without math/ops.stag
  $ stag-build exec app
  1

Separate checking rejects initialization cycles through stubbed library
functions consistently with whole-program checking:

  $ cat > app/main.stag <<'X'
  > let x : ptr[int] = Lib.R.run_code .< x >.
  > X
  $ stag-build build -explain
  lib: checked
  File "app/main.stag", line 1, characters 37-38:
  1 | let x : ptr[int] = Lib.R.run_code .< x >.
                                           ^
  Error: The value of Main.x may be needed to compute itself: Main.x -> Main.x
  math: checked
  main: checked without math/ops.stag
  [1]
  $ rm lib/lib.stagi
  $ stag-build build -explain
  lib: checked
  File "app/main.stag", line 1, characters 37-38:
  1 | let x : ptr[int] = Lib.R.run_code .< x >.
                                           ^
  Error: The value of Main.x may be needed to compute itself: Main.x -> Main.x
  math: checked
  main: checked without math/ops.stag
  [1]
