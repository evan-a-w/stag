stag-build: a file's .stagi seals it within its library, and a library's
interface, the .stagi of its name without a .stag (math.stagi for math),
seals the library, hiding its internal files.

  $ mkdir -p proj/math proj/app && cd proj && touch stag-project
  $ echo '(library (name math))' > math/stag
  $ echo '(executable (name app) (libraries math))' > app/stag
  $ cat > math/helpers.stag <<'X'
  > let double x = Int.add x x
  > X
  $ cat > math/ops.stag <<'X'
  > type t = int
  > let of_int (n : int) : t = n
  > let quadruple (t : t) = Helpers.double (Helpers.double t)
  > X
  $ cat > math/math.stagi <<'X'
  > module Ops : sig
  >   val quadruple : int -> int
  > end
  > X
  $ cat > app/main.stag <<'X'
  > let a = Math.Ops.quadruple 3
  > X
  $ stag-build build
  $ cat > app/main.stag <<'X'
  > let a = Math.Helpers.double 3
  > let b = Math.Ops.of_int 3
  > X
  $ stag-build build
  File "app/main.stag", line 1, characters 8-20:
  1 | let a = Math.Helpers.double 3
              ^^^^^^^^^^^^
  Error: Unbound module Math.Helpers
  File "app/main.stag", line 2, characters 8-23:
  2 | let b = Math.Ops.of_int 3
              ^^^^^^^^^^^^^^^
  Error: Unbound value Math.Ops.of_int
  [1]

A stale [%%generated] block fails the build, its correction written to
_stag/PATH.corrected and its diff printed; promote accepts it.

  $ cat > math/math.stagi <<'X'
  > [%%generated]
  > X
  $ echo 'let a = Math.Ops.quadruple 3' > app/main.stag
  $ stag-build build
  --- math/math.stagi
  +++ _stag/math/math.stagi.corrected
  @@ -1,1 +1,11 @@
  -[%%generated]
  +[%%generated
  +  module Helpers : sig
  +    val double : int @ _ -> int @ _ @@ const
  +  end
  +  module Ops : sig
  +    default %apply.Stag.Sig.const_vals
  +    type t = int
  +    val of_int : int @ _ -> t @ _
  +    val quadruple : t @ _ -> int @ _
  +  end
  +]
  File "math/math.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/math/math.stagi.corrected to math/math.stagi.
  $ cat math/math.stagi
  [%%generated
    module Helpers : sig
      val double : int @ _ -> int @ _ @@ const
    end
    module Ops : sig
      default %apply.Stag.Sig.const_vals
      type t = int
      val of_int : int @ _ -> t @ _
      val quadruple : t @ _ -> int @ _
    end
  ]
  $ stag-build build
  $ ls _stag
  checked

Nested library .stagi files with [%%generated] work both without and with a
library-level .stagi:

  $ mkdir mylib
  $ echo '(library (name mylib))' > mylib/stag
  $ cat > mylib/foo.stag <<'X'
  > type t = int
  > type u = string
  > let x : t = 1
  > let y : u = "hi"
  > X
  $ cat > mylib/foo.stagi <<'X'
  > type t
  > [%%generated]
  > X
  $ stag-build build
  --- mylib/foo.stagi
  +++ _stag/mylib/foo.stagi.corrected
  @@ -1,2 +1,6 @@
   type t
  -[%%generated]
  +[%%generated
  +  type u = string
  +  val x : t @@ const
  +  val y : u @@ const
  +]
  File "mylib/foo.stagi", line 2, characters 0-13:
  2 | [%%generated]
      ^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/mylib/foo.stagi.corrected to mylib/foo.stagi.
  $ stag-build build

With a library-level mylib/mylib.stagi sealing Mylib, updating mylib/foo.stag
still detects stale [%%generated] in mylib/foo.stagi (and mylib/mylib.stagi
with [%%generated] respects foo.stagi's seal):

  $ cat > mylib/mylib.stagi <<'X'
  > [%%generated]
  > X
  $ stag-build build
  --- mylib/mylib.stagi
  +++ _stag/mylib/mylib.stagi.corrected
  @@ -1,1 +1,9 @@
  -[%%generated]
  +[%%generated
  +  module Foo : sig
  +    default %apply.Stag.Sig.const_vals
  +    type t
  +    type u = string
  +    val x : t
  +    val y : u
  +  end
  +]
  File "mylib/mylib.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/mylib/mylib.stagi.corrected to mylib/mylib.stagi.
  $ stag-build build
  $ cat >> mylib/foo.stag <<'X'
  > let z = 3
  > X
  $ stag-build build
  --- mylib/foo.stagi
  +++ _stag/mylib/foo.stagi.corrected
  @@ -3,4 +3,5 @@
     type u = string
     val x : t @@ const
     val y : u @@ const
  +  val z : int @@ const
   ]
  File "mylib/foo.stagi", lines 2-6, characters 0-1:
  2 | [%%generated
  3 |   type u = string
  4 |   val x : t @@ const
  5 |   val y : u @@ const
  6 | ]
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/mylib/foo.stagi.corrected to mylib/foo.stagi.
  $ stag-build build
  --- mylib/mylib.stagi
  +++ _stag/mylib/mylib.stagi.corrected
  @@ -5,5 +5,6 @@
       type u = string
       val x : t
       val y : u
  +    val z : int
     end
   ]
  File "mylib/mylib.stagi", lines 1-9, characters 0-1:
  1 | [%%generated
  2 |   module Foo : sig
  3 |     default %apply.Stag.Sig.const_vals
    | ...
  8 |   end
  9 | ]
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/mylib/mylib.stagi.corrected to mylib/mylib.stagi.
  $ stag-build build
