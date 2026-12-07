A .stagi beside a .stag is its interface, sealing it. stag picks it up
whether given or not.

  $ cat > counter.stag <<'X'
  > type t = int
  > let make (n : int) : t = n
  > let get (t : t) = t
  > let secret = 42
  > let mut total = 0
  > X
  $ cat > counter.stagi <<'X'
  > type t
  > val make : int -> t
  > val get : t -> int
  > val mut total : int
  > X
  $ cat > main.stag <<'X'
  > let a = Counter.get (Counter.make 1)
  > let reset (_ : unit) = Counter.total <- 0
  > X
  $ stag check counter.stag main.stag
  module Counter : sig
    type t
    val make : int -> t
    val get : t -> int
    val mut total : int
  end
  module Main : sig
    val a : int
    val reset : unit -> unit
  end

Abstract types are opaque and other values hidden.

  $ cat > bad.stag <<'X'
  > let a : int = Counter.make 1
  > let b = Counter.secret
  > X
  $ stag check counter.stag bad.stag
  File "bad.stag", line 1, characters 14-28:
  1 | let a : int = Counter.make 1
                    ^^^^^^^^^^^^^^
  Error: This expression has type Counter.t but an expression was expected of type int
  File "bad.stag", line 2, characters 8-22:
  2 | let b = Counter.secret
              ^^^^^^^^^^^^^^
  Error: Unbound value Counter.secret (the signature of Counter hides it)
  [1]

Mismatches are located in the interface, with a note at the definition.

  $ cat > counter.stagi <<'X'
  > type t
  > val make : int -> string
  > val missing : int
  > val mut secret : int
  > X
  $ stag check counter.stag
  File "counter.stagi", line 2, characters 0-24:
  2 | val make : int -> string
      ^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value make has type int -> int, which is not as general as the type int -> string of the signature
  File "counter.stag", line 2, characters 0-26:
  2 | let make (n : int) : t = n
      ^^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  File "counter.stagi", line 3, characters 4-11:
  3 | val missing : int
          ^^^^^^^
  Error: The value missing of the signature is not defined by the module
  File "counter.stagi", line 4, characters 0-20:
  4 | val mut secret : int
      ^^^^^^^^^^^^^^^^^^^^
  Error: The signature has [val mut secret], but the module's secret is not mutable
  File "counter.stag", line 4, characters 0-15:
  4 | let secret = 42
      ^^^^^^^^^^^^^^^
  Note: The module defines it here
  [1]

An interface with no implementation is an error.

  $ cat > orphan.stagi <<'X'
  > val x : int
  > X
  $ stag check orphan.stagi
  File "orphan.stagi":
  Error: The interface orphan.stagi has no implementation: orphan.stag is not given
  [1]

print-interface prints the inferred interface, ignoring the .stagi. Checking
it as the .stagi then matches.

  $ cat > shapes.stag <<'X'
  > type shape = Circle of int | Rect of int * int
  > type box['a] = { contents : 'a; size : int }
  > exception Bad of string
  > let mut count = 0
  > let area s = match s with | Circle r -> Int.mul r r | Rect (w, h) -> Int.mul w h
  > let compose f g x = f (g x)
  > let borrow (x @ local) = exclave_ x
  > let code = .< 1 >.
  > module Inner = struct
  >   type t = shape
  >   let unit_circle : t = Circle 1
  > end
  > module Same = Inner
  > module type S = sig
  >   type t
  >   val v : t
  > end
  > module Sealed : S = struct
  >   type t = int
  >   let v = 1
  > end
  > X
  $ stag print-interface shapes.stag | tee shapes.stagi
  type shape = Circle of int | Rect of int * int
  type box['a] = { contents : 'a; size : int }
  exception Bad of string
  val mut count : int @@ static
  val area : shape @ _ -> int @ _ @@ const
  val compose : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> @('m3) ('c @ 'm5 -> 'a @ 'm6) @ 'm4 -> @('m7) 'c @ 'm8 -> 'b @ 'm9 @@ const with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm7 and release(locality('m0)) <= locality('m7) and 'm2 <= 'm9 and gc <= 'm3 and 'm4 <= 'm7 and release(locality('m4)) <= locality('m7) and portable <= 'm5 and 'm6 <= 'm1 and 'm6 <= regional and gc <= 'm7 and stage('m8) <= stage('m5) and provenance('m8) <= provenance('m5) and meet(locality('m8), regional) <= locality('m5) and access('m8) <= access('m5)
  val borrow : 'a @ 'm0 -> 'a @ 'm1 @@ const with local <= 'm0 and 'm0 <= 'm1
  val code : <int @ _>{..'a} @@ const
  module Inner : sig
    type t = shape
    val unit_circle : t @@ const
  end
  module Same = Inner
  module type S = sig
    type t
    val v : t
  end
  module Sealed : sig
    type t
    val v : t
  end
  $ stag check shapes.stag > /dev/null
  $ stag print-interface shapes.stag | diff - shapes.stagi

A [%%generated] block holds the inferred interface of what the rest of the
.stagi doesn't declare. When it is out of date, stag check reports it, prints
the diff and writes the .stagi.corrected; errors from the stale block itself
are not reported.

  $ cat > gen.stag <<'X'
  > type t = T of int
  > let handwritten (x : int) = x
  > let to_int t = match t with | T n -> n
  > let of_int (n : int) = T n
  > X
  $ cat > gen.stagi <<'X'
  > type t
  > val handwritten : int -> int
  > 
  > [%%generated
  >   val to_int : t -> int
  >   val removed : int
  > ]
  > X
  $ stag check gen.stag
  --- gen.stagi
  +++ gen.stagi.corrected
  @@ -2,6 +2,6 @@
   val handwritten : int -> int
   
   [%%generated
  -  val to_int : t -> int
  -  val removed : int
  +  val to_int : t @ _ -> int @ _ @@ const
  +  val of_int : int @ _ -> t @ _ @@ const
   ]
  File "gen.stagi", lines 4-7, characters 0-1:
  4 | [%%generated
  5 |   val to_int : t -> int
  6 |   val removed : int
  7 | ]
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ mv gen.stagi.corrected gen.stagi
  $ stag check gen.stag
  module Gen : sig
    type t
    val handwritten : int -> int
    val to_int : t -> int
    val of_int : int -> t
  end

print-interface -corrected prints the corrected .stagi, for a dune rule to
diff against it (so dune promote accepts it).

  $ cat >> gen.stag <<'X'
  > let zero = T 0
  > X
  $ stag print-interface -corrected gen.stag
  type t
  val handwritten : int -> int
  
  [%%generated
    val to_int : t @ _ -> int @ _ @@ const
    val of_int : int @ _ -> t @ _ @@ const
    val zero : t @@ const
  ]

A named block, [%%generated M], holds the items named M.

  $ cat > named.stag <<'X'
  > module M = struct
  >   let x = 1
  > end
  > let y = 2
  > X
  $ cat > named.stagi <<'X'
  > [%%generated M]
  > val y : int
  > X
  $ stag print-interface -corrected named.stag
  [%%generated M
    module M : sig
      val x : int @@ const
    end
  ]
  val y : int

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
  @@ -1,1 +1,10 @@
  -[%%generated]
  +[%%generated
  +  module Helpers : sig
  +    val double : int @ _ -> int @ _ @@ const
  +  end
  +  module Ops : sig
  +    type t = int
  +    val of_int : int @ _ -> t @ _ @@ const
  +    val quadruple : t @ _ -> int @ _ @@ const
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
      type t = int
      val of_int : int @ _ -> t @ _ @@ const
      val quadruple : t @ _ -> int @ _ @@ const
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
  @@ -1,1 +1,8 @@
  -[%%generated]
  +[%%generated
  +  module Foo : sig
  +    type t
  +    type u = string
  +    val x : t @@ const
  +    val y : u @@ const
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
  @@ -4,5 +4,6 @@
       type u = string
       val x : t @@ const
       val y : u @@ const
  +    val z : int @@ const
     end
   ]
  File "mylib/mylib.stagi", lines 1-8, characters 0-1:
  1 | [%%generated
  2 |   module Foo : sig
  3 |     type t
    | ...
  7 |   end
  8 | ]
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag-build promote
  Promoting _stag/mylib/mylib.stagi.corrected to mylib/mylib.stagi.
  $ stag-build build
