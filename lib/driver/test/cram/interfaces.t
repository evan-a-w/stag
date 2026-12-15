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
  default %apply.Stag.Sig.const_vals
  type shape = Circle of int | Rect of int * int
  type box['a] = { contents : 'a; size : int }
  exception Bad of string
  val mut count : int @@ static
  val area : shape @ _ -> int @ _
  val compose : ('a @ 'm0[<= regional] -> 'b @ 'm1) @ _ -> ('c @ ('m2 <= regional >= portable) -> 'a @ 'm0) @ _ -> 'c @ 'm2 -> 'b @ 'm1
  val borrow : 'a @ 'm0 -> 'a @ ('m0 >= local)
  val code : <int @ _>{..'a}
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
