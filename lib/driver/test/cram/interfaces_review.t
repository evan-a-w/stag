Generated items name types by the aliases they were written as, so a
hand-written abstract type stays abstract.

  $ cat > a.stag <<'X'
  > type t = int
  > type pair['a] = 'a * 'a
  > let mk (x : int) : t = x
  > let get (x : t) : int = x
  > let both (p : pair[t]) = p
  > X
  $ cat > a.stagi <<'X'
  > type t
  > [%%generated]
  > X
  $ stag check a.stag
  --- a.stagi
  +++ a.stagi.corrected
  @@ -1,2 +1,7 @@
   type t
  -[%%generated]
  +[%%generated
  +  type pair['a] = 'a * 'a
  +  val mk : int -> t @@ const
  +  val get : t -> int @@ const
  +  val both : pair[t] -> pair[t] @@ const
  +]
  File "a.stagi", line 2, characters 0-13:
  2 | [%%generated]
      ^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ mv a.stagi.corrected a.stagi
  $ cat a.stagi
  type t
  [%%generated
    type pair['a] = 'a * 'a
    val mk : int -> t @@ const
    val get : t -> int @@ const
    val both : pair[t] -> pair[t] @@ const
  ]
  $ stag check a.stag
  module A : sig
    type t
    type pair['a] = 'a * 'a
    val mk : int -> t
    val get : t -> int
    val both : pair[t] -> pair[t]
  end
  $ cat > use_a.stag <<'X'
  > let forge (n : int) : A.t = n
  > X
  $ stag check a.stag use_a.stag
  File "use_a.stag", line 1, characters 28-29:
  1 | let forge (n : int) : A.t = n
                                  ^
  Error: This expression has type int but an expression was expected of type A.t
  [1]

Blocks: a second unnamed block is an error, as is a named block with nothing
to hold (as when all items of its name are written by hand). A named block
holds the items of its name the rest of the interface doesn't declare, and an
unnamed one the rest.

  $ cat > b.stag <<'X'
  > let x = 1
  > let y = 2
  > X
  $ cat > b.stagi <<'X'
  > val x : int
  > [%%generated x]
  > [%%generated]
  > [%%generated]
  > [%%generated nope]
  > X
  $ stag check b.stag
  File "b.stagi", line 2, characters 0-15:
  2 | [%%generated x]
      ^^^^^^^^^^^^^^^
  Error: Every item named x is declared elsewhere in the interface
  File "b.stagi", line 4, characters 0-13:
  4 | [%%generated]
      ^^^^^^^^^^^^^
  Error: An interface can have only one unnamed [%%generated] block
  File "b.stagi", line 5, characters 0-18:
  5 | [%%generated nope]
      ^^^^^^^^^^^^^^^^^^
  Error: The implementation has no item named nope to generate
  [1]
  $ cat > b.stagi <<'X'
  > val x : int
  > [%%generated y]
  > [%%generated]
  > X
  $ stag check b.stag
  --- b.stagi
  +++ b.stagi.corrected
  @@ -1,3 +1,5 @@
   val x : int
  -[%%generated y]
  +[%%generated y
  +  val y : int @@ const
  +]
   [%%generated]
  File "b.stagi", line 2, characters 0-15:
  2 | [%%generated y]
      ^^^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ cat b.stagi.corrected
  val x : int
  [%%generated y
    val y : int @@ const
  ]
  [%%generated]

A .stagi with CRLF line ends compares as if it had LF ones.

  $ printf 'val x : int\r\n[%%%%generated\r\n  val y : int @@ const\r\n]\r\n' > b.stagi
  $ stag check b.stag
  module B : sig
    val x : int
    val y : int
  end

print-interface -corrected exits nonzero if the implementation or the
hand-written interface has errors, though it still prints the .stagi (corrected
if the implementation checks). A stale block alone is what it corrects.

  $ printf 'val x : string\n[%%%%generated]\n' > b.stagi
  $ stag print-interface -corrected b.stag
  val x : string
  [%%generated
    val y : int @@ const
  ]
  File "b.stagi", line 1, characters 0-14:
  1 | val x : string
      ^^^^^^^^^^^^^^
  Error: The value x has type int, which is not as general as the type string of the signature
  File "b.stag", line 1, characters 0-9:
  1 | let x = 1
      ^^^^^^^^^
  Note: The module defines it here
  [1]
  $ printf 'val x : int\n[%%%%generated]\n' > b.stagi
  $ stag print-interface -corrected b.stag
  val x : int
  [%%generated
    val y : int @@ const
  ]
  $ cat > c.stag <<'X'
  > let x : int = true
  > X
  $ printf '[%%%%generated]\n' > c.stagi
  $ stag print-interface -corrected c.stag
  [%%generated]
  File "c.stag", line 1, characters 14-18:
  1 | let x : int = true
                    ^^^^
  Error: This expression has type bool but an expression was expected of type int
  [1]

A .stagi with a syntax error still seals its module with the items before the
error, so dependents don't see what it would hide.

  $ cat > d.stag <<'X'
  > type t = int
  > let mk (x : int) : t = x
  > let secret = 5
  > X
  $ cat > d.stagi <<'X'
  > type t
  > val mk : int -> t
  > val oops :
  > X
  $ cat > use_d.stag <<'X'
  > let forge (n : int) : D.t = n
  > let s = D.secret
  > let m = D.mk 1
  > X
  $ stag check d.stag use_d.stag
  File "d.stagi", line 4, characters 0-0:
  4 | 
      ^
  Error: Expected a type, found end of file
  File "use_d.stag", line 1, characters 28-29:
  1 | let forge (n : int) : D.t = n
                                  ^
  Error: This expression has type int but an expression was expected of type D.t
  File "use_d.stag", line 2, characters 8-16:
  2 | let s = D.secret
              ^^^^^^^^
  Error: Unbound value D.secret (the signature of D hides it)
  [1]

print-interface output round-trips: modalities of pointers in declarations,
and manifest types of a sealed submodule named as the signature writes them.

  $ cat > e.stag <<'X'
  > type cell['a, 'p : mode] = { v : ptr['a @@ 'p] }
  > type c2['p : mode] = C of ptr[int @@ 'p]
  > let get (c : cell[int, external]) = c.v
  > module O : sig
  >   module P : sig type q val v : q end
  >   type pq = P.q
  > end = struct
  >   module P = struct type q = int let v = 1 end
  >   type pq = P.q
  > end
  > X
  $ stag print-interface e.stag | tee e.stagi
  type cell['a, 'm0 : mode] = { v : ptr['a @@ 'm0] }
  type c2['m0 : mode] = C of ptr[int @@ 'm0]
  val get : cell[int, external] @ 'm0 -> ptr[int @@ external] @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
  module O : sig
    module P : sig
      type q
      val v : q
    end
    type pq = P.q
  end
  $ stag check e.stag
  module E : sig
    type cell['a, 'm0 : mode] = { v : ptr['a @@ 'm0] }
    type c2['m0 : mode] = C of ptr[int @@ 'm0]
    val get : cell[int, external] -> ptr[int @@ external]
    module O : sig
      module P : sig
        type q
        val v : q
      end
      type pq = P.q
    end
  end

An interface's module implemented by an alias of another file's module is a
fresh abstraction, as with a sealed alias:

  $ cat > key.stag <<'X'
  > module Id = struct
  >   type t = int
  >   let of_int (x : int) : t = x
  > end
  > X
  $ cat > ids.stag <<'X'
  > module Id = Key.Id
  > X
  $ cat > ids.stagi <<'X'
  > module Id : sig
  >   type t
  >   val of_int : int -> t
  > end
  > X
  $ cat > forge.stag <<'X'
  > let forged : Ids.Id.t = 5
  > X
  $ stag check key.stag ids.stag forge.stag
  File "forge.stag", line 1, characters 24-25:
  1 | let forged : Ids.Id.t = 5
                              ^
  Error: This expression has type int but an expression was expected of type Ids.Id.t
  [1]
  $ cat > made.stag <<'X'
  > let made : Ids.Id.t = Ids.Id.of_int 5
  > let leak (x : Ids.Id.t) : Key.Id.t = x
  > X
  $ stag check key.stag ids.stag made.stag
  File "made.stag", line 2, characters 37-38:
  2 | let leak (x : Ids.Id.t) : Key.Id.t = x
                                           ^
  Error: This expression has type Ids.Id.t but an expression was expected of type int
  [1]

print-interface's output, an alias described by two signature modules, used
as the .stagi:

  $ cat > views.stag <<'X'
  > module M : sig
  >   module I : sig type t val mk : int -> t end
  >   module J : sig type t = int end
  > end = struct
  >   module I = struct type t = int let mk (x : int) : t = x end
  >   module J = I
  > end
  > X
  $ stag print-interface views.stag > views.stagi
  $ stag check views.stag
  module Views : sig
    module M : sig
      module I : sig
        type t
        val mk : int -> t
      end
      module J : sig
        type t = int
      end
    end
  end
  $ cat > use_views.stag <<'X'
  > let j : Views.M.J.t = 1
  > let i : Views.M.I.t = 1
  > X
  $ stag check views.stag use_views.stag
  File "use_views.stag", line 2, characters 22-23:
  2 | let i : Views.M.I.t = 1
                            ^
  Error: This expression has type int but an expression was expected of type Views.M.I.t
  [1]

A weakly polymorphic value has no interface: print-interface comments it out.

  $ cat > weak.stag <<'X'
  > let mut r = Nil
  > let keep x = r <- [x]
  > let n = 1
  > X
  $ stag print-interface weak.stag | tee weak.stagi
  (* val mut r : list['_a]: weakly polymorphic, so annotate r *)
  (* val keep : '_a @ 'm0 -> unit @@ const with 'm0 <= global unless pointer_free('_a): weakly polymorphic, so annotate keep *)
  val n : int @@ const
  $ stag check weak.stag
  module Weak : sig
    val n : int
  end

A mode argument of a value that isn't generalized is fixed by its definition:
it prints as that mode, which reads back as it. A signature's mode argument
written once prints as `_`, which reads back as a general variable.

  $ cat > fixed.stag <<'X'
  > type cell['p : mode] = { f : string @ 'p -> unit }
  > let mut c = { f = fun x -> () }
  > module N : sig val c : cell['m] end = struct let c = { f = fun x -> () } end
  > X
  $ stag print-interface fixed.stag | tee fixed.stagi
  type cell['m0 : mode] = { f : string @ 'm0 -> unit }
  val mut c : cell[external] @@ static
  module N : sig
    val c : cell[_]
  end
  $ stag print-interface fixed.stag | diff fixed.stagi -
  $ cat > use_fixed.stag <<'X'
  > let need (x : string @ portable) = ()
  > let set _ = Fixed.c <- { f = fun x -> need x }
  > X
  $ stag check fixed.stag use_fixed.stag 2>&1 | grep Error
  Error: This is nonportable, because the types are unified, then x is passed to the function (at use_fixed.stag:2:29-44), then x is used (at use_fixed.stag:2:43-44), then it is passed to a function (at use_fixed.stag:2:38-44), but must be at most portable, because it is annotated portable (at use_fixed.stag:1:23-31)
  $ cat > use_general.stag <<'X'
  > let need (x : string @ portable) = ()
  > let set (x : string @ portable) = Fixed.N.c.f x
  > let use (x : string @ nonportable) = Fixed.N.c.f x
  > X
  $ stag check fixed.stag use_general.stag | sed -n '/^module Use/,$p'
  module Use_general : sig
    val need : string @ local portable external read_only -> unit
    val set : string @ portable external read_only -> unit
    val use : string @ external read_only -> unit
  end

Whether a value is weak is decided by its type, not by how its line reads:
names with `'_` in them are not weak.

  $ cat > quote.stag <<'X'
  > type t'_u = int
  > let f'_x : t'_u = 1
  > let mut r = Nil
  > X
  $ stag print-interface quote.stag
  type t'_u = int
  val f'_x : t'_u @@ const
  (* val mut r : list['_a] @@ static: weakly polymorphic, so annotate r *)

print-interface round-trips a recursive curried function over a local
closure, its own tail call needing its partial application unbounded.

  $ cat > rec_iter.stag <<'X'
  > let iter (f @ local) l = match l with [] -> () | Cons * (x, rest) -> f x; iter f rest
  > let add x = fun y -> Int.add x y
  > let mk (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
  > X
  $ stag print-interface rec_iter.stag > rec_iter.stagi
  $ stag check rec_iter.stag > /dev/null
  $ stag print-interface rec_iter.stag | diff rec_iter.stagi -
