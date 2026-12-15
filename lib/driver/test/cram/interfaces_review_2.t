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
  (* val keep : '_a @ 'm0 -> unit @ _ @@ const with 'm0 <= global unless pointer_free('_a): weakly polymorphic, so annotate keep *)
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
    val need : string @ portable -> unit
    val set : string @ portable -> unit
    val use : string -> unit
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
