A `val mut` holding a function: its values flow both ways, so its type,
curries included, is the signature's exactly. Through a `.stagi`:

  $ cat > n.stag <<'X'
  > let add (k @ local) (y : int) = Int.add (k ()) y
  > let mut f = add
  > let go (k @ local) = f k 1
  > X
  $ cat > n.stagi <<'X'
  > val mut f : (unit -> int) @ local -> (int -> int) @ local
  > val go : (unit -> int) @ local -> int
  > X
  $ stag check n.stag 2>&1 | grep Error
  Error: The value f has type (unit -> int) @ regional -> (int -> int) @ local, which is not as general as the type (unit -> int) @ local -> (int -> int) @ local of the signature

Through a view:

  $ cat > v.stag <<'X'
  > module M : sig
  >   module V : sig
  >     val mut f : (unit -> int) @ local -> (int -> int) @ local
  >   end
  > end = struct
  >   module I = struct
  >     let add (k @ local) (y : int) = Int.add (k ()) y
  >     let mut f = add
  >     let go (k @ local) = f k 1
  >   end
  >   module V = I
  > end
  > X
  $ stag check v.stag 2>&1 | grep Error
  Error: The value f has type (unit -> int) @ regional -> (int -> int) @ local, which is not as general as the type (unit -> int) @ local -> (int -> int) @ local of the signature

A value's access is part of its interface: a `read_only` value prints with
`@@ read_only` (the default being `writable`), so print-interface's output
reads back. So does a `let mut` holding `read_only` values.

  $ cat > ro.stag <<'X'
  > let shared = Ptr.make 1
  > let view (p : ptr[int]) : ptr[int] @ read_only = p
  > let ro = view shared
  > let mut held = view shared
  > let n : int @ read_only = 1
  > X
  $ stag print-interface ro.stag | tee ro.stagi
  val shared : ptr[int]
  val view : ptr[int] @ 'm0 -> ptr[int] @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and read_only <= 'm1
  val ro : ptr[int] @@ read_only
  val mut held : ptr[int] @@ read_only
  val n : int @@ const
  $ stag check ro.stag
  module Ro : sig
    val shared : ptr[int]
    val view : ptr[int] -> ptr[int] @ read_only
    val ro : ptr[int]
    val mut held : ptr[int]
    val n : int
  end

Without the modality, the error says which it needs:

  $ cat > ro.stagi <<'X'
  > val ro : ptr[int]
  > X
  $ stag check ro.stag 2>&1 | grep Error
  Error: This is read_only, because it is annotated read_only (at ro.stag:2:37-46), then the function returns it (at ro.stag:3:9-20), then Ro.ro is used (at ro.stagi:1:0-17), but must be at most writable, because the signature gives ro mode writable (the value's mode needs `@@ read_only`) (at ro.stagi:1:9-17)

Arguments that cross access print without `@ read_only`, which matching
accepts: an implementation may take values at a mode more general than its
signature says. An abstract type crosses as the interface sees it.

  $ cat > cross.stag <<'X'
  > module M : sig type t val mk : int -> t end = struct
  >   type t = int
  >   let mk (x : int) : t = x
  > end
  > let g (x : int @ read_only) = 1
  > let h (x : M.t @ read_only) = 1
  > let k (x : int) : int @ read_only = x
  > X
  $ stag print-interface cross.stag | tee cross.stagi
  module M : sig
    type t
    val mk : int -> t
  end
  val g : int -> int @@ const
  val h : M.t @ 'm0 -> int @@ const with read_only <= 'm0
  val k : int -> int @@ const
  $ stag check cross.stag > /dev/null
  $ stag print-interface cross.stag | diff cross.stagi -

A meet of variables is no modality of a value:

  $ cat > meet.stag <<'X'
  > let x = 1
  > X
  $ cat > meet.stagi <<'X'
  > val x : int @@ meet('a, 'b)
  > X
  $ stag check meet.stag 2>&1 | grep Error
  Error: This mode is invalid: a signature item's modality can't be a variable

A hand-written curried arrow's bare result prints bare: writing its mode
would bound the curry, so a client's tail call giving a local partial
application its last argument would need `[@nontail]`.

  $ cat > cur.stag <<'X'
  > module A : sig
  >   val f : (unit -> int) @ local -> int -> int
  >   val g : (unit -> int) @ local -> (int -> int) @ local
  > end = struct
  >   let f (k @ local) (y : int) = Int.add (k ()) y
  >   let g (k @ local) (y : int) = Int.add (k ()) y
  > end
  > X
  $ stag print-interface cur.stag | tee cur.stagi
  module A : sig
    val f : (unit -> int) @ local -> int -> int
    val g : (unit -> int) @ local -> (int -> int) @ local
  end
  $ stag check cur.stag
  module Cur : sig
    module A : sig
      val f : (unit -> int) @ local -> int -> int
      val g : (unit -> int) @ local -> (int -> int) @ local
    end
  end
  $ stag print-interface cur.stag | diff cur.stagi -
  $ cat > use_cur.stag <<'X'
  > let call (k @ local) = Cur.A.f k 1
  > X
  $ stag check cur.stag use_cur.stag | sed -n '/^module Use/,$p'
  module Use_cur : sig
    val call : (unit -> int) @ local -> int
  end
  $ cat > use_cur.stag <<'X'
  > let call (k @ local) = Cur.A.g k 1
  > X
  $ stag check cur.stag use_cur.stag 2>&1 | grep Error
  Error: This is local, because it is annotated local (at cur.stagi:3:50-55), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at use_cur.stag:1:23-32), but must be at most regional, because a function type fixes it, as the function types are unified

A curried arrow's bare result is as its arguments so far on every axis, not
just locality: so a partial application holding `read_only` or `external`
arguments matches it, and prints back bare.

  $ cat > axes.stag <<'X'
  > module A : sig
  >   val f12 : ptr[int] @ local read_only -> int -> int
  >   val a : ptr[int] @ local external -> int -> int
  > end = struct
  >   let f12 (p : ptr[int] @ local read_only) (y : int) = Int.add p.* y
  >   let a (p : ptr[int] @ local external) (y : int) = Int.add p.* y
  > end
  > let d (f : ptr[int] @ local read_only -> int -> int) = f
  > let e = d (fun (p : ptr[int] @ local read_only) (y : int) -> Int.add p.* y)
  > X
  $ stag print-interface axes.stag | tee axes.stagi
  module A : sig
    val f12 : ptr[int] @ local read_only -> int -> int
    val a : ptr[int] @ local external -> int -> int
  end
  val d : (ptr[int] @ local read_only -> (int -> int) @ local read_only) @ 'm0 -> (ptr[int] @ local read_only -> (int -> int) @ local read_only) @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
  val e : ptr[int] @ local read_only -> (int -> int) @ local read_only @@ portable static
  $ stag check axes.stag > /dev/null
  $ stag print-interface axes.stag | diff axes.stagi -
  $ cat > use_axes.stag <<'X'
  > let call (p : ptr[int] @ local read_only) = Axes.A.f12 p 1
  > X
  $ stag check axes.stag use_axes.stag | sed -n '/^module Use/,$p'
  module Use_axes : sig
    val call : ptr[int] @ local read_only -> int
  end

A curried result written with a mode takes the arguments' modes on the axes
it doesn't name too, so it matches what the bare form does; an axis below
them is written:

  $ cat > written.stag <<'X'
  > module A : sig
  >   val a : ptr[int] @ local external -> (int -> int) @ local
  >   val b : ptr[int] @ local external -> int -> int
  >   val c : ptr[int] @ local external -> (int -> int) @ local gc
  > end = struct
  >   let a (p : ptr[int] @ local external) (y : int) = Int.add p.* y
  >   let b (p : ptr[int] @ local external) (y : int) = Int.add p.* y
  >   let c (p : ptr[int] @ local external) = exclave_ stack_ (fun (y : int) -> y)
  > end
  > X
  $ stag print-interface written.stag | tee written.stagi
  module A : sig
    val a : ptr[int] @ local external -> (int -> int) @ local external
    val b : ptr[int] @ local external -> int -> int
    val c : ptr[int] @ local external -> (int -> int) @ local gc
  end
  $ stag check written.stag > /dev/null
  $ stag print-interface written.stag | diff written.stagi -
  $ cat > written.stagi <<'X'
  > module A : sig
  >   val a : ptr[int] @ local external -> (int -> int) @ local gc
  >   val b : ptr[int] @ local external -> int -> int
  >   val c : ptr[int] @ local external -> (int -> int) @ local gc
  > end
  > X
  $ stag check written.stag 2>&1 | grep Error
  Error: The value a has type ptr[int] @ local external -> (int -> int) @ local external, which is not as general as the type ptr[int] @ local external -> (int -> int) @ local gc of the signature
