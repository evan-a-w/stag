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
