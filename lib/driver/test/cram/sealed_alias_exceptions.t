A sealed alias's exceptions are in the interface, with the arguments its
signature gives them.

  $ cat > a.stag <<'X'
  > module M = struct
  >   type t = int
  >   let x = 1
  >   exception E of t
  > end
  > module N : sig
  >   type t
  >   val x : t
  >   exception E of t
  > end = M
  > X
  $ stag print-interface a.stag
  module M : sig
    type t = int
    val x : int
    exception E of int
  end
  module N : sig
    type t
    val x : t
    exception E of t
  end
  $ cat > a.stagi <<'X'
  > module N : sig
  >   type t
  >   val x : t
  >   exception E of t
  > end
  > X
  $ stag check a.stag
  module A : sig
    module N : sig
      type t
      val x : t
      exception E of t
    end
  end

Dependents use it through the interface. (Known bug: a sealed alias
implementing a signature's module hides its members, so these are unbound.)

  $ cat > b.stag <<'X'
  > let f (_ : unit) = raise (A.N.E A.N.x)
  > X
  $ stag check a.stag b.stag
  File "b.stag", line 1, characters 26-31:
  1 | let f (_ : unit) = raise (A.N.E A.N.x)
                                ^^^^^
  Error: Unbound constructor A.N.E (the signature of A hides it)
  File "b.stag", line 1, characters 32-37:
  1 | let f (_ : unit) = raise (A.N.E A.N.x)
                                      ^^^^^
  Error: Unbound value A.N.x (the signature of A hides it)
  [1]
  $ cat > c.stag <<'X'
  > let f (_ : unit) = raise (A.N.E 1)
  > X
  $ stag check a.stag c.stag
  File "c.stag", line 1, characters 26-31:
  1 | let f (_ : unit) = raise (A.N.E 1)
                                ^^^^^
  Error: Unbound constructor A.N.E (the signature of A hides it)
  [1]
