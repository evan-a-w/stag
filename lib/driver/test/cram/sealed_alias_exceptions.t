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
    val x : int @@ const
    exception E of t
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

Dependents use it through the interface: the exception takes an A.N.t.

  $ cat > b.stag <<'X'
  > let f (_ : unit) = raise (A.N.E A.N.x)
  > X
  $ stag check a.stag b.stag
  module A : sig
    module N : sig
      type t
      val x : t
      exception E of t
    end
  end
  module B : sig
    val f : unit -> 'a
  end
  $ cat > c.stag <<'X'
  > let f (_ : unit) = raise (A.N.E 1)
  > X
  $ stag check a.stag c.stag
  File "c.stag", line 1, characters 32-33:
  1 | let f (_ : unit) = raise (A.N.E 1)
                                      ^
  Error: This expression has type int but an expression was expected of type A.N.t
  [1]
