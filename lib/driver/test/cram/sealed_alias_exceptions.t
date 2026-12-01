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
  File "a.stagi", line 3, characters 2-11:
  3 |   val x : t
        ^^^^^^^^^
  Error: The value x has type A.N.t, which is not as general as the type int of the signature
  File "a.stag", line 3, characters 2-11:
  3 |   let x = 1
        ^^^^^^^^^
  Note: The module defines it here
  [1]

Dependents use it through the interface. (Known bug: a sealed alias
implementing a signature's module hides its members, so these are unbound.)

  $ cat > b.stag <<'X'
  > let f (_ : unit) = raise (A.N.E A.N.x)
  > X
  $ stag check a.stag b.stag
  File "a.stagi", line 3, characters 2-11:
  3 |   val x : t
        ^^^^^^^^^
  Error: The value x has type A.N.t, which is not as general as the type int of the signature
  File "a.stag", line 3, characters 2-11:
  3 |   let x = 1
        ^^^^^^^^^
  Note: The module defines it here
  [1]
  $ cat > c.stag <<'X'
  > let f (_ : unit) = raise (A.N.E 1)
  > X
  $ stag check a.stag c.stag
  File "a.stagi", line 3, characters 2-11:
  3 |   val x : t
        ^^^^^^^^^
  Error: The value x has type A.N.t, which is not as general as the type int of the signature
  File "a.stag", line 3, characters 2-11:
  3 |   let x = 1
        ^^^^^^^^^
  Note: The module defines it here
  File "c.stag", line 1, characters 32-33:
  1 | let f (_ : unit) = raise (A.N.E 1)
                                      ^
  Error: This expression has type int but an expression was expected of type A.N.t
  [1]
