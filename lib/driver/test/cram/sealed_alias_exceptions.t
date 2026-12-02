A sealed alias's exceptions are in the interface, with the arguments its
signature gives them. Exporting the exception through both paths with
different arguments is fine while the target is seen through no seal (it
reveals nothing a reader can't see through the target), and so is hiding one
path in the interface.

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

In a file, as in any module, a view of a module seen through no seal may give
its exceptions other arguments: the target already shows them.

  $ mkdir files && cd files
  $ cat > f.stag <<'X'
  > module T = struct type a = int let x = 1 exception E of a end
  > module I : sig type a val x : a exception E of a end = T
  > module K = struct module J : sig type a = int exception E of a end = T end
  > let reveal (v : I.a) : int = match I.E v with K.J.E n -> n | _ -> 0
  > X
  $ stag check f.stag
  module F : sig
    module T : sig
      type a = int
      val x : int
      exception E of a
    end
    module I : sig
      type a
      val x : a
      exception E of a
    end
    module K : sig
      module J : sig
        type a = int
        exception E of a
      end
    end
    val reveal : I.a -> int
  end

Hiding the target in the file's interface, the views are checked from outside
it. A sealed alias has no signature to edit: the error says to define it as an
alias.

  $ cat > f.stagi <<'X'
  > module I : sig type a val x : a exception E of a end
  > module K : sig module J : sig type a = int exception E of a end end
  > X
  $ stag check f.stag 2>&1 | grep Error
  Error: The exception F.K.J.E takes other arguments than F.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, define `module K.J = I`
  $ cd ..
