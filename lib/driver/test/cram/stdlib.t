The sources of the prelude in a stag checkout, marked by its stag-stdlib file,
are checked as the prelude: Core's modules see each other, and prims.

Copies of a checkout in its own _build directory are not checkouts, so the
checkout is made outside it.

  $ ROOT=$PWD && cd "$TMPDIR" && mkdir -p stag/stdlib && cp -RL "$ROOT"/../../../../stag-stdlib stag/ && cp -RL "$ROOT"/../../../../stdlib/core "$ROOT"/../../../../stdlib/prelude stag/stdlib/ && chmod -R u+w stag && cd stag

  $ stag check stdlib/core/option.stag | head -4
  module Core : sig
    module Option : sig
      val some : 'a -> option['a]
      val is_some : option['a] -> bool
  $ stag check stdlib/prelude/prelude.stag | head -4
  type box['a]
  type offset['a, 'b, 'm0 : mode]
  type list['a] = Nil | Cons of box['a * list['a]]
  type option['a] = None | Some of 'a
  $ cd stdlib/core && stag check option.stag ../prelude/prelude.stag | grep -c . && cd ../..
  399

Names in the prelude's sources are as within the prelude, and a file given
twice is checked once.

  $ stag check stdlib/core/sexp.stag ./stdlib/core/sexp.stag stdlib/core/../core/sexp.stag | grep -E 'of_string_many :|^module' 
  module Core : sig
      val of_string_many : string -> result[list[t], Parse_error.t]

Programs in a checkout see the prelude of its sources, not the embedded one,
and may be checked along with them.

  $ mkdir tests && echo 'let x = Core.List.length_plus_one Nil' > tests/t.stag
  $ cat >> stdlib/core/list.stag <<'X'
  > let length_plus_one l = Int.succ (length l)
  > X
  $ cat >> stdlib/core/list.stagi <<'X'
  > val length_plus_one : list['a] @ _ -> int @ _ @@ const
  > X
  $ stag check tests/t.stag
  module T : sig
    val x : int
  end
  $ stag run tests/t.stag
  $ stag check stdlib/core/int.stag tests/t.stag | grep -E '^module|^val'
  module Core : sig
  module T : sig
  $ echo 'let x = Core.List.length_plus_one Nil' > ../outside.stag && stag check ../outside.stag
  File "../outside.stag", line 1, characters 8-33:
  1 | let x = Core.List.length_plus_one Nil
              ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Unbound value Core.List.length_plus_one
  [1]
  $ cp ../outside.stag tests/inside.stag && stag check ../outside.stag tests/inside.stag
  File "../outside.stag", line 1, characters 8-33:
  1 | let x = Core.List.length_plus_one Nil
              ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Unbound value Core.List.length_plus_one
  File "tests/inside.stag", line 1, characters 8-33:
  1 | let x = Core.List.length_plus_one Nil
              ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Unbound value Core.List.length_plus_one
  [1]

Core's files must be modules, and the prelude has no declaration splices.

  $ echo 'let x = 1' > stdlib/core/bad-name.stag && stag check tests/t.stag
  File "stdlib/core/bad-name.stag":
  Error: bad-name.stag is not a valid module file name: it should be a letter followed by letters, digits, _ and ', then .stag
  [1]
  $ rm stdlib/core/bad-name.stag && echo 'let x =' > stdlib/core/broken.stag && stag check stdlib/core/int.stag
  File "stdlib/core/broken.stag", line 2, characters 0-0:
  2 | 
      ^
  Error: Expected an expression, found end of file
  [1]
  $ echo 'include%inline .~(Nil)' > stdlib/core/broken.stag && echo 'end%inline' >> stdlib/core/broken.stag && stag check stdlib/core/int.stag
  File "stdlib/core/broken.stag", line 1, characters 0-22:
  1 | include%inline .~(Nil)
      ^^^^^^^^^^^^^^^^^^^^^^
  Error: This declaration splice failed at compile time: the prelude cannot have declaration splices
  [1]
  $ rm stdlib/core/broken.stag && stag check stdlib/core/int.stag | head -1
  module Core : sig

The preludes of two checkouts are not checked together.

  $ cp -R . ../stag2 && stag check stdlib/core/int.stag ../stag2/stdlib/core/int.stag
  Error: stdlib/core/int.stag and ../stag2/stdlib/core/int.stag are sources of the preludes of different checkouts, which are not checked together
  [1]

Errors are located in their files.

  $ cat >> stdlib/core/bool.stag <<'X'
  > let warn_unused b = match b with true -> 1 | false -> 2 | _ -> 3
  > X
  $ stag check stdlib/core/bool.stag >/dev/null
  File "stdlib/core/bool.stag", line 28, characters 58-59:
  28 | let warn_unused b = match b with true -> 1 | false -> 2 | _ -> 3
                                                                 ^
  Warning: This case is unused [unused-arm]: the cases before it match every value it does
  $ stag check -w -unused-arm stdlib/core/bool.stag >/dev/null
  $ stag check -w @unused-arm stdlib/core/bool.stag >/dev/null
  File "stdlib/core/bool.stag", line 28, characters 58-59:
  28 | let warn_unused b = match b with true -> 1 | false -> 2 | _ -> 3
                                                                 ^
  Error: This case is unused [unused-arm]: the cases before it match every value it does
  [1]
  $ cp "$ROOT"/../../../../stdlib/core/bool.stag stdlib/core/

  $ sed -i.bak 's/Int.succ acc/Int.succc acc/' stdlib/core/list.stag && rm stdlib/core/list.stag.bak
  $ stag check stdlib/core/option.stag
  File "stdlib/core/list.stag", line 16, characters 32-41:
  16 |     | Cons * (_, rest) -> loop (Int.succc acc) rest
                                       ^^^^^^^^^
  Error: Unbound value Int.succc
  [1]
  $ cat >> stdlib/prelude/prelude.stag <<'X'
  > let oops = Prim.Nope.nope
  > X
  $ stag check stdlib/core/list.stag
  File "stdlib/core/list.stag", line 16, characters 32-41:
  16 |     | Cons * (_, rest) -> loop (Int.succc acc) rest
                                       ^^^^^^^^^
  Error: Unbound value Int.succc
  File "stdlib/prelude/prelude.stag", line 1348, characters 11-25:
  1348 | let oops = Prim.Nope.nope
                    ^^^^^^^^^^^^^^
  Error: Unbound value Prim.Nope.nope
  [1]

Prims are only the prelude's.

  $ cd .. && echo 'let x = Prim.String.length' > a.stag && stag check a.stag
  File "a.stag", line 1, characters 8-12:
  1 | let x = Prim.String.length
              ^^^^
  Error: Unbound module Prim
  [1]
  $ stag check a.stag stag/stdlib/core/list.stag
  File "stag/stdlib/core/list.stag", line 16, characters 32-41:
  16 |     | Cons * (_, rest) -> loop (Int.succc acc) rest
                                       ^^^^^^^^^
  Error: Unbound value Int.succc
  File "stag/stdlib/prelude/prelude.stag", line 1348, characters 11-25:
  1348 | let oops = Prim.Nope.nope
                    ^^^^^^^^^^^^^^
  Error: Unbound value Prim.Nope.nope
  [1]

Without the marker, they are programs.

  $ cp "$ROOT"/../../../../stdlib/core/list.stag stag/stdlib/core/ && rm stag/stag-stdlib && stag check stag/stdlib/core/list.stag
  File "stag/stdlib/core/list.stag", line 16, characters 32-40:
  16 |     | Cons * (_, rest) -> loop (Int.succ acc) rest
                                       ^^^^^^^^
  Error: Unbound value Int.succ
  File "stag/stdlib/core/list.stag", line 61, characters 27-35:
  61 |       | false -> nth rest (Int.pred n)
                                  ^^^^^^^^
  Error: Unbound value Int.pred
  File "stag/stdlib/core/list.stag", line 83, characters 24-32:
  83 |     | true -> loop n f (Int.succ i) (Cons (Box.make ( (f i, acc))))
                               ^^^^^^^^
  Error: Unbound value Int.succ
  File "stag/stdlib/core/list.stag", line 114, characters 34-42:
  114 |     | Cons * (x, rest) -> loop f (Int.succ i) rest (Cons (Box.make ( (f i x, acc))))
                                          ^^^^^^^^
  Error: Unbound value Int.succ
  File "stag/stdlib/core/list.stag", line 131, characters 14-22:
  131 |       loop f (Int.succ i) rest
                      ^^^^^^^^
  Error: Unbound value Int.succ
  File "stag/stdlib/core/list.stag", line 176, characters 14-22:
  176 |     | true -> Int.succ n
                      ^^^^^^^^
  Error: Unbound value Int.succ
  File "stag/stdlib/core/list.stag", line 245, characters 43-51:
  245 |     | Cons * (x, rest), true -> loop rest (Int.pred n) (Cons (Box.make ( (x, acc))))
                                                   ^^^^^^^^
  Error: Unbound value Int.pred
  File "stag/stdlib/core/list.stag", line 253, characters 36-44:
  253 |   | Cons * (_, rest), true -> drop (Int.pred n) rest
                                            ^^^^^^^^
  Error: Unbound value Int.pred
  File "stag/stdlib/core/list.stagi", line 53, characters 4-19:
  53 | val length_plus_one : list['a] @ _ -> int @ _ @@ const
           ^^^^^^^^^^^^^^^
  Error: The value length_plus_one of the signature is not defined by the module
  [1]
