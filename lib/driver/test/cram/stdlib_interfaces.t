print-interface prints the interface of a source of Core in a checkout, as
within the prelude, ignoring its .stagi. Each reads back as a .stagi sealing its
module, unless listed below as a gap (see docs/plans.md).

  $ ROOT=$PWD && cd "$(mktemp -d)" && mkdir -p stag/stdlib && cp -RL "$ROOT"/../../../../stag-stdlib stag/ && cp -RL "$ROOT"/../../../../stdlib/core "$ROOT"/../../../../stdlib/prelude stag/stdlib/ && chmod -R u+w stag && cd stag && rm -f stdlib/core/*.stagi

  $ stag print-interface stdlib/core/option.stag | head -3
  val some : 'a @ 'm0 -> option['a] @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
  val is_some : option['a] @ _ -> bool @@ const
  val is_none : option['a] @ _ -> bool @@ const

  $ for f in $(ls stdlib/core/*.stag | LC_ALL=C sort); do
  >   stag print-interface $f > interface || echo "$f: print-interface failed"
  >   mv interface ${f}i
  >   if stag check $f > out 2>&1
  >   then echo "$f: seals"
  >   else echo "$f: $(grep -m1 Error: out)"
  >   fi
  >   rm ${f}i
  > done
  stdlib/core/bool.stag: seals
  stdlib/core/char.stag: seals
  stdlib/core/int.stag: seals
  stdlib/core/list.stag: seals
  stdlib/core/lru.stag: Error: Unbound module Map
  stdlib/core/map.stag: Error: This expression has type '_c @ local -> ('_c @ local -> int) @ local external but an expression was expected of type '_a -> ('_b -> int) @ local external
  stdlib/core/option.stag: seals
  stdlib/core/result.stag: seals
  stdlib/core/sexp.stag: Error: Unbound module Sexp
  stdlib/core/sexp_derive.stag: seals
  stdlib/core/sexp_parser.stag: seals
  stdlib/core/sexp_printer.stag: seals
  stdlib/core/string.stag: seals

A .stagi of Core's seals its module: what it leaves out is hidden from the rest
of Core and from programs.

  $ stag print-interface stdlib/core/char.stag | grep -v is_alphanum > stdlib/core/char.stagi
  $ stag check stdlib/core/char.stag | grep -c is_alphanum
  0
  [1]
  $ echo 'let x = Core.Char.is_alphanum' > prog.stag && stag check prog.stag
  File "prog.stag", line 1, characters 8-29:
  1 | let x = Core.Char.is_alphanum
              ^^^^^^^^^^^^^^^^^^^^^
  Error: Unbound value Core.Char.is_alphanum (the signature of Core.Char hides it)
  [1]
  $ rm stdlib/core/char.stagi
