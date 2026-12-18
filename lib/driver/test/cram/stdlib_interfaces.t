print-interface prints the interface of a source of Core in a checkout, as
within the prelude, ignoring its .stagi. Each reads back as a .stagi sealing its
module.

  $ ROOT=$PWD && cd "$(mktemp -d)" && mkdir -p stag/stdlib && cp -RL "$ROOT"/../../../../stag-stdlib stag/ && cp -RL "$ROOT"/../../../../stdlib/core "$ROOT"/../../../../stdlib/prelude stag/stdlib/ && chmod -R u+w stag && cd stag

The checked-in .stagi files seal Core, hiding internal modules and keeping
Core.Lru.t abstract.

  $ stag check stdlib/prelude/prelude.stag > /dev/null && echo "prelude sealed"
  prelude sealed
  $ for expr in \
  >   'Core.Char.Internal.is_between' \
  >   'Core.Map.Internal.create' \
  >   'Core.Lru.Internal.unlink' \
  >   'Core.String.Internal.escape_char' \
  >   'Core.Sexp.Internal.of_sexp_error' \
  >   'Core.Sexp_parser.Context.create' \
  >   'Core.Sexp_printer.Pretty.margin' \
  >   'Core.Sexp_derive.Context.create'
  > do
  >   echo "let x = $expr" > prog.stag
  >   stag check prog.stag 2>&1 | grep -m1 Error:
  > done
  Error: Unbound module Core.Char.Internal
  Error: Unbound module Core.Map.Internal
  Error: Unbound module Core.Lru.Internal
  Error: Unbound module Core.String.Internal
  Error: Unbound module Core.Sexp.Internal
  Error: Unbound module Core.Sexp_parser.Context
  Error: Unbound module Core.Sexp_printer.Pretty
  Error: Unbound module Core.Sexp_derive.Context
  $ echo 'let f (c : Core.Lru.t[int, int, gc]) = c.size' > prog.stag && stag check prog.stag 2>&1 | grep -m1 Error:
  Error: Unbound record field prelude.Core.Lru.size (the signature of Core.Lru hides it)

  $ rm -f stdlib/core/*.stagi

  $ stag print-interface stdlib/core/option.stag | head -3
  default %apply.Stag.Sig.const_vals
  val some : 'a @ 'm0 -> option['a] @ exclave('m0)
  val is_some : option['a] @ _ -> bool @ _

  $ for f in $(ls stdlib/core/*.stag | LC_ALL=C sort); do
  >   stag print-interface $f > interface || echo "$f: print-interface failed"
  >   mv interface ${f}i
  >   if stag check $f > out 2>&1
  >   then echo "$f: seals"
  >   else echo "$f: $(grep -m1 Error: out)"
  >   fi
  >   rm ${f}i
  > done
  stdlib/core/bitset.stag: seals
  stdlib/core/bool.stag: seals
  stdlib/core/buffer.stag: seals
  stdlib/core/bytes.stag: seals
  stdlib/core/char.stag: seals
  stdlib/core/copy.stag: seals
  stdlib/core/copy_free_derive.stag: seals
  stdlib/core/deque.stag: seals
  stdlib/core/doubly_linked.stag: seals
  stdlib/core/free.stag: seals
  stdlib/core/graph.stag: seals
  stdlib/core/hash_set.stag: seals
  stdlib/core/hashtbl.stag: seals
  stdlib/core/heap.stag: seals
  stdlib/core/int.stag: seals
  stdlib/core/intern.stag: seals
  stdlib/core/list.stag: seals
  stdlib/core/lru.stag: seals
  stdlib/core/map.stag: seals
  stdlib/core/memo.stag: seals
  stdlib/core/multimap.stag: seals
  stdlib/core/nonempty_list.stag: seals
  stdlib/core/option.stag: seals
  stdlib/core/ordered_map.stag: seals
  stdlib/core/queue.stag: seals
  stdlib/core/result.stag: seals
  stdlib/core/seq.stag: seals
  stdlib/core/set.stag: seals
  stdlib/core/sexp.stag: seals
  stdlib/core/sexp_derive.stag: seals
  stdlib/core/sexp_parser.stag: seals
  stdlib/core/sexp_printer.stag: seals
  stdlib/core/stack.stag: seals
  stdlib/core/string.stag: seals
  stdlib/core/trie.stag: seals
  stdlib/core/union_find.stag: seals
  stdlib/core/vec.stag: seals
  stdlib/core/worklist.stag: seals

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
