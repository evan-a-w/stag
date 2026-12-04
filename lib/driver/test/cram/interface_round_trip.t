The interface `print-interface` prints for a program seals it: its `where`
clauses and `with` constraints say all the program's types need. Each test
program is checked against the interface printed for it (in place of its own
`.stagi`, if it has one):

  $ TESTS=$PWD/../../../../tests && cd "$(mktemp -d)"
  $ for f in $(ls "$TESTS"/*.stag | sort); do
  >   name=$(basename "$f" .stag)
  >   mkdir "$name" && cp "$f" "$name/" && cd "$name"
  >   if stag print-interface "$name.stag" > "$name.stagi" 2> err; then
  >     stag check "$name.stag" > out 2>&1 || { echo "$name:"; grep Error out; }
  >   else
  >     echo "$name: cannot print"; cat err
  >   fi
  >   cd ..
  > done
  core_derive_sexp:
  Error: Unbound module X
  sealing:
  Error: The module Counter_again does not match its declaration in the signature: it must be an alias of Sealing.Counter
