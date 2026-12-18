The interface `print-interface` prints for a program seals it: its `where`
clauses and `with` constraints say all the program's types need. Each test
program is checked against the interface printed for it (in place of its own
`.stagi`, if it has one), a quarter of them here (see Corpus.shard), so they
run in parallel:

  $ SCRIPT=$PWD/interface_round_trip.sh && cd "$(mktemp -d)"
  $ sh "$SCRIPT" 3 4
  code_run
  core_derive_copy
  core_derive_sexp
  core_option
  core_sexp
  functor_signatures
  interfaces
  places
