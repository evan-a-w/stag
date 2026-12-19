The interface `print-interface` prints for a program seals it: its `where`
clauses and `with` constraints say all the program's types need. Each test
program is checked against the interface printed for it (in place of its own
`.stagi`, if it has one), a quarter of them here (see Corpus.shard), so they
run in parallel:

  $ SCRIPT=$PWD/interface_round_trip.sh && cd "$(mktemp -d)"
  $ sh "$SCRIPT" 2 4
  core_basics
  core_map
  evaluation
  functor_splices
  functors
  splice_scope
