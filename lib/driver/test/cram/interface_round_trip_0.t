The interface `print-interface` prints for a program seals it: its `where`
clauses and `with` constraints say all the program's types need. Each test
program is checked against the interface printed for it (in place of its own
`.stagi`, if it has one), a quarter of them here (see Corpus.shard), so they
run in parallel:

  $ SCRIPT=$PWD/interface_round_trip.sh && cd "$(mktemp -d)"
  $ sh "$SCRIPT" 0 4
  arrays
  basics
  core_sexp_conv
  core_shadowing
  core_string
  functor_instances
  functor_interfaces
  sealing
