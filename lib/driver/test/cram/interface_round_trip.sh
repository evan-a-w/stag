#!/bin/sh
# Checks each program of tests/ in shard $1 of $2 (see Corpus.shard) against
# the interface printed for it, in a directory of its own under the current
# one, printing its name, then its errors.
here=$(cd "$(dirname "$0")" && pwd)
tests=$(cd "$here/../../../../tests" && pwd)
shard="$here/../../../common/test_support/bin/corpus_shard.exe"
for file in $("$shard" "$tests" "$1" "$2"); do
  name=$(basename "$file" .stag)
  echo "$name"
  mkdir "$name" && cp "$tests/$file" "$name/" && cd "$name"
  if stag print-interface "$name.stag" > "$name.stagi" 2> err; then
    stag check "$name.stag" > out 2>&1 || { echo "$name:"; grep Error out; }
  else
    echo "$name: cannot print"; cat err
  fi
  cd ..
done
