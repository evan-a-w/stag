#!/bin/sh
# Checks each program of tests/ whose index (in sorted order) is $1 modulo $2
# against the interface printed for it, in a directory of its own under the
# current one, printing its errors.
tests=$(cd "$(dirname "$0")/../../../../tests" && pwd)
for f in $(ls "$tests"/*.stag | sort | awk -v shard="$1" -v shards="$2" '(NR - 1) % shards == shard'); do
  name=$(basename "$f" .stag)
  mkdir "$name" && cp "$f" "$name/" && cd "$name"
  if stag print-interface "$name.stag" > "$name.stagi" 2> err; then
    stag check "$name.stag" > out 2>&1 || { echo "$name:"; grep Error out; }
  else
    echo "$name: cannot print"; cat err
  fi
  cd ..
done
