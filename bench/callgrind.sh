#!/usr/bin/env bash
# Instruction counts of the compiled benchmark executables under callgrind
# (wall time on a shared machine is too noisy).
#
#   bench/callgrind.sh [STAG_BUILD] [NAME...]
#
# Needs valgrind: nix shell nixpkgs#valgrind -c bench/callgrind.sh
# STAG_BUILD defaults to the stag_build built in this checkout; NAME defaults
# to every executable benchmark (calls).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
stag_build=${1:-$here/../_build/default/bin/stag_build/main.exe}
shift || true
names=("$@")
if [ ${#names[@]} -eq 0 ]; then names=(calls); fi
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
cd "$here"
for name in "${names[@]}"; do
  "$stag_build" compile "$name" -o "$out/$name.exe"
  valgrind --tool=callgrind --callgrind-out-file="$out/$name.cg" \
    "$out/$name.exe" 2>"$out/$name.log" >/dev/null
  printf '%s: %s instructions\n' "$name" \
    "$(sed -n 's/.*Collected : \([0-9]*\).*/\1/p' "$out/$name.log")"
done
