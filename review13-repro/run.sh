#!/usr/bin/env bash
# usage: run.sh file.stag -- interpreter, LLVM, JS (binary from the fix-incr-prereqs worktree)
W=${W:-$HOME/.prigh/worktrees/stag/fix-incr-prereqs}
S=$W/_build/default/bin/stag/main.exe
T="timeout"
command -v timeout >/dev/null || T="gtimeout"
f=$1; b=${f%.stag}
echo "--- interp"; $T 120 $S run $f 2>&1 | head -30
echo "--- llvm"; $T 300 $S compile $f -o $b.exe 2>&1 | head -30 && $T 30 ./$b.exe 2>&1 | head -30
echo "--- js"; $T 300 $S compile --target=js $f -o $b.mjs 2>&1 | head -30 && $T 30 node $b.mjs 2>&1 | head -30
