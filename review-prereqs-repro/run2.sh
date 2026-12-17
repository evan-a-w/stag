#!/usr/bin/env bash
# usage: run.sh file.stag  -- runs interpreter and LLVM backends
S=/home/evan/.prigh/worktrees/stag/fix-incr-prereqs/_build/default/bin/stag/main.exe
ulimit -v 8000000
f=$1
echo "--- interp"; timeout 120 $S run $f 2>&1 | head -20
echo "--- llvm"; timeout 300 $S compile $f -o ${f%.stag}.exe 2>&1 | head -20 && timeout 30 ./${f%.stag}.exe 2>&1 | head
