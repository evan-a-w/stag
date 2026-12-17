#!/usr/bin/env bash
# usage: run.sh file.stag -- interpreter, LLVM, JS
S=/home/evan/.prigh/worktrees/stag/fix-incr-prereqs/_build/default/bin/stag/main.exe; export PATH=$(cd /home/evan/.prigh/worktrees/stag/fix-incr-prereqs && nix develop -c bash -c "echo \$PATH")
ulimit -v 8000000
f=$1; b=${f%.stag}
echo "--- interp"; timeout 120 $S run $f 2>&1 | head -30
echo "--- llvm"; timeout 300 $S compile $f -o $b.exe 2>&1 | head -30 && timeout 30 ./$b.exe 2>&1 | head -30
echo "--- js"; timeout 300 $S compile --target=js $f -o $b.mjs 2>&1 | head -30 && timeout 30 node $b.mjs 2>&1 | head -30
