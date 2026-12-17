#!/usr/bin/env bash
# quick regression probe set
W=~/.prigh/worktrees/stag/fix-incr-prereqs; S=$W/_build/default/bin/stag/main.exe; B=$W/_build/default/bin/stag_build/main.exe
cd ~/dev/a39-g4 && echo "== g4"; timeout 300 $B exec p 2>&1 | head -4
cd ~/dev/a39-probe; for f in dc5 d9; do echo "== $f"; timeout 60 $S run $f.stag 2>&1 | head -3; done
cd ~/dev/incr-repros/a31-run; for f in order_a order_b spec_reresolve; do echo "== $f"; timeout 60 $S run $f.stag 2>&1 | head -3; done
echo "== e2"; timeout 60 $S run ~/dev/incr-repros/review13-repro/e2_inside_call.stag 2>&1 | head -4; echo
echo "== derive_copy"; timeout 120 $S test $W/tests/core_derive_copy.stag 2>&1 | head -4
cd ~/dev/a39-sinkrepro && echo "== sink p"; timeout 900 $B exec p 2>&1 | head -4
