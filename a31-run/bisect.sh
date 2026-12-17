#!/usr/bin/env bash
# usage: bisect.sh FILE...  runs incr_test -js with only those test files
S=/home/evan/.prigh/worktrees/stag/fix-incr-prereqs/_build/default/bin/stag_build/main.exe
D=/tmp/a31-bis-$$
rm -rf $D; mkdir -p $D/test
cp -r /tmp/a31-sink/sink /tmp/a31-sink/harness /tmp/a31-sink/stag-project $D/
cp /tmp/a31-sink/test/stag $D/test/
for f in "$@"; do cp /tmp/a31-sink/test/$f $D/test/; done
cd $D; ulimit -v 8000000
timeout 1200 $S test -js -time-limit 600s incr_test 2>&1 | grep -E "Stag_js|failed|^Error" | head -5
rm -rf $D
