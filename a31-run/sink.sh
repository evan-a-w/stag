#!/usr/bin/env bash
# usage: sink.sh MODE  (interp|compiled|js)
W=/home/evan/.prigh/worktrees/stag/fix-incr-prereqs
S=$W/_build/default/bin/stag_build/main.exe
cd /tmp/a31-sink
ulimit -v 12000000
start=$(date +%s)
case "$1" in
  interp) timeout 3600 $S test -time-limit 1800s > /tmp/a31-run/sink.$1.log 2>&1; rc=$? ;;
  compiled) timeout 3600 nix develop $W -c $S test -compiled -time-limit 1800s > /tmp/a31-run/sink.$1.log 2>&1; rc=$? ;;
  js) timeout 3600 nix develop $W -c $S test -js -time-limit 1800s > /tmp/a31-run/sink.$1.log 2>&1; rc=$? ;;
esac
echo "$1 rc=$rc elapsed=$(( $(date +%s) - start ))s"
tail -8 /tmp/a31-run/sink.$1.log
