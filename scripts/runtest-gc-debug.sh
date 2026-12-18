#!/usr/bin/env bash
# Runs the suites that exercise the GC with STAG_GC_DEBUG=1: compiled frames
# filled with junk, a collection at every allocation (unless a test configures
# the GC itself) and freed blocks filled with junk (see docs/perf-calls.md).
#
#   scripts/runtest-gc-debug.sh [DUNE_ARGS...]     eg. -j 4
#
# The tests depend on STAG_GC_DEBUG, so dune reruns them when it changes. It
# builds in its own directory, as a dune running in watch mode would take the
# request over without the variable.
set -euo pipefail
cd "$(dirname "$0")/.."
STAG_GC_DEBUG=1 exec dune build --build-dir _build_gc_debug "$@" \
  @c_runtime/test/runtest \
  @lib/runtime/test/runtest \
  @lib/llvm/test/runtest \
  @stag_runtime/test/runtest
