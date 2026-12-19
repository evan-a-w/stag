Benchmarks compiled to a native binary, with -compiled. The binary times
batches of iterations itself, so the fake clock is passed to it.

  $ cat > fib.stag <<'EOF'
  > let fib n = match Int.lt n 2 with
  >   | true -> n
  >   | false -> Int.add (fib (Int.sub n 1)) (fib (Int.sub n 2))
  > let%bench "fib" = fib 5
  > let%bench "fib" n in [1; Int.add 1 2] = fib n
  > let%bench "list" = [1; 2; 3]
  > exception Boom
  > let%bench "raises" = raise Boom
  > let main = print_endline "main"
  > EOF
  $ alias bench='stag bench -warm-up 1us -time 1us -fake-clock 100ns'
  $ bench fib.stag -compiled -samples 5 -no-alloc -filter fib
  fib
    time:      [0.1000 ns 0.1000 ns 0.1000 ns] (mean, 95% CI)
    median:    0.1000 ns   stddev: 0.000 ns   MADN: 0.000 ns
    range:     [0.1000 ns 0.1000 ns]   p90: 0.1000 ns   p99: 0.1000 ns
    samples:   5 x 1000 iterations (warm-up: 512 iterations in 1.000 us)
    outliers:  none
  fib/1
    time:      [0.1000 ns 0.1000 ns 0.1000 ns] (mean, 95% CI)
    median:    0.1000 ns   stddev: 0.000 ns   MADN: 0.000 ns
    range:     [0.1000 ns 0.1000 ns]   p90: 0.1000 ns   p99: 0.1000 ns
    samples:   5 x 1000 iterations (warm-up: 512 iterations in 1.000 us)
    outliers:  none
  fib/Int.add 1 2
    time:      [0.1000 ns 0.1000 ns 0.1000 ns] (mean, 95% CI)
    median:    0.1000 ns   stddev: 0.000 ns   MADN: 0.000 ns
    range:     [0.1000 ns 0.1000 ns]   p90: 0.1000 ns   p99: 0.1000 ns
    samples:   5 x 1000 iterations (warm-up: 512 iterations in 1.000 us)
    outliers:  none

A parameterised bench's labels are the source text of its arguments.

  $ bench fib.stag -compiled -samples 3 -no-alloc -filter fib/ | grep -v '^ '
  fib/1
  fib/Int.add 1 2

An exception fails its bench, and the others still run.

  $ bench fib.stag -compiled -samples 3 -no-alloc -filter raises -filter fib/1 | grep -v '^ '
  File "fib.stag", line 8, characters 10-18:
  8 | let%bench "raises" = raise Boom
                ^^^^^^^^
  Error: Benchmark raises failed: Uncaught exception Fib.Boom
  fib/1

A bench that crashes the binary fails, and the others still run in a new one.

  $ cat > crash.stag <<'EOF'
  > let%bench "crashes" = Unsafe.Raw_ptr.store_i64 (Unsafe.Raw_ptr.of_int 8) 0 1
  > let%bench "after" = Int.add 1 2
  > EOF
  $ bench crash.stag -compiled -samples 3 -no-alloc | grep -v '^ '
  File "crash.stag", line 1, characters 10-19:
  1 | let%bench "crashes" = Unsafe.Raw_ptr.store_i64 (Unsafe.Raw_ptr.of_int 8) 0 1
                ^^^^^^^^^
  Error: Benchmark crashes failed: Crashed: killed by sigsegv
  after

A toplevel that fails fails every bench.

  $ cat > toplevel.stag <<'EOF'
  > exception Early
  > let unit = print_endline "starting"
  > let x = raise Early
  > let%bench "never" = Int.add 1 2
  > let%bench "nor" = Int.add 1 2
  > EOF
  $ bench toplevel.stag -compiled -samples 3 -no-alloc
  File "toplevel.stag", line 4, characters 10-17:
  4 | let%bench "never" = Int.add 1 2
                ^^^^^^^
  Error: Benchmark never failed: The program's toplevel failed: Uncaught exception Toplevel.Early (exited with code 2)
  File "toplevel.stag", line 5, characters 10-15:
  5 | let%bench "nor" = Int.add 1 2
                ^^^^^
  Error: Benchmark nor failed: The program's toplevel failed: Uncaught exception Toplevel.Early (exited with code 2)
  [1]

Allocation is measured with the stag runtime's counters.

  $ bench fib.stag -compiled -samples 3 -filter list | grep alloc | sed -E 's/[0-9][0-9.]*k?/N/g'
    alloc:     N heap words, N stack words, N GCs per iteration
  $ bench fib.stag -compiled -samples 3 -filter list -sexp | grep -c heap_words
  4

The other runtime and optimisation levels.

  $ bench fib.stag -compiled -runtime stag -O 0 -samples 3 -no-alloc -filter fib/1 | head -1
  fib/1

Baselines record whether they were compiled, and with which -runtime and -O:
comparing or saving across them is an error.

  $ bench fib.stag -compiled -samples 3 -no-alloc -filter fib/1 -save-baseline c > /dev/null
  $ bench fib.stag -samples 3 -no-alloc -filter fib/1 -baseline c
  Error: the baseline c is of compiled (-runtime c -O 2) benchmarks, not interpreted ones
  [1]
  $ bench fib.stag -samples 3 -no-alloc -filter fib/1 -save-baseline c
  Error: the baseline c is of compiled (-runtime c -O 2) benchmarks, not interpreted ones
  [1]
  $ bench fib.stag -compiled -samples 3 -no-alloc -filter fib/1 -baseline c | grep change
    change:    [+0.000% +0.000% +0.000%] (95% CI) No change in performance detected.
  $ bench fib.stag -compiled -O 1 -samples 3 -no-alloc -filter fib/1 -baseline c
  Error: the baseline c is of compiled (-runtime c -O 2) benchmarks, not compiled (-runtime c -O 1) ones
  [1]
  $ bench fib.stag -compiled -runtime stag -samples 3 -no-alloc -filter fib/1 -save-baseline c
  Error: the baseline c is of compiled (-runtime c -O 2) benchmarks, not compiled (-runtime stag -O 2) ones
  [1]

-runtime and -O need -compiled, which -phases excludes.

  $ stag bench -O 1 fib.stag 2>&1 | head -3
  Error parsing command line:
  
    (Failure "-runtime and -O need -compiled")
  $ stag bench -phases -compiled fib.stag 2>&1 | head -3
  Error parsing command line:
  
    (Failure "-phases and -compiled are exclusive")

stag-build bench takes -compiled too.

  $ mkdir project && cd project
  $ touch stag-project
  $ mkdir lib
  $ echo '(library (name lib))' > lib/stag
  $ cp ../fib.stag lib/fib.stag
  $ stag-build bench -compiled -warm-up 1us -time 1us -fake-clock 100ns -samples 3 -no-alloc fib/1 | head -1
  lib/fib/1
  $ ls _stag/compiled | wc -l | tr -d ' '
  1
