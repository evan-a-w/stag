# stag

A staged ML: OCaml-like syntax, polymorphic records and variants, and typed
quotes (`.< e >.`) and splices (`.~e`), including compile time splices. See
[docs/syntax.md](docs/syntax.md).

```
stag check FILE...            # typecheck, print the signature
stag run FILE...              # typecheck and evaluate
stag test [-promote] FILE...  # run let%expect_test tests and inline expansions, writing FILE.corrected
stag bench FILE...            # run let%bench benchmarks (see Benchmarking)
stag fmt FILE                 # print FILE formatted
stag fmt -inplace FILE...     # format the files in place
stag fmt -check FILE...       # list the unformatted files on stdout, failing if any
```

`stag fmt` prints to 80 columns, keeping comments where they were (by the
tokens around them) and blank lines between toplevels.

`stag test -print-corrected FILE` prints the corrected file instead, writing
nothing. `-fuel N`, `-max-depth N` and `-time-limit SPAN` bound each phase of
evaluation (compile time, evaluation, each test); they are unlimited by default.

`stag test -compiled` (and `stag-build test -compiled`) runs the tests in a
native binary instead, linked with `-runtime c|stag` (default `c`) and built
with `-O 0..3` (default 0), cached in `_stag/compiled/` by the digest of the
program, those options and the clang. The program's toplevels run in the
binary too. Its output and corrections are as interpreted, except that a
test's uncaught exception points to the test declaration. The runner can
report a single string or a statically identified integer argument. It marks
other payloads as unreported. A test that crashes the
binary, exits or takes longer than `-time-limit` fails, with its output up to
then, and the tests after it run in a new binary, whose toplevels are evaluated
again (their output not shown again): state that earlier tests changed is not
seen by later ones. A toplevel that takes longer than `-time-limit` fails the
run. `-fuel` and `-max-depth` don't apply. `-differential` runs the tests both
interpreted (correcting by its results) and compiled, and reports where they,
or the toplevels' output, differ, failing. For uncaught exceptions it compares
canonical names and any payload reported by both runners. Test workers read
EOF on standard input.

`stag test -js` (and `stag-build test -js`) runs the tests compiled to
JavaScript instead, by `node` from `PATH`, as `-compiled` runs them in a binary
(with the same protocol, so the same output, corrections and handling of
exits and timeouts). The program is checked as `compile --target=js` checks
it, and in stag-build imports the stanzas' `(js_externals)`, so tests can call
`[@@js]` externals, which no other mode can.

A compiled program can only `Stag.Code.run` code (see
[docs/syntax.md](docs/syntax.md#running-code)) if built with
`stag compile -runtime-codegen` (or, in stag-build, the stanza field
`(runtime_codegen)`); otherwise compiling it is an error. Such a binary embeds
the program's source and exports its toplevels. At its first `run`, it loads
the code compiler, `stag_jit_runner.so`: `$STAG_JIT_LIB` if set, else the one
next to the `stag` that built it (`lib/jit/runner/` in the build tree,
`lib/stag/` beside the install's `bin/`). Code is compiled with `clang`, which must
be on `PATH` at run time, once per run site and code value.

A program is a set of files, each a module named after the file
(`foo_bar.stag` is `Foo_bar`). A `foo.stagi` beside `foo.stag` is its interface,
sealing it, and is read with it (see
[docs/syntax.md](docs/syntax.md#interface-files)); `stag print-interface FILE`
prints a file's inferred interface, and `-corrected` its `.stagi` with the
`[%%generated]` blocks regenerated. Errors are reported as OCaml's compiler does:
all of them, by location (the first 50, then how many more), each once, and
not those that only follow from another (uses of what failed to check, names a
failed splice might have defined). A program with errors is not evaluated, nor
are its tests run.

## stag-build

A dune-like build tool for projects (see [examples/calc](examples/calc)). The
project root is the nearest directory, from the current one up, with a
`stag-project` file (empty for now). Each directory under it (except those
starting with `.` or `_`, and symlinks to directories) may have a `stag` file
with one stanza, which owns the `.stag` and `.stagi` files of that directory:

```
(library (name foo) (libraries bar baz))   ; libraries is optional
(executable (name main) (libraries foo))
(test (name foo_test) (libraries foo))
```

Names are unique in the project. Library `foo` is the module `Foo`, with its
files as submodules (`Foo.A`), which refer to each other directly (`A.x`).
A file's `.stagi` seals it, and the library's `foo.stagi` (with no `foo.stag`)
seals `Foo`, hiding internal files (see
[docs/syntax.md](docs/syntax.md#interface-files)). `build` checks a stanza
against the interfaces of the libraries it uses, leaving their sealed
implementations out, and not again while those interfaces and its own files are
unchanged (recorded in `_stag/checked`; `-explain` prints what it checks). If
that fails, eg. as its compile-time code runs a library, it is checked as the
whole program. Other commands check whole programs.
The files of an executable or test are modules of the program themselves. A
program is its libraries, closed transitively, then its own files. Every
library of that closure is visible by name, not only those listed (so no file
of the program can be named after one), and they shadow prims (a library `int`
would hide `Int.*`). Evaluation is as for `stag run` (see
[docs/syntax.md](docs/syntax.md#files)): libraries and files in dependency order, and the
files of each library ordered among themselves likewise.

A stanza may have the field `(compile_time_c_calls)`, letting the `external`s
it declares be called at compile time (see
[docs/syntax.md](docs/syntax.md#external-functions)). Without it, calling one of them
while running compile-time code is an error. The editor uses the same
configuration.

The field `(runtime_codegen)` lets the target's compiled binary (`test
-compiled`, `bench -compiled`) run code with `Stag.Code.run`, as
`stag compile -runtime-codegen` does (see above).

The field `(compiled_only)` runs the target's tests only compiled: `test`
(and `test -differential`) typechecks the target but skips running its tests,
saying so, and `test -compiled` and `test -js` run them. It suits tests too
slow to interpret. It concerns only how `test` runs expect tests: `compile
--target=js` compiles executables, whose expect tests never run, so the field
changes nothing there.

```
stag-build build [-explain]  # typecheck every stanza
stag-build exec NAME         # typecheck and evaluate an executable
stag-build test [NAME...]    # run the expect tests of libraries and tests
stag-build promote           # accept the corrections of failed tests and
                             # stale [%%generated] blocks
stag-build bench [FILTER...] # run the benchmarks of every target
stag-build fmt [-check]      # format every source in place (or only check),
                             # printing the diffs
```

Each target is checked once per command, and not if a library it depends on
has errors. Output at compile time is discarded. Expect tests run in library
and test stanzas, each in its own program, running only the tests of its own
files; those in executables are never run, and warned about. The corrections
of failing files are written to `_stag/PATH.corrected`, with the digest of the
version they correct in `_stag/PATH.digest` (both removed once the tests pass,
or if the target no longer checks), and the diffs printed. A stale
`[%%generated]` block of a `.stagi` fails `build` (and every command that
checks the target), its correction written and promoted the same way. `promote` refuses,
leaving it, a correction whose source is not in the project or has changed
since. Executables cannot take arguments yet (`exec NAME -- ARGS` is
rejected). Nothing else is written: programs are interpreted.

`stag-build test -j N` runs the tests of up to `N` files at once (default: the
number of cores), in every mode. For every `N`, including 1, each file's tests
run in order in a process of their own, forked after the program's toplevels
are evaluated (or, compiled and in JavaScript, in a runner of their own, which
evaluates them again, their output shown once): a test sees what earlier tests
of its file did, but **not what tests of other files did**, so tests can't
rely on state changed by another file's tests. Diagnostics, diffs and
corrections are printed in the same order, and are the same, for every `N`. A
test that crashes its process (eg. by overflowing the stack) fails, after the
output it printed, and the tests after it in its file run in a new process.

## Benchmarking

`let%bench "name" = e` and `let%bench "name" x in [a; b] = e` (see
[docs/syntax.md](docs/syntax.md#benchmarks)) are measured by `stag bench FILE...`
(`-filter SUBSTRING`, repeatable) and `stag-build bench [FILTER...]` (each
target in its own program, as tests are, its benches named `TARGET/NAME`),
modelled on criterion, divan and core_bench:

```
fib/15
  time:      [1.797 ms 1.837 ms 1.878 ms] (mean, 95% CI)
  median:    1.841 ms   stddev: 94.96 us   MADN: 70.69 us
  range:     [1.670 ms 2.071 ms]   p90: 1.926 ms   p99: 2.043 ms
  alloc:     1.407M minor words, 1.773k major words, 5.375 minor GCs, 0.01071 major GCs per iteration
  samples:   20 x 14 iterations (warm-up: 63 iterations in 120.3 ms)
  outliers:  1 of 20 (5.00%): 1 high mild
  change:    [+1.104% +3.212% +5.020%] (95% CI) Performance has regressed.
```

- Each bench starts after a `Gc.compact`. Warm-up runs batches of 1, 2, 4,
  ... iterations for `-warm-up SPAN` (default 1s, and at most 2^24
  iterations), estimating the time of an iteration from the last batch. Then,
  as divan does, `-samples N` (default 100) samples of a fixed number of
  iterations each, chosen so the samples take `-time SPAN` (default 3s) in
  all, and each at least 1000 times the clock's resolution; iterations slower
  than that make fewer samples (at least 10, or 5 with `-quick`), with a
  warning. `-quick` is 100ms, 500ms and 20 samples. The clock is
  `CLOCK_MONOTONIC`. Benches are not limited by `-fuel` etc., which apply to
  evaluating the program.
- Statistics are of the per-iteration time of each sample: the mean with a
  bootstrap confidence interval (10000 resamples, fixed seed), median,
  stddev, MADN (the median absolute deviation scaled by 1.4826, to estimate
  the standard deviation of normal data), min, max, p90/p99, and outliers classified by Tukey's
  fences (mild beyond 1.5 IQR, severe beyond 3). With `-no-alloc`, the GC's
  counters (minor and major words, collections per iteration) are not read.
  They count only the GC's heap: values the compiler (OxCaml) allocates on
  the stack are not words allocated, so compare them only between builds of
  the same compiler.
- `-save-baseline NAME` saves the per-iteration times of the run in
  `_stag/bench/NAME.sexp` (of the project root, or `-baseline-dir` for
  `stag bench`), merged with those already saved; `-baseline NAME` compares
  with them: the bootstrapped change of the mean, regressed or improved, as
  criterion has it, if its whole interval is beyond `-noise-threshold
  PERCENT` (default 2), no change if it includes 0, else within noise. A
  baseline mean of 0 cannot be compared with, benches not in the baseline are
  noted, and a missing baseline is warned of. Baselines are written to a
  temporary file renamed over the old; a malformed one is an error to compare
  with and replaced, with a warning, by `-save-baseline`.
- `-format sexp|json` (`-sexp`, `-json`) prints all results at the end, for
  machines; the default is the human report, bench by bench.
- `-phases` benchmarks the interpreter itself on the program (of each
  target, for `stag-build`) instead: `parse`, `typecheck` (of the parsed
  program, including compile-time splices) and `eval` (of a freshly checked
  program, the checks untimed and made at most 64 at a time). [bench/](bench) is a project of interpreter
  benchmarks (calls, list sorting, strings, pattern matching, staged and
  unstaged power): `cd bench && stag-build bench`.
- The hidden `-fake-clock SPAN` replaces the clock with a fake one moving by
  `SPAN` at each read, for reproducible output in tests.
- `-compiled` (with `-runtime` and `-O`, as for tests) measures the benches
  in a native binary, a server the host sends commands to on its stdin, one
  process for all of a program's benches. It times batches of iterations
  itself, with `CLOCK_MONOTONIC` (or the fake clock), and counts what they
  allocate with the stag runtime's counters (heap and data stack words,
  collections), not comparable with interpreted runs: baselines record
  whether they were compiled, and with which `-runtime` and `-O`, and
  comparing or saving across them is an error. Each iteration's result goes
  through `Sys.opaque_identity`, as do the constants and globals the bench
  expression reads and a parameterised bench's argument, so the optimiser
  can't precompute or drop the work. (Constants within the functions it
  calls are not, as they are part of what is measured.) A parameterised bench's labels are the
  source text of its arguments, which the binary evaluates. A bench that
  raises fails; one that crashes the binary fails, and the next starts a new
  one.

The engine is the library `stag_measure` ([lib/measure/src](lib/measure/src)),
independent of stag, with an injectable `Clock`.

## Library

The compiler is split into libraries, each in `lib/X/src` (library `stag_X`,
tests in `lib/X/test`), with the `stag` and `stag-build` executables in
`bin/stag` and `bin/stag_build`: `common`, `mode`, `types`, `syntax`, `ir`,
`eval`, `treewalk`, `runtime`, `runtime_types`, `runtime_eval`, `typecheck`,
`driver`, `build` (`stag_build`), `lsp`, and `measure`. They provide the pieces for other tools: `Source_file` and
`Driver.check_files` (files to a checked program; `Driver.check_modules` for
modules already parsed), `Driver.eval`, `Expect_test_runner`, `Bench_runner`
(a program's benches) and `Phase_bench`, `Diagnostic` (rendering errors),
`Text_diff`, `Printer` (syntax to source) and `Formatter` (source to formatted
source, keeping comments). `Prelude` is the prelude
([stdlib/prelude/prelude.stag](stdlib/prelude/prelude.stag)), whose
module `Stag` is the syntax as data, which `Syntax_value` converts to and from
`Syntax`, for declarations generated at compile time. The core library, the
stag module `Core`, is the files of [stdlib/core/](stdlib/core) (each a submodule,
`stdlib/core/sexp.stag` is `Core.Sexp`), embedded by the library `stag_core_source`
and added to the prelude by `Prelude`.

In a stag checkout (a directory with a `stag-stdlib` file, like this one;
`Stdlib_checkout`), `stag check`, `run`, `test`, `bench` and `stag lsp` use
the prelude's sources rather than the embedded copy:

- `stdlib/prelude/prelude.stag` and `stdlib/core/*.stag` are checked as the prelude, in
  which `Core`'s modules see each other and prims. `stag check` on them
  prints their signatures, names written as within the prelude, and checks
  any other files given as a program that sees it.
- Programs in the checkout (eg. `tests/`, `bench/`) see the prelude of its
  sources, with the editor's unsaved buffers in `stag lsp`, so changes to
  `Core` are seen without rebuilding (new prims still need one).
- Copies in a `_build` directory are not checkouts, so dune's runs of
  `tests/*.stag` use the embedded prelude.
- Elsewhere, programs use the embedded prelude; `stag lsp` goes to
  definitions of its names in the sources of the checkout it was built in,
  if they are the same as the embedded ones.

Development environment: `nix develop` (or direnv) gives the OxCaml compiler,
its Jane Street libraries, dune, ocamlformat, merlin and ocaml-lsp-server, built
with opam-nix from the oxcaml and upstream opam repositories (`flake.nix`). The
opam solution is checked in per OS as `nix/opam-packages-{linux,macos}.txt`;
after `nix flake update` or changing the requested packages, regenerate them
with `nix run .#resolve` on each OS. Because the macOS sandbox lacks Apple's
libtool, the compiler is built with `ar` instead of it
(`nix/patches/merge-dot-a-files-ar.patch`).

Tests: `dune build @runtest`, then `dune promote` to accept changes.

- Runtime behaviour: stag expect tests in `tests/*.stag` (any new `.stag` file
  there is picked up automatically), run by `stag test -print-corrected`
  with a time and depth limit.
- Types, type errors and compile-time evaluation: OCaml expect tests on stag
  source strings, using `lib/driver/test/source_helpers.mli`.
- Type internals and the parser: OCaml unit tests in `lib/X/test/`.
- The CLI: cram tests in `lib/driver/test/cram/`.

## Editor support

[editors/vscode](editors/vscode) is a VS Code extension: highlighting,
brackets and indentation for `.stag` files, and a client for the language
server `stag lsp` (formatting falls back to `stag fmt` if it cannot start).
`stag.serverPath` sets the stag executable (default: `stag` on PATH).

To install it:

```sh
cd editors/vscode
nix shell nixpkgs#nodejs_22 -c sh -c 'npm ci && npm run package'
code --install-extension stag-*.vsix --force
```

Then either put `stag` on PATH (`dune build @install && dune install`) or
set `stag.serverPath` to `_build/default/bin/stag/main.exe` in this
checkout, so that `dune build` updates it. After rebuilding, run "stag:
Restart Language Server" from the command palette. Rerun the commands above
when `editors/vscode` changes.

`stag lsp` speaks the Language Server Protocol over stdin and stdout
(`lib/lsp/`). It supports:

- Diagnostics, on open, change and save. A document is checked as `stag
  check` or `stag-build` would: in its project (the nearest `stag-project`
  above it), with the open documents' unsaved contents, or standalone
  otherwise. Errors in other files of the project are published for those
  files, and documents that depend on a changed one are checked again, as
  are all documents when files change on disk (if the client watches
  files). Checking is limited (`-max-depth`, `-time-limit`, `-fuel`; by
  default a nesting of 100000 and 5s, and `none` lifts a limit), so a
  compile-time splice cannot hang the server. Checks wait until the client
  has sent nothing for 150ms, so a burst of changes is checked once, at its
  latest version; formatting, semantic tokens and symbols don't wait for
  them.
- Formatting, by `stag fmt` (no edits if the document doesn't parse).
- Semantic tokens: keywords, comments, strings, numbers, operators, staging
  operators (as macros), and names by their syntactic role (types in type
  positions, constructors, fields, modules, variables, parameters, type
  parameters, with a declaration modifier). Values the typechecker resolved
  to functions are tokens of type function.
- Hover (the type of the name or expression under the cursor) and go to
  definition (of variables, toplevel values across files, types,
  constructors and record fields), from the typed tree of the document's
  check, which, with errors, has what did check: inside an expression that
  failed to check, its parts that did.
- Only documents of files (`file:`) and new ones (`untitled:`) are checked:
  others, eg. a diff's old version, could not be checked as in their
  project.
- The outline (`textDocument/documentSymbol`): modules, types and their
  constructors and fields, exceptions, lets, expect tests and benches.

```sh
cd editors/vscode
npm ci && npm run package    # node from nix: nix shell nixpkgs#nodejs_22 -c ...
code --install-extension stag-*.vsix
./test.sh                    # grammar tests and tsc; --integration runs VS Code
```

Its tests need npm packages (and VS Code for `--integration`), so they are not
part of `dune build @runtest`.
