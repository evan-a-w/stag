# Handoff: running generated code at run time (docs/plans.md section 4)

## State

- Branch `plans-code-run`, rebased onto `main`. Step 1 is committed and the
  full suite passes (`dune build @runtest`).
- Step 1 (done): `Stag.Code.run : <'a>{} -> 'a` (`Intrinsic.Run`) in the
  typechecker, Treewalk (`apply`, code values carry their `level`) and
  Runtime_eval (`run_code` in `runtime_eval.ml`: instantiates the code with
  fresh binders, re-checks it at the run site's type through the hook the
  typechecker installs (`Interpreter.set_check_code`,
  `Typecheck.check_run_code`), so each spliced fragment gets its own instance,
  then compiles it with embedded values as frame locals (no persistent
  entries/roots, except polymorphic `Poly_fn`/`Poly_value` ones); binder infos
  are dropped after compiling unless the code contains quotes;
  `Compiled.Intrinsic_info` replaces `array_info`). Treewalk doesn't re-check
  (it needs no types), so check-time errors of run code (eg. a compile-time
  run using the toplevel being checked) are Treewalk "Unbound ident" errors
  there. Tests: `tests/code_run.stag` (also in the Runtime_eval
  differential corpus), `lib/driver/test/test_code_run.ml`, and
  `lib/llvm/test/compile.t` (compiling `run` is an error).
  `test_native_differential.ml` skips `code_run.stag`.
  Docs: `docs/syntax.md`, "Running code".
- Not started: steps 2 (serialised program + toplevel table), 3 (engine A),
  4 (engine B), and the opt-in (`(runtime_codegen)`, `stag compile` flag),
  which is only meaningful with an engine.

## Findings for engine A (also in docs/plans.md section 4)

- Linking works as a shared object: a dune `(executable (modes
  shared_object) (libraries stag_runtime_eval))` gives a ~50 MB `.so`; a C
  `main` linked by clang against it with `-Wl,-rpath,...` can `caml_startup`
  and call an OCaml `Callback.register`ed function. `(modes object)` fails
  (static libffi/libpthread wanted).
- Compiled code values don't hold embedded values (only the ident,
  `STAG_VAR_PERSISTENT_LOCAL`) nor types. Two options are written in
  plans.md; the quote-site-index one also covers captures.
- Runtime_eval's closures/code/types are OCaml-payload handles; compiled
  closures are code-pointer blocks; exception tags differ; `Rt`'s custom
  handle finalizer conflicts with C quote handles on one `stag_rt_t`;
  compiled toplevels initialise lazily. Each needs bridging (see plans.md).

## Suggested order for engine A

1. C runtime: dispatch handle finalizers by kind; `Rt` over an existing
   `stag_rt_default()` instance.
2. Opt-in flag + stanza field; Core_ir lowers `Run` to a runtime call
   carrying a run-site index (result type serialised) when opted in.
3. Embed the program (sources in check order, so the embedded library
   re-checks it deterministically) and a toplevel table (storage addresses,
   init fns, exception tags).
4. First milestone without captures or crossing closures: erase path
   (`stag_rt_code_erase` → `Syntax_decode` → check at the run site's type →
   `compile_expr` → eval → write result to `dst_s`/`dst_p`).
5. Closures across (trampolines per `Calling_conv` class), exceptions across,
   captures (new wire node + GC scanning).
