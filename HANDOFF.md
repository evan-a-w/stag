# Handoff: `Stag.Code.run` in compiled binaries, engine B (clang + dlopen)


Branch `plans-code-run`. **First milestone done and committed**: `stag compile
-runtime-codegen` works for closed `run` code calling host toplevels and
reading/writing host mutable globals (`lib/llvm/test/runtime_codegen.t`; the
full `dune build @runtest` passes). Engine A's findings stay in
`docs/plans.md` §4. The docs (README, syntax.md, semantics, plans.md) are not
updated yet.

## Design chosen

- **Opt-in.** `Core_ir.Runtime_codegen.t = { program : string; lib : string }`
  goes to `Lower_ctx.Prog_ctx.create ?runtime_codegen`. Without it, lowering
  `Run` errs as before (the new message names `(runtime_codegen)` and
  `stag compile -runtime-codegen`). Two things still expect the old message:
  `lib/core_ir/test/test_corpus.ml:96` and `lib/llvm/test/compile.t`. Update
  them.
- **Embedding: the sources, checked again deterministically.** Typed IR and
  Eval_lower state have no serialisers, and `Marshal` closures can't cross
  binaries. So the binary embeds `Stag_jit.Program_source.t` as a sexp
  (`{prelude : Prelude_sources.t option (None = embedded); files}`) as a C
  string. The run-time library re-runs `Driver.check_modules` (Runtime_eval,
  `~output:ignore`, no limits), then `Core_ir.Lower.Jit.create`, which calls
  the same `lower_program` with the same `runtime_codegen`. This reproduces
  the host's Fn/Static/Global ids exactly.
  - **Safety check.** With `Linking.Exported_program`, the host exports
    `stag_program_digest`: the MD5 of `Core_ir.Printer.program_to_string`.
    `Session.create` compares it with the digest of its own re-lowering, read
    through `dlsym(RTLD_DEFAULT)`, and errs on a mismatch.
  - **stag-build.** `Program_source.t` also has `modules` (`Module.File` /
    `Group` of library name; group locs are `Loc.none` on re-check, which the
    digest accepts), `compile_time_c_calls` (per-module `C_calls_library`
    list) and `harness` (`Expect_tests of files` / `Benches of files option`,
    `Harness.lower` rebuilds the `Core_ir.Lower.Harness.t` from the driver;
    `Compiled_binary.build` now takes this description, not the lowered
    harness, so host and re-check share the code). `Jit.create ?harness`,
    `with_harness ?runtime_codegen`.
- **Symbol export / toplevel identity.** With `Linking.Exported_program`,
  every `stag_fn_*`, `stag_s_*` and `stag_g_*` gets `External` linkage instead
  of internal/private (`emit.ml`, `internal_linkage`). The host must be linked
  with `-rdynamic` (and `-ldl` on Linux): `Compile.runtime_codegen_link_flags`,
  used by `ir_to_exe ?runtime_codegen`.
  - A JIT module is emitted with `Linking.Jit_module m`. Ids below
    `m.first_fn`, `m.first_static` and `m.first_global` are `Extern_decl` (a
    new `Linkage`; text_builder prints `external global <ty>` with no
    initializer). Everything else is defined `External`, so later modules,
    loaded `RTLD_GLOBAL`, can link to earlier ones.
  - Host globals are therefore the host's own storage. Lazy toplevels go
    through the usual `ensure_global_initialized` with the host's `init_fn`,
    because lowering reuses the same `Global_entry.Value`.
- **Lowering of `Run`** (`lower.ml`, `| Run ->`):
  1. `Code_erase` into a new scalar/shadow slot holding a `Stag.Expr.t`
     (GC-visible).
  2. `Runtime_fn.Jit_run(program_cstr, lib_cstr, site, expr_s, expr_p)`
     returns an entry function pointer. `site` indexes
     `Prog_ctx.run_sites`, which records the result `Type.ty`.
  3. An `Indirect_call` of that entry with `(dst_s, dst_p)`.
- **Entry-point ABI.** Each module defines
  `void stag_jit_entry_<first_fn>(void *dst_s, void *dst_p)` (emit.ml, end of
  `emit`). It registers the full exn-name table and the static-blocks table
  (both replace the old ones; they cover host statics through extern
  addresses), registers the GC roots of the module's new globals, then calls
  the lowered unit, whose epilogue `copy_layout`s the result to dst. Each
  `run` call compiles a fresh module (no cache yet), so the entry runs once.
- **Captures (committed 1dfee8d2).** A quote with `Quote_capture`s lowers
  to `stag_quote_build_captured` (core_ir lower.ml, `Quote` case). For each
  capture it passes a descriptor (template ident stamp, type id, scalar
  bytes, pointer words) and its source memory. Each type id indexes
  `Prog_ctx.capture_tys` (`Lower.Jit.capture_ty`). The C side boxes each
  value in a GC block that a `stag_capture_t` holds through a
  `stag_register_global_roots` slot (refcounted, so it lives as long as any
  AST refers to it). `stag_var_ref_t.capture` points at it on
  `PERSISTENT_LOCAL`, and instantiate/clone/free keep it. `Run` calls
  `stag_code_erase_run`, which erases the capture variables to
  `stag_capture__<i>`. It returns a GC block `[n][type ids][boxes]`, which
  stays in a shadow slot during the call and is passed to `stag_jit_run`
  and to the entry's new third parameter `captures`. `Session.compile`
  reads the type ids, binds `stag_capture__<i>` as embedded values (via
  `Runtime_eval.add_embedded` and `Run_code.Syntax { expr; embedded }`)
  whose storage is the box, so the code reads the live value. Tested in
  runtime_codegen.t (closures, polymorphic values, lifted values).
  Splices/lifts are unaffected (they were already handled by erase).
- **In-process compiler.** `lib/jit/runner` is an `(executable (modes
  shared_object))`, `stag_jit_runner.so` (~60 MB). It contains `Stag_jit`
  (OCaml) plus C stubs:
  - `stag_jit_runner_init()`: runs `caml_startup`.
  - `stag_jit_runner_compile(program, lib, site, expr_s, expr_p, char **error)`:
    returns the entry pointer or NULL with a malloc'd error. It calls the OCaml
    callback `"stag_jit_runner_compile"`, which lazily creates one
    `Session.t`.
  - `Session.compile`:
    1. Decodes the Expr with `Syntax_decode.decode ~decl_ref`. Refs are looked
       up by host static address: `dlsym(stag_s_N)+8` from
       `Jit.decl_refs` / `Static_lift.decl_refs`.
    2. Runs `Runtime_eval.check_run_code` (`Syntax` code, run-site ty,
       `~level:0`).
    3. Runs `Lower.compile_expr ~level:1`, mirroring `run_code`'s check at
       `level-1` and compile at `level`.
    4. Runs `Jit.add`.
    5. Runs `Llvm.Compile.compile_jit_module` (writes `.ll`, `clang -shared
       -fPIC`, plus `-undefined dynamic_lookup` on macOS) into a temp dir,
       `dlopen`s and `dlsym`s the entry, then deletes the file.
  - The `.so` statically includes its own `libstag_rt.a`. It is linked
    `-Bsymbolic` on Linux, so its calls bind to that copy, as on macOS (two-level
    namespaces). Runtime_eval uses its own `stag_rt_create()` instance, and
    the decoder only reads memory.

## Pieces (all committed)

- Everything listed under "Design chosen".
- `c_runtime/stag_jit.c`: `stag_jit_run` (dlopen of `$STAG_JIT_LIB` or the
  embedded `lib` path, `RTLD_NOW | RTLD_GLOBAL`; fatal error on failure). Its
  own archive member, declared in `stag_rt.h`. Self-contained (its own
  `jit_fatal`, only `stag_rt.h`), so the `-runtime stag` archive links it too
  (`stag_runtime/dune`, `stag_jit.o`; cram test in runtime_codegen.t).
- `Stag_jit.Jit_lib.find`: `$STAG_JIT_LIB`, else
  `realpath(exe)/../../lib/jit/runner/stag_jit_runner.so` (build tree), else
  `<bin>/../lib/stag/stag_jit_runner.so` (install stanza in
  `lib/jit/runner/dune`).
- `stag compile -runtime-codegen` (bin/stag/main.ml); rejected with
  `-c`/`--freestanding`.
- `Type_env.ensure_expr_types` ensures `Stag.Expr.t` (and what it reaches)
  where the program uses the `Run` intrinsic: lowering `Run` needs its layout,
  and nothing else in a program that only `run`s declares it.
- `Program_source.expect_tests`: the program was lowered with its expect tests
  as `extra_exprs` (`expect_<i>`, `Program_source.extra_exprs`), which
  `Jit.create ?extra_exprs` reproduces. Used by the native differential
  (`test_native_differential.ml`), which now runs `tests/code_run.stag` with
  `-runtime-codegen` on both runtimes and matches Treewalk. `let mut` locals
  can't be captured (typecheck error, tested in `test_stage_modes.ml`), so
  copying captures into a box is sound.

## Left to do

- macOS: untested, but checked by inspection: the host gets `-rdynamic` (no
  `-ldl`), JIT modules `-undefined dynamic_lookup` (flat lookup finds the
  host first, then earlier modules), and on Linux the runner .so is now
  linked `-Bsymbolic` (`lib/jit/runner/dune`) so that, as with macOS's
  two-level namespace, its own C runtime copy is never interposed by the
  host's runtime (which shares ~90 symbol names with the Stag runtime). The
  tests (runtime_codegen.t, the native differential) use nothing
  Linux-specific, so they are not gated; run them on macOS to confirm.
- `(runtime_codegen)` stanza field: done (`Stanza`, `Program.program_source`,
  threaded through `Test_and_correct.run` / `Compiled_bench.create` into
  `Compiled_binary.build ?program_source`). Cram test
  `lib/driver/test/cram/build_runtime_codegen.t` (library + executable bench
  + test target, both runtimes, error without the field). It applies to the
  stanza of the target being tested/benched (any kind). stag-build has no
  compiled `exec`, so executables only use it through `bench -compiled`.
  Untested: a project using `(compile_time_c_calls)` together with
  `(runtime_codegen)` (the description carries it; add a cram case), and a
  stdlib-checkout prelude via stag-build.
- docs (README stanza field; syntax.md "Running code": clang needed at run
  time, `STAG_JIT_LIB`, code is never freed, about 100 ms per run);
- trim plans.md §4 to engine A + ORC;
- caching modules per code value (each `run` currently compiles a fresh
  module).

## Review focus (when done)

- Captures: lifetime/refcount of `stag_capture_t` in stag_quote.c
  (var_ref clone/instantiate/free, `parse_find_capture`), the GC-visibility
  of the `[n][ids][boxes]` block across `stag_jit_run` + the entry call
  (shadow slot in lower.ml `Run`), and the box layout (scalar words rounded
  up, then pointers) matching `Session.compile`'s storage.

- `lower.ml`: the pass split into `lower_reachable` and incremental
  `collect_reachable_new` (`already_*` filtering).
- `emit.ml`: the linkage choices and the `stag_jit_entry_*` registration.
- Determinism of the re-check (the digest guards it).
- `-Bsymbolic` on the runner `.so` (Linux) and the duplicated C runtime in it.
