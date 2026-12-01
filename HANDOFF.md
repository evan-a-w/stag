# Handoff: `Stag.Code.run` in compiled binaries, engine B (clang + dlopen)

Branch `plans-code-run`. Earlier commits: `run` works in Treewalk and
Runtime_eval; compiling it errs. Everything below is **uncommitted**. The last
`dune build` (default target, including `lib/jit/runner/stag_jit_runner.so`)
passed. `dune build @runtest` has **not** been run, ocamlformat has **not** been
run, and **no** tests were written. Engine A's findings stay in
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
  - **Limits.** Only flat `stag compile` file lists are covered. stag-build
    module groups, the harness (compiled tests/benches) and
    `compile_time_c_calls` are not yet in `Program_source`. The harness changes
    lowering, so the description must also say which harness to rebuild.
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
- **Captures: not done.** `stag_code_erase` handles only closed code. Plan
  (plans.md B): captured values become extra entry arguments. That needs a
  quote-site index instead of erase, or a capture wire node.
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
  - The `.so` statically includes its own `libstag_rt.a`. On Linux, with the
    host's `-rdynamic`, its calls interpose to the host's copy. Runtime_eval
    uses its own `stag_rt_create()` instance either way, and the decoder only
    reads memory. macOS two-level namespaces mean no interposition; that is
    probably fine but untested.

## Uncommitted changes, by piece

All of this builds (last `dune build` was clean); none of it is tested.

- `lib/eval/src/run_code.ml{,i}` (new): `Typed | Syntax`. The `set_check_code`
  hook now takes `Run_code.t` (`interpreter_intf.ml`, `interpreter.mli`,
  `runtime_eval.ml`, `typecheck.ml` `check_run_code`, both `import.ml`s).
  `Runtime_eval.check_run_code` was added.
- `syntax_decode.ml{,i}`: `?decl_ref` reader.
- `lib/core_ir/src`:
  - `runtime_codegen.ml{,i}` (new).
  - `runtime_fn` gains `Jit_run`.
  - `lower_ctx` gains `runtime_codegen` and `run_sites`.
  - `static_lift` gains `expr_layout` and `decl_refs`.
  - `lower.ml`: `collect_reachable_new ~visited` returns only new fns/globals;
    passes 1–3 moved into `lower_reachable`; there is a `Lowered.t` record;
    `lower_program` gets `?runtime_codegen ?keep ()` and returns `Lowered.t`;
    `of_lower ?runtime_codegen`; new `module Jit` (`create`, `program`,
    `run_site_ty`, `decl_refs`, `add`).
  - `lower.mli` exposes these.
- `lib/llvm/src`:
  - `linking.ml{,i}` (new): `Program | Exported_program | Jit_module`,
    `entry_symbol`, `digest_symbol`, `program_digest`, `static_symbol`.
  - `emit.ml`/`emit_intf.ml`/`emit.mli`: `?linking`.
  - `ir_builder_intf`/`text_builder`: `Extern_decl`.
  - `compile.ml{,i}`: `?runtime_codegen` on `emit_llvm_ir`, `ir_to_exe` and
    `compile_to_exe`; new `compile_jit_module`.
  - `stag_llvm.ml{,i}` export `Linking`.
- `lib/jit/src` (new library `stag_jit`): `program_source`, `session`,
  `stag_jit_stubs.c` (`dlsym_default`, `dlopen`, `read_cstring`).
- `lib/jit/runner` (new): the shared object described above.

## Left to do, in order (first milestone)

1. **`c_runtime/stag_jit.c`**: add it to `c_runtime/dune` names. It is a
   separate archive member, so only `run`-using binaries pull in `dlopen`.
   - Define `void *stag_jit_run(const char *program, const char *lib,
     int64_t site, void *expr_s, void *expr_p)`.
   - On first use, `dlopen(getenv("STAG_JIT_LIB") ?: lib, RTLD_NOW |
     RTLD_GLOBAL)`, `dlsym` both runner functions, and call `init`.
   - On error, `stag_rt_fatal("Stag.Code.run: %s")`.
   - Check that `Runtime_fn.Jit_run`'s signature in `runtime_fn.ml`
     (`[Ptr Raw; Ptr Raw; I64; Ptr Raw; Ptr Raw] -> Ptr Raw`) matches and
     that emit declares it.
   - Also check `stag_rt.h`.
2. **Locate the runner `.so` (`Stag_jit.Jit_lib.find`).** Order:
   - `STAG_JIT_LIB`;
   - `realpath(Sys.executable_name)/../../lib/jit/runner/stag_jit_runner.so`
     (build tree);
   - `<bin>/../lib/stag/stag_jit_runner.so` (install; add an install stanza).

   bin/stag's dune needs a dep on the `.so`.
3. **`stag compile -runtime-codegen`** (bin/stag/main.ml, `compile_command`):
   - Build `Program_source.create ?prelude files`. For the prelude, use
     `Prelude_choice.Checkout` → `Stdlib_checkout.sources`, else None.
   - Pass `~runtime_codegen:{program = to_string; lib}` to `of_lower`, and
     `~runtime_codegen:true` to `compile_to_exe`.
   - Reject the flag together with `-c`/`--freestanding`.
4. **First-milestone test** (a closed `run` returning an int that calls a
   toplevel): cram test in `lib/llvm/test` (see `compile.t`) for the opt-in
   error and a compiled run. clang is already needed there. Debug the digest
   match first: if it differs, diff the two `Printer` outputs (the re-check
   must mirror `Pipeline.check`: parse_recovering vs parse, warnings).
5. Update the old-message expectations (test_corpus, compile.t). Run
   ocamlformat, then `nix develop -c timeout 2400 dune build @runtest`.
   Commit "😊".
6. Then:
   - un-skip `code_run.stag` in `test_native_differential.ml:167` (needs
     captures if that file uses them; check);
   - captures (entry arguments);
   - `(runtime_codegen)` stanza field: `Stanza` field, plus the
     `Program_source` module-group + harness + `compile_time_c_calls`
     variants, threaded through `Compiled_binary.lower`;
   - docs (README stanza field; syntax.md "Running code": clang needed at run
     time, `STAG_JIT_LIB`, code is never freed, about 100 ms per run);
   - trim plans.md §4 to engine A + ORC;
   - consider caching modules per code value.

## Review focus (when done)

- `lower.ml`: the pass split into `lower_reachable` and incremental
  `collect_reachable_new` (`already_*` filtering).
- `emit.ml`: the linkage choices and the `stag_jit_entry_*` registration.
- Determinism of the re-check (the digest guards it).
- Interposition of the duplicated C runtime inside the runner `.so`.
