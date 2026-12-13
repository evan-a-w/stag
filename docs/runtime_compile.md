# Asynchronous Runtime Compilation (`Stag.Code.Compiled`)

Design notes for practical runtime compilation in compiled Stag binaries:
out-of-process asynchronous native compilation paired with a small in-process
interpreter so compiled binaries need **no OCaml runtime**, never stall the
main thread on compilation, and still execute generated code immediately
against the live GC heap.

---

## Motivation and architecture overview

Today's `-runtime-codegen` (`lib/jit`) links the OCaml compiler/typechecker
(`stag_jit_runner.so`) directly into the user's binary and runs `clang -shared`
synchronously (~100 ms per new code shape). That pulls the OCaml runtime into
every binary and blocks interactive workloads (Excel recalculation, incremental
SQL queries) whenever new code is generated.

The two-tier architecture splits **execution** (always in-process, directly on
the Stag heap) from **compilation** (out-of-process, asynchronous):

```
┌───────────────────────────────────────────┐
│ Main Stag process (native, no OCaml RT)   │
│                                           │
│  Stag.Code.Compiled.compile code          │
│    ├─ serializes Code_wire + static ids   │ ── Unix socket / pipe ──► ┌──────────────────────────┐
│    ├─ allocates Compiled.t handle         │                           │ stag-jitd (helper proc)  │
│    └─ returns immediately (non-blocking)  │                           │                          │
│                                           │ ◄── shmem status + fd ─── │ 1. Loads program meta 1x │
│  Stag.Code.Compiled.run compiled          │     (atomic release)      │ 2. Checks Code_wire      │
│    ├─ atomic acquire-load status          │                           │ 3. Emits Tier-0 bytecode │
│    ├─ Native_ready -> dlopen once, call   │                           │    (<1 ms)               │
│    ├─ Bytecode_ready -> in-proc VM        │                           │ 4. Compiles Tier-1 .so   │
│    └─ Pending -> wait for Tier-0 / interp │                           │    (LLVM ORC / clang)    │
└───────────────────────────────────────────┘                           └──────────────────────────┘
```

### Key properties

1. **No OCaml runtime in compiled binaries.** The main binary links only
   `libstag_rt` and the small in-process bytecode interpreter (C or Stag). All
   typechecking, lowering, Core IR, and LLVM work happens in the helper process.
2. **Execution stays in-process.** Generated code captures live GC pointers,
   mutable cells, closures, and `Incr` `Node_cell`s from the main process's
   heap, so both Tier-0 interpretation and Tier-1 native execution run directly
   in the main process's address space—no cross-process heap marshalling.
3. **Captures stay separate from compiled code.** As in `Code_wire` today,
   captures are passed as an argument array (`void **captures`) at `run` time;
   only their types and modes are serialized. Ten thousand spreadsheet cells
   with the same formula shape (different captured cells) compile **once** and
   share the same bytecode and `.so`.
4. **Zero-stall hot path.** Checking whether native code is ready is one atomic
   acquire-load (and after `dlopen`, a cached function pointer).
5. **Fault isolation.** If the compiler helper crashes or OOMs on a huge
   generated expression, the main process detects EOF on the control socket,
   marks in-flight jobs `Failed` (or falls back to Tier-0), and can lazily
   respawn the helper.

---

## Tier 0: small in-process interpreter

A compact register/stack bytecode VM in `c_runtime/` (or `stag_runtime/`) that
operates directly on the real Stag heap, data stack, shadow stack, and Go-style
mixed layouts:

- **Direct heap compatibility:** Uses the exact same `Header.t`, type
  descriptors/bitmaps, closures, exceptions, and `stag_gc_alloc` /
  `stag_region_alloc` as native code—so interpreted code can freely call native
  closures, mutate `let mut` cells, unpack first-class modules, resume
  coroutines, and pass values back to native code with zero marshalling.
- **Fast cold start:** Either:
  - **(a) Helper-emitted bytecode:** The helper typechecks `Code_wire` and
    lowers `Compiled.Expr.t` to compact bytecode in `<1 ms` (no LLVM/clang),
    writing it to shmem first (`Bytecode_ready`) before kicking off background
    LLVM compilation (`Native_ready`), **or**
  - **(b) Direct in-process AST/bytecode:** For already-checked quotes, a tiny
    in-process bytecode emitter avoids even the `<1 ms` IPC round-trip on cold
    first run (at the cost of duplicating lowering logic).
  - Option **(a)** is strongly preferred: single source of truth for
    typechecking and monomorphising lowering (`Runtime_eval.Lower`) stays in
    the compiler helper, while the in-process VM stays small (~1–2k LOC) and
    executes a flat, typed-layout bytecode stream.

---

## Process lifecycle, IPC, and shared memory

### Helper process (`stag-jitd`)
- Spawned lazily on the first `Compiled.compile` (or `Stag.Code.run`) call,
  using the companion compiler binary (or `stag jit-worker`) and passing the
  embedded program description + digest once at startup.
- Long-lived for the lifetime of the process (amortizing startup and metadata
  loading across all runtime compilations).
- Can maintain a worker pool (N compiler threads / `clang` subprocesses) and a
  content-addressed on-disk `.so`/`.dylib` cache keyed by
  `(program_digest, wire_hash)` so repeated runs/restarts get instant hits.

### ASLR-safe wire format
Today `Code_wire` passes `static_ptrs` as raw virtual addresses from the main
process. Across processes ASLR differs, so:
- The compiled binary embeds a deterministic static-reference table mapping
  each static `Decl_ref` / `Type_expr` / `Annot` / `Static_data` entry to a
  `uint32_t` index (identical in both processes for the same binary).
- `Code_wire` sends `uint32_t` indices instead of raw pointers.
- Inside the compiled `.so`, calls to program functions (`stag_fn_*`), globals,
  and runtime functions resolve against the main binary at `dlopen` time
  (`-rdynamic` on Linux, `-undefined dynamic_lookup` on macOS), exactly as
  `lib/jit` does today.

### Shared-memory job slots & notification
Each compilation job allocates a slot in a shared-memory ring/arena (`memfd` /
`shm_open`):

```c
enum stag_jit_status {
  STAG_JIT_PENDING        = 0,  // submitted to helper
  STAG_JIT_BYTECODE_READY = 1,  // Tier-0 bytecode available in shmem
  STAG_JIT_NATIVE_READY   = 2,  // Tier-1 .so path written and ready to dlopen
  STAG_JIT_FAILED         = 3,  // compilation/typecheck error message written
};

struct stag_jit_slot {
  _Atomic uint32_t status;      // release-stored by helper, acquire-loaded by main
  uint32_t         error_len;
  uint32_t         bytecode_offset;
  uint32_t         bytecode_len;
  char             so_path[256];
};
```

- **Non-blocking check (`run`, `is_ready`):** single
  `atomic_load_explicit(&slot->status, memory_order_acquire)`.
- **Blocking wait (`wait`):** helper writes the job ID to a per-worker
  completion pipe / `eventfd` (or wakes a futex on `slot->status`) on each
  state transition (`Bytecode_ready`, `Native_ready`, `Failed`), so `wait`
  sleeps with zero busy-polling.
- **Loading & lifetime (`dlopen` / `dlclose`):** on the first `run` (or `wait`)
  after `Native_ready`, the main process calls `dlopen(so_path, RTLD_NOW |
  RTLD_LOCAL)`, resolves `stag_jit_entry`, attaches the existing GC
  `Run_owner` handle (whose finalizer runs `dlclose` and unlinks temporary
  un-cached `.so` files once no closures or `Compiled.t` handles reference it),
  and caches the function pointer in the `Compiled.t` handle.

---

## Surface API changes (`Stag.Code`)

### New `Stag.Code.Compiled` module

```ocaml
module Stag = struct
  module Code = struct
    (* Existing *)
    val run : <'a>{} -> 'a
    val erase : <'a>{} -> Stag.Expr.t

    (* New: explicit handle to asynchronously compiled code *)
    module Compiled : sig
      (** A handle to code submitted for runtime compilation. Holds the
          captured runtime values, the shmem job slot, Tier-0 bytecode once
          ready, and the Tier-1 native entry point once loaded. Traced by GC;
          native code is unloaded via [Run_owner] once unreachable. *)
      type t['a]

      module Status : sig
        type t =
          | Pending
          | Bytecode_ready
          | Native_ready
          | Failed of string
      end

      (** Non-blocking: serializes [code] to the compiler helper and returns a
          handle immediately. Deduplicates identical [(program_digest,
          wire_hash)] compilations in-process while keeping each handle's own
          runtime captures. *)
      val compile : <'a>{} -> t['a]

      (** Executes [t]:
          - If [Native_ready], loads the [.so] on first call and executes native
            code directly.
          - If [Bytecode_ready], executes immediately via the in-process Tier-0
            interpreter.
          - If [Pending], waits briefly for Tier-0 bytecode (not Tier-1 native
            compilation) and interprets it—or runs directly if Tier-0 is
            in-process.
          - If [Failed msg], raises [Code_compile_error msg]. *)
      val run : t['a] -> 'a

      (** Blocks until Tier-1 native compilation finishes (or fails), loading
          the [.so] so subsequent [run] calls hit native code immediately.
          Raises [Code_compile_error] on failure. *)
      val wait : t['a] -> unit

      (** Convenience: [let c = compile code in wait c; c]. *)
      val compile_and_wait : <'a>{} -> t['a]

      (** Non-blocking poll: true iff Tier-1 native code is ready. *)
      val is_ready : t['a] -> bool

      (** Non-blocking detailed status inspection (for metrics/debugging). *)
      val status : t['a] -> Status.t

      (** Tiering wrapper for function quotes: returns a closure that runs via
          Tier-0 while compiling and switches transparently to the Tier-1 native
          entry point once ready, without the caller re-calling [run]. *)
      val compile_fn : <'a -> 'b>{} -> ('a -> 'b)
    end
  end
end
```

### Semantics of existing `Stag.Code.run`

`Stag.Code.run code` remains backwards-compatible and becomes a thin wrapper on
the same machinery:
- Looks up `(wire_hash)` in the process's code cache:
  - If already `Native_ready`, executes the native entry point directly with
    `code`'s captures.
  - Otherwise executes via Tier-0 immediately (and optionally submits for
    background Tier-1 compilation once a shape's run count crosses a hotness
    threshold, so one-shot `Stag.Code.run` calls never waste 100 ms in LLVM!).
- Existing tests that call `Stag.Code.run` in a loop automatically warm up from
  Tier-0 to Tier-1, while tests/callers needing guaranteed native execution on
  the first call use `Compiled.compile_and_wait`.

### Modes, captures, and error handling

- **Capture modes:** Identical to `Stag.Code.run` today (`Code_wire` carries
  `Captures.Modes`; the helper re-typechecks with modes on). `Compiled.t['a]`
  is a normal heap-allocated GC handle (`global`, `Has_pointers`), so captures
  held inside `Compiled.t['a]` must be `@ global` (no stack/region pointers
  escaping into a `Compiled.t`).
- **Mutable captures:** Follow the same rules as `Stag.Code.run` (boxes/ptrs
  and `Incr` `Node_cell` pointers are captured by value as GC pointers and
  shared live with the main process).
- **Errors:** Introduce a prelude exception `Stag.Code.Compile_error of string`
  (raised by `run` / `wait` on `Failed msg`, replacing raw fatal aborts when
  runtime-generated code fails to compile).

---

## Integration with `Incr` (Excel / SQL specialization)

`Compiled.t` plugs directly into `docs/incr.md`'s swappable `RUNNER` design:

1. An Excel formula cell or SQL pipeline starts running immediately with an
   interpreted `RUNNER` (or Tier-0 `Compiled.t`).
2. When a subgraph becomes hot (or is fused via `Incr.Plan`), the runtime calls
   `let c = Stag.Code.Compiled.compile fused_quote` — completely non-blocking.
3. On each stabilization epoch, the scheduler checks `Compiled.is_ready c` (one
   atomic load). As soon as it flips `true`, it runs `Compiled.run c` once to
   instantiate the native `(module RUNNER)` and calls `Expert.Node.swap_runner`
   — zero per-step flag checks on the hot path thereafter.

---

## Migration path from current `lib/jit`

1. **ASLR-safe static-ref indices** in `Code_wire` and `stag_quote.c` (replace
   raw `static_ptrs` addresses with `uint32_t` static table indices).
2. **Helper worker (`stag jit-worker`) + IPC/shmem protocol** reusing the
   existing `lib/jit` compilation pipeline (`Session`, `Core_ir`, `LLVM`,
   `clang -shared`, later LLVM ORC in-process inside the helper).
3. **Small in-process bytecode VM** in `c_runtime/` + bytecode emitter in
   `lib/runtime_eval/` (lowering `Compiled.Expr.t` to flat bytecode; ideally
   done *after* Milestone 2's Go-style mixed layout so the VM uses single-base
   offsets and type descriptors from day one!).
4. **Expose `Stag.Code.Compiled` API** in prelude, typechecker intrinsics,
   Treewalk (immediate no-op/synchronous wrapper), Runtime_eval, and native
   runtime, and drop the in-process `stag_jit_runner.so` OCaml runtime link from
   compiled binaries.
