# Call overhead of compiled code

## What the shadow stack is for

The GC (`c_runtime/stag_gc.c`, `stag_runtime/gc.stag`) is a precise,
non-moving mark-sweep collector. Its roots are the globals registered with
`stag_register_global_roots_desc` and the frames of the *shadow stack*: a
stack of frames, separate from the machine stack, which compiled code pushes
for each function whose `Core_ir.Fn.frame` traces pointers. A frame is

```
prev  : the frame below (ptr)
desc  : a fixed header (inline bitmap, or a pointer to a type descriptor)
data  : the function's frame words, [desc] saying which are GC pointers
```

Core IR keeps every value that must survive a call in a frame slot (memory),
never only in an SSA register, so the frames hold every pointer the GC must
see. LLVM knows nothing of the GC: the frame is memory reached through a
global, so LLVM keeps the stores to it before every call and reloads after.

Besides roots for marking, the shadow stack is used by

- exceptions: a handler (`stag_exn_frame_t`) records the innermost frame
  when it is installed, and raising pops the frames above it
  (`stag_shadow_unwind_rt`);
- regions: `Clear_all_dead_region_ptrs` clears the frame's pointers into
  regions that were exited (`stag_clear_dead_region_ptrs_frame`), and the
  GC's invariant check rejects dangling region pointers in frames;
- the OCaml side (`Rt.shadow_*`, `Runtime_eval`) pushes frames of its own on
  a runtime instance, and the tests read slots by index.

Coroutines are stackless (their frames are values), so they don't use it.

## What made calls slow

Profiling sink (an incremental computation library) showed per call:
`stag_rt_shadow_push_frame` 46% of all instructions, its `memset` 10%, frame
descriptor validation 6%: about 900 instructions for a trivial function. Each
push

1. called into the runtime (`stag_shadow_push_frame` → `stag_rt_require_default`
   → `stag_rt_shadow_push_frame`), an opaque call LLVM can't inline;
2. validated the descriptor (`stag_validate_fixed_header`, dozens of branches);
3. appended an entry to a side table (`slot_index`) mapping each frame to its
   absolute slot index, for `O(1)` indexed access (`Rt.shadow_get`);
4. `memset` the whole frame, pointer words and scalars alike;

and each pop called back into the runtime. Bigger functions have bigger
frames, and paid per word, so inlining (manual, or LLVM's) made it worse.

## Design

The fast path of push and pop is a handful of inline LLVM instructions; the
runtime is called only when crossing a chunk boundary.

- **Bump-allocated frames in chunks.** The part of the shadow stack compiled
  code uses is `struct stag_shadow_stack_abi {top; limit; frame; chunk_start}`,
  and a frame is `struct stag_shadow_frame {prev; desc; data[]}`. They, the
  chunks, the exception frame and the chunk size are defined once, in
  `lib/runtime/gen/gen_abi.ml`, which generates the C structs (`stag_abi.h`,
  embedded by both runtimes, with static assertions of their layout) and
  their offsets for OCaml (the emitter) and Stag (`stack.stag`, `exn.stag`).
  Compiled code reaches it through the
  global `stag_shadow_current`: in the C runtime, `stag_rt_set_default` (its
  only writer, with the default runtime itself) points it at the default
  runtime's stack, and before initialisation at an empty stack
  (`top = limit = NULL`), so a push takes the slow path, which fails. The
  Stag runtime's own code is freestanding: `Emit` compiles it only if
  `Core_ir.Verify.check_freestanding` passes, which rejects frames, so the
  slow paths can't recurse.

  Push: `frame = top; if (limit - top < bytes) frame = stag_shadow_enter_chunk(bytes) else top += bytes;
  frame->prev = ss->frame; frame->desc = DESC; ss->frame = frame`.

  Pop: `ss->frame = frame->prev; if (frame == chunk_start) stag_shadow_leave_chunk() else top = frame`.

  `chunk_start` is the first frame of the current chunk (NULL in the bottom
  chunk, which is never left), so popping it restores the previous chunk's
  `top`/`limit`/`chunk_start`, which `enter_chunk` saved in the new chunk's
  header. The chunk after the current one is kept for reuse, so a call
  sequence oscillating at a boundary doesn't allocate. The slow paths are
  `cold`, so LLVM lays the fast path out straight.

- **No side table.** Frames are found by walking `prev`. Indexed slot access,
  depth and slot counts (`Rt.shadow_get`/`set`/`depth`/`slot_count`, only for
  tests and debugging) walk the frames. Exception handlers record the
  innermost frame pointer instead of a depth, and unwinding pops until it.

- **Initialise only pointer words.** Only words the descriptor marks as
  pointers are zeroed (per maximal run of set bits), as the GC reads no
  others. Scalar slots are written before they are read (checked by the
  debug mode below, which fills them with junk).

- **Validate descriptors where they are used, not where they are pushed.**
  Compiled code's descriptors are constants the compiler built, so pushing
  them doesn't check them; the GC checks each frame's descriptor when it
  scans it (one check per frame per collection rather than per call), so a
  corrupt frame still fails loudly. Pushes from C/OCaml (`stag_rt_shadow_push_frame`)
  keep validating at push. Likewise the allocation entry points compiled code
  calls (`stag_gc_alloc`, `stag_region_alloc`, ...) trust its headers; a
  runtime built with `-DSTAG_RT_DEBUG` checks them all (`c_runtime/test`
  builds and tests both).

- **No frame for functions in which the GC can't run.** A function none of
  whose instructions can collect (`Core_ir.Instr.Op.can_collect`: GC
  allocation and every call; region allocation, stores, exception handler
  setup etc. don't) has no safepoint, so no pointer of it can be live across
  one: its frame is an `alloca`, which LLVM can promote to registers, making
  small leaf functions cheap and inlinable, unless its address escapes: a
  function with regions passes it to the runtime to clear (below), so its
  frame stays in memory. `Tail_call` pops the frame
  before the call, so it isn't a safepoint of the caller. Its frame keeps its
  descriptor, so `Clear_all_dead_region_ptrs` still clears its pointers into
  exited regions (an inactive union word, say, that would otherwise be
  copied out). That clearing stays dynamic (pointers into the dead part of
  the data stack), as it was: the frame doesn't record which slots hold
  values of the exited region (after `exclave`, slots bound in it may hold
  heap values still in use), so clearing slots statically would need that
  per-slot mode information from lowering.

## Debug mode

Setting the environment variable `STAG_GC_DEBUG` (`Llvm.Gc_debug`) turns on
checks of what the GC and compiled code assume of each other, for testing:

- Compiling with it fills the frame words the GC doesn't trace with junk
  when a frame is allocated, so reading a scalar before writing it changes
  the output. It can't show LLVM exploiting such a read: the junk-filled
  word is defined, so LLVM can't treat the read as `undef`, while without
  junk the alloca'd frame's words are `undef` and LLVM may fold the read to
  anything; only reading the IR shows that.
- Running with it makes both runtimes' default GC configuration collect at
  every allocation (no threshold: `space_overhead = min_words = 0`), so a
  pointer not rooted across an allocation is freed, and fills freed heap
  blocks with junk, so reading through it changes the output. A GC
  configuration set explicitly (`Rt.create ~gc_config`,
  `stag_rt_set_gc_config`) replaces the default: tests of what a collection
  does at a given point ask for collections only when they collect
  (`manual` in `lib/runtime/test/import.ml`, `manual_gc` in
  `c_runtime/test/test_rt.c`), and may then leave garbage unrooted.

`scripts/runtest-gc-debug.sh` runs `c_runtime/test`, `lib/runtime/test`,
`stag_runtime/test` and `lib/llvm/test` with it; they pass with it as without
(the tests depend on the variable, so dune reruns them when it changes). The
shadow stack's own tests (`lib/llvm/test/test_shadow_chunks.ml`) run with it
always.

What it found when first run: a test reading padding through
`Unsafe.transmute` (undefined; it relied on frames being zeroed), tests of
`Rt` and `libstag_rt.a` keeping addresses unrooted across allocations,
`stag_code_erase_run` storing its first result in `*dst_ast_bytes_p` before
allocating its second (it now roots the first itself until both are made,
so the out-pointer needn't be a root), and counts of JIT'd modules unloaded that
depend on when collections happen (checked against bounds in debug mode).

## Results

Instructions under callgrind (`bench/callgrind.sh`), before → after:

| benchmark | before | after | |
|---|---|---|---|
| `bench/calls` | 3,497M | 1,204M | 2.9× |
| sink `bench/chain` | 21,492M | 4,840M | 4.4× |
| sink `bench/fan` | 10,393M | 2,337M | 4.4× |
| sink `bench/bind` | 24,399M | 5,439M | 4.5× |

Shadow stack operations no longer appear in sink's profile; what remains is
copying (`memcpy`, 15%), region enter/exit (12%) and allocation.

## What this leaves on the table

- Frames still hold every slot of a function that may collect, scalars
  included, and every pointer slot stays rooted for the whole call, whether
  or not it is live across a safepoint. LLVM can't keep scalars of such
  functions in registers across calls, and dead pointers are retained until
  the function returns.
- A frame is pushed on entry even on paths that never reach a safepoint
  (eg. the base case of a recursion).
- Every pointer is stored to memory before each call and reloaded after.

Liveness-based root maps (rooting only the pointers live across each
safepoint, as slots assigned by the compiler) would fix the first and the
third partly; splitting the frame into a traced part and an `alloca` for the
scalar slots would let LLVM promote scalars. Both need Core IR to know which
slots are pointers per safepoint rather than per function.

## Migrating later to statepoints / stack maps

The principled end state is LLVM's `gc.statepoint` with stack maps: no
shadow stack, pointers in registers or spill slots LLVM chooses, the GC
walking machine frames with the stack map of each return address. What that
involves:

- **Stack walking.** The GC needs every machine frame of compiled Stag code
  between the runtime and `main`: frame pointers (`-fno-omit-frame-pointer`)
  or unwind tables, and a map from return address to the live pointer slots
  (`.llvm_stackmaps` parsed at startup, per loaded object for the JIT).
  C frames (runtime, externs calling back into Stag) must be skipped, so
  entry points from C need a marker (eg. a record of the last Stag frame
  when calling out, as OCaml does with `caml_last_return_address`).
- **Exceptions.** Handlers are `setjmp`/`longjmp`; raising would no longer
  have shadow frames to pop, but values live across `setjmp` must be in
  memory the stack map describes (statepoints don't support `returns_twice`
  well): probably handlers become landing pads, or exception-handling
  functions keep a shadow frame.
- **Coroutines.** Stackless, so unaffected, except that a resumed coroutine's
  frame object is a heap value reached from a machine frame.
- **JIT'd code (`Code.run`).** Objects loaded at run time register their
  stack maps with the runtime and unregister them when unloaded; code objects
  are GC values, so a frame executing code from one must keep it alive (today
  a shadow frame slot does).
- **OCaml interop.** `Runtime_eval` and `Rt.shadow_*` push frames for the
  interpreter; they would keep a separate root stack (the current shadow
  stack, reduced to that use) scanned alongside the machine stack.
- **Non-moving GC.** Statepoints relocate pointers; with a non-moving GC the
  relocations are identities, which keeps the migration incremental.

The changes here keep that path open: the frame layout and descriptors are
unchanged, compiled code reaches the stack only through
`stag_shadow_current` and the two slow-path helpers, and `can_collect` is the
safepoint predicate a statepoint pass would use too.
