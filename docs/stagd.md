# `stagd`: A Hosted, Staged Distributed OS Runtime

Design notes and requirements for a typed, codegen-based distributed runtime
("overlay OS") hosted on Linux, macOS, and other Unix systems. Programs,
pipelines, distributed builds, and services are phrased as typed Stag code
fragments shipped to the nodes that hold the relevant data, hardware, or
capabilities.

---

## Motivation

Much of the friction in modern Unix and distributed systems comes from the same
root cause: unstructured byte streams and ambient authority at every boundary.
To coordinate work across machines today, we stack fragile layers—SSH shell
quoting, `rsync`, container images, ad-hoc JSON/gRPC endpoints, YAML
orchestrators, and untyped mini-languages (`sh`, `make`, `awk`, `eBPF`).

Typed staged codegen (`docs/syntax.md`, `docs/runtime_compile.md`) offers a
cleaner unifying primitive:

1. **Compute-to-data without ad-hoc RPCs.** Rather than anticipating every query
   as a fixed RPC endpoint or dragging large datasets over the network, a node
   exposes a typed record of local capabilities and callers ship staged code to
   run beside the data—filtering, joining, and aggregating locally.
2. **Zero-round-trip composition.** Normal RPC pays a round-trip per call; even
   promise pipelining cannot express remote branches or loops. Shipping a staged
   code fragment collapses an entire control-flow graph into a single network
   hop, statically typechecked before it leaves the caller.
3. **Heterogeneous OSes and ISAs.** Because nodes ship typed Stag code rather
   than platform binaries, an Apple Silicon macOS laptop can seamlessly stage
   and dispatch work to x86_64 or ARM Linux servers, each compiling natively for
   its own architecture.
4. **Content-addressed code instead of containers.** Code fragments, their
   transitive definitions, and immutable inputs are addressed by digest. Nodes
   pull missing chunks once and cache compiled artifacts by hash—eliminating
   container builds, deployment ceremony, and client/server version skew.
5. **Hosted first, not bare-metal.** Embedding the runtime as a userland daemon
   on Linux and macOS lets us inherit drivers, filesystems, networking
   (WireGuard/Tailscale/QUIC), GPU stacks, and existing Unix tools (wrapped as
   typed capabilities), while leveraging kernel isolation primitives (`cgroups`,
   Landlock, `seccomp`, Seatbelt) rather than betting solely on language-level
   sandboxing from day one.

---

## Architecture overview

Each participating machine runs a lightweight resident daemon (`stagd`):

```
┌────────────────────────────────────────────┐
│ Client (Stag program or interactive shell) │
│                                            │
│  let job = .< fun caps -> ... >.           │
│  Remote.run node job                       │
│    ├─ hashes closed code DAG + pure inputs │
│    └─ sends digest + cap request           │
└─────────────────────┬──────────────────────┘
                      │ QUIC/mTLS (or SSH transport)
                      ▼
┌─────────────────────────────────────────────────────────────┐
│ Remote host: stagd                                          │
│                                                             │
│  1. Authenticates caller -> computes granted capability row │
│  2. Fetches missing code/data chunks by digest into CAS     │
│  3. Verifies typed IR, restricted prims, & capability types │
│  4. Tier-0 bytecode (fast/one-shot) or Tier-1 native cache  │
│  5. Runs job in isolated worker process with resource caps  │
│  6. Streams typed results / errors back to caller           │
└─────────────────────────────────────────────────────────────┘
```

### Relationship to `stag-jitd` (`docs/runtime_compile.md`)

`stag-jitd` handles *in-process* runtime compilation: it compiles `Code_wire`
referencing one binary's static-reference table and executes directly against
that process's live GC heap (`void **captures`).

`stagd` builds on the same compiler pipeline, Tier-0 bytecode interpreter, and
Tier-1 native digest cache, but removes the shared-process assumption:

- Code is **self-contained and content-addressed** (no static table indices
  bound to a single binary).
- Captured values are **serialised** (or referenced by content hash) rather than
  passed as raw GC pointers.
- Execution runs in an **isolated worker** against a node's **granted capability
  record**, not the caller's heap or ambient OS environment.

---

## Core concepts

### Typed capabilities and no ambient authority

`stagd` uses Stag's object-capability model ([`capabilities.md`](capabilities.md)):
shipped code has no ambient filesystem, environment, or network access. All host
interactions enter through a row-polymorphic capability record (and derived
resource handles obtained from it):

```ocaml
(* A job only declares the host capabilities it actually uses. *)
let count_errors
    : <({`fs : Dir.ro; `log : Log.t; ..'r} @ local) -> int>{}
  =
  .< fun caps -> ... >.
```

- Because rows are structural, a node offering a richer capability set
  `` {`fs : Dir.ro; `blobs : Blobs.t; `log : Log.t; `gpu : Gpu.t} `` satisfies
  the job's requirements directly, while a node withholding `` `fs `` fails
  cleanly at capability check time with a typed error.
- Passing `caps @ local` prevents shipped code from stashing granted
  capabilities past the job's scope.
- Because capabilities are exposed as abstract interfaces rather than concrete
  Unix FDs, nodes can hand jobs scoped, instrumented, or proxied
  implementations transparently.

### Explicit network boundaries

`stagd` deliberately rejects transparent distribution (pretending remote calls
behave like local ones). Remote execution is explicit (`Remote.run`,
`Remote.stream`, `Remote.spawn`), returning typed outcomes that surface network
failure, timeouts, cancellation, budget exhaustion, capability denial, and
compilation errors directly at the boundary.

### Two-tier execution

- **One-shot / interactive jobs** (e.g. a remote directory query or quick shell
  command) execute immediately on the Tier-0 bytecode interpreter in
  sub-millisecond latency without waiting on LLVM/`clang`.
- **Heavy / repeated / long-lived jobs** (data pipelines, builds, services)
  compile asynchronously to Tier-1 native code and are cached in the node's
  content-addressed store by `(target_triple, code_digest, compiler_digest)`.

### Typed cluster shell and supervised services

- **Shell:** A Stag REPL/shell where local and remote nodes are typed values.
  Pipelines fuse into native loops *within* each node and cross network hops
  explicitly—replacing fragile `ssh host "bash -c '...'"` quoting and ad-hoc
  scripts.
- **Services:** Long-lived tasks (`Remote.spawn`) run as supervised workers
  (Erlang-style crash isolation and restart policies) communicating over typed
  channels, with live code replacement via new code digests.

---

## What Stag already provides

Several core ingredients already exist or are actively designed in Stag:

- Typed quotes `.< e >.`, splices `.~e`, and code types with explicit contexts
  `<'a>{...}` / `<'a>{}` (`docs/syntax.md`).
- Row-polymorphic records and polymorphic variants—well suited to structural
  capability interfaces and schema-tolerant wire data.
- Mode system (`const`, `portable`, `nonportable`, `read_only`, `writable`,
  `global`, `local`) (`docs/modes.md`).
- Both an interpreter and an LLVM native backend, runtime codegen (`Code_wire`),
  digest-based compilation caching, and `-fuel`/`-max-depth`/`-time-limit`
  bounds.

---

## New requirements

Building `stagd` cleanly (without string-based hacks or unsafe bypasses)
introduces concrete requirements across four layers.

### 1. Language and type system

1. **Mobile / serialisable code and values (cross-host CSP).**
   Today's `portable` mode allows values to cross *stages* within one process,
   where captures can still hold live GC mutable cells or host handles. Shipping
   code across machines requires a static guarantee that a remote code fragment
   is *mobile*:
   - Its free variables are limited to explicit capability parameters,
     content-addressed top-level definitions, and serialisable pure values
     (or explicit remote handles).
   - Capturing local mutable references, raw `ptr`s, or non-mobile host
     capabilities ([`capabilities.md`](capabilities.md)) in remote code must be
     a **compile-time type/mode error**—not a runtime serialisation failure.
   - This should integrate cleanly with Stag's mode/layout machinery (e.g. a
     `mobile` / `serialisable` constraint, or leveraging `const` / `read_only`
     plus pointer/handle restrictions).

2. **Restricted primitive sets (effect/capability scoping).**
   - Separate pure core primitives (arithmetic, strings, arrays, pure data
     structures) from host-effectful primitives (`Sys`, filesystem, stdio,
     process spawning, unsafe `Ptr` / FFI).
   - Allow checking a code fragment against an explicit primitive profile so
     shipped code cannot call ambient IO or unsafe memory primitives, forcing
     all host interaction through passed capabilities.

3. **Canonical structural type identity and value serialisation.**
   - A deterministic binary wire format for Stag values (scalars, strings,
     tuples, records, variants, arrays, immutable bytes, content hashes) and a
     canonical structural type digest so two independently built binaries on
     different OSes/ISAs can validate wire types without sharing a single
     monolithic program digest.
   - Must preserve Stag's row-polymorphic compatibility (a sender providing extra
     fields or fewer variant cases should remain compatible where typing
     permits).

4. **Standard remote & streaming interfaces.**
   - Typed prelude/library interfaces for `Remote.error` (network, timeout,
     budget exceeded, capability denied, verification/compile error, worker
     crash), cancellation tokens, and typed bidirectional streams/channels.

### 2. Compiler and wire format

1. **Content-addressed, binary-independent code DAG.**
   - Unlike `stag-jitd`'s `Code_wire` (which uses `uint32_t` indices into a
     single executable's static table), remote code must serialise as a
     content-addressed Merkle DAG of typed Stag AST/IR nodes and their
     transitive definitions.
   - Each node in the DAG is hashed canonically (independent of local file paths
     or ASLR addresses) so identical helper functions deduplicate across jobs
     and clients.

2. **Receiver-side verification and compilation.**
   - `stagd` must never trust raw machine code or unchecked IR from the network.
     On receipt, it reconstructs the DAG from CAS, verifies types, modes, and
     the allowed primitive profile against the granted capability record, and
     then lowers to Tier-0 bytecode / Tier-1 native code.
   - Sandboxed remote codegen must enforce memory safety (bounds checks, no
     unchecked pointer arithmetic or raw FFI).

3. **Shared Tier-0 bytecode VM and async Tier-1 compilation.**
   - Reuse the Tier-0 VM and async native compilation architecture from
     `docs/runtime_compile.md` so short remote commands have <1 ms cold start
     while heavy jobs automatically promote to native code.

4. **Versioned minimal prelude/ABI contract.**
   - Define a small, versioned core prelude contract (core types, capability
     descriptor types, wire framing) so a macOS client and Linux worker running
     slightly different builds still interoperate cleanly.

### 3. Daemon (`stagd`), transport, and storage

1. **Authenticated, multiplexed transport.**
   - Mutually authenticated, encrypted transport (QUIC/mTLS, with plain SSH
     stdio/subsystem transport as a zero-config bootstrap option for personal
     clusters).
   - Independent multiplexed streams per connection so control RPCs, CAS chunk
     transfers, and typed data streams do not head-of-line block one another.

2. **Content-addressed store (CAS).**
   - Stores code DAG nodes, immutable data blobs, and compiled native objects
     keyed by digest.
   - Supports streaming large blobs directly to/from disk without materialising
     them on the Stag heap, plus bounded disk usage with LRU/refcount eviction.

3. **Capability registry and policy.**
   - Declarative per-node configuration (ideally written in Stag) mapping
     authenticated client identities/keys to the capability records and resource
     budgets they are permitted to request.

4. **Task lifecycle, cancellation, and supervision.**
   - Support three execution patterns:
     - `Remote.run`: bounded request/response.
     - `Remote.stream`: typed producer/consumer streaming across nodes.
     - `Remote.spawn`: supervised long-lived actor/service with restart policy,
       health checks, cancellation, and live replacement by new code digest.

### 4. Host OS isolation and platform support (Linux & macOS)

1. **Worker process isolation.**
   - Execute remote jobs in separate worker processes (or a pool of clean
     workers) so panics, OOMs, or forced termination never take down `stagd` or
     neighbouring jobs.

2. **Resource limits.**
   - Enforce wall-clock timeouts, memory ceilings, CPU quotas, disk/temp quotas,
     and fuel limits (for Tier-0 execution).
   - Linux: `cgroups v2`, `setrlimit`, `PR_SET_PDEATHSIG`.
   - macOS: `setrlimit`, process-group teardown, task resource monitoring.

3. **Capability-backed host sandboxing.**
   - Scoped directory capabilities implemented via descriptor-relative syscalls
     (`openat` / `RESOLVE_BENEATH` on Linux) rather than path string
     concatenation.
   - OS sandbox hardening: Landlock + `seccomp-bpf` (+ optional user/mount/net
     namespaces) on Linux; Seatbelt profiles (or optional Virtualization.framework
     microVMs for untrusted multi-tenant workloads) on macOS.
   - **Staged trust model:**
     - *Stage 1 (personal cluster):* key-authenticated own machines; worker
       isolation and resource caps protect against bugs and runaway jobs.
     - *Stage 2 (untrusted / multi-tenant):* strict safe-subset compilation +
       restricted prims + kernel/microVM sandboxing.

4. **Typed adapters for host tools and hardware.**
   - Provide standard capability modules wrapping common Unix resources—scoped
     filesystem, content-addressed file trees, system/process metrics, GPU
     compute, and typed wrappers around existing CLI tools (`git`, `clang`,
     etc.)—so `stagd` is immediately practical alongside existing Unix software.

---

## Phased roadmap

1. **Phase 0 — Local foundations**
   - Complete Tier-0 bytecode VM and async Tier-1 compilation
     (`docs/runtime_compile.md`).
   - Design and implement the `mobile` / serialisable restriction for remote
     quotes, restricted primitive checking, and canonical value/code-DAG
     serialisation.

2. **Phase 1 — Personal cluster `Remote.run` (Linux & macOS)**
   - Minimal `stagd` daemon with CAS, SSH/mTLS transport, worker process
     isolation with timeout/memory limits, and basic scoped `Fs` + `Exec`
     capabilities.
   - First real workloads: cross-OS (macOS ↔ Linux) distributed test/build
     execution and typed multi-host log/file queries.

3. **Phase 2 — Streaming pipelines and typed shell**
   - Multiplexed typed streams (`Remote.stream`), multi-node staged pipelines,
     streaming blob transfers, and an interactive Stag shell where remote nodes
     are first-class typed values.

4. **Phase 3 — Supervised services and hardened multi-tenancy**
   - `Remote.spawn` with supervision trees and live code upgrades.
   - Landlock/`seccomp`/macOS sandbox enforcement and fine-grained per-key
     capability policies.

---

## Open design questions

- **Capability passing style:** Should remote jobs be closed function quotes
  `<({`fs : Dir.ro; ..'r} @ local) -> 'res>{}` or open-context quotes
  `<'res>{fs : Dir.ro @ local; ..'r}` whose free-variable context is satisfied
  directly by the remote host? Open contexts avoid an extra closure wrapper and
  reuse Stag's code-context rows directly, while closed function quotes compose
  more uniformly with ordinary functions.
- **Cross-node capability references:** If a staged fragment built on node A
  captures a capability belonging to node A and ships to node B, should that be
  rejected statically (strictly local capabilities) or optionally lifted into a
  proxied remote capability handle pointing back to A?
- **Nominal types on the wire:** Structural records and variants hash cleanly by
  shape; nominal types (e.g. `module M : sig type t end`) need a clear rule for
  identity across builds (definition-hash vs. explicit versioned type IDs).
- **Mutable distributed state:** Keep `stagd` focused on compute + immutable CAS
  + external stateful capabilities (databases, filesystems), or eventually build
  typed replicated logs / CRDTs as first-class cluster primitives?
