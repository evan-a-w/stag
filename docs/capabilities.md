# Capabilities

Design notes for capability-based IO and authority control in Stag—shared
between ordinary local programs and the hosted distributed runtime
([`stagd.md`](stagd.md)).

---

## Motivation

Traditional Unix and ML standard libraries expose OS effects as ambient globals
(`Sys`, `Unix`, `Out_channel`, environment variables, process spawning). Any
library or transitive dependency can silently read files, open sockets, or
mutate global state, and nothing in a function's type tells you what authority
it uses.

Stag's existing type system—row-polymorphic records, sealed module interfaces
(`.stagi`), modes (`@ local`, `writable`/`read_only`), staging, and planned
modular implicits and coroutines—lets us represent authority directly as
**object capabilities** with minimal extra machinery.

---

## Core model

### 1. Row-polymorphic host capability record

Ambient-style host services are passed in a single row-polymorphic record:

```ocaml
(* A function only names the host services its call tree actually touches. *)
let check_config
    (caps : {`clock : Clock.t; `log : Log.t; ..'r} @ local)
    (dir : Dir.ro @ local)
  =
  ...
```

- **Automatic inference and narrowing:** Each callee's required fields unify
  automatically into the caller's row, so a function's type documents the exact
  union of host services its call graph uses. A caller holding a broader record
  passes it directly without conversion.
- **Coarse and fine capabilities coexist:** Top-level `main` (or a privileged
  `stagd` job) receives broad capabilities such as `` `root_fs : Root_fs.t ``,
  immediately attenuates them (e.g. `Root_fs.subdir caps.`root_fs "var/log"`),
  and hands narrower capabilities downstream.
- **Unforgeability via `.stagi` sealing:** Concrete capability constructors live
  only in the runtime/bootstrap layer. User code cannot mint a `Dir.ro` from a
  string path like `"/etc/passwd"`; it can only hold capabilities it was given
  or derive weaker ones from them.
- **Zero runtime overhead when staged:** Monomorphisation and staging eliminate
  record field lookup and static dispatch overhead in compiled/staged code.

### 2. Singleton `caps` record vs. derived resource handles

A flat row-polymorphic record works cleanly for **singleton host services**
(`` `root_fs ``, `` `net ``, `` `clock ``, `` `log ``, `` `random ``,
`` `blobs ``, `` `exec ``), where callees simply take the union of needed
services.

It becomes awkward when a function operates on **multiple handles of the same
kind** (e.g. copying from `src : Dir.ro` to `dst : Dir.rw`), or when narrowing
one field repeatedly requires row-update/restriction boilerplate.

The clean split is therefore:
- **Row-polymorphic `caps` record** for singleton host/environment capabilities.
- **Ordinary function arguments** for specific derived resource handles
  (`Dir.ro`, `Dir.rw`, `File.ro`, `Socket.t`), typically obtained by attenuating
  a capability from `caps` at the boundary.

---

## Interfaces vs. concrete opaque types

Making a capability a *single concrete opaque type* (e.g. `Dir.ro` directly
wrapping a Unix file descriptor) gives unforgeability, but prevents:
- **In-memory fakes** in expect tests,
- **Wrappers / decorators** (logging, rate-limiting, read-only views, path
  prefixing), and
- **Remote proxies** in `stagd`.

Capabilities should therefore separate the **interface** from the **host
implementation**:
- Expose capability types as abstract interfaces (first-class modules once
  `unsized` modules / modular implicits land, or records of operations), while
  keeping raw OS handles (`fd`, socket handles) private inside the host
  implementation module.
- Because Stag is staged, abstract/record-of-functions capabilities can be
  specialised away at stage 0 so code gets both mockability/interposition and
  direct native calls.

---

## Interaction with other Stag features

### Static scoping with `@ local` (`docs/modes.md`)

A recurring weakness of capability-passing in GC languages is **capability
escape**: a callee given a temporary capability can stash it in a global ref,
closure, or returned value and keep using it after its scope ends.

Passing capabilities at `@ local` (`caps @ local`, `dir : Dir.ro @ local`)
prevents escape statically at compile time with zero runtime checks. Dynamic
revocation (e.g. cancelling a remote lease or closing a handle mid-flight) can
still be enforced internally by the capability implementation where needed.

### Plumbing ergonomics with modular implicits (`docs/modular_implicits.md`)

Threading `caps` manually through many layers of helper functions just because a
leaf wants `` `log `` or `` `clock `` is noisy. Once modular implicits land,
implicit capability arguments (or an implicit `caps` record) can remove the
manual plumbing while keeping all required capabilities explicit in inferred
function signatures.

### Async IO and cancellation with coroutines (Milestone 5)

Capabilities govern **authority** (what a computation is permitted to touch),
not **control flow** (suspending on IO, cancelling a blocked operation, or
deterministic schedule testing). Following OCaml `Eio`'s split, capabilities
remain the user-facing API while Stag's planned coroutines handle suspension,
cancellation, and scheduling underneath the capability implementations.

### Cross-host shipping (`docs/stagd.md`)

Host capabilities are **non-mobile** values: Stag's cross-host shipping check
must reject accidentally capturing a local `Root_fs.t` or `Dir.ro` inside code
sent to another machine. Instead, remote code declares the capability record it
needs and receives the remote host's granted capabilities on arrival (or an
explicitly constructed remote proxy capability).

---

## Soundness: no ambient backdoors

Capability passing is only a real security and testing boundary—rather than a
convention—if user code cannot bypass `caps` via global host primitives:

1. **Ordinary Stag programs:** Raw host `external`s (POSIX filesystem/network
   calls, clock, env, process spawning, unchecked FFI) belong only in the
   runtime/bootstrap module that constructs the initial `root_caps` passed to
   `main`. Standard library modules take capabilities explicitly instead of
   calling ambient OS primitives.
2. **Remote `stagd` execution:** Shipped code is verified against a restricted
   primitive profile with no ambient IO or unsafe `Ptr`/FFI primitives, ensuring
   every external effect passes through the node's granted capability record.

---

## Open design questions

- **Implicit `caps` record vs. individual implicit capabilities:** Once modular
  implicits exist, compare threading one implicit row-polymorphic `caps` record
  against separate implicit parameters (`{Log : LOG} {Clock : CLOCK}`). One
  record unifies cleanly via row polymorphism; individual implicits avoid field
  naming conventions and handle multiple instances more naturally.
- **Row update / override ergonomics:** Decide whether Stag needs record row
  update/restriction syntax (e.g. narrowing one field of `caps` while keeping
  the rest) or whether passing derived handles as explicit arguments makes it
  unnecessary.
- **Read-only attenuation via access mode:** Today `writable <= read_only`
  (`docs/modes.md`) governs pointer/array stores. Decide whether capability
  handles should participate in the access axis (`Dir.t @ read_only` vs.
  `Dir.t @ writable`) or keep distinct interfaces (`Dir.ro` / `Dir.rw`).
- **Standard capability taxonomy:** Nail down the initial standard capability
  modules (`Root_fs`, `Dir`, `File`, `Net`, `Clock`, `Log`, `Random`, `Exec`,
  `Blobs`) and their minimal cross-platform (Linux/macOS) operations.
