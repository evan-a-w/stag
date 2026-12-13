# Modular Implicits, `Copy`, and `Free`

Design notes for adding **modular implicits** and prelude `Free`/`Copy`
protocols to Stag, scheduled after Milestone 3 (`unsized` first-class modules)
and before Coroutines (Milestone 5).

## Motivation

Two needs converge on one mechanism:

1. **Richer coroutine cloning and cleanup:** Coroutines are plain bit-copyable
   values by default, which is fast and convenient for immutable/scalar frames,
   but shallow-copying a frame aliases heap-backed mutable structures live
   across a `yield` (`array`, `Lru.t`, SQL join tables, CoW buffers). A
   compiler-automatic deep copy cannot solve this because `Incr.t['a]`
   (`ptr[Node_cell.t['a]]`, a shared graph handle that *must* stay aliased) and
   an owned `ptr`/`array`/C buffer (private state that *must* be cloned or
   CoW-forked) look identical at the representation level, while handles like
   files/sockets should not be cloned at all. Hand in hand with `copy` comes
   `free`: GC-managed values do not need to be freed (their `free` is a no-op),
   but if a generic caller (such as `Incr`'s checkpointer) copies an arbitrary
   type or coroutine frame that may hold non-GC / manually managed / CoW
   refcounted resources, it needs a matching `free` to release those copies
   when discarded (by convention, not enforced strictly by linearity). Because
   coroutine frame types `(a =[y]=> r)['k]` are compiler-synthesised, users
   cannot hand-write frame `copy`/`free` functions: the compiler must
   synthesise them for `'k` from per-type `COPY`/`FREE` operations.
2. **General-purpose ad-hoc polymorphism:** Rather than building a one-off
   hardcoded `COPY` hook (which would still require most of the same bound,
   propagation, and synthesis machinery), modular implicits reuse Stag's
   existing ML module signatures, monomorphised functors, and first-class
   modules to cover `FREE`, `COPY`, `EQ`, `ORD`, `HASH`, `SHOW`, `SEXP`,
   `CUTOFF`, and operators under a single abstraction system. (By convention,
   Stag `module type` names use `UPPER_SNAKE_CASE`.)

## Value Copying Policy

Default value passing, assignment, and copying remain **plain bit-copying** (as
in Stag today—no `noncopy` kind, move semantics, or borrow checker).

- Bit-copying stays fast and zero-friction for ordinary ML code and simple
  coroutines (`let fresh = counter () in let mut g = fresh`).
- Richer, type-directed cloning and cleanup are provided by prelude `FREE` /
  `COPY` signatures and `free` / `copy` functions built on modular implicits.
  GC-managed values do not need freeing (`free` is a no-op that compiles away),
  while types holding manual/external/CoW-refcounted resources implement `free`
  to release them. By convention (not enforced strictly by affine/linear
  checking), generic code that calls `copy` on an arbitrary type should later
  `free` the copy when done with it. APIs that checkpoint or fork stateful
  coroutines (such as `Incr`'s `RUNNER_OPS.snapshot`/`reset`/`restore`/eviction)
  call `copy` and `free` instead of raw bit-copying and silently dropping
  checkpoints.

---

## Core Modular Implicits Design

### Syntax

```ocaml
(* Any signature can serve as an implicit interface *)
module type FREE = sig
  type t
  val free : t @ local -> unit
end

module type COPY = sig
  include FREE
  val copy : ptr[t] @ local read_only -> t
end

(* Ground implicit module — registers for both COPY and FREE via include *)
implicit module Int_copy : COPY with type t = int = struct
  type t = int
  let copy p = p.*
  let free _ = ()
end

(* Implicit functors (parameterised instances) *)
implicit module Array_free {E : FREE} : FREE with type t = array[E.t] = struct
  type t = array[E.t]
  let free a = Array.iter E.free a
end

implicit module Array_copy {E : COPY} : COPY with type t = array[E.t] = struct
  type t = array[E.t]
  let copy p = Array.map_ref p (fun elem -> E.copy elem)
  let free a = Array.iter E.free a
end

(* Type-parameterised implicit module (no bound required on 'a) *)
implicit module Incr_copy ['a] : COPY with type t = Incr.t['a] = struct
  type t = Incr.t['a]
  let copy p = p.*   (* intentional shallow handle copy *)
  let free _ = ()    (* GC-managed handle; does not own the graph node *)
end

(* Functions taking an implicit module *)
let free {F : FREE} (x : F.t @ local) : unit = F.free x
let copy {C : COPY} (p : ptr[C.t] @ local read_only) : C.t = C.copy p

(* Explicit override at a call site *)
let c = copy {My_custom_copy} (&x)
```

- **Implicit parameters `{M : S}`:** Allowed on functions (`let f {S : SHOW} (x : S.t) = ...`, `val f : {S : SHOW} -> S.t -> string`) and implicit functors (`implicit module F {E : COPY} : ...`).
- **Type parameters `['a]` on implicit modules:** ML functors only take modules, not bare types. Allowing `implicit module M ['a] : S with type t = Foo.t['a]` (and `implicit module M ['a] {E : ...}`) handles universally polymorphic instances like `Incr.t['a]` or `Shared.t['a]` cleanly without dummy `TYPE` signatures.
- **Disambiguation from record syntax:** `{S : SHOW}` and `{M}` are unambiguous because module names/paths begin with an uppercase identifier (`UIDENT`), whereas record fields begin with a lowercase identifier (`LIDENT`) and polymorphic record types use ``{`x : int}``.
- **Interfaces (`.stagi` and `sig ... end`):** `implicit module M : S` (and `implicit module M ['a] {E : ...} : S`) is a signature item. Sealing hides any `implicit module` not exported by the signature.

### Signature-Indexed Registration

Implicits are **signature-indexed** rather than purely structural:

- Declaring `implicit module M : S = ...` registers `M` for signature `S` and transitively for every named signature that `S` explicitly `include`s (e.g. `ORD` including `EQ` registers an `ORD` implicit for `EQ` as well).
- A single module can still satisfy several signatures via an `include` bundle:
  ```ocaml
  implicit module Int_ops : sig
    include EQ with type t = int
    include ORD with type t = int
    include SHOW with type t = int
  end = Int
  ```
- Why signature-indexed: O(1) lookup by target `module type`, clear diagnostics, and no accidental matches (including for empty/marker signatures or unrelated signatures sharing a member name).

### Scoping, Companion Lookup, and Resolution

When resolving an implicit parameter `{M : S}` at a call site:

1. **Lexical scope (highest precedence):**
   - Enclosing `{X : S'}` parameters in scope.
   - `implicit module` declarations in the current module (order-independent, as for all Stag declarations).
   - `implicit module`s brought into scope by `open` and the prelude.
2. **Companion scope (defining module of the head type):**
   - If `S` constrains a type member (e.g. `S.t`) to a nominal type `Mod.t[...]` (or `Mod.Sub.t[...]`), also search `implicit module`s exported by `Mod` (respecting `mod.stagi` seals).
   - This keeps Stag's qualified-type style (`Core.Lru.t`, `Incr.t`, `Foo.t`) ergonomic without requiring `open` just to bring implicits into scope.
3. **Precedence and ambiguity:**
   - Lexical scope shadows companion scope (allowing local overrides such as a custom `Show` or `Eq` without breaking module defaults).
   - Within the same precedence level, resolution must find a **unique** match: 0 matches is a missing-implicit error naming the signature and instantiated type; ≥ 2 matches is an ambiguity error resolved by passing `{M}` explicitly.
4. **No silent implicit-parameter inference:**
   - Ordinary functions do not silently gain `{X : S}` parameters during inference; calling `show x` on an unconstrained `'a` without `{S : SHOW}` in scope is a type error. (The exception is compiler-synthesised conditional implicits for coroutine frames and structural types—see below.)
5. **Termination:**
   - Implicit functors are checked at declaration time for structural decrease: every implicit parameter's target type must be a strict subterm of the result's target type (e.g. `E.t` inside `array[E.t]`), backed by a search depth limit. Cycles are rejected at declaration time.
6. **Coherence:**
   - Scoped implicits do not require global orphan rules. Invariant-bearing collections (`Map`, `Set`, `Incr_map`) continue to use applicative functors (`Map.Make (O : ORD)`) so the ordering is tracked in the type path (`Map.Make(Int_ord).t`).

---

## Prelude `Free` and `Copy` Protocols and Coroutine Cloning

### Signatures and Built-in Instances

```ocaml
module type FREE = sig
  type t
  val free : t @ local -> unit
end

module type COPY = sig
  include FREE
  val copy : ptr[t] @ local read_only -> t
end

val free : {F : FREE} -> F.t @ local -> unit
val copy : {C : COPY} -> ptr[C.t] @ local read_only -> C.t
```

- **Why `COPY` includes `FREE`:** Under signature-indexed registration, any
  `COPY` implicit is automatically registered for `FREE` as well. Generic code
  taking `{C : COPY}` can always `free` any copies it makes without taking a
  second implicit parameter, while non-copyable resources (files, sockets,
  one-shot coroutines holding manual allocations) can still implement `FREE`
  alone.
- **GC-managed values need no freeing:** Anything purely GC-managed has a
  no-op `free` (`fun _ -> ()`), which monomorphises away to zero instructions.
  Only types holding manual/external/CoW-refcounted resources—and containers or
  coroutines transitively containing them—do real work in `free`.
- **Why `free : t @ local -> unit` (by value):** Taking `t @ local` directly
  lets callers write `free x` on any value—immutable locals, record fields,
  array elements (`Array.iter free a`)—without needing a `let mut` or pointer.
  `copy` takes `ptr[t] @ local read_only` to avoid an extra by-value copy of
  large structs/coroutine frames and to compose directly with `unsized` package
  pointers (`&R.co`, `&R.fresh`). (Open: `copy : t @ local -> t` by value is
  also viable—it avoids `&x` / `Array.map_ref` and lets CoW `copy` bump a
  refcount, relying on inlining/indirect-ABI to avoid extra frame copies.)
- **Deeply immutable (`Access`-crossing) types:** Any type that crosses the
  `Access` mode axis (reaches no `ptr` or `array`—primitives, `string`, `box`
  of immutable data, immutable records/variants/lists) automatically satisfies
  both `FREE` (`fun _ -> ()`) and `COPY` (`fun p -> p.*`, plain by-value copy),
  with zero boilerplate and zero overhead.
- **Mutable collections (`array`, `Lru`, future `Cow_array`):** Export
  companion `implicit module Free` and `Copy`. For a GC-only `array[int]`,
  `Array_free` delegates to `Int_free` (a no-op, which can even short-circuit
  when elements have trivial `free`); for `array[Manual_handle.t]` it frees
  each element; for a refcounted `Cow_array`, `copy` increments the refcount
  and `free` decrements/releases it.
- **`box[t]`:** When `t` crosses `Access`, `box[t]` crosses `Access` (O(1)
  pointer copy, no-op `free`). When `t` reaches mutable state (e.g.
  `box[array[int]]`), `Box_copy {E : COPY}` copies into a fresh
  `Box.make (E.copy (&b.*))`; `Box_free` is a no-op since a `box` is GC-managed
  and shared.
- **Shared handles (`Incr.t['a]`, `Shared.t['a]`):** Export
  `implicit module Copy ['a]` where `copy p = p.*` and `free _ = ()`
  (intentional shallow handle copy; GC-managed handle does not own the shared
  target).
- **Raw `ptr[t]`:** Has **no default `COPY` or `FREE` implicit**. Holding a raw
  `ptr` across a `yield` in a copied/freed coroutine fails to resolve `COPY`/
  `FREE` at compile time, forcing an explicit wrapper (`Shared.t`, `Owned.t`,
  `Array`, `Incr.t`, etc.) or custom impl.
- **Supporting borrowing primitives:**
  - Allow read-only `&x` on immutable locals (`&x : ptr[t] @ local read_only`),
    safe under M2's mixed layout + `Access` + `Locality` modes.
  - Provide safe scoped array element borrowing (`Array.map_ref`,
    `Array.iter_ref`) so `Array_copy` / `Array_free` work for pointer-bearing
    elements without weakening `&a.[i]`'s `pointer_free` invariant.

### Coroutine Frame `COPY` and `FREE` Synthesis

Because `(a =[y]=> r)['k]` has a compiler-generated frame layout:

1. **Typecheck-time liveness:** A lightweight CFG liveness pass over coroutine
   bodies runs during typechecking (prior to generalising `'k`), feeding the
   `no-local-across-yield` check and the set of live-across-`yield` types for
   `COPY` and `FREE`.
2. **Synthesised conditional implicit functors:** For each coroutine literal
   `'k['a1, ...]`, the compiler synthesises conditional `FREE` and `COPY`
   implicit functors:
   - Concrete live types (including private types of the defining module)
     resolve their `FREE`/`COPY` implicits **at the coroutine's definition
     site**, so external callers behind a `.stagi` seal can still call `copy`
     or `free` on the coroutine.
   - Live types mentioning generic parameters `'ai` (or row variables `..'r`)
     become implicit parameters (`{F_i : FREE}` for `FREE`, `{C_i : COPY}` for
     `COPY`) on `'k`'s synthesised functors. Constructing a coroutine over a
     non-`COPY` `'a` still succeeds for one-shot use (and still gets `FREE` if
     `'a` is `FREE`).
   - Suspended `yield_from` sub-coroutines recursively require `FREE`/`COPY` on
     the child coroutine's `'k_child`.
   - Frame-local `let mut x` (unboxed in the frame) is copied/freed via `x`'s
     `COPY`/`FREE`. An outer `let mut` captured by the coroutine (or a
     frame-local `let mut` boxed because a nested closure captured it) is a
     shared cell and disqualifies `COPY` (and does not own the cell for `FREE`)
     unless wrapped explicitly (e.g. `Shared.t`).
3. **Lowering in `Suspension_plan`:** Both synthesised functions lower once in
   `Suspension_plan` by switching on `src.*.state`:
   - `copy_k (src : ptr[Frame_k] @ local read_only) : Frame_k`:
     - `Start` → copy captured environment slots.
     - `State_i` → copy only the slots live at yield point `i`.
     - `Done` → return `Done` (no payload).
     - `Running` → runtime error (same as reentrant `resume`).
   - `free_k (x : Frame_k @ local) : unit`:
     - `Start` → `free` captured environment slots.
     - `State_i` → `free` only the slots live at yield point `i`.
     - `Done` → no-op.
     - `Running` → runtime error (cannot free an actively executing frame).
   Lowering in `Suspension_plan` guarantees identical semantics across
   `Treewalk`, `Runtime_eval`, `Core_ir`/`LLVM`, and `Stag.Code.run`.
4. **Erased coroutines (`RUNNER_OPS` / `DYN_CO` with `type k : unsized`):**
   - `RUNNER_OPS` is packed where `'k` is concrete, so `snapshot` packs
     `fun p -> Box.make (Copy.copy p)`, `reset`/`restore` free the overwritten
     frame and copy the source (`Free.free dst.*; dst.* <- Copy.copy src`), and
     checkpoint eviction / node teardown calls `O.free` (which runs
     `Free.free p.*`) on discarded frames.

---

## Interactions with Compilation, Modes, Staging, and Row Polymorphism

- **Zero-cost monomorphisation:** Functions taking `{M : S}` compile identically to functor specialisations; the monomorphisation key includes the resolved implicit module's canonical identity. Static calls incur zero dictionary-passing overhead.
- **First-class modules (`(module S)`):**
  - Package signatures reject `val`s with unresolved `{X : T}` parameters (same rule as polymorphic `val`s in `Package_sig`).
  - Initially, implicit arguments must be static modules (as for functors); passing unpacked `(val p)` modules can follow once `unsized` functor application lands.
- **Row polymorphism (``{`a : int; ..'r}``, ``[`A of int | ..'r]``):**
  - Closed tuples, structural records, and polymorphic variants get compiler-synthesised `FREE` and `COPY` (field-by-field / case-by-case).
  - Open row variables propagate row-level `FREE`/`COPY` obligations (`..'r : FREE`, `..'r : COPY`, analogous to `..'a : pointer_free`), discharged statically once `'r` is closed at each monomorphised call site.
- **Staging and deriving (`Stag.Type`, `Core.Sexp.derive`, functors):**
  - Inside quotes `.< e >.`, implicits resolve at typechecking time; the resolved module's values must satisfy the quote's stage mode (`portable`/`const`).
  - Inside a functor body `F (O : ORD)`, implicit lookup sees `O` strictly through `ORD`, keeping body and instance expansions identical for `Splice_agreement`.
  - Derivers (`Core.Sexp.derive`, `Copy.derive`, `Eq.derive`, `Hash.derive`, `Show.derive`) generate `implicit module`s and call generic implicit operations instead of relying on hardcoded builtin tables or `<name>_of_sexp` string-concatenation conventions.

---

## Implementation Plan (Milestone 4)

1. **Read-only `&x` on immutable locals & `Array.map_ref`/`Array.iter_ref`** (small prerequisite; can also land alongside M3 if convenient).
2. **Syntax, AST, parser, printer, formatter, LSP, VS Code:** `implicit module` declarations/signature items, `implicit module M ['a] {E : S} : T`, `{M : S}` parameters/arrows, `{M}` explicit call arguments, and `..'r : COPY` / `..'r : FREE` constraint printing.
3. **Typechecker (`lib/types`, `lib/typecheck`):**
   - Signature-indexed implicit environment (lexical + `open` + prelude + companion-module lookup respecting `.stagi` seals), transitive registration via `include`, structural-decreasing termination check, and `Compiled_sig` / `Sig_match` / `print-interface` support.
   - Deferred implicit resolution integrated with HM unification, functor bodies (`Splice_agreement`), quotes, and `Package_sig` rejection of unresolved implicit `val`s.
4. **Monomorphisation & Backends (`Treewalk`, `Runtime_eval`, `Core_ir`, `LLVM`, `Code_wire`, `Stag.Code.run`):**
   - Elaborate resolved implicit parameters to explicit static module references in typed trees and monomorphisation keys (sharing existing functor specialisation machinery).
5. **Prelude `FREE` / `COPY` & stdlib implicits:**
   - `FREE` and `COPY` (`include FREE`) signatures + `free`/`copy`, `Access`-crossing automatic trivial `FREE`/`COPY`, compiler-synthesised tuple/structural-record/variant `FREE`/`COPY`, `Array`/`Box`/`Lru`/`Incr` companion implicits, plus `EQ`/`ORD`/`SHOW`/`SEXP` and updated `Sexp.derive` / `Copy.derive` / `Free.derive`.
6. **Coroutine integration (Milestone 5):**
   - Typecheck-time coroutine liveness + synthesised conditional `FREE` and `COPY` implicit functors for `'k`, lowered in `Suspension_plan` across all 4 backends, and wired into `RUNNER_OPS` / `DYN_CO`.
