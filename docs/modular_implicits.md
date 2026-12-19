# Modular Implicits, `Copy`, and `Free`

Design notes for **modular implicits** and prelude `Free`/`Copy` protocols in
Stag (Milestone 4, preceding Coroutines in Milestone 5).

## Motivation

Two needs converge on one mechanism:

1. **Richer coroutine cloning and cleanup:** Coroutines are plain bit-copyable
   values by default, which is fast and convenient for immutable/scalar frames,
   but shallow-copying a frame aliases heap-backed mutable structures live
   across a `yield` (`array`, `Core.Lru.t`, SQL join tables, CoW buffers). A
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
   synthesise them for `'k` from per-type `Copy`/`Free` operations.
2. **General-purpose ad-hoc polymorphism:** Rather than building a one-off
   hardcoded `Copy` hook (which would still require most of the same bound,
   propagation, and synthesis machinery), modular implicits reuse Stag's
   existing ML module signatures, monomorphised functors, and first-class
   modules to cover `Free`, `Copy`, `Eq`, `Ord`, `Hash`, `Show`, `Sexp`,
   `Cutoff`, and operators under a single abstraction system. (By convention,
   Stag `module type` names use `Capitalized_snake_case`.)

## Value Copying Policy

Default value passing, assignment, and copying remain **plain bit-copying** (as
in Stag today—no `noncopy` kind, move semantics, or borrow checker).

- Bit-copying stays fast and zero-friction for ordinary ML code and simple
  coroutines (`let fresh = counter () in let mut g = fresh`).
- Richer, type-directed cloning and cleanup are provided by prelude `Free` /
  `Copy` signatures and `free` / `copy` functions built on modular implicits.
  GC-managed values do not need freeing (`free` is a no-op that compiles away),
  while types holding manual/external/CoW-refcounted resources implement `free`
  to release them. By convention (not enforced strictly by affine/linear
  checking), generic code that calls `copy` on an arbitrary type should later
  `free` the copy when done with it. APIs that checkpoint or fork stateful
  coroutines (such as `Incr`'s `Runner_ops.snapshot`/`reset`/`restore`/eviction)
  call `copy` and `free` instead of raw bit-copying and silently dropping
  checkpoints.

---

## Core Modular Implicits Design

### Syntax

```ocaml
(* Any signature can serve as an implicit interface *)
module type Free = sig
  type t
  val free : t @ local -> unit
end

module type Copy = sig
  include Free
  val copy : t -> t
end

(* Ground implicit module — registers for both Copy and Free via include *)
implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let copy x = x
  let free _ = ()
end

(* Alias implicit module — `: S` is optional; inherits the target's signature *)
implicit module My_copy = Int_copy
implicit module Ptr_copy = Ptr.Deep.Copy

(* Local implicit module binding inside an expression *)
let f x =
  let implicit module M : Show with type t = int = struct
    type t = int
    let show n = Core.Int.to_string n
  end in
  show x

(* Implicit functors (parameterised instances) *)
implicit module Array_free {E : Free} : Free with type t = array[E.t] = struct
  type t = array[E.t]
  let free a = Array.iter E.free a
end

implicit module Array_copy {E : Copy} : Copy with type t = array[E.t] = struct
  type t = array[E.t]
  let copy a = Array.map E.copy a
  let free a = Array.iter E.free a
end

(* Type-parameterised implicit module (no bound required on 'a) *)
implicit module Incr_copy ['a] : Copy with type t = Incr.t['a] = struct
  type t = Incr.t['a]
  let copy x = x     (* intentional shallow handle copy *)
  let free _ = ()    (* GC-managed handle; does not own the graph node *)
end

(* Functions taking an implicit module *)
let free {F : Free} (x : F.t @ local) : unit = F.free x
let copy {C : Copy} (x : C.t) : C.t = C.copy x

(* Explicit override at a call site *)
let c = copy {My_custom_copy} x
```

- **Implicit parameters `{M : S}`:** Allowed on functions (`let f {S : Show} (x : S.t) = ...`, `fun {S : Show} (x : S.t) -> ...`, `val f : {S : Show} -> S.t -> string`) and implicit functors (`implicit module F {E : Copy} : ...`).
- **Type parameters `['a]` on implicit modules:** ML functors only take modules, not bare types. Allowing `implicit module M ['a] : S with type t = Foo.t['a]` (and `implicit module M ['a] {E : ...}`) handles universally polymorphic instances like `Incr.t['a]` or `Shared.t['a]` cleanly without dummy `Type` signatures.
- **Optional `: S` on alias / application implicit modules:** `implicit module M = Target` and `implicit module M = F (A)` may omit `: S`, inheriting the target's signature automatically (struct-bodied `implicit module M : S = struct ... end` still requires an explicit signature so registration is signature-indexed).
- **Local `let implicit module`:** `let implicit module M : S = mod_expr in body` (and `let implicit module M = Target in body`) introduces a lexically scoped implicit instance inside an expression, overriding outer and companion implicits in `body`.
- **Disambiguation from record syntax:** `{S : Show}` and `{M}` are unambiguous because module names/paths begin with an uppercase identifier (`UIDENT`), whereas record fields begin with a lowercase identifier (`LIDENT`) and polymorphic record types use ``{`x : int}``.
- **Interfaces (`.stagi` and `sig ... end`):** `implicit module M : S` (and `implicit module M ['a] {E : ...} : S`) is a signature item. Sealing hides any `implicit module` not exported by the signature.

### Signature-Indexed Registration

Implicits are **signature-indexed** rather than purely structural:

- Declaring `implicit module M : S = ...` registers `M` directly for signature `S` and transitively for every named signature that `S` explicitly `include`s (e.g. `Ord` including `Eq` registers an `Ord` implicit for `Eq` as well; `Copy` including `Free` registers a `Copy` implicit for `Free`).
- A single module can still satisfy several signatures via an `include` bundle:
  ```ocaml
  implicit module Int_ops : sig
    include Eq with type t = int
    include Ord with type t = int
    include Show with type t = int
  end = Int
  ```
- Why signature-indexed: O(1) lookup by target `module type`, clear diagnostics, and no accidental matches (including for empty/marker signatures or unrelated signatures sharing a member name).

### Scoping, Companion Lookup, and Resolution

When resolving an implicit parameter `{M : S}` at a call site:

1. **Local / lexical scope (highest precedence):**
   - Enclosing `{X : S'}` parameters and `let implicit module` bindings in scope (innermost first).
   - `implicit module` declarations in the current module (order-independent, as for all Stag declarations) and enclosing modules, walking outwards to the prelude.
2. **Companion scope (head type's defining module and signature's defining module):**
   - **Head-type companion:** If `S` constrains a type member (e.g. `S.t`) to a nominal type `Mod.t[...]` (or `Mod.Sub.t[...]`), search `implicit module`s exported by `Mod` (respecting `mod.stagi` seals).
   - **Signature-module companion:** Also search `implicit module`s exported by the defining module of the target signature `S` itself (for example, `Core.Sexp` exports `Int_sexp`, `List_sexp`, `Pair_sexp`, etc. alongside `module type Sexp`, so `Core.Sexp.encode [1; 2]` resolves automatically without `open Core.Sexp`).
   - This keeps Stag's qualified-type style (`Core.Lru.t`, `Core.Map.t`, `Core.Sexp.t`, `Incr.t`, `Foo.t`) ergonomic without requiring `open` just to bring implicits into scope.
3. **Precedence, specificity, and ambiguity:**
   - Local scope shadows lexical module scope, which shadows companion scope (allowing local overrides such as a custom `Show` or `Ptr.Shallow` without breaking module defaults).
   - **Direct > transitive specificity:** Within the same precedence level, if multiple candidates match an obligation for `S`, any candidate registered **directly** for `S` takes precedence over candidates that only match `S` transitively through `include` (for example, a companion module exporting both `implicit module Free {E : Free} : Free with type t = t[E.t]` and `implicit module Copy {E : Copy} : Copy with type t = t[E.t]` resolves `free` unambiguously to `Free` rather than colliding with `Copy`).
   - After specificity filtering, resolution must find a **unique** match: 0 matches is a missing-implicit error naming the signature and instantiated type; ≥ 2 matches is an ambiguity error resolved by passing `{M}` explicitly.
4. **No silent implicit-parameter inference:**
   - Ordinary functions do not silently gain `{X : S}` parameters during inference; calling `show x` on an unconstrained `'a` without `{S : Show}` in scope is a type error. (The exception is compiler-synthesised conditional implicits for structural types and coroutine frames—see below.)
5. **Termination:**
   - Implicit functors are checked at declaration time for structural decrease: every implicit parameter's target type must be a strict subterm of the result's target type (e.g. `E.t` inside `array[E.t]`), backed by a search depth limit. Cycles are rejected at declaration time.
6. **Coherence:**
   - Scoped implicits do not require global orphan rules. Invariant-bearing collections (`Map`, `Set`, `Incr_map`) continue to use applicative functors (`Map.Make (O : Ord)`) or store their comparator so the ordering is tracked consistently.

### Explicit defaults

An `implicit module` declaration followed by `[@@implicit.fallback]` is
searched only after **all** ordinary lexical and companion candidates, but
before compiler synthesis. Within the defaults, lexical scope again precedes
companions. Equally good defaults are ambiguous. An explicit module argument
can select a default directly. The attribute applies to the declaration;
an explicit signature exposes the priority declared by that signature, not
the hidden implementation. Write `implicit module Default : Show with type
t = int [@@implicit.fallback]` in a `sig` or `.stagi` to export a default.
Omitting the attribute exports an ordinary candidate. Inferred interfaces
preserve the declaration's priority.

For generated local evidence, `(let implicit module M : S with type t = ty =
struct ... end in e) [@implicit.fallback]` conditionally introduces a binding.
The checker first resolves the annotated goal in the **enclosing scope**.
If already satisfied it checks `e` without elaborating or evaluating the
module. Only a missing instance installs the module; ambiguity is an error.
Use implicit calls in `e`, not references to the conditional name `M`.
Neither form takes a payload.

`Core.Sexp.derive` exports structural aliases as defaults. It supplies local
defaults for structural components from the inside out, so that a tuple
instance can use its components' converters. Repeated requests reuse the
first matching evidence by normal type unification, including through type
aliases, without comparing reflected syntax or printed type names.

---

## Prelude `Free` and `Copy` Protocols and Coroutine Cloning

### Signatures and Built-in Instances

```ocaml
module type Free = sig
  type t
  val free : t @ local -> unit
end

module type Copy = sig
  include Free
  val copy : t -> t
end

val free : {F : Free} -> F.t @ local -> unit
val copy : {C : Copy} -> C.t -> C.t
```

- **Why `Copy` includes `Free`:** Under signature-indexed registration, any
  `Copy` implicit is automatically registered for `Free` as well. Generic code
  taking `{C : Copy}` can always `free` any copies it makes without taking a
  second implicit parameter, while non-copyable resources (files, sockets,
  one-shot coroutines holding manual allocations) can still implement `Free`
  alone.
- **GC-managed values need no freeing:** Anything purely GC-managed has a
  no-op `free` (`fun _ -> ()`), which monomorphises away to zero instructions.
  Only types holding manual/external/CoW-refcounted resources—and containers or
  coroutines transitively containing them—do real work in `free`.
- **Why `free : t @ local -> unit` and `copy : t -> t` (global):**
  - `free` takes `t @ local` so callers can release local values without
    requiring global escape.
  - `copy` takes global `t -> t` so zero-cost identity copy (`fun x -> x`) is
    sound on GC-allocated immutable pointer types (`string`, `list`, `box[int]`,
    `Shared.t`, immutable records/variants). Returning a `local` input directly
    as a global result would violate locality; taking global `t` keeps identity
    copy sound and zero-allocation while deep copies (`Array.copy`, `Owned.copy`,
    `Core.Lru.Copy`, etc.) allocate fresh global copies.
- **Deeply immutable (`Access`-crossing) types:** Any type that crosses the
  `Access` mode axis (reaches no `ptr` or `array`—primitives, `string`, `box`
  of immutable data, immutable records/variants/lists) automatically satisfies
  both `Free` (`fun _ -> ()`) and `Copy` (`fun x -> x`, plain by-value copy),
  with zero boilerplate and zero overhead.
- **Structural synthesis (`Implicit_synth`):** Closed tuples, structural
  records (`{`a : ...}`), polymorphic variants (``[`A | `B of ...]``), and
  `box[t]` (when `t` does not cross `Access`, recursively freeing `b.*` in
  `Box_free` and copying via `Box.make (E.copy b.*)` in `Box_copy`) receive
  compiler-synthesised `Free` and `Copy` instances when no explicit lexical or
  companion instance overrides them. `Box.Deep.Free` and `Box.Deep.Copy` in the
  prelude provide the same deep `box[t]` semantics as opt-in modules.
- **Closures and code values (Option B):** Function types (`a -> b`) and code
  values (`<t>{...}`) automatically get no-op `Free` (since closures and code
  are GC-allocated), but do **not** automatically get `Copy`, because a closure
  may capture shared mutable state. Wrap in `Shared.t` if shallow handle
  copying of a closure is intended.
- **Prelude containers (`option`, `list`, `result`, `Array`) and `Core`
  collections (`Core.Lru`, `Core.Map`):** Export `implicit module` instances for
  `Free` and `Copy`.
  - `Option_free` / `Option_copy`, `List_free` / `List_copy`, and
    `Result_free` / `Result_copy` (in the prelude): recursively free/copy
    contained elements when the element type does not cross `Access`.
  - `Array`: `Free` iterates `E.free` over elements; `Copy` allocates a fresh
    array populated with `E.copy`.
  - `Core.Lru`: `Free` calls `K.free` / `V.free` on all live entries; `Copy`
    builds a fresh independent cache with the same capacity, comparator, and
    recency order using `K.copy` / `V.copy` so mutating the copy never affects
    the original.
  - `Core.Map`: `Free` walks all entries calling `K.free` / `V.free`; `Copy`
    rebuilds the tree in O(n) with `K.copy` / `V.copy`.
- **Pointer ownership wrappers (`Shared.t`, `Owned.t`, `Ptr.Deep`, `Ptr.Shallow`):**
  - Raw `ptr[t]` has **no default `Copy` or `Free` implicit**. Holding a raw
    `ptr` in a copied/freed structure or across a `yield` in a copied/freed
    coroutine fails to resolve `Copy`/`Free` at compile time, forcing an
    explicit ownership choice.
  - `Shared.t['a]` (in the prelude): wrapper for intentionally aliased handles
    (e.g. graph/cache handles). Exports `implicit module Copy ['a]` with
    `copy x = x` and `free _ = ()` (shallow pointer copy, no-op `free`).
  - `Owned.t['a]` (in the prelude): wrapper for exclusively owned mutable cells.
    Exports `implicit module Free {E : Free}` (frees `p.*`) and
    `implicit module Copy {E : Copy}` (allocates a fresh cell `Ptr.make (E.copy p.*)`).
  - `Ptr.Deep` and `Ptr.Shallow` (in the prelude): opt-in `Copy` / `Free`
    modules for raw `ptr` usable via explicit `{Ptr.Deep.Copy}` /
    `{Ptr.Shallow.Copy}` arguments or local `let implicit module P = Ptr.Deep.Copy`.
    `Ptr.Shallow.Copy ['a, 'm : mode]` handles `ptr['a @@ 'm]` at any access mode.

### `Core.Sexp` Implicits and Derivers

- **`Core.Sexp`** defines:
  ```ocaml
  type sexp = t

  module type Sexp = sig
    type t
    val to_sexp : t -> sexp
    val of_sexp_exn : sexp -> t
    val of_sexp : sexp -> result[t, Of_sexp_error.t]
  end

  val encode : {S : Sexp} -> S.t -> sexp
  val decode_exn : {S : Sexp} -> sexp -> S.t
  val decode : {S : Sexp} -> sexp -> result[S.t, Of_sexp_error.t]
  ```
  along with companion `implicit module` instances for `unit`, `bool`, `char`,
  `int`, `string`, `Core.Sexp.t`, `Of_sexp_error.t`, `Parse_error.t`, `option`,
  `list`, `result`, `array`, `box`, `ptr`, 2-tuples (`Pair_sexp`), and 3-tuples
  (`Triple_sexp`).
- **`Core.Sexp.derive (type t)`:** For nominal records and variants, generates
  an `implicit module Sexp_<t>` implementing `Core.Sexp.Sexp` (ground for
  monomorphic types; an implicit functor `{P_a : Core.Sexp.Sexp} ...` for
  parameterised types) alongside thin `sexp_of_<t>`, `<t>_of_sexp_exn`, and
  `<t>_of_sexp` wrappers. For structural aliases (tuples, closed polymorphic
  variants), emits a non-implicit helper `module Sexp_<t>` bound locally via
  `[@implicit.fallback]` inside the wrappers so multiple aliases to the same
  structural type in one module never collide while custom in-scope `Sexp`
  instances still take precedence. All field and constructor conversions resolve
  via `Core.Sexp.encode` / `decode_exn` / `decode` (no hardcoded builtin table
  and no `<name>_of_sexp` string concatenation).
- **`Core.Copy.derive (type t)` and `Core.Free.derive (type t)`:** Generate
  `implicit module Copy_<t>` (implementing `Copy`) and `implicit module Free_<t>`
  (implementing `Free`) for nominal records and variants—ground for monomorphic
  types and implicit functors `{P_a : Copy} ...` / `{P_a : Free} ...` for
  parameterised types—delegating recursively to generic `copy` and `free`. For
  polymorphic-variant aliases, validate that the row is closed and emit `[]`,
  relying on `Implicit_synth` (matching tuple and structural-record aliases so
  two aliases to the same structural type in one module never collide).

### Coroutine Frame `Copy` and `Free` Synthesis (Milestone 5)

Because `(a =[y]=> r)['k]` has a compiler-generated frame layout:

1. **Typecheck-time liveness:** A lightweight CFG liveness pass over coroutine
   bodies runs during typechecking (prior to generalising `'k`), feeding the
   `no-local-across-yield` check and the set of live-across-`yield` types for
   `Copy` and `Free`.
2. **Synthesised conditional implicit functors:** For each coroutine literal
   `'k['a1, ...]`, the compiler synthesises conditional `Free` and `Copy`
   implicit functors:
   - Concrete live types (including private types of the defining module)
     resolve their `Free`/`Copy` implicits **at the coroutine's definition
     site**, so external callers behind a `.stagi` seal can still call `copy`
     or `free` on the coroutine.
   - Live types mentioning generic parameters `'ai` (or row variables `..'r`)
     become implicit parameters (`{F_i : Free}` for `Free`, `{C_i : Copy}` for
     `Copy`) on `'k`'s synthesised functors. Constructing a coroutine over a
     non-`Copy` `'a` still succeeds for one-shot use (and still gets `Free` if
     `'a` is `Free`).
   - Suspended `yield_from` sub-coroutines recursively require `Free`/`Copy` on
     the child coroutine's `'k_child`.
   - Frame-local `let mut x` (unboxed in the frame) is copied/freed via `x`'s
     `Copy`/`Free`. An outer `let mut` captured by the coroutine (or a
     frame-local `let mut` boxed because a nested closure captured it) is a
     shared cell and disqualifies `Copy` (and does not own the cell for `Free`)
     unless wrapped explicitly (e.g. `Shared.t`).
3. **Lowering in `Suspension_plan`:** Both synthesised functions lower once in
   `Suspension_plan` by switching on the frame's state:
   - `copy_k (x : Frame_k) : Frame_k`:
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
4. **Erased coroutines (`Runner_ops` / `Dyn_co` with `type k : unsized`):**
   - `Runner_ops` is packed where `'k` is concrete, so `snapshot` packs
     `fun p -> Box.make (copy p.*)`, `reset`/`restore` free the overwritten
     frame and copy the source (`free dst.*; dst.* <- copy src.*`), and
     checkpoint eviction / node teardown calls `O.free` (which runs `free p.*`)
     on discarded frames.

---

## Interactions with Compilation, Modes, Staging, and Row Polymorphism

- **Zero-cost monomorphisation:** Functions taking `{M : S}` compile identically to functor specialisations; the monomorphisation key includes the resolved implicit module's canonical identity. Static calls incur zero dictionary-passing overhead.
- Recursive calls can construct a fresh local instance on each invocation.
  For example, a local `Copy` method can capture the current recursion depth.
  The compiler first specialises for the exact instance. A recursive call
  with that same instance reuses the active function. When recursion supplies
  a different instance, the compiler can share code for the same declaration
  in the same template if its closed signature, including modes, matches.
  Calls to that shared code supply their methods as hidden arguments, so a
  returned coroutine keeps the right closures. This applies to explicitly
  constrained local implicit structures with immutable values and manifest
  types without parameters. A polymorphic method such as `id : 'a -> 'a` can be
  used at several types within the same call. The compiler passes each
  required instantiation separately. Other local instances keep their exact
  identity in the specialisation key. The limit on growing specialisations
  still applies.
- **First-class modules (`(module S)`):**
  - Package signatures reject `val`s with unresolved `{X : T}` parameters (same rule as polymorphic `val`s in `Package_sig`).
  - Passing local modules (including `let implicit module` and unpacked `(val p)` modules) specialises inline cleanly across Treewalk, Runtime_eval, and LLVM.
- **Row polymorphism (``{`a : int; ..'r}``, ``[`A of int | ..'r]``):**
  - Closed tuples, structural records, and polymorphic variants get compiler-synthesised `Free` and `Copy` (field-by-field / case-by-case).
  - Open row variables propagate row-level `Free`/`Copy` obligations (`..'r : Free`, `..'r : Copy`, analogous to `..'a : pointer_free`), discharged statically once `'r` is closed at each monomorphised call site.
    Specialisation carries the selected instances with the fields of that
    row argument. A field written explicitly in the function's signature
    still uses the function's lexical scope, even if its type is identical
    to a field in the row argument. Different witnesses require different
    specialisations.
- **Staging, AST reflection, and deriving (`Stag.*`, `Core.Sexp.derive`, `Core.Copy.derive`, `Core.Free.derive`, functors):**
  - `Stag.Toplevel`, `Stag.Expr`, `Stag.Type_expr`, `Stag.Module_type`, `Stag.Module_expr`, and `Stag.Mode_expr` expose `Implicit_module`, `Implicit_arrow`, `Implicit_app`, `Let_module` (with `implicit_`), `implicit_params` on `Let`/`Let_nonrec`/`Fun`, and `Row_implicit` so compile-time derivers construct `implicit module`s and `{M : S}` functions directly.
  - Inside quotes `.< e >.`, implicits resolve at typechecking time; the resolved module's values must satisfy the quote's stage mode (`portable`/`const`).
  - Inside a functor body `F (O : Ord)`, implicit lookup sees `O` strictly through `Ord` (recording resolutions for replay in instances), keeping body and instance expansions identical for `Splice_agreement`.
  - Derivers (`Core.Sexp.derive`, `Core.Copy.derive`, `Core.Free.derive`) generate `implicit module`s and call generic implicit operations instead of relying on hardcoded builtin tables or `<name>_of_sexp` string-concatenation conventions.

---

## Implementation Plan (Milestone 4)

1. **Phase 1 — Syntax, AST, parser, printer, formatter, LSP, VS Code:** `implicit module` declarations/signature items, `implicit module M ['a] {E : S} : T`, `let implicit module`, `{M : S}` parameters/arrows, `{M}` explicit call arguments, and `..'r : Copy` / `..'r : Free` constraint printing. *(done)*
2. **Phase 2 — Typechecker (`lib/types`, `lib/typecheck`):**
   - Signature-indexed implicit environment (local + lexical + `open` + prelude + head-type and signature-module companion lookup respecting `.stagi` seals), transitive registration via `include`, direct > transitive specificity, structural-decreasing termination check, and `Compiled_sig` / `Sig_match` / `print-interface` support.
   - Deferred implicit resolution integrated with HM unification, functor bodies (`Splice_agreement`), quotes, and `Package_sig` rejection of unresolved implicit `val`s. *(done)*
3. **Phase 3 — Monomorphisation & Backends (`Treewalk`, `Runtime_eval`, `Core_ir`, `LLVM`, `Code_wire`, `Stag.Code.run`):**
   - Specialise resolved static and local implicit arguments (sharing existing functor specialisation machinery) across all backends. *(done)*
4. **Phase 4a — Prelude `Free` / `Copy` & synthesis:**
   - `Free` and `Copy` (`include Free`; `val copy : t -> t`) signatures + `free`/`copy`, `Access`-crossing automatic trivial `Free`/`Copy`, compiler-synthesised tuple/structural-record/variant/`box` `Free`/`Copy`, open row constraints (`..'r : Free`, `..'r : Copy`), Option B for closures/code, `Array` companion implicits, and `Shared.t` / `Owned.t` / `Ptr.Deep` / `Ptr.Shallow`. *(done)*
5. **Phase 4b — AST reflection, `Core` implicits, and derivers:**
   - `Stag.*` AST reflection for modular implicit syntax, `Core.Sexp` / `Core.Lru` / `Core.Map` implicits, `Core.Sexp.derive` migration to modular implicits, and `Core.Copy.derive` / `Core.Free.derive`. *(done)*
6. **Coroutine integration (Milestone 5):**
   - Typecheck-time coroutine liveness + synthesised conditional `Free` and `Copy` implicit functors for `'k`, lowered in `Suspension_plan` across all 4 backends, and wired into `Runner_ops` / `Dyn_co`.
