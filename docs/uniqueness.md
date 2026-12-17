# Ownership and resources: design comparison and proposal

**Status (17/12/2026): deferred.** Evan decided not to implement static
ownership now. Until then Stag keeps a convention: a coroutine frame owns its
captures, so a body must not free, return, yield or store a capture whose
`Free` does something; it hands out `copy t` instead. This document is the plan
for when Stag gets real resource types (external memory, C buffers, files,
refcounts). Design B remains the chosen future direction.

When implemented, this replaces the one-bit `owned ≤ borrowed` axis
(docs/modes.md, "The ownership axis") and the `Free` / `Copy` protocol
(docs/modular_implicits.md).

**Recommendation: design B, "Rust-lite"**:

- `Drop` is a coherent implicit signature (today's `Free`, made coherent and
  called automatically). Each type has one canonical `Drop` instance, declared
  next to the type.
- Types are *copy* by default. A type whose canonical `Drop` is non-trivial
  (user-written, or holding a value whose `Drop` is) is *move-only*
  (affine).
- Moves are checked flow-sensitively on local places.
- Drops are automatic: at scope exit, when unwinding, and on overwrite.
- `Clone` is an explicit, scoped modular implicit.
- Borrows are second-class (`local`) and follow lexical exclusivity rules.
  There are no lifetime annotations.
- Coroutine frames own their state per suspension point, with drop flags.
- Checkpointing gets its own `Snapshot` policy, separate from `Clone`.

Design A (OxCaml-style uniqueness modes) and design C (no static ownership) are
kept as shorter alternatives in §7 and §8, with the same evaluation. §9
compares all three.

---

## 0. What `Free` is for today (the stakes)

I checked every `Free` and `Copy` instance in `stdlib/` and in sink's library
(`/home/evan/dev/sink/sink`). **None of them releases anything outside the
GC.** Each one is one of these:

- **A no-op leaf.**
  - `Ptr.Shallow.Copy`
  - `Shared.Copy`
  - sink's `Handle.Copy`, `Var.Copy`, `Emitter_copy` and `Bind_frame.Free`.
- **A structural recursion into its elements.**
  - `Ptr.Deep`, `Owned`, `Box.Deep`, `Array`
  - `Option_*`, `List_*`, `Result_*`
  - `Core.Map`, `Core.Lru`.

  The recursion always bottoms out in no-op leaves. The memory itself (ptr
  cells, boxes, frames) is reclaimed by the GC in every case.

The only `free` bodies with an effect live in compiler tests: tracked counters
in `lib/llvm/test/test_frame_done_free.ml` and the `sealed_frame_*` tests. Sink's
`Bomb` (`test/review2_abort.stag`, `harness/review*_differential.stag`) is a
`copy` that raises, used to test aborts.

So today the protocol does two jobs, and they are conflated:

1. **Release of resources that don't exist yet.** docs/modular_implicits.md
   names the intended users: manual or `external`-provenance memory, C buffers,
   and CoW refcounts. Nothing in the repo uses them yet.
2. **Replay isolation for checkpoints.** This is what `Copy` actually
   decides in sink: whether a frame's captured `ptr`/`array` is shared or deep
   copied when a node checkpoints or restarts. The reason `Shared.make` appears
   65 times in sink (17 files) is to *opt out* of `Array.Copy`'s deep copy,
   not to manage any resource.

Consequences for the design:

- **The stakes of static ownership are future-facing.** Getting it wrong costs
  nothing today. Getting it heavy costs every user today.
- **Isolation (job 2) is a different question from ownership (job 1).** It
  needs a separate mechanism (`Snapshot`, §3.10) in every design. In design A
  it would hide inside inferred modes, which is where most of A's pain comes
  from.
- **The current sink code has real bugs that come from manual `free`.** Two
  independent reviews flagged them, and I confirmed each in
  `sink/runners.stag`:
  - `start` (lines 104–107, 111–114) runs
    `let fresh = C.copy body in drop_from 0; C.free p.*; p.* <- fresh`. If
    `drop_from` or `C.free` raises, `fresh` leaks and `p.*` stays a freed
    frame. A later `dispose` then frees it a second time.
  - `evict_oldest` (line 65) frees `snaps.[first.*].frame.*` but leaves the
    freed frame in the array. Only the `first` index keeps it from being freed
    or restored again. When compaction runs, `snaps.[i] <- snaps.[i+k]` also
    duplicates frames until `trim` pops them with `let _ =`. That is correct,
    but only because of care, not because anything enforces it.
  - `dispose` (lines 162–164) frees the frame and the snapshots but never the
    template `body`, so it leaks.

  Design B makes all three unrepresentable (§4.7). Design A catches the first
  two. Design C catches none of them statically.

---

## 1. Prior art: what makes each design ergonomic or painful

| System | Ergonomic | Painful | Lesson for Stag |
|---|---|---|---|
| **Rust** | Copy by default for plain data. Automatic `Drop`, including on unwind. Moves are flow-sensitive. NLL and two-phase borrows accept `v.push(v.len())`. | Lifetime annotations in signatures and structs. You can't move out of a `Drop` type's fields. Graphs and self-reference need `Rc<RefCell>` or indices. Generics need `T: Clone` bounds everywhere. | Keep Copy-by-default, auto-drop and flow-sensitive moves. Drop lifetimes by making borrows second-class. Graphs stay GC'd, and resources inside them go through a runtime-checked cell. |
| **Swift ~Copyable** (SE-0390/0377/0427) | Copyable is the default. Callers don't annotate borrows. | Noncopyable params "must declare whether the parameter uses the borrowing, consuming, or inout convention" ([SE-0390](https://github.com/swiftlang/swift-evolution/blob/main/proposals/0390-noncopyable-structs-and-enums.md)). SE-0390 left pattern matching as a consuming operation, which made enum payloads unusable ([forums](https://forums.swift.org/t/design-concerns-for-borrowing-and-inout-pattern-matching/68396)). | Parameter conventions belong in signatures, but should be *inferred* for let-definitions. Matching must be able to borrow from day one. |
| **Hylo/Val** | `let` (the default, an immutable borrow), `inout`, `sink`. Borrows are second-class, so there are no lifetimes. A Rust developer can read `let` as "pass by immutable borrow" ([tour](https://hylo-lang.org/docs/user/language-tour/functions-and-methods/)). | No first-class references, so graph structures are awkward. `&` is required at inout call sites. | Second-class borrows plus lexical exclusivity is the right weight. Stag already has `local` and `&x`. |
| **Austral** | Simple: linear types plus a borrow checker with "lexical lifetimes and an explicit borrow construct" ([Borretti](https://borretti.me/article/type-systems-memory-safety)). | Linear rather than affine, so every value must be explicitly destroyed. Explicit borrow blocks. | Be affine with automatic drop, not linear. Explicit consumption everywhere is the pain. |
| **Vale** | Generational references move use-after-free checks to runtime, giving borrowing without lifetime annotations ([Borretti](https://borretti.me/article/type-systems-memory-safety)). | Runtime cost and a runtime failure mode. | Use runtime checks only at the boundary where static checking is impossible (`Slot`). Design C is this approach applied everywhere. |
| **Koka FBIP / Lean Perceus** | Ownership is invisible: precise RC with reuse ([Perceus](https://dl.acm.org/doi/10.1145/3453483.3454032)). | Doesn't apply: it requires RC as the memory model. Stag has a GC plus bit-copies. | Reuse/in-place update is an optimisation for a later stage. Not a goal here. |
| **OxCaml uniqueness** (ICFP'24 *Oxidizing OCaml*) | Legacy defaults (aliased/many) mean OCaml code is unchanged. Borrowing reuses locality. | Explicit `borrow_` positions. Closure capture counts as an aliased use. Locality conflates stack storage with borrow lifetime (they plan to split it). Deep uniqueness needs `@@ aliased` and `Modes.Aliased.t` wrappers. Mode errors are hard to read. | Mode-based uniqueness is the most general option, but its costs fall on *data that is not a resource*. That is the wrong default for Stag, where every resource today is hypothetical. |

---

## 2. Goals and non-goals (design B)

**Guaranteed (in safe code):**

- No double drop.
- No use after drop or move.
- No drop while borrowed.
- Drops run on every exit: normal exit, `return`, exceptions, coroutine
  cancellation, and overwrite.
- A frame never drops a value that it handed out (by yield, return or move).
- Clone failure leaks nothing it constructed.

**Non-goals:**

- **Leak freedom.** The system is affine, so `forget`, cycles through `Slot`,
  and unreachable `Slot`s leak. Rust makes the same choice (`mem::forget` is
  safe).
- **Data-race freedom.** That is a separate axis.
- **In-place reuse (FBIP).** Possible later on top of move checking.
- **Linear "must use" types.**

**GC values are unaffected.** Every type whose canonical `Drop` is trivial is
copy. That covers ints, strings, closures, `ptr`, `array`, records, variants,
graph handles and frames that hold only these. Copy types are bit-copied and aliased
freely, with no checks, annotations or runtime cost. Code that never mentions a
resource type sees no difference except fewer annotations, because the
`owned`/`borrowed` axis and the identity `Copy` instances go away.

---

## 3. Design B in detail

### 3.1 `Drop`: a coherent implicit that decides copy vs move

- **The signature.** `Drop` is today's `Free`, made coherent and called by the
  compiler rather than by the user:

  ```
  module type Drop = sig
    type t
    val drop : t -> unit
  end
  ```

  It is a *language item*: the move checker and drop elaboration (§3.2,
  §3.12) know it by identity, not by name lookup.
- **Declaring a resource.** The type's module declares a `Drop` instance next
  to the type:

  ```
  type file = { fd : int }
  implicit module Drop : Drop with type t = file = struct
    type t = file
    let drop f = close_fd f.fd
  end
  ```

  Parameterised types use an implicit functor,
  `implicit module Drop {E : Drop} : Drop with type t = t[E.t]`.
- **Coherence by an orphan rule.** Unlike every other implicit, `Drop` has
  exactly one instance per type:
  - a `Drop` instance may only be declared in the module (tree) that defines
    its type;
  - there are no local `let implicit module` `Drop`s, no `Drop`s in unrelated
    modules, no `[@@implicit.fallback]` `Drop`s, and no explicit `{M}`
    arguments for a `Drop` parameter;
  - structural types (tuples, structural records, polymorphic variants) and
    builtins (`int`, `ptr`, `array`, closures, …) cannot be given one: theirs
    is always synthesised.

  So every scope resolves the same *canonical* instance, either through the
  type's companion module or by synthesis.
- **Movability is computed from the canonical instance.** A type is
  *move-only* iff its canonical `Drop` is non-trivial:
  - it is user-written; or
  - it is the compiler-synthesised structural `Drop` of a record, variant,
    tuple, `box` or coroutine frame (§3.9) that contains a value whose `Drop`
    is non-trivial.

  Every other type gets a synthesised no-op `Drop` and stays freely copyable.
  There is no separate kind, attribute or type clause to keep in sync with the
  instance.
- **Parameterised types** are decided per instantiation: `option[File.t]`'s
  synthesised `Drop` calls `File.Drop.drop`, so it is move-only;
  `option[int]`'s is a no-op, so it is copy. A transparent definition admits
  move-only arguments wherever its body does (immutable fields, yes; under a
  `ptr` or `array`, no).
- **Abstract types in signatures.** Exporting the instance is what declares an
  abstract type move-only:

  ```
  type t
  implicit module Drop : Drop with type t = t
  ```

  - `type t` with no exported `Drop` promises *copy*. That covers ~all
    existing abstract types.
  - `type t['a]` with no exported `Drop` promises copy, and its parameters
    only accept copyable types (the implementation may store them in a `ptr`).
    Exporting `implicit module Drop {E : Drop} : Drop with type t = t[E.t]`
    instead admits move-only arguments, and makes `t[a]` move-only iff `a`
    is.
  - Seal matching rejects hiding a non-trivial `Drop` behind a signature that
    doesn't export one (E11). Exporting a `Drop` whose implementation is
    trivial is allowed: outside the seal the type is treated as move-only.
  - When the implementation's type is an alias of another type, the export is
    satisfied by aliasing that type's canonical instance
    (`implicit module Drop = D`). Seal matching compares instances by
    identity; a fresh instance there would be an orphan.
  - `[%%generated]` interfaces export the `Drop` whenever it is non-trivial.
- **Type variables are copy-only.** A plain `'a` can't be instantiated at a
  move-only type. Generic code that accepts resources takes
  `{D : Drop with type t = 'a}` (§3.7).
- **Where move values are allowed.** Copy types can be duplicated, so
  anything that duplicates values implicitly requires copy contents. A move
  value cannot be put in any of these:
  - `Ptr.make`, `Box.make` with mutation, `array` (GC-aliased mutable cells);
  - global (escaping) closures, first-class module packages, `exn`
    payloads;
  - quotes (code runs any number of times).

  Immutable algebraic data (records, variants, tuples, `box`) *may* hold move
  values. The containing value is then move and is checked like any other, so
  `option[File.t]` and `list[File.t]` just work.
- **Owning containers** (new, in the prelude):
  - `Vec.t['a]` exports `implicit module Drop {E : Drop} : Drop with type
    t = t[E.t]`: a growable buffer that owns its elements and drops them when
    it is dropped. Its operations take `{D : Drop with type t = 'a}`. Access is
    by borrow (`Vec.get : Vec.t['a] @ local -> int -> 'a @ local`), or by
    moving elements out (`Vec.pop`, `Vec.swap_remove`, `Vec.take_front n`).
  - `Slot.t['a]` is a *copy* GC handle to a cell in state
    `Ready of 'a | Busy | Empty`. It is a prelude primitive (like `ptr`) whose
    parameter admits move-only types although its own `Drop` is trivial.
    Its operations likewise take `{D : Drop with type t = 'a}`:
    - **Operations:** `take`, `replace`, `put` and
      `with_ : Slot.t['a] -> ('a @ local -> 'b) @ local -> 'b` (exclusive
      access, runtime-checked).
    - **Runtime failures:** `Slot.Busy` on re-entry and `Slot.Empty` on an
      empty take.
    - **Cleanup:** contents are not dropped by the GC. Owners drain them
      explicitly with `Slot.drain`.
    - **Role:** this is Rust's `Rc<RefCell<Option<T>>>`. It is the one place
      where design C's runtime checks are used, and only where static checking
      is impossible (resources reachable from a GC graph).

    `'a` may be unsized: the frame is stored inline, like the RUNNER's `k`.
- **Module-level bindings.** A module-level `let` of move type is a *static
  place*: it may be borrowed but never moved, and it is never dropped. A
  module-level `let mut` of move type is rejected, because every alias of a
  first-class module could replace it; use a `Slot`.

### 3.2 Moves and automatic drops

- **Moves are checked flow-sensitively.** The check is a dataflow pass over
  *places*: locals, their fields, and derefs of local borrow pointers.
  - A by-value use of a move place moves it.
  - A later use of it is an error, unless every path has reassigned it.
  - Branches are independent. At a join, a place is in one of three states:
    definitely moved, definitely live, or maybe moved.
- **Drops are automatic.** Each one calls the type's canonical `Drop.drop`
  (or `D.drop` for a generic `{D : Drop}` value, §3.7).
  - At scope exit, every live or maybe-live move place is dropped, in reverse
    order of declaration. Maybe-moved places get a one-byte **drop flag** in
    the stack frame. Flags are only emitted for conditional moves, as in Rust.
  - When an exception unwinds, the same drops run, then the exception is
    re-raised.
  - On overwrite, `p.* <- v` (or `x <- v` for a `let mut`) evaluates `v`
    first, then swaps the old value out, writes `v`, and drops the old value.
    The cell is never observably freed-but-present. This makes
    `C.free p.*; p.* <- fresh` unnecessary and fixes its exception-safety bug.
- **`drop x` is an ordinary prelude function**,
  `let drop {D : Drop} (x : D.t) : unit = ()`. Moving `x` into it ends `x`'s
  life early, because the parameter is dropped at the end of `drop`. `free` is
  deleted. `forget : {D : Drop} -> D.t -> unit` is an intrinsic that
  suppresses the drop.
- **Destructors must not raise.** A `drop` that raises aborts the program with
  a fatal error naming the type. This is needed because unwinding must not
  start a second unwind. Stag has no effect system to prove it statically. In
  debug builds the interpreter reports which drop raised.
- **Inside a user-written `Drop.drop`, the parameter is its fields.**
  - The type's own `drop` doesn't run again on it.
  - The body may destructure it and move fields out.
  - Fields left unmoved are dropped after the body, in declaration order.

  Outside its `drop`, a type with a user-written `Drop` cannot be partially
  moved, because that would skip the destructor (the same rule as Rust). It
  can be borrowed field-wise. Types whose `Drop` is synthesised (for example
  a record holding two files) can be partially moved, and the rest is dropped
  at scope end.

### 3.3 Borrows: second-class, lexically exclusive, no lifetimes

Stag already has locality (`local` values can't escape their region) and `&x`
(a `ptr[t] @ local` to a place). The `owned`/`borrowed` axis is **removed**.
Borrowing is expressed with the existing modes.

- **Shared borrow (implicit).** A move value passed to a parameter at mode
  `local` is *borrowed*, not moved: `File.read_line (f : t @ local)`, called
  as `File.read_line f`.
  - The callee may read it, pass it on to other `local` parameters, and match
    on it (borrowing).
  - The callee may not move, drop or store it. Locality already rules out
    storing. The move checker rules out moving or dropping a borrowed binding.
  - The caller writes nothing. This is the Swift and Hylo convention:
    `borrowing` / `let` needs no call-site marker.
- **Exclusive borrow (explicit).** `&x` gives `ptr[t] @ local` with write
  access, used for mutation (`p.* <- v` drops the old value) and for
  `resume`.
- **Exclusivity is lexical and intraprocedural.** While a loan on place `x`
  is live:
  - with a shared loan: `x` can't be moved, assigned or exclusively borrowed;
  - with an exclusive loan: `x` can't be used at all except through the loan.

  These rules apply through *all* routes: other arguments of the same call,
  captures of local closures, and pointers derived from `&x` (reborrows). Places
  overlap by path prefix: `&a.f` conflicts with `a` and with `&a`, but not with
  `a.g`.
- **How long a loan lasts:**
  - **For a call argument:** the whole call, including the evaluation of the
    other arguments. This is the `f &r r` case: the second argument moves `r`
    while the first argument's loan is live, so it is rejected.
  - **When the result may contain the loan:** that is, the result is `local`
    and its type could contain a pointer. The loan extends to the end of the
    `let` scope that binds the result. Lexical, not NLL. This is still
    ergonomic because function-scoped loans of locals are short and Stag's
    locality inference already shrinks regions.
  - **For a local closure that captures `x`:** the closure's scope. The
    closure is a borrower: `inspect (&x) (fun () -> drop x)` is rejected,
    because the closure moves `x` while `&x` is borrowed. Even
    `inspect x (fun () -> drop x)` is rejected, because a closure that moves a
    capture is not allowed (§3.6).
- **No loans across `yield`.** This is the existing rule that locals don't
  cross suspension points (coroutines-impl.md). `resume` takes `&co`, which
  is exclusive for the call.
- **Why lexical and not NLL.**
  - Loans can only be held by locals, never by GC data, so Rust's hard cases
    don't arise: loans stored in structs, returned references, `get_or_insert`.
  - The checker never needs lifetimes in signatures. Every function boundary
    is a `local` parameter, whose loan lasts for the call.
  - If lexical scopes turn out to be painful in practice, NLL-style liveness
    can be added later as a pure relaxation (accepting more programs).

**Soundness summary.** Every way for a callee or a closure to reach `x`
(arguments, captures, pointers into `x`) is a loan recorded at the call or
binding site. Loans never outlive their lexical scope. GC data cannot hold a
move value, so there is no unchecked alias. So a moved or dropped value is
unreachable.

### 3.4 Pattern matching and partial moves

Matching a place is **borrowing by default**. Each binding of move type binds
by move only if the arm moves it; otherwise it binds a borrow. This is decided
per binding, like Rust's closure capture inference. If any binding moves, the
matched place is partially moved in that arm: the moved parts are gone, and the
rest is dropped at the end of the arm. This is legal only if the type's `Drop`
is synthesised, not user-written.

Matching an rvalue (a call result) consumes it, so unmoved parts are dropped at
the end of the arm.

There is no `switch consume x` (the SE-0390 lesson above).

### 3.5 Loops and recursion

Recursion is Stag's loop. A `let rec loop` that captures a move variable is a
local closure that borrows it (§3.6), and passing a move value as an argument
of `loop` moves it into that iteration. Moving a captured variable inside a
local closure is an error ("loop may run more than once"). This is the only
place where a `once` notion is needed, and it is a fixed rule, not a mode: a
closure that would move a capture is always rejected. Owning one-shot callbacks
are coroutines instead (§3.6).

### 3.6 Closures

- **A global (escaping) closure is copy**, so it **cannot capture a move
  value**. Doing so is an error naming the escape site.
- **A local closure captures move values by borrow**, shared or exclusive
  (when it assigns through `&x`). Capturing a move variable *forces* the
  closure local, and locality inference does the rest.
- **The stdlib's higher-order functions must take `local` closures** for
  borrowing captures to work, as OxCaml did across Base. For example, in
  `List.iter (fun l -> File.write f l) lines`, the closure borrows `f`.

  This is a mechanical sweep of the `.stagi` files (§5). Many are already
  inferred `local`.
- **Owning one-shot closures are coroutines with no yield.** `fun () => body`
  owns its captures, runs once, and is dropped if never run.
  `Once.call : (unit =[never]=> 'r)['k] -> 'r` wraps `resume`. This replaces
  OxCaml's `once` axis entirely.

### 3.7 Generics

- **A plain `'a` is copy-only.** Ordinary generic ML is unchanged: the
  existing code never sees a resource through a type variable, so every
  existing signature stays valid. Instantiating a plain `'a` at a move-only
  type is an error at the use site (E10).
- **Opting in is a `Drop` parameter.** A function taking
  `{D : Drop with type t = 'a}` may be instantiated at move-only types:

  ```
  let keep_first {D : Drop with type t = 'a} (x : 'a) (y : 'a) : 'a = x
  ```

  Inside it, `'a` is move-checked, and drop elaboration uses `D.drop` at
  scope exit, on overwrite and when unwinding (`y` above is dropped with
  `D.drop`). The dictionary is exactly what generic drop elaboration needs, so
  the opt-in costs nothing extra in the implementation.
- **Calling at copyable types** (including a caller's own plain `'b`, which is
  copy-only) resolves the synthesised no-op `Drop`, so callers write nothing,
  and monomorphisation erases the parameter and the calls. Adding
  `{D : Drop}` to an existing function is therefore backwards compatible; the
  prelude does it for the functions that are useful over resources
  (`Option.map`, `List.rev`, `List.map`, `Vec.*`, `Slot.*`, `drop`,
  `forget`).
- **No inference.** Unannotated let-definitions never gain a `Drop`
  parameter (implicit parameters are never silently inferred,
  docs/modular_implicits.md), so `let id x = x` stays copy-only.
- **Instances.** Generic instances over move-only element types take the
  element's `Drop` alongside the capability they need:
  `implicit module Option_clone {E : Clone} {D : Drop with type t = E.t}
  : Clone with type t = option[E.t]`. An instance that only handles copyable
  elements omits `{D}`.

### 3.8 `Clone`

```
module type Clone = sig
  type t
  val clone : t @ local read_only -> t
end
```

- `Clone` is an ordinary **scoped** modular implicit: local instances,
  companions and explicit `{M}` arguments all work. This is sound because
  `clone` produces a fresh owned value, so any implementation is safe. Unlike
  `Drop`, it needs no coherence, so `Ptr.Deep.Clone` / `Ptr.Shallow`-style
  local overrides keep working.
- **Copyable types** get a synthesised identity `Clone`. Today's
  zero-cost Access-crossing `Copy` is generalised to "any copy type".
- **Override instances remain** for code that wants a deep clone of GC data:
  `Ptr.Deep.Clone`, `Array.Deep.Clone`, `Lru.Clone`.
- **Removed.** `copy` and `Copy` are renamed to `clone` and `Clone`. Their
  `free` half becomes the coherent `Drop`, and `Clone` no longer includes it:
  a scoped signature can't include a coherent one, because every `Clone`
  instance would then also register as a (possibly orphan) `Drop`. Code that
  clones move-only values takes both `{C : Clone}` and
  `{D : Drop with type t = C.t}`.

### 3.9 Coroutines

A coroutine frame `(a =[y]=> r)['k]` gets a compiler-synthesised canonical
`Drop` built per state from the canonical `Drop`s of what it holds (below),
or from `D.drop` for a generic value whose `{D : Drop}` is in scope. So it is
**move-only iff it holds a move-only value in some state**, and is otherwise
copy. All of sink's current node bodies capture only copy data (ints, handles,
arrays of handles, closures), so their frames are copy, `co` is bit-copied,
and snapshots are bitwise (subject to §3.10).

**Ownership per state.** For each state `s` (Start, each suspension point, and
Done), the frame's *held set* `H(s)` contains every move value the frame owns
at `s`. That covers:

- captures not yet moved out;
- locals live across the yield;
- a held resume argument;
- the child frame of a `yield_from` in progress;
- values that are *dead but not yet dropped*: their scope extends past `s`,
  but they are no longer used after it.

  Lexical scope decides when they drop, as in §3.2, which keeps drop order
  predictable. The suspension plan already records liveness per point
  (`Coroutine_frame_info.held_at`). `H(s)` extends it with "in scope and not
  moved", from the move checker.

Done holds nothing: on return, the body's own scope exits have already dropped
or moved everything.

**Drop flags per edge.** Where the move checker says a place is *maybe moved*
at `s` (moved on some path between the previous suspension point and `s`), the
frame layout gets a flag bit for it. Flags are set on the moving edge. Places
that are definitely live or definitely moved need no flag: the state number
already encodes them.

**Transfer rules:**

- **`yield x` / `return x`.** `x` is moved into the step result *before* the
  frame suspends or reaches Done, so it is not in `H(s)`. The frame never drops
  what it handed out.
- **Resume argument.** It may be move. It is moved into the body at the resume
  point.
- **Cancel** (dropping a suspended frame). This runs the frame's synthesised
  `Drop`: `match state with s -> drop H(s) (respecting flags)`. Children are
  dropped recursively.
- **Exception out of the body.** The body's unwinding drops (§3.2) drop every
  in-scope move value, including captures not yet moved. The frame then goes
  to Done, holding nothing. So "return, cancel and unwind drop exactly the
  remainder".
- **Running.** Re-entrant `resume` is still the existing runtime error. In
  practice `&co` exclusivity prevents it statically, except through `Slot`,
  which raises `Slot.Busy`.
- **Frame `Clone`** is synthesised iff every value in every `H(s)` has a
  `Clone` instance. Copy values are bit-copied. It clones `H(current)` in
  layout order. If a `clone` raises, it drops the values already cloned (the
  *constructed prefix*) and re-raises. The source frame is untouched.

**Decision: may a body move its captures out, or are captures live across
yields borrow-only?** The recommendation is **allow moves, with drop flags**.

- **Bodies run once.** Moving a capture is the natural program:
  `fun () => (yield 0; File.close f; 7)` or `fun () => (yield 0; f)`. The
  borrow-only alternative forces every such body through `Slot` or
  `option` + `take`. That is runtime checks and ceremony for the most common
  resource-coroutine pattern (hand off at the end).
- **Rust async blocks and generators do exactly this.** It is known to be
  implementable and teachable.
- **Most moves need no flag.** A capture moved after the last yield is never
  in any `H(s)` past that point. Flags are only needed for a conditional move
  *between* two suspension points.
- **It deletes a special rule.** "The frame loses Copy/Free when a capture
  escapes" was a symptom of not tracking moves. With moves tracked, a frame
  whose body hands out `t` is still droppable (it drops `t` only in states
  before the hand-off), and cloneable if `t` has `Clone`.
- **Cost.** A flag word in the frame layout when needed, and per-state drop
  code in the synthesised drop. Borrow-only would make the frame drop
  state-independent: simpler, but it moves the complexity into every user's
  code.

**Loans and yields.** A body may borrow its own captures and locals between
yields (lexical loans end before `yield`, enforced by the existing local rule).
It can't hold a loan across a yield. To keep a pointer to the frame's own
state across a yield, re-take `&x` after resuming.

### 3.10 `Snapshot`: replay isolation, separate from `Clone`

Checkpointing (sink's value_runner) and restarting (copying the template
`body`) must make a replay behave like a fresh run with the same inputs. This
is **not** ownership. Even a copyable, bitwise-copied frame breaks replay
if the body writes to a captured `ptr` or `array`: the replay sees writes made
after the checkpoint. And restarting from the template has the same problem,
which sink currently avoids by deep `Copy` or by `Shared`.

```
module type Snapshot = sig
  type t
  val snapshot : t @ local read_only -> t
end
```

**Frame `Snapshot` is synthesised per held value** (every value in `H(s)`, not
just move values). For each value, the first rule that applies decides:

1. **Deeply immutable values are shared.** These are types that cross the
   access axis (no reachable `ptr` or `array`).
2. **Values the body only reads are shared.** "Only reads" means held at
   `read_only`, using the access mode already inferred for the capture or
   local.
   - Replay then reads current contents, which is what a fresh run would read.
   - This depends only on the body's own uses, never on outer code, so it is
     not the "semantics by inferred outer mode" trap of design A (§7).
3. **Otherwise a `Snapshot` instance is required.** This applies to values
   the body writes through, and to move values. The instance is resolved
   normally (scoped).
   - Graph handles' companions declare `implicit module Snapshot =
     Snapshot.Share`. Writes go through the graph protocol, which versions
     them.
   - Move types with `Clone` get `Snapshot.Of_clone`.
   - Raw `ptr` and `array` deliberately have no default. The user picks
     `{Ptr.Deep.Snapshot}` or `{Array.Deep.Snapshot}` (isolate), or
     `{Ptr.Snapshot_share}` (opt in to sharing).

**Frame-local mutable state needs no snapshot instance.** `let mut` variables
live across yields are stored in the frame, so the bitwise part of the snapshot
isolates them.

Sink's `node` and `value_runner` change their requirement from
`{C : Copy with type t = frame}` to `{S : Snapshot with type t = frame}`.
`start` uses `S.snapshot body` for both fresh starts and restores.

### 3.11 Modes after the change

| Axis | Status |
|---|---|
| Ownership (`owned ≤ borrowed`) | **Removed.** Also removed: `Unsafe.assume_owned`, `Mode_rules.held_by_frames`, the `Coroutine.leaves` checks and the ownership component of mode serialisation. |
| Locality | Unchanged. It is now also what makes a borrow a borrow. |
| Access (`writable ≤ read_only`) | Unchanged. Shared borrows are `local read_only` by convention (not required). `Snapshot` reads it. |
| Stage / provenance | Unchanged. Quotes can't embed move values (code is duplicable). A move value may be a *free variable* of a quote only by being spliced at a use where it is moved in once. That is rare; the recommendation is to reject it for now with a clear error, and that is not a deferral of anything Incr needs. |

### 3.12 Exceptions and the interpreter/backends

- **Drop elaboration is one pass on the Typed IR** (`lib/ir`), before eval
  and core_ir lowering. It inserts explicit drop calls, drop-flag slots, and
  `try … with e -> drops; raise e` handlers around scopes that hold move
  values.
  - Every backend (treewalk, runtime_eval, the core_ir/LLVM path and the JIT)
    gets identical semantics from one implementation.
  - Code without move values is untouched, so there is zero cost.
- **LLVM exceptions use `setjmp` handlers** (`lib/llvm/src/emit.ml`
  `Exn_setjmp`). One handler per function that holds move values, dispatching
  on drop flags, keeps that cost per function, not per scope.

---

## 4. Ergonomics evaluation (design B)

"Annotations" counts what the programmer writes for ownership: `Drop`
instances and their exports, `{D : Drop}` parameters, `&`, `forget`,
instance arguments, wrapper calls. "Removed" counts ownership boilerplate
deleted.

### 4.1 Ordinary ML code

```
let sum_lengths (xs : list[string]) = List.fold_left (fun n s -> n + String.length s) 0 xs
let cells = Array.init 10 (fun i -> Ptr.make i)
```

These are unchanged under B, with **0 annotations**. Everything here is copy.
Under today's design, the same code also needs nothing *unless* it reaches
frames, where `owned`/`borrowed` and `Copy` choices appear.

### 4.2 A file handle

**Today** (protocol only; nothing enforces it):

```
module File = struct
  type t = { fd : int }
  implicit module Free : Free with type t = t = struct
    type nonrec t = t
    let free (f : t @ local) = Unix_ext.close_noerr f.fd
  end
  let open_ path = { fd = Unix_ext.openfile path }
  let read_line (f : t @ local) = ...
end

let count_lines path =
  let f = File.open_ path in
  let loop n = match File.read_line f with None -> n | Some _ -> loop (n + 1) in
  match loop 0 with
  | n -> free f; n
  | exception e -> free f; raise e
(* let g = f in free f; free g   -- compiles, double close *)
```

**B:**

```
module File : sig
  type t
  implicit module Drop : Drop with type t = t   (* declares t move-only *)
  val open_ : string -> t
  val read_line : t @ local -> option[string]
  val close : t -> unit                       (* early close that reports errors *)
end = struct
  type t = { fd : int }
  implicit module Drop : Drop with type t = t = struct
    type nonrec t = t
    let drop f = Unix_ext.close_noerr f.fd
  end
  let open_ path = { fd = Unix_ext.openfile path }
  let read_line (f : t @ local) = ...
  let close { fd } = Unix_ext.close fd         (* inside the module: see §10 Q1 *)
end

let count_lines path =
  let f = File.open_ path in
  let loop n = match File.read_line f with None -> n | Some _ -> loop (n + 1) in
  loop 0                                      (* f dropped here, or when unwinding *)
(* let g = f in drop f; drop g   -- error: f was moved on line 1 *)
```

| | Today | B |
|---|---|---|
| Library | 5 lines of instance | the same 4-line instance (now `Drop`) + its 1-line export |
| User | 2 `free` calls + an exception handler | **0** |

### 4.3 Prelude instances

**Option.** Today there are two instances, 18 lines (`Option_free` and
`Option_copy`, prelude.stag lines 554–571). **B:**

```
implicit module Option_clone {E : Clone} {D : Drop with type t = E.t}
  : Clone with type t = option[E.t] = struct
  type t = option[E.t]
  let clone (o : t @ local read_only) = match o with None -> None | Some x -> Some (E.clone x)
end
```

`option`'s `Drop` is synthesised structurally, so that half disappears:
**−10 lines**. The same applies to `List_*` and `Result_*`, about −35 lines
in total.

**Other prelude modules:**

| Module | Today | B |
|---|---|---|
| `Ptr.Shallow.Copy` (~8 lines) | | Deleted: `ptr` is copy. |
| `Ptr.Deep.Free/Copy` (~12 lines) | | Becomes `Ptr.Deep.Clone` + `Ptr.Deep.Snapshot`, ~8 lines. |
| `Shared.t` | 20 lines | Deleted: a plain `ptr` is already shared. |
| `Owned.t` | 22 lines | Deleted. "An owned cell" is now `Vec`/`Slot`, or simply the move value itself. |
| `Box.Deep` | | Same as `Ptr.Deep`. |
| `Array.Free/Copy` | | Becomes `Array.Deep.Clone`/`Snapshot`. Arrays of move values are `Vec`. |
| `Unsafe.assume_owned` | 3 stdlib uses, 40 in lib tests | Deleted. |

**New:** `Vec`, `Slot` and `Once`, about 150 lines of prelude, written once.

### 4.4 Core.Map and Core.Lru

- **`Map.t['k,'v,'m]`.** It is transparent (a variant over `box`ed nodes), so
  its `Drop` is synthesised structurally. Its `Free`/`Copy` instances
  (map.stag lines 280–310, about 30 lines) are deleted: a map of copy values
  has a no-op `Drop` and is copy, and a deep clone of a persistent map is
  pointless. Its operations take plain `'k`/`'v`, so maps hold copyable
  values, which suits structure sharing. **0 annotations, −30 lines.**
- **`Lru.t`.** A mutable doubly linked list of `ptr` cells, abstract in
  `lru.stagi`. It exports no `Drop`, so it is copy and its keys and values
  must be copyable, which is what `ptr` needs anyway.
  - `Free` (lru.stag lines 137–157) is deleted.
  - `Copy` becomes `implicit module Snapshot {K : Snapshot} {V : Snapshot}`,
    the same body renamed. A checkpointed body that *writes* a captured Lru
    must isolate it, and this states that explicitly.
  - **0 new annotations, −20 lines.**
  - A cache of resources would be `Lru.t[k, Slot.t[file]]`, explicitly
    runtime-checked. That is acceptable, because evicting resources from a
    shared cache is inherently dynamic.

### 4.5 A coroutine checkpoint example

```
let counter (log : ptr[list[int]]) =
  fun () =>
    let mut n = 0 in
    let loop () = n <- n + 1; log.* <- n :: log.*; yield n; loop () in
    loop ()
```

- **Today.** Copying the frame needs `Copy` for `ptr[list[int]]`. The user
  must write `{Ptr.Deep.Copy}` or wrap with `Shared`, and picking wrongly is
  silent.
- **B.** `n` is frame-local, so it is isolated by the bitwise copy. `log` is
  written through, so `Snapshot` for the frame needs a choice. Without one:

  ```
  Error: Checkpoints of this coroutine would share log : ptr[list[int]], which the body
         writes (line 4); a replay would see writes made after the checkpoint.
    Hint: isolate it with {Ptr.Deep.Snapshot}, share it deliberately with
          {Ptr.Snapshot_share}, or keep the state in the frame (let mut).
  ```

  That is **1 annotation**, now *required where it matters*. Today the same
  annotation is required everywhere, including when the body only reads.

- **Resource variant.**

  ```
  fun () => (let line = File.read_line f in yield line; File.close f; 7)
  ```

  Here `f` is moved into the frame, and the outer `f` is consumed. Then:
  - `H(Start) = H(s1) = {f}`, and Done holds nothing.
  - Dropping the frame at `s1` closes `f`.
  - Returning closes `f` explicitly, and the frame doesn't touch it again.
  - **0 annotations.** Today this frame "loses Free", so it can't be freed.

### 4.6 Sink handles and graph cells

| Code | Today | B |
|---|---|---|
| `handle.stag` `type t['a] = {cell : ptr[Node_cell.t['a]]}` | + 6-line identity `Copy` instance | type unchanged; instance **deleted**; `implicit module Snapshot = Snapshot.Share` (1 line) |
| `incr.stag` `Var.t` | identity `Copy` (6 lines) | deleted; `Snapshot.Share` (1 line) |
| `Signal.emitter` | `Emitter_copy` (6 lines) | deleted; `Snapshot.Share` (1 line) |
| `runners.stag` `Bind_frame` | no-op `Free` (5 lines) | deleted (copy) |
| `graph.stag` `Node_cell.t['a]` | no instance | unchanged (`'a` copy: node values are GC data) |
| `incr.stagi` abstract types (`State.t`, `Stats.t`, `Var.t`, `Observer.t`, `emitter`, …) | — | **0 `Drop` exports** (default copy) |
| `read_with` | `Shared.make f` / `Shared.get` | `f` captured directly (closures are copy; read-only) |

Sink library total: −23 lines of instances, +3 `Snapshot.Share` lines, and 0
`Drop` instances or exports. Design A by comparison needs about 10
`: crosses` kinds plus 4 `@@ aliased` fields.

### 4.7 Sink `value_runner` (with checkpointing)

**Case 1: frames are copy** (every node body today). The runner's logic is
unchanged. The `free` calls and their bugs disappear:

```
let value_runner {S : Snapshot with type t = (unit =[Req.t]=> 'a)['k]}
    (cell : ptr[Node_cell.t['a]]) (body : S.t) : (module RUNNER) =
  (module struct
    type k = S.t
    let mut co = S.snapshot body
    let snaps : array[Snap.t[k]] = [||]                 (* copy frames: plain array *)
    ...
    let evict_oldest () = first.* <- first.* + 1; (compaction unchanged; no free) ...
    let start p k =
      match latest_at_most k with
      | -1 -> drop_from 0; p.* <- S.snapshot body; Start.Fresh
      | i -> let s = snaps.[i] in p.* <- S.snapshot s.frame.*; drop_from (i + 1);
             Start.Restored (s.index, s.pending)
    let snapshot p index pending max = ... Array.push snaps {...; frame = Box.make (S.snapshot p.*)} ...
    let dispose _ = drop_from 0
  end : RUNNER)
```

**Case 2: generic over move-only frames** (a body owning a resource). The
runner takes the frame's `Drop`, and the template, the live frame and the
snapshots are all owned:

```
module type RUNNER = sig
  type k : unsized
  implicit module Drop : Drop with type t = k          (* k may be move-only *)
  val co : Slot.t[k]                                  (* was: val mut co : k *)
  ...                                                  (* start/step/...: ptr[k] @ local, unchanged *)
end

let value_runner {S : Snapshot with type t = (unit =[Req.t]=> 'a)['k]}
    {D : Drop with type t = S.t} (cell : ptr[Node_cell.t['a]]) (body : S.t)
    : (module RUNNER) =
  (module struct
    type k = S.t
    implicit module Drop = D                           (* k's canonical Drop, re-exported *)
    let body = Slot.make body                          (* template: owned, drained in dispose *)
    let co = Slot.make (Slot.with_ body S.snapshot)
    let snaps : Slot.t[Vec.t[Snap.t[k]]] = Slot.make (Vec.create ())
    let drop_from n = Slot.with_ snaps (fun v -> Vec.truncate v (Int.max n 0))  (* drops popped frames *)
    let evict_oldest () = Slot.with_ snaps (fun v -> Vec.drop_front v 1)        (* moves out, drops *)
    let start p k =
      match latest_at_most k with
      | -1 -> drop_from 0; p.* <- Slot.with_ body S.snapshot; Start.Fresh    (* old frame dropped after the write *)
      | i -> ...; p.* <- Slot.with_ snaps (fun v -> S.snapshot (Vec.get v i).frame); ...
    let dispose _ = drop_from 0; drop (Slot.take co); drop (Slot.take body)
  end : RUNNER)
```

The scheduler changes 6 call sites from `R.step &R.co` to
`Slot.with_ R.co R.step`, plus `R.dispose`.

**Bugs fixed by construction:**

1. **Exception safety in `start`.** `p.* <- v` evaluates `v` first and then
   drops the old value, so there is no window in which the cell holds a freed
   frame.
2. **`evict_oldest`.** `Vec.drop_front` moves elements out, so a freed frame
   cannot remain reachable. Compaction is internal to `Vec`.
3. **The `dispose` leak.** `body` is an owned value. Forgetting it is a leak,
   which is allowed, but `Slot` debug builds report undrained slots at graph
   disposal. The explicit `drain` on graph disposal is now part of the
   `State` teardown.

| | Today | B, case 1 | B, case 2 |
|---|---|---|---|
| Manual `free` calls | 5 | 0 | 0 |
| Ownership annotations | 0 (but 3 latent bugs) | 0 | 1 `{D : Drop}` + 1 `Drop` export/alias in RUNNER + `Slot`/`Vec` in 6 runner lines + 6 scheduler sites |

**Recommendation for case 2.** Do it, because resources in nodes are the use
case motivating real ownership. Sink's API makes it opt-in: `I.node` keeps
`'k` copy-only, and `I.node_owning` takes `{D : Drop with type t = frame}`.
Both share the runner (`I.node` passes the frame's no-op `Drop`).

### 4.8 User node bodies and tests

```
(* test/ownership.stag: unchanged *)
I.node b (fun (_ : unit) => let v = yield_from (I.read x) () in Int.add v 1)

(* test/review3_perf.stag, today *)
let bs = Shared.make b_cells in
I.node st (fun (_ : unit) => ... yield_from (I.read_result (Shared.get bs).[i]) () ...)

(* B: the body only reads b_cells, so the snapshot shares it *)
I.node st (fun (_ : unit) => ... yield_from (I.read_result b_cells.[i]) () ...)
```

- User node bodies: 0 annotations, and **−65 `Shared` lines** across sink.
- `Bomb` in the tests becomes `implicit module Snapshot : Snapshot with type
  t = t` with the same raising body. One rename per file, 6 files.

### 4.9 Totals

| Body of code | Today (ownership-related) | B |
|---|---|---|
| Ordinary ML (no frames) | 0 | 0 |
| Prelude instances | ~150 lines (Free/Copy/Shared/Owned/Shallow/Deep) | ~60 (Clone/Snapshot) + ~150 new (Vec/Slot/Once) |
| Core.Map/Lru | ~50 lines | ~15 (Lru.Snapshot) |
| Sink library | 4 identity instances, 5 `free` calls, 3 latent bugs, `Shared` in `read_with` | 3 `Snapshot.Share` lines, 0 `Drop`s, 0 frees |
| Sink tests/harness | 65 `Shared` lines, 6 `Copy` instances | 0 `Shared`, 6 `Snapshot` instances |
| A resource type | 1 instance + manual frees and handlers at every user | 1 `Drop` instance + its export; 0 at users |
| Generic code over resources | n/a (nothing enforced) | 1 `{D : Drop}` per function or instance that accepts move-only types |
| Compiler test suite | 245 Free/Copy instance lines in 27 files; ~170 `owned`/`borrowed` | Rewritten (§6, phase 5). This is the largest one-off cost. |

---

## 5. Error messages (design B)

Every error names the value, the conflicting site, and a fix. The move checker
records the *reason* for each state (the site of the move, loan or drop), as
`Mode.Reason` does today.

| # | Situation | Message |
|---|---|---|
| E1 | Use after move | `f was moved on line 3 (passed to File.close, which takes it), so it can't be used here.` Hint: `to keep f, pass it to a parameter that borrows it (@ local), or clone it first.` |
| E2 | Maybe moved | `f may have been moved: the true branch on line 4 moves it, and execution can reach here from that branch.` Hint: `move it in both branches, or reassign it before this use.` |
| E3 | Move inside a local closure or loop | `This closure moves f, but it may run more than once (it is passed to List.iter).` Hint: `borrow f instead, or use a coroutine (fun () => ...) to run once and own it.` |
| E4 | Escaping closure captures a resource | `This closure captures f : File.t, a resource (File.t has a Drop), but the closure escapes (returned on line 9), and escaping closures can be copied.` Hint: `keep the closure local, move f into a coroutine, or store it in a Slot.` |
| E5 | GC container | `Ptr.make needs a copyable value, but File.t is a resource (its Drop is declared at file.stag:3).` Hint: `use Slot.make for a shared, runtime-checked owner, or Vec for an owned collection.` |
| E6 | Borrow conflict in a call | `r can't be moved by the second argument: the first argument (&r) borrows it for the whole call.` |
| E7 | Closure moves a borrowed value | `This closure moves x, but x is borrowed by &x (first argument of inspect) for this call.` |
| E8 | Move while borrowed by a local result | `x can't be moved: v (line 5) may point into it, and v is in scope until line 12.` |
| E9 | Loan across yield | (existing) `p points into the frame's x and can't be kept across this yield; take &x again after it.` |
| E10 | Generic instantiation | `'a in wrap only accepts copyable types, but here it is File.t, a resource (its Drop is declared at file.stag:3).` Hint: `if wrap never duplicates its argument, give it a {D : Drop with type t = 'a} parameter.` |
| E11 | Seal mismatch | `The implementation of t holds a resource (field fd : Fd.t has a Drop), but the signature exports no Drop for t, which promises a copyable type.` Hint: `add implicit module Drop : Drop with type t = t to the signature.` |
| E12 | Partial move of a Drop type | `Can't move fd out of c : Conn.t: Conn.t has a user-written Drop, which needs all its fields.` Hint: `borrow it (c.fd at a @ local use), or take it apart inside Conn's module.` |
| E13 | Module-level mutable resource | `A module-level let mut can't hold a resource (k may be one): any alias of the module could replace it.` Hint: `use a Slot.t.` |
| E14 | Quote | `The quote can't embed f: File.t is a resource, and code may run any number of times.` |
| E15 | Exception payload | `An exception can't carry a resource (File.t): exceptions are copyable.` |
| E16 | Snapshot of a written capture | See §4.5. |
| E17 | Missing frame Clone | `This coroutine can't be cloned: in state 'after yield on line 6' it holds f : File.t, which has no Clone.` |
| E18 | Runtime: raising drop | `fatal: the drop of File.t raised Unix_error(EBADF) (drops must not raise)` |
| E19 | Runtime: Slot | `Slot.Busy: the frame of node 12 is already in use (resumed re-entrantly)`, and `Slot.Empty`. |
| E20 | Orphan Drop | `This Drop instance is for File.t, which is defined in File; a Drop may only be declared in the module that defines its type.` Hint: `wrap the type in a new type of your own and give that a Drop.` |
| E21 | Scoped Drop | `A Drop can't be bound locally (let implicit module), marked as a fallback, or passed explicitly: every scope must see File.t's one Drop.` |

LSP:

- hover shows the move state of a variable;
- the diagnostic's related information points at the moving or borrowing
  site;
- hover on a type says whether it is move-only, and links to its canonical
  `Drop`.

---

## 6. Implementation plan (design B)

**Phase 1 — coherent `Drop`.** No new syntax: `Drop` is an ordinary
signature with extra rules.

- *Prelude:* `module type Drop`, known to the compiler as a language item by
  its resolved declaration (a typed reference, not a name lookup).
- *lib/typecheck (implicits):*
  - the orphan check on `implicit module` declarations targeting `Drop`
    (E20), and rejection of local, fallback and explicit `Drop`s (E21);
  - `Drop` resolution that skips lexical scope and goes to the type's
    companion or to synthesis, so it always yields the canonical instance;
  - structural `Drop` synthesis in `Implicit_synth` (records, variants,
    tuples, `box`), recording whether the result is trivial.
- *lib/types:* movability as a function of a type declaration and its
  arguments, derived from (and cached with) the canonical instance, never
  stored separately.
- *lib/typecheck (checks):*
  - plain type variables reject move-only instantiations (E10); a variable
    is move-capable iff `Drop` evidence for it is in scope;
  - the GC-container rules (E4, E5, E14, E15);
  - seal matching (E11), comparing aliased `Drop` exports by instance
    identity.
- Editor tooling: no grammar change; LSP hover for movability.

**Phase 2 — move and borrow checker.** A new
`lib/typecheck/src/move_check.ml`. It is a dataflow pass over places in the
typed tree, after mode inference. It covers:

- loans and exclusivity;
- per-binding borrow-or-move inference in matches and captures.

Its output is a `Drop_plan.t`: scope exits, flags, and the move set per edge.

**Phase 3 — drop elaboration.** `lib/ir`, Typed IR → Typed IR. All backends
inherit it.

- explicit drops, flags, unwinding handlers and the overwrite swap;
- `drop`, `forget` and `Once` in the prelude.

Tests: expect tests with a `Tracked` type that prints drop events. They cover
drop order, every exit kind, flags, and the eval/LLVM differential.

**Phase 4 — coroutines.**

- *`lib/eval/src/suspension_plan.ml`, `Coroutine_frame_info`:*
  - `H(s)` from the Drop_plan;
  - flag bits in `Layout`.
- *`Implicit_synth`:* replace frame Free/Copy synthesis with the frame's
  canonical per-state `Drop` and Clone/Snapshot synthesis, including
  failure-prefix cleanup.
- *Remove:* `Mode_rules.held_by_frames`, `Coroutine.leaves` and
  `Frames.find_ownership`.

**Phase 5 — remove the ownership axis; replace Free/Copy.**

- *lib/mode:* the axis itself (axis, const, crossing, printing,
  `code_wire`/`syntax_value`/`syntax_decode` serialisation).
- *Prelude:* delete `assume_owned`, `Shared`, `Owned` and `Ptr.Shallow`;
  `Free` → `Drop` (coherent), `Copy` → `Clone` (scoped, no longer
  including `Drop`); add `Snapshot`, `Vec` and `Slot`.
- *Migration:*
  - delete the no-op and structural `Free` instances, including the local
    and orphan ones in tests; the few with effects (tracked counters) move
    next to their types;
  - add `{D : Drop}` to the prelude functions listed in §3.7;
  - the stdlib `.stagi` HOF sweep to `local` closures;
  - the compiler tests (245 instance lines, ~170 mode mentions);
  - docs (learn_stag, modes, modular_implicits, coroutines-impl).

**Phase 6 — sink.** Snapshot instead of Copy in `node`/`value_runner`;
`Shared` removal; case-2 runner with `Slot`/`Vec`; graph-disposal drain; tests
for resources in nodes (cancel, restore, evict, dispose, abort with `Bomb`).

**Risks:**

- The setjmp cost in functions holding resources. This is bounded to one
  handler per function.
- Lexical loans may reject reasonable code. The mitigation is NLL as a later
  relaxation; collect the rejected cases first.
- Generic code over resources needs explicit `{D : Drop}` parameters, which
  may feel heavy in resource-heavy libraries (§10 Q5).
- Leaks through `Slot` are silent. Debug-build accounting mitigates this.
- Test churn is the dominant cost.

---

## 7. Alternative A: OxCaml-style uniqueness modes (summary)

**The design:**

- **Axes.** `unique ≤ aliased` replaces `owned ≤ borrowed`; `many ≤ once`
  is added for closures. Legacy defaults are aliased and many, with inference
  in let-definitions.
- **`Free`/`Copy` become coherent implicits:** no orphans, no local
  instances.
- **Mode crossing** is computed per type: the components cross structurally,
  and the type has no hand-written `Free`.
- **Annotations:**
  - `@@ aliased` field modalities replace identity instances;
  - abstract types need `: crosses`, and type params can take
    `('a : crosses)`.
- **Borrows** are implicit via `local aliased`.
- **Mutable cells** use `take`/`exchange`.
- **Coroutine frames** carry per-state owned sets (the same `H(s)` as B).

**Safety:** the same as B for resources, plus in-place reuse of unique GC data.
But drops are **manual** (`free` must still be called), so leaks and missing
frees on exceptions stay the user's job, unless an auto-drop is added on top,
which then is design B plus modes.

**Ergonomics (same examples):**

| Example | Cost under A |
|---|---|
| Ordinary ML | 0 |
| File | `@ unique` on the API, plus manual `free` and exception handlers at users (2 + handler per user). |
| Sink abstract types | ~10 `: crosses` (`State`, `Stats`, `Var`, `Observer`, `emitter`, RUNNER `k`, `Lru.t`, `sexp`, …). |
| Sink handles | 4 `@@ aliased` fields (plus deleting the identity instances). |
| `value_runner` | 3 `Ptr.exchange` rewrites; still 4 manual frees (the leak and the evict hazard remain). |
| Coherence breakage | 32 local `let implicit module` Free/Copy bindings, 10 explicit `{Ptr.Deep.Copy}`-style arguments, 53 orphan instances on builtins (mostly in tests); each needs a newtype. |
| Copy signature | `local aliased -> unique` conflicts with stack-allocated copies. It needs a `globalize` intrinsic or a split of locality. |

**The decisive problem: semantics by inferred mode.** A frame's `Copy`
behaviour (deep copy vs share) depends on whether a capture is inferred unique
or aliased. That depends on whether the *outer* code uses the variable again
later. So adding a `print` after `I.node … (fun () => … arr …)` silently changes
checkpoint semantics. Every mitigation (refusing it, or warning) is either an
annotation or a spooky error.

B avoids the problem by splitting ownership (types) from isolation
(`Snapshot`, decided by the body's own access).

**Implementation:** the largest of the three.

- two new mode axes threaded through every mode solver path;
- crossing computation;
- coherence enforcement in `Type_env`/`Free_instance`;
- seal-time kind checks;
- a flow-sensitive uniqueness analysis;
- plus the same frame work as B.

And *still* no automatic drops.

## 8. Alternative C: no static ownership (summary)

**The design:**

- remove the `owned`/`borrowed` axis;
- `Free` stays a convention;
- resources protect themselves dynamically:
  - `File.t = {fd : ptr[int]}`, where `close` sets `-1` and is idempotent;
  - use after close raises;
- external C memory uses generation-checked handles (Vale-style) so that a
  double release is detected.

**Safety:** no static guarantee. Double release is benign or detected at
runtime, use-after-release raises, and leaks are silent. Frames' `Free`/`Copy`
remain hand-chosen, so sink's three bugs stay. They are only *detected*, at
runtime, if the frame type opts in to poisoning.

**Ergonomics:** 0 annotations anywhere. But each resource type carries its own
runtime protocol (~10 lines), every user still writes `free` and exception
handlers, and `Shared`/`Ptr.Deep` choices for frames stay (65 `Shared` lines
remain).

**Implementation:** smallest. Delete the axis (phase 5 of B minus the
Free→Clone rename), and add a `Poison`/generation helper.

**Incr:** unchanged, bugs included.

**Where it is right:** if Stag never grows real external resources, C is
enough. But modular_implicits.md lists external memory and CoW refcounts as
goals. Refcounts in particular *need* exact drop discipline: a missed or
duplicated decrement is silent corruption that runtime poisoning can't catch.

## 9. Comparison

| | A: uniqueness modes | **B: Rust-lite** | C: dynamic |
|---|---|---|---|
| No double free / use after free | static | **static** | runtime, per resource |
| Drops on all exits | manual | **automatic** | manual |
| GC code annotations | ~0, but crossing kinds on abstract types | **0** | 0 |
| Resource type cost | instance + `@ unique` API | **one `Drop` instance + its export** | ~10-line runtime protocol |
| Resource user cost | `free` + handlers | **0** | `free` + handlers |
| Checkpoint isolation | depends on inferred outer modes | **explicit `Snapshot`, by body access** | hand-chosen `Copy` |
| Sink's 3 runner bugs | 2 caught | **all 3 unrepresentable** | detected at runtime at best |
| `Shared` (65 lines in sink) | removed | **removed** | stays |
| Coherence breakage | 95 instance sites | **none in practice** (only `Drop` is coherent, and today's local/orphan `Free`s are no-ops that are deleted; `Clone` stays scoped) | none |
| Compiler work | largest | **large** (move checker, drop elaboration) | small |
| Removes machinery | `owned` → `unique` (renamed) | **ownership axis, Free, Shared, Owned, Ptr.Shallow, assume_owned** | ownership axis |

**Why B wins.**

- Its cost is pay-as-you-go: only code that declares or handles a resource
  sees anything.
- It removes more machinery than it adds.
- It is the only design where using a resource needs no ceremony at the use
  site.
- It separates the two jobs that today's `Copy` conflates.

**Why `Drop` is an implicit rather than a type clause or attribute.** An
earlier draft declared destructors with a `drop` clause on the type and
marked abstract types `type t : move`, with type variables opting in via
`('a : move)`. Making `Drop` a coherent implicit is cleaner:

- *One mechanism.* Declaring, exporting, resolving and synthesising a
  destructor reuse the existing implicit machinery (companions, implicit
  functors, `Implicit_synth`, seal matching), and today's `Free` instances
  carry over almost unchanged.
- *The dictionaries are needed anyway.* Generic drop elaboration must call
  *some* destructor for a `'a` value; with a kind, the compiler would have to
  pass a hidden destructor alongside `('a : move)`. A `{D : Drop}` parameter
  is that dictionary, made explicit, and monomorphisation erases it.
- *A single source of truth.* Movability is computed from the canonical
  instance, so there is no kind annotation that could disagree with the
  instance (or with a `[%%generated]` interface).

---

## 10. Open questions for Evan (with recommendations)

1. **Taking apart a Drop type in its own module.** Rust forbids moving out of
   a `Drop` type's fields even in its own module, which forces
   `mem::replace`/`Option` tricks. *Recommend allowing destructuring by move
   inside the defining module tree*, where the module can maintain its own
   invariants, as `File.close` does in §4.2. Outside it, it is error E12.
2. **Moves out of coroutine captures.** *Recommend allowing them, with drop
   flags* (§3.9).
3. **Lexical loans vs NLL.** *Recommend lexical now.* Log the rejections in
   tests, and relax to liveness only if real code hits them.
4. **Extent of the orphan rule.** "The module (tree) defining the type": the
   defining module and its submodules, or also sibling files of the same
   library? *Recommend the defining module and its submodules only*, so the
   instance is always found by companion lookup.
5. **`{D : Drop}` ceremony in generic code.** Every function or instance that
   accepts move-only types names its `Drop` (§3.7), and cloning ones need
   both `Clone` and `Drop`. *Recommend keeping it explicit* (no silent
   implicit inference) and measuring it on `Vec`, `Slot` and sink's case-2
   runner before considering sugar.
6. **Copy handles over move-only contents.** `Slot.t['a]` is copy but admits
   move-only `'a`, which no user-written signature can express. *Recommend
   keeping that a prelude-only privilege*: implementing it soundly needs
   unsafe code and runtime checks.
7. **Sink resources in nodes** (case 2 of §4.7). *Recommend shipping it*,
   with `I.node` copy-only and `I.node_owning` for move frames.
8. **`Snapshot` default for read-only captures.** *Recommend sharing them*
   (fresh-run equivalence). The alternative, requiring an instance for every
   non-immutable capture, brings back today's annotation burden.
9. **GC finalisers for undrained `Slot`s.** *Recommend not having them*: they
   would run drops at unpredictable times. Use debug-build leak reports
   instead.
10. **Raising drops.** *Recommend a fatal abort.* A static "no raise" check
   would need an effect system.
