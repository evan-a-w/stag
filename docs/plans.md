# Plans

Design notes for features not started yet. Sections 1 to 4 should land in
order (places and offsets, existentials, `Unsafe.transmute`, then
coroutines), each building on the ones before it. Sections 5 (testing and
benchmarking compiled code) and 6 (running generated code at run time) are
independent of them. Section 5 is worth doing first, since every later
feature can then be tested compiled. Names marked *(tentative)* are open.

## 1. Places and offsets

### Background

Mutation today goes only through stores whose destination is a place:
`x <- v` for a `let mut`, `p.* <- v` and `p.*.f.g <- v` through a pointer, and
`a.[i] <- v` into an array. `&x` is described in
[semantics.md](semantics.md#pointers) but not implemented. Nothing gives a
pointer to a field.

### Interior pointers: `&place`

`&e`, where `e` is a place, is a `ptr` to that place:

```ocaml
type t = { a : int; b : int }
let p : ptr[t] = Ptr.make { a = 1; b = 2 }
let q : ptr[int] = &p.*.b           (* interior pointer *)
q.* <- 3                            (* p.* is now { a = 1; b = 3 } *)

let mut x = { a = 0; b = 0 } in
let r = &x.b                        (* x on the data stack, r local *)
```

- **Places that can be addressed:** a `let mut` variable (`&x`, `&x.f`), a
  pointee (`&p.*`, which is `p`), fields through either one (`&p.*.a.b`),
  and array elements (`&a.[i]`, see below). Layouts are monomorphised, so
  every path has a static place (`Layout.place`).
- **Contiguity:** a value is split into a scalar part and a pointer part,
  each contiguous, from two bases (`lib/runtime/src/layout.mli`). A `ptr[t]`
  is a single address with the pointer part right after the scalars, so
  only a part that is pointer-free or scalar-free can be addressed. This is
  `Layout.addressable`, which already exists. `&` of a mixed part is an
  error. A fat (two-base) pointer could lift this restriction later.
- **Constructor payloads:** `Layout.addressable` allows fields inside a
  union case. Writing a valid value of a part never changes the
  discriminant, and scalars and pointers never share memory. But reading
  through a pointer into a case that is no longer current can give a scalar
  that is invalid for its type (a `bool` overlapping another case's `int`).
  If that scalar is a nested tag, that is UB. **Open:** forbid `&` through
  constructors, or make reads through such pointers tolerate this.
- **Array elements** may move or be removed while a pointer to them is live
  (`push` reallocates, `pop` and `clear` shrink). This is documented, not
  prevented, with Go's semantics for slices after `append`:
  - The GC finds objects by interior address, so an old buffer stays alive
    while something points into it. A pointer into it after a `push` that
    reallocated reads and writes a stale copy, unseen by the array.
  - A pointer to a popped or cleared slot sees whatever is stored there
    later.
  - Both are surprising but memory safe, as long as every bit pattern the
    slot can hold is a valid element. That holds for pointer-free elements.
    `pop` and `clear` zero the pointer words of removed elements (so the
    GC can free what they held), and a zeroed `ptr`/`box` is a null that
    the type says can't exist. So `&a.[i]` is only allowed for pointer-free
    elements, unless pop and clear stop zeroing, which keeps the old values
    alive until overwritten.
  - The element's locality is the array's, so a pointer into a
    stack-allocated buffer can't outlive its region, even after a `push`
    moved the buffer to the heap.
- **Box paths:** `&b.*.f` on a `b : box[t]` is a `box`, not a `ptr`. Boxes are
  never stored to.
- **GC:** the collector finds an object by any address inside it (arena, then
  span, then object start; see [semantics.md](semantics.md#gc)). An interior
  pointer therefore keeps its object alive with no extra machinery, and
  pointers into the data stack or static data are ignored as now.
- **Modes:**
  - Locality and provenance come from the base. `&x` and anything derived from
    it is `local`, and `&p.*.f` takes `p`'s modes.
  - The cell's modality composes along the path, as reads through `p.*.f`
    already do. `ptr[a @@ m]`'s `m` is the cell's modality composed with the
    field's.
- **Writable vs. read-only:** [modes.md](modes.md) already says `&x` needs a
  writable/read-only distinction on pointers. That decision belongs here, as
  the first step.

### First-class field paths: `offset`

Following OxCaml's block indices, a path into a record is a value with no
base:

```ocaml
offset['s, 'a]                      (* a path from an 's to an 'a inside it *)

(.b)          : offset[t, int]
(.a.b)        : offset[{`a : t; ..'r}, int]   (* deep paths *)

Offset.compose : offset['s, 'a] -> offset['a, 'b] -> offset['s, 'b]
Ptr.at         : ptr['s] -> offset['s, 'a] -> ptr['a]    (* &p.*.@o *)
Box.at         : box['s] -> offset['s, 'a] -> box['a]
```

- An `offset` is a byte offset once monomorphised: one word, `static`, `const`
  and free to copy. Record fields only, with the same contiguity rule as
  `&`. Array element offsets depend on the capacity, so they aren't static.
- **Place syntax:** `p.*.@o` *(tentative)* is the field path of `o` inside a
  place. So `p.*.@o <- v`, `&p.*.@o`, and reads `p.*.@o` all work, and
  `&p.*.b` is `Ptr.at p (.b)`.
- Stag's GC can find an object from an interior address, so an interior
  pointer is just a `ptr`. OxCaml needs a separate base-plus-index type for
  this; stag doesn't.
- **Open:** whether to add a literal for deepening
  (OxCaml's `(.idx_mut(i).c)`) or rely on `Offset.compose`.

### Place parameters: `mut` *(tentative)*

A function can take an argument as a place: it reads and writes the caller's
storage, without the caller taking an address.

```ocaml
let incr (mut n : int) = n <- Int.add n 1      (* incr : mut int -> unit *)

let mut c = 0 in
incr (mut c);              (* c stays a stack slot or register *)
incr (mut p.*.b);          (* a field through a pointer *)
```

- **Semantics:** copy-in/copy-out. The callee sees its own variable, and the
  caller's place holds the final value when the call returns. It is
  implemented by reference. The address never escapes, so it needs no mode,
  and a `let mut` passed this way is not moved to the data stack.
- **What can be passed:** any assignable place, including array elements
  (`incr (mut a.[i])`): the address is only held for the call, and the array
  can't be resized during it because of the exclusivity rule below. The
  arrow type records the parameter: `mut a -> b`.
- **Exclusivity:** as in Swift, two overlapping accesses to a place are an
  error while it is passed `mut` (e.g. `f (mut x) (mut x)`, or the callee
  reaching the same storage through another alias). Do this statically where
  the places are syntactic, and dynamically or not at all through pointers.
  **Open:** which.
- **Open:** whether the call site must write `mut` (explicit, as Rust's
  `&mut`), or whether a place argument at a `mut` parameter is implicit. The
  plan assumes explicit.
- Tail calls: a call with a `mut` argument whose place is local to the caller
  is not a tail call, as the place has to outlive it.

### Steps

1. Writable/read-only pointers. Implement `&x` for `let mut`s.
2. `&place` through fields and pointer-free array elements. GC and LLVM
   support for interior pointers, which comes for free with Boehm and has to
   be kept in the precise collector.
   - Core IR's `Store` currently finds the pointer part from the block
     header at `-8`, which an interior pointer doesn't have. Addressable
     parts are scalar-free or pointer-free, so the content layout alone
     gives the base.
   - Check that the runtime GC (`c_runtime/stag_gc.c`,
     `stag_runtime/gc.stag`) maps interior addresses to objects, as
     semantics.md describes.
3. `offset`, `(.f)` literals, `Offset.compose`, `Ptr.at`, `Box.at`, the `.@`
   path segment.
4. `mut` parameters and arrow types, plus the exclusivity check.

Each step: treewalk, Core IR, LLVM, and differential tests.

## 2. Existential types behind a pointer

```ocaml
box[exists 'k. t['k]]     ptr[exists 'k. t['k]]
```

- **Packing:** coercing a `box[t[τ]]` to `box[exists 'k. t['k]]` forgets `τ`.
  **Unpacking:** a `match`/`let` scope binds `'k` as a fresh abstract type,
  which can't escape.
- **Why it has to be behind a pointer:** a value whose type is unknown has an
  unknown size, so it can only be held by reference.
- **Monomorphisation is the main problem.** Everything is monomorphised, so
  code using the unpacked `'k` can't be specialised to it. The operations
  available on an unpacked value must be fixed when it is packed, where `τ` is
  known, and carried with it as a vtable (as Rust's `dyn Trait`).
  - At first, only existentials whose operations are built in are allowed.
    For a coroutine `'k`, those are `resume`, the size and the copy; see
    section 4.
  - User-declared operation sets (interfaces or traits) come later, as their
    own design.
  - An unpacked value may be passed on as a pointer, and that needs no
    operations.
- **Representation:** a pointer to the value plus a pointer to a static
  vtable (a fat pointer), or the vtable stored inside the box ahead of the
  value. **Open:** which.
- An erased boxed closure (`a -> b`) is an existential the language already
  has. This is the general form of it.

### Alternative: first-class modules (undecided)

Instead of bare existentials, packed modules behind a pointer. A package is
an existential that carries its own operations: `exists 'k. T['k]` is
`(module sig type k val v : T[k] end)`, and the signature is the vtable. That
removes the weak point above, the built-in operation sets.

```ocaml
module type Dyn_co = sig
  type a  type y  type r
  type k : unsized                          (* the frame *)
  val co : (a =[y]=> r)[k]
  val resume : mut (a =[y]=> r)[k] -> a -> step[y, r]
end

let pack (c : (a =[y]=> r)['k]) : box[(module Dyn_co with ...)] =
  Box.make (module struct
    type k = 'k
    let co = c
    let resume = resume                     (* monomorphised here: 'k known *)
  end)

let module C = (val b) in resume (mut C.co) x
```

- **Monomorphisation:** a package's values are compiled where it is packed,
  where the hidden type is known. Code that unpacks it only calls them.
  Coroutine erasure becomes a library `Dyn_co`, with nothing built in.
- **Beyond bare existentials:**
  - Binary operations (`val eq : box[t] -> box[t] -> bool`), which the
    closure encoding can't express either.
  - User-defined operation sets from the start.
  - Checked downcasts: a `Stag.Type.t[t]` in the signature, compared at run
    time.
- **What it needs, beyond this section:**
  - Signatures (module types).
  - `let module` and unpacking, with the abstract type unable to escape its
    scope.
  - `with type` constraints.
  - An `unsized` kind.
  - Signatures and `let module` are planned anyway (interface files,
    `<sig ... end>` quotes; see syntax.md's "Later"), so much of the cost is
    shared with them.
- **Unsized abstract types:** after unpacking, `M.k`'s layout is unknown, so
  it can't be monomorphised. A type of kind `unsized` can:
  - appear behind `box`/`ptr` (`list[box[M.k]]` has a pointer layout);
  - be passed as a `mut` place parameter.

  It can't be copied, read by value, returned, or stored by value outside its
  package.
- **Syntax:** OCaml's `(module M : S)` and `(val e : S)`, unless something
  better comes up.

#### Layout: the hard part

- **Package block:** a package is one heap block holding the module's values.
  - Values whose layout is known at the unpack site (functions, sized types)
    are at fixed offsets, the same for every package of the signature.
  - Values of unsized types go after them. When there is more than one,
    their offsets depend on the hidden sizes. So the pack site writes hidden
    offset words (for each unsized value, its scalar offset and pointer
    index) into the block header. Unpacked code reads them, rather than
    using static offsets.
  - The alternative is to require unsized values to be behind their own
    pointers in signatures (`val co : box[...]`). That is simpler, but costs
    an extra allocation per value.
- **Split layout:** values have a scalar part and a pointer part
  (`lib/runtime/src/layout.mli`).
  - In a heap block, the block's pointer part follows all its scalars. So an
    unsized value inside the package has its scalars at one offset and its
    pointers at another.
  - A coroutine frame mixes both, so it isn't `Layout.addressable`, and
    `&C.co` can't be a first-class `ptr`.
  - A `mut` place parameter is second-class, so it can pass both bases
    internally. `layout.mli` already allows the two to be apart. So place
    parameters (section 1) are a prerequisite, and they are the only way
    into a mixed unsized value.
  - First-class pointers to mixed unsized values would need fat
    (two-base) pointers.
- **GC:** the block's pointer bitmap depends on the hidden types. The pack
  site knows it, so it writes the header as for any allocation. The GC
  doesn't need to know about packages.
- **Copying a package** (`box` is immutable, but a `ptr` package may be
  copied into another) needs the size and bitmap. These come from the header,
  or from a `copy` value in the signature.
- **Generic code over unsized types:** code polymorphic in an `unsized`
  type variable can only move it around by address. It is monomorphised once
  for all unsized types (they are all a base pair), so it can't call
  anything that needs the layout.

Doesn't replace: section 1 (a prerequisite), section 3 (reinterpreting a
layout is separate), the coroutine `'k` and lambda sets (static identity,
unboxed), or section 6 (but the two fit: running a struct quote could give a
`box[(module S)]`).

## 3. `Unsafe.transmute`

```ocaml
Unsafe.transmute : 'a -> 'b
```

- **Reinterprets a value's bits** as another type of the same layout.
- **Checked after monomorphisation,** per instance. Layouts are only known
  then, so a mismatch is a compile error reported at the call site, as late as
  a monomorphisation error.
- **"Same layout" means** the same size, the same alignment *and* the same
  pointer bitmap. The precise GC scans by bitmap, so swapping a pointer and an
  `int` of the same size is still an error.
- **Modes are not changed;** the result has the argument's modes. Use
  `Unsafe.assume_global` and its kin for modes.
- **The interpreter** checks the same layout relation at run time on the
  monomorphised instance, so differential tests agree.
- Pairs with section 2: unpacking can't recover `τ`, but code that knows it
  (say, through a tag) can `transmute` the pointer back.

## 4. Coroutines

### Type

```ocaml
(a =[y]=> r)['k]
  a  : what each resume passes in
  y  : what a yield hands out
  r  : what the body returns at the end
  'k : which coroutine, i.e. its frame layout

type step['y, 'r] = Yield of 'y | Return of 'r
resume : mut (a =[y]=> r)['k] -> a -> step[y, r]
```

- **Unboxed:** the value is the frame itself, by value. `'k` is part of the
  type because frames differ per literal. It is an ordinary type argument, so
  a record holding a coroutine is parametric in it
  (`type t['k] = { gen : (unit =[int]=> unit)['k] }`).
- **Identity:** each literal gets a fresh `'k`.
  - **Initially:** unifying two different `'k`s is an error, as with Rust's
    closure types. Pack into an existential (section 2) to mix them.
  - **Later:** unify into a lambda set (a tagged union of the frames), as in
    Roc.
  - **Open:** whether the initial restriction is acceptable.
- **Polymorphism:** a function over `(a =[y]=> r)['k]` generalises `'k` and is
  monomorphised per instance (Rust's `F: FnMut`).
- **Resuming:** `resume` takes its coroutine as a `mut` place parameter
  (section 1). That works for `let mut`s, fields through pointers and array
  elements, with no `ptr` needed.

### Literals and `yield`

```ocaml
fun x => body           (* a coroutine; body : r *)
yield e                 (* e : y; evaluates to the next resume's a *)
```

- The first `resume`'s argument binds `x`. Later arguments are what `yield`
  returns.
- `yield` belongs to the nearest enclosing `=>`. Inside a nested `->` it is an
  error.
- Coroutines are stackless, so only their own body can yield. A helper that
  wants to yield is a coroutine itself, and the caller forwards its values
  (`yield_from` *(tentative)*, a loop over `resume`).

### Done for good

- **`Return r` ends the coroutine.** Resuming it again is a runtime error
  (as Rust's panic or Python's `StopIteration`).
- **Restarting is explicit and free:** coroutines are values, so copy the
  fresh one again.
  ```ocaml
  let fresh = counter () in
  let mut g = fresh in
  ...; g <- fresh
  ```
- **Why not reset on return:**
  - A finished generator would silently start over.
  - A completed future would run again, side effects included.
  - Yield and return would have to share one type.

### Closures as coroutines that never return

`type never = |` is added to the prelude. A coroutine that never returns,
`(a =[b]=> never)['k]`, is a stateful closure (an `FnMut`):

- `step[b, never]` has an uninhabited constructor. Lowering drops such
  constructors, so its layout is `b`'s and `resume` gives `b` directly.
- **Sugar** *(tentative)*:
  ```ocaml
  fun x =>> e
  (* is *)
  fun x => (let mut x = x in loop (x <- yield e))
  ```
  where `e` may yield too. Shorthand type: `a => b` for `a =[b]=> never`.
- `->` stays the stateless, reentrant, boxed function type. C callbacks,
  staging and recursion use it.

### Semantics

- **Copying:** copying a coroutine copies its state (forking it). Captured
  `let mut` cells are shared between copies.
- **No `local` values across a yield:**
  - Each resume is a region, and a `yield` ends it.
  - A value `local` to the body cannot be live across a `yield`, so frames
    never point into themselves and no `Pin` is needed.
  - The data stack is popped at each suspension anyway.
  - `&x` of a frame variable is therefore `local`, and can't be live across a
    `yield` either.
- **Reentrancy:** the frame's state has a `Running` value. Resuming a running
  coroutine (through an alias, while its own body runs) is a runtime error.
  With `mut` exclusivity, most cases are caught statically.
- **Recursion:** a frame containing its own type has infinite size. It is an
  error unless it goes through a `box`/`ptr`, as for recursive types.
  - Frame layouts are only known after lowering (liveness at each `yield`), so
    this check runs there, not at declaration time.
- **Tail calls:** a call in tail position of a coroutine body is not a tail
  call, as its result is wrapped in `Return` and the state set to done.
- **Erasure:** `box[exists 'k. (a =[y]=> r)['k]]`, whose vtable is `resume`,
  the size and the copy (section 2). Without existentials,
  `let mut c = co in fun x -> resume (mut c) x` erases into a boxed `->`
  closure.
- **Staging:** what a frame captures follows the closure rules on the stage
  axis. Quoting a coroutine literal is like quoting a `fun`.

### Implementation

- **Typechecker:** the `=>` type, fresh `'k` per literal, `yield` typing,
  `never`, and the `=>>` sugar.
- **Treewalk:** suspension via OCaml 5 effects. The toolchain is
  `5.4.0+ox`, so a resume runs the body under a handler and `yield` performs
  an effect.
- **Core IR:**
  - A state machine transform before closure conversion, done by stag itself
    as Rust does, not with LLVM's `llvm.coro.*`. LLVM's coroutine frames are
    sized late and heap-allocated by default, which doesn't fit by-value
    frames.
  - The frame is an enum of the variables live at each `yield`, overlapping
    storage between states, plus `Start`, `Done` and `Running`.
  - `resume` is a `switch` on the state.
- **LLVM:** frames are ordinary by-value structs. Monomorphisation gives each
  `'k` its own layout and `resume`.
- **Tests:** generators, futures (an `await` as a yield loop), `=>>`
  closures, copying, resume after `Return`, reentrancy, `local` across a
  `yield` rejected, recursive frames rejected, and differential tests between
  the treewalk, Core IR and LLVM.

## 5. Testing and benchmarking compiled code

### Background

`stag test`, `stag bench` and their `stag-build` equivalents all run
Runtime_eval, the interpreter over the real runtime's memory. Compiled code is
only exercised by `stag compile` and the OCaml-side differential tests
(`lib/llvm/test/test_native_differential.ml`). Users can't run their own
expect tests or benchmarks compiled.

### Expect tests

`stag test -compiled` and `stag-build test -compiled` *(tentative flag)*
compile the program with a generated test runner as `main`. The host (the
`stag` process) runs the binary and builds `.corrected` files from its output
with the existing `Test_and_correct` code, so the output and the correction
logic are shared with the interpreter.

- **Expect points:**
  - Each `[%expect]` lowers to a runtime call that flushes stdout and writes
    a marker naming the point.
  - Each test starts and ends with a marker too, so the host splits stdout
    into per-point chunks.
  - The markers go to a separate file descriptor passed to the runner, so
    the program's own output can't forge them.
- **Uncaught exceptions** end the test: the runner reports them as the
  interpreter does, then goes on to the next test.
- **Crashes:** a crash (segfault, abort, a runtime error that kills the
  process) or a timeout kills the runner. The host reports it against the
  test that was running, then restarts the runner from the next test. The
  runner takes the index of the test to start from.
- **Limits:** `-fuel` and `-max-depth` don't apply to compiled code. Only
  `-time-limit` does, enforced by the host killing the runner.
- **Options:** `-runtime c|stag` and `-O` as `stag compile`. Binaries are
  cached in `_stag/` by the digest of the program and options.
- **`-differential`** runs the tests both interpreted and compiled, and
  reports where their outputs differ. This turns every user test suite into
  a differential test of the backend.

### Benchmarks

`stag bench -compiled` and `stag-build bench -compiled`.

- **Protocol:** the binary is a bench server, with a small command protocol
  on stdin and stdout. Given a bench (and its argument index) and an
  iteration count, it runs that many iterations and replies with the elapsed
  time and the runtime's allocation counters. The host keeps the warm-up,
  sampling, statistics, baselines and report as they are, and only swaps how
  a batch of iterations is timed. One process serves all samples, so process
  start-up isn't measured.
- **The clock:** `CLOCK_MONOTONIC` read in the binary, around the batch.
- **Keeping work from being optimised away:** the result of each iteration
  goes through a `Sys.opaque_identity` *(tentative)* prim, which the
  optimiser can't see through (an empty inline `asm` taking the value).
  Interpreted benches don't need it.
- **Parameterised benches** (`let%bench "n" x in [...]`): the arguments are
  evaluated once in the binary at start-up, as the interpreter does.
- **Allocation counters** come from the stag runtime (bytes on the heap,
  data stack high-water mark, collections), not OCaml's GC. They aren't
  comparable with interpreted runs. Baselines record which mode made them,
  and comparing across modes is an error.

### Steps

1. The expect-point and test markers, as a runtime function, Core IR
   lowering of `Expect`, and a generated runner `main`.
2. The host side: run, split output, correct, restart after crashes, cache
   binaries. Do both `stag` and `stag-build`.
3. `-differential`.
4. `Sys.opaque_identity`, the bench server, and allocation counters in both
   runtimes.
5. Tests: cram tests of passing, failing (with corrections), crashing and
   timing-out tests compiled, and of `stag bench -compiled -fake-clock`
   output. The fake clock has to be passed to the binary.

## 6. Running generated code at run time

### Background

Quotes are compiled: a compiled program builds code values (`Quote_build`,
`c_runtime/stag_quote.c`) and can `Stag.Code.erase` them. But no level can
*run* code. Code is only ever spliced, and splices outside quotes only run at
compile time. Run-time code generation needs:

- an operation to run code;
- something in the compiled binary that can execute it.

### `Stag.Code.run`

```ocaml
Stag.Code.run : <'a>{} -> 'a       (* closed code only: an empty context *)
```

- **Closed code only:** its free variables are all bound inside it. Toplevels
  of the program are referenced by refs, as `erase` already gives them.
- **Modes:** a run value is `nonportable` and as global as anything it
  makes. The result needs no lifting.
- **Compile time:** `run` in a toplevel splice runs the code at compile
  time. It's equivalent to splicing it into a `let`, but useful for
  generators.
- **Interpreters:** in Treewalk and Runtime_eval, `run` checks and
  evaluates the code in the program's environment. This is little more than
  a splice.

### Executing it in a compiled binary

Two engines, behind the same `run`, so a program can use either or both
(interpret first, compile hot code later).

**A. Embedded interpreter.** Link Runtime_eval (OCaml) into the binary.

- **Shared memory:** Runtime_eval already evaluates over the real C
  runtime's memory (`lib/runtime` links `c_runtime/stag_rt`: the same arenas,
  data stack, shadow stack and GC). So interpreted and compiled code can share
  values by pointer, with no marshalling.
- **Linking:** the OCaml runtime and the stag libraries go into the binary,
  started from the C `main`, or lazily on the first `run`. This needs the C
  runtime: `--runtime=stag` has its own state, which Runtime_eval doesn't
  know, unless Runtime_eval is taught to work over it.
- **The program's definitions:** run code refers to toplevels by ref. The
  binary embeds the program's checked, monomorphisable IR (serialised), so
  the interpreter can resolve refs and instantiate polymorphic toplevels at
  new types.
- **Toplevel identity:** a ref to a toplevel *value* must resolve to the
  host binary's own instance, not a re-evaluation. This matters for mutable
  globals and for computed constants with allocation identity. So the binary
  exports a table from refs to the addresses of its toplevels' storage, and
  the interpreter reads and writes there.
- **Calls between interpreted and compiled code:**
  - Interpreted code calling a compiled function at an instance the binary
    has goes through its C-ABI entry point, generalising how Runtime_eval
    calls C (`c_call.ml`, ctypes).
  - At an instance the binary lacks, the interpreter runs its own copy.
  - Compiled code calling an interpreted closure needs a trampoline closure
    whose code pointer enters the interpreter. Closures from `run` are
    exactly these.
- **GC roots:** the interpreter's roots (`root_table.ml`) and the compiled
  code's shadow stack are both visible to the one collector.
- **Cost:** binary size (the OCaml runtime and the compiler libraries) and
  start-up. It is opt-in per program, e.g. a `(runtime_codegen)` stanza
  field, or automatic when `Stag.Code.run` is reachable.

**B. Embedded compiler (JIT).** Compile the code to machine code in the
process and call it.

- **The pipeline** is the existing one from Typed onwards: monomorphise,
  closure conversion, Core IR, LLVM IR. It runs in the process, so it needs
  A's embedded program IR and the toplevel table.
- **Generating machine code:**
  - *Simple:* write `.ll`, run `clang -shared`, `dlopen` it. This needs clang
    at run time and costs about 100 ms per compilation. A good first step,
    and enough for code generated once at start-up.
  - *Proper:* LLVM's ORC JIT through its C API, in process.
- **Symbols:** generated code calls the host's toplevels and runtime
  functions. The binary exports them (`-rdynamic`, or the table above),
  and the JIT module links against them. Instances the host lacks are
  compiled into the JIT module.
- **Captures:** values a run quote captures (`Quote_capture`) become
  arguments of the generated entry point, not static data.
- **Lifetime:** JIT'd code is never freed at first. Freeing it later needs
  the GC to know when no closure points at it.

### Steps

1. `Stag.Code.run` in the typechecker, Treewalk and Runtime_eval.
   Expect tests of run code, generated code calling toplevels, and run at
   compile time.
2. The serialised program IR and the toplevel table in compiled binaries.
3. A: linking Runtime_eval into the binary, shared memory and roots, calls
   in both directions. Differential tests: the same run-using program
   interpreted and compiled.
4. B via clang and `dlopen`, then ORC.

## Open questions

- `&` through constructor payloads (see section 1).
- `&a.[i]` of elements with pointers: disallow, or stop zeroing on
  `pop`/`clear`.
- Syntax: `.@` path segments, explicit `mut` at call sites, `=>>`,
  `yield_from`, and the `a => b` shorthand.
- Exclusivity of `mut` places: static only, or dynamic checks through
  pointers.
- Section 2: bare existentials or first-class modules. For bare
  existentials, the representation: fat pointer or vtable in the box. For
  modules, the package layout: hidden offset words, or unsized values behind
  their own pointers.
- Coroutine identity: an error on mismatched `'k` at first, or lambda sets
  from the start.
- Compiled tests: the marker channel (a separate fd, or framed stdout), and
  whether crashes restart the runner or run each test in its own process.
- Run-time codegen: which engine first (embedded interpreter or clang and
  `dlopen`), and how a program opts in.
