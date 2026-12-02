# Plans

Design notes for features not started yet. Sections 1 to 3 should land in
order (places and offsets, modules, then coroutines), each building on
the ones before it, with the Go-style mixed layout (under future options)
queued between modules step 3 and step 4: step 4's unsized values and
hidden offset words, and coroutines' frames and `resume`, would otherwise
be built on the two-base model and then redone. Section 4 (running
generated code at run time) is independent of them. Names marked *(tentative)* are open.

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

## 2. Modules: signatures, interfaces, functors and first-class modules

Today a module is a namespace (`module M = struct ... end`, `include`,
declaration splices). This section adds signatures and sealing, `.stagi`
interface files, functors, and first-class modules. First-class modules
replace a separate existential type: a package is an existential that
carries its own operations, so coroutine erasure becomes a library and users
can declare their own operation sets.

Steps 1 and 2 are independent of section 1. Steps 3 and 4 need it.

### Signatures and sealing

```ocaml
module type ORD = sig
  type t
  val compare : t -> t -> int
  val mut count : int                 (* a mutable global, writable outside *)
  val k : int @@ const                (* modalities on items *)
  exception Bad of string
  module Inner : sig ... end
  module type S = sig ... end
  include OTHER
end

module M : ORD = struct ... end
module N : ORD with type t = int = struct ... end
```

- **Sealing is for the typechecker only.** Outside, `M.t` is abstract, but
  monomorphisation and codegen see the real type, so sealing costs nothing at
  run time.
- **Matching** follows OCaml: types with constructors or fields must match
  exactly, values match by instantiation, and mode signatures must be at
  least as permissive. The printed `with` constraints of mode signatures are
  exact (see [modes.md](modes.md)), so a printed type is a valid signature
  item.
- **Mutable globals:** `val mut x : t` exports `x` writable. A `let mut`
  exported by a plain `val` is read-only outside.
- **`with type t = ...`** and `with module M = ...` constraints, and
  strengthening of module aliases, as in OCaml.
- Declarations stay order independent inside a `struct`. A signature only
  restricts what is visible from outside.

### Interface files: `.stagi`

- `foo.stagi` is the signature of `foo.stag`, in `sig ... end` item syntax.
  A file without one exports everything, as now.
- **Libraries:** a stag-build library may have an interface for its root
  module (`lib.stagi`), to hide internal files. It's optional, but idiomatic
  libraries are expected to have one.
- **Checking:** dependents are checked against the interface only, so
  changing an implementation without changing its interface doesn't recheck
  them. Codegen stays whole program.
- **`stag print-interface foo.stag`** prints the inferred signature, as
  `ocaml -i`, as a starting point for a `.stagi`.
- **Generated items:** modules made by declaration splices shouldn't need a
  hand-written interface. A `[%%generated]` block in a `.stagi` holds the
  inferred signature of what isn't declared elsewhere in the interface (or
  `[%%generated M]` of a named item). When it is out of date, `stag check`
  and `stag-build` report a diff and write `foo.stagi.corrected`, and
  `promote` accepts it, as for `[%expect]`.

  ```ocaml
  (* foo.stagi *)
  val handwritten : int -> int

  [%%generated
    val to_sexp : t -> Sexp.t
    val of_sexp : Sexp.t -> t
  ]
  ```
- **Later:** declaration splices in signatures (`include .~e` in a `.stagi`
  or `sig`), and typed `<sig ... end>` quotes. `[%%generated]` blocks can then
  be replaced by splices where that is cleaner.

### Functors

```ocaml
module Make (O : ORD) : SET with type elt = O.t = struct ... end
module S = Make (Int)
```

- **Applicative**, as OCaml: `Make(Int).t` is the same type wherever it is
  written.
- Programs are monomorphised, so a functor application is expanded at
  compile time, like a polymorphic function's instance. Functors cost nothing
  at run time.
- Functor types in signatures (`module Make (O : ORD) : SET`), and anonymous
  functors (`functor (O : ORD) -> ...`).

### First-class modules

```ocaml
module type SHOW = sig
  type t
  val x : t
  val show : t -> string
end

let p : (module SHOW) = (module struct type t = int let x = 3 let show = Int.to_string end)
let q : (module SHOW with type t = int) = (module Int_show)
let module S = (val p) in S.show S.x
```

- **Syntax:** OCaml's `(module M : S)`, `(val e : S)` and `let module`.
- **Representation:** a package is a pointer to a heap block (as a closure),
  so `(module S)` is one word. It has the usual modes. A `local` package can be
  stack-allocated (`stack_ (module M)`), as closures.
- **Monomorphisation:** a package's values are compiled where it is packed,
  where the hidden types are known. That is the vtable. Code that unpacks it
  only loads and calls.
- **Monomorphic values only:** the unpack site can't create instances the
  pack site didn't, so every value in a package signature must be monomorphic
  apart from the signature's own abstract types. A signature that isn't is
  rejected when packing.
- **Mode polymorphism:** a mode-polymorphic value is compiled once, at the
  most general modes its signature allows. A signature where there is no such
  instance is rejected when packing.
- **Scope:** `let module S = (val e) in body` binds `S.t` as a fresh abstract
  type that can't escape `body`.
- **Beyond bare existentials:** binary operations
  (`val eq : t -> t -> bool`) and checked downcasts (a `Stag.Type.t[t]` in the
  signature, compared at run time).

### Unsized types

- After unpacking, the layout of `S.t` is unknown, so code using it can't be
  monomorphised to it. Abstract types of a package's signature are
  therefore `unsized` once unpacked. `type t : unsized` can also be written
  in signatures.
- A value of an unsized type can:
  - be held behind `box`, `ptr` or in a package (`list[box[S.t]]` has a
    pointer layout);
  - be passed as a `mut` place parameter (section 1).

  It can't be copied, read by value, returned, or stored by value outside its
  package.
- **Generic code over unsized types:** code polymorphic in an `unsized` type
  variable can only move values by address. It is monomorphised once for all
  unsized types (they are all a base pair), so it can't call anything that
  needs the layout.
- **Later:** layout kinds (`type t : immediate`, `type t : boxed`), so an
  unpacked type with a known layout can be used by value.

### Package layout

- **One block:** values whose layout is known at the unpack site (functions,
  sized types) are at fixed offsets, the same for every package of the
  signature. Values of unsized types go after them, inline.
- **Hidden offset words:** the offsets of unsized values depend on the hidden
  sizes, so the pack site writes, for each unsized value, its scalar offset
  and pointer index into the block header. Unpacked code reads them instead
  of using static offsets.
- **Split layout:** values have a scalar part and a pointer part
  (`lib/runtime/src/layout.mli`), and in a heap block the pointer part follows
  all the scalars. So an unsized value in a package has its scalars at one
  offset and its pointers at another.
  - A value mixing both (a coroutine frame) isn't `Layout.addressable`, so
    `&S.co` can't be a first-class `ptr`.
  - A `mut` place parameter is second-class and can pass both bases
    internally. So place parameters are the way into a mixed unsized value:
    `resume (mut S.co) x`.
  - First-class pointers to mixed unsized values would need fat (two-base)
    pointers.
- **GC:** the block's pointer bitmap depends on the hidden types. The pack
  site knows it, so it writes the header as for any allocation. The GC
  doesn't need to know about packages.
- **Copying** a package's unsized value needs its size and bitmap, which
  come from the header.

### Coroutine erasure

Once coroutines (section 3) exist, erasure is a library signature:

```ocaml
module type DYN_CO = sig
  type a  type y  type r
  type k : unsized
  val mut co : (a =[y]=> r)[k]
  val resume : mut (a =[y]=> r)[k] -> a -> step[y, r]
end

let module C = (val b) in resume (mut C.co) x
```

### Steps

1. Signatures, `module type`, sealing, `with type`/`with module`, `val mut`,
   `.stagi` files (files and libraries), `stag print-interface`, and
   `[%%generated]` with promotion. LSP support (hover and go-to-definition
   through interfaces).
2. Functors.
3. First-class modules over sized values: packing, `(val e)`, `let module`,
   the escape check, and the monomorphic-values rule. Treewalk,
   Runtime_eval, Core IR and LLVM, with differential tests.
4. `unsized`, unsized values in packages with hidden offset words, and
   `mut` access to them. Needs section 1's place parameters. After the
   mixed layout, which replaces the hidden offset words (redesign then).
5. `DYN_CO`, after section 3.

Doesn't replace: section 1 (a prerequisite), `Unsafe.transmute`
(reinterpreting a layout is separate), the coroutine `'k` and lambda sets
(static identity, unboxed), or section 4 (but they fit together: running a
struct quote could give a package).

## 3. Coroutines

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
    closure types. Pack into a first-class module (section 2) to mix them.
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
- **Erasure:** a first-class module of signature `DYN_CO` (section 2).
  Without modules,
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

## 4. Running generated code at run time

`Stag.Code.run` works in compiled binaries built with `-runtime-codegen`, by
compiling the code with `clang -shared` and `dlopen` (`lib/jit`). What
remains:

- **ORC:** LLVM's ORC JIT through its C API, in process, instead of writing
  `.ll` and running clang (about 100 ms per new piece of code, and clang at
  run time).
- **Lifetime:** compiled code is never freed. Freeing it needs the GC to know
  when no closure points at it.
- **macOS:** the tests are not gated on Linux, but have not been run on
  macOS yet.
- **Untested in stag-build:** `(runtime_codegen)` together with
  `(compile_time_c_calls)` (the embedded description carries it), and with a
  stdlib-checkout prelude.
- **Captures:** code capturing a polymorphic local (`Generic_fn`,
  `Generic_value`), a persistent value or a cell is rejected at compile time;
  supporting them means re-instantiating them (and their own captures) in the
  session.
- **Per-call overhead:** about 0.55 ms per `run` even when the module is
  reused (3000 runs: 1.75 s). The static-ref map is now built once per
  session; still to do: pass the program and lib only at init rather than
  copying them each call, and key the cache without decoding and
  re-serialising the expression.
- **Docs:** note that a capture/code cycle leaks, that the binary re-runs the
  program's compile-time code (including allowed compile-time C calls) on its
  first `run`, and that `-runtime-codegen` loses internal-linkage
  optimisations.
- **Tests still wanted:** a GC-stress run (allocating heavily, capturing many
  pointers), a module reusing functions/globals first lowered by an earlier
  module, `-runtime stag` on the capture cases, and the digest-mismatch error
  (no deterministic trigger found yet).
- **Engine A, an embedded interpreter** (Runtime_eval linked into the binary),
  to run code once without compiling it, and compile only hot code. Findings:
  - Runtime_eval already evaluates over the C runtime's memory, so values can
    be shared by pointer; `--runtime=stag` has its own state, which it would
    have to learn.
  - A dune `(modes shared_object)` executable over `stag_runtime_eval` builds
    an `.so` (about 50 MB) which a C `main` can `caml_startup`; `(modes
    object)` fails (it wants static `libffi` and `libpthread`).
  - Interpreted code calls compiled functions through their C-ABI entry
    points (generalising `c_call.ml`), and runs its own copy of instances the
    binary lacks. Compiled code calling an interpreted closure needs a
    trampoline per calling-convention class (`Core_ir.Calling_conv`), and
    Runtime_eval must allocate closures in the compiled format, use the
    binary's exception tags (not its own interned ones) and convert or reject
    handles that cross. Exceptions cross by `setjmp`/`longjmp` one way and
    OCaml exceptions the other.
  - `Rt`'s custom handle finalizer must not mix with C quote handles on one
    `stag_rt_t`: the C runtime must dispatch by handle kind first.
  - The embedding, symbol export, toplevel identity (lazy `init_fn`s) and
    captures of engine B carry over.

## 5. Compiler performance

The compiler feels very slow (`stag check`, `stag test`, native builds, and
the test suite, which takes many minutes). Independent of sections 1 to 4.

1. Measure first: a `-timings` flag (or similar) giving the time and
   allocation of each phase (parse, module scope, typecheck, mode solving,
   compile-time evaluation and splices, lowering, Core IR, LLVM, linking),
   and `perf` profiles of `stag check`/`test`/`compile` on the stdlib, the
   `tests/` corpus and a few large generated programs. Record the baseline.
2. Fix the largest hotspots found, with the typechecker and the mode solver
   (`lib/mode`, `Mode_meets`, signature printing) as likely suspects, then
   compile-time evaluation and the backends.
3. Guard each fix with a `Work` cost test (step counts, stable under load,
   as in `test_typecheck_time.ml`) and add a compile-time benchmark, so
   regressions show up.
4. The test suite: finish the parked `split-long-tests` branch (slow tests
   behind `@runtest-long`), and cut per-test overhead (e.g. one compiler
   process or a shared prelude check for many expect tests).

## Future options

### Go-style mixed layout

Lay fields out in declaration order, scalars and pointers interleaved, with a
per-type pointer bitmap (and a `ptrdata`-like bound: where the last pointer
ends) for the GC, instead of a scalar part and a contiguous run of pointer
slots from two bases. Every place then has one address. Queued after modules
step 3 and before modules step 4 and coroutines, which it simplifies: a
coroutine frame is one block, so `resume` can take a plain `ptr`,
coroutines can sit inline in structs with `&` to them, and packages need no
hidden offset words. Section 1's two-base `mut` lands first and is
simplified afterwards.

Changes:

- `Layout`: a place is one byte offset (C-like order and alignment), not
  `{ scalar_offset; ptr_index }`; each layout carries its pointer bitmap and
  `ptrdata`; `Element` has one stride; `transmutable` compares bitmaps rather
  than pointer counts. About 50 call sites, mostly in `runtime_eval`,
  `runtime` and `core_ir`.
- Unions: today scalars and pointers never share memory, even across cases,
  so the GC never needs the current case. Options:
  - (a) keep that rule: overlay cases' pointer words with each other and
    their scalar words with each other, never a pointer with a scalar. The
    bitmap stays fixed per type, and `&` into a case no longer current stays
    safe (the argument behind `addressable` today), at the cost of larger,
    less natural union layouts. Preferred.
  - (b) scan by tag: the GC reads the discriminant to pick the case's
    bitmap. More precise, but niches make it complicated.
  - (c) box any case that would overlap a pointer with a scalar.
- GC and heap (`stag_gc.c`, `stag_heap.c`, the header): the header can no
  longer say "scan the words after the scalars"; it points to a type
  descriptor holding the bitmap (or carries a small inline bitmap, with a
  descriptor as fallback). Every allocation site in every backend passes the
  descriptor; the mark loop walks the bitmap. Pointer-free and pointer-only
  blocks stay fast paths.
- Frames and roots: pointer locals are registered as a contiguous root area
  today. Frames get bitmaps instead: a frame's root area holds locals in the
  same layout as the heap, described by a per-frame descriptor, so `&local`
  and `&local.field` need no conversion and copies between frames and the
  heap are one `memcpy`. (Rejected: keeping frame values split and
  re-laying them out when stored, which is cheaper in the GC but needs a
  conversion at every boundary and makes `&local.field` awkward.)
- Backends, the bulk of the work (wide but mechanical, made safe by the
  differential tests): every load, store, copy and offset computation in
  `runtime_eval` (`lower.ml`, `Addr`, the value representation), `core_ir`
  lowering and LLVM `emit.ml` (one-base GEPs; copies become one `memcpy`
  plus barriers for the pointer words), and the C boundary marshalling in
  `stag_quote.c` and `stag_jit.c`. Treewalk barely changes.
- `repr C` with pointers becomes legal.

What gets simpler: `&` works on any place (`addressable`'s restriction goes);
`mut` parameters become one-pointer references (keep them for convenience
and exclusivity; step 4b's `Mut_ref` simplifies); fat pointers and the hidden
offset words of packages are no longer needed (an unsized value is an address
plus a descriptor); offsets are one word.

Costs: bitmap-driven scanning of mixed blocks and a larger header or a
descriptor lookup; copies of mixed values need a barrier per pointer word,
interleaved rather than over one run; under (a), less compact unions.

Size: comparable to section 1 or larger, as it touches the GC and every
backend's memory access; the typechecker and surface language barely change.

### Fat pointers

- Fat (two-base) pointers to values that mix scalars and pointers, as a
  lighter alternative to the above.

## Open questions

- `&` through constructor payloads (see section 1).
- `&a.[i]` of elements with pointers: disallow, or stop zeroing on
  `pop`/`clear`.
- Syntax: `.@` path segments, explicit `mut` at call sites, `=>>`,
  `yield_from`, and the `a => b` shorthand.
- Exclusivity of `mut` places: static only, or dynamic checks through
  pointers.
- Coroutine identity: an error on mismatched `'k` at first, or lambda sets
  from the start.
