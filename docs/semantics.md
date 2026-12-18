# Semantics

Design notes for the runtime semantics of stag and its compilation to LLVM.
Mostly not implemented yet; modes are being added first (see
[modes.md](modes.md), whose `const < portable < nonportable` axis is the stage
axis here, and its implementation plan).

## Overview

One language at every level: meta level (compile-time splices, generators) and
residual program alike. It has GC'd values, closures and modes, but a program
that uses none of them is essentially C: by-value structs, fixed width
integers, static functions, static data. Features are implemented
incrementally; initially the compiled subset is the C-like one, and the rest
is rejected by the backend (the interpreter supports everything).

## Values and layout

- Records, tuples, nominal and polymorphic variants are by value (C structs and
  tagged unions). Polymorphic records and variants are monomorphised, so their
  layout is static.
- A `repr C` tagged union has a 32-bit tag followed by the aligned C
  union payload. Every member starts at offset zero **within that payload**.
  All overlapping words (including padding) must agree on whether they
  contain a GC pointer, so the collector can use one fixed bitmap. A conflict
  is a layout error; only default layout may move cases apart to avoid it.
- Pointers are of two types: `ptr[t]`, a mutable cell, and `box[t]`, an
  immutable one (`Box.make v`), which share a representation. Where the
  pointee lives (static data, GC heap, data stack) is given by the pointer's
  modes, not its type. `ptr[t @@ external]`, a pointer to a cell that may hold
  `external` values, is a distinct type (see [Modes](#modes)). C's memory
  will be a provenance of its own (`foreign`, see plans.md), not a type.
- No implicit boxing: a recursive type must recurse through `ptr[t]` or
  `box[t]` (see
  [Recursive types](#recursive-types)).
- Mutation: mutable fields and stores through pointers. A store into a GC
  object has a write barrier, unless the stored value is at most `static`.
- Mutable variables (`let mut`, see syntax.md): a local is a stack slot,
  boxed only when a closure captures it; a toplevel is a static global, with
  no compile-time instance.
- Integers: `i8 i16 i32 i64` (and unsigned variants), wrapping arithmetic.
  `int` is `i64`. Division by zero and overflowing shifts are checked runtime
  errors, never UB.
- Strings: literals are `static`, built strings are `gc`.
- `Unsafe.transmute : 'a -> 'b` reinterprets a value's bits as another
  type. The two types must have the same size, the same alignment and the
  same pointer slots, so a pointer and an `int` of the same size don't
  match, as the GC traces by pointer slot. The check is shallow: from
  `box[a]` to `box[b]`, only the pointer is checked, not `a` against
  `b`. Transmuting a value into a type with no values
  (`type void = |`) is rejected, as is an argument or result type left
  unconstrained (as when the result is ignored). Fields are where the
  layout puts them, not in declaration order (`(char * int)` read as
  `(int * char)` swaps them). Reading padding bytes, the inactive case
  of a union, or a value its type never has (`2` as a `bool`) after a
  transmute is undefined. Writing through a `ptr` obtained from a `box`
  or a `string` is undefined, as those may be immutable static
  constants, never traced by the GC. The check is per monomorphised
  instance, so a mismatch is reported at the `Unsafe.transmute`, when
  lowering the instance using it:
  before running in a compiled program, and when Runtime_eval first runs
  that instance, even through a branch never taken. The result keeps only
  the argument's own modes (`Unsafe.assume_global` changes locality). Modes
  inside the types are not checked and are the caller's responsibility:
  transmuting `ptr[int] -> unit` to `ptr[int] @ local -> unit` launders
  locality, as does changing the modes of what a `ptr` holds. Treewalk,
  whose values have no layout, doesn't support it.

### Sizes

`Stag.Layout.size_of` gives the bytes of a value of a type as the backend
running the program represents it, so code deciding by sizes (a budget of
bytes) decides by what that backend actually spends:

- Treewalk, Runtime_eval and native code: the native layout above.
- JavaScript (`Stag_js.Js_size`): each value is a slot of 8 bytes, a JS
  primitive (`int` a BigInt, `bool`, a `char` number, `unit` `undefined`, a
  string) or a reference to what it doesn't hold (`ptr`, `box`, `array`,
  closures, exceptions, packages, meta values). What native code holds inline
  is an object or array the backend allocates for it, held by reference: a
  slot for the reference, and 16 bytes of header plus a slot per property or
  element of what it points to. A tuple is an array of its components, a
  record an object of its fields, a constructor an object of its tag and
  arguments (as large as the variant's largest), a structural variant an
  object of its tag and payload, and a coroutine frame an object of its step,
  state, captures and live values (each an array, the live values as large as
  the largest suspension's; cells, polymorphic locals and implicit arguments'
  values by reference).

JavaScript doesn't monomorphise, so polymorphic code takes the sizes it reads
at run time (`Stag_js.Layout_needs`). A size is computed from what it is made
of (`Js_size.Size`): the sizes of the instances of type variables, of the
entries of row variables, and whether presence variables are present. A
binder, a toplevel or a generalised local `let` (function or value), takes
those of the variables it generalises that its code reads, itself or through
what it refers to, as leading arguments: its dictionary. Every reference to
it, called, partially applied or as a value, passes them at its instance, so
closures, coroutines and higher-order uses see the right ones. A generalised
value taking a dictionary is evaluated once per instance, on first use; one
bound to a wildcard is never evaluated, as it has no effect. A closure made at
compile time and lifted into the program takes its dictionary likewise. A size
is never a guess: a type that depends on no binder's variables (as `'a` in
`Stag.Layout.size_of (type 'a : Stag.Type.t['a])` in a function of type
`unit -> int`) fails to compile, located at the type.

## Recursive types

Nothing is boxed implicitly: a type whose by-value layout would be infinite
is an error, and recursion is written through `box[t]` (or `ptr[t]`, to
mutate it):

```ocaml
type list['a] = Nil | Cons of box['a * list['a]]
```

Checked per declaration SCC, at declaration time: a nominal type is an error
if it reaches itself through by-value occurrences, i.e. constructor arguments
and fields, and type arguments of types that contain that parameter by value
(each declaration records which parameters it contains by value, so
`type t = T of wrap[t]` with `type wrap['a] = W of 'a` is an error, but
`type t = T of wrap[ptr[t]]` is not). Past a seal, a type is as its signature
describes it: an abstract type of the signature contains all its parameters by
value, whatever its definition, so checking against a `.stagi` and checking
the whole program agree; a declaration in a sealed module is also checked as
its signature writes it. Cyclic structural types
(`` [`Nil | `Cons of int * 'a] as 'a ``) are likewise errors unless every
cycle goes through a `ptr`; this is checked where unification closes the
cycle (the occurs check). A function type is not a `ptr`, so it does not
break a structural cycle: `let self x = x x` is rejected, as is the alias
`type f = int -> f` (a nominal declaration may still recurse through a
function type, as a closure is not stored by value). An alias is cyclic
unless its expansion reaches itself through a `ptr` and some other type
constructor: `type al = ptr[al]` is rejected, `type f = int -> ptr[f]` is not.

Where the pointee lives is the pointer's mode, as for any `ptr`: a `const`
list is static data, an allocated one in the heap, a `stack_` one on the data
stack.

The existing tests and examples using recursive variants (`list`, `nat`) are
rewritten with `ptr`.

## Pointers

All explicit. A `ptr[t]` is never null (`option[ptr[t]]` is represented as a
nullable pointer, unobservably).

```ocaml
Ptr.make e          (* allocate: heap, or data stack under stack_ *)
Box.make e          (* allocate an immutable box[t]: no stores; covariant *)
&place              (* address of a place: see below *)
*e   e.*            (* read *)
e.*.x               (* field of the pointee *)
*e <- v   e.* <- v  (* write *)
e.*.x <- v          (* write a field of the pointee *)
```

- A store `e.*.f.g <- v` evaluates the pointer expression `e` first, then
  `v`, and only then reads the cell's contents, replaces the field path `f.g`
  in them, and writes the result back. So stores made while evaluating `v`
  are kept in the fields it doesn't replace: with `q = Ptr.make {x = 0; y = 0}`,
  `q.*.x <- (q.* <- {x = 1; y = 9}; 3)` leaves `{x = 3; y = 9}`.

`&place` is the address of a place, a `ptr` to it, so reads and stores through
it are reads and stores of the place:

```ocaml
&x                  (* a local variable (writable for let mut, read_only for immutable) *)
&x.f.g              (* a field of one *)
&p.*   &p.*.f       (* a pointee (that is p), or a field of it *)
&a.[i]   &a.[i].f   (* an array element, or a field of it *)
&b.*.f              (* through a box[t]: a box, never stored to *)
```

- `&x` is of a local variable `x` bound at the same stage: a `writable` pointer
  for [`let mut`](syntax.md#mutable-variables) (sharing its cell with any
  closure capturing it), and a `read_only` pointer for an immutable local
  (`let`, parameter, pattern binding, or concrete `let module M = struct ... end`
  binding; its value must be `global` modulo crossing, and `&x` cannot be taken
  in `x`'s own recursive definition). It is `local`, so cannot escape the
  variable's region (nor be taken in an `exclave_`, whose region has ended),
  though it may leave a closure or a `region_` inside it. On an unpacked
  package (`let module S = (val p)`), `&S.x` also works on both `val mut` slots
  (at the slot's access mode) and immutable `val` slots (`read_only`, including
  unsized `val`s; the package must be `global` modulo crossing unless the
  underlying slot is `val mut`), inheriting the package's locality and
  provenance. A toplevel or a variable of another stage (`.< &x >.` of an `x`
  outside the quote) has no address.
- Locality, access and provenance come from the base: `&p.*.f` of a
  `read_only` `p` can't be stored through, and of a `local` one is `local`.
  The pointer's cell modality is the base's composed with the fields' along
  the path.
- **Contiguity.** A value's scalars and pointers are stored apart, and a
  pointer is one address, the pointer part right after the scalars. So only
  a part that is pointer-free or scalar-free has an address (any whole value
  does). Layouts are only known once monomorphised, so this is checked when
  the code is compiled (or evaluated), at the `&`: `&p.*.b` with
  `b : {c : int; d : string}` is an error there, as is `&p.*.f` of a
  polymorphic `f` used at such a type. The tree-walking interpreter has no
  layouts and doesn't check it.
- **Elements** have Go's semantics of slices after `append`. The GC finds an
  object by any address inside it, so a buffer stays alive while something
  points into it: after a `push` that reallocates, a pointer to an element
  reads and writes a stale copy, unseen by the array. A pointer to a popped or
  cleared slot reads whatever is stored there later. An index out of bounds
  raises `Invalid_argument`, as `a.[i]` does. Only pointer-free elements can
  be addressed (an element type variable gets the `pointer_free` bound): `pop`
  and `clear` zero the pointers of removed elements, which a `ptr`/`box`
  never is. So every bit pattern such a slot can hold is a valid element, and
  this is memory safe. The pointer is `gc`-celled with the array's locality,
  so a pointer into a stack-allocated buffer can't outlive its region, even
  after a `push` moved the buffer to the heap.
- **Union cases.** `&` and offset literals only go through record fields (of a
  variable, a pointee, an array element or a `.@` place), so nothing points
  into a constructor's arguments. If it later can (patterns binding by
  reference), reading through such a pointer after the case changed is memory
  safe, as scalars and pointers never share memory, but gives an unspecified
  value of the part's scalars. A nested discriminant out of range then takes
  the match-failure path (the switches' default already is it; in a
  freestanding build match failure stays `unreachable`, by decision), and no
  backend may assume more of values loaded through pointers
  (LLVM `!range`, `noundef`, `bool` as `i1` loads).

- Postfix `e.*` is at the field access level, so it chains (`p.*.next.*`).
- Prefix `*e` is at the constructor level (`C e`), so it extends over an
  application, as in C: `*f x` is `*(f x)`, `*r.x` is `*(r.x)`. It cannot be
  an unparenthesized argument (`f *p` is not `f (*p)`; write `f p.*`), which
  leaves `a *b` free for infix multiplication later.
- `(*` always starts a comment, so `(*p)` does not parse as a deref: write
  `( *p)` or `p.*`. Outside comments `(f p.*)` lexes as expected, but inside
  one `*)` ends it, so commenting out such code ends the comment early (as
  OCaml's `( *)`).

In patterns, `*p` matches a pointer whose pointee matches `p`, read when the
match is: `*Cons (x, tl)` is `*(Cons (x, tl))`, binding `tl` to the tail
pointer. It is irrefutable iff `p` is.

```ocaml
let length l =
  match l with
  | Nil -> 0
  | Cons (_, tl) -> Int.add 1 (length tl.*)

let sum p =
  match p with
  | *Nil -> 0
  | *Cons (x, *Nil) -> x
  | *Cons (x, tl) -> Int.add x (sum tl)
```

### Offsets

An `offset['s, 'a @@ m]` is a path from an `'s` to an `'a` inside it, with no
base, through fields whose modalities meet to `m` (`offset['s, 'a]` through
none). It is written as a field path in parentheses, and moves a pointer:

```ocaml
(.b)   (.a.b)   (.`x.b)   (.M.f)      (* literals: record fields only *)
Offset.compose : offset['s, 'a @@ m1] -> offset['a, 'b @@ m2] -> offset['s, 'b @@ m1 ⊓ m2]
Ptr.at         : ptr['s @@ c] -> offset['s, 'a @@ m] -> ptr['a @@ c ⊓ m]   (* &p.*.@o *)
Box.at         : box['s] -> offset['s, 'a @@ m] -> box['a]                (* &b.*.@o *)
place.@o                                  (* the part of place at o *)
```

- `place.@o` is a place, like `place.f`: it is read (`p.*.@o`, `x.@o`), stored
  to (`p.*.@o <- v`, `x.@o <- v` for a `let mut` `x`) and addressed
  (`&p.*.@o`, `&x.@o`) with the rules of `&` above, so `Ptr.at p (.b)` is
  `&p.*.b`, with the same modes (locality, access and provenance of the base;
  its cell composes the offset's modality). For an immutable local `x`, `x.@o`
  and `&x.@o` are `read_only` (so `x.@o <- v` is rejected). A non-place
  expression has no `.@`.
- Once monomorphised an offset is a byte offset (one word), and
  `Offset.compose` adds them. The [contiguity](#pointers) rule is the `&`
  one: a literal to a part with both scalars and pointers is an error when
  compiled (or evaluated), at the literal. Composition is then sound, as each
  part is pointer-free or scalar-free. The tree-walking interpreter keeps the
  field path instead.
- An offset is pointer-free, so it crosses every mode axis (see
  [modes.md](modes.md#the-mode-axis)); a literal is `const`.
- **Modalities.** A literal through `{ x : string @@ gc }` is an
  `offset[r, string @@ gc]`; through `g : r @@ portable` then `x`,
  `@@ portable gc`. The pointer `Ptr.at p o` holds exactly the meet of `p`'s
  cell and the offset's modality, as `&p.*.f` does, so stores through it fit
  the field and reads see what it holds; `Ptr.at p (.x)` and `&p.*.x` have the
  same type. The modality is invariant: an `offset[r, string @@ gc]` is not an
  `offset[r, string]`. See [modes.md](modes.md#the-mode-axis) for how the meet
  is checked.
- There is no literal for deepening an offset (OxCaml's `(.idx(i).c)`):
  use `Offset.compose`. Array elements have no offset, as theirs depends on
  the capacity.
- Quotes: offset literals and `.@` work in quotes at every stage, including
  compiled runtime quotes (`Stag.Code.erase` gives `Stag.Expr.Offset` and
  `At_offset` nodes), and offsets persist from compile time like other
  pointer-free values. A value printed shows as `<offset>`.

## Functions

There is one arrow type, `a -> b`. Every function value is a closure, boxed,
at least the provenance of what it captures. A `static` closure is `const`
and a constant global; others are allocated (heap or data stack); one
capturing an `external` value is `external`. The closure's mode is the mode
of the arrow value itself.

Calling a function known statically (a toplevel, an `external`) with all its
arguments is a direct call, with no closure involved: a compilation detail,
not part of the type. Partially applying it, or passing it as a value, makes
a closure, as for any function.

C functions are declared with `external` (see
[syntax.md](syntax.md#external-functions)), at ordinary curried types: an
`external f : a -> b -> r` is C's `r f(a, b)`, and `unit -> r` is `r f(void)`.
Its modes are trusted as written, unwritten ones a declaration's defaults
(`global nonportable gc`). The external itself is a code pointer, so its own
mode is unconstrained: like any toplevel function, it is `static` and `const`.
Only immediates cross the boundary for now (`int` as `int64_t`, `bool`,
`char`, C's integer types `C.int`, `C.size_t` etc. as `int`, range checked,
and `unit` as `void`), and `string` arguments, as a `const char *` to a
NUL-terminated copy (on the data stack, once compiled) that C may not retain
beyond the call: other pointers are not supported yet, and signatures that
can't be expressed are rejected. Value-marshalling failures — a `string`
argument containing a NUL byte, an integer argument outside its C integer
type's range, or an unsigned 64-bit return value outside signed 64-bit `int`
range — raise a catchable `Failure` exception consistently across
`Treewalk`, `Runtime_eval`, and compiled native code. Missing C symbols and
compile-time C-call policy denials remain uncatchable fatal runtime errors.
Stag's buffered output is flushed before each call, so C's writes (and its
`exit`) keep their order with stag's. A stag function passed to C as a
callback must be `@ static`: a
`static` closure carries a C ABI entry point, as it needs no environment.
Callbacks are not implemented yet.

Tail calls are guaranteed in tail position (LLVM `tailcc` + `musttail`).

## Values referring to themselves

A local `let` value may refer to itself within the closures it makes, as in
`let p = (1, fun () -> p)` or `let v : int -> int = fun n -> ... v ...`: every
engine binds it before evaluating it, to the value it evaluates to. A use of
it outside a closure is rejected statically.

## Toplevel initialization

Each runtime-initialized toplevel value (immutable or `let mut`) follows a
four-state machine across all engines (`Treewalk`, `Runtime_eval`, and
compiled native code): `Uninitialized`, `Evaluating`, `Evaluated`, `Failed`.

- A toplevel is initialized at most once, either when top-level program
  evaluation reaches it or earlier on first read or assignment by a user
  expression.
- Reading or assigning a toplevel while it is `Evaluating` (an indirect cycle
  through a closure or pointer cell not rejected statically) raises an
  uncatchable fatal runtime error (`<name> is used before its value is defined
  (a value may not depend on itself)`).
- If a toplevel's initializer raises an exception, its pointer storage is
  cleared and its state transitions to `Failed`. When triggered by top-level
  program initialization, the exception propagates as an uncaught exception.
  When triggered by a user expression (read or assignment), or on any
  subsequent read or assignment to a `Failed` toplevel, an uncatchable fatal
  runtime error is raised: a toplevel's initialization failure cannot be
  handled by its users.

## Input and output

Programs act on the world through prims (see
[syntax.md](syntax.md#primitives)): printing to stdout and stderr, reading
stdin, reading and writing whole files, and their arguments (`argv ()`).
Output is buffered; it is flushed by `flush ()`, before writing to stderr,
reading stdin or calling C, at `exit code`, and when the program ends, by
returning or by an uncaught exception (before its error is reported). A
failed system call raises `Sys_error`, including a failed write or flush of
stdout. If the flush when the program ends fails, it is reported, and the
program exits with code 1 (or its own, if non-zero). `exit` ends the program
from anywhere, with no `match` able to catch it; its code must be in 0..255, as
the system keeps only 8 bits (so `exit 256` would report success): others are
runtime errors.

Stag's buffers are its own: C's stdio buffers separately, so C's `stdout` is
flushed only by C, and stag and C reading stdin each see only the input the
other hasn't buffered. `prerr_*` writes straight to stderr, so isn't part of an
expect test's output.

Compile time may print, but nothing else: so checking a program is
reproducible from its sources, and never changes the world. `read_file`,
`write_file`, stdin, `argv` and `exit` at compile time are errors (reading a
file would make the program depend on it, unknown to the build); C calls are
allowed per library (see [syntax.md](syntax.md#external-functions)).

Compile-time code is taken to be pure, so the prelude's is evaluated once per
process: its splices run when a check first uses the prelude module they are
in, and every later check in the process reuses what they gave. Their output
isn't shown, and what they observe of the world (the time, files, C calls) is
frozen after that first evaluation (a module with `let mut` toplevels, or ones
whose types aren't generalized, is evaluated anew by each check that uses it). They run within fixed limits of their own
(fuel, depth and time), not those of the check that happened to trigger them.

## Modes

Modes are a product of independent axes, each a small lattice:

- **Stage** (binding time, see [modes.md](modes.md)):
  `const ≤ portable ≤ nonportable`. Whether a value is known at compile time
  (`const`), and whether code of the next stage may refer to it (`portable`).
  `const` values are deeply immutable, since lifting copies them.
- **Provenance** (memory): `static ≤ gc ≤ external`. What a value may reach.
  Deep: a value's provenance is at least that of everything reachable from it.
  - `static`: immortal data emitted with the program (literals, constants,
    `const` values, closures capturing nothing allocated at run time). Never
    scanned by the GC, as it can only reach `static` data.
  - `gc`: may reach the GC heap (and `static` data). Everything allocated at
    run time is at least `gc` (closures, partial applications, code,
    `Ptr.make`, raised exceptions), data stack blocks included (only their
    locality differs).
  - `external`: may reach memory the GC doesn't manage (C's `malloc`, mapped
    memory). The GC ignores such pointers (it finds objects by address, see
    [GC](#gc)), but they may dangle, and C may not expect them to be retained.
- **Locality**: `global ≤ regional ≤ local`, as OxCaml's regionality. See
  [Locality](#locality).
- **Access**: `writable ≤ read_only`. Whether a store may be made through a
  value: `p.* <- v`, `p.*.f <- v` and `a.[i] <- v` need `p` or `a`
  `writable`. Deep: anything projected out of a `read_only` value (pointee,
  array element, also by `Array.get`, iteration or `Array.copy`, field,
  constructor or tuple argument, `&` of a part, `.@`) is `read_only` too, so
  `p.*.* <- v` of a `read_only` `p` is rejected, while reads through it are
  not. A `read_only` closure's result is as its type says. Storing through an argument constrains it to be
  at most `writable` (`incr : ptr[int] @ 'm0 -> unit @ _ with 'm0 <= writable`);
  one annotated `read_only` cannot be stored through. A type reaching no `ptr` or `array` (other than
  through a closure or code) crosses access, as a pointer-free one crosses
  every axis: no store can be made through it, so its access is never
  printed.

The axes are independent except for two links between stage and provenance:
`const` implies `static` (a value known at compile time is emitted as static
data), and what is allocated at run time (a closure, a partial application,
code, `Ptr.make`) is at least `gc` unless it is `const` (emitted statically).
In the solver these are monotone morphisms between the axes, as OxCaml's
solver relates axes: `prov ≤ const_is_static(stage)` with
`const_is_static(const) = static` and `external` otherwise, in every
variable, and `stage ≤ runtime_is_gc(prov)` with
`runtime_is_gc(static) = const` and `nonportable` otherwise, in each
allocation's. They cannot be one axis, because of
mode crossing by kind: pointer-free data (ints) crosses provenance and
locality entirely, and crosses `portable` (it can be lifted into code), but
never `const`, as a runtime int is not known at compile time. Crossing is
decided once the type is known (see below). A raised
exception's payload is at least `gc` outright, as it is allocated whatever
its stage.

A function's parameter is at least `portable` in its body: `const` means the
same value on every evaluation, and a parameter may differ between calls. So
what a function builds from its parameters is never `const`, so never
`static`. Likewise an application's result is at least `portable`, so an
arrow's result is too: annotations floor it (`int -> int @ const` is
rejected), and printing leaves that bound out.

Provenance follows reachability, not evaluation:

- A block (a record, tuple or constructor, by value), a pointer and a closure
  are at least what they hold or capture; a part read from them is at most
  their provenance. A field with a modality still counts: it is reachable.
- A by-value block's components (of a tuple, record or constructor argument)
  also keep their own modes, on every axis, through bindings, patterns,
  projections and match arms: a component read from it has the mode it was
  built with, at most the whole's. So a `gc` key paired with an `external`
  value stays `gc`, and a global pointer paired with a `stack_` one may be
  returned. Used as a whole (passed, returned, stored, boxed, captured,
  embedded), it has the join of them.
- What is only evaluated (a `let`'s bound expression, a sequence's first
  part, a scrutinee) doesn't count towards the result's provenance.
- Literals and toplevel constants are `static`; declared functions and
  `external`s take and return `gc` values unless their types say otherwise
  (`string @ external -> ...`), and an `external`'s result is trusted as
  declared. Prims only read their arguments, so take any (`local`,
  `external`), and return new `gc` values; a partial application of one holds
  the arguments so far, so is as local as they are.
- A heap block holding an `external` value is itself `external`. Stores must
  not raise a cell's provenance, as the cell's other aliases rely on it, and
  a pointer's mode may have been raised by subsumption: what a cell may be
  given is in the pointer's type instead: `ptr[t @@ m]`, whose `m` is
  unified exactly, so all aliases agree on it. A store through it
  (`p.* <- v`) takes values of at most `m`, and a read through it is at
  least `m` (unless the type crosses), and at least `portable`: a cell may
  change between evaluations, so what is read from it is never `const`.
  `ptr[t]` is `ptr[t @@ nonportable gc]` (`ptr` is a type with a mode
  parameter, `ptr['a, 'p : mode]`, and `ptr[t @@ m]` is `ptr[t, m]`), and `m`
  may be a variable, so code can be polymorphic in it. `Ptr.make` infers
  `m` from its argument and the cell's uses; a toplevel cell that is not
  generalized has its `m` fixed by its definition, `gc` unless that needs
  more. Its type's other mode arguments, of parameters that aren't
  invariant, are fixed at the bound its definition gave them, the most a
  use at another type allows: a covariant one at its lower bound, a
  contravariant one at its upper (`let x = ident f` keeps `f`'s
  `contra[external]`). A pointer's own provenance is that of its cell (`gc`), not of what
  the cell holds: the type says that, and can't be forgotten. A mutable variable (`let mut`, a mutable global) has
  a held mode of its own, inferred from what is assigned to it: an
  `external` assignment makes it `external` (its reads then are), unless it
  is annotated `@ gc`, which rejects it. `@ external` opts in.
- Every `ptr` points to stag's memory (static data, the GC heap or the data
  stack), whatever its mode, so a store needn't check the pointer stored
  through: no `external` signature takes or returns pointers yet, and C's
  memory will have its own provenance (`foreign`, see plans.md), whose cells
  only hold values that reach nothing on the GC heap.
- A closure is `static` only if it is `const`: what it captures is then
  known at compile time, so it is emitted statically. A callback passed to C
  must be `@ static` (C may retain it), once the FFI has callbacks.

`external` is produced by annotations (`let x @ external = e`, a declared
function type's `@ external` result), including those of `external`
declarations of C functions: an external's modes are trusted as written, not
forced to `external`.

In compiled code, a value crossing from compile time into a quote must be
`portable`, so deeply immutable, and at most `gc`, and is then lifted, as
static data: at its use it is `global const static`, whatever it was bound as
(an application's result included). A value that may refer to `external`
memory is not lifted (an error), as the static copy can't own what it points
to, and `const external` isn't a mode. Likewise a `portable` toplevel used by
code run at compile time (a splice) is a compile-time copy of it, computed
for that run, not the run-time value: they are equal, as it is deeply
immutable. Otherwise it is a runtime toplevel, referred to by its
symbol (the symbol is `static`, whatever the toplevel holds, so mutable
globals keep their identity).

### Locality

As OxCaml. `local` values are allocated on a **data stack**, separate from the
machine (function) stack, and managed by the runtime as a bump allocator:

- Each function body is a region: on entry it saves the data stack pointer,
  on exit restores it, freeing everything allocated locally in the call.
- Allocation is inferred, as in OxCaml: each allocation (closure, quote,
  `Ptr.make`) has a mode variable, at least its parts' (a block holding a
  value local to the region is itself local) and at most what its uses allow.
  Records, tuples and constructors are values, as local as their parts.
  Nothing needs a keyword to be local: compiled code allocates in the current
  region whatever may be `local`, the interpreter on its heap. `stack_ e`
  forces `e`'s allocations to be `local`, so it is an error if they escape,
  and an error if `e` allocates nothing (a record, tuple or constructor must
  hold an allocation). Pointer-free data (`int`, `bool`, `char`, `unit`, and
  records, tuples and variants of them) crosses locality: a copy of it is as
  good anywhere.
- A function's result is at most `regional` (it outlives the function's
  region); a toplevel, what is stored through a pointer and what a
  `@@ global` field holds must be `global`. A closure is at least the localities of what
  it captures, as seen from its body (what is `local` to the enclosing body is
  `regional` inside it).
- `exclave_ e` ends the current region early and evaluates `e` in the caller's,
  so a function can return a local value (allocate in the caller's region).
- A tail call ends the current region before the callee runs (so it can't
  be passed what is local to it, see below): the callee's caller's region is
  then the function's own caller's, so what a tail call returns may be local
  there, and the function returns it as it would an `exclave_`'s value
  (`let apply f x = f x` returns a local value when `f` does). A recursive
  function whose recursive call is a tail call (a search, as `Map.find`) can
  so return a local part of a local argument. A call of an allocator
  (`Box.make`, `Ptr.make`) is no call, and a call giving a function may make
  a partial application's closure: both allocate in the current region, as
  other allocations do.
- `region_ e` evaluates `e` in a region of its own, freed when it ends: what
  `e` allocates locally is gone after it, so its value must not be local to
  it (as a function's result: at most `regional` inside, local outside),
  what is local outside it outlives it (`regional` inside), and what is
  assigned to a `let mut` outside it must not be local to it. A call at its
  end is not a tail call (the region ends after the call returns), but
  `exclave_` may end it early, giving a value in the region around it.
- Allocation is polymorphic in locality: an allocation under `exclave_` has
  the function's (or `region_`'s) result locality, so a scheme
  `int -> box[int] @ 'm` (`let mk x = exclave_ Box.make x`) is used at
  `global` (allocated on the heap) or at `local` (allocated in the caller's
  region) as its caller chooses, the same function serving "GC or arena".
  Allocating into the caller's region always requires closing the current
  region with `exclave_` (or a tail call), preserving LIFO region order: a
  returned allocation without `exclave_` (`let mk x = Box.make x` or
  `let b = Box.make x in b`) is made on the heap and cannot hold `local` or
  `regional` pointers (use `exclave_` to allocate in the caller's region, or
  `Unsafe.assume_global` as an escape hatch). A `region_` at a function's
  end makes what it gives global, so its allocations are on the heap in every
  instance: the function is no longer polymorphic in where they are made (use
  `exclave_` inside it to give a local value). A call under `exclave_` inside
  a `region_` is not a tail call either: the `region_`'s own region is only
  freed after it.
- Where each allocation is made is recorded (`Typed.Program.allocations`)
  for its owner, the toplevel or generalised `let`-bound function it is
  made in, relative to the innermost region around it: the heap, that
  region (the function's own, or a `region_`'s), or the one around that
  (the caller's, under `exclave_`, or for a `region_`, the enclosing one). An
  allocation is recorded as made where the owner's
  least instance, with every side of its type's arrows as low (as global)
  as its constraints allow, puts it, and, where making one side `local`
  moves it, as following that side (`res`, `arg.res`, …), with where it is
  made when that side is local. Sites are closures (including the
  intermediate closures of a curried function), partial applications (made
  by the caller, in its own region, when the closure it gets is local),
  `Box.make` and `Ptr.make` blocks, code values, and the cells of `let mut`s
  that closures capture. A captured cell outlives each closure capturing
  it: it is made on the heap unless every capturing closure stays in the
  cell's own region. `Box.make`, `Ptr.make` or a primitive used as a value
  (not applied where it is named, e.g. `apply Box.make x`) is a heap site of
  its own, forcing its argument (or partial applications) to be `global`
  (crossing for pointer-free types).
- `&x` of a variable puts `x` on the data stack, and is a `local` `ptr`.
- `local` values cannot escape their region: not returned (except via
  `exclave_`), not stored into `global` blocks (including GC objects), not
  captured by `global` closures. A `local` argument (`(x @ local)`) is
  borrowed: the callee may not retain it.
- `regional` is local to an *outer* region: inside a function body, its
  `local` parameters (and what is read from them) are `regional`, as they
  live in the caller's region. `stack_` allocations of the current body are
  `local`. Returning an existing value needs at most `regional` (allowing a
  `local` parameter to be returned without `exclave_`), while allocating a
  new block to return without `exclave_` puts it on the heap (`global`);
  under `exclave_`, allocations may be `local` (made in the caller's region).
- Modalities, `t @@ m` on a record field or constructor argument, on any
  axis, but only `global` on locality: `regional` and `local` are relative
  to a region, so a block returned to its caller's region with `exclave_`
  would keep its parts `regional` there though they were allocated in the
  callee's: building one needs the part at most `m`, and reading it from a block
  at mode `b` gives at most `b ⊓ m` (`@@ global`: always `global`, even
  inside a local block; `@@ portable`: embeddable even when the block isn't;
  `@@ gc`: GC-owned even in an `external` block). A `const` modality is also
  `static`. Through a pointer the modality is exact instead: a store takes
  at most `m`, and a read gives `m` whatever the pointer's mode, as the
  cell's aliases may store anything that fits. Modalities compose along a
  path (`p.*.f`: the cell's, then the field's). A type's mode parameters
  (`type cell['a, 'p : mode]`) are on stage and provenance only (a locality
  atom in a mode argument is an error); their variance is inferred from where
  they occur (see Variance). A record
  update `{ r with ... }` may change a mode parameter only if no field it
  keeps refers to it, by its type or its modality.
- Records have no mutable fields: mutation is through a `ptr` (`p.* <- v`,
  `p.*.x <- v`), whose pointee is storage rather than a value. Such a store
  is implicitly `@@ global`, so an older region's block never points into a
  newer region. `Unsafe.assume_global e` (name tentative) bypasses this, the
  programmer guaranteeing that `e` outlives what it is stored into. The GC
  stays safe either way: it never follows pointers into the data stack, so
  only the program's own reads can dangle. Which pointers may be written
  through (immutability as a permission) is left to modes and modalities.
- Tail calls end the current region before the call, so arguments of a call
  in tail position must be at most `regional`: passing a `local` value is an
  error, fixed by marking the call non-tail (see syntax.md), which keeps the
  region alive until it returns. A call inside `exclave_` is always fine.
  A saturated call `f x y` is the call of `f x`'s result after the region has
  ended, so that result must be at most `regional` too, unless it is the
  closure of a partial application, which a saturated call of a known
  function never makes. Each arrow records which (its `curry` mode, not
  printed): the arrows of a multi-parameter function's partial applications
  leave it free, its last arrow (a function value it returns) bounds it by
  `regional`. A function whose body is directly a `fun` (`let f a = fun b ->
  e`, `fun a -> fun b -> e`) is one function of both's parameters, as in
  OxCaml: a compiler must merge them into one arity rather than make the
  inner closure, which is then a partial application too. A tail call of an
  unknown function bounds its intermediate results by their arrows' `curry`,
  so it may be passed curried functions, but not ones returning a `local`
  function value.
- In a quote, `exclave_` and tail position are decided where the code is
  spliced, as the region they end is the one of the function it ends up in.
  An explicit substitution (`.~c.{x = e}`) is only evaluated there: `e`'s
  mode is checked again where the code it is substituted into is finally
  spliced.
- `Stag.Code.run` runs code in a region of its own, so the code's value, whose
  mode its type records, must be `global` (see modes.md, Code modes). This is
  checked where `run` is applied: the code checked anew where it runs, to type
  it for evaluation or compilation, is checked for nothing of its value's mode.
- The interpreter has no regions: `stack_` allocates on its heap and
  `exclave_ e` and `region_ e` are `e`. The rules are checked all the same.

A local value of fixed size that reaches neither an `exclave_` nor a caller
(it dies with its own region) may be put on the machine stack instead (an
`alloca` in the entry block, or a promoted register): the data stack is only
needed for `exclave_` results and for local allocations of dynamic size or in
loops. Either way, local blocks have the provenance `gc` (the GC scans them as
roots: the data stack is a root region, with Boehm registered with
`GC_add_roots`) and only their locality differs. Stores into local blocks need
no write barrier.

### Solver

Per axis, a graph: mode variables with a lower and an upper bound, and edges
`a ≤ b`. Adding an edge propagates lower bounds forward (`lower b ⊔= lower
a`) and upper bounds backward (`upper a ⊓= upper b`), along edges
transitively; a variable whose lower bound exceeds its upper is an error.
Each bound only moves monotonically through a lattice of height ≤ 4, so
propagation is linear in the edges overall. Equality (unifying the modes of
two arrow types) is two edges. Every edge carries the reason it was added, to
explain errors ("`x` is `gc` because it is allocated here, and must be
`static` because it is captured by this static closure").

The `const ⇒ static` link is a morphism edge between the stage and provenance
graphs, `prov ≤ const_is_static(stage)`. It propagates upper bounds through
it (`upper prov ⊓= const_is_static (upper stage)`) and lower bounds through
its left adjoint `l` (`lower stage ⊔= l (lower prov)`, with
`l(static) = const`, `l(gc) = l(external) = portable`: a heap value is not
`const`). An allocation adds the edge `stage ≤ runtime_is_gc(prov)` the other
way: upper bounds give `upper stage ⊓= runtime_is_gc (upper prov)` (a `static`
allocation is `const`), and its left adjoint `l'`, with `l'(const) = static`
and `l'(portable) = l'(nonportable) = gc`, gives
`lower prov ⊔= l' (lower stage)` (an allocation that isn't `const` is at
least `gc`). Morphisms must have adjoints for this to work, as in OxCaml.

The presence variables of rows (`Absent ≤ Present`, today `Type.presence`
with `At_most`/`At_least` bounds) are another axis of the same solver, a
two point lattice. Their `If_present` equalities (entry types that must be
equal once the entry is `Present`) are triggers: callbacks run when a
variable's lower bound reaches a given point, here unifying the types. Their
generalisation (bounds kept between generic and outer variables) is the same
as for modes.

Mode crossing by kind is decided once the type is known. A type variable
that a crossing depends on gets a layout, a two-point solver variable
(`pointer_free ≤ has_pointers`), kept by a watcher on the variable that runs
when unification binds it: to a type with pointers raises it, to a
pointer-free one fixes it, to another type ties it to the layouts of that
type's variables. A constraint on a value of a type variable is added as if
the type crossed (with its morphism), and again in full, guarded by the layout:
dormant until it has pointers. The solver only grows, so what is read in
between stays true, and the result doesn't depend on the order constraints
and bindings come in. At generalisation, a layout still unknown is raised
(the variable is taken to have pointers), unless annotated
`'a : pointer_free`, which instead requires every instance to be pointer-free;
so schemes keep guarded constraints only for layouts of an enclosing scope.
An instance of a scheme records where it is used, and a pointer-free bound
failing through it is reported there. Layouts are kept in frames, one per
scope being checked (a variable belongs to the innermost scope that was being
checked when it was made, by its id, as ids only grow): as a scope ends, the
layouts of its variables it doesn't generalize or share with an enclosing
scope are decided, then the checks waiting on them run (a quote's embeddings
whose type or stage wasn't known), the rest left to the frame around it. At the
end of a toplevel, what is still unknown is taken to have pointers. When a
layout has pointers, the constraints it guards are added in order; once one
fails, the rest are dropped (they follow from the same binding).
A crossing is a
morphism on the edge, e.g. `a ≤ r(b)` with `r` the right adjoint of
`x ↦ x ⊓ portable` on stage; on provenance and locality the edge is dropped.

Each operation is atomic: a constraint that fails leaves the graph as it was.

### Mode polymorphism

From the start: at generalisation, the scheme keeps the mode variables
occurring in the type (those not of an outer rank), with the constraints
between them and with outer variables implied by the graph (paths through the
other, internal, variables, composing their morphisms), and their current
bounds. Instantiation copies the variables, bounds and constraints fresh.
Internal variables stay in the graph: the bounds they imply are already on
the kept ones. At instantiation for monomorphisation, an unconstrained
variable defaults to its lower bound.

Syntax: `'a @ 'm -> 'b @ 'n`, where a mode variable ranges over all axes,
or concrete modes, `int @ local -> int`. Printing hides modes that are
unconstrained or at their default; the full constraints are shown on
request.

## Monomorphisation

Full monomorphisation over types, and over the code-relevant modes, for
compiled code. Polymorphic recursion is rejected in compiled code
(instantiation that does not reach a fixpoint). A mode variable is
code-relevant when the generated code depends on it: locality at an
allocation site (data stack or heap), provenance of a stored value (a
`static` one skips half of the write barrier), transitively through callees.
Others (the stage axis always, locality of a parameter that is only read) are erased to their upper bound,
which is always sound since the body was checked for every mode within its
bounds. A function is compiled once per distinct assignment of its relevant
variables, so instances differing only in irrelevant modes share code.

Allocation locality is the main code-relevant mode. Each allocation site
(`Typed.Allocation`) belongs to an owner: a toplevel, or a generalised
`let` (a function's body, or every site of a value, which the
monomorphiser copies per instance, so its sites are too). It is either
placed the same in every instance of its owner or follows one side of the
type of its owner or of an owner around it (`f.g`'s site may follow `f`'s
`arg.arg`), the side's owner being named (its result, a curried
closure's result `res.res`, a higher-order parameter's argument `arg.arg`,
…): made as `placement` when that side is global, and as `if_local` when
it is local. A higher-order parameter annotated with an arrow type
without mode variables (`(k : int -> box[int])`) has that arrow's modes
fixed, so nothing follows its `arg.arg`: only one whose modes are inferred
has sides to follow. Each site,
and each generalised `let` owning some, is named by an id
(`Typed.Allocation.Id`) its expression carries (`Typed.Expr.Made`), so each
copy of code spliced in twice is placed, and owns its sites, on its own. An owner is compiled once per assignment of locality to the
sides its sites follow; one none of whose sites follow a side (none
returned, or all forced by `stack_`, a `region_` or a captured local) is
compiled once. A `regional` side instantiates the `global` copy.

The monomorphiser picks each call's copy from the instance it is
compiling: the call's instantiated scheme relates the callee's sides to
the caller's mode variables, which, with the caller's own sides fixed by
its instance and its internal variables at their greatest solution (the
one the placements are read under), fix each callee side the callee's
sites follow. A caller that is itself polymorphic in its result passes its
own choice on, so the choice is made transitively from the outermost
instance. A primitive, `Box.make` or `Ptr.make` used as a value
(`Box.make` passed to `apply`, `let g = Int.add n`) is a site where it is
named, on the heap: where it is applied isn't known. A prim applied to too
few arguments where it is named (`Int.add 1`) is a site where it is
applied, placed like any other allocation. A function given all its
arguments at once (`three 1 2 3`) makes no closure in between.

A toplevel's initializer (`let x = …`, not a function) runs in a region of
its own, ended when it finishes: a site of it placed `region` is made there,
and `caller's region` is the heap.

A scheme only copies the mode variables it keeps, not the internal ones of
the body (such as an allocation site's locality). So the monomorphiser
keeps each definition's body mode constraints and re-solves them per
instance, rather than relying on scheme instantiation; the recorded
placements are what that solving gives for the owner's least instance and
for each followed side raised to `local`.

Placements are read once a toplevel's whole component is checked, before
it is generalised: earlier, at a `let`, the code after it could still
constrain what the site's locality is bounded by. Every site's upward
closure in the constraint graph (the variables its locality is bounded by)
is then classified as generalising the component would: the sides and
other mode variables its owners' schemes keep, which instances choose;
variables left to code outside the component, which may yet constrain
them, or of other schemes; and variables generalising summarises away,
all of whose constraints are present. All but those summarised away are
pinned at their least, so the placement read is the least any instance
gives: a site is only placed in a region when no instance, and no code yet
to be checked, can make it less local, and otherwise on the heap. A side
followed is then unpinned and raised to `local`, the others staying
pinned, and the site follows it if that gives another placement. Sides are
found through every type an owner's type reaches: tuples, records and
variants (nominal and structural), code, boxes and type parameters.

`Region_check` (in the tests) is an oracle for all this: an interpreter
making each allocation where the record says, in each instance as local as
its uses allow given the instances it is used from. It fails on any use of
an allocation after its region ends (a call, read, match or store, a call
in tail position once its caller's region has ended, a closure's read of
what it captures), on an allocation that ended being stored, captured, or
returned from a call or a `region_`, on a `Caller_region` allocation made
while the current region is still live, on any heap allocation pointing
into a region (unless `Unsafe.assume_global` was used), and, at each store
and whenever a region ends, on anything reachable from a toplevel that
isn't on the heap. Every heap allocation is `global` (matching the GC
invariant in `lib/runtime/src/gc.mli` that heap blocks never point into the
data stack), unless `Unsafe.assume_global` is used. Random programs it runs,
using allocations through closures, curried and partially applied functions,
higher-order parameters, calls between and recursion of toplevels,
generalised `let`s, containers and cells of closures, `region_`, `exclave_`
and tail calls, at `global` and at `local`, never do; with placements that
ignore their instance, many do.

Compile-time code is monomorphised like any other: a weak variable it
still has when it runs is defaulted (`unit`, an empty row, absent). A value
it makes and a toplevel splice's code embeds (see syntax.md, Quotes) keeps
the representation it was made at, so the checker only lets generated code
use it at that type: every materialized persistent entry records its
instantiated capture-site type (substituting generic variables before
defaulting weak variables), transitively including captures inside
`Poly_fn` and `Poly_value` entries. When the splice finishes, the checker
verifies that none of these capture-site types contains a weak variable
(modes, absent row payloads, and whether code assigns a context entry
aside, which no representation depends on), and gives monomorphic `Value`
snapshots their instantiated capture-site type so re-checking never
re-instantiates them; generalized entries (`Poly_fn` / `Poly_value`) keep
their own generalized variables and are made anew per instance. Then an
embedded value's checked type, its type as made and its run-time type are
the same, and its value is never converted between representations: no
per-type argument (which parameters a representation depends on, through
recursive declarations, abstract types, arrows, offsets, rows and
presences) is needed for soundness. A mismatch at run time is an internal
error.

## Modules

Modules, signatures and aliases exist for the typechecker only. Each
declaration has a canonical name, its module path joined with `.`, which
every later stage uses.

- **Sealing** hides names and abstracts types when seen from outside the
  sealed module. Monomorphisation and codegen see the real definitions, so a
  sealed module costs nothing at run time. A use from outside takes the
  signature's type and mode for a value (the definition may be more general
  or more permissive than its `val`), and is checked against the definition when
  the module is matched.
- **Matching** follows OCaml: types with constructors or fields must match
  their definitions up to parameter renaming (field and constructor
  modalities included), values match by instantiation, and mode signatures
  must be at least as permissive.
- **Aliases** are resolved to their target modules once, lazily: a path
  through `N` where `module N = M` names `M`'s declarations, so there is no
  alias at run time and identities are shared. Every seal on the way applies:
  those the written path crosses up to the alias, then those the target's
  path crosses from the alias's position (so an alias of a submodule of a
  sealed module sees it through that seal, and a nested seal can't be
  bypassed by an enclosing signature). A signature's `module J = I` naming
  a sibling sees `I` through the signature. A signature is matched against a
  module as seen from where it is sealed: through the module's own seals and
  those of its submodules, so an enclosing or aliasing signature can restate
  but never widen them. An abstract type matches a manifest one only by
  strengthening: `type t = M.t` for `M`'s abstract `t`. An exception's
  arguments are its signature's. A sealed alias `module N : S = M` has its own names for `S`'s
  items, which stand for `M`'s definitions: abstract types of `S` are new
  types outside, and values keep `M`'s bindings.
- **Refs and views.** A ref (what `Stag.Code.erase` and reflection give for a
  declaration, and what ref nodes in typed code hold) is a structured
  `Canonical_name.t` (`Module_path.t` with root `Prelude | Program` +
  segments, and member name) plus the views it is seen through: `{ path :
  Module_path.t; target : Module_path.t }` for each sealed view (sealed
  alias, or alias a signature describes) its path crossed, outermost first,
  where `target` is the immediate viewed module (transparent aliases
  followed, stopping at views). Transparent aliases are never recorded.
  Applying views folds innermost to outermost, checking prefix containment
  at each step; adding outer views checks against the effective module
  after existing views, so nested views compose cleanly. Checking a ref in
  syntax walks the resulting path structurally (by the module tree, not by
  looking names up in a scope), gated by the seals between the splice and
  the declaration. Ref-level views live only on ref nodes (`Var`, `Assign`
  target, `Constructor_ref`), recorded statically from the path the user
  wrote; values do not carry runtime views. A view-less ref to a hidden
  declaration is resolved statically through the unique view that exposes it;
  if more than one view exposes it, it is an `Ambiguous_view` error (so code
  quoted inside a hidden module, obtained through one of two views, and then
  erased is rejected as ambiguous).
- **Typed code is a closure (viewpoint-scoped re-checking).** Every quote
  records the `Module_path.t` viewpoint where it was type-checked, and
  built/spliced code wraps each quote body in an `In_viewpoint` boundary
  (carrying its viewpoint and, for spliced sub-quotes, its sealed type).
  Splicing typed code
  (`.~q`) or running it (`Stag.Code.run q`, in both the interpreter and
  `-runtime-codegen` JIT) re-checks each quote body from its recorded
  viewpoint rather than bypassing seals: refs respect the seals visible
  from that viewpoint (preserving `@@ read_only`, `@@ nonportable`,
  immutability, abstract types, and nominal view types when quoted outside
  a seal, while still allowing code quoted inside a seal to access the
  sealed module's private definitions and mutables). At an `In_viewpoint`
  boundary, abstract alias types visible from the quote's viewpoint and
  view types whose view target encloses (or is transparent to) the quote's
  viewpoint open while checking
  the body, remaining abstract/nominal to the caller. The mode of what
  `Stag.Code.run` gives is the code's, checked statically where `run` is
  applied ([modes.md](modes.md)): re-checking the code does not check modes.
  Only syntax (erased, reflected or built by the caller) and a splice's
  substitutions are checked through the caller's seals.
- **Interface files** (`foo.stagi`, see [syntax.md](syntax.md#interface-files))
  are signatures sealing their file's module, or a library's module, with
  the same semantics as `module Foo : sig ... end`. They are parsed, not
  compiled separately: the program is checked whole, so changing an
  implementation still rechecks its dependents.
- **Functors** are compile-time module functions with structured paths
  (`Module_path.t` segments: `Name`, `Apply`, `Struct_arg`). A
  functor's generic body is checked once against typed parameter stubs made
  from its parameter signatures (preserving modalities, `val mut`, and mode /
  code-type `where` bounds). Each distinct application to canonical module
  paths is cached and monomorphised once (`F(A)` shares types, values,
  exceptions, and mutable state wherever written; `F (struct ... end)` is
  generative with a fresh hidden `Struct_arg` module), so later stages see
  ordinary monomorphic toplevels and functors have zero runtime cost. Within
  an instance, parameters live in a separate parameter table (invisible from
  outside) as strengthened sealed views of the arguments; seals enclosing an
  argument are skipped only for non-direct accesses when the application
  originated inside that seal (or for a `struct` argument's hidden module),
  preventing seal leaks. Re-sealing a view of a functor matches through the
  view's own applied instance (`V1.F(O)`), module-type equivalence compares
  functors structurally up to parameter alpha-renaming, `with module M = P`
  checks manifest types against `P`, and recursion cutting tracks parameter
  dataflow so constant-argument recursive applications are order-independent.
  Splices in a functor body run in both the body and each instance and must
  agree up to body-relative names; parameter values cannot be used at compile
  time, including via `Stag.Code.run` in a functor splice.

## Pipeline

```
Typed  (after compile-time splices, run by the interpreter)
  → monomorphise (types and modes)
  → closure conversion / lambda lifting
  → Core IR: first-order, ANF, explicit layouts and address spaces
  → textual LLVM IR (.ll) → clang (from nixpkgs)
```

Lowering of modes to LLVM: `static` is `ptr` (globals, constant if `const`),
`gc` and `external` are `ptr addrspace(1)` (GC references).

Runtime quotes (code values at level 0 in a compiled program) are not compiled
initially.

## Interpreters

- **Runtime_eval** (on `Compiled`): monomorphises `Typed` and evaluates over
the real runtime's memory (arenas, data stack, shadow stack, GC). It is the
default: `stag check`, `run`, `test` and `bench` all use it.
`test` and `bench` run compiled with `-compiled`, and `test -differential`
compares the two.
- **Treewalk** (on `Typed`): uses the OCaml GC, ignores modes at runtime, and
  is the reference the differential tests compare the others against. Later,
  optionally: tag pointers with their actual provenance and locality
  and check the static modes dynamically, as a test oracle for mode
  soundness.
- **Compiled**: `stag compile` emits Core IR and LLVM IR, either runtime
  (`--runtime=c` or `stag`). With `-runtime-codegen`, `Stag.Code.run`
  re-checks the program's embedded sources in the binary (a digest of the
  lowered program checks that the ids agree), lowers the code into a new
  module linked against the binary's exported toplevels, and loads it with
  `clang -shared` and `dlopen` (`lib/jit`). The differential tests run every program under
  the interpreter, both runtimes' compiled binaries and Treewalk, and require
them to agree.
  `stag test -compiled` and `stag bench -compiled` build the program with a
  generated `main`: a test runner, writing a marker for each test's start and
  end, each `[%expect]` reached and each uncaught exception, with the offsets
  of stdout and stderr then, to a descriptor the host passes
  (`STAG_HOST_FD`), or a bench server (see `c_runtime/stag_harness.c`).
  `stag test -js` runs a JavaScript program (`Stag_js.Compile.emit_test_runner`)
  writing the same markers. Native exception markers carry the runtime ID,
  an optional payload and the diagnostic. The host resolves static IDs to
  canonical names using the table produced by lowering. Differential tests
  compare those names and any payload both runners can report. A missing
  identity counts as a difference.

## GC

As Go's: non-moving, non-generational, mark and sweep, finding objects by
address rather than by header.

- The heap is made of arenas of size-classed spans. A pointer's object is
  found by its address: the arena index maps it to its span, which gives the
  object's start and size, and its pointer bitmap (spans of pointer-free
  objects are `noscan`, and are never scanned). A pointer outside the arenas
  (into `static` data, the data stack, C's memory) is ignored, so no header is
  needed on `static` or `external` data, and `external` values are traced
  safely wherever they are stored.
- An interior pointer (`&p.*.f`, `&a.[i]`) keeps its whole object alive: the
  object is found from any address inside it. A pointer to a zero-size part
  is the address of the value holding it, never one past its end.
- `static` data is never scanned: by deep provenance it only reaches `static`
  data. Mutable globals are roots (they may be assigned `gc` values), as are
  the machine stacks and the data stack.
- Marking is incremental first, then concurrent with the program. While (and
  only while) marking, stores run Go's hybrid write barrier, shading the
  overwritten pointer and the stored one. No barrier is needed on stores into
  the data stack or other stack slots, on initialising stores (into an object
  allocated since marking began, which is allocated black), or on stores of
  pointer-free values. A barrier is needed whatever the stored value's
  provenance, as the overwritten pointer must be shaded; only shading the
  stored one may be skipped when it is `static`.
- As cgo's rule: C may not retain a GC pointer beyond the call it was passed
  to (a callback passed to C must be `static`).

Steps:

1. Boehm (conservative, non-moving): modes only serve as optimisations. It
   also finds objects by address and tolerates pointers outside its heap.
2. The precise collector above, stop the world, with LLVM's `shadow-stack`
   strategy or stack maps for roots.
3. Incremental, then concurrent marking, with the write barrier.

## Plan

1. Modes: see the implementation plan in [modes.md](modes.md). Later, move
   presence variables onto the solver (with triggers).
2. Language: fixed width integers, pointer types, mutation, C callbacks
   (`@ static` closures), pointers in `external`s, closure mode restriction,
   recursion only through pointers (rewriting the existing recursive
   variants).
3. Treewalk: the new constructs; optional dynamic provenance checks.
4. Monomorphiser.
5. Closure conversion and lowering to Core IR; Core IR interpreter;
   differential tests against Treewalk.
6. LLVM emitter (textual), Boehm, clang via nix; expect tests on the emitted
   IR and on the output of the compiled programs.
7. Later: precise GC, runtime quotes, by-value structs in the FFI.
