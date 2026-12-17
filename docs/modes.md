# Modes

Design notes for adding modes, in the style of OxCaml. Being implemented (see
[Implementation plan](#implementation-plan)). This file covers the stage axis;
the provenance and locality axes, the solver, mode polymorphism and
monomorphisation are in [semantics.md](semantics.md#modes).

## Motivation

Before modes, a single syntactic test, "is this binding a function?"
(`not (List.is_empty args)`), decides two unrelated things:

1. **Generalization** (value restriction): `let f x = ...` is generalized,
   `let y = id id` is not.
2. **Crossing levels**: generalized functions were persistent, usable at any
   later level. Anything else became a free variable of the enclosing quote.

Modes make both of these precise and separate, and also let toplevels be
required to be constant (no arbitrary code run to initialize them) without
dedicated syntax.

## The mode axis

A single ordered axis:

```
const  <  portable  <  nonportable
```

- **const**: statically known, computed without running code. Required for
  toplevels (when enabled, see below) and for values used by compile-time code.
  Also the condition for generalization: nothing was computed, so nothing
  holds a fresh reference. This replaces the syntactic value restriction.
- **portable**: does not depend on the current stage's runtime, so may cross
  levels (the analogue of OxCaml's `portable`, crossing stages rather than
  domains). Replaces `persistent`.
- **nonportable**: everything else, e.g. function arguments by default.

`const` means the same value on every evaluation. So a function's parameter
is at least `portable` in its body, whatever its callers pass: it may differ
between calls, even if each is `const`. What is built from it (a closure
capturing it, code embedding it) is then never `const`, so never `static`,
while what the body builds from constants alone stays `const`.
A function's result is likewise never `const` (calling it runs code), whether
written on an annotation's arrow or as a definition's result (`let g x : t @ const`
is an error). What is read from a block, through a field's modality or a cell,
is met with the block's mode, so it is `const` only if the block is: a
parameter's `@@ const` field isn't. `const` implies `static`: written with `gc`
or `external`, in either order, it is an error.

`const` implies `portable`: what is known at compile time exists at every
stage. This is the stage axis of [semantics.md](semantics.md), alongside
provenance and locality; `const` also implies `static` provenance there.

This is about what values *capture*, not about effects. Effect purity (calling
a function performs no side effects) would be a separate property of arrows,
needing a small effect system; deferred until the language has effects.

Mode crossing by layout: a value of a pointer-free by-value type (`int`,
`bool`, `char`, `unit`, `offset[_, _ @@ _]`, and records, tuples and variants of pointer-free
types) holds nothing a mode could restrict. It crosses locality and
provenance entirely, and stage up to `portable` (it can always be lifted into
code, but `const` stays a promise about how it was computed). A constraint on a
value whose type is not known yet (a type variable) is guarded by the
variable's layout: added as if the type crossed, and in full once the variable
is bound to a type with pointers, whenever that happens (as
`let c = compare k k2`, whose `int` is known only from how `c` is used). So
crossing is decided when the type is known, whatever the order things are
checked in: `let f u = let r @ global = x in r in Int.add (f ()) 1`, with `x`
local, is accepted, as `x` is found to be an `int` after `f` is generalized.
A type variable still unknown when it is generalized is taken to have
pointers, so its guarded constraints are added in full: a scheme has no
guarded constraints of its own, and an instance at a pointer-free type
crosses at its own uses anyway. Writing `'a : pointer_free` in a `with`
clause instead bounds it: the guarded constraints are dropped, and every
instance must be pointer-free; an instance that isn't is an error where it
is used (`keep "s"`), noting the annotation and what made it have pointers.
Only a guard of a variable of an enclosing scope, still unknown, stays guarded
in a scheme. A weak toplevel's constraints still guarded print after it, as
`with 'm0 <= global unless pointer_free('_a)`: they are added once `'_a` has
pointers. This form is printed only, never written (a scheme has no guarded
constraints, and a weak variable can't be annotated). Each layout is decided as
the scope that made its variable ends (a `let`'s body, a function's, a
toplevel), as for generalizing, so what is checked when doesn't depend on the
order. A quote embedding a value whose stage depends on a parameter, or whose
type isn't known to be pointer-free yet, waits until both are known: the value
must be `portable` once any guard has pointers. Whatever is still unknown at the
end of the toplevel (as of a weak variable) is taken to have pointers, so the
embedding must hold however it is decided.

One mistake is one error. A binding annotation (`let s @ global = e`) applies
before the value's mode is checked against it, so a value exceeding it is
reported once, at the binding, and its uses see the annotated mode. A type
turning out to have pointers adds every constraint it guards at once: if one
fails, the rest are dropped with it, rather than each reported. Records,
tuples and variants are values, not allocations: what is local in a local
`(p, 1)` is `p`.

An `offset['s, 'a @@ m]` (see [semantics.md](semantics.md#offsets)) is
pointer-free whatever `'s` and `'a` are, so it crosses as above and the access
axis too, and a literal is `const`. Its modality `m` is the meet of the
modalities of the fields its path goes through (`offset['s, 'a]`, the default,
is through none: `nonportable external`, the meet's identity; a written `@@ m`
defaults unwritten axes as any mode argument does). It is part of the type, so
unified exactly. `Ptr.at p o` (and `&p.*.@o`) has `p`'s modes, and as cell the
meet of `p`'s cell and `m`, exactly as `&p.*.f` composes the field's: a store
through it fits the fields, and a read from it is what they hold.
`Offset.compose` meets its arguments' modalities the same way. The meet is
exact: of two variables it is a fresh variable `'o` with
`meet('m, 'n) <= 'o` (see Printed constraints), so `Ptr.at`, `Box.at` and
`Offset.compose` are ordinary prelude functions, e.g.
`Ptr.at : ptr['s @@ 'm] -> offset['s, 'a @@ 'n] -> ptr['a @@ meet('m, 'n)]`.
A `box` is immutable, so `Box.at` ignores `m`, as `&b.*.f` ignores the
field's.

## The access axis

Separate from the stage axis, a value's access is `writable ≤ read_only`. A
store through a pointer or array (`p.* <- v`, `p.*.f <- v`, `a.[i] <- v`)
needs it `writable`; reads need nothing. It is deep: anything projected out of a
`read_only` value is `read_only`: a pointee or array element (`p.*`, `a.[i]`,
`Array.get`, iteration), a field, a constructor's or tuple's argument (by
matching), `&` of a part, `.@` and `Ptr.at`, and `Array.copy` (the copy shares
the elements). A `read_only` closure's result is as its type says: it is not
part of the closure. Arrow sides default to `writable`, so an unannotated function is unchanged; one may take
`ptr[t] @ read_only` to promise not to store through it. `&x` is `writable` for
a `let mut` local and `read_only` for an immutable local.
A writable cell (a writable pointer's, an array's, a `let mut` whose address is
taken as writable) holds only `writable` values, so `Ptr.make`, `Array.make`,
array literals and stores into cells need what they store `writable` (a
`let mut` sealed as `read_only` may still hold `read_only` values when addressed
as `read_only`); a box keeps its contents' access, as does `Unsafe.assume_global`. No modality makes a part writable: a `writable`
modality on a field or constructor argument is an error. A code type records
its value's access as it does the other axes (see [Code modes](#code-modes)),
so `Stag.Code.run` of code giving a `read_only` value gives a `read_only` one.
A type reaching no `ptr` or `array` (other than through a closure or code)
crosses the axis, so its access is never constrained or printed; a printed
`'m0 <= 'm1` holds on access too, where it is observable.

## The ownership axis

A value's ownership is `owned ≤ borrowed`. A coroutine's frame frees what it
captures when it is freed, whatever its state, so its `Free` and `Copy` need
the body to use its captures only `borrowed`: read them, pass them to functions
taking them `borrowed`, as `copy` does (`val copy : t @ borrowed -> t`), but
not `free` them (`val free : t @ local owned -> unit`), return or yield them
out of the coroutine (which hands them out `owned`), or store them in a cell
(`Ptr.make`, `p.* <- v`, array stores and literals, like `writable`), so that
nothing frees them twice. Each use of a capture is at least as owned as the
frame's ownership (the `Frame` lock it crosses), which the frame's instance
requires `borrowed`; a frame using a capture as `owned` has no `Free` or
`Copy`, the error naming the use. A `let mut` the coroutine captures by
reference is its outside's, so is not involved. Like access, ownership is deep: what is projected out of a
`borrowed` value is `borrowed`; and arrow sides default to `owned`. A type
crosses the axis exactly when it crosses access (it reaches no `ptr` or
`array`): freeing it is trivial. `Unsafe.assume_owned : 'a @ borrowed -> 'a`
is for a `copy` that shares what it copies, whose `free` frees nothing (eg.
`Ptr.Shallow.Copy`, `Shared.Copy`).

## Expression modes

| expression                 | mode                                        |
|----------------------------|---------------------------------------------|
| literal                    | const                                       |
| variable                   | the binding's mode                          |
| function (`let f x = ...`) | at least the join of the modes it captures |
| application `f x`          | the arrow's result mode, at least portable |
| `e.*`, assignment          | nonportable                                 |
| match                      | join of the scrutinee and the arms; its pattern variables have the scrutinee's mode (exception cases: nonportable) |
| splice in a quote          | at least the code type's mode               |
| toplevel splice            | the join of its expansion's mode and the code type's: `.~(.<1>.)` is const |
| value computed at compile time, used in generated code (lifted) | global const static: a constant of the code |
| `let x = e1 in e2`         | join of `e1` and `e2`                       |
| quote `<e>`                | join of the values it captures from outer levels (its free variables are resolved at the splice, so don't count); its type records `e`'s mode, see [Code modes](#code-modes) |
| by-value tuple, record, constructor | the join of its components, each of which keeps its own mode (see below) |

A by-value block (a tuple, record or constructor argument, not boxed) has a
mode per component as well as its whole mode, the join of them. They follow
it through `let` bindings, patterns, field projections (`r.a`, `` r.`a ``),
re-binding and match arms (joined component-wise; arms of different shapes
fall back to the whole), so `let p = (k, ext "v") in match p with (k, _) ->
k` keeps `k` at `gc`. Anywhere it is used as a whole (an argument, a result,
stored, boxed, embedded, annotated, a `let mut`, a lock such as a closure's
or an `exclave_`'s), only the whole counts. A field's modality still applies
to its component.

A value used at a later stage than it is bound in (a local of a splice used in
the quote it returns, or what a toplevel splice's code embedded) must be
`portable`, so is deeply immutable: no cell is portable, and a block is as
portable as what it holds. The code holds a copy of it, so at the use it is a
`global const static` constant (keeping its access, e.g. a lifted
`raw_ptr @ read_only` stays `read_only`), even if it is an application's result
(the application ran at compile time). A toplevel spliced from it is then
`const`, so generalized. The binding itself keeps its mode, and so does the code
holding it.

See [Arrow modes](#arrow-modes).

## Arrow modes

Arrows carry the modes of their argument and result, `'a @ 'm -> 'b @ 'n`; a
closure's own mode is the mode of the arrow value, like any value's.

- **Functions.** Each parameter has the arrow's argument mode, joined with
  `portable` (see [The mode axis](#the-mode-axis)), and the body's value is at
  most its result mode. The closure of a partial application holds
  the closure and the arguments given so far.
- **Application.** The argument is at most the arrow's argument mode, and the
  result has the arrow's result mode, joined with `portable`: calling runs
  code, so an application is never `const` (a Rust-style `const fn` could
  later be an arrow whose result is `const` when its arguments are).
- **Variance.** Where a value is used at a type (an application's function
  and argument, an annotation, a binding's annotated type, an expected
  result, a field or constructor argument), the types' structure is unified
  but the modes in them are related by variance: a function's argument modes
  contravariantly, its result modes covariantly (nesting composes: an
  argument's argument is covariant), the [curry] mode contravariantly. A type's
  parameters get the variance of their uses: an immutable field, a
  constructor argument and a `box`'s contents covariant, a `ptr`'s contents
  and mode argument invariant (aliases of a cell must agree), solved as a
  fixpoint over recursive types. Variance is inferred, never written. The
  value then has the type it is used at. Where several values are used at a
  type not yet known (a match's arms, a list's elements, the arguments a
  type variable is instantiated by), that type becomes their join: their
  structure, with new mode variables that each value is used at by
  variance. So the result doesn't depend on their order: a match with an arm
  taking `string @ local` and one taking only global strings is a function
  taking global strings, whichever comes first. While a value's type and
  the join's are both unknown (a parameter as an arm), the relation between
  them is kept, and applied by variance as soon as either type is known,
  wherever that happens: so the parameter keeps modes of its own, related
  to the join's, rather than being made the join's type. Whether a use
  relates by variance depends only on where it is (an arm, an element, an
  instance's argument), not on what was checked first: a join's variable
  stays one after being made equal to another variable, or bound. A
  recursive type is copied as a cycle, its modes shared around it, so
  joining `type sl = (string @ local -> int) * box[sl]` with its global
  counterpart gives the same type in either order. Modes inside a
  record, variant or code context are unified (equal for every value), not
  joined. If a scope ends with both still unknown (the variables are
  generalised, or a weak toplevel's definition ends: wherever the
  generalised type reaches, through row and presence bounds too), they are
  made one type variable, as in ML: `let pick n x y = match n with 0 -> x | _ -> y` is
  `'a -> 'a -> 'a`, and an instance is again a join of its uses. A weak
  toplevel's join keeps its own modes (it is only the join's bounds):
  `Box.make (fun (s @ local) -> ...)` holds a function whose argument mode
  is any up to `local`, which a use settles. A function literal expected at a known
  type (a later arm, an argument) is used at it by variance too, rather than
  made equal to it.
- **Polymorphism.** Mode variables are generalised with the type variables of
  a scheme, with the constraints between them, and copied per instance, so
  `let apply f x = f x` works for portable and nonportable `f` alike.
- **Annotations.** A side written without a mode is the default,
  `global nonportable gc`, in an annotation as in a declaration (and for
  builtins), as OxCaml's legacy modes: `(f : int -> int)` makes `f`'s arrow
  the default's, and `'m` keeps a side polymorphic (one variable across a
  definition's annotations; in a declaration a mode variable is an error).
  Axes not written are the default's, so `int @ local -> int` is
  `int @ local nonportable gc -> int @ global nonportable gc`. An arrow's
  `curry`, never written, is free in an annotation. As in OxCaml, the result
  of a curried arrow written without a mode is the closure of a partial
  application holding the arguments before it (`Curried_capture`), as an
  implementation's partial applications are: at least each argument (its
  locality released, access not held, as functions cross it) and
  `portable gc`, and, where every argument is fixed, exactly their join. So
  `ptr[int] @ local -> int -> int` is `ptr[int] @ local -> (int -> int) @
  local`, and `('a -> 'b -> 'c) -> 'a -> 'b -> 'c` takes `fun x y -> ...`
  whatever `x` is. This holds in signatures and annotations alike. In a
  signature's `val`, such an arrow's `curry` is unbounded if the partial
  application may be `local`, else `regional`; in a declaration (which has no
  variables) the result is the fixed arguments' join, and its `curry` is fixed
  `regional`, as a declaration can't tell a partial application from a
  function value returned, so a tail call through it given a `local` argument
  must be marked `[@nontail]`.
- **Decisions made while checking a function.** Whether a variable is
  embedded in a quote, and whether a `let` is `const` enough to generalise,
  can't wait for the function's uses. They take the lower bound the mode would
  have with every mode chosen by those uses raised to its upper bound: the
  modes of the parameters of the functions being checked, the modes within
  their types (eg. the result of a function parameter), and those of the types
  of toplevels not finished yet. So `let f x = .<x>.` makes `x` a free
  variable of the quote, whatever `f` is called with, and `(x @ portable)`
  opts into embedding it, restricting callers to portable arguments.

### Printing

By default, types show only fixed modes other than the default, so most
signatures print as without modes. With modes shown
(`Signature.to_string_hum ~modes:true`), mode variables are named `'m0`,
`'m1`, ... (one written once and related to nothing as `_`, which reads
back as a fresh variable) and their constraints follow the type:

```
val apply : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> ('a @ 'm4 -> 'b @ 'm5) @ 'm3
  with 'm0 <= 'm3 and portable <= 'm1 and 'm2 <= 'm5
  and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1)
  and meet(locality('m4), regional) <= locality('m1) and gc <= 'm3
```

The `with` clause is also syntax for annotations (see syntax.md), and the
printed constraints are exact: read back, they imply just what the
variables' constraints do, no more and no less (up to the floor every
annotation gives a result: `portable`). So printed types can be trusted on
their own, by interfaces and separately checked code.

- variables equal on every axis by their constraints print as one;
- a variable in no relation and fixed on every axis prints as its atoms
  other than the default (`string @ external`), or not at all if it is the
  default, as an unwritten mode reads back as the default; any other is
  named, even if unconstrained (`'a @ 'm0 -> unit @ 'm1`);
- constraints and bounds the others imply, as read back, are left out;
- only the item's own variables are named: constraints through other
  variables (of other members of a recursive group, or a weak variable's
  current neighbours) are projected onto its own;
- a weak (not generalized) variable is named `'_m0`, as weak type variables,
  and shown with its current constraints;
- a variable only on `ptr` cells and mode arguments prints no locality, which
  no position reads; relations through it still print;
- a curried arrow's result is left out (`a -> b -> c`) when, by the closure
  of the constraints, it is exactly what that reads back as: the partial
  application holding the arguments before it (`Curried_capture`), written
  nowhere else, in no other relation, raised by nothing but what it holds,
  its `curry` as an unwritten one's. Any other (`'c <= global`, a variable
  shared with an argument) keeps its mode (`a @ 'm0 -> @('m1) b -> c`).
- a variable read back bounded from one side only (its occurrences all
  covariant, or all contravariant) by points and at most one other variable
  through `exclave` or bounds is written inline (`option['a] @ exclave('m0)`,
  `t @ (<= global)`, `-> @('m0 >= gc)`), which reads back as a fresh variable
  with just those constraints. In an interface (`print-interface`, whose
  `val`s are matched by submoding rather than by equivalence), one so written
  more than once is inline too, one bounded by its base alone is written as
  its base, and a result bounded below by the default alone is left out: each
  as general under submoding. Arguments bounding one result alike stay apart
  (`'m0 <= 'm2 and 'm1 <= 'm2`) rather than sharing a variable, their join:
  a partial application holding the first would be at least the second too.
  `print-interface` also starts a signature with
  `default %apply.Stag.Sig.const_vals` (or
  `default %apply.(Stag.Sig.modality [...])`) (see syntax.md) where that saves
  writing modalities.

A toplevel whose uses see an `external` value (its own, or of a mutable global
what it holds) shows it (`val g : string @ external`), parenthesizing an arrow
or tuple type (`val g : (int -> int) @ external`). It reads back as a binding
annotation, `let g : string @ external = ...`.

### Printed constraints

The solver's constraints between two variables' axes are each
`a <= m(b)`, `m` a monotone map from `b`'s axis to `a`'s with a left
adjoint `m*` (`m*(x) <= y` iff `x <= m(y)`). Composing the solver's maps
gives only these, up to ones relating nothing (`m*` always the least point),
each written in one form:

| Written | Map | `m*` (least to greatest point) | Where it arises |
| --- | --- | --- | --- |
| `'a <= 'b` | identity, every axis | | subsumption |
| `stage('a) <= stage('b)` (and `locality`, `provenance`) | identity, one axis | | a relation holding on only some axes |
| `meet(stage('a), portable) <= stage('b)` | `meet_with portable` | const, portable, portable | crossing: a value whose type crosses to `portable` |
| `meet(provenance('a), gc) <= provenance('b)` | `meet_with gc` | static, gc, gc | a field `@@ gc` read from a record at `'a` |
| `meet(locality('a), regional) <= locality('b)` | `borrow` | global, regional, regional | a value seen from a nested region: a parameter, a capture |
| `release(locality('a)) <= locality('b)` | `release` | global, local, local | a regional value seen from the enclosing region: a result, `exclave_` |
| `provenance('a) <= static_if_const(stage('b))` | `const_is_static` (stage to provenance: const ↦ static, else external) | static ↦ const, else portable | a `const` value is `static` |
| `stage('a) <= const_if_static(provenance('b))` | `runtime_is_gc` (provenance to stage: static ↦ const, else nonportable) | const ↦ static, else gc | a value allocated at run time is `gc` |

Besides these, `meet('a, 'b) <= 'c` (or on one axis,
`meet(stage('a), stage('b)) <= stage('c)`) bounds the meet of two variables,
which no edge expresses: the solver keeps it as is (in a scheme too) until
one side is fixed or exceeds `'c`, when it becomes an edge. It arises from
the meet of two cells' modes (`&p.*.@o`, `Offset.compose`) and is printed
exactly; a meet of more, as `meet('a, 'b, 'c) <= 'd`, reads back as
`meet('a, 'b) <= 'p and meet('p, 'c) <= 'd` with a fresh unnamed `'p`, which
the printer uses rather than naming a variable not in the type. It names
such a variable where the meets of the type's variables alone can't say
exactly what it does, or would take too many: a meet of more than 32
variables, or more than 256 for one variable on one axis (a meet of two
joins of 17 each, `'xi <= 'n`, `'yi <= 'm`, `meet('n, 'm) <= 'o`, is
17 × 17).
`ptr['a @@ meet('m, 'n)]` is sugar for a meet of two (see syntax.md).
`join` of variables is not supported.

`meet` and `release` apply `m*` on the left of `<=`; `static_if_const` and
`const_if_static` apply `m` itself on the right, naming the map rather than
its adjoint. `meet(t, c)` takes any atom `c` of `t`'s axis (meeting with the
greatest is the identity, with the least relates nothing); the printer only
uses the middle one. Functions nest: `meet(release(locality('m)), regional)`
is `borrow` after `release`, which is `borrow` again, as the printer would
write it; a constraint's left functions compose with its right ones, so
`f(a) <= g(b)` is `a <= (f ∘ g)(b)` with `f`'s map.

Each variable's own `provenance <= static_if_const(stage)` (`const` is
`static`) is never printed, and neither is a result's `portable` lower bound,
which every annotation's result has.

The printer finds the exact set as follows (`lib/types/src/mode_closure.ml`,
`mode_model.ml`, `mode_printing.ml`):

1. For each counted variable's axis `x` and each point `p` of `x` within its
   bounds, it asks the solver how far raising `x` to `p` raises every other
   axis `y` (following the constraints that hold, a generic variable's being
   those its scheme keeps). This is what the constraints imply between them:
   `y >= g(x)` for a monotone `g`, including `y = x` (`g` may be above the
   identity, as `release` is on locality).
2. Variables equal on every axis (each at least the other, with the same
   bounds) are grouped as one.
3. The written forms per pair of axes form a chain (nothing < `meet` <
   identity < `release`), so for each pair the greatest written `w` with
   `w* <= g`, raising `y` above its lower bound somewhere, is the candidate:
   with every variable's bounds, they imply exactly what the solver does.
4. Candidates are dropped, latest first, when the rest still imply them: an
   edge `x -> y` with map `w` is redundant iff propagating from `x` at each
   point of its domain without it still raises `y` to `w*(p)`. Pairs related
   on every axis (by the plain map) print as `'a <= 'b` and are reduced in the
   same pass, then bounds. The final set is checked against the solver (both
   bounds and every `g`): a printer that would print something inexact fails
   with an internal error instead.

A mode argument (`ptr[t @@ 'm]`, `cell[t, 'm]`) relates only stage and
provenance, and a locality atom in one is an error. Its variable is a mode
variable like any other: a `with` clause may bound or relate its locality, and
a plain `'m <= 'n` relates every axis. But if it is only in mode arguments, no
position reads its locality, so the printer eliminates that node: the solver's
closure composes the relations through it, which print between the nodes that
are read. A plain relation still relates the eliminated node when read back,
so the reduction keeps it as a hidden node, and a pair is printed plainly only
where the localities it relates through it are related (else per axis). Such
a variable prints as atoms only if fixed on both its axes (`ptr['a @@ const static]`), as a mode
argument's unwritten axes read back as the default; one also on an arrow, and
free there on locality, keeps its name in both places.

An arrow's side fixed to a constant (by a declaration, as a record field's
`string -> string`) prints only its atoms other than the default, as
annotations and declarations alike read unwritten axes as the default.
A declared arrow's side may instead name one of the declaration's mode
parameters (`type cmp['k, 'p : mode] = { compare : 'k @ 'p -> 'k @ 'p -> int }`):
its stage and provenance are the argument's, its locality `global`, unless
written with it (`'k @ local 'p`, as `Core.Lru`'s comparison takes local
keys of the cache's provenance). In an annotation, `@ local 'm` likewise
takes `'m`'s stage and provenance with a fixed locality; the variable's own
locality is then unread there. The parameter gets the side's variance: an
argument's is contravariant, a result's covariant; as a result is never
`const`, the parameter is then at least `portable`.

`release(locality('a)) <= locality('b)` is not a default between a
parameter and its result: most curried and higher-order functions don't have
it (the outer arrow of `first x y = x` only has `'m0 <= 'm1`, and `apply f x =
f x` relates `x` to nothing), so it would need an opt-out wherever they're
printed.

So, for example, reading a field `x : string @@ gc`:

```
type r2 = { x : string @@ gc; y : string }
let fx (r : r2) = r.x
val fx : r2 @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1)
  and meet(provenance('m0), gc) <= provenance('m1)
  and release(locality('m0)) <= locality('m1)
```

The result is `'m0` met with `gc` on provenance, and a regional record gives
a local result (`release`): it was regional in `fx`'s region, which ends.

### Annotations on uses

`(e @ m)` (or `(e : t @ m)`, on any expression) is the check-only form: it
bounds the mode of `e`, so of a variable `x` at this use, and `x` keeps its own
mode. A binding's
annotation, `let x @ m = e`, is instead the variable's mode (as in OxCaml): `e`
must be at most `m`, and uses of `x` see `m` on the axes it names (`e`'s mode
on the others), though generalisation is still decided by `e`'s own mode.
Parameters `(x @ m)` and `let mut x @ m` are likewise exact. So
`let n @ portable = 1` gives a `portable` `n`, while `let n = (one @ portable)`
leaves `n` as `const` as `one`.

For example, `let cap x = (x @ portable)` restricts `cap`'s argument to portable
values, and with `@ 'm` the use is `'m`, shared with the definition's other
annotations (`(x : t @ 'm with 'm <= portable)`).

Known limitation: annotation variable names are scoped per toplevel and per
toplevel splice's expansion, not per piece of generated code. Code values
spliced together into one expansion share them, so two pieces each naming
`'m` (or `'a`) constrain one variable.

## Locks

`Scope` keeps a stack of locks, and each entry the locks enclosing its
binding. A use crosses the locks between the two (Fitch-style, as OxCaml's
`Env` does). A splice in a quote pushes a splice lock, which cancels its quote
and the locks between them: code built in the splice is used where the splice
is, so a variable bound inside the quote crosses the closures around the
splice, while one bound outside the quote crosses none of them.

- **Closure lock** (entering a function body): the captured variable's mode
  must be at most the closure's mode.
- **Quote lock**: the variable must be `portable`, and the code is at least
  as nonportable as it. Otherwise using it is an error, unless it is
  forgotten (`forget x in ...`, see syntax.md), which makes the name a free
  variable of the quote.
  Whether it is `portable` is decided by its lower bound where it is used,
  then required: a later rise is an error. A (non-mutable) local of a type
  that crosses stage (plain data, as `int`) is `portable` whatever its
  stage, so is used directly. A variable used in its own
  definition is not decided on: a local function in its body can't be used in
  a quote there (an error), and a toplevel being checked is referred to by
  name. A local function
  in its own body is nonportable to compute with, as is a local closure
  capturing it (other than itself); so is a toplevel non-function being
  checked. A toplevel function captures nothing, so its mode is known while
  it is checked. Toplevels are referred to by symbol, so are not captured by
  closures, and mutable toplevels cross quote locks freely.
- **Toplevel splice lock** (splice outside any quote, i.e. code run at compile
  time): the variable must be `const`, since only `const` values exist at
  compile time. Not implemented yet: compile-time code may use any checked
  toplevel but a mutable one (the "runtime-only toplevel" check).

A splice of code whose context is not known yet may use any variable visible
there, so is taken to use them all, crossing their locks. It may also use any
free variable of the enclosing quote, so the closures around it are
nonportable, as is a closure around a splice providing such a variable.

This is a known loss of precision: every code value has an open context
(`.<1>.` included), so a closure in a quote containing a splice is never
`const`. In `.< fun a -> let p = fun u -> .~(.<1>.) in (p 1, p true) >.`, `p`
is not generalized. Annotating the spliced code with a closed context
(`.~(c : <int @ const>{})`) avoids it.

## Toplevels

A compiler flag, e.g. `Typecheck.create ~const_toplevels:bool`:

- **On (compiler)**: every toplevel's initializer must be `const`.
- **Off (interpreter, the default)**: any toplevel is allowed.
  Generalization is still decided by mode: functions always, other values when
  `const` (then required), and a recursive group only if all its members are
  functions. Toplevels are order independent, so initialization needs an
  order: cycles through non-functions (e.g. `let x = f 1` and `let f y = x`)
  are reported at check time (see syntax.md, Evaluation).

## Toplevels in quotes

A toplevel used in a quote is checked first, to know its mode: `portable` ones
(including `const`) are used directly at their own mode (toplevels are never
lifted into code's static data), while others are referred to by symbol: the
code reads the toplevel where it runs, so the use is nonportable, and no local
or substitution where the code is spliced can replace it. One whose checking is
underway is referred to by symbol too, and doesn't join its component. In its
own code, the use is a recursive one, of its type (so `let gen n = forget n in
.< gen n >.`, whose code type would contain itself, is an error). Elsewhere,
the use is of a type of its own, which the toplevel's is related to by
variance once it is known, as it is at a use of a finished toplevel (so
whether the toplevel was finished first changes nothing), an error being
reported at the use:

- If the quote's code is in the toplevel's component (it also uses the
  toplevel directly), the use is a recursive one, unified before the
  component is generalized.
- Otherwise the quote's component is finished first, and the use's type is
  generalized with its schemes: the schemes *await* the toplevel. Each
  instance of them has its own instance of the use, unified with an instance
  of the toplevel's scheme once it is finished, like a use of its own. Once
  the toplevel is finished, the awaiting schemes are refined in place: their
  variables are made ones of the code being checked again, the use is
  unified with an instance of the toplevel's scheme, and they are
  generalized anew. The typed code shares the variables, so it has the
  refined types too. Instances made before are unaffected: they have their
  own uses. So

  ```ocaml
  let ident x = .~(let _ = (c .<1>., c .<"s">.) in .<x>.)
  let c (y : <'a>{..'r}) = .< ident .~y >.
  ```

  gives `c` the type `<'a>{..'b} -> <'a>{..'c}`, used at `int` and `string`
  in `ident`'s splice, before `ident`'s type is known.

  An error of an instance's use is reported at the instance, with a note at
  the use in the awaiting toplevel's quote: `c .<"s">.` above is wrong if
  `ident` turns out to take an `int`, not `c`. If the awaiting toplevel's own
  use is wrong (its refinement fails), the error is reported there, once, and
  not again at each instance.

  A local generalized does the same with the uses its definition makes (by
  instances, or in quotes) of toplevels being checked: each instance of the
  local has instances of them, of its own, so
  `let f = c in (f .<1>., f .<"s">.)` is as `(c .<1>., c .<"s">.)`, in modes
  as in types. Once the code the local is in is checked, its uses are those of
  the code, refined in place like an awaiting scheme's (the local's scheme with
  them), and an error of one is reported there, once, not again at the
  local's instances. A quote's free variable is no instance of the local
  (it is provided where the code is spliced): a splice capturing the local
  is, as it would be once the toplevel is finished. The expansion of a
  splice repeats the uses its quotes and captures made, so an error of one
  of its own is shown only if no other error explains its component
  failing. As for any variable a `let` generalizes, an unknown
  layout of such a use is decided then to have pointers: a local can be
  stricter than using the toplevel directly in code that is not generalized.
- A component that is not generalized (see the value restriction) doesn't
  generalize the use either: it is unified with an instance of the
  toplevel's scheme once it is finished.

Code run at compile time while checking a toplevel
(eg. a type or declaration splice) is not of a component: toplevels it
checks that depend on ones being checked are finished with the component of
the toplevel it was checked for. Toplevels it checks that don't are finished
in components of their own, whatever happens to the code after. Code
abandoned to be checked anew (see syntax.md, Evaluation) has its uses, and
the errors reported in it, dropped; those of components it finished are
kept. A toplevel whose use in a quote turns out wrong once the toplevel used
is finished has failed, like one with an error of its own, so isn't run at
compile time. Computing with it elsewhere is
nonportable: `let z = r` in a toplevel `r` depends on is not generalized,
whichever order they are checked in. So the order of checking matters: with

```ocaml
let q = .<later>.
let later = .~(let z = q in .<1>.)
```

checking `q` checks `later`, whose splice needs `q`, which isn't checked yet:
an error. With the two swapped, `later` is checked first, so `q` is checked
during its splice, and refers to `later` by symbol.

## Toplevel splices

A splice outside any quote runs at compile time, so may only use `const`
values (the toplevel splice lock). Its value is at least the mode its code type
records (see [Code modes](#code-modes)) on every axis (uniformly with splices
inside quotes), as well as its expansion's, checked after it is generated:
`.~(.<1>.)` is `const`, `.~(.<add 1 2>.)` is not, and splicing code whose code
mode is `external` yields an `external` value even if the expansion is lifted.

## Code modes

A code type records the mode of the value of the code it types, as an arrow
records its result's: `<t @ m>{ctx}`, covariant in `m` (code giving a
`global` value may be used where code giving a `local` one is expected). A
quote's is the mode its expression is checked at, polymorphic where that is:

```
let gen (f : (unit -> ptr[int] @ 'm) @ portable) = .< f () >.
val gen : (unit -> ptr[int] @ 'm1) @ 'm0 -> <ptr[int] @ 'm3>{..'a} @ 'm2
  with portable <= 'm0 and 'm0 <= global portable gc and 'm1 <= 'm3 and gc <= 'm2
```

A mode is relative to where the code is spliced, as for the value of the
expression written there instead: `local` is local to the region the splice
is in, `const` that the value is known without running anything. So a splice
(`.~c`, in a quote or at toplevel) has at least the mode `c`'s type records,
and where a value the code embeds was made polymorphic in its mode (as `f`
above), the instance's mode is what the code type records: instantiating
`gen` with a function giving `read_only` pointers gives code of
`<ptr[int] @ read_only>`.

**Context entry modes.** Each entry of a code type's context carries two mode
positions — a read mode and a write mode: `{x : t @ r <- w}` (or `{x : mut t @ r <- w}`,
`{x : mut t <- w}`, `{x : t @ m}` where both read and write are `m`, `{x : immut t @ r}`
which has no write mode). Inside a quote, each free variable gets fresh read and
write mode variables inferred from how the quote uses it (polymorphic where
possible: e.g. `.< forget x in x.* <- 42 >.` requires `x`'s read mode to be
`writable`, `.< forget x in leak <- Some x >.` requires `x`'s read mode to be
`global`, and `.< forget x in x >.` relates `x`'s read mode to the code mode).
Reads inside closures or regions inside the quote cross those inner locks from
the read mode as for a local bound at the quote root, and assigning `x <- e`
checks `mode e <= w` (crossing inner locks for assignment). At a splice site
(implicit capture or explicit substitution), the binding or expression in scope
must satisfy `provider_mode <= r`, and if the code assigns a mutable binding,
`w <= held` (crossing any locks between the binding and the splice site, deferred
as `If_assigned` when assignment is polymorphic). Because reading and writing use
distinct mode positions, a `local` mutable variable may be assigned a `global`
value through a closure-wrapping splice (`let wrap c = .< let g _ = .~c in g () >.`),
just as in direct code. Written without `@ m` or `<- m`, an omitted mode is the
default `global nonportable gc writable`, consistent with bare `<t>{ctx}`.

Writing a value and reading it back is sound because of the binding's
`held` mode, not any constraint inside the code: `w <= held <= r` (across
locks). This relies on every provider of an assigned entry being a
`let mut` binder or a mutable toplevel; an explicit substitution
`.{x = e}` is refused for an assigned entry.

Written without a mode (`<t>{ctx}`), in an annotation or a declaration, a code
type's mode is the default of a declaration's arrow, `global nonportable gc
writable`; written `<t @ m>`, as on an arrow's side (a mode variable is
`global` in a declaration unless written with a locality). The code's value
crosses as its type does.

**`exclave_` in quotes.** A quote's root expression is not in tail position of
any function or `region_` (a code value may be spliced in any expression
position or passed to `Stag.Code.run`, where ending a region would be invalid).
Therefore `exclave_` is only permitted inside a quote in tail position of an
enclosing `fun` or `region_` within that quote (`Exclave_not_in_tail_position`
otherwise). A quote returning a local value carries `local` in its code mode
(`<t @ local>{ctx}`), and the splice site places `exclave_ .~c` in its own tail
position when returning that value to its caller's region.

`Stag.Code.run` runs closed code in a region of its own, which ends when it
returns, and at run time:

```
Stag.Code.run : <'a @ global 'm>{} -> 'a @ 'n with 'm <= 'n and nonportable <= 'n
```

- **Locality**: the code's value must be `global`: what is local to the
  code's region is gone once `run` returns. So `run .< stack_ (Box.make 1) >.`
  is an error, as is running code built from a function giving local values.
- **Stage**: `nonportable`, as the value was made at run time by the code
  (compiled at run time, with `-runtime-codegen`).
- **Provenance and access**: as the code's: running code giving a
  `read_only` pointer gives a `read_only` pointer.

This is checked where `run` is applied, statically, like any application; the
static check is the single source of truth for modes. At run time,
`check_run_code` (shared by `runtime_eval` and the JIT) elaborates the generated
code's types for lowering without re-checking modes (`Mode_rules` and mode
constraints in `Unify` are disabled). Name resolution is not changed by
disabling modes: on `Typed.Expr.t` (`runtime_eval`), `var_ref_type` and
`substitute_from_scope` reuse the static `Bound`/`Persistent`/`Free` and
`Providers` resolutions recorded in the typed tree. The JIT's decoded tree
(`Run_code.Decoded`) keeps them too: its locals are `Local` or
`Persistent_local` idents, so are resolved as the typed tree's `Bound` and
`Persistent` are. What it does not keep yet: a toplevel is a structured name,
whose resolution (`Bound`, `Persistent` or `By_symbol`) is recomputed by
`embeddable`, and an implicit splice's `Outside_quote` providers are not
serialised, so an entry without a provider falls back to whether its binder is
in the enclosing quote. Run-time lowering places allocations in generated code
on the heap (`allocations = None`), so modes are not needed there, and erased/shared
`Mono_type` snapshots of embedded closures cannot cause false run-time
rejections. Treewalk, `runtime_eval`, and the JIT therefore behave identically;
any failure reported by `check_run_code` is an internal compiler error. Before
code types and quote context entries recorded their modes, modes were
re-checked when code ran, which was both unsound and rejected valid
mode-polymorphic programs.

## Behaviour changes

- Toplevel constants like `n` resolve directly inside quotes (they are
  `const`), instead of becoming free variables filled in at the splice.
- Local closures capturing arguments, mutable locals or computed values no
  longer cross levels: using one in a quote is an error, unless its type is
  pointer-free. `forget` makes the name a free variable of the quote instead.
- Constant data is generalized, local or not; values computed by applying
  or splicing are not.
- An arrow written in an annotation without modes has the default modes
  (`global nonportable gc`), as in a declaration, rather than fresh
  variables: `(f : int -> int)` makes `f` take and return global values.
  Write `'m` to keep a side polymorphic.

## Mutable variables

A `let mut` variable has two modes: the variable's own (its identity, shared
by the code that uses it) and that of the value it holds.

- **The variable** is always `nonportable`, never `const` (`const` values are
  deeply immutable, and lifting copies them). So it crosses neither a quote
  lock nor a toplevel splice lock, and capturing it makes a closure
  `nonportable`. That join propagates through closures and data, and with
  arguments `nonportable` by default (and mode crossing by kind for plain
  data), it replaces the hand-written check that decided persistence (a closure
  that may reach a mutable local, through what it captures or parameters
  whose type may hold a function, was not persistent). Not `const`, it is
  never generalized either.
- **The value held** has a mode variable `m` fixed at the binding, as
  OxCaml's `let mutable`: `x <- e` requires `mode e ≤ m`, and reading `x` is
  at `m`. Its initializer is checked likewise, and `let mut x @ m`
  (or a mutable toplevel's `@ m`) bounds `m`. Reading is `nonportable` for
  now, as the variable is. Locality: a value local to an inner region (each function body,
  closures included, is one) must not be stored in a variable of an outer
  one. Assigning a variable from inside a closure (which may be called from a
  shorter region) needs a `global` value; reading it there sees what is
  `local` to the variable's region as `regional`, so a closure that reads a
  variable holding local values is itself local. An uncaptured variable may
  hold values local to its own region.
- **Representation** (see semantics.md): uncaptured, a stack slot; captured
  only by `local` closures, on the data stack; captured by a `gc` closure, a
  heap box, whose stores have a write barrier unless the value is `static`.

Mutable globals are referred to by their symbol, `static` whatever they hold
(so code may assign them:
`.< counter <- 1 >.` captures nothing), and hold `global` values (a global
is a GC root). They are not `const`, so compile-time code can't use them: the
toplevel splice lock, applied to the toplevels a splice reaches, replaces the
hand-written "runtime-only toplevel" check. Under `const_toplevels`, their
initializer must be `const` (static data), not the global.

Code that assigns a free variable has it as a `mut` entry of its context
(`<unit>{x : mut int}`), provided at the splice only by a mutable variable of
the splice's level. Modes don't change this: the entry is a variable of the
level the code is spliced at, never one crossing a lock, so the provider's
value mode is checked against `m` as for any assignment there.

`&x` of a `let mut` local is a `local`, `writable` pointer to its cell, and `&x`
of an immutable local is a `local`, `read_only` pointer to a cell holding its
value (requiring the value to be `global` modulo crossing, as dereferencing a
`ptr` yields `global`, and forcing any closure capturing `&x` to be `local`);
stores through pointers and arrays need `writable` on the access axis (see
[The access axis](#the-access-axis)). `&` of a part (`&p.*.f`, `&a.[i]`) is
typed as reading it from its base, so its locality, access and provenance are
the base's; the pointer's cell is the base cell's held mode met with the
fields' modalities along the path (an array element's cell is `gc`). Later: with mutation, effect purity (eg.
a `const fn` may not assign a global) starts to matter.

## Signature mode generality

A `val` is matched by relating an instance of the value's type to the `val`'s
(see syntax.md, Modules), whose mode variables are fresh, of the signature's
rank. Whether the value is as general is decided semantically on the mode graph
(`Mode.Var.Generality`, implemented in `lib/mode/src/generality.ml`), never on
printed types and without approximating meets as edges.

Before relating the signature and implementation, `Generality.take` snapshots
the non-fixed signature nodes $S$ (at the signature's `rank`) together with the
signature's constraint system $\Phi_{\text{sig}}$ reachable from $S$ (bounds,
monotone edges $lo \le m(hi)$, unresolved meets $\text{meet}(a, b) \le c$, and
unfired guarded constraints, including any internal signature nodes $I_{\text{sig}}$
such as intermediate nodes of multi-argument meets).

After relating the signature and implementation, `Generality.check` collects the
reachable implementation constraint system $\Phi_{\text{impl}}$ over:

- $S$: the taken signature nodes (none may have had its rank lowered below `rank`);
- $O$: non-fixed nodes of rank below `rank` (weak outer variables shared with
  surrounding code, e.g. a mutable binding's contents), with their own
  outer-only constraints $\Phi_{\text{outer}}$. Outer nodes always use their
  current bounds (never take-time bounds), as the generality check's soundness
  depends on constraints on outer nodes being permanent global facts, including
  those from guards that fire later;
- $I$: non-fixed internal nodes of rank at least `rank` not in $S$ (e.g. the
  cell mode created by `Ptr.at` or `Offset.compose`);
- fixed points (`lower = upper`), which are treated as constants rather than
  variables (they cannot change later, so a fixed lower-rank constant such as a
  fully annotated `let mut` imposes only its constant bound).

For every assignment $\beta$ to the unknown root layouts guarding constraints
(any layout appearing only in $\Phi_{\text{impl}}$ is set to `true` by
monotonicity, so branching is only needed for layouts in
$\Phi_{\text{sig}} \cup \Phi_{\text{outer}}$), generality holds iff:

$$\forall \alpha_S, \alpha_O.\;
  \bigl(\exists \alpha_{I_{\text{sig}}}.\; \Phi_{\text{sig}}(\beta) \land \Phi_{\text{outer}}(\beta)\bigr)
  \implies
  \bigl(\exists \alpha_I.\; \Phi_{\text{impl}}(\beta)\bigr)$$

Because every constraint is a monotone Horn inequality over finite chains
($m^*(x) \le y$ or $\min(a, b) \le c$), $\exists \alpha_I.\, \Phi_{\text{impl}}$
holds iff the least fixpoint of upward propagation does not exceed any node's
cap. Entailment is decided per target: targets whose backward cone (stopping at
universal nodes $S \cup O$) contains no meets use linear BFS, while targets
whose backward cone contains a meet use backward AND-OR proof-tree search for a
derivation in $\Phi_{\text{impl}}$ that forces the target above its cap from
assumptions on $S \cup O$ consistent with
$\Phi_{\text{sig}} \land \Phi_{\text{outer}}$ (checked in linear time by
least-fixpoint propagation). Each individual search gets its own step budget
(`max_steps = 100_000`), and guard branching is bounded
(`max_guard_vars = 16`); hitting either bound returns a conservative error
(`Budget_exceeded`), never acceptance.

### Sealing bounds

A signature's row and presence variables carry bounds too (`where`, see
syntax.md), and `Seal_bounds` (`lib/typecheck/src/seal_bounds.ml`) decides
whether the signature's written bounds $C_{\text{sig}}$ entail those the
implementation needs, $C_{\text{impl}}$, after relating the two types:

$$\forall \bar u.\; C_{\text{sig}}(\bar u) \implies \exists \bar\iota.\; C_{\text{impl}}(\bar u, \bar\iota)$$

- **Universal** $\bar u$: the signature's type, row and presence variables, and
  every variable of a lesser rank (weak variables, as of a `let mut`'s
  contents, and those of other declarations). No instance of the signature
  chooses these, so the check never binds them. Relating the types must leave
  the signature's variables distinct, unbound and of the signature's rank (a
  weak variable unified into one fails here), and no bound of a lesser-rank
  variable may reach one of them, before or after solving: that is a
  constraint with the rest of the program that the signature can't state.
- **Existential** $\bar\iota$: the unbound variables of the signature's rank
  that are not the signature's, which only the implementation's bounds reach
  (as `'b` in `..'a <= {..'b}, ..'b <= {..'c}` once only `..'a <= {..'c}` is
  written). Any choice of them is an instance of the implementation.

$C_{\text{sig}}$ is normalised once, before relating, into a closure:

- row bounds, by variable, closed under transitivity: `..'a <= {r..'b}` and
  `..'b <= {s}` compose to `..'a <= {r; s}`, with the union of their `except`
  names (minus those `r` lists), when the locks of one of the two are empty
  (both chains would apply to different entries otherwise);
- presence bounds as a Horn graph: `'p <= 'q` an edge, `Absent` below and
  `Present` above everything;
- guarded equalities `'p => t = u` and assignment constraints
  `'a => assign(...)`, by guard, applying under any presence at most the
  guard.

Then each bound of the signature's variables after relating, $b \in C_{\text{impl}}$,
is decided in turn:

- **entailed** if the closure has it: a row bound by a closed bound (`{}`), or
  one the same up to modes with at most its `except` names (an `except`
  name more only weakens it), or reflexively; a presence bound by
  reachability in the graph; an equality, either way round, or an assignment,
  under a guard at most `b`'s;
- else **solved** by most-general unification of `b` against a closure
  bound that can entail it (rows, the types of equalities, assignments'
  types, modes and locks), or, for an existential presence or row tail,
  binding it to the least it can be (`Absent`, its one lower bound, or
  the variable itself). Solving binds only existentials: it is undone if the
  universals are no longer distinct unbound variables of their ranks.
  Binding moves bounds onto other variables, so each solution restarts the
  pass (at most 1000), and a bound solved once is not solved again;
- else **not entailed**, and the value is not as general as the signature.

Solving may equate mode variables of the two bounds' entries and locks. These
are among the signature's mode nodes $S$ (`Scheme.general_modes` reaches the
modes in bounds), so `Generality.check` above rejects any equation the
signature's modes don't already imply. The order of declarations, and of
bounds, doesn't matter: the universals are fixed before checking, and an
entailed bound stays entailed as existentials are bound.

Type variables of the signature still allow any layout after (a
`'a : pointer_free` bound of the value's reaching one is a difference), as
they are still distinct variables. A type declaration's mode parameters are
checked the same way, with signature and implementation parameters elaborated
separately and related only after `Generality.take`.

## Implementation plan

Each step is a branch stacked on the previous one.

- **A. Syntax**: mode annotations (`(x @ local)`, `'a @ 'm -> 'b @ 'n`),
  `stack_`, `exclave_`, `global_` fields (now `@@ global`), the non-tail call marker. Parsed
  and printed, ignored by the typechecker.
- **B. Solver**: the `Mode` library (`lib/mode/`): the three axes, mode
  variables with bounds, edges with morphisms (`const ⇒ static`, crossing),
  reasons and errors, atomic updates, generalisation and instantiation,
  defaulting. Standalone, expect tests.
- **C. Stage axis in the typechecker**: `Env.Entry` gets a `mode` in place of
  `persistent`, `expr_type` returns a type and a mode; closure and quote
  locks (the toplevel splice lock is left for later); generalisation decided
  by `const`; the `const_toplevels` flag. Removes `may_hold_closure` and `is_allowed_at`.
- **D. Arrow modes and polymorphism**: arrows carry argument and return
  modes (a closure's mode is the mode of the arrow value); schemes keep mode variables and their constraints; mode
  annotations; printing that hides unconstrained and default modes.
- **E. Locality**: regions, inferred allocation locality, `stack_`,
  `exclave_`, the tail call rule, `global_` fields (now `@@ global`), `Unsafe.assume_global`,
  mutable variables assigned from closures holding `global` values, mode
  crossing by kind on locality, exact binding annotations.
- **F. Provenance**: `unknown` renamed `external`; deep provenance through
  blocks, pointers and closures, not through what is only evaluated; what is
  allocated at run time is `gc` unless `const`, literals and toplevel
  constants `static`; declared arrows default to `gc`; stores through
  pointers take `gc` values (through `gc` pointers, until H), mutable variables infer their held provenance;
  provenance annotations and bounds in `with`; the Go-style GC design.
- **G. `external`**: C functions at ordinary curried types, their modes
  trusted as written (unwritten ones a declaration's defaults, so they may
  produce `external` values only where their types say so; the external's own
  mode is unconstrained: a code pointer, `static` and `const` like any
  toplevel function), called through libffi by the interpreter. Only
  immediates (`int`, `bool`, `char`, `unit`) for now: other signatures,
  pointers included, are rejected.
- **H. Pointee modality**: `ptr[t @@ m]`, `m` a provenance or a mode
  variable in the type, unified exactly and generalized like arrow modes:
  stores through it take at most `m`, reads are at least `m`. `ptr[t]` is
  `@@ gc`. `Ptr.make` infers it; weak toplevel cells are fixed at the end of
  their definition (`gc` by default). Stores needn't check the pointer
  stored through (every `ptr` is to stag's memory; C's will be `cptr[t]`).
  In `with`, `'m <= 'n` is on every axis and `provenance('m) <= provenance('n)`
  on one (likewise `stage`, `locality`).
  Then one modality syntax, `t @@ m` on record fields, constructor
  arguments and `ptr`, on every axis (`global_` fields are gone): meet on
  values (a field read from a block at `b` is at most `b ⊓ m`), exact
  through storage (a cell's reads are `m`, and no longer join the
  pointer's own provenance), composing along `p.*.f`. `ptr`'s covers stage
  and provenance; its locality is always `global`. Types take mode
  parameters, `type cell['a, 'p : mode]`, applied as `cell[string, external]`
  (the declaration says which arguments are modes). Mode
  parameters (and so `ptr`'s cells) are on stage and provenance only, and a
  modality's locality is only `global`. `ptr` is declared
  `ptr['a, 'p : mode]`, with `ptr[t @@ m]` as sugar. A cell's reads are at
  least `portable` (never `const`). Record updates keep the mode parameters
  of the fields they copy.
- **I. Variance**: modes in types related by variance where a value is used
  at a type (see [Arrow modes](#arrow-modes)), mode parameters' variance
  inferred, an immutable `box['a]` (covariant, read as a part) that `list`
  is built of, so `list` is covariant. A mode variable written once and
  related to nothing prints as `_`, which reads back as a fresh variable.
- **J. Allocation locality and regions**: an allocation under `exclave_`
  has its function's (or `region_`'s) result locality, so
  `let mk x = exclave_ Box.make x` is `'a -> box['a] @ 'm`, made on the heap
  or in the caller's region as each use of the result chooses (without
  `exclave_`, a returned allocation is made on the heap, so allocating into
  the caller's region always closes the current region first; see
  [semantics.md](semantics.md#locality)); the placement of each allocation
  site (closures, partial applications, boxes, pointers, captured `let mut`
  cells) is recorded for its owner (toplevel or generalised `let`), as
  fixed or following one side of the owner's type, for the monomorphiser
  (`Typed.Program.allocations`), read once the whole component is checked; an
  interpreter in the tests (`Region_check`) follows the record, failing on
  any use after free, as an oracle. `region_ e` opens a region of its own,
  freed when it ends (its value is checked as a function's result, and
  `exclave_` ends it early). Chosen over a `with_region (fun () -> e)`
  function: a keyword needs no closure, and reads like `stack_` and
  `exclave_`. A tail call's value is returned as an `exclave_`'s is (the
  callee runs after the region has ended, so its caller's region is the
  function's caller's): `let apply f x = f x` returns what `f` does, local
  or not, and a search recursing by tail calls (`Map.find`) returns a local
  part of a local argument.
- **K. Per-component modes**: a by-value block's components each keep a mode
  (`Mode_shape`) through bindings, patterns, projections and match arms (see
  [Expression modes](#expression-modes)); used as a whole, they are joined.

## Later

- `<t @ m>{ctx}` code modes.
- Per-component modes in types, `(a @ m1) * (b @ m2)`, so a function's
  parameter or result keeps them too (today it is the whole); and through
  locks, `let mut`, annotations and record update, which use the whole.
- `cptr[t]`: pointers into C's memory, which the GC doesn't scan, holding
  only C-compatible data (pointer-free values and `cptr`s), for `external`
  signatures.
- Pointers in `external` signatures, and callbacks (`@ static` closures
  passed to C).
- A dynamic mode checker in the interpreter, as a test oracle, beyond the
  locality of allocations, which `Region_check` checks.
- Presence ordering constraints (`Absent <= Present`) are kept as bounds
  between presence variables, so are solved independently of the order they
  arise in, as are the type equalities of entries the code may use, which
  wait for the entry to be `Present`. They move into the mode solver, as a
  two point axis whose equalities are triggers (see
  [semantics.md](semantics.md#solver)).
- Effect purity, `const fn`.
