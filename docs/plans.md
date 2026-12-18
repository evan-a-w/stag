# Plans

## Current status — 15/12/2026

Completed and merged to `main` (plus `feat-modes-and-macros` work):

- **M1 (#131):** First-class modules over sized values.
- **M2 (#132, #134):** Go-style mixed layout (`repr C` unions reject conflicting
  pointer/scalar slots; standalone quote shim shares the C descriptor pool;
  `lib/runtime/gen/gen_abi.ml` centralises block ABI constants for all runtimes).
- **Read-only `&x` on immutable locals (#133):** `&x`, `&x.f`, `&x.@o`, and
  `x.@o` on immutable locals (`let`, parameters, pattern bindings, and concrete
  local modules), producing `ptr[t @@ ...] @ local read_only`.
- **M3 (#135, `cc552162`):** `unsized` first-class modules (`type t : unsized`,
  `'a : unsized` generic code, single-block inline unsized `val`/`val mut`
  package storage with unified `Ptr` slots, `&S.x` read-only/writable pointers,
  repacking preserving aliasing/sharing, `Runtime_state.Block_meta` +
  `Static_data.Word.Reloc` for `Persistent_lift`, explicit `local_lookup`
  threading, LSP & VS Code support).
- **M4 (Modular Implicits and prelude `Copy` / `Free`):** signature-indexed
  modular implicits with lexical, companion-module (head type and target
  signature), and type-parameterised `implicit module` lookup; `let implicit
  module` local bindings and `[@@implicit.fallback]` / `[@implicit.fallback]`;
  monomorphisation across Treewalk, Runtime_eval, Core_ir/LLVM, and
  `Stag.Code.run`; prelude `Free` / `Copy` (`Copy` includes `Free`;
  `val free : t @ local -> unit`, `val copy : t -> t`), `Access`-crossing
  and structural synthesis (tuples, structural records, closed polymorphic
  variants, and recursive `Box_free` / `Box_copy`), prelude `Option`/`List`/
  `Result`/`Array` instances, `Box.Deep`, `Shared.t`, `Owned.t`, `Ptr.Deep`,
  `Ptr.Shallow.Copy ['a, 'm : mode]`, `Core.Sexp` / `Core.Lru` / `Core.Map`
  implicits, AST reflection in `Stag.*`, and modular-implicit derivers
  (`Core.Sexp.derive`, `Core.Copy.derive`, `Core.Free.derive`); see
  [modular_implicits.md](modular_implicits.md).
- **Mode ergonomics (Steps 1–3):** mode-polymorphic signature simplification
  (redundant constraint reduction, curried-arrow simplification), inline mode
  variable bounds (`'m[<= global, >= portable]`, `_[>= portable]`,
  `'out[>= gc, >= stage('f, 'xs)]`), and projected joins (`stage('f, 'xs) <=
  stage('out)`, `release(locality('m0, 'm1)) <= locality('m2)`), applied across
  `stdlib/core/*.stagi`.
- **First-class Macros & Signature Splices (Steps 4–5):** full AST reflection
  for `Stag.Sig_item`, `Stag.Module_type`, `Stag.Type_expr`, and
  `Stag.Mode_expr`; signature splices (`include .~e` in `sig ... end` and
  `.stagi`); per-item `kw%apply.Path` / `kw%apply.(expr)`, block
  `include%apply`, positional `default %apply`, whole-file/whole-tail
  `%%apply`, and expression `let%apply`; `Stag.Sig` helpers (`id`,
  `default_modality`, `modality`, `const_vals`, `and_then`, `concat_map`) and
  `Core.Sexp.derive_decl`; hardcoded `Default_modality` (`default @@ m`)
  removed and all `stdlib/core/*.stagi` migrated to
  `default %apply.Stag.Sig.const_vals` (see [macros.md](macros.md)).
- **LSP & Prelude performance:** added `textDocument/declaration` (jumping from
  `.stag` definitions/uses to `.stagi` `val` declarations), fixed the $O(N!)$
  `Type_env.variances` hot spot on mutually recursive cliques via Tarjan SCC
  decomposition with per-SCC simultaneous fixpoints, and split `module Stag`
  into its own lazy prelude unit (`"Stag"`).

Remaining minor follow-ups to keep on the radar:
- `Persistent_lift` still lacks late relocation discovery through different
  interior aliases of an already persisted block.
- `Type_expr_paths.map_mty_paths_scoped` is syntax-only, so an inline
  `include S` (named module type `S`) inside a package signature cannot shadow
  outer names statically without passing the environment into package
  elaboration.
- **Reflection hygiene in derivers:** `stdlib/core/copy_free_derive.stag` and
  `stdlib/core/sexp_derive.stag` still emit string root paths (such as `".copy"`,
  `".free"`, `".Copy"`, `".Free"`, `".Core.Sexp.Sexp"`, `".Core.Sexp.encode"`,
  `".Core.Sexp.decode"`, `".Core.Sexp.decode_exn"`) rather than typed refs,
  because AST reflection does not yet provide `Stag.Module_type_ref` or
  implicit-polymorphic `Value_ref` reflection (`Stag.Code.erase` cannot quote a
  function with unresolved implicit parameters). Adding `Module_type_ref` and
  implicit-polymorphic `Value_ref` reflection will let derivers construct those
  references hygienically without string paths.
- **Prelude / `Core` check-time performance:** the $O(N!)$ `Type_env.variances`
  hot spot on mutually recursive cliques (and redundant empty-argument variance
  lookups) has been fixed via Tarjan SCC decomposition with per-SCC simultaneous
  fixpoints, and `module Stag` is now split into its own lazy prelude unit
  (`"Stag"`). Fresh CLI checks now take ~0.10s for `let x = None` /
  `Core.Int.add 1 2` and ~0.47s for `Core.List.length [1; 2]`. Pre-serialising
  the checked embedded prelude / `Core` state on disk (see Performance below,
  Stage 2) remains an optional follow-up if faster cold CLI / LSP startup is
  wanted.

Next milestones in order:

- **M5 (Coroutines + `Dyn_co` + `size_of`):** concrete coroutine frames with
  shared `Suspension_plan`, typecheck-time liveness, compiler-synthesised
  conditional `Free` and `Copy` implicit functors for `'k`, and `Runner_ops`
  using `copy` and `free` (see [incr.md](incr.md)). Milestone A (typechecking,
  plans, prelude implicits, Treewalk) and Milestone B (by-value frame layouts
  and `Stag.Layout.size_of` of frames, Runtime_eval, Core IR/LLVM and
  `Stag.Code.run` of quoted coroutines, differential tests) are in, on
  `feat/coroutines`; see [coroutines-impl.md](coroutines-impl.md).

## Roadmap

Design notes for features not started yet. Sections 1 to 3 should land in
order (places and offsets, modules, then coroutines), each building on
the ones before it, with the Go-style mixed layout (under future options)
queued between modules step 3 and step 4: step 4's unsized values and
hidden offset words, and coroutines' frames and `resume`, would otherwise
be built on the two-base model and then redone. Section 4 (running
generated code at run time) is independent of them. Names marked *(tentative)* are open.

Before more features, bug fixes and refactors that make bugs less likely
come first, in this order:

1. Bug-proneness refactors: one generality/equivalence check built on
   `Type.Iter` (replacing the scattered comparators and printed-form
   comparisons); an `Error_sink` whose errors carry a "reported" witness,
   so none are silently dropped; per-check state instead of globals; a
   typed `Module_path.t` instead of string paths.
2. *(done)* Performance quick wins: skip `guarded_implied` when no active
   dormant constraint is reachable; deduplicate `Graph.add_edge'`; build
   compiled tests at `-O0` against a cached runtime archive.
3. After functors: *(done)* `Compiled_sig.t` (section 2, "Compiled
   signatures"); one prelude pipeline; split `typecheck.ml` and
   `module_scope.ml` (begun: `Splice_subst`, `Compile_time`, `Code_scope`,
   `Toplevel_declare`, `Type_expr_paths` are out; the rest of `module_scope.ml`
   closes over its private `module_` record, so splitting it further first
   needs that record in a module of its own); merge `Abstract_layout` with the
   reaches-cell table.
4. Later: incremental `Mode_model.reduce`; an on-disk stdlib cache.

Closed code values (section 4, "Closed code values") come with step 1:
most bugs found in generated code so far trace back to its parts being
re-derived at each stage.

Equivalence so far: types elaborated separately (manifest types and `val`
types of module types) are compared by `Type_equivalence.equivalent`: each
side in turn is checked at least as general as the other, as `match_value`
checks a signature's `val` (variables still distinct, `Seal_bounds`,
`Layout_generality`, mode generality), unification undone after. An
exception's views are compared by `Type.same_ty_structurally` (records,
variants and rows by their entries; distinct nominal types by their
declarations, coinductively), since two views' types are distinct nominal
types that unification can't relate. Left:
- `match_value` shares the pieces of `Type_equivalence` but not its driver:
  it checks one direction, with subtyping (`sub_value`) and its own error
  reporting. Once errors carry the reason a check failed, both should be one
  `at_least_as_general`.
- Exception views could become `Type_equivalence` too if the view types
  were first substituted by what they stand for (declaration comparison
  becoming expansion); this needs nominal types to be expandable to their
  declarations, which they aren't (variants and records are nominal).

Signature modes (`exclave(m)`, inline bounds, `default %apply`), left after
milestone 4:
- `both : option['a] @ 'm -> option['b] @ 'm -> option['a * 'b] @
  exclave('m)` shares `'m` between the arguments, so it is less general than
  the implementation's two independent arguments, and `print-interface`
  (`Mode_printing`'s `polar`) keeps them apart: the partial application holds
  the first argument at `'m`, so it is at least the second argument's mode
  too (a `global` partial application takes no `local` second argument;
  `test_sig_modes.ml`). `Mode.Var.Generality` is right to reject it, so the
  same holds of `Option.value`, `Option.first_some` and `List.append`. Only
  classes no curry holds (a callback's result and the last argument, say)
  could be written as one, their join; none of `Option`'s are.
- An inline mode is only a function type's side's (its variable's polarity
  comes from where the side is in the type): a binding's or an expression's
  annotation (`(x : t @ exclave('m))`), a declaration's type and `with`
  constraints reject it.

## 1. Places and offsets

### Background

Mutation today goes only through stores whose destination is a place:
`x <- v` for a `let mut`, `p.* <- v` and `p.*.f.g <- v` through a pointer, and
`a.[i] <- v` into an array. `&place` (below) is implemented: see
[semantics.md](semantics.md#pointers).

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
  `Layout.addressable`. `&` of a mixed part is an error, checked when
  lowering (monomorphised) at the `&`, so not by the tree-walking
  interpreter. A fat (two-base) pointer could lift this restriction later.
- **Constructor payloads:** `Layout.addressable` allows fields inside a
  union case. Writing a valid value of a part never changes the
  discriminant, and scalars and pointers never share memory. But reading
  through a pointer into a case that is no longer current can give a scalar
  that is invalid for its type (a `bool` overlapping another case's `int`).
  **Decided:** allowed, and such reads are memory safe but give an
  unspecified value; a nested tag out of range takes the match-failure path,
  where Core IR's switch defaults are (in a freestanding build, match
  failure stays `unreachable`, by decision), and no backend assumes ranges of
  values loaded through pointers. Moot for now: `&` and offset literals go
  only through record fields (of a variable, a pointee, an array element or a
  `.@` place), never into a constructor's arguments. See
  [semantics.md](semantics.md#pointers).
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
  - The tree-walking interpreter's `pop` and `clear` leave removed elements
    in place too, so a pointer to such a slot reads the same as compiled.
  - The element's locality is the array's, so a pointer into a
    stack-allocated buffer can't outlive its region, even after a `push`
    moved the buffer to the heap.
- **Box paths:** `&b.*.f` on a `b : box[t]` is a `box`, not a `ptr`. Boxes are
  never stored to.
- **GC:** the collector finds an object by any address inside it (arena, then
  span, then object start; see [semantics.md](semantics.md#gc)). An interior
  pointer therefore keeps its object alive with no extra machinery, and
  pointers into the data stack or static data are ignored as now. A
  zero-size part's address is its value's start (`Layout.address_offset`),
  never one past the end of the object.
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

Implemented: see [semantics.md](semantics.md#offsets). Decisions taken:

- Following OxCaml's block indices, but an interior pointer is just a `ptr`
  (the GC finds objects by interior address), so there is no base-plus-index
  type.
- Literals are record fields only (`` (.`a.b) `` for structural records), with
  `&`'s contiguity rule, checked when lowering. Composition is addition.
- No deepening literal (OxCaml's `(.idx_mut(i).c)`): `Offset.compose`.
- Offsets carry the meet of their fields' modalities (`offset['s, 'a @@ m]`),
  composed exactly into `Ptr.at`'s cell: `Ptr.at`, `Box.at` and
  `Offset.compose` are ordinary functions whose signatures use meets
  (`meet(m, n)`), so partial applications are exact too.
- `place.@o` elaborates to `(Ptr.at &place o).*`, so reads, stores and `&`
  follow the `&` rules.

`mut` (place) parameters were dropped: once the mixed layout (Future options)
makes `&` work on any place, a writable `ptr` parameter at `local` mode (`f
(&x)`, `f (&r.b)`) does the same, and the mode keeps it from escaping.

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
  exactly, values match by instantiation with submoding (arguments may be
  taken at more general modes, results given at less general ones, axes a
  type crosses ignored; a `val mut` exactly), and mode signatures must be at
  least as permissive. The printed `with` constraints of mode signatures are
  exact (see [modes.md](modes.md)), so a printed type is a valid signature
  item.
- **Mutable globals:** `val mut x : t` exports `x` writable. A `let mut`
  exported by a plain `val` is read-only outside.
- **`with type t = ...`** and `with module M = ...` constraints, and
  strengthening of module aliases, as in OCaml.
- **Module aliases:** `module N = M` and `module N = M.Sub`, also as a
  signature item `module N = M`, with OCaml strengthening: `N.t` is `M.t`
  (the same identity, abstract or not).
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
- **Later:** typed `<sig ... end>` quotes. (Signature splices `include .~e`,
  `%apply` / `include%apply` / `default %apply` / `%%apply` / `let%apply`
  macros, and removal of `default @@ m` have landed; see [macros.md](macros.md).)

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
  - be passed as a local writable `ptr` (`&S.x`), once the mixed layout
    (Future options) makes it addressable.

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
  - Once the mixed layout (Future options) makes such a value addressable,
    a local writable `ptr` is the way into it: `resume (&S.co) x`. Until
    then, there is no way to resume a coroutine held in a package.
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
  val resume : ptr[(a =[y]=> r)[k]] @ local -> a -> step[y, r]
end

let module C = (val b) in resume (&C.co) x  (* needs the mixed layout *)
```

### Functors and first-class modules share a design

A functor is universal (its argument's types are known at each application,
so the body is specialised per application, like a polymorphic function's
instance) and a package is existential (its types are hidden, so code using
it compiles once, with unknown layouts). Their code generation therefore
differs, but everything above it is shared, and steps 2 and 3 are designed
together, shipping as two PRs (functors first):

- **Argument checking:** functor application and packing both match a module
  against a signature with step 1's matching.
- **A module from a signature:** a functor's parameter inside its body and
  `(val e)` are both a module whose types are fresh abstract types given by a
  signature; one mechanism builds both.
- **Results:** application substitutes the argument's paths into the result
  signature; unpacking checks that the fresh types don't escape.
- **Later:** applying a functor to an unpacked module (`F (val p)`), allowed
  when the parameter's signature marks its types `unsized`.

### Steps

1. *(1a, done)* Signatures, `module type`, sealing, `with type`/`with module`,
   `val mut`, module aliases (`module N = M`, strengthened), sealed aliases.
   *(1b, done)* `.stagi` files (files and libraries), `stag print-interface`,
   and `[%%generated]` with promotion. LSP support (hover and go-to-definition
   through interfaces). Separate checking: `stag-build build` checks a stanza
   against the libraries it uses with their sealed implementations replaced by
   stubs made from their interfaces, caching the result by what it saw (so an
   implementation-only change doesn't recheck dependents); compile-time code
   running a stubbed library falls back to the whole program. Within one
   program (and for `stag check`, `test`, `exec`, the LSP) uses of a sealed
   file see only its interface, but are checked in the same run.
   Known gaps of step 1:
   - Errors name types by canonical path (`M.I.Sub.t`, not the written
     `M.J.t`); `Hidden_by_signature` may name the canonical module.
   - Two signature modules describing one module and disagreeing on a type
     (`I : sig type t end`, `J : sig type t = int end`): the manifest wins
     (OCaml keeps two types). Where several modules describe a member,
     `sig_val`, `view` and `sig_manifest` take the first.
   - `module J : sig type t end` implemented by `module J = O`, with `O`
     outside the seal, leaves `M.J.t` as `O.t`; only a sealed alias gives a
     fresh type. Within the module defining a sealed alias, code can still
     convert between the two paths' exception arguments (as OCaml allows).
   - Reflection checks opacity only for the reflected type itself.
   - Assigning to a `val mut` from outside is checked against the held mode,
     not the signature's (sound: matching makes the signature's at most it).
   - `int @ 'm0 -> string @ 'm1` still rejects implementations relating the
     two (relaxing it needs stage crossing to `const`).
   - An implementation's curry bound doesn't depend on how local its returned
     function value is: against `int @ local -> int -> int`, an
     implementation returning a global function value is rejected (write the
     result's mode). A curried arrow whose partial application carries a mode
     (`a @ 'm0 -> @('m1) b -> c`) keeps its curry unbounded (as bare `->`
     does), while `a -> (b -> c) @ 'm1` bounds it to `regional` for a returned
     function value; `print-interface` uses `-> @(...)` for curried partial
     applications so tail calls of sealed multi-argument functions with local
     arguments need no `[@nontail]`. Reasons for a signature's fixed curry say
     "a function type fixes it".
   - Abstract types sealed by a `.stagi` or `module M : sig ... end` do not
     cross modes (locality, provenance, stage, or `read_only`) and have
     invariant parameters outside the seal under both whole-program and
     separate checking (while remaining transparent inside their own module).
   - `.stagi`: `include` items aren't counted as declared by `[%%generated]`,
     a `[%%generated]` block is rewritten only whole and must match exactly,
     `stag fmt` doesn't format `.stagi`, and semantic tokens and document
     symbols don't parse it. Separate checking is only in `stag-build build`,
     per library.
   - A module type's paths see only the module types and modules declared
     before it (as in OCaml), wherever it is expanded, so module types defined
     in terms of each other are reported as "Unbound". A module type
     is compiled once, where it is defined (`Compiled_sig.t`).
   - Within a signature, a module's or module type's signature sees only
     the modules and aliases declared before it (as in OCaml), but all of the
     signature's types; a signature's own type paths see all its items. A
     `.stagi` is elaborated in its own order and matched against the `.stag`
     as a whole. Module types are compared item by item, manifest types,
     `val` types and exception arguments up to abbreviations and renaming of
     variables (as unification decides), other items structurally.
   - A printed module type names a path a later item shadows by its
     canonical name (`M.A.t`) rather than its shortest unambiguous one; a
     shadowed prelude module is printed as its root path (`.C`), which module
     alias syntax can't write.
   - `include S include S` is an error where `S` declares a type or module
     (OCaml accepts identical ones); repeated `val`s are accepted, the last
     winning, as in OCaml.
   - Prelude units: a seal's errors (its signature's, and the module's
     mismatches with it), an alias's and a module type definition's are
     reported only by programs using something in the module (or a seal using
     the module type), in both modes.
   - An alias's target path sees modules declared after the alias:
     `module M = Core.List  module Core = struct end` says `Core.List` is
     unbound.
   - Aliases can still print expanded on some inference paths, and `Lift`
     (struct quotes) raises on signatures instead of reporting an error.
2. *(done)* Functors: `module F (X : S) ... = struct ... end`, `functor (X :
   S) -> ...`, applications (`module M = F (A) (B)`, sealed `module M : S = F
   (A)`, generative `F (struct ... end)`), applicative paths `F(A).t`, functor
   types in signatures and module types, `.stagi`/`print-interface`, across
   files. Design: a parameter is a module made of its signature's items (stub
   declarations, abstract types fresh: `Module_scope` populates it on first
   use), the mechanism `(val e)` will reuse. The body is checked once with its
   parameters abstract; each distinct application is an instance module (the
   body re-registered under the canonical name `F(A)`, its parameters aliases
   of the arguments), checked with errors muted and emitted once, so every
   backend sees ordinary monomorphic toplevels (no backend changes; the
   differential corpus covers `tests/functors.stag`). Arguments are matched
   with step 1's `match_items`, mismatches reported at the application.
   Decisions:
   - Applications to the same paths (aliases followed) are one instance:
     types, values, exceptions and mutable state are shared (OCaml re-runs the
     body per application, making fresh exceptions and state; here `F(A).E`
     must be one exception wherever written, as `F(A).t` is one type).
   - `struct ... end` arguments are generative, as OCaml: each such
     application is a fresh instance; the argument is a hidden module `M#i`,
     and print-interface shows the instance as a plain module.
   - A functor is not a module (`module A = F`, `F.x` are errors) nor a value.
   - A signature's functor item is matched as OCaml's (parameters
     contravariantly, result covariantly), by comparing compiled functor
     signatures directly (`Sig_match.match_compiled_functors`); its
     parameters' values' modes, as their signatures give them, are matched
     too. Tested in prelude units and
     through `stag-build`'s stubs (`build_functors.t`).
   - A sealed module path argument (`F (V)`, `V : T = A`) is matched through
     its seal, and is its own instance, distinct from `F (A)`.
   - A seal's view of a functor (`M1.F` with `M1 : S = Impl`) can be applied,
     in declarations and type paths: `M1.F(A)` is a view of `Impl.F(A)`
     sealed by the functor type's result, made once per view, so its abstract
     types are fresh: `M1.F(A).u` and `M2.F(A).u` (`M2 : S = Impl`) are
     distinct, and neither is `Impl.F(A).u`. The code is `Impl.F(A)`'s,
     emitted once. Re-sealing a view (`module M3 : S' = M1`) matches `S'`'s
     functor item against `M1.F`'s compiled functor signature directly
     (`Sig_match.match_compiled_functors`), so sharing constraints like
     `type u = M1.F(O).u` match, and all signature matching goes
     through seal-respecting lookups (`seen_toplevel_entry` / `resolved_seen`),
     never bypassing seals. Module-type equivalence (`equivalent_module_types`)
     compares compiled signatures semantically, binding their `Self` roots
     and functor parameters to shared binders; `with module M
     = P` strengthens abstract types and checks manifest types of `M` against
     `P` (`Compiled_sig_elab`'s eager manifest check).
   - Paths are represented structurally as `Module_path.t` (`Name | Apply |
     Struct_arg`), supporting chained applicative paths
     (`F(A).G(B).u`) and exact segment inspection (including
     `Prelude_units.unit_of_path` and `Decl_ref.root_path`). Functor
     applications in signatures (including with sibling module arguments) check
     their arguments, preserve described-view seals in `module_at`, and
     `check_declarations` loops while pending seals/views enqueue further
     applications or `with module` checks.
   - An instance is checked as its body written out for it, each parameter
     bound exactly as `module O : S' = A` would bind it there: a sealed view
     of the argument, `S'` the parameter's signature strengthened by the
     argument (OCaml's `S with type t = A.t ...`, earlier parameters
     substituted; `Module_scope.elaborate_seal` and `strengthen`). Every
     lookup through the parameter (values, modes and modalities, `val mut`,
     submodules, module aliases and functors inside the signature and their
     applications, exceptions) is the ordinary view and seal machinery's, as
     for any other sealed alias, so seals the body or the functor's result put
     around the parameter (`module VX : S2 = X`, `sig module M : S2 end` with
     `module M = X`) compose as nested views. A parameter is
     `is_strengthened`, as are the modules of its view: its types,
     constructors and fields are its target's (`through_strengthened`
     resolves a member found through one to its target's), so its types are
     the argument's without seal equations, while its values keep the
     signature's types and modes. Applying a functor to a strengthened view
     names the instance by its target (`instance_arg`): `Pair(O)` in
     `F(A)` is `Pair(A)`. An instance's parameters are in their own table
     (`Module_scope.instance.params`), not among its members: a name
     written within the instance finds them (`find_scope`), and resolved
     paths reach them (`find_sub`), but a path from outside does not
     (`M.O` is unbound outside `M = F(A)`), and they are not in its
     signature, nor matched as seals (the application matches them).
   - The functor's generic body sees each parameter as a module declared
     from its compiled signature (`Module_scope.populate_declared`): values,
     submodules' values and `val mut` cells are declared by the signature's
     types, with their constraints and modalities
     (`Toplevel_binding.declared`, `Mode_rules.Toplevel.declared`). A functor
     declared by a signature (`Module_scope.functor_.compiled`) instantiates
     to its compiled result with the parameters and itself substituted, so
     its instances are typed too.
   - Instances are cached per functor and canonical arguments, but every
     application checks its argument against the parameter's signature as
     seen from its own site (`instantiate` and `view_instance` enqueue the
     application check even for a cached instance): an instance made where
     the functor was seen with a weaker parameter signature (inside its
     sealed module) doesn't let a later application outside skip the
     stricter one.
   - Uses of an instance's value see the instance's own entry, the
     single source of truth: its types, modes, weak type and mode variables
     and the constraints guarded by them are the instance's, so a use of one
     instance constrains only it (storing a local pointer in an instance's
     weak `let mut` cell is rejected as without the functor), and
     `F(A).h "str"` is rejected when `F`'s `h = O.g` and `O.g : O.t -> O.t`,
     even if `A.g : 'a -> 'a`. A value's type through an instance prints in
     the argument's types (`val y : A.t`). Codegen still monomorphises the
     body for the arguments. Guard rail: an error in an instance's code (muted,
     as its functor's body reports it) when the program otherwise has none is
     an internal error, as the body and the application checking imply the
     instance does. Warnings of an instance's code are muted too (its body
     warns), as an instance can warn where the body doesn't (an exception arm
     unused when two parameters are given one module).
   - A functor body's splices (declaration, type and expression splices) are
     evaluated in the body, where the parameters are their signatures
     (abstract types abstract), and again in each instance, as ordinary code
     of the instance (type splices are cached per module,
     `Type_env.evaluate_splice`). What a splice can observe at compile time
     is made the same in both by construction, so the expansions agree up to
     the instance's names, and the guard rail catches a divergence:
     - Reflection (`Stag.Type.decl`/`expr`, type splices, `reflect`) in an
       instance sees a parameter's types through the parameter's signature,
       not strengthened: a type reached through the parameter from within
       the instance is named by the parameter (`F(A).O.t`,
       `Module_scope.find_type`), which typing resolves to the argument's
       (`Module_scope.through_param`) and reflection reflects as the body's
       parameter's (`Type_env.reflect`), its names the instance's. Manifest
       types written in the signature stay visible, as in the body. Outside
       the instance, its parameter's types are the arguments' (`M.P.t` with
       `module P = O` in the body, and `M.u`'s `U of O.t`, reflect `A.t`).
     - Seals in the body are viewed from the instance's own modules as from
       the body's: a sealed submodule `N` sees its own `t`. An instance's
       code sees its arguments as its application did, not through seals
       of modules strictly enclosing an argument when the application itself
       originated inside that seal (`Module_scope.seals_on` with
       `arg_from_within`): `H (struct ... end)` inside `N : sig end`. Direct
       written accesses outside parameters (`~direct:true`, e.g. `Secret.x`,
       `Secret.Pub.x`, `N3.K.id`) and applications made outside the seal
       always cross the seal.
     - A parameter's values can't be used at compile time, directly, through a
       body's toplevel that may use one when run (`let k = O.n`, `let h () =
       O.n`, a submodule's or an instance's toplevel applied to the
       parameter), or via `Stag.Code.run` in a functor splice (both `Treewalk`
       and `Runtime_eval` re-check `Stag.Code.run` at `level <= -1` via
       `set_check_code`, and uses through enclosing instance parameters are
       rejected without evaluating the argument): `Compile_time_use_of_param`,
       at the splice, found as mutable toplevels are
       (`Toplevel_binding.Runtime_only` and `compile_time_viewpoints`).
       `Stag.Code.erase` preserves ref views (`Decl_name.View.t`) so
       `.~(Stag.Code.erase M.c)` respects seals and parameter signatures.
     - Paths from reflection are code that means the reflected declaration
       where the splice is (so `Core.Sexp.derive` works in a functor's body
       and on instances' types outside it), and are the same in the body
       and its instances (`Reflector.type_path`): within either, a name is
       first made body-relative (`Module_scope.body_relative`: an
       instance's members as its functor's, arguments within applications
       as the parameters, innermost instance first), then made a root path
       (`Decl_ref.root_path`): `.T.F.u`, `.T.F.O.t`, `.T.G(.T.F.O).g`.
       A generated path reaching `F` resolves, within the body or an
       instance of it, to the innermost such module
       (`Module_scope.enclosing_of_functor`; only for root paths: source
       writing `F.x` in `F` is still `Functor_as_module`). Outside, an
       instance's member is named by its application, its arguments from
       the root (`F(.A).u`; a `struct` argument by its hidden module,
       `F(.P#1).u`, which a generated path may name only as the argument
       of that functor at that position, so it shows no more than the
       instance does: `Struct_argument_named`). Generated paths may apply
       functors, making instances no source wrote (`.G(.B).g`).
       Reflection in an instance reflects the body-relative name from the
       body's corresponding module and renames the result back
       (`Module_scope.in_body`, `Type_env.reflect`), so declarations
       reflect the same too.
     - Backstop (`Splice_agreement`): each splice's expansion in an
       instance (declarations, type definitions, type, expression and
       typed-code splices, and splices those generate), its resolved names
       made body-relative (arguments as parameters), is compared with the
       body's, matched by module, location and the splice's code; a
       difference is `Splice_differs_in_instance` at the splice, reported
       even from the instance, and an instance expansion with no body
       expansion is an internal error. Known source (false positives, a
       rejection, not unsound): an instance names a module by its
       argument, not by how it was reached. Within `F (A)`, `G (A)` and
       `G (O)` (so `G(O).X.t` and `A.t`) are the same module, and within
       `F(B).H(B)` `G(B)` is both the body's `G (O)` and `G (P)`: a
       reflected path or declaration there can't be the body's. Fixing it
       means names recording the parameter an argument was reached by.
     Known differences: a splice's side effects (printing) happen once per
     instance and once in the body. Canonical names a printed value shows
     are the instance's (`F(A).K`); `Stag.*_ref.name` is the short name, the
     same. A
     functor matched against a signature's functor item is instantiated
     hidden, its declaration splices expanded
     (`Module_scope.force_includes`).
   - Applying a functor within an instance of it (lexically, or through the
     instances it was applied from) to arguments made from that instance's
     members is part of an unbounded recursion (`module G = F (P)` with `P`
     made from `O`, `F (struct type t = O.t end)`, `F(F(O)).u`): the instance
     is made, so type paths through it work, but its body isn't checked or
     emitted, nor its applications made. A use of one of its values from code
     that runs (in no functor) is "functor instantiated infinitely"; code
     that doesn't run (a functor's body) sees it as the functor's value, its
     types renamed to the instance's (`Type.rename_cons`). Also cut:
     an application of the functor to an argument that depends on an enclosing
     instance's parameter (tracked via `arg_params` / `through_params`) and
     strictly contains an argument of that enclosing instance as a subterm
     (`module W = Pair (O)  module R = F (W)`, alternating between several
     functors); constant-argument applications (`module P = Pair (A)  module R
     = F (P)`) are not cut regardless of declaration order. A cut
     instance passed as an argument whose signature has values is reported
     once, at the application (`Functor_argument_cut`), also when the
     application is made by an instance's code (otherwise unchecked); one
     bound under a seal whose signature has values (`module Rv : T = R`), once,
     at the binding, and uses through that seal are not reported again. An
     instance applied to a module of a functor's body (`module N : S = ...
     module R = F (N)` in `F`) has no path naming it: its seals are matched
     without one, as the body's.
   - Backstop: an instance made by code nested in more than 100 instances
     (`max_instance_depth`) is reported "functor applications nested too
     deeply" at the application, and made empty: `type u = F(Pair(O)).u`
     would otherwise expand without bound.
   - An instance's code sees a sealed argument through its seal (`F (V)`,
     `V : T = A`, sees `X.v : V.t`). Applications made by an instance's code
     are not matched against their parameters again: the functor body's check
     covers them.
   - Each instance has its own weak variables, type and mode. The functor's
     printed interface keeps `'_a`.
   - Prelude units: an instance a program makes of a prelude functor (to its
     own modules, `struct ... end`, or prelude modules the prelude didn't
     apply it to) is the program's: kept in the program's state (beside the
     shared module tree, by the path of the module it is in), declared and
     emitted with the program, and dropped after it, so programs checked in
     one process each make their own. Instances the prelude makes itself are
     made before it is split, and shared: a program's application the prelude
     made finds the prelude's (its unit imported first), so its types are the
     prelude's. Likewise what a unit's check makes in the shared tree (the
     hidden functors of signatures' functor items, and instances matching
     them) is that check's own (explicit immutable `Module_scope.Layer.t` via
     `create_layer` / `in_layer`, with no global ref), declared in its
     environment and left out of the unit's types; numbered within their
     module, they are named alike however the prelude is split. Hidden
     functors of signatures are seen through their module's seal.
   - The prelude's names print as written, arguments of functor
     applications included (`Core.Functors.Box(Core.Functors.Int_ord).t`).
   - Initialization cycles found in an instance (`module R = F (A)  let v =
     R.v`) are reported even though its other errors are muted, once per
     location.
   - Seals inside a functor's body can name the parameter (its parameters are
     marked before the body is registered); instances' sealed types are
     abstract and per instance.
   - `F(A).v` in an expression reports that a value path can't apply a
     functor (bind the instance with `module M = F(A)`).
   Known gaps of step 2:
   - A functor body's typed-code splice whose code embeds locals of the
     compile-time code is compared with its instances' by the locals' values
     (`Interpreter.Value.same`): immutable data structurally, the names it
     holds (constructors, record types, exceptions, types and refs)
     body-relative as `Splice_agreement`'s other names, and functions,
     pointers and arrays only by identity (quotes can't embed pointers). So one
     embedding a function the body and the instance each make is rejected
     once the functor is applied (`Splice_differs_in_instance`), even if
     every instance would agree; Runtime_eval has no value of a local
     function or of a polymorphic local (even immutable data, `[]`) to compare
     at all (`Splice_incomparable_in_instance`), even of a toplevel function.
   - Struct quotes can't hold functors.
   - Arguments must be module paths or `struct ... end` (no `F (G (A))`
     arguments in declarations, though `F(G(A)).t` paths work).
   - Every instance's body is rechecked per application (errors muted), so
     checking cost grows with the number of distinct instances.
3. *(done, #131)* First-class modules over sized values: packing, `(val e)`,
   `let module`, the escape check, and the monomorphic-values rule. Treewalk,
   Runtime_eval, Core IR and LLVM, with differential tests.
4. *(done, #135)* `unsized`, inline unsized values in packages in a single block
   (post-M2 mixed layout, unified `Ptr` slots with `Layout.address_offset` for
   zero-sized payloads), `'a : unsized` generic code, and access through `ptr`s
   (`&S.x`, `read_only` for `val`, `writable` for `val mut`).
5. *(M4)* Modular implicits and prelude `Free` / `Copy` (`free` / `copy`, see
   [modular_implicits.md](modular_implicits.md)), before coroutines so
   stateful coroutine frames get type-directed cloning and cleanup from the start.
   - Structural Sexp defaults use conditional local `[@implicit.fallback]`
     bindings (and non-implicit helper modules for structural aliases so
     multiple aliases to the same structural type in one module do not collide).
     The checker shares matching evidence, but the untyped expansion still prints
     a candidate for every occurrence. To shrink these expansions, consider
     a typed generator hook invoked on missing obligations; do not compare
     reflected type names.
   - Derivers still emit string root paths (e.g. `".copy"`, `".Core.Sexp.Sexp"`)
     until `Stag.Module_type_ref` and implicit-polymorphic `Value_ref`
     reflection exist (tracked above under remaining follow-ups).
6. *(M5)* `DYN_CO`, alongside section 3 (coroutines).

Doesn't replace: section 1 (a prerequisite), `Unsafe.transmute`
(reinterpreting a layout is separate), the coroutine `'k` and lambda sets
(static identity, unboxed), or section 4 (but they fit together: running a
struct quote could give a package).

### Compiled signatures

*(Done.)* A module type is compiled once, where it is defined, into a
`Compiled_sig.t` (`Compiled_sig_elab`): `sig`, paths, `with type` and
`with module`, `include` and functor types by one code path. Items are
elaborated declarations (types as `Type.ty`, `val`s as schemes with their
modes, `where` bounds and layouts, exceptions, nested modules and module
types, functors as their compiled parameters and result), named relative to
a dedicated `Self` root of `Module_path.t`, so nothing of the enclosing scope
is captured and nothing is substituted by name. Each module type's errors
are reported once, at its definition, and uses meeting them are explained by
the stored witness (`Compiled_sig.Dropped`, `Program_env.failed_seal_witness`).

What uses it:

- Seals and views: a sealed module's seal and a view's members come from the
  instantiated compiled signature, declared per viewing check
  (`Module_scope.register_compiled_sig`, `hooks.declare_item`); prelude units
  no longer iterate views when split.
- Functor parameters and signature functor items: declared modules
  (`Module_scope.declared`, `populate_declared`), populated from the compiled
  parameter signature when first opened. A signature's functor item is matched
  by comparing compiled functor signatures directly (parameters
  contravariantly, Decision 3: `Sig_match.match_compiled_functors`), with no
  hidden modules (`Sig_stub` is gone from `Module_path.t` and the wire format).
- `.stagi` separate checking: `Interface_stub.declare` makes a library module
  (or file) a declared module of its interface's compiled signature, so
  everything a module type expresses (`include`, `with module`, qualified
  module type paths, functors) is stubbable. Its values are declared
  (`Program_env.declare_compiled_val`) without code, runtime-only
  (`Toplevel_binding.Runtime_only.Interface_stub`): a compile-time use of one,
  or of a toplevel that may use one, is
  `Compile_time_use_of_interface_stub`, on which `stag-build` falls back to
  checking the whole program (`Interface_stub.is_error`). The stub is a
  `Sealed_module` whose body is `Interface_stub` (not `Struct`), which no
  source can write.
- Printing a module type prints the compiled signature.

The syntax a functor and a seal are written with (`Written_seal`, the
functor record's `params`/`result`) stays as the compiler's input. The perf
guard is `lib/driver/test/test_seal_review_round9.ml`, and the review cases
are in `lib/driver/test/module_type_cases/` (`test_module_type_cases.ml`).

Each submodule, module type and module alias of a signature is elaborated
once, when first needed (by an `include`, an alias or in order), seeing the
signature's types. Its types are declared in order, after its `include`s
are expanded (so a type sees the types a later `include` adds), except that
when what an `include` or alias elaborates looks up one of them, those before
the `include` are declared then (`Type_env.declaring_on_demand`): a type
declared after the `include` is unbound there, as in OCaml.

## 3. Coroutines

### Type

```ocaml
(a =[y]=> r)['k]
  a  : what each resume passes in
  y  : what a yield hands out
  r  : what the body returns at the end
  'k : which coroutine, i.e. its frame layout

type step['y, 'r] = Yield of 'y | Return of 'r

module type Coroutine = sig
  type t
  type arg
  type yield
  type ret
  val resume : ptr[t] @ local -> arg -> step[yield, ret]
end

val resume : {C : Coroutine} -> ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]
```

- **Unboxed:** the value is the frame itself, by value. `'k` is part of the
  type because frames differ per literal. It is an ordinary type argument, so
  a record holding a coroutine is parametric in it
  (`type t['k] = { gen : (unit =[int]=> unit)['k] }`).
- **Modular-implicit protocol (`Coroutine` & unboxed `Callable`/`Fn_mut`):**
  - Instead of restricting `resume` and `yield_from` to compiler-generated
    `(a =[y]=> r)['k]` frames alone, `Coroutine` is a prelude implicit module
    type. Each coroutine literal `(a =[y]=> r)['k]` receives a
    compiler-synthesised `Coroutine` implicit instance (alongside its
    synthesised `Free` and `Copy` instances), and unboxed closures
    `(a =[b]=> never)['k]` / `a => b` likewise receive a `Callable` / `Fn_mut`
    implicit instance returning `b` directly without `step`.
  - User-defined types can implement `Coroutine` (or `Callable`/`Fn_mut`) and
    be resumed with the exact same `resume (&c) x` and `yield_from c a` syntax,
    statically monomorphised with zero allocation or vtable overhead.
  - **Motivating combinator (`Fuse`):** a user type taking two coroutine type
    parameters merges/chains/interleaves two coroutines:
    ```ocaml
    type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

    implicit module Fuse_co
        {A : Coroutine}
        {B : Coroutine with type arg = A.arg and type yield = A.yield}
      : Coroutine
        with type t = fuse[A.t, B.t]
         and type arg = A.arg
         and type yield = A.yield
         and type ret = B.ret
    = struct
      (* resume (&p.a) x via field place/offset, then switch to (&p.b) *)
      ...
    end
    ```
  - **Design points for Milestone 5:**
    1. *Associated-type propagation:* resolving `{C : Coroutine}` from `C.t`
       must cleanly determine `C.arg`, `C.yield`, and `C.ret` through nested
       parameterised instances like `Fuse_co {A} {B}`.
    2. *Mode polymorphism:* coroutine/closure signatures may vary in
       argument/return locality or portability (using `['m : mode]` parameters
       on `implicit module`s where needed).
    3. *Unboxed call syntax:* decide whether ordinary application `f x` falls
       back to `{F : Fn}` / `{F : Fn_mut}` when `f` is not a `->` arrow, or
       uses an explicit `call` / operator to keep `->` inference unambiguous.
- **Identity:** each literal gets a fresh nominal `'k`, parameterised by its
  captured type instantiations. Keep this identity in monomorphisation keys:
  two literals with identical frame layouts are still different types.
  - **Initially:** unifying two different `'k`s is an error, as with Rust's
    closure types. Pack into a first-class module (section 2) to mix them.
  - **Later:** unify into a lambda set (a tagged union of the frames), as in
    Roc.
  - **Open:** whether the initial restriction is acceptable.
- **Polymorphism:** a function over `(a =[y]=> r)['k]` generalises `'k` and is
  monomorphised per instance (Rust's `F: FnMut`).
- **Resuming:** `resume` takes its coroutine through a local writable `ptr`
  (`resume (&c) x`), which needs the mixed layout (Future options), as a
  frame mixes scalars and pointers.

### Literals and `yield`

```ocaml
fun x => body           (* a coroutine; body : r *)
yield e                 (* e : y; evaluates to the next resume's a *)
```

- The first `resume`'s argument binds `x`. Later arguments are what `yield`
  returns.
- `yield` belongs to the nearest enclosing `=>`. Inside a nested `->` it is an
  error.
- **Local yielding helpers:** permit saturated, non-escaping local `let`
  functions as control flow within the coroutine. Recursive edges must be
  tail jumps with parallel argument transfer and may not accumulate handlers.
  Reject non-tail recursion and escaping yielding helpers. Ordinary nested
  `->` functions remain a boundary.
- Independent helpers are themselves coroutines. The caller forwards their
  values with `yield_from c a`, built-in sugar implemented with `yield`:
  ```ocaml
  (* yield_from c a, inside a coroutine of yield type y *)
  let mut c = c in
  let mut a = a in
  loop
    match resume (&c) a with
    | Yield y -> a <- yield y
    | Return r -> break r
  ```
  - `a` is the sub-coroutine's first argument (it binds its `x`), written
    explicitly; later ones are what the outer coroutine is resumed with.
  - Its type is `{C : Coroutine} -> C.t -> C.arg -> C.ret`, where `C.arg` and
    `C.yield` match the enclosing coroutine's resume and yield types (so
    `yield_from` works uniformly on both compiler frames `(a =[y]=> r)['k]`
    and user-defined `Coroutine` combinators such as `fuse['a, 'b]`).
  - Like `yield`, it belongs to the nearest enclosing `=>` and is an error
    inside a nested `->`. It can't be a library function, as only the
    coroutine's own body can yield.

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

- **Copying and freeing:** coroutines remain plain bit-copyable values by
  default (copying the frame state by value). For frames holding heap-backed
  mutable state (arrays, `Lru`, CoW tables, manual/external resources)
  alongside shared handles (`Incr.t`), the compiler synthesises conditional
  `FREE` and `COPY` (`include FREE`) implicit functors for `'k` (see
  [modular_implicits.md](modular_implicits.md)): GC-managed values have a
  no-op `free`, concrete live types resolve at the literal's definition site,
  generic live types become `{F : FREE}` / `{C : COPY}` parameters, captured
  `let mut` cells disqualify `COPY`, and `Suspension_plan` lowers `copy_k` and
  `free_k` by switching on the frame state (`Running` is a runtime error;
  `Done` copies nothing / is a no-op).
  Frame-local values, including a suspended `yield_from` child, copy/free
  recursively. Copying never replays the body.
- **Exceptions:** preserve lexical handlers across suspension. A handler
  protects its scrutinee, not its arms. An exception escaping the body sets
  the frame to `Done` before propagating to the caller.
- **No `local` values across a yield:**
  - Each resume is a region, and a `yield` ends it.
  - A value `local` to the body cannot be live across a `yield`, so frames
    never point into themselves and no `Pin` is needed.
  - The data stack is popped at each suspension anyway.
  - `&x` of a frame variable is therefore `local`, and can't be live across a
    `yield` either.
- **Reentrancy:** the frame's state has a `Running` value. Resuming a running
  coroutine (through an alias, while its own body runs) is a runtime error.
- **Recursion:** a frame containing its own type has infinite size. It is an
  error unless it goes through a `box`/`ptr`, as for recursive types.
  - Frame layouts are only known after lowering (liveness at each `yield`), so
    this check runs there, not at declaration time.
- **Tail calls:** a call in tail position of a coroutine body is not a tail
  call, as its result is wrapped in `Return` and the state set to done.
- **Erasure:** a first-class module of signature `DYN_CO` (section 2).
  Without modules,
  `let mut c = co in fun x -> resume (&c) x` erases into a boxed `->`
  closure (`&c` of a frame needs the mixed layout).
- **Staging:** what a frame captures follows the closure rules on the stage
  axis. Quoting a coroutine literal is like quoting a `fun`.

### Implementation

- **Typechecker:** the `=>` type, fresh `'k` per literal, `yield` typing,
  `never`, and the `=>>` sugar.
- **One shared suspension transform** over checked `Typed.Expr`, before
  `runtime_eval` performs closure conversion. A Core IR pass alone would
  miss the interpreters. Build a typed `Suspension_plan` in `stag_eval`:
  blocks with parameters, branches, jumps, exceptional successors,
  `Suspend` and `Return`. Split only contexts that can suspend; leave ordinary
  expressions to the existing evaluators. Preserve evaluation order.
- **Liveness:** include intermediate results and handler inputs, not just
  named variables. Use the same live sets to check for `local` values across
  suspension and to select frame fields. Save handler identities and inputs,
  not native stack records. Plan quoted bodies at their executing stage after
  splice settlement, freshening and rechecking.
- **Treewalk:** save immutable `(block, live payload)` states and reconstruct
  working bindings on resume. Neither an aliased environment nor a one-shot
  OCaml effect continuation supports independently resuming two copies.
- **Runtime evaluator, Core IR and LLVM:** specialise the same plan to
  `Compiled` blocks. Form a by-value union of live payloads with `Start`,
  `Done` and `Running` states, then dispatch `resume` by state. Register the
  concrete frame shape before layout-dependent lowering, not in LLVM.
- **Unsized modules and `size_of`:** a concrete `'k` awaiting lowering is
  sized; an unpacked abstract `k : unsized` is not. Compute `frame_bytes`
  in the concrete operations module before erasure. Fold `Stag.Layout.size_of`
  to the allocation layout's `bytes` (including padding, excluding a box
  header), never a separate estimate of live field sizes.
- **Tests:** generators, futures (an `await` as a yield loop), `=>>`
  closures, copying, resume after `Return`, reentrancy, `local` across a
  `yield` rejected, recursive frames rejected, and differential tests between
  treewalk, runtime evaluator, native execution and `Code.run`. Fork twice
  from one snapshot with different inputs, including inside `yield_from`
  and protected expressions. Check bounded storage for deep helper loops.

Milestones A (typechecking, plans, prelude implicits, Treewalk) and B (frame
layouts, Runtime_eval, Core IR/LLVM, `Stag.Code.run`) are in; see
[coroutines-impl.md](coroutines-impl.md). Known gaps they leave:

- A resume is a direct call where the frame's type names its literal and the
  literal resumes by type (`Lower.resume_by_type`), and otherwise an indirect
  call through the resume function the frame stores (its first word): an
  erased (`unsized`) frame, a literal with polymorphic (`Static`) captures,
  one whose code depends on type or mode variables its frame's arguments
  don't take (`Frames.mark_resumed_through_frame`; this includes a literal resuming
  a frame of its own enclosing function, at that function's generalised
  result modes), and copies of literals in code
  (`Frames.record_copy`, as a copy's splices may differ). The first word is
  still written where nothing reads it; LLVM could drop it. A literal whose
  code depends on enclosing type variables could take them as frame arguments
  instead (frame arguments carrying modes too, changing what its signature can
  seal it as), and a copy whose
  splices are settled the same could keep resuming by type.
- A frame stores every value it holds in each case of its state union, so its
  size is the largest of its start and its suspensions; values live across
  several suspensions are stored in each (no shared prefix).
- A copy of a literal in code is checked as the literal (`Source.Expr`'s
  `Coroutine.literal`), keeping the literal's frame declaration
  (`Frames.record_copy`). A copy whose spliced code refers to locals of the
  code around it holds more than the literal does, and is rejected
  (`Coroutine_copy_mismatch`), where it should be a literal of its own with
  types renamed to it.
- `free` of a frame takes it by value (`Free.free : t @ local -> unit`), so it
  can't leave the frame `Done`: freeing a frame twice frees what it holds
  twice, as freeing any value twice does.
- `Type_match` matches frames by `Frame_id` and arity only; a scheme's literal
  frame against an instance's sealed one binds nothing (the layout then fails
  as unresolved, not silently).
- `Stag.Code.erase` of a coroutine at run time (in `stag_quote.c`) is only
  exercised through code that is later run, not by a test of its output.
- A first-class module's signature cannot seal frames with an ability
  (`[_ : Copy]`, `[_ : Free]`; `[_]` is fine): packing is refused
  (`Package_sealed_frame`), as a package would have to carry each packed
  module's frame instances. A module can still export
  a copying function, or pack the frame with its `Copy` as a first-class
  module.
- A frame occurring twice in a value's type prints as two `[_]` in an
  interface, which read back as two distinct sealed frames: an interface can't
  say that they are one. Named frame wildcards (all occurrences of one name in
  a `val` sealing one frame) would let the printer round-trip it.
- Packing a first-class module infers an abstract type the module does not
  define from its values (`Local_module.Sig_type.Inferred`), separately from
  `Sig_match`'s inference for a named ascription
  (`Frame_seal.Abstract_types`). They differ on purpose: a package is a value,
  whose existential may mention the enclosing function's type variables (a
  `{C : Copy with type t = ...['k]}` parameter's `'k`), while an ascription's
  witness must be closed over its own parameters. What they share is relating
  the module's values to the signature's.

### Copying frames: remaining gaps

- A frame sealed `[_ : Copy]` (or `[_ : Free]`) is copied by its exported
  instance: a `Frame_template`, a toplevel owned by the module whose
  implementation gives the frame (`Frames.Sealed.owner`), made on first use
  (`Program_env.frame_instances`), `$frameN_copy {A_i : Copy with type t =
  'a_i} (x : $frameN['a..])`. Its type is the signature's; `$frameN` (an alias
  of the implementation's frame) is declared lazily (`Type_env.declare_later`)
  when the body is checked, which matches the seal. Each use specialises it for
  the instances of what the frame is over (`Implicit_synth.frame_instance`),
  inline for local ones. Seals are matched on demand
  (`Program_env.match_frame_seal`): a sealing module, a functor instance
  (`F(M)`, application by application, its parameters substituted), or a
  functor parameter, once all of the module's values are inferred (counted per
  module, `Module_scope.values_inferred`; whether a path is sealed is asked of
  the module scopes, `Module_scope.has_sealed_submodule`); a sealed
  frame's id is always the user-visible path's (`Compiled_sig.instantiate_top_at`,
  `frames_at`). A frame of a module known by its interface only
  (`Interface_stub`) has declared instances of the signature's types, without
  code (`Frame_template.create_interface`), so checking against an interface
  agrees with checking the whole program.
  Within the recursive component that defines the sealed frame, before its
  seal can be matched, a use is a hole of the instance's fixed type (`copy :
  frame -> frame`, `free : frame @ local -> unit`), filled (static or inline)
  once the component is inferred, before it is emitted (`Scc_frame` deferred
  instances): nothing flows back into the generalised types.
  `Implicit_synth.frame_not_ready` remains only for a use with no component
  being inferred, which checking never makes.
- `yield_from` of a hand-written `Coroutine` resolves the instance where it is
  written (`coroutine_resume`). A static instance is called directly (no slot);
  a local one (`let implicit module`) made of what the coroutine captures from
  outside only is held by reference (`Frame_decl.Held.Storage.Instance`):
  copies of the frame share it and none frees it, which is sound as packages
  and closures are GC-allocated. One bound inside the coroutine may close over
  the frame's own state, which copies must not share: it is made anew at each
  resume from what the frame holds when that is effect free, else held as any
  other value (so the frame is copyable only if it is).
- A dependency's code specialised for a dependent's types is checked from the
  dependency's module as the dependent views it
  (`Module_scope.with_viewer_of ~viewer:scope`), so it reaches the dependent's
  modules and their seals; `Module_scope.type_visibility` raises for a module
  it can't reach.
- A frame holds its captures until it is freed, in every state: `Done` holds
  them too (`Frame_decl.cases`), so freeing a frame that returned, or that an
  exception left, frees them. By convention, a body doesn't free, return,
  yield or store a capture with a non-trivial `Free` (it hands out `copy t`):
  nothing checks it. The future design is docs/uniqueness.md's design B (a
  coherent implicit `Drop`, move-only types, scoped borrows), for when Stag
  gets real resource types; the convention holds until then.
- A coroutine literal in a function with implicit parameters holds every
  `val` of each parameter (without type variables of its own), whether it
  uses it or not, so that every specialisation's frame is laid out alike
  (coroutines-impl.md): a static specialisation pays a word or two per value
  and a store at each literal. Holding only what the literal uses would need
  the set to be the same in every check, which the code's references don't
  give (a static instance's value is a toplevel, not a capture): a redesign
  would record, while checking the body, which parameter values are reached
  through the parameter, the same in every check.
- A frame whose literal holds, by value, a value of an implicit parameter's
  abstract type (`{C : Copy}` without `with type t = 'a`, holding a `C.t`)
  can't be sealed: its type would need to name the parameter's type, which
  the signature can't (unify's escape check of the parameter's `#self`
  rejects it), so it is `Sealed_frame_holds_instance_type`, suggesting to
  name the type (`with type t = 'a`) or not seal the frame. Unsealed, the
  type is an argument of the frame (`Frames.instance_types`). A design: a
  sealed frame type parameterised by the implicit parameters' abstract types,
  instantiated at each use from the call's implicit arguments.
- A coroutine literal can't hold, across a suspension, a value of an implicit
  parameter's abstract type *constructor* applied to arguments (`{K : Mk}`
  with `type t['a]`, holding a `K.t[int]`): it is
  `Coroutine_holds_instance_type_constructor`. Nullary abstract types are
  abstracted into frame variables (`Frame_decl.abstract_self_types`), which
  `bind_frame` substitutes; a constructor would need a higher-kinded frame
  variable (or one frame variable per distinct application, `K.t[int]` and
  `K.t[bool]` apart), and the frame's code arguments keep the unsubstituted
  `#self.t[int]`. Holding the value through a pointer or naming the type
  (`with type t['a] = ...`) avoids it.
- A partial application of a toplevel function held across a suspension makes
  the frame uncopyable: it is held as a closure, since its arity and whether
  it is a `let mut` are not known when the suspension plan is made. Partial
  applications of primitives and intrinsics hold their arguments instead.

### Generative functors (future)

There are no generative functors: `module Make () : S` is a parse error, an
argument written `struct end` is fresh only syntactically, applications to the
same path share one instance and its state, and a functor can't be applied to
a local module in a function. A library that brands values per graph (incr's
`Make ()`) can only brand per written application, not per run-time call.
Generative functors (`()` parameters, applications evaluated per call, their
abstract types fresh per application) are a future language feature.

### Library units: order

A library's units see each other whatever their order: a module, module type
or type path from one unit may name any other (`Module_scope.add ~units`, from
the driver's groups), while within a unit a module type still sees only the
modules declared before it. The unit a path reaches is elaborated on demand,
so the units are checked in (name) order, and a real cycle (a module type
defined in terms of itself across units) is an error. Units run in the order
their values' references give (`Driver.group_order`), else in name order.

### Incremental checkpointing: copying is not replay safety

`@@ portable` controls staging, not effects. A capture-free function can
print or call a global that mutates state. Conversely a tracked dependency
can legitimately refer to mutable graph storage. Restoring a frame does not
undo writes through aliases, even to a private array allocated before `yield`.

Initially `Incr.node` enables adaptive checkpointing under a **caller
contract**, not a mode check. Nodes and cutoffs must be deterministic given
tracked input versions, including through callees. Use immutable or versioned
inputs and outputs, and isolate mutable state between snapshots. Violations
can give stale results or repeat effects; memory safety must never depend on
this promise. `Incr.Expert.node` restarts from fresh unless explicitly opted
into checkpointing. Restarting does not guarantee exactly-once effects.
The general effect mode below is not a prerequisite for Incr.

### Proposed language-wide effect mode

Attach the effect to **invoking** an arrow or resuming a coroutine, not to
the value's captures. A function that prints can be constant to construct
and impure to call. Start with `pure < impure`: a pure callback is acceptable
where an impure one is allowed, not vice versa. Infer effects through
indirect calls and preserve them in signatures. Syntax is undecided.

Use ordinary higher-order functions as the first design test. Partially
applying `List.map` need not run its callback; applying the resulting
function to a list inherits the callback's effect. Pure comparison functions
and memoisation over stable inputs should need no coroutine-specific rules.

Investigate scoped capabilities for private mutation and tracked reads.
A pure implementation may use scratch storage only if its effects cannot
escape. A dependency read must be mediated by the graph and recorded even
on cache hits. Neither capability should depend on recognising a function
by name. Specify aliasing across suspension, observable allocation identity,
exceptions and nondeterminism before using this mode to justify replay.

### Gap: frames hold every member of the implicit parameters around them

A coroutine literal inside a function with implicit parameters holds every
value member of each parameter (`instance_uses`), whether its body uses it or
not. Holding only the members the body uses can't be decided where the frame
is laid out today: in the generic check, the body's implicit arguments whose
types involve the function's type variables are still unsettled splices there
(they settle when the toplevel generalises), while a specialisation settles
them before its frame is laid out. Deciding by what each check's body refers
to then lays the generic's frame and its specialisations' out differently, and
`subtypes_specialisation` rejects the call (`Specialised_coroutine_layout`).

Design: lay out the instance part of a literal's plan once its generic
check's body implicits have settled (a pending check, as
`Coroutine_late_capture` is), record the members it holds alongside the
toplevel's `Implicit_choices`, and have specialisations replay that record
rather than decide from their own body, so every check of the code holds the
same members by construction. The first attempt (deciding structurally per
check) is in the history of `fix/incr-prereqs`.

### Gap: a frame holding a type constructor of an implicit parameter

A coroutine holding a value of `K.t[...]` (a type with parameters of an
implicit parameter `K` of the code around it) across a suspension is rejected
(`Coroutine_holds_instance_type_constructor`), as its frame would be laid out
as each implicit argument has it and a coroutine type can't name that.
Supporting it needs the frame's arguments (`code_args` in
`subtypes_specialisation`) to substitute the argument's type for the
parameter's self type under the constructor: the attempt left an
unsubstituted `#selfN.t[int]`.

### Gaps left by the review of `fix/incr-prereqs`

- `Implicit_evidence.Decision.equal_modulo_self` renumbers self ids by first
  occurrence, so decisions naming different parameters can compare equal.
  Self-rooted paths in a decision should name the parameter they belong to
  (its binder level and slot), so that plain equality is right.

### Gap: a value referring to itself within its closures

A `let` value may refer to itself inside the closures it makes. The checker
turns `let v = fun x -> e` (unannotated) into the function `let v x = e`, so
every backend binds it recursively. Others (annotated, `let v : t = fun ...`,
or a closure inside data, `let p = (1, fun () -> p)`) fail to compile on
Runtime_eval and native code ("unbound local ident"); JavaScript accepts the
annotated function but not data. The principled fix is for every backend to
bind such a value before evaluating it (a cell assigned once, read by the
closures), keyed by whether its body refers to it, rather than recognising
the function shape.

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
- **Captures:** code capturing a mutable cell is rejected at compile time.
  Polymorphic locals (`Generic_fn`, `Generic_value`) and compile-time functions
  or polymorphic values (`Poly_fn`, `Poly_value`) are carried as polymorphic
  captures (re-instantiated in the session, with their own captures boxed
  transitively). A plain value made at compile time is carried by its
  persistent global, except in code held in compile-time data (eg. a
  `box[<int>{}]`), which `Persistent_lift` rejects: carrying it needs a
  `stag_quote_deserialize_captured` taking the code handle's persistent
  entries as captures, as `stag_quote_build_captured` does.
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

### Closed code values

A code value is a typed tree plus three things it refers to outside
itself:

- **declarations** (toplevels, types, constructors, fields), possibly
  behind seals and views;
- **free variables** (context entries, `forget x in ...`), filled in where
  the code is spliced;
- **embedded values**, computed before the code is used: locals baked in
  by a compile-time splice, or captured by a quote at run time.

It is consumed three ways: spliced (`.~`) at compile time, run
(`Stag.Code.run`) by treewalk, runtime_eval or the JIT, and erased
(`Stag.Code.erase`) to syntax that is checked again where it lands.

Today these parts live in different places and are rebuilt at each
stage:

- the viewpoint and seals at re-checking;
- names at erase;
- capture types in `Mono_type` snapshots;
- captures at lifting (`Static_lift`, `Persistent_lift`) and C
  serialisation (`stag_quote.c`, `lib/jit/src/ast_decode.ml`);
- the same again in each of the three backends.

Each rebuild has lost something at some point: seals (refs going around
signatures), modes (`read_only` written, stack values escaping through
`Code.run`), instantiated types (embedded values laid out at defaulted
types, then crashing), and captures ("Unbound value" under the JIT). The
backends also drifted, with several bugs in only one of them.

**Design.** Evaluating a quote produces one closed value, and everything
else is a function of it:

- the typed tree, with refs as structured names (`Canonical_name.t` plus
  the views written) and the static resolution of every variable;
- the viewpoint where the quote was checked;
- the free-variable context row, with read and write modes per entry;
- an explicit capture table: each embedded value with its value, exact
  instantiated type (no weak variables) and mode, and polymorphic
  captures as schemes with their own captures, closed transitively.

Then:

- **Splice and `Code.run`** check the tree once from the viewpoint, against
  the context row and the capture table's types, with nothing re-derived.
- **Erase and serialisation** are plain functions of the closed value.
  Serialisation writes the tree and the capture table (values by
  reference, types by index), and the JIT and the interpreters read the
  same format.
- **All three backends** build and consume it through one library, so a
  rule (seals, modes, capture layout) lives in one place.

This also removes the remaining `-runtime-codegen` capture gaps:
compile-time functions and polymorphic values become scheme entries in
the table, and code stored in data (`Persistent_lift`) carries its table
with it.

**Where things are rebuilt today** (code values across the backends):

| Concern | Where |
|---|---|
| Capture collection | `Captures.of_entries` (stage 1) from Treewalk `build_step`'s entries; Runtime_eval `lower_quote` and `Quote_eval`; Core IR `lower.ml` (`Quote_build_captured`); C `stag_quote_build_captured` |
| Capture types | `Type_subst.apply` at quote evaluation (Treewalk); `Mono_type.Subst.instantiate` at lowering, again in `collect_embedded_types` (Runtime_eval); a `type_id` into a program typechecked and lowered again from source, trusted through a digest (JIT) |
| Capture modes | `Captures.Modes` per capture (binding mode and the points of its type's mode variables, resolved at the instance by `Mode_instance`); `check_run_code` checks with modes on |
| Variable resolution | `Resolution.of_entry` (first check, toplevel splice), `of_static` (run), by `Decl_name` (JIT's decoded tree) |
| Splicing (`instantiate`, `splice_code`) | `Stag_eval.Code_instantiate` for both interpreters (stage 1); `stag_quote.c`, and the toplevel splice's entry map in `typecheck.ml` |
| Running | every engine checks the code where it runs (stage 1); Treewalk then runs the unchecked tree, Runtime_eval and the JIT the checked one |

**Staged plan.**

1. *One closed value in the interpreters (no wire change). Done.*
   - `Stag_eval.Captures`: the capture table, made by one rule
     (`Captures.of_entries`) from what the quote embeds, as each
     interpreter holds it (`Captures.Entry.t`): a plain local is `Bound` at
     its type; a polymorphic local is `Polymorphic` at its instance, and
     the locals its definition refers to (`Captures.free_locals`, from the
     typed tree, not run-time environments) are `Reached`, recursively.
     Computed closures and code values are opaque: what they hold was laid
     out when they were made and is never instantiated again. A local is
     polymorphic when bound by a generalized `let` that allocations follow,
     or whose type, within the instance it is in, is polymorphic in types or
     in locality: one function, `Captures.is_polymorphic`, which Runtime_eval
     also specialises by (`Mono_type.Subst.is_monomorphic`). The instance
     differs: Runtime_eval's fixes the variables and pins the modes it has
     specialised, Treewalk's none, so inside an instance that pins a mode
     Treewalk can count a `let` polymorphic that Runtime_eval does not
     (stage 2's mode schemes give Treewalk the instance too). `Run_code.t`
     carries the table, and one function of it finds a capture at an
     unknown type (the first by name), for both the toplevel splice and
     `Stag.Code.run`.
   - Treewalk and Runtime_eval share `instantiate`/`splice_code` and the
     copy `Stag.Code.run` checks and runs (`Stag_eval.Code_instantiate`:
     fresh binders, a level below, removed after unless kept), and the
     evaluation budget.
   - `Stag.Code.run` checks a copy at the type it runs at, anew on each run,
     in every phase and both interpreters (as the JIT does), binding `Bound`
     captures at their types and `Polymorphic` ones at their schemes
     (`Captures.bindings`), so the checker needs nothing from the
     interpreter about them. A checked copy can't be kept for later runs:
     checking unifies it with the run's type, which quotes built while it
     runs then embed. Runtime_eval runs the checked copy; Treewalk drops it
     and runs the code itself, with the code's generic variables instantiated
     at the run type (as it runs a polymorphic function), so code it builds
     embeds values at the run's types. The run type keeps its weak variables
     in both (Runtime_eval had defaulted them, so code running code that
     embeds a value at an unknown type ran). Treewalk had run code embedding
     a value at an unknown type at run time, which Runtime_eval and native
     code reject.
2. *Exact capture modes.* `Stag.Code.run` checks the code with modes on,
   each capture at the exact modes of the instance that captured it, in
   every engine. (Earlier findings: with modes on as things were, only
   "C6: mode-polymorphic code run" failed, in Runtime_eval and native code:
   Runtime_eval specialises modulo the modes inside the types that
   instantiate type variables, so `wrap f_global` and `wrap f_local` share a
   copy of `wrap (x : 'a @ portable) = .< x >.`, and the capture is made at
   the first copy's types. Typed trees already carry mode variables in their
   types, so no mode schemes need adding to `Typed`.)

   Design:
   - `Stag_eval.Mode_instance`: what an instance of a polymorphic definition
     fixes of mode variables, on all four axes. Matching a scheme against
     its instance (one walk, alias expansion given by the engine) pins each
     of the scheme's mode variables to a point on each axis: the instance
     side's, read through the parent instance; for a side the parent leaves
     open, its least solution (its lower bound), but on locality its upper
     bound unless at a boundary whose values escape to the heap
     (Runtime_eval's existing rule: code is laid out for the most local a
     value may be). `bounds` reads a node's bounds assuming the pins.
     Runtime_eval's `Mono_type.Subst` and Treewalk's `Type_subst` each carry
     one, so both engines resolve modes by one rule, and
     `Captures.is_polymorphic` gets the same instance from both. Both read
     open locality at the lower bound at the same boundaries: toplevels,
     splices and run copies (`Mode_instance.empty_global`,
     `Type_subst.empty_global`). Treewalk makes no copies, but fixes the
     same axes as Runtime_eval's copies: all four only in instances of
     definitions that observe modes (below), else locality. Both expand
     aliases with `Alias_expansion` (type, row and mode parameters, a fixed
     mode argument as the checker elaborates it).
   - Resolution of a mode variable at an instance, per axis: its point if
     its bounds (assuming the pins) meet; otherwise, for a generic variable
     (one of a polymorphic capture's own scheme), left as it is, to be
     instantiated where the code uses it; otherwise its lower bound, the
     least solution of the constraints (`Mode.Var.default_to_lower`'s
     default), which every checked use satisfies.
   - The specialisation key (`Mono_key`) gains `Mode_instance.Atoms`: the
     resolution of every mode position (arrow side, code type, context
     entry, mode argument; a point per axis, or a generic variable numbered
     by first occurrence) of the types and rows the copy substitutes for its
     scheme's type and row variables, next to `mode_pins` (the points of the
     scheme's own mode variables), now on all axes. A capture's type and
     modes are functions of these (the copy's types, the pins, and variables
     shared by all copies), so equal keys mean equal capture tables: the key
     is exact for captures.
   - Only copies that observe modes fix more than locality and key on the
     atoms: those whose body, or anything it statically specialises (the
     locals and toplevels it refers to, transitively, and the captures of
     persistent polymorphic entries), has a quote or a `Stag.Code.run`
     (`Observes_modes`, memoised by binder in a weak table each
     engine instance owns (`Observes_modes.Memo`), so engines that look
     definitions up differently never read each other's answers; both engines search the
     same definitions: toplevels, then polymorphic locals, which are the
     generalized `let`s in scope and the polymorphic entries captured into
     code; a local generic function's instance no longer inherits its
     caller's answer in Runtime_eval). This is exact, not a
     heuristic: a copy's modes are read only by its layout (locality, keyed
     in every copy as before) and by the captures of the quotes it builds and
     the run checks it makes, directly or through the copies it specialises,
     which take their instance from it. A copy reached only dynamically (a
     closure called through a value) was specialised where it was referred
     to, which is in an observing copy if it builds code. Without the
     restriction, copies grew 45% on the test corpus (4491 to 6498); with it,
     0.6% (4520), all in files that build code.
   - The capture table carries each capture's `Captures.Modes`: the mode its
     binder was checked at (recorded by the checker in `Ident_info.mode`,
     set where `Scope.entry` makes a local's entry), resolved at the
     instance, and the points of its type's mode variables, by id
     (`Mode_instance.fixed`: for a plain capture every variable, at its
     point or least solution; for a polymorphic one only those the instance
     fixes, the others instantiated where the code uses it).
     `check_run_code` checks with modes on, binding each capture at exactly
     its binding mode, its type with those points fixed (`Type.fix_modes`,
     a copy: the program's own variables are never constrained by a run),
     in place of `Binding.embedded` with modes off. Native code carries the
     same modes with each capture type it emits for the JIT. The type as the
     program has it stays the capture's `ty`, so errors print it as written.
   - Cost: `compile_time` on `tests/core_derive_sexp.stag` is 0.094s /
     14.9M words against 0.092s / 17.0M before modes were on (#118; best
     of 15, same machine, interleaved); it was 0.100s / 20.2M. The extra
     work was `Mode_instance` asserting every point of an instance (16 on
     average, 273 words each) to read a few nodes. An assumption now
     asserts only the points joined to the nodes it reads
     (`Mode.Var.Node.connected`: a search through constraints of every
     kind, either way, that doesn't pass through a node whose bounds are
     equal, as constraining one changes nothing or fails; marks on the
     nodes, no allocation per node): 6k of 47k points on this test. Exact:
     a point reaches a node's bounds only by propagating along those
     constraints (`lib/mode/test/test_connected.ml`); only an
     inconsistent point elsewhere, which an instance never has, goes
     undetected.
   - Run code's allocations are still all on the heap: the run check's
     modes make it agree with the quote's check per instance; they are not
     yet used to place run code's allocations.
   - Treewalk now runs the checked run copy, at the run's level, as
     Runtime_eval does (it ran the original one level too high, so a
     `Stag.Code.run` inside run code was checked one level too high: masked
     while modes were off).
   - What a run copy adds is owned by the copy. Each binder's info (and
     its `Observes_modes` memo) is in its `Typed.Ident.t` (below, "Binder
     infos in the typed tree"), so it lives exactly as long as the trees
     and values that refer to it. Treewalk keeps each tree's generic lets
     and closure captures in a `Scope.t` (the root's for the program, a
     child's per run copy), held by the envs, closures and code values made
     from it. Runtime_eval's quote captures of polymorphic locals close
     over everything they refer to, including the persistent entries of
     the code being run (found through `find_binding`, not only the
     frame's env): before, a polymorphic local of run code referring to a
     capture of that code relied on the global persistent table still
     having it, which it no longer did once the run that added it was
     freed ("Lower: unbound local ident"). The engines' growth per run is
     tested (`test_code_run.ml`, "running code adds nothing to the engines'
     tables per run").
   - A check gives info and modes only to the binders it owns
     (`Typed.Ident.Owner`, fixed when the ident is made: the program's check,
     or one run check's): `Typed.Ident.set_info` fails for another check's
     binder or one that has its info, `set_mode` for another check's binder.
     `Code_instantiate.with_run_copy` refreshes every binder of the copy, the
     code's persistent captures included (keeping their info), and the
     engines bind the captured values under the copy's idents, so a run's
     check never writes into the code value's binders, which closures made
     by earlier runs read.

   - Once the program is checked, a run check neither changes its mode graph
     nor is kept alive by it: each mode variable made before the check (a
     toplevel's, a prelude's), of a name's binding, its shape, or within its
     type (an arrow's sides, a cell's contents), is used through a
     snapshot of it at its bounds, one per check (`Program_env.checking_run_code`,
     `outer_mode`, `outer_type`, applied where a name resolves:
     `Resolution`), unless its bounds may still change. Snapshots keep
     bounds, not edges: the program runs with its least solution (each
     variable at its lower bound), which the check's upper-bound requirements
     hold of exactly when they hold of the snapshot, and lower-bound
     requirements (a value at least some mode) of the snapshot only are
     conservative. While the program is still being checked (a run in a
     toplevel splice), later toplevels may constrain its variables, so the
     check constrains them directly. The checker's function parameter
     modes (`parameter_modes`) and the link caches it sets while checking
     are forgotten after it: each cache is restored to its value before the
     check, whichever variables its entries are about.
   - All of this rests on one premise: every run copy is an instance of a
     quote the whole-program check saw (its tree is that quote's, with
     fresh binders and spliced code that was itself checked), so the
     requirements a run check adds on the program's variables are ones the
     program check already imposed through that quote.
   - Runtime_eval frees what it compiles for a run once nothing can reach
     it. Each run has an owner (`Run_owner`): a Stag heap handle, rooted
     while the run is lowered and runs, whose kind's `on_free`
     (`Handle_kind.create ?on_free`) queues it when the collector sweeps it.
     Lowering under an owner (`Lower.compile_expr ?run_owner`) records the
     functions, globals, memo entries and synthetic persistent entries it
     adds (`Lower.Added`, also what a failed transaction removes); memo keys
     carry the owner, so no run names another's functions, and toplevels'
     specialisations are lowered with no owner (`without_run_owner`: they
     never name a run's functions). What holds the owner:
     - a closure or partial application of one of its functions, in a
       pointer word after its payload (`Runtime_state.alloc_closure_block`,
       `alloc_partial_block`, from `Lower.fn_owner`: every allocation of one,
       including closures remade from a frame's env, so exceptions and code
       values carrying them hold it too);
     - a frame running one of its functions, in a frame slot written on
       entry (`Compiled.Fn.owner_slot`, `hold_owner`), which covers direct
       calls and tail calls whose closure is gone;
     - the persistent entries a run adds are counted by the runs using them
       (`Owners.persistent`) and removed with the last, so a run never loses
       one its code can still look up; a code value carries its own and adds
       them again when run. Toplevel splices' entries stay.
     Freed owners are freed before the next run (`free_run_owners`, also
     after `Runtime_eval.collect`): their functions, partial descriptors,
     globals (`Runtime_state.free_global`) and persistent entries. Their
     memory lives off the Stag heap, so a run collects once the live runs
     have doubled since the last collection. Tested in `test_code_run.ml`:
     "what a run makes outlives it, its run freed only after" (closures,
     partial applications, exceptions, code values and a tail-called
     function whose closure is gone, each used after hundreds of other runs
     are freed; it fails if either the closure word or the frame slot is
     dropped), and the growth tests.
   - Native (`-runtime-codegen`): the JIT frees the code of a run once
     nothing made by it is reachable, as Runtime_eval does. Each compilation
     (`Core_ir.Lower.Jit.add`) emits two objects:
     - a *program object* (`Jit.Module.program_object`): what the compilation
       first reached that isn't the run's own: toplevels' specialisations
       (no owner), memoised apply chains of primitives, intrinsics and
       externs, every static (quote templates' ASTs point into static
       blocks, so code values outlive their run), every exception name and
       seal registration. It is `dlopen`ed `RTLD_GLOBAL` and kept for good
       (later objects link to it). It registers its exception names, static
       blocks and global roots once (`stag_jit_program_N`, which the session calls right after loading it,
       before loading the run object).
     - a *run object* (`Jit.Module.run_object`): the functions owned by the
       run (`Eval_lower.fn_owner`: lowered under the compilation's
       `Run_owner.t`) with their apply wrappers, the globals it owns
       (`Eval_lower.global_owner`) with their init and force functions, and
       the entry and the owner cell. It is `dlopen`ed `RTLD_LOCAL`, links to
       the program and earlier program objects; its entry registers its
       global roots on its first call, and `stag_jit_fini_N` unregisters
       them (`stag_unregister_global_roots`, in both runtimes) before it is
       `dlclose`d.
     Each object is emitted from its own `Program.t` (`Jit.Object.program`):
     what it defines and what those name (`Name.t`, from the one exhaustive
     `iter_names` of instructions, terminators, statics and globals), which
     it declares; so emitting it costs only its own size. Building it checks
     that the program object names nothing of the run object, and that no
     object names anything not in the program (freed, say): an error
     otherwise, never a dangling reference.
     The owner of a run object is a handle block (`stag_jit_owner_t`, in
     stag_rt.h) whose ID is the address of a malloc'd record; it and code
     values' ASTs both start with a `stag_handle_target_t`, whose kind the
     handle finaliser of both runtimes (`stag_quote.c`) dispatches on: for
     an owner it clears the record's `block` when the collector sweeps it.
     The run object has a raw, untraced global `owner cell` with the current
     handle. What holds it:
     - a closure or partial application of one of the run's functions
       (`Fn_info.owner_cell`): a pointer word after its payload, loaded from
       the cell when the block is made, including self closures and the
       partial applications its apply wrappers make; no static closure is
       made of a run's function (a static is permanent, and would name a
       freeable function);
     - a frame of any function of the run object, in a shadow slot it
       stores the cell into first thing, before it can allocate (covers
       direct and tail calls whose closure is gone, and the entry). A tail
       call pops that slot before calling, so it must be a real tail call
       (otherwise the frame would outlive its owner and return into an
       unloaded object): every Stag function and indirect call is LLVM
       `tailcc` and every `Tail_call` is `musttail`, which LLVM guarantees
       (or rejects) whatever the callee's arguments; C reaches Stag only
       through C-convention wrappers (exports, `main`, the entry/init/fini
       wrappers), and `stag_jit_run` calls the entry itself, so no C
       function pointer reaches a `tailcc` indirect call. Tested with tail
       calls to a function with stack-passed arguments, direct and
       indirect.
     The cell is valid whenever run code runs: it is entered only from a
     closure or partial application holding the handle, a frame holding it,
     or `stag_jit_run`, which after the runner returns allocates a fresh
     handle when the record has none (a cached module whose handle was
     swept, "resurrected") and stores it in the cell, with nothing
     allocating between that and the entry's store. A record's handle can
     only be swept when no frame or block holds it, so no code of the
     object is running or reachable then.
     The session (`Stag_jit.Session`) looks a compilation up first (so a
     cached module is reused even if unowned), then, before compiling,
     evicts the unowned modules beyond the `Session.max_unheld` (16) most
     recently used (rerunning the same code whose results don't escape
     needn't recompile): it calls the fini, `dlclose`s the run object, frees
     the run's lowering (`Lower.free_run_owner`) and its Core IR
     (`Jit.free`: its functions and globals are removed from
     the program,
     whose tables are maps by id, and its tables and the reachability sets
     forget them) and the record. Live
     run objects are thus the held ones plus at most `max_unheld`.
     Remaining permanent growth per distinct piece of code run: its program
     object (only new program items: new specialisations, and statics and
     type-table entries (run sites, capture types, viewpoints, sealed
     types) of content no earlier code had, so bounded by distinct content;
     see the statics item below). Tested in `lib/llvm/test/runtime_codegen_free.t`:
     closures, partial applications, exceptions, code values and a
     tail-called function outliving their run while dozens of other run
     objects are unloaded, under both runtimes, and the number of loaded
     run objects staying bounded; dropping either the closure word or the
     frame slot makes it fail (a crash, or a wrong result).
   - *Binder infos in the typed tree* (done; replaced the side tables).
     A binder's info (its type, level and binding mode) is a field of its
     `Typed.Ident.t`: a private record whose mutable `info` is ignored by
     compare, hash and sexp, set by whoever makes the binder (the checker
     in `Program_env.bind`, and its mode in `set_mode`; `Code_instantiate`
     for the fresh binders of a copy, at the copy's level;
     `Ast_decode`; `Runtime_eval.add_embedded`) and read with
     `Typed.Ident.info : t -> Ident_info.t Or_error.t`. A tree refers to a
     binder by the binder's own ident value, so whatever holds a tree holds
     the infos of its binders, for exactly as long: what the side tables
     approximated (`Program_env.ident_info`, `Lower.ident_info` with
     `holding_infos`, `Compiled.Expr.Quote.held_infos`,
     `Runtime_objects.Code.infos`, `Quote_eval`'s map, Treewalk's
     `Scope.infos`, `Code_instantiate.Ctx.find_ident_info`/`add_ident_info`,
     `Interpreter.add_ident_info` and the run check's routing of infos) is
     gone, and with it the class of "missing ident_info" bugs: a binder can
     be reached only through something that holds it. Only an ident made
     apart from its binder (by name and stamp) has no info, which none of
     the checker's trees, copies or decoded trees have. Whether a binder is
     one of the interpreter's globals (`Interpreter.is_global`, for code
     embedding a value computed at compile time) stays the interpreter's
     question; its info is the ident's.
   - *Statics of run code* (native; done). Measured first
     (`STAG_JIT_DEBUG` reports what each compilation adds to the program:
     statics, exception names and entries of the type tables), run code
     adds no exception names per run (an exception is declared only in a
     module, so run code only reaches the program's, interned by canonical
     name in `Prog_ctx.intern_exn`), and nearly all of its statics are
     interned by content already (string literals, C strings, decl refs,
     boxed syntax nodes).

     Chosen: constant statics are shared by content, not owned by the run
     object that made them. Ownership would break that sharing (a literal
     two runs use would be emitted, and freed, twice), and it needs owned
     static ranges in both collectors and owner words on code handles (an
     AST, shared by refcount across handles, points at the statics of
     every template it was built from, so a template's static must live as
     long as any handle of any code built from it, wherever it was run),
     for nothing: shared statics are bounded by the program's distinct
     content, which the program's own code bounds up to what run code
     computes (below).

     What did grow per compilation was not interned: a quote template's
     bytes held its binders' stamps, fresh in each run copy, and its static
     pointer block and the sealed-expression placeholder were made anew.
     Templates now number their binders within the template
     (`Static_lift.Template.stamp`, used for capture stamps too: building
     code renames what it splices in and the binders it captures, and
     serialising code for the JIT renumbers them anyway), and those blocks
     are interned by content (`Prog_ctx.intern_constant`, for immutable
     blocks no table keys by address).

     Capture types and run sites are interned too: a quote in run code
     that captures a local names each capture's type by its index in
     `Prog_ctx.capture_tys`, and a `Stag.Code.run` its type by its index in
     `run_sites`; the template's capture table (formerly a separate descriptor
     static) holds those indices.
     Appending per lowering made both grow per compilation, as the types
     hold the run copy's own mode variables. Now a type is keyed by
     `Type_key.Moded` (the structural, alpha-renamed key, also recording
     every arrow, code and context-entry mode and whether each variable is
     generic), with the capture's fixed modes applied as `Type.fix_modes`
     applies them (`Arrow_modes.Side.fix` and `Mode_arg.fix`, which both
     use): a key without mode variables or non-generic variables
     (`is_closed`) means any type with that key is interchangeable, so the
     first one's index is reused (with the binding mode, for captures).
     Plain captures are always closed (`Mode_instance.fixed ~polymorphic:
     false` fixes every mode variable); a type that is not closed (a weak
     variable: code the run check rejects as embedding a value at an
     unknown type) gets an entry of its own as before. Sharing indices also
     makes equal code at equal types hit the JIT's cache (`Entry_key`
     names them), so nested runs are not compiled again.

     A static buffer (`Unsafe.Raw_ptr.static_buf`, a `Zero_buf` static) is
     storage the program writes, one per call site of each instance of the
     compiled code by its types alone (as a C `static` in a function; a
     generic local used at two types is two functions, so has two, as ahead
     of time; instances that differ only in their modes are clones of one
     function, so share it), so it is never shared by content (two sites
     would alias). It lives as long as the program, as its name says, also
     when run code makes it: it goes in the program object and is never
     freed, so a raw pointer to it never dangles once the run object is
     unloaded. The checker names each call (`Typed.Expr.Made.static_buf`,
     an allocation id, so each spliced copy has its own), and
     `Runtime_eval.Lower` names its buffer by that and the mode-erased
     instance of the definitions around it (`Type_instance`: each owner's
     ident and `Mono_type.Key`s, which ignore modes, from the toplevel
     down), memoised (`static_buf_memo`, removed with its run) to a
     `Compiled.Static_buf_site` in its `Intrinsic_info`: not by the order
     `Core_ir.Lower` reaches it (its item queue, compile-time evaluation of
     globals). The program's sites get a number unique in it, mapped to one
     buffer by `Prog_ctx` however often they are lowered (a program
     global's initialiser evaluated again by a later `Jit.add` keeps its
     buffer); a run's are numbered in the order `Runtime_eval.Lower` first
     reaches each in the run's code, which only the code and its captures'
     types (the `Entry_key`) decide, as the run's instances are its own
     (their memo keys hold the run owner; the program's instances it uses
     are lowered without it, so their sites are the program's, shared with
     the program's own calls at those types). Equal code thus names its
     calls alike, so shares its
     buffers, both when reused through the JIT's cache and when compiled
     again once its run object was unloaded: the session keeps, for the
     program's life, each code's buffers by call site (`Core_ir.Static_bufs`,
     by `Entry_key`, only for code that has any), and `Lower.Jit.add` gives
     a compilation again those of the first, which must reach exactly the
     same call sites at the same sizes (anything else, which deterministic
     lowering rules out, raises). The program object grows by one buffer
     per call site of distinct run code that asks for static storage,
     however often it is compiled, and nothing else. Not checked: code
     with buffers first compiled with none (it is not recorded then).
     Types that are not closed (`Type_key.Moded.is_closed`: a weak
     variable, which the run check rejects, or a generic variable bounded
     from outside the type) get a fresh index per compilation, so nested
     run code at such a type has a new `Entry_key` (its buffers and an
     index) each time its outer code is compiled again; naming those by
     the run's call site, as static buffers are, would remove that.

     What can still grow: dummy statics for annotations and types when the
     program has no run-time types (keyed by address in `annots` and
     `type_vals`, so not shareable; run-time code generation always has
     run-time types), and the type tables by distinct types run code uses
     (bounded by content like the statics). Tested in
     `lib/llvm/test/runtime_codegen_free.t`, on both runtimes: 31 distinct
     pieces of code that raise and build and run code with literals and
     annotations add 4 statics and 1 exception name in all; 60 that build
     code capturing an int, a string and a tuple add 5 statics and 1 type
     entry (all in the first two); 30 running code inside run code add 4
     statics and 1 type entry and compile the nested code once per type;
     30 with a static buffer each add that buffer and nothing else, a
     buffer stays usable after its run object is unloaded, and code
     compiled three times, unloaded in between, keeps its buffers' contents
     and adds them once.
   - *Region summaries are exact* (done). `Region_summary` (its own module
     now) raises for a callee that is neither summarised nor in the batch
     being added, and for looking up a function it hasn't summarised,
     instead of taking it as allocating in no region; the unit and global
     initialisers' check goes through `body_needs_region`. Tested in
     `lib/core_ir/test/test_core_ir.ml`.

3. *One wire format* (design below, "Code wire format"). One encoding of
   a code value for everything crossing into the C runtime or the JIT: the
   templates `Static_lift` and `Persistent_lift` write and `stag_quote.c`
   reads, and the code `stag_quote.c` writes for `Stag.Code.run` that the
   JIT reads. It carries every node's exact type and an explicit capture
   table with real names, so the JIT no longer re-derives capture types
   from a program lowered again. Then polymorphic and compile-time-function
   captures can become scheme entries of the table under
   `-runtime-codegen`.
4. *Context labels. Done.* A `Type.RExtend` label is a written name: a
   record field, variant tag or free variable of code. Free variables of code
   are only ever locals' names: a toplevel a quote uses is embedded or
   referred to by symbol (`Typed.Var_ref.Persistent` / `By_symbol`), never a
   context entry. Spliced code's free variables are resolved where it is
   spliced exactly as the same name written there is, by the one lookup
   (`substitute_entry`, `Resolution.of_entry`): the closest local,
   including one of an earlier level, embedded as a written name would be
   (bound around the splice by `Provided`), or an error where a written name
   would be one (a `let mut` local, one being defined, one that can't be
   embedded); a name `forget`ten at the splice stays a free variable of the
   quote; else the toplevel the module's scope names it by, embedded or by
   symbol as when written (`Typed.Provider.Local (Toplevel _)`, a
   declaration ref on the wire). A qualified name unbound in a quote is an
   error (`Unbound value M.n`): only a single name can be bound where code is
   spliced.
   Where the code's context isn't all known at the splice, what the splice
   binds is decided by its enclosing definition alone (*local rule*): the
   `let`'s definition, a toplevel, or code checked on its own
   (`Pending_splices`, settled once the definition is inferred, before it
   is generalized). The locals of the quote's stage get explicit entries at
   once (`capture_tail`); entries known when the definition is inferred are
   resolved as names written at the splice; the rest passes through to the
   quote's context, *sealed* (`Splice_seal`, a watcher on the rest's row
   variable): an entry that reaches it later, whose name a local of an
   earlier stage or a toplevel at the splice would bind, is an error
   (`Captured_late`), never a silent capture or pass-through. Names nothing
   binds there pass through. The seal only records each entry reaching it
   (`Splice_seal.Late`, undone with the unification that brought it); the
   entries are judged when the check they arrived in ends, every include
   expanded: each check (of the prelude, of a unit's modules, of code
   `Stag.Code.run` runs, at compile or run time) runs in its own frame
   (`Late.within`), whose entries are judged when it ends (a nested one's
   pass to the check it is in), and recording outside any raises, so no
   check can forget them and none outlives its check. Whether a toplevel
   binds the name is the module's final scope (`late_entry_error`: the name
   as written at the splice, so an include generating it after the splice
   gives that error, `Unbound value` with its note), not what had been
   expanded when the entry arrived, and no
   scope is looked up during unification. So whether an entry is bound at a
   splice depends neither on the order the definition is inferred in (what
   is known at its end is what its own constraints imply) nor on annotation
   position or anything outside it: what arrives later is an error or a
   pass-through decided by the name and the splice's scope alone, not by
   timing. A generalized rest is not outside information: the seal is not
   copied to instances, so a polymorphic function's callers' entries pass
   through, as `<_>{..'r} -> <_>{..'r}` promises; a local's scheme reopened
   in place keeps it. A recursive sibling is not either: where a member or
   the sibling it uses splices code into a quote
   (`Toplevel_binding.has_quoted_splice`), a toplevel's uses of the sibling
   have a type of their own (one per member and sibling), unified with the
   sibling's once the component is inferred (`Scc_frame.sibling_use`), so
   no sibling's constraints reach a definition before its splices settle.
   Elsewhere, where no splice can settle early, uses share the sibling's
   type at once, so type errors are reported where they are made. Each
   splice node that settles later is a `Typed.Expr.Settled_splice`, a
   write-once cell filled with the splice (and the `let`s embedding what it
   captures) when it settles: no rewrite pass; mapping one not settled
   raises, and evaluators see through it (no step of its own). Code checked again (an expansion) has
   its entries resolved by the binders recorded when it was first checked
   (`Subs.Providers`), as when it runs, not by looking names up again, and
   its unrecorded entries pass through. At a toplevel splice (outside
   quotes) the code runs now, so a maybe-used entry is made absent rather
   than provided by a toplevel, as before. The names a settled splice passed
   through are recorded too (`Provider.Sealed`): code checked again (as
   `Stag.Code.run` does) rejects such an entry if it reaches the splice
   and a local or toplevel binds it there, as the first check would have;
   the rest of a splice checked again is sealed for those names alone,
   judged as when they are known at the splice, and other names reaching it
   later pass through, as unrecorded names known at the splice do: so code
   checked again resolves an entry the same whether it reaches the splice
   before or after the splice is checked.
   Breaking changes (vs main): a local of an earlier stage sharing a name
   with a free variable of spliced code is embedded where the code's
   context is known at the splice, where main rejected it or left it free.
   A recursive sibling's use no longer decides what a member's splice binds,
   so a program whose code reaches a splice only through a sibling and
   whose name a toplevel binds there is now rejected (`Captured_late`),
   where main bound it for every caller, eg.
   `let n = 5  let f c = match g with _ -> .< .~c >.  let g u = match u
   with _ -> f (forget n in .< Int.add n 1 >.)  let code = forget n in
   .< Int.mul n 2 >.  let a = let n = 100 in .~(f code)` (main: 200). A name
   an include generates after a splice is an error there, as written there
   it would be (`Module_scope.generated_after_value`, also judged by
   `Late.report`; main: the name passed through).
   Limitations: the local rule is conservative: code whose context reaches
   a splice only through monomorphic recursion or a later annotation is
   rejected even where every order would agree; the fix is an annotation or
   a `forget` around the splice, as the error says. Where sibling uses have
   types of their own, a member's uses of a sibling share one, so they
   disagree at the argument, but one disagreeing with the sibling's own
   definition is found once the component is inferred, and reported at the
   use (`f`), not at its argument. Late-entry errors are reported at the
   splice, not where the entry arrived (a watcher doesn't know where the
   unification it is run by is). Whether sibling uses get types of their own
   is decided from syntax (`Toplevel_binding.has_quoted_splice`: a splice
   inside a quote in a member, including the expansions known when the
   group is checked), as it is asked at a sibling's first use, before the
   member's splices are checked; deciding by whether a splice settles with
   an open context would mean splitting every recursive group's uses (losing
   errors at the use) or checking again. So a member whose quoted splice
   comes from an expansion only known as it is checked (`let f = .~(gen
   ())`, `gen` returning the quote of `f` above) shares its siblings'
   types. That doesn't decide its splice, which settled in `gen`, generalized
   there: unrecorded, `n` passes through when `f`'s code is checked again,
   in either order of `f` and `g`, so the example above prints 200 where
   the literal `f` is rejected (`Captured_late`).

`Embedded_at_unknown_type` carries the capture's type as a printed string.
Carrying the `Type.ty` instead prints it later, after later unification
(eg. with `<error>`) has changed it, so it needs a snapshot of the type at
report time first.

#### Code wire format (stage 3)

Decided: serialise `Type.ty` (not indices into program tables), and make
the C templates and the run-time AST one format.

**One encoding, one reader and one writer per side.** `Code_wire` (OCaml,
`lib/code_wire`) is the only OCaml code that reads or writes the format.
It writes templates from typed trees (`Static_lift` and `Persistent_lift`
call it, passing how a static reference is interned), and reads code
`stag_quote.c` wrote into `Run_code.Decoded`, replacing `Ast_decode`. In
C, `stag_quote.c`'s reader (templates into the refcounted C AST) and
writer (the C AST back out, for `Stag.Code.run`) are the only ones. The
tags (node kinds, var refs, providers, type entries, ...) are defined once,
in `Code_wire_tags` (OCaml, no dependencies). A generator writes
`c_runtime/stag_code_wire.h` from it at build time (a dune rule, also used
by the `-runtime stag` runtime's build), replacing the hand-written enums
in `stag_quote.h`. The erase layout descriptors and prelude case indices
stay in `stag_quote.h`: they are not code values.

**Layout** (little-endian; strings are `u32 len, bytes`):

    code      := "STGC" u16 version u16 0
                 u32 n_instances, instance*
                 u32 n_captures, capture*
                 u32 viewpoint id, loc
                 expr
    loc       := string file, u32 line, u32 col, u32 offset (start),
                 u32 line, u32 col, u32 offset (stop)
    instance  := u32 byte_length, type_table   (opaque to C)
    capture   := string name, i32 level, ty_ref, mode_const binding,
                 u32 scalar_bytes, u32 ptr_words
    ty_ref    := u32 instance, u32 entry of its type table
    expr      := u8 tag, ty_ref, payload       (patterns likewise)

- *References to statics* (decl refs, annotations, type expressions) are
  `u32` indices into the code's reference array, passed beside the bytes.
  For templates this is the `static_ptrs` static array of pointers. For
  code `stag_quote.c` writes, it is an array it builds in the same order.
  An annotation that is `Stag.Annot.none` is the index `no_ref`; no other
  reference may be.
  The two directions differ in nothing else. The old run format's inline
  `u64` addresses, its own annotation and persistent-local encodings, and
  its separate capture count are gone.
- *Idents* are `u64 stamp, string name, i32 level`. Both writers number
  stamps from 1 by first occurrence in the same traversal order, so writing
  the same tree from OCaml or from C gives the same bytes; the round-trip
  test compares exactly that. The C runtime numbers the binders it makes
  from `STAG_INITIAL_QUOTE_STAMP` as before, and its writer renumbers them.
- *Captures* (values the code embeds) form the code's capture table. Each
  has its real name (no `stag_capture__N`), its exact type, its binding
  mode and the box it is passed in. A node using one is the var ref
  `Capture i`, the index of its entry: both readers resolve it by index
  (an index out of the table is rejected) and make the capture's ident
  once, from its entry, so neither side matches captures by stamp, level
  or depth. A capture's stamp isn't written: it is no binder of the code.
  `Persistent_local` is left for a local the code has no capture for: a
  binder of the code at an earlier level of it, used inside a nested
  quote, or a local of code only ever erased (built without
  `-runtime-codegen`), which nothing runs.
  The values are passed beside the bytes (the boxes
  `stag_quote_build_captured` makes), in table order. A template's table
  replaces the separate capture descriptor `Quote_build_captured` was
  given. The JIT's `capture_ty` table and its `type_id`s, which were
  resolved through a program lowered again and trusted by digest, are
  removed.
- *Capture boxes*: a capture's entry has the layout of its box
  (`Run_code.Capture_box`: scalar bytes, then pointer words), as the code's
  builder laid it out. The JIT binds each capture from its box at the
  layout the run lowered it at, and rejects code whose box differs
  (`Jit.Session`): the box is a fact of the code, not a second copy of
  the run's layout that could drift.
- *Intrinsics* (`Inexpressible_intrinsic`) are their index in
  `Intrinsic.all`, which the generated header also lists by name for the C
  runtime's errors: never a printed form read back.
- *Viewpoint ids and sealed type ids* (`QUOTE`, `VIEWPOINT`, the header)
  stay program table indices. The C erase engine keys its seal table by
  them, so they are references, like decl refs. A sealed type id of none is
  `Code_wire_tags.no_sealed_ty` (`STAG_NO_SEALED_TY`), which no sealed type
  is; a code built in no viewpoint has `Code_wire_tags.no_viewpoint`
  (`STAG_NO_VIEWPOINT`). Only the OCaml reader range-checks viewpoint ids:
  the table is the program's (growing as the JIT compiles), and C only
  compares ids with its seal tables'.
- *Every node's type is as the place it is in sees it.* A code value's
  types are those of the viewpoint it was built in (code sealed by a
  signature is built inside the module, and sees its abstract types'
  definitions), which the header records, not a node: the code is
  `Run_code.Decoded.Code.viewpoint`, checked in it, and the C runtime keeps
  it beside the AST (`stag_code_t`). Only a splice puts code into another
  viewpoint: `stag_quote.c` (`in_code_viewpoint`) wraps the spliced code in
  a `VIEWPOINT` node of the spliced code's viewpoint and sealed by the
  splice's sealed type, typed with the hole's type, as the splice site sees
  it. So the run check unifies every node, viewpoint nodes too, with its
  recorded type, without exception; an earlier version wrapped the root in
  a viewpoint node typed with its body's type (as seen inside), and a
  splice wrapping it copied that type out, so sealed code spliced and run
  natively was typed with the module's representation type.
- *Location*: the header has the code's location, `Run_code.Expr.loc` of
  decoded code, so the run check's errors about the code as a whole (as
  S6's) are located as on the interpreters, which check the typed tree.
  Spliced code has the location of the code spliced into; nodes have none.
- *Versioning and validation*: both readers check the header's magic and
  version (a mismatch is fatal in C and an error in OCaml). Every count,
  index (reference, instance, type entry, capture, variable) and length is
  bounds-checked. Tags outside their enum are rejected, and the reader must
  consume exactly the bytes given. A type table is checked whole as it is
  read (`Type_table.of_entries`: references in range and of the kind they
  need; every cycle passes through a type constructor: an application, an
  arrow, a code type, a record or a variant, never only tuples, a row's
  rest or presences, which are no type), and a node's type must be a type
  entry of an instance, so materialising a node's type in the run check can't fail:
  malformed code is rejected before checking it.
  The malformed-input tests (`lib/code_wire/test`) run each corruption
  through both readers. The format is never stored: it only
  crosses between a program and the runtime it was built with. So there is
  no compatibility across versions, only detection.

**Types.** Each instance is a type table. Its entries are:

- types: `Con (canonical name, args)`, `Arrow (ty, ty, modes)`, `Tuple`,
  `Code (ty, row, side)`, `Record row`, `Variant row`, `Var n`;
- rows: `Empty`, `Extend (label, presence, presence, entry modes, ty,
  row)`, `Var n`;
- presences: `Present`, `Absent`, `Var n`;
- mode sides: `Fixed const`, `Var n`, `Var_at (n, locality)`;
- mode arguments: `Fixed (stage, provenance)`, `Var n`.

Entries refer to others by index, and to variables by a number within the
instance (one numbering per kind). Links are followed, so an alias is
written as its expansion. An entry may be reached from its own children
(through a type constructor: see validation above): a cyclic type, equi-recursive through a variable linked to a structure
containing it (`list['a] as 'a`, or a tuple through a record), is a cycle
of entries. The writer (`Type_table.Builder`) takes the index of a record
or variant (by its id, unique among them) before writing its children,
and that of the structure a linked variable leads to (keyed by the
variable's physical identity: variable ids are unique only per `Fresh`) only if
a cycle reaches the variable while the structure is written; other
entries are hash-consed. The reader (`Type_table.Materialiser`) makes each
entry once; an entry reached again while it is being made is a
placeholder variable, linked to the entry once made, as the cycle was
written. Mode constants are written per axis, by index.

- *One instance per evaluation of a template, and per splice*: the
  variables of a template's types are fresh each time it is built, and
  each time code is spliced, since two splices of one code value at
  different types must not share them. So `stag_quote.c` gives each build
  its own instance, and instantiating a code value where it is spliced
  (`inst_expr`) copies each of its instances once for that splice
  (`inst_ty_ref`). Its writer copies each instance's table once,
  renumbering instances.
- *What is serialised of a variable*: its sharing and its kind. For a mode
  variable of a capture's type, which the capture's instance fixed
  (`Mode_instance.fixed`), the constant it is fixed to is written instead. Its bounds are
  not written: row bounds, `If_present`, `If_assigned`, kept bounds, and a
  mode variable's other bounds. These are constraints the tree implies, and
  the run check derives them again from the tree, as it does now. Carrying
  them would mean carrying the constraint graph (with its locks, locations
  and viewpoints) for no constraint the check doesn't make itself.
- *Generic variables* (of a generalised `let` in the code, in its body's
  node types) are written as variables too: the check's own generalisation
  decides them. A decoded variable gets the rank of the scope the run
  check meets it in first, as a fresh variable of the check made there
  would; the variables of a generalised let's body are met inside it, so
  are generalisable there. Unification keeps the lesser rank, so a
  variable met first deeper and then further out is no longer generalised,
  as it would be in the check of the source.
- *Native types are exact*: `Static_lift` writes each node's type with the
  specialisation's `Mono_type.Subst` applied, as capture types are
  instantiated now. The only variables left are those of generalised lets
  in the code and unconstrained ones.
- *Goal (b) narrowed: exact types and constant modes, open modes solved
  again.* Each node's type is exact, and so is every mode the whole-program
  check made a constant. A mode variable the program left open stays a
  variable (but for a capture's type, which the captured value was made
  at: [`Captures.Modes`]), and the run check solves it again from the
  tree. Why: where an instance reads an open mode variable (its least
  solution, its upper bound on locality where values don't escape) is a
  choice of that instance, not a property of the code, and the run site
  chooses for itself the type it runs the code at
  ([`Mode_instance.close`], read through the run site's instance). A first
  version fixed them at the maker's instance's points, and code from an
  instance matched at a local result was rejected when run at a global
  one (`outside_quote`, `offsets`). Recording the open variables' bounds
  instead would mean the constraint graph on the wire (above). The
  interpreters' run copies solve these variables the same way.
- *Not shared with `Type_key`*: `Type_key.Moded` is a key (modes in a
  separate queue, cycles as markers, generic constraints, no way back to a
  `Type.ty`), while the wire needs a decodable table with sharing. Both are
  structural folds of `Type.ty` and stay separate.

**The run check with recorded types.** `Run_code.Decoded` nodes carry
their recorded type. Checking a decoded node unifies the type it infers
with the recorded one. A mismatch is a run check error: a bug in whatever
built the code, since the whole program checked it.

The check still runs: modes, the context row, seals and levels are derived
from the tree. Skipping it would need the mode constraint graph on the wire
(see above). What the recorded types change:

- a node's type is the one the whole-program check gave its instance,
  never one the run check re-derives differently (defaulting); its mode
  variables are solved by the run check;
- capture types come from the table, not from tables of a program lowered
  again;
- a capture whose recorded type has a variable no instance determined is a
  value embedded at a type unknown when the code was built. This is S6
  (`Embedded_at_unknown_type`, naming the capture), rejected on every
  engine.

The interpreters keep checking their typed trees as now. Their nodes'
types are their templates', shared with the program, and copying them per
run is what stage 2's run copy avoids.

**Ownership.** Every ident the decoder makes (binders and captures) is made
with the run's `Typed.Ident.Owner`, as the interpreters' run copies' are.
The check gives each its info once (`set_info`), and nothing outside the
run refers to them.

**Size and memory.** A node grows by its type reference (8 bytes). Each
instance adds its type table; entries are hash-consed within it, so a
template's table has one entry per distinct type, typically tens of
entries. A C AST node grows by an instance pointer and an index (16
bytes). Instances are refcounted and freed with the last node using them.
The JIT's capture-type table and per-capture type ids go away.

Gaps the closed value removes, as of merging the modules and modes audits:

- **Decoded toplevel references** (`Run_code.Decoded`, the JIT's tree) are
  structured names, so `check_run_code` re-derives their resolution
  (`Bound`, `Persistent` or `By_symbol`) where the typed tree reuses the
  static one. Serialise the static resolution with the reference.
- **`Static_lift` drops `Outside_quote` providers** of an implicit splice
  (only `Local` and `Toplevel` binders are serialised), so decoded code falls
  back to whether an entry's binder is in the enclosing quote. Serialise the
  provider (a tag in `stag_quote.c`'s implicit entries).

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

Baseline (2/12/2026, `main` at 8aef7c0d, 12 cores, load 5 to 12, so
instructions (`perf stat -e instructions:u`) are the stable figure; times
are `-timings` user time). `stag check`:

| program | instructions | time | where (`-timings`, profile) |
|---|---|---|---|
| `let x = 1` (prelude only) | 0.19G | 0.12s | parse 0.05s |
| `Core.Sexp.of_string s` | 1.07G | 0.7s | generalize 54%, typecheck 38%, parse 7% |
| `tests/core_list.stag` | 2.2G | 1.5s | generalize 54% (mode graph), GC 25% |
| `tests/core_derive_sexp.stag` | 9.2G | 4.8s | `Layout.of_shape` 45%, generalize 19% |

- The prelude is cheap, but a program pays for checking every stdlib `core`
  module it reaches, from source, each run: `Core.Sexp` alone is ~0.9G
  instructions (~0.4s). Nothing is cached across processes.
- `Graph.generalize` is the top hotspot in normal programs. Within it
  (core_list): `guarded_implied` 40%, `implied` 32%, `reduce` (the
  `derivable` search per constraint `Implied_constraints` leaves `Unknown`)
  15%. One generalization in `Core.Sexp` (492 kept nodes, 1137 constraints)
  is 75% of that module's mode-graph steps. The steps are cheap in number
  but costly each: polymorphic hash tables keyed by tuples, `out`/`steps`
  rebuilding filtered lists at every visit, `Path` allocation.
- `Layout.of_shape` is recomputed for every value compile-time code
  decodes (`Syntax_decode`, via `Runtime_types.layout`), and
  `Layout.niche_filled` is quadratic in a union's cases: 45% of
  `core_derive_sexp` (deriving decodes the syntax tree).
- GC is 20 to 25% throughout (`do_some_marking`, `oldify_one`).
- `stag test -compiled core_list.stag`: 2.4s, of which clang 1.8s (75%);
  lower 0.10s, Core IR verification 0.06s, LLVM emission 0.12s.
- Test suite: 8m40s wall, 44m user. Per-partition instructions, largest:
  `test_mode_fuzz` 171G, `test_mode_poly` 161G, `test_limits` 53G,
  `test_core_sexp` 53G, `test_corpus` (core_ir) 45G, `test_derive_sexp`
  28G, `test_eval_env` 17G (the run was cut off after `test_region_check`:
  llvm, runtime_eval, typecheck not measured). Each test checks its program
  and the stdlib modules it uses afresh.

Fixed so far (instructions, `stag check`):

| program | before | after |
|---|---|---|
| `Core.Sexp.of_string s` | 1.07G | 0.74G |
| `tests/core_list.stag` | 2.2G | 1.58G |
| `tests/core_derive_sexp.stag` | 9.2G | 3.5G |
| 400 generated functions | | 1.5G (100: 0.49G, linear) |

- `Runtime_types.layout` caches layouts by shape (`runtime.layout` cost
  test in `test_shape.ml`).
- `Graph.generalize`: searches mark nodes in place (a search stamp on each
  node) instead of polymorphic hash tables, `reduce` runs on numbered
  constraints with arrays, and `Morphism`s are interned and composed through
  a dense table. Same steps (`mode.graph`), each cheaper.
- `Floors.lower` returns a node's own bound without tables when nothing
  flows into it, and the projection oracle of the mode tests
  (`Mode_helpers.projection`) shares one `Floors` across its queries:
  `test_mode_fuzz` 171G to 85G, `test_mode_poly` 161G to 33G instructions.
- `Graph.add_edge'` skips inflationary self-edges and duplicate
  `(lo, morphism, hi)` edges (checked in place on `lo.succ`/`hi.pred`, so
  undo-safe), and `Graph.generalize` tracks whether `implied` reached any
  active dormant constraint in each direction and skips `guarded_implied`
  otherwise (`generalize` time/allocation on `core_list` -27%/-34%,
  `core_derive_sexp` -33%/-34%; guarded by `mode.graph` cost tests in
  `lib/mode/test/test_generalize.ml`).
- Compiled tests (`stag test -compiled`/`-differential`, `stag-build test`,
  and `lib/llvm/test` helpers except explicit `-O2`/tail-call tests) build
  at `-O0` by default (`stag test -compiled core_list.stag` clang 1.83s to
  0.63s), and `Stag_llvm.Compile` caches extracted runtime `.a` archives
  per process (`lib/llvm/test` disk outputs halved).

Left, by expected payoff:

- Stdlib modules were checked from source by every program and every test
  (`Core.Sexp` ~0.55G instructions each time), and the prelude's names
  registered per check (~3ms). Stage 1 (done): within a process, the prelude
  is declared once and split into units (each `Core.<M>`, and the rest;
  units that use each other are checked as one), each checked once on first
  use in an environment of its own (own id blocks, an interpreter of their own,
  `Undo.isolated`) and added to each check that uses it; uses of its
  toplevels see `Mode.Var.snapshot`s of their modes, so no check changes
  shared state (`Prelude_units`). Stage 2, left: an on-disk cache of checked
  units for `stag check` (units would need serializing: types, mode bounds,
  typed trees; ids are already per unit, so a unit's results don't depend on
  the check that triggered it). A single check now checks whole units rather
  than only the toplevels it uses (`test_core_sexp` +7%).
- The remaining typecheck cost is spread out: mode constraint propagation
  (`Var.all_axes`), `Graph.generalize` (`implied` / `reduce`), GC 20%.
- Test workloads rather than the compiler: `test_limits` (53G, runs to its
  fuel and time limits), `test_core_sexp` (51G, 80% in the treewalk
  interpreter running fuzz inputs), `test_mode_fuzz`'s round-trip oracle.
- Native: lowering, Core IR verification and LLVM emission are ~0.28s for
  `core_list`; compiled tests now default to `-O0` (~0.63s clang, cached
  after).
- Test suite after these: 5m19s wall, 26m user (load 6 to 10), from 8m40s
  and 44m.
- `Mode_model.reduce` (below) does not show in these programs: printing
  signatures is under 1%.

Longer term, replace in-process prelude sharing (and its planned on-disk
stage 2) with real separate compilation: each module (stdlib modules and
user libraries alike) is checked once into a serialized artefact holding its
checked interface (types, mode signatures, declarations) and, for native
builds, its compiled object, like OCaml's `.cmi`/`.cmx`/`.o`. Dependents load
artefacts instead of rechecking sources, and the build tool caches and
rebuilds them by content hash. It builds on modules step 1b's separate
checking against `.stagi` stubs; the hard parts are serializing mode-graph
state and compile-time evaluation results, and keeping splices that run a
dependency's code working.

Known hotspot:

- Printing modes reduces the candidate constraints in `Mode_model.reduce`:
  each one is dropped tentatively and checked by recomputing every node's
  bounds (`Mode_model.fixpoint`), so the work is the items times the graph.
  On deep chains of meets (`Offset.compose` or `Ptr.at` nested n deep) the
  `types.mode_model` counter grows worse than quadratically (8k steps at
  n=5, 0.68M at n=20, 60M at n=40; about 1.2s at n=40, 4s at n=60) and is
  the main cost beside the GC. Checking a tentative removal incrementally
  (from the dropped item's node only, or a decremental fixpoint) would make
  it about linear per item. The cost test in `test_typecheck_time.ml`
  records the growth.

## Future options

### Go-style mixed layout

Lay fields out in declaration order, scalars and pointers interleaved, with a
per-type pointer bitmap (and a `ptrdata`-like bound: where the last pointer
ends) for the GC, instead of a scalar part and a contiguous run of pointer
slots from two bases. Every place then has one address. Queued after modules
step 3 and before modules step 4 and coroutines, which it simplifies: a
coroutine frame is one block, so `resume` can take a plain `ptr`,
coroutines can sit inline in structs with `&` to them, and packages need no
hidden offset words. It replaces the dropped `mut` parameters too.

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

What gets simpler: `&` works on any place (`addressable`'s restriction goes),
so local writable `ptr`s do what `mut` parameters were for; fat pointers and
the hidden offset words of packages are no longer needed (an unsized value is
an address plus a descriptor); offsets are one word.

Costs: bitmap-driven scanning of mixed blocks and a larger header or a
descriptor lookup; copies of mixed values need a barrier per pointer word,
interleaved rather than over one run; under (a), less compact unions.

Size: comparable to section 1 or larger, as it touches the GC and every
backend's memory access; the typechecker and surface language barely change.

### Fat pointers

- Fat (two-base) pointers to values that mix scalars and pointers, as a
  lighter alternative to the above.

### `foreign` provenance for C memory

C's memory is a provenance, not a separate pointer type (it replaces the
planned `cptr[t]`), so there is one `ptr` with one set of operations, and
code can be polymorphic in where memory lives. Queued with the FFI pointer
work (`external` signatures taking or returning pointers), after the GC's
write-barrier step.

- **Lattice:** provenance becomes a diamond, `static ≤ gc`,
  `static ≤ foreign`, `gc ≤ external`, `foreign ≤ external`. `foreign` may
  reach memory the GC doesn't manage but nothing on the GC heap; `external`
  stays the top (either). The solver encodes it as two two-point axes,
  *reaches gc* and *reaches foreign*, so it still works on chains:
  `static` is neither, `external` both, and `const ⇒ static` becomes
  "reaches neither".
- **Safety from deep provenance:** a cell `ptr[t @@ foreign]` only receives
  values `≤ foreign` (pointer-free data, `static` data, other foreign
  pointers), never a GC pointer that C memory would hide from the collector.
  This is the restriction `cptr` would have imposed.
- **Where cells live:** only foreign allocators (`Foreign.malloc`, C
  functions returning pointers) create cells in C memory, and only with a
  modality excluding `gc`. So a cell whose modality may reach `gc` is always
  in stag's memory, and upcasting the pointer itself to `external` is
  harmless.
- **Write barriers by type:** a barrier is needed only when the cell may hold
  a GC pointer, which its modality (`ptr[t @@ m]`, invariant) says. Stores
  into cells whose `m` can't reach `gc` (`static`, `foreign`) have no
  barrier, wherever the cell is: C memory statically, and `static`-only cells
  on the GC heap too.
- **Locality:** foreign cells hold only `global` values, so no pointer to the
  data stack or a local block gets into C memory (cgo's rule).
- **Freeing:** `Unsafe.free`; using freed memory is undefined, as in C.
  Later: foreign arenas tied to a region, freed when it ends and checked by
  locality.

### Static views in code types

Code values do not carry per-value views at run time (see semantics.md,
Modules): views are recorded statically on ref nodes from the written path,
and typed code (` .~q`, `Stag.Code.run q`, including under `-runtime-codegen`)
re-checks from its quote's static viewpoint via `In_viewpoint`. Erasing code
quoted inside a hidden module and obtained through one of two views
produces view-less refs that are rejected as `Ambiguous_view` when
spliced. If the two-views erased-code case ever matters in practice, static
views in code types (tracked at type-checking time rather than attached to
values at run time) are a possible future extension.

### Canonical names are structured, and so are context labels

`Module_path.t` and `Canonical_name.t` name everything canonical: refs,
views, quote viewpoints, `Decl_name`, `Decl_ref`, `Module_scope` lookups,
types, constructors and fields (`Type.TCon`, `Type_env`'s tables,
`Typed.Constructor_ref` / `Record_type` / `Field_ref`, `Builtin_type`, `Prim`
and `Intrinsic` names, `Lift`, `Runtime_types.Resolver`, `Mono_type` keys),
and toplevel values: `Typed.Ident.name` is a `Value_name.t` (a local's
written name or a toplevel's `Canonical_name.t`), a toplevel's ident is a
`Typed.Toplevel_ident.t` (a `Canonical_name.t` and a stamp: binders, by-symbol
references, `Program_env.toplevels` keyed by `Canonical_name.t`), and so are
`Compile_time_c_calls`' externals, `Lsp.Index` labels and the typecheck errors
naming a toplevel, type or member. The prelude's names the compiler refers to
are `Prelude_name`'s. Builtins are `Canonical_name.toplevel` (the program
root, no segments); a future `Self` root goes in `Module_path.Root`. Labels of
code types' contexts are written names (see *Context labels* above). Only
tests read canonical forms back (`Stag_types_test_support.Canonical_form`).

Display-only strings that remain: `Duplicate_type_parameter.type_name` and
`Type_decl_check ~type_name` (a `with type` constraint's written name, else a
canonical one), and `Compiled.Global.name` (the symbol base, from
`Typed.Ident.to_string`). Row labels of records and variants are written
names.

`Round_trip.without_resolved` (a test-only comparison of printed syntax
sexps) still strips the prim module from `Decl_name.to_string_hum` text, as the
sexp of a `Decl_path.Resolved` has no root: comparing syntax structurally,
relating a `Resolved` to the `Root` path `Printer` prints for it, would remove
it. `Expansion.status` also still renders an unnameable declaration as a
`Path.name "<...>"`.

The `with` constraints of a signature's value items are checked only when
the signature is used (sealing, matching), not where the module type is
defined: `module type S = sig val f : 'a -> 'a with ..'a : pointer_free end`
and `sig val f : int with 'm <= _ end` are accepted until a module is
sealed with them, while an unbound type there is reported at once. The
same constraint check should run on value items when a signature is
elaborated, for every constraint kind at once: compiling each module type
once where it is defined (section 2, "Compiled signatures") does this.

The syntax splice an error of a deferred functor application is in (to
wrap it) is found in `Program_env.syntax_splices`, a table by the splice's
location that is never cleared, rather than carried with the application
from the scope that made it (`Scope.syntax_splice`): applications are made
in `Module_scope`, which has no expression scope. Recording the splice in
the application record when it is made would remove the table.

## Open questions

- `&` through constructor payloads (see section 1).
- `&a.[i]` of elements with pointers: disallow, or stop zeroing on
  `pop`/`clear`.
- Syntax: `=>>` and the `a => b` shorthand.
- Coroutine identity: an error on mismatched `'k` at first, or lambda sets
  from the start.

## Interface syntax for presence-guarded and row-bound constraints

Context entry modes are invariant under annotation. The read position could
be covariant and the write position contravariant; relax this later.

Sealing bounds (modes.md) composes row bounds only when one of the two has no
locks, so a bound implied only through two chains of locks is rejected.
The same holds on the implementation side: an implementation chaining locks
through one of its own variables (`..'b <= {..'d} under [closure 'm7]`,
`..'d <= {..'c} under [closure 'm6]`) is rejected against the signature it
entails, `..'b <= {..'c} under [closure 'm6; closure 'm7]`.

What `print-interface` prints that doesn't yet read back as sealing its
program (`lib/driver/test/cram/interface_round_trip.t`,
`stdlib_interfaces.t`, `test_interface_round_trip.ml`):

- A module alias of a sealed module doesn't re-seal (`tests/sealing.stag`).
- Modules made by struct quotes or declaration splices aren't found, and a
  function a toplevel splice uses before a later definition doesn't re-seal.
- Compile-time output of a program is printed into `print-interface`'s.

The checked-in `stdlib/core/*.stagi` interface files are currently overly
complicated (heavy with verbose mode and curry annotations) and should be
revisited in the future to simplify both the files themselves and signature
ergonomics.

### Error_sink: remaining gaps

`Error_sink.Reported.t` witnesses (a report's id, or a named
`Reported.Assume` reason) back `Already_reported`, failed components,
failed splices, failed declarations and quoted uses. A report suppressed as
explained by a witness whose report was later dropped (`retract`,
`isolated`) or abandoned is turned into an internal error at the end of the
check (`Program_env.dangling_explanations`), as is one noted
(`Program_env.note_explained`: quoted uses failed as a template or a
scheme did, nested functor-signature mismatches). Each sink has its own
identity: a witness of a prelude unit's own check is `Imported_unit` to
its users. A splice failing again once checked again replaces its first
witness (`Error_sink.replace`). Still trusted rather than checked:

- `Reported.Assume` reasons each name a check elsewhere that reports
  (`Seal_check`, `Seal_match`, `Cut_instance`, `Signature_check`,
  `Instance_code`, `Prelude_check`, `Alias_check`, `Splice_error`, ...).
  `Splice_error` is the weakest: a splice's failure is recorded for
  instances (`Splice_agreement.record_failure`) before its error is
  reported a few frames up. Redesign: report at the failure site with the
  wrappers (`Module_scope.within`, `Generated.wrap_error`) applied there.
- `isolated` returns errors without their witnesses, so code that reports
  them again (the nested functor-signature mismatches of `match_items`,
  `check_run_code`) can't `Error_sink.replace` the dropped witness; it
  notes or reports anew instead.
- `Component.fail`'s witness, and callers that drop `is_already_reported`
  errors without reporting or noting them.
- Module lookups return `Typecheck_error.t` for both "absent" and real
  errors, and many callers match `Error _ -> None` as "absent". A lookup
  result type separating the two would let those sites be audited by type.
- Elaboration callbacks (`~report : Typecheck_error.t -> unit` in
  `Module_scope`) don't return witnesses; drops there go through
  `Typecheck_error.explained_by`, typed and grep-able but not enforced.
- `Error_sink.create` is public within the library; only `Program_env`
  calls it, by convention.
