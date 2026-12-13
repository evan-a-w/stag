# Macros: `%apply`, `default %apply`, and Signature Splices

Design notes for adding first-class declaration, signature-item, and expression
macros (`%apply`) together with signature-level reflection (`Stag.Sig_item.t`)
and `default %apply`, replacing hardcoded `default @@ m` (`Default_modality`)
and simplifying `.stagi` interface files and deriving.

## Motivation

1. **Simplifying `.stagi` files:** Today `stdlib/core/list.stagi` and
   `stdlib/core/map.stagi` repeat long mode-polymorphic signatures (`@ _`,
   `exclave('m0)`, `'m_elt` threading, and higher-order callback bounds) on
   almost every `val`, while `default @@ const` is a hardcoded special-case AST
   node wired through 14 compiler/LSP files just to attach one default modality.
2. **Ergonomic deriving and code transforms without external PPXs:** Stag
   already has compile-time evaluation and reflected syntax (`Stag.Toplevel.t`,
   `Stag.Expr.t`, `Stag.Type_expr.t`, `Stag.Mode_expr.t`). First-class `%apply`
   macros let ordinary Stag functions transform declarations, signature items,
   and expressions directly—covering `Sexp`/`Copy`/`Free`/`Eq`/`Show` deriving
   (in both `.stag` and `.stagi`), mode-policy shorthands, monadic `let`
   transforms, and module-level instrumentation under one mechanism.

---

## Surface Syntax and Types

### Per-item `%apply`

`kw%apply.Path.macro` is sugar for `kw%apply.(expr)`, allowing arbitrary
compile-time Stag expressions for arguments and composition without a separate
macro-argument syntax:

```ocaml
(* Signature items (.stagi and sig ... end): Stag.Sig_item.t -> list[Stag.Sig_item.t] *)
val%apply.Mode.read length : list['a] -> int
val%apply.(Mode.poly ~exclave:true) hd : list['a] -> option['a]
type%apply.Core.Sexp.sig_derive color = Red | Green | Blue

(* Structure declarations (struct ... end): Stag.Toplevel.t -> list[Stag.Toplevel.t] *)
type%apply.Core.Sexp.derive color = Red | Green | Blue
type%apply.(Derive.all [Core.Sexp.d; Core.Copy.d; Core.Eq.d]) point = { x : int; y : int }
let%apply.Trace.log f x = Int.add x 1
module%apply.Instrument M = struct ... end

(* Expressions / local let (optional, same pass): Stag.Expr.t -> Stag.Expr.t *)
let%apply.Option.bind x = lookup k in
...
```

Supported declaration/signature keywords: `let`, `val`, `type`, `exception`,
`module`, `module type`, and `include`.

### Block-level `include%apply`

For whole-signature transforms that need context across multiple items (e.g.
inspecting `type t[...]` before rewriting `val`s):

```ocaml
include%apply.Map_sig.with_modes (sig
  val find : ('a -> 'b -> int) -> t['b, 'c] -> 'a -> option['c]
  val mem  : ('a -> 'b -> int) -> t['b, 'c] -> 'a -> bool
  val iter : ('a -> 'b -> 'c) -> t['a, 'b] -> unit
end)
```

Whole-block macros take `list[Stag.Sig_item.t] -> list[Stag.Sig_item.t]` (or
`list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]` for `include%apply.F (struct ... end)`).
Any per-item macro lifts trivially via `List.concat_map`.

### Positional `default %apply` (replacing `default @@ m`)

`default %apply.Path.macro` / `default %apply.(expr)` generalises
`Sig_val.apply_defaults` (`default @@ const`) into a positional, block-scoped
default macro in both signatures (`.stagi` / `sig ... end`) and structures
(`struct ... end`):

```ocaml
(* In stdlib/core/list.stagi or map.stagi: *)
default %apply.Stag.Sig.const_vals
(* replaces `default @@ const` *)

default %apply.(Stag.Sig.const_vals >> Map_sig.with_modes)
val find : ('a -> 'b -> int) -> t['b, 'c] -> 'a -> option['c]
val mem  : ('a -> 'b -> int) -> t['b, 'c] -> 'a -> bool

(* Switch or clear defaults midway through a block: *)
default %apply.Stag.Sig.const_vals
val cardinal : t['a, 'b, _] @ _ -> int @ _

default %apply.Stag.Sig.id   (* clears default *)
```

And in a `struct ... end`:

```ocaml
default %apply.Core.Sexp.derive_types
type a = ...
type b = ...
```

---

## Semantics

1. **Expansion phase (syntactic, before typechecking the item):**
   - `%apply` runs during declaration / signature / expression splice expansion
     (alongside existing `include .~e` and `module M = .~e`), before the
     annotated item is typechecked.
   - Macros that need typed reflection (such as `Core.Sexp.derive` resolving
     field types across modules) simply return
     `[original_decl; include .~(Core.Sexp.derive (type name))]`, composing
     syntactic transformation with Stag's existing typed reflection cleanly.
2. **Positional block scoping of `default %apply`:**
   - Applies to all **subsequent** items in the enclosing `sig ... end` /
     `.stagi` / `struct ... end`, matching `default @@ m`'s existing rule.
   - Does not leak out of nested submodules or nested `sig ... end` blocks.
   - A later `default %apply.G` replaces the active default; `default %apply.Stag.Sig.id`
     (or `default %apply.(fun x -> [x])`) clears it.
3. **Composition between `default %apply.D` and per-item `kw%apply.M`:**
   - **Outer-on-inner:** run `M` on the item first to produce `items'`, then
     apply `D` to every item in `items'`. Thus `type%apply.Core.Sexp.sig_derive`
     emits `type` + `val` items, and an active `default %apply.Stag.Sig.const_vals`
     automatically adds `@@ const` to the generated `val`s (while skipping any
     `val` that already carries an explicit `@@ ...` modality).
4. **Replacing `Default_modality`:**
   - Once `default %apply` lands, `Default_modality` (`default @@ m`) can be
     deleted from the AST, parser, printer, typechecker, and LSP (~14 files) in
     favour of `default %apply.Stag.Sig.const_vals` (or
     `default %apply.(Stag.Sig.default_modality ...)`).
5. **Boundaries with `.stagi` separate checking and core mode ergonomics:**
   - Because `.stagi` files are checked independently of `.stag`, `.stagi`
     macros express intentional API mode policies rather than inferring
     constraints from `.stag`.
   - Core mode-signature ergonomics (simplifying verbose printed constraints
     such as `release(locality('m0)) <= locality('m0)` and currying defaults)
     remain complementary so hover types, `stag check`, and error messages stay
     readable; `%apply` also lets us prototype mode shorthands in library code
     before committing them to core syntax.
6. **Prelude bootstrapping:**
   - Because `stdlib/core/*.stagi` is part of the prelude itself, the base
     signature helpers (`Stag.Sig_item`, `Stag.Module_type`, `Stag.Sig.const_vals`,
     `Stag.Sig.default_modality`, `Stag.Sig.id`) live in
     `stdlib/prelude/prelude.stag`, which is checked before `stdlib/core/*.stag*`.
7. **Hygiene, locations, LSP, formatter, and functors:**
   - Reflected AST nodes preserve original `Loc.t` where untouched, while newly
     synthesised nodes inherit the `%apply` site via `Generated.wrap_error`.
   - `stag fmt` formats unexpanded `%apply` / `default %apply` syntax directly;
     `stag check` and `stag lsp` hover show the expanded types/signatures.
   - Inside functor bodies, `%apply` obeys existing `Splice_agreement` and
     no-compile-time-use-of-parameter rules automatically.
   - In `stag-build` separate checking, `.stagi` files using prelude macros
     stub cleanly; `.stagi` files calling user-library macros fall back to
     evaluating the dependency's compile-time code (as `.stag` splices do).

---

## Implementation Plan

1. **Signature reflection and signature splices (`stdlib/prelude/prelude.stag`, `lib/syntax/`, `lib/treewalk/`, `lib/runtime_eval/`, `lib/typecheck/`):**
   - Expose `Stag.Sig_item.t`, `Stag.Module_type.t`, and helpers (`Stag.Sig.id`,
     `Stag.Sig.const_vals`, `Stag.Sig.default_modality`, arrow/mode combinators)
     in `stdlib/prelude/prelude.stag`.
   - Support `include .~e` in signatures (`sig ... end` and `.stagi`), evaluated
     during `Compiled_sig_elab` and `Interface_stub`.
2. **Syntax, parser, printer, formatter, LSP, VS Code:**
   - Parse and print `kw%apply.Path.macro`, `kw%apply.(expr)`, `include%apply`,
     and `default %apply.Path.macro` / `default %apply.(expr)` (in signatures
     and structures, plus `let%apply` expressions).
   - Update `lib/lsp/` (symbols, syntax names, hover showing expanded types,
     go-to-definition) and `editors/vscode/` grammar + tests.
3. **Expansion pass (`lib/typecheck/`):**
   - Expand per-item `%apply`, block `include%apply`, and positional
     `default %apply` (outer-on-inner composition) in structures, signatures,
     and expressions, wired through `Generated.wrap_error` and `Splice_agreement`.
4. **Cleanup & stdlib migration:**
   - Remove hardcoded `Default_modality` (`default @@ m`) once migrated to
     `default %apply.Stag.Sig.const_vals`.
   - Simplify `stdlib/core/*.stagi` (starting with `list.stagi` and `map.stagi`)
     and add `Core.Sexp.sig_derive` / `type%apply.Core.Sexp.derive` wrappers
     (and later `Copy`/`Free`/`Eq`/`Show` in M4).
