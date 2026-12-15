# Macros: `%apply`, `default %apply`, `%%apply`, and Signature Splices

Stag supports first-class compile-time AST macros on declarations, signature
items, and expressions, together with signature-level reflection
(`Stag.Sig_item.t`, `Stag.Module_type.t`, `Stag.Type_expr.t`) and signature
splices (`include .~e` in `sig ... end` and `.stagi`).

Macros are ordinary Stag functions evaluated at compile time—no separate PPX
toolchain or macro-argument grammar is needed.

---

## Surface Syntax and Types

### Per-item `%apply`

`kw%apply.Path.macro` is sugar for `kw%apply.(expr)`, allowing arbitrary
compile-time Stag expressions for arguments and composition:

```ocaml
(* Signature items (.stagi and sig ... end): Stag.Sig_item.t -> list[Stag.Sig_item.t] *)
val%apply.Stag.Sig.const_vals length : list['a] @ _ -> int @ _
val%apply.(Stag.Sig.modality ["portable"; "static"]) helper : string -> string

(* Structure declarations (struct ... end): Stag.Toplevel.t -> list[Stag.Toplevel.t] *)
type%apply.Core.Sexp.derive_decl color = Red | Green | Blue
let%apply.Trace.log f x = Int.add x 1
module%apply.Instrument M = struct ... end

(* Expressions (local let): Stag.Expr.t -> Stag.Expr.t *)
let%apply.Option.bind x = lookup k in
...
```

Supported declaration/signature keywords: `let`, `val`, `type`, `exception`,
`module`, `module type`, `implicit module`, and `include`. Multiple `%apply`
annotations on one item chain outer-to-inner.

### Block-level `include%apply`

For transforms that need context across multiple items (e.g. inspecting
`type t[...]` before rewriting `val`s):

```ocaml
include%apply.My_sig.rewrite (sig
  val f : int -> int
  val g : string -> string
end)

include%apply.My_struct.rewrite (struct
  let x = 1
  let y = 2
end)
```

Whole-block macros take `list[Stag.Sig_item.t] -> list[Stag.Sig_item.t]` in
signatures and `list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]` in structures.

### Positional `default %apply`

`default %apply.Path.macro` / `default %apply.(expr)` sets a positional,
block-scoped default per-item macro in both signatures (`.stagi` /
`sig ... end`) and structures (`struct ... end`). It replaces the removed
hardcoded `default @@ m` syntax:

```ocaml
(* In .stagi or sig ... end: *)
default %apply.Stag.Sig.const_vals
val length : list['a] @ _ -> int @ _
val empty : string @@ nonportable

(* Non-const modality default: *)
default %apply.(Stag.Sig.modality ["portable"; "static"])
val helper : string -> string

(* Clear the active default: *)
default %apply.Stag.Sig.id
```

And in a `struct ... end`:

```ocaml
default %apply.Core.Sexp.derive_decl
type color = Red | Green | Blue
type point = { x : int; y : int }
```

### Whole-file / whole-tail `%%apply`

`%%apply.Path.macro` / `%%apply.(expr)` transforms the entire remainder of the
enclosing structure or signature as a single list
(`list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]` or
`list[Stag.Sig_item.t] -> list[Stag.Sig_item.t]`):

```ocaml
%%apply.My_transform.wrap_all
let a = 1
let b = 2
```

### Signature splices (`include .~e`)

Signatures (`sig ... end` and `.stagi`) accept `include .~e` where
`e : list[Stag.Sig_item.t]`, evaluated at compile time during signature
elaboration:

```ocaml
module type S = sig
  include .~([Stag.Sig_item.Val
    {`name = "answer"; `mut_ = false; `ty = Stag.Type_expr.con "int" []}])
end
```

---

## Prelude & Core Helpers

- **`Stag.Sig`** (`stdlib/prelude/prelude.stag`):
  - `Stag.Sig.id : Stag.Sig_item.t -> list[Stag.Sig_item.t]`
  - `Stag.Sig.default_modality : Stag.Mode_expr.t -> Stag.Sig_item.t -> list[Stag.Sig_item.t]`
  - `Stag.Sig.modality : list[string] -> Stag.Sig_item.t -> list[Stag.Sig_item.t]`
  - `Stag.Sig.const_vals : Stag.Sig_item.t -> list[Stag.Sig_item.t]`
  - `Stag.Sig.concat_map`, `Stag.Sig.and_then`
- **`Stag.Mode_expr.Atom.of_string`** (`stdlib/prelude/prelude.stag`): maps
  atom names (`"const"`, `"portable"`, `"static"`, `"read_only"`, etc.) to
  `Stag.Mode_expr.Atom.t`.
- **`Stag.Type_expr` / `Stag.Mode_expr` / `Stag.Module_type` / `Stag.Sig_item`**:
  full AST reflection covering all type expressions (including `Curried_arrow`,
  `Bounded`, `Package`, `Implicit_arrow`, `Moded`, `Modality`, `Constrained`),
  mode expressions (including `Var_bounded`, `Axis_join`), and signature items.
- **`Core.Sexp.derive_decl`** (`stdlib/core/sexp.stag`):
  `Stag.Toplevel.t -> list[Stag.Toplevel.t]` wrapper for
  `type%apply.Core.Sexp.derive_decl` and `default %apply.Core.Sexp.derive_decl`
  that emits `[decl; include .~(.Core.Sexp.derive (type name[params...]))]`.

---

## Semantics

1. **Expansion phase (syntactic, before typechecking the item):**
   - `%apply`, `include%apply`, `default %apply`, `%%apply`, `let%apply`, and
     signature `include .~e` expand during compile-time splice expansion before
     the annotated item is typechecked.
   - Macros that need typed reflection (such as `Core.Sexp.derive_decl`) emit
     `[original_decl; include .~(Core.Sexp.derive (type name))]`, composing
     syntactic transformation with Stag's typed reflection.
2. **Positional block scoping of `default %apply`:**
   - Applies to all **subsequent** items in the enclosing `sig ... end` /
     `.stagi` / `struct ... end`.
   - Does not leak into nested submodules or nested `sig ... end` blocks.
   - A later `default %apply.G` replaces the active default;
     `default %apply.Stag.Sig.id` (or `default %apply.(fun x -> [x])`) clears it.
3. **Composition between `default %apply.D` and per-item `kw%apply.M`:**
   - **Outer-on-inner:** run `M` on the item first to produce `items'`, then
     apply `D` to every item in `items'`. Thus an active
     `default %apply.Stag.Sig.const_vals` attaches `@@ const` to generated
     `val`s (while leaving any `val` that already carries an explicit `@@ ...`
     modality untouched).
4. **Interface printing and `[%%generated]`:**
   - `stag print-interface` emits `default %apply.Stag.Sig.const_vals` (or
     `default %apply.(Stag.Sig.modality [...])` for other dominant modalities)
     when that saves writing modalities on `val` items.
   - `[%%generated]` blocks inspect preceding `default %apply` items
     structurally (`Stag.Sig.const_vals`, `Stag.Sig.id`, `Stag.Sig.modality`,
     `Stag.Sig.default_modality`) so generated `val`s omit redundant modalities.
5. **Locations, formatting, LSP, and functors:**
   - Reflected AST nodes preserve original `Loc.t` via `Relocate.Preserve` where
     untouched, while newly synthesised nodes inherit the `%apply` site via
     `Generated.wrap_error`.
   - `stag fmt` formats unexpanded `%apply` / `default %apply` / `%%apply`
     syntax directly; `stag check` and `stag lsp` hover show expanded types and
     signatures, and `textDocument/declaration` jumps to interface `val`s.
   - Inside functor bodies, `%apply` obeys `Splice_agreement` and
     no-compile-time-use-of-parameter rules automatically.
