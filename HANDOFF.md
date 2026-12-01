# Handoff: `mut` place parameters (plans.md §1, step 4 part A)

## Done (committed)

- Syntax: `Annot.t` has `mut_ : bool` (`(mut n)`, `(mut n : int)`);
  `Expr.Mut_arg` is `(mut e)` at a call site. `mut t -> u` parses as
  `Arrow (Mut t, u)`. Printer, relocate, traverse, lsp, erase handle both;
  `Lift` raises on them (quotes).
- Typed IR: `Typed.Expr.Desc.Mut_arg of 'e` (its type is `mut[τ]`, the place
  inside is typed at `τ`).
- Typing (done):
  - `Type.mut_`/`of_mut`/`mut_name` (`TCon ("mut", [ATy a])`, invariant in
    `Type_env.variances`); arrows print it as `mut a -> b`; `Type_env`
    elaborates `Mut` in an arrow's domain.
  - `Unify` refuses to bind a type variable to `mut[_]` (`Structural_mismatch`).
  - `Function_type.create`: a `mut` param's arrow argument is `mut[τ]`, the
    param is bound at `τ`, added to `mutable_idents` and
    `Program_env.mut_params`.
  - `Typecheck.application_type`: `f (mut place)` via `mut_place_type`
    (let-mut/toplevel-mut/mut-param var, fields of one, `p.*…`, `a.[i]`, `.@`;
    box rejected; pointer must be writable via `Mode_rules.writable` on the
    argument's expected mode). A spine with a `mut` arg is typed `nontail`
    (always, conservatively, not only for caller-local places).
  - `Mut_arg` anywhere else: error. Saturation and exclusivity:
    `Mut_args.check` at the spine top (`Mut_args.in_spine`); result must not be
    an arrow (`Mut_args.complete`, deferred while a type variable); places = root ident + steps
    (Field/Deref/Any for index and offset), overlap = prefix; mut vs mut and
    mut vs any place accessed by another argument (incl. indices of mut
    places). Aliasing via pointers/closures unchecked.
  - Capture: `Uses.use_entry` errors when a mut param is used across a
    Closure/Quote/Splice lock. `&n` of a mut param rejected in `address_var`.
  - New error kind `Mut_misuse of string`; `Mut_unsupported` now unused by
    the typechecker (still exists).
- `runtime_eval/lower.ml`, `core_ir/static_lift.ml`: `Mut_arg` gives a "not
  yet supported" error.
- Tests: `lib/driver/test/test_mut_param.ml` (every rule above).

## Modes of mut parameters (done, 213220c8)

- The arrow's argument mode carries the place's mode (no mode in `mut[τ]`):
  `Arrow_modes.sub ~invariant_arg` equates it when either arrow's argument
  is `mut[_]` (unify.ml `sub_ty'`), so instances can't weaken it.
- Callee: `Mode_rules.Function.mut_param` gives the param's entry a `held`
  h' with arg ≤borrow h', h' ≤release arg, h' ≤ regional, h' ≥ portable
  stage. Assignments use it as for `let mut`, so a callee-local value can't
  be stored (test "modes: the callee stores only what outlives the call").
- Caller: `mut_place_type` (typecheck.ml) now types the place as root +
  fields (like `address_type`) and calls `Mode_rules.mut_arg`: the place's
  read mode joins the argument (copy-in), and `arg_mode` must be storable:
  `Variable` (let mut / mut param / toplevel, via `assigned`, the core of
  `assign`, incl. closure/region locks) or `Cell` (pointee/array: writable
  block, global locality), plus `fits` the path's modality.
- `mut a.[i]` on a read_only array: rejected (array evaluated, `writable`).
- `incr y` / `plain (mut y)`: unification reason `Mut_place`, printed as
  "Only a [mut] parameter takes a place, and it is passed as [(mut place)]."
  (`plain (mut y)` also still reports "must be complete").
- Signatures of mut params now show `portable <= 'm0`.

## Treewalk (done)

- `Value.Mut_ref { cell; path }` is what a mut param's slot holds.
  `Mut_arg place` evaluates `store_place` (bounds-checking `a.[i]` at the
  call) to a `Mut_ref`; `lookup` of such a slot loads through it, `Assign`
  stores through it, and `store_place` of its `Var` returns its cell/path (so
  passing on and `mut x.f` of a mut param work). `store_place` now also takes
  toplevel vars (forcing them).
- By reference: a callee's write before it raises is seen by the caller
  (test `written_before_raise`); backends should match.
- Tests: the `eval:` tests at the end of `test_mut_param.ml`.
- Saturation of a spine whose result is still a type variable (eg. a
  recursive call) is deferred: `Program_env.defer`/`settle` (settled after
  each toplevel, finally at the end of `check_module`, the prelude, and within
  `isolated`); a variable still unknown at the end is an error. Note: the
  recursive mut functions in the tests infer `nonportable <= 'm0` on the
  param (non-recursive: `portable <= 'm0`); not investigated.
- Differential corpus candidates (once Runtime_eval/native support it): the
  programs of the `eval:` tests (each place kind, passing on, recursion via
  a pointee field, swap, write-before-raise, out-of-bounds element raising
  before the callee runs).

## Next steps

1. Core IR / LLVM; differential tests.
2. Docs: syntax.md, semantics.md, modes.md; update plans.md §1.
