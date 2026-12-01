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
    `Mut_args.check` at the spine top (`Mut_args.in_spine`): result must not be
    an arrow or unresolved var; places = root ident + steps
    (Field/Deref/Any for index and offset), overlap = prefix; mut vs mut and
    mut vs any place accessed by another argument (incl. indices of mut
    places). Aliasing via pointers/closures unchecked.
  - Capture: `Uses.use_entry` errors when a mut param is used across a
    Closure/Quote/Splice lock. `&n` of a mut param rejected in `address_var`.
  - New error kind `Mut_misuse of string`; `Mut_unsupported` now unused by
    the typechecker (still exists).
- Treewalk, `runtime_eval/lower.ml`, `core_ir/static_lift.ml`: `Mut_arg` gives
  a "not yet supported" error.
- Tests: `lib/driver/test/test_mut_param.ml` (every rule above).

## Known gaps (typing)

- `mut a.[i]` of a `read_only` array is accepted: `Mode_rules.array_index`
  doesn't propagate read_only to the element (`array_index_set` checks
  `writable` on the array mode). Fix: let `mut_place_type` request a writable
  array (e.g. a flag threaded to the `Index` case / `array_index`).
- Modes of copy-out: the place's read mode flows into the argument (copy-in)
  only. Assigning to a mut param in the callee has `held = None` in
  `assign_type`, so nothing constrains what is stored (e.g. a local value
  could escape into the caller's place). Plan: give mut params a held/binding
  mode equal to the arg mode, and at the call site require the arg mode to
  fit the place's storable mode (as `Mode_rules.store` / `assign` do).
- Error for `incr y` (non-mut arg to a mut param) reads
  "has type mut[int] but expected '_a": add a dedicated unification reason.

## Decisions (agreed)

See plans.md §1. Treewalk plan: add `Value.Mut_ref of { cell; path }` (what a
mut param's slot holds). `Mut_arg place` evaluates `store_place` to a
`Mut_ref`; `lookup` of a slot holding `Mut_ref` loads through it;
`Assign` to such a slot stores through it; `store_place` of `Var` whose slot
holds `Mut_ref` returns its `{cell; path}`.

## Next steps

1. Fix the typing gaps above.
2. Treewalk as above; tests (callee writes visible; field/element/pointee).
3. Core IR / LLVM; differential tests.
4. Docs: syntax.md, semantics.md, modes.md; update plans.md §1.
