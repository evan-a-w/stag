# Check cache in process (stage 1) — handoff

## Design (as implemented, WIP)

The prelude is split into **units**: each `Core.<M>` module, and the rest
(`prelude`). `Prelude_units` (lib/typecheck/src/prelude_units.ml):

- `find toplevels ~const_toplevels` gives one shared `t` per prelude list
  (physical key, ephemeron buckets, so a dropped checkout prelude is freed),
  per `const_toplevels`. `set_sharing false` makes every check build its own
  (the "without cache" mode for the equivalence test).
- `create` declares the prelude's names once (`Module_scope.add` into a shared
  prelude scope), recording each declaration under its unit, plus externals and
  declaration errors.
- A unit is checked once, lazily, when a check first looks up one of its names
  (`Program_env.find_toplevel` / `Type_env.find` miss → `import` hook). It is
  checked by `Typecheck.check_unit` in its **own** `Program_env`: own `Fresh`,
  stamps, mode ids, layout ids and allocation ids, all starting at
  `(index+1) * 1e9`, an inert interpreter (`Interpreter.inert`), under
  `Undo.isolated` (new: like `permanent`, but also resets `suspended` and the
  settled queue, so the unit's check doesn't depend on where it was triggered).
  Units it uses are imported into its env the same way (deps recorded).
- The finished unit (`Unit.t`): its Done toplevels, a `Type_env.Slice` of its
  declarations (all checked, so nothing lazy is mutated later), checked type
  decls, ident infos, sccs + allocations, mutable idents, errors.
- `Program_env.add_unit` adds a unit (after its deps) to a check: tables, and
  tells the check's interpreter of its type decls, ident infos and sccs.
- Uses of an imported toplevel go through `Program_env.imported_entry`, which
  replaces its mode (and `held`) with a `Mode.Var.snapshot` (new
  `Graph.snapshot`: same bounds and reasons, no edges), one per toplevel per
  check, so a check never constrains shared mode nodes. Many prelude toplevel
  modes are not fixed at finish, so this matters.
- `Program_env.isolated` re-adds the infos/errors of units imported inside it.
- `Typecheck.typecheck` uses this; `check_prelude` and `prelude_signature` still
  use the old single-env `add_prelude` path.

Determinism: a check's ids never depend on which units were checked before,
since units use their own id blocks and snapshots take ids from the check's
own `Id_source` in use order. Expect: many expect-test diffs (user type-var
numbers no longer interleave with prelude checking; prelude idents print as
e.g. `prelude.Ptr.make/1000000020`; sccs order: units first).

## Left to do

- Run targeted tests, inspect diffs (semantic ones vs renumbering), promote.
- Check `Graph.snapshot`'s raise (unresolved dormant/meets) never fires.
- Risks to verify: typed trees / schemes of units mutated by later passes
  (lowering, runtime_eval); `Decl.t` memo fields (`value_parameters`,
  `variances`) set by checks (same values, believed harmless).
- Equivalence test: corpus/error/Core.Sexp programs, sharing on vs off, several
  orders, byte-for-byte; `Work` test (`typecheck.prelude_units`) showing each
  unit checked once over N checks.
- Measurements (baseline below), docs/plans.md §5 update, review.

## Baseline (before)

instructions:u, lib/driver test runner partitions: test_mutability 1.709G,
test_typecheck 4.635G, test_core_sexp 51.44G, test_signature 0.372G,
test_derive_sexp 19.11G. Full `dune build @runtest --force`: 4967G
instructions, 1956s user. Script: /tmp/perfi.sh (perf via
`nix shell nixpkgs#perf`).
