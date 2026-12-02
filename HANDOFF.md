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
  `(index+1) * block` (block = 2^31 / (units+1), ~150M; `finish` and
  `check_program_ids` raise if a unit or program overflows its block), a real
  interpreter of the check's kind (`Interpreter.create_like`) knowing only the
  unit's dependencies, so prelude splices work, under
  `Undo.isolated` (new: like `permanent`, but also resets `suspended` and the
  settled queue, so the unit's check doesn't depend on where it was triggered).
  Units it uses are imported into its env the same way (deps recorded).
- Units with `let mut` or weak (ungeneralized) toplevels are not shared:
  each check that uses them gets its own copy (still in its own id block).
- Errors are attributed (`Imports.Attribution`): to the toplevel being
  checked, or to the type/exception declaration; a check reports them when it
  first uses that toplevel (with what it used) or looks up that declaration.
  Uses are recorded for toplevel and declaration users alike, and those made
  outside any (eg. while declaring) are the unit's, reported when it's added.
  Each attribution's errors and first uses are one sequence in report order
  (`Imports.Item`), replayed in that order. A unit's errors are kept as raw reports (`Imports.Report`: `once`,
  `component`, `fallback`), not deduplicated, so a check's `shown` picks them
  with its own; errors of its dependencies are dropped from it (reached
  through the recorded uses instead). Every use of a `Done` toplevel goes
  through `Program_env.imported_entry`. The `Type_env` found hook
  (`Program_env.set_import`) both records and reports declaration uses.
- Errors `Type_env` reports (declarations', reported once and cached) survive
  `Program_env.isolated` (`report_declaration`).
- Exceptions whose arguments don't check are marked failed and reported once,
  like types. `freeze` also forces failed declarations' caches. Type splices'
  states live in a check's own `Type_env`, never in a `Slice`.
- Prelude toplevel idents print without stamps only when registered
  (`Typed.Ident.mark_prelude_toplevel`, a weak set).
- Prelude splices run once per process (per shared unit), output dropped,
  fixed limits: documented in prelude_units.mli and docs/semantics.md.
  A program's `sccs`/`allocations` include only the unit components it uses.
- Finished declarations' lazy caches (`value_parameters`, `variances`) are
  filled in `finish` (`Type_env.freeze`), so checks never write to them.
- The finished unit (`Checked_unit.t`): its Done toplevels, a `Type_env.Slice` of its
  declarations (all checked, so nothing lazy is mutated later), checked type
  decls, ident infos, sccs + allocations, mutable idents, errors.
- `Program_env.add_unit` (state in `Program_env.imports : Imports.t`) adds a unit (after its deps) to a check: tables, and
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

## Status

Done: units with cycle merging, per-toplevel error attribution (errors of a
unit toplevel reported in a check at its first use, with what it used),
equivalence + Work tests (lib/driver/test/test_prelude_sharing.ml), full
suite passing. After review fixes: full suite 3397G instructions, 990s user
(baseline 4967G, 1956s).

## Baseline (before)

instructions:u, lib/driver test runner partitions: test_mutability 1.709G,
test_typecheck 4.635G, test_core_sexp 51.44G, test_signature 0.372G,
test_derive_sexp 19.11G. Full `dune build @runtest --force`: 4967G
instructions, 1956s user. Script: /tmp/perfi.sh (perf via
`nix shell nixpkgs#perf`).
