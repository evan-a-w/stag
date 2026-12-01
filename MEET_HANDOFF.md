# Meet of mode variables: handoff

Task: make `meet(m1, m2)` (and maybe `join`) of mode variables expressible so
`Ptr.at`, `Box.at`, `Offset.compose` become ordinary prelude functions (see the
original task text: syntax sugar in type positions, exact solver constraint kept
in schemes, exact round-tripping printing, delete special typing, tests, docs).

## Done

### Commit 1 (solver, lib/mode) — pushed
- `Graph.add_meet a b c reasons`: `meet(a, b) <= c` on one axis (identity
  morphisms only). Node field `meets`, record `meet {a; b; c; meet_reasons;
  mutable resolved}`.
- Propagation (graph.ml, `raise_lower`/`lower_upper` are now wrappers over
  `raise_lower_edges`/`lower_upper_edges`, all in one `let rec ... and`):
  raising `a`/`b` raises `c` to `min(a.lower, b.lower)`; `resolve` turns the meet
  into an edge once `a.lower > c.upper` (then `b <= c`), or vice versa, or once
  `a`/`b` is fixed (`b <= meet_with(a)(c)`). Undoable via `log`.
- Generalisation: `generalize` expands the kept set with every local node
  reachable (through succ/pred edges among local nodes) that has an unresolved
  meet, plus the meet's local participants (meets can't be summarized by edges).
  Unresolved meets with no generic (other-scheme) participant are stored once in
  `Generic.scheme_meets` (on the first kept node by id) and re-added on
  `Instance.instantiate`. Sexp prints them as `((meet mA mB) <= mC)`.
- `Floors.lower`, `raised`, `lower_sources`, `lower_assuming` account for meets
  (lower bound of c from a, b).
- `Var.submode_meets a b c` / `Var.submode_meets_on a b c axis`.
- Tests: 3 expect tests at the end of lib/mode/test/test_generalize.ml.
- Weak variables: `default_to_lower` can't fail with meets (least solution
  argument); `default_to_upper` may in theory (still `ok_exn`) — revisit.

### Commit 2 (syntax, `with` clauses) — see git log
- `Mode_expr.Term.Meet_terms of t * t`: `meet('m, 'n) <= 'o` (whole variables)
  and `meet(stage('m), stage('n)) <= stage('o)` (plain axis terms only, same
  axis, left of `<=` only). Parser: `meet(t, X)` is the old atom form when `X`
  is an atom not followed by `(`, else `Meet_terms`.
- Threaded through lift.ml, relocate.ml, runtime_eval syntax_decode.ml,
  treewalk syntax_value.ml, prelude.stag `Stag.Mode_expr.Term.Meet_terms`.
- type_env.ml `submode`: `Meet_terms` case calls `Var.submode_meets(_on)`.
- Test "meets of mode variables" at the end of
  lib/driver/test/test_mode_poly.ml: errors, enforcement through instances.

### Commit 3 (printing)
- `Graph.meets`/`Var.Node.meets` (unresolved meets of a node). `Mode_closure.create`
  takes solver nodes. `Mode_model.Item.Meets` (propagated in `lows`/`raise_`,
  never dropped). `Mode_printing.settle` collects meets reachable from counted
  vars; participants not counted are `internal` nodes (named, no plain pairs,
  no hidden axes); prints `meet('a, 'b) <= 'c` when on all 4 axes, else per
  axis. Tests: "meets print exactly" in test_mode_poly.ml (round trips).


### Commit 4 (type-position sugar)
- `Mode_expr.Meet_vars of string * string`: `ptr['a @@ meet('m, 'n)]` (mode
  arguments in annotations only; errors as a value mode, in `with` clauses and
  in declarations). `Type_env` `mode_arg`: fresh `c` with `c <= m`, `c <= n`,
  `meet(m, n) <= c` on stage and provenance. Threaded through lift, decoders,
  prelude.stag. Printing stays in the `with` form (a fresh variable plus
  per-axis meets), which round-trips exactly; no sugar printing.
- Test "meet as a mode argument" in test_mode_poly.ml.


### Commit 5 (prelude, item 3)
- `Mode_rules.meet_cells` of two variables: fresh `c`, `c <= a`, `c <= b`,
  `meet(a, b) <= c` (stage, provenance). So `&p.*.@o` and the
  `Offset_compose` intrinsic are exact.
- `offset_application`/`compose_type` deleted from typecheck.ml: `Ptr.at`,
  `Box.at` are annotated prelude functions (`ptr['a @@ meet('m, 'n)]`);
  `Offset.compose = Intrinsic.offset_compose` stays unannotated (its inferred
  type is exact). Annotating it as
  `offset['s, 'a @@ 'm] -> offset['a, 'b @@ 'n] -> offset['s, 'b @@ meet('m, 'n)]`
  made lib/driver/test/cram/build_runtime_codegen.t's bench too slow
  (< 3 samples in 3s): cause not investigated (scheme meets re-added on every
  instantiation? run-time typechecking of the prelude?).
- `Ptr.at p o` is now a call (test_native_differential, corpus fn counts).
- Cosmetic: the `at` signatures print `stage('m5) <= stage('m1) and
  provenance('m5) <= provenance('m1)` where `'m5 <= 'm1` would do.


### Commit 6 (tests, part of item 4)
- test_offset.ml: "[Ptr.at] and [Offset.compose] are first class" (generality
  of instances, passing `Ptr.at` as an argument) and "offsets in run code"
  (`&`, offset literals, `Ptr.at`, `Offset.compose` under `Stag.Code.run`).

## Not done (in order)
4. Remaining tests: mode fuzz (lib/driver/test/test_mode_fuzz.ml) coverage
   for meets (`with meet(...)` and `@@ meet(...)` in generated signatures).
5. `join`: not implemented (task allows only-as-sugar if not cheap).
6. Docs: docs/modes.md (Offsets paragraph ~line 100 describes the old
   two-variable fallback; the `with` constraint table ~290-330), docs/syntax.md.
