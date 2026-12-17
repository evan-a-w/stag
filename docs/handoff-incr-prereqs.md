# Handoff: fix/incr-prereqs (agent a31)

The last commit ("😊", WIP) is uncommitted work in progress, committed as it was.
It **may not fully build**: `lib/js/src/js_size.ml/.mli` (new, started) hasn't
been compiled yet. The commits before it (5c458cd5 and earlier) are complete
and reviewed.

## Done (committed before the WIP commit)
- de6f7fef: formatting.
- 19e9be69: `time_limit = None` in 5 interpreter differential/corpus tests.
- fcb72310: `stag test -js` / `stag-build test -js`, the JS test harness
  (`$runTests`, `$testMarker`, `$fdOffset`), `Runner_process.spawn ~args`,
  and the cram test `test_js.t`.
- cd808222: review fixes F1–F4 (argument views, `same_held`,
  `Sealed_frame_holds_instance_type`, `Frame_decl.Held.is_stored`,
  `mark_resumed_through_frame`), with tests and plans.md.
- 5c458cd5: `Suspension_plan` `let _` fix, a JS test, and a plans.md JS gap
  entry on `size_of`. That entry is now outdated: rewrite it for the
  per-backend size model below.

## In the WIP commit (a37 review findings; reproducers in /tmp/review13-repro, run.sh)
1. **HIGH e2_inside_call**: argument views redesigned.
   - `Module_scope.Argument_view.t = { arg; seen_from }`, where `seen_from` is
     the argument's own module scope (`implicit_specialize.ml`:
     `arg_path_and_scopes` / `row_scopes`; inline specialisation in
     typecheck.ml: `find_module_at_path after_scope.module_ lm.path`).
   - `argument_seen_from` (module_scope.ml) is used by `type_visibility`,
     `unview_for_viewpoint` and `Type_env.elaborate_con`.
   - `open_type_for_viewpoint_once` opens argument names to a fixpoint at
     `seen_from` (`open_argument_type`, `max_open_rounds`).
   - Removed: `argument_view`, `open_argument_types`, `alias_mentions` and the
     lazy `Hashtbl.keys` scan.
   - In typecheck.ml's static_call, `spec_ty` and `call_ty` are opened at the
     specialisation's module before `subtypes_specialisation`.
   - **Last edit, not yet built or tested:** `argument_seen_from` now matches
     only names *under* `arg`. The old rule also matched names whose module is
     a *prefix* of `arg`, which wrongly viewed every enclosing module's types
     (e.g. `C.wrap`) through the argument.
   - With the prefix rule, these regressed:
     - tests/core_derive_copy.stag, core_derive_sexp.stag, functor_splices.stag
       (test_differential corpus);
     - test_implicit_replay.ml (2 tests);
     - sink_gaps.t G3 (bdrv.stag: `P.Areq.Req.t` vs `P.Eng.req`);
     - test_modular_implicits, interface_round_trip.t, test_native_differential;
     - minimal repro /tmp/a31-dc/c.stag: an implicit functor `Copy_wrap {A}`
       whose body calls `free a` is rejected.
   - **Next:** build; rerun c.stag, the e1/e2 repros and all the targeted
     tests. If e2 needs the enclosing module's view, the principled fix (the
     reviewer's suggestion) is to record, per argument type member, its full
     expansion at `seen_from` as a substitution, and not match by path
     prefix.
2. **MED c1_goto_loop**:
   - `Compiled.Expr.Machine` has `loc`; runtime_eval charges
     `Budget.tail_step` on `Goto`.
   - A new test, "fuel catches a coroutine's loop between its blocks", needs
     promoting; the expected output is "Out of fuel: ... 10000 steps".
   - Still to do: check Treewalk's `Jump` loop and core_ir for unbudgeted
     loops.
3. **MED f1_masked_error**:
   - `Frame_seal.Opened.literals_at_sealed` / `ty_with_literals` (via the new
     `Type_match.walk` / `Matched.apply`); `sig_match` reports held instance
     types structurally before `sub_value`.
   - `Typecheck_error.Instance_type_name`.
   - Still to do: narrow the `seal_failed` muting in `subtypes_specialisation`
     to the frame comparison only.
4. **MED b1_param_abstract**: a specific error,
   `Coroutine_holds_instance_type_constructor`
   (`Frames.Instance_types.t = Held _ | Constructors_held`).
   - Full support was attempted and failed: `code_args` keeps an
     unsubstituted `#selfN.t[int]`.
   - Still to do: add a plans.md entry for this limitation.
5. **LOW at_site**:
   - `implicit_body_choices` holds `Decision.t` with `Hashtbl.set`; a missing
     choice in replay mode is an `Internal_error`.
   - Not done: "compare decisions modulo self ids".
6. **LOW misc**:
   - Done:
     - `$fdOffset` uses `isFile`;
     - `spawn ~use_path` (only for node);
     - `same_held` is atomic;
     - a JS engine failure in a test (RangeError stack overflow) reports
       "Stack overflow" and exits 70 (`$engineFailure` in runtime.ml), with a
       new so.stag case in `test_js.t`. Promote it; the expected output is
       verified as correct.
   - Not done:
     - kept-`Let` redesign (the plan should bind the value directly rather
       than special-case wildcards);
     - check that the `modality_suggestion` doc comment in `sig_match.ml` is
       placed correctly.
   - New expect tests were added with empty expectations; check and promote
     them:
     - test_specialisation_implicit_choices.ml: e2, e1;
     - test_coroutine_abstract_param_frames.ml: f1, b1.

## Remaining caller tasks
- **size_of per backend** (user decision): `Stag.Layout.size_of` gives the
  ACTUAL size on the target backend.
  - Started:
    - `lib/runtime_types/src/repr.ml/.mli`: a structural `Repr.t`, exported via
      `Stag_runtime_types.repr`; `shape` goes through it.
    - `lib/js/src/js_size.ml/.mli`: a JS byte model (8-byte slots, 16-byte
      object header), documented in the mli. It is not built or wired yet.
  - Remaining:
    - wire it into the JS emitter (emit.ml `Type _` around line 1209 and
      `Layout_size_of` around line 337; persistent.ml:799);
    - pass layouts to polymorphic code or specialise `size_of` sites, and make
      it a compile-time error where impossible: no defaulting to `8L`;
    - document it in semantics.md, rewrite the plans.md JS entry, and add tests
      on all 3 backends.
  - Report the sink changes needed: footprint.stag, and the
    review6/review7 differential/sweep size budgets, must not depend on
    backend sizes.
- **Frames hold only the used members of implicit params:** not started.
  - Collect member uses structurally from the resolved body, including nested
    closures and specialised callees.
  - Hold the whole instance by reference only when it is passed on whole.
  - Add frame-size tests on 3 backends.
- **Finish:** full suite (report time and -j), `./editors/vscode/test.sh`,
  ocamlformat, sink runs (interp/compiled/js; scripts in /tmp/a31-run/).

## Gotchas
- `git stash` while untracked new modules exist leaves the build broken
  (repr/js_size reference stashed exports).
- `let rec` is an error in Stag (lets are recursive by default).
- The last full suite ran at 5c458cd5: 1109 s at -j 8, passing.
