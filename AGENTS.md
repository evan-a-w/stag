You should prefer defining types as a [type t] inside a module with the name of
the type. Eg. [type undo_entry = ...] should be [module Undo_entry = struct type
t = ... end].

The toolchain (dune, ocamlformat, clang, ...) is only available in the flake's
dev shell: run commands through it, eg. `nix develop -c dune build`.

Whenever adding or changing syntax, tokens, AST nodes, or language constructs,
keep editor tooling up to date as part of the same change: update the language
server (`lib/lsp/` — document symbols, syntax names, semantic tokens, index,
and checker) and the VS Code extension (`editors/vscode/syntaxes/stag.tmLanguage.yaml`,
`editors/vscode/package.json`, and its grammar/lexer tests), and verify with
`dune build @lib/lsp/test/runtest` and `./editors/vscode/test.sh`.

Always run ocamlformat after you finish (eg. nix develop -c ocamlformat --inplace bin/*/*.ml lib/*/*/*.ml lib/*/*/*.mli).

Prefer to write explicit interfaces for new files in the mli, rather than just
creating an ml file. If the mli and the ml file duplicate definitions of module
types (eg. for functors), use a \*_intf.ml file where you define the module types
and the resulting mli module type, include that from the ml, and make the mli simply [include X_intf.X] for X.mli

Prefer to write tests in expect test style (let%expect_test ..., prefer printing sexps to demonstrate state rather than eg. asserting things are equal to some manually defined value, look at the output of dune build @runtest, and if diffs are acceptable run dune promote to accept the changes)

Prefer to modularize code where possible. For instance, if there is functionality that is self contained, you should create a file module.ml with a [type t] defined inside, and expose only the minimal necessary functionality in the .mli file.

Eagerly remove dead code, unless you think it has a good chance of being useful
in future, and it doesn't add complexity / performance losses / prevent optimisations.

For common modules in Core, like [Table], [Set] etc., you should refer the re-exported/functor applied modules, like [Int.Table.t]. [Int.Table] (and equivalent fo [Set], [Map], etc.) have functions specific to the [Int] table, like [create], [of_list], etc., but not the functions that are the same for all tables (eg. find, where instead you need [Hashtbl.find], [Map.find] etc.). This applies everywhere these generic [Core] modules exist, and you should use them this way, rather than doing stuff like [Hashtbl.create (module Int)] or referring to the type as [(int, int) Hashtbl.t].

Types should typically be in a module like [Type] and be [Type.t], rather than [type type_].

Use the import.ml module to import things.

Only write comments for things that are truly hard to understand without them.
Don't just restate things that can be intuited based on context, names, code, etc.

If you see that I have changed a module, do not revert those changes, but apply
the ideas elsewhere. For instance, I might change the API slightly to make it
cleaner, or remove/reword comments, and you should respect that.

Don't write useless comments.

Avoid hacks: they are almost always error-prone designs. Never decide typing,
equality or soundness by comparing printed forms (strings), by string
manipulation of paths/names, or by keeping two sources of truth in sync by hand.
Use structural representations (typed paths, real equality functions,
variables compared by identity) and single-source-of-truth constructions. If
only a hacky fix is feasible right now, say so explicitly in your report and
record it in docs/plans.md as a gap to redesign.

Reviewers (of a diff or of the whole repo) should flag hacks like these, and
workarounds that patch symptoms case by case, and propose the better overall
design that removes the class of bug, not just the instance.

Test comprehensively, such that we can be fully confident in correctness, and
don't consider work done until tests are present and working. Prefer
having human readable test output (in expect test style) rather than checking
(eg. don't just [assert_true] some condition, print something demonstrating it).

Make sure tests are cross-platform (working across Linux and macOS). Avoid
Linux-only paths (`/dev/full`, `/proc`), GNU-only tool flags/escapes (eg.
`sed 's/\t/'` or `sed -i` without a backup suffix), and relying on directory
listing order. Don't weaken a test to make it portable: if there is no
equivalent cross-platform option, segregate those tests into libraries or cram
tests that only run on the supported platforms using dune's
`(enabled_if (= %{system} linux))` (see `lib/driver/test/linux/dune`; for cram
tests, `(cram (applies_to ...) (enabled_if (= %{system} linux)))`).

Use subagents to
1. Parallelize work, where relevant
2. Just delegate, so that you are more responsive to the user - you can wait on subagent output and therefore in the meantime while it works, be ready to respond to the user. This is important.
3. Review code (independent subagents are more likely to catch issues). You should do this for nontrivial work before reporting to the user that it's done. Don't duplicate this though - eg. if you are a subagent spawned by a different agent, let the parent agent start any reviewers.

Don't commit unless it's mentioned by the user or it's obvious that you are already in a branch specifically for the change that therefore can be kept up to date. If you are asked to commit or the context implies it, keep commit messages just as "😊". 

When running tests or any code really, you should always use a time limit (even if it's very large relative to the time the tests take), to guard against infinite loops.
Also cap memory, so a runaway test fails instead of taking down the machine,
and adjust `-j N` to the current machine load and available cores/memory: eg.
`nix develop -c bash -c 'ulimit -v 8000000; timeout 1800 dune build -j 8 @lib/typecheck/test/runtest'`.

The full test suite takes a long time. While working on a feature, run only
the minimal set of tests that covers your change, by targeting their
directories (eg. `nix develop -c dune build @lib/typecheck/test/runtest
@lib/driver/test/runtest`, or `dune test <dir>`), rather than
`dune build @runtest` at the root. For fast edit-test iteration on a single
expect-test file inside a large test library (such as `lib/driver/test` or
`lib/runtime_eval/test`), build the runner binary and invoke just that
partition directly from that test directory (eg. `nix develop -c dune build -j 8 lib/driver/test/.test_driver.inline-tests/inline-test-runner.exe && (cd lib/driver/test && ../../../_build/default/lib/driver/test/.test_driver.inline-tests/inline-test-runner.exe inline-test-runner test_driver -partition test_foo.ml)`, or with `-only-test <file>:<line>`). Run the full suite only once the feature
is finished, before reporting it done or opening a PR.

When making PRs, don't add any detail - just use the smiley emoji.

After having made a change, please report the sections that need the most scrutiny in code review, and sections that need less. Eg. if changes are all mechanical and simple, you should mention that. If the most of the changes are in a particular API, and other changes are mechanical, mention that API. Also mention any particular tricky implementation details that reviewers should understand. This list I just gave is by no means exhaustive, but the goal should be to focus the reviewer's time, and not waste their time in trivial details.

At ideation time/immediately after being asked a request, you should clarify any design decisions or implementation points to the user. If things are unclear midway, also clarify.
