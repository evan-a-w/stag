# Handoff: plans.md §2 steps 1a (signatures and sealing) and 1b (.stagi)

## Done (committed)
- Syntax/parser/printer for signatures (see `lib/syntax/test/test_signatures.ml`):
  `Toplevel.Sealed_module`, `Toplevel.Module_type`, `Syntax.Module_type` (`Path`, `Sig`, `With`),
  items `Type`, `Val {name; mut_; ty}`, `Exception`, `Module`, `Module_type`, `Include`.
- Lift (struct quotes) still raises on signatures. TODO: proper type error.
- **Sealing, core case** (tests: `lib/driver/test/test_sealing.ml`, `tests/sealing.stag`, which
  runs in every backend via the differential corpus tests):
  - `Module_scope.sig_items` resolves a module type: `sig ... end` or a single-name `S`
    (found via `module_types` from the declaring scope). `With`, multi-name paths, and sig items
    other than `type`/`val` report `Signatures_unsupported` (`sig_supported` in typecheck.ml).
  - Visibility: `Module_scope.crossed_seal t name` = outermost sealed ancestor of canonical
    `name` not enclosing `t` (by module path prefix). `find_path` (multi-name branch) rejects
    members not `exposes`d by the sig (values: `val`; types: `type`; constructors/fields: a
    variant/record sig item listing them; anything inside a submodule: hidden) as unbound.
  - Opacity: `Type_env.elaborate_con` (Alias branch) returns `TCon (name, args)` when
    `Module_scope.abstract_in_seal viewpoint name`; viewpoint = `Type_env.t.viewpoint`
    (mutable, set by `Type_env.elaborate_viewed`) else the resolution scope. Abstract
    variant/record types are already nominal; their constructors are hidden.
  - Values from outside (`var_type`, Toplevel branch): type = sig `val` type elaborated at the
    sealed module's end with viewpoint = use site, fresh vars (= instantiation). The var_ref
    comes from the real binding; the mode from the sig (see below).
  - `val mut`: assignment from outside needs `val mut` (`Signature_immutable`); `val mut` of a
    non-`let mut` is `Assign_to_immutable` at the sig item.
  - Matching (`match_seal`, after `check_declarations`' iteration): values by checking
    `(x : ty)` in the sealed module's end scope, then unifying with a fresh elaboration and
    requiring its vars to stay distinct and unbound (`Signature_value_mismatch`); missing items
    (`Signature_missing`); types: abstract → same arity, otherwise the declarations must be
    syntactically equal ignoring locations (`Signature_type_mismatch`).
  - Backends: `items` in typecheck.ml treats a sealed module like a module (the runtime resolver
    sees the real module); `signature` (`stag check` output) prints the sig as seen from outside
    (`sealed_signature`: vals elaborated from outside and generalized, sig types abstract or the
    real decl).

## Fixed since (this branch, tests in test_sealing.ml)
- Abstraction is airtight across aliases (alias expansion keeps `Type_env.t.viewpoint`, via
  `Type_env.viewed`), record fields and constructor args (`Type_env.view_constructor` /
  `view_field`, applied in `Members.find_*` incl. type-directed lookup: re-elaborate the
  declaration's kind from the use site, cached in `viewed_kinds` by decl + viewpoint path; also
  hides members of abstract types found by type-directed disambiguation). `prepare` clears the
  viewpoint so cached kinds are viewpoint-free.
- Sig names resolve where the sig is written (`Seal.sig_scope`, `sealed_items` returns the
  scope; `Type_env.sig_resolution` used by `elaborate_con`: single names of types the sig
  declares resolve in the sealed module, everything else at the sig scope).
- Non-abstract type items compare up to alias expansion and parameter renaming
  (`matches_type_decl` in typecheck.ml: same constructor/field names in order, same
  mut/immut/modality wrappers, then elaborate both sides and unify, params staying distinct
  vars). Row/mode params fall back to syntactic equality.
- `val` matching: polymorphic values now match (the old check instantiated through an
  annotation and counted duplicate vars).
- **Val modes** (`Sig_val`: a `val`'s type without its modality, and its mode: the written atoms,
  else `nonportable gc global`, provenance `static` with `const`; mode variables are
  `Invalid_mode`, in `sig_supported`). Outside uses (`var_type`) replace the entry's mode (or a
  `let mut`'s held mode) by the sig's, exactly (`Mode_rules.annotated`). Matching
  (`match_value`): immutable values are checked as `(x @ mode)` (`Mode_rules.annotated_use`);
  for a `let mut`, held <= sig mode (reads), and with `val mut` also sig <= held (writes), via
  `Mode_rules.initializes` (crossing by type). Reasons name the signature (`?why` on
  `annotate`/`annotated`/`annotated_use`/`initializes`).
- Single-name paths: `Module_scope.find_path` applies the seal check (`sealed_check`) to both
  branches (unreachable today: no `open`, `include` takes only splices).

## Known gaps / bugs
- Assignments from outside to a `val mut` are checked against the real held mode, not the
  sig's (sound, as matching makes sig <= held, but more permissive than the sig says).
- `stag check` output: `Signature.Value` printing ignores `stage` and has no `mut` flag, so
  `@@ const` and `val mut` don't show (pre-existing for all values).
- Mutable record field syntax in sig items untested (could not find the syntax quickly).

## Items 1–2 of Remaining (committed; full suite passes)
Implemented (expect tests promoted: last 7 tests of test_sealing.ml; no tests/sealing.stag case yet):
- `Module_scope.elaborate_signature` (`elaborate_sig`/`elaborate_items`/`constrain`): flat item
  tree, no `Include`, nested `Module`/`Module_type` items as elaborated `Sig`. Type paths become
  `Resolved` at the written scope, except single names of types and `M.x` paths of modules
  declared at the same level (kept as `Path`, resolved in the described module); names of
  enclosing levels → `Resolved "self.name"` (`Outer`). Unresolvable paths are reported and their
  items dropped. Named module types (single or multi-name, `named_sig` via `find … Module_type`)
  are elaborated with `report:ignore` (their errors are reported at their own declaration).
- `with type t[..] = ty` (arity / already defined / missing → `Invalid_constraint`);
  `with module M = P`: abstract types of `M` (recursively) become aliases of `P.….t`; unknown
  `M` → `Invalid_constraint`, unknown `P` → unbound error.
- `module_.sig_` caches the elaborated sig (`sealed_items`; `Some []` while computing, so a sig
  naming its own module sees everything hidden). `Seal.t` lost `sig_scope`; `crossed_seal`
  descends into nested `module` items (`items`/`module_` are the innermost level's; a submodule
  absent from the sig leaves `rest` multi-name → hidden). `exposes` covers `module type` and
  `exception` items. `Type_env.sig_resolution` and `elaborate_viewed ?signature` removed.
- `match_items` (recursive; `match_seal` wraps it): nested modules, exceptions (as
  one-constructor variants via `matches_type_decl`; new `Signature_exception_mismatch`), module
  types (printed elaborated sigs must be equal; `Signature_module_type_mismatch`).
  `sealed_signature` prints nested modules and exceptions. `Signatures_unsupported` removed;
  `Unbound_module_type`, `Invalid_constraint` added. `check_signature` (was `sig_supported`)
  reports elaboration errors at declaration.
- `Signature_value_mismatch.expected` now prints the elaborated type (`Type.to_string_hum`).

Status: builds; full suite passes (except the timing-flaky bench line in
`lib/driver/test/cram/build_runtime_codegen.t`, "Unable to take 3 samples in 3s", unrelated).

## Done since (commits 7cc15616, 1461a5ea)
- `Signature_value_mismatch.expected` prints generalised vars (`'a -> 'a`): `match_value`
  elaborates the sig type a second time at rank 1 and generalises it for printing.
- `matches_type_decl`: parameters of all kinds compared semantically. Kinds must match
  positionally; the impl's param names are bound to the sig's variables
  (`Type_env.Annotation_vars.param`/`bind`, `Param_var`), then pairs are unified; afterwards
  ty params must be distinct unbound vars (`still_general`), row params likewise, mode params
  keep their bounds and none is `Node.above` another (`modes_general`). Test "row and mode
  parameters match up to renaming". Remaining syntactic bit: `@@` modalities on fields /
  constructor args are compared with `Syntax.Mode_expr.equal` (renamed mode params in a
  modality would mismatch).
- `sealed_signature` no longer crashes on a sig exception missing from the module
  (`Type_env.has_exception`).
- Tests: nested modules/exceptions/module types used from outside, `module X : M.S`, hidden
  submodule members, nested abstract types, all nested missing/mismatch errors, a sig naming
  its own module (`Unbound_module`, as in OCaml). `tests/sealing.stag` covers include,
  `with type`, `with module`, nested modules, exceptions (all backends).

## Closed since (a42 gaps)
- `module type` items are shown in `stag check` output (`module_type_item`, paths printed
  relative to the declaring module via `Module_scope.printable_items`).
- `with type M.N.t = ty` (syntax `With_type (modules, decl)`; `constrain` descends nested
  `Module` sig items).
- `with type` / `with module` replaced items are located at the constraint, so mismatch
  errors point at the seal.
- Field/constructor `@@` modalities compare up to mode-param renaming, atoms in any order
  (`same_modality` in `matches_type_decl`).

## Review fixes to the seal model (done; tests: `lib/driver/test/test_sealing_nested.ml`)
Every seal on the way applies, and signatures are matched against a module as seen from the
sealing position (review items 1–10 and the nits are all done):
- The seal rule (C1 review fix, replaces `seal_at`/`seen_seals`/`hidden_module`/`Crossed.hides`;
  tests `lib/driver/test/test_seal_review_aliases.ml`), all on canonical modules:
  - `levels`: for a seal S, every `module X : sig … end` of S's signature (any depth) describes
    the module implementing it (aliases followed, `Level.described`); its items are elaborated
    in `Level.scope` (the described module, except a sealed alias: the alias module itself, so
    `N.t` is N's own type). A sig `module J = P` with P outside S shows all of P
    (`items = None`). `Level.path` is the sig module's path (named in `Hidden_by_signature`).
  - `seals_on` + `seal_views ?through t module_ name` (`sealed_views` also gives the sig
    path): the seals on the member's canonical module path and on every alias crossed to reach
    it (`alias.through`, recorded by `alias_target`), minus those enclosing the viewpoint;
    per seal, the `Seal.t`s (`{module_; items; name}`) of the levels describing the module.
  - Visible (`hides`, `hiding_seal`): for every seal, some level declares it. Each module step
    of a written path is checked the same way (top of `open_module`; a hidden submodule is
    `Unbound_module`, as in OCaml).
  - `abstract_in_seal`: some seal declares it, only abstractly, in every describing level.
    A manifest wins; a type no sig declares stays transparent (it can't be named past the seal).
  - `sig_manifest` / `Type_env.seen_decl`: past a seal declaring a type manifest (outermost),
    the type is the sig's declaration elaborated in the level's scope from the viewpoint:
    alias bodies in `elaborate_con`, constructor args / fields in `viewed_kind`. So
    `type pq = P.q` (impl `type pq = int`) is the abstract `P.q` outside.
  - `Value.Toplevel.seals` = `path_seals` (the seal views of the found name through the
    crossed aliases): a value's type is the outermost `sig_val`'s, it is assignable only if no
    seal says `val`. `find_seen` gives a constructor's path seals (`view_exception ~seals`,
    so `N.E` of a sealed alias takes N's sig args).
  - `match_items ~path`: values are looked up by `find_value` of the written path from the
    viewpoint (sealed aliases: the alias's written target, from where it is written,
    `alias_source`/`member_path`), and their canonical name comes from that lookup. A sig
    `module` item implemented by a sealed alias is matched against the alias module (its own
    types), others against the followed module. Items brought by `include` are located at the
    include item (`included_at`).
- `Module_scope.view t path` (`Hidden | Members | Signature seal`); `match_items ~viewpoint
  target` looks definitions up through `Seen` (declarations, or the items of the seal they are
  seen through), values through `find_value` of the root path from the viewpoint. Viewpoint:
  the sealed module itself for `module M : S = struct`, the parent for `module N : S = M`.
  Abstract impl types are strengthened (`Module_scope.strengthened`), so `type t = M.t`
  matches `M`'s abstract `t`.
- Exceptions: `Type_env.view_exception` gives an exception's args from the outermost sig
  declaring it; `stag check` prints the sig's args.
- Abstract type items check parameter kinds. Mismatch errors carry `defined_at` (note "The
  module defines it here"); `Signature_not_mutable` for `val mut` against an immutable value.
- `Signature.Item.Module.implementation`: the canonical path of an alias-implemented module,
  so its types print by their sig names.
- Struct quotes holding a signature, `module type` or sealed module: an error, not a crash.
  Mode args in sig `val` types are left for the parameter's kind (`map_type_paths`). Sig
  `module J = I` resolves a sibling (`self @ names`); alias matching compares targets with
  aliases followed (`followed_path`). `with module` strengthening passes mode params as
  `Type_expr.Mode`. `_stag/` is gitignored.
- Left: error messages name a type by its canonical path (`M.J.t` where OCaml says `M.I.t`);
  `runtime_types/resolver.ml` ignores `implementation`.

## Review round 2, Part A (done; tests: `lib/driver/test/test_seal_review_aliases.ml`,
## `test_seal_review_printing.ml`, `test_seal_review_exn.ml`, cram `interfaces_review.t`,
## `sealed_alias_exceptions.t`)
- C1, SF4, SF5, O2 leak, sealed alias implementing a sig module: the seal rule above.
- C2/SF3 (types printed by name): expanding an alias gives a link tagged with the alias
  (`Type.abbreviation` on type-variable links, `Fresh.abbreviation`); link following doesn't
  compress past it; unification/subtyping bind variables to the tagged link
  (`Unify.link ?bound_to`), watchers see the expansion. The printer prints a tagged link by
  name when its `abbreviations` predicate allows (declared in the printed signature, or
  prelude; `Signature.declares_type`); generated blocks also need the `.stagi` to declare it
  (`Signature.interface_lines ~abbreviation`). Manifest types of a sealed module print the
  sig's declaration as seen from outside (`sig_viewed_decl` in typecheck.ml).
- SF6: `Duplicate_signature_item` (same `Item_namespace` + name, at the second, or the
  include bringing it). `[%%generated]`: named blocks hold that name's items not declared
  elsewhere; a hand `val x` + `[%%generated x]` is an error; a second unnamed block is an
  error; `[%%generated nope]` is an error. `Interface_file.corrections` also returns
  diagnostics. CRLF tolerated (corrections keep the file's line endings).
- SF7: unknown pointer modes print as `ptr['a @@ 'm0]`.
- SF1/SF2: exceptions of sealed aliases take the alias's sig args (`find_seen`,
  `view_exception ~seals`), `sealed_signature ?exceptions_in` prints them.
- SF8: `Program_env.at_compile_time ~viewpoint` (splice's module): `Stag.Type.decl` of a type
  abstract there gives no declaration. New `Hidden_by_signature { error; module_ }` (message
  "Unbound value M.x (the signature of M.J hides it)", `module_` = the sig module's path,
  `Module_scope.hiding_seal`) for hand-written and spliced code.
  `In_generated_declaration.generated` is an option: the declaration note is shown once.
- Nits: nested `module type` prints prelude types bare; `print-interface -corrected` exits 1
  when the implementation or the hand part of the `.stagi` has errors (a stale block alone:
  0); a `.stagi` with a parse error seals with the items before the error
  (`Parser.interface_recovering`, `Source_file.parse_interface_recovering`); `Item_namespace`
  (lib/types) replaces stringly namespaces.

### Gaps (Part A)
- Error messages name types by canonical path (`M.I.Sub.t`, not `M.J.t`), and
  `Hidden_by_signature` may name a canonical module that differs from the written path.
- Two sig modules describing the same module and disagreeing on a type (`I : sig type t end`,
  `J : sig type t = int end`, both `I`): the manifest wins (OCaml would keep two types).
- A sig `module J : sig type t end` implemented by `module J = O` with `O` outside the seal
  doesn't make `M.J.t` abstract (it is `O.t`); only a sealed alias gives a fresh type.
- Several modules describing a member: `sig_val`, `view`, `sig_manifest` take the first.
- Aliases can still print expanded on some inference paths (`let a (x : t) = id x` prints
  `t -> int`); subtyping copies with their own modes drop the alias name.
- Reflection checks `abstract_in_seal` only for the reflected type itself.

## Remaining
- Steps 1a and 1b done (docs: syntax.md "Signatures and sealing", "Interface files";
  semantics.md "Modules"; README). Next: step 2 (functors).

## Step 1b: `.stagi` interfaces (done; tests: `lib/driver/test/cram/interfaces.t`,
## `lib/lsp/test/test_interfaces.ml`, `tests/interfaces.stag{,i}`)
- Syntax: `Interface.t` (`lib/syntax/src/interface.ml`): parts `Item` / `Generated {name;
  items; loc}`; `Parser.interface`; token `Generated_open` (`[%%generated`).
- `Source_file.parse_all_recovering`: each `.stag` sealed by the `.stagi` of the same path
  (`Toplevel.Sealed_module (name, sig of the .stagi, toplevels)`); orphans (no `.stag`) are
  returned, an error (`No_implementation`) except a library's `lib.stagi`, which seals the
  library group: `Driver.Module_group.Group (name, interface option, members)`
  (`Pipeline.parse_library`, `Program_source.check`).
- `stag` reads the `.stagi` beside each `.stag` it is given (`read_files`/`with_interfaces`).
  `stag-build` collects `.stagi` with the target's files (`Project`); `fmt` leaves them as
  they are.
- `Typecheck.Checked.implementations`: each root sealed module's unsealed signature (for
  `print-interface` and `[%%generated]`). `Signature.interface_lines`/`interface_to_string_hum`
  print a root module's items within it; module aliases now print relative names; `val mut`
  is printed (`Signature.Value.mut_`).
- `Interface_file.corrections` (driver): regenerates `[%%generated]` blocks (unnamed: inferred
  items not declared elsewhere in the `.stagi`, by namespace+name; named: items of that name),
  by exact text comparison. `Pipeline.Checked.with_interfaces` makes stale blocks errors, drops
  errors inside them, and skips corrections when there are errors outside interfaces. `stag
  check` writes `foo.stagi.corrected` + prints the diff; `stag-build` writes `_stag/...` (promote
  works); `stag print-interface -corrected` prints it for dune (tests/runner rules diff it, so
  `dune promote` accepts it).
- LSP: standalone files are checked with their interface (or implementation, for an open
  `.stagi`); `Syntax_names` walks sealed modules, module types and aliases; `Index` recurses
  into sealed modules (fixes go-to-definition of sealed values, a 1a bug), and indexes sig `val`
  names (hover: the sig's type; definition: the implementation), for files and library
  interfaces.

### Gaps (1b)
- `include` items in a `.stagi` aren't counted as declared by `[%%generated]` (their items
  would be generated again).
- Separate checking only in `stag-build build`, at library granularity (see "Part B1").
- `stag fmt` doesn't format `.stagi`; semantic tokens/document symbols don't parse `.stagi`.
- A `[%%generated]` block is rewritten only as a whole; its text must match exactly
  (indentation two spaces, closing `]` on its own line).

## Part B1: separate checking (tests: `lib/build/test/test_separate_checking.ml`,
## `lib/driver/test/test_interface_checking.ml`, `lib/driver/test/cram/build_separate.t`)
- `Interface_stub` (typecheck): builds a stub module from a `.stagi`: types copied (abstract
  ones abstract struct types), exceptions, module types, aliases; `val x` becomes
  `let x = .raise (.Failure "interface stub")` (`val mut` → `let mut`). Handles nested sigs,
  earlier same-interface module types, `with type`, `include sig ... end`; anything else
  (`include`/`module` of other module types, `with module`) → `None`, keeping the
  implementation. The stub is sealed by the interface and marked by an attribute whose name
  contains a space (unwritable in source); `check_declarations` skips matching stubs.
- `Driver.Module_group.against_interfaces` swaps in stubs; `Program.against_interfaces` gives
  the parsed program + absolute paths of left-out implementation files (their parse errors
  dropped: the library's own check reports them); `Program.check ?parsed`.
- `stag-build build` (`Action.outcomes`/`Outcome`): each target is checked against stubs of
  the sealed libraries it uses (a library with `lib.stagi`, or per-file `.stagi`s), after
  those libraries (skipped if one fails). `Check_cache`: key = MD5 of the stag-build binary,
  limits, stanzas and files of target + libraries minus hidden implementations, stored in
  `_stag/checked/<target>`, only for clean runs; none with a checkout prelude. Any error
  against stubs → recheck as the whole program (so compile-time splices running a stubbed
  library, which fail on the stub, give today's results). `-explain` prints per target
  `checked` / `checked without X` / `up to date` / `checked as the whole program`.
- Not achievable/not done: separate checking of a target's own files (files can be mutually
  recursive; compile-time evaluation needs every used toplevel checked first). Within one
  program uses see only the interface's types but are checked in the same run. `exec`,
  `test`, `bench`, `stag check`, LSP check whole programs.
- Gaps: a named module type used later in the same `.stagi` (`module X : S`) is "Unbound
  module type S" (pre-existing); unstubbable interfaces fall back silently; a stub check
  failing for a real reason checks the program twice; stale cache files never deleted.

## Part B2: modes in signatures (tests: `lib/driver/test/cram/interface_modes.t`,
## `lib/driver/test/test_sig_modes.ml`, `lib/syntax/test/test_signatures.ml`)
- Sig `val x : ty [@@ atoms] [with constraints]` (`with` last; `Constrained` inside a top
  `Modality`). Mode variables and constraints in the type use the annotation path; the value's
  own modality is atoms only (`@@ 'v` is still `Invalid_mode`).
- Matching (`match_value`, `with_modes`): the sig type's exact mode printing must be the same
  before and after unifying with the implementation (so impl modes may not fix or relate the
  sig's mode vars). Errors show both sides with modes (impl side: generalised scheme).
- `print-interface`/`-corrected`/`[%%generated]` print full modes; a value's mode prints as
  `@@` listing what differs from the sig default (`Signature.value_modality`, `lines
  ~interface`); `interface_lines`/`interface_to_string_hum` lost `?modes`. `stag check` output
  unchanged.
- `Ptr.at`/`Box.at` don't exist yet (section 1), so round trips are tested with
  `ptr['a @@ 'p]` cells, `Ptr.make`, `Box.make`, reads, meets via `@@ gc` fields, `release`,
  `with` constraints, `compose`, `let mut`, `external`.
- Behaviour change: `val poly : string @ 'm -> string @ 'm` no longer matches
  `let poly (x : string @ 'm) : string @ 'm = x` (returning adds
  `release(locality('m)) <= locality('m)`; the printed interface includes it).
- Gaps: printing noise (toplevel values print `@@ const`, pointer-free sides `int @ _`; dropping
  `@ _` would need a `Type.Printer` change and loses exact read-back); mode errors print as two
  sides, not the missing constraint; `check -modes` on sealed modules prints weak vars in
  sig-declared arrow fields (pre-existing); untested: `val mut` with mode-polymorphic types,
  `'a : pointer_free` constraints in sigs.

## Module aliases (done; tests: `lib/driver/test/test_module_alias.ml`,
## `lib/lsp/test/test_module_alias.ml`, alias case in `tests/sealing.stag`)
- Syntax: `Toplevel.Module_alias (name, mty option, target)` (`module N = M.Sub`,
  `module N : S = M`), sig item `Module_type.Item.Module_alias (name, target)`.
- `Module_scope`: an alias is a submodule with `alias` (target path, declaring scope, lazy
  state `Unresolved | Resolving | Resolved | Unresolvable`). `open_module` follows aliases
  (`alias_target` → `find_module` from the declaring scope), so lookups through `N` give `M`'s
  canonical names: same identity everywhere, `crossed_seal` applies `M`'s seals, no runtime
  presence (backends never see alias modules). Cycles: `Module_alias_cycle` at the alias
  found `Resolving`; errors are reported once (by whoever resolves first, normally
  `check_declarations` via `resolve_alias`), later uses get `already_reported`.
- Seals: an alias module inside a sealed module is hidden unless the sig has it
  (the step check in `open_module`); `sig_module` treats a `module N = M` sig
  item as exposed. A sealed alias's sig is checked along the written path (`Crossed`), for
  members (`exposes`) and modules.
- Sig item `module N = P`: elaborated to `Resolved "canonical"`; `N.x` paths later in the
  same sig resolve through it. Matching: the impl's `N` must be an alias resolving to the same
  module (`Signature_module_alias_mismatch`), else `Signature_missing`.
- `module N : S = M`: `M` is matched against `S` (`match_seal` with the alias target) and
  `N` exposes only `S`'s items.

- Sealed alias `module N : S = M` (fresh view): `N` is a module with `alias` and `seal`;
  `populate_view` (when first opened, and in `iter_declarations`) gives it its own names for
  `S`'s items: types of `S` as declared (abstract ones new, `N.t`), constructors/fields of
  manifest types, and values resolving to `M`'s bindings with `S`'s types (`Value.Toplevel`
  carries the `seal` it is seen through). Members `S` doesn't declare are looked up in the
  target (`find_written`).
- Unsealed aliases: see the seal rule in "Review fixes" above.
- Aliases in splice-generated code: `Generated.find` returns `Through_alias`, falling back to
  the module scope. Lift/decode: `Stag.Toplevel.Module_alias (name, path)` (prelude).
- `stag check` prints `module N = M.Path` (`Signature.Item.Module_alias`), sealed aliases as
  their sig.

### Gaps
- `Unbound_module X.N` is located at the whole written path.

## Review round 3 (independent review; tests: `lib/driver/test/test_seal_review_soundness.ml`,
## cram `build_reflection.t`, `interfaces_review.t`, `interface_modes.t`, `build_separate.t`)

All done:
- C1: `match_value` rejects a `val` when unifying leaves a weak (non-generalised)
  variable of the implementation standing for a signature variable
  (`Scheme.reachable_ids ~rank:(-1)` on the toplevel's scheme). So a `val mut`'s
  type, and a `val` exporting a `let mut`, are monomorphic, as in OCaml
  (documented in docs/syntax.md).
- C2: `Type_env.reflect ~viewpoint` reflects `seen_decl` (the sig's manifest
  declaration, its refs as the sig writes them), so B1 stubs and the whole
  program agree; build/exec agreement in `build_reflection.t`.
- S1/S2/S3: an unsealed alias that a signature module describes (`is_view`:
  sealed alias, or alias with a describing sig module, via `implied`/`view_items`)
  is a view with its own types, populated like a sealed alias. `sealed_views`
  matches levels against the views the written path crosses first, so each
  written path keeps its own abstraction (`M.I.t` abstract, `M.J.t = int`).
- U1: `print-interface`/corrections omit `@ _` on sides whose type
  crosses every axis (`Checked.crosses`, plus not reaching a type the interface
  leaves abstract), where the default reads back as general. Other `@ _` stay:
  omitting them would need an unwritten side in a `val` to mean `_`, which
  breaks hand-written sigs (projections, externals) and curried defaults.
- U2: a mode-only mismatch prints the implementation's scheme with modes and
  `with` clause; type mismatches print its generic scheme (not the instance).
- Cache: targets whose closure allows compile-time C calls aren't cached (the
  C libraries are resolved in the process; calls may read anything).

### Gaps (round 3)
- Nit not done: `int @ 'm0 -> string @ 'm1` still rejects an implementation
  relating them (sound relaxation needs stage crossing to `const` handled).
- Crossing is implementation-based in whole-program checking but abstract
  types from a `.stagi` don't cross under B1: a pre-existing B1/whole-program
  difference (B1 stricter).

## Review round 4 (tests: `test_seal_review_soundness.ml`, cram `build_views.t`,
## `sealed_alias_exceptions.t`, `test_module_alias.ml`, `interface_modes.t`)

All done:
- C1 crash: `populate_view` dedups describing items (innermost describer first)
  so print-interface output works as a `.stagi`; `match_items` for implied
  views checks the target only when `Module_scope.checked_as_target`
  (viewpoint inside the innermost describing seal), else the view.
- C2: a view's sig `Variant`/`Record` type is its own nominal declaration over
  the view's types (as OCaml; also sealed aliases), others stay aliases of the
  target's. `build_views.t` shows build and exec agree both ways.
- C3: `Scheme.modes_constrained_by_weak` rejects sig arrow side mode vars
  related (either direction) to weak mode vars of the implementation.
- S1: `check_view_exceptions` (typecheck.ml): seen from each module strictly
  enclosing the one defining the view, an exception reachable through both the
  view and its target must take `same_ty` args, else `Exception_views_differ`.
  Hiding a path in the interface is fine; the defining module itself may see
  both (it wrote the seal).
- S2: `@@ const` default reverted: `val`/`val mut` default `nonportable gc`
  (`static` with `const`), what computed run-time values have; crossing applies.
  Modality errors say which modality the value needs.
- Nits: print-interface comments out weak values; mode-mismatch errors name all
  mode vars; `alias.implied` is `Implied.t`.

### Gaps (round 4)
- (Fixed in round 5: inside the sealed struct, an implied view is its target.)
- S1: code in the module defining a sealed alias can still convert between
  the two paths' exception args (an abstraction leak within its own seal, as
  OCaml allows); not a leak to outside code.

## Review round 5 (tests: `lib/driver/test/test_seal_review_round5.ml`, cram
## `build_seal_review.t`, `interfaces_review.t`; rules in docs/syntax.md)

All done:
- C1: `Exception_views` (new module, replaces `check_view_exceptions`) groups
  every view by its underlying module (`Module_scope.underlying`: aliases and
  views followed). Paths: the module itself (owned by the root) and each view
  (owned by the module declaring it). From every module enclosing a view's
  owner, every pair of visible paths not both owned by modules enclosing the
  viewpoint must take equivalent args. Catches two views of a hidden target
  (implied, sealed, mixed, nested in an outer seal, view of a hidden view).
- S2: equivalence (`Exception_views.equivalent`): `same_ty`, or nominal
  variants/records not abstract from the viewpoint whose constructors/fields
  (as viewed) take equivalent types (coinductive on type-name pairs; generic
  params of the two declarations are taken to correspond, as signature matching
  made each view's declaration its target's). The error names the workaround
  (`module J = I` in the signature).
- Sig exception args (`view_exception`, and `stag check` printing) are
  elaborated as declarations (`Type_env.elaborate_viewed_declared`): fixed
  arrow modes and default curry, no per-use fresh variables (they printed as
  `'_m0`).
- C2: `Scheme.modes_constrained_by_weak` counts types' `AMode` variables as
  sig nodes. A non-generalized value's mode argument is fixed by its
  definition: print-interface prints it as that mode, uncommented
  (`val mut c : cell[external]`, which reads back as it); only lines with a
  weak name (`'_`) are commented out. `cell[_]` (a mode arg written once) reads
  back as a general variable: left as is (established syntax).
- C3: a sig `val`'s arrows have the default curry (`regional`),
  `Annotation_vars.create ~signature:true` at the three sig-val elaboration
  sites (use, `match_value`, printing). Chosen over comparing curry: a sig
  can't tell a function returning a function value (curry <= regional) from a
  curried one (unbounded); a fresh sig curry would have to reject every
  implementation returning a function value. Cost: through a sig, a curried
  function with a `local` partial application can't be given all its args in
  a tail call (needs `[@nontail]`), see the last round-5 test.
- S1: `Module_scope.seen_as_target`: an implied view is a plain alias of its
  target from inside its innermost describing seal (`open_module`,
  `find_module`), so `J.b` = `I.b` there; nominal only outside. Build/exec
  agree (`build_seal_review.t`).
- Nits: `b.stag` removed; `populate_view` dedups by `Interface.declared_name`.

### Gaps (round 5)
- Error reasons for a sig's fixed curry say "a function type fixes it".
- The fixed sig curry makes the core_ir corpus lower 13 more functions for
  `tests/sealing.stag` (sealed functions and their `_apply_N` partial
  application wrappers, now lowered directly; verification passes).
- `build_runtime_codegen.t`'s compiled bench can warn "Unable to take 3
  samples in 3s" under load (JIT per sample ~1.2s): a timing flake, it passes
  at the same commit in a fresh worktree.

## Review round 6 (tests: `lib/driver/test/test_seal_review_round6.ml`, cram
## `sealed_alias_exceptions.t`, `interfaces_review.t`, `build_seal_review.t`)

- Exception views: from a viewpoint that sees the target through no seal
  (`Module_scope.crossed_seals` of the target's exception empty), nothing is
  compared: conversions through views compose through the target, which shows
  its types. Seen through a seal, the target route is a view owned by the
  root, as before. Fixes files (and plain modules) holding `T` and
  `I : sig .. end = T`, and views with different owners in one module. The
  error says `define `module J = I`` for a sealed alias (`described` field).
  `test_seal_review_exn` / `sealed_alias_exceptions.t` / soundness `W` case now
  accept (a public target).
- `equivalent`: one coinductive `assumed` set per top-level comparison;
  `Type_pair.Hash_set`; generic params compared by position in their
  declaration (`Type_env.params`, shared with every view's kind).
- print-interface decides weakness from the printer (`Type.Printer.weak`,
  set when a `'_` name is made, types or modes), not the text.
- A signature's exception arguments are elaborated when the sig is checked;
  type/mode variables are reported.
- Curry: sig arrow whose result is a bare arrow and may be local (curried
  default from a local arg): curry unbounded (`Fixed local`); otherwise
  (written result mode, or result global) `regional` (`Vars.curry`).
  Matching relates the curries on the value type's result spine
  (`relate_curries`: sig curry <= impl curry, then the impl's replaced by the
  sig's before unifying), so a sig may bound a curry the implementation's own
  uses left unbounded (recursive `iter`'s self tail call), which makes
  print-interface round-trip. Impl bounding one the sig leaves unbounded:
  `Signature_value_returns_function`, suggesting the moded result. Elsewhere
  (arguments, type args) curries are still unified exactly.
- `stag-build`: `lib: checked` is said only once it checked.

### Gaps (round 6)
- Not done: the impl's curry bound doesn't depend on how local the returned
  function value is (it'd need an antitone constraint: curry unbounded iff the
  value is global). With a bare sig whose result is global this doesn't
  matter (sig curry `regional`, callers' result is global). With a local
  result default (`int @ local -> int -> int`) and an impl returning a global
  function value, the impl is rejected; write the result's mode.
- print-interface writes a curried function's result with a mode variable,
  so its sig has the bounded curry: through it, tail calls of a local partial
  application need `[@nontail]` (sound, less precise than a hand-written bare
  sig).
- Error reasons for a sig's fixed curry still say "a function type fixes it".

### Merge of origin/main (§1 plans-places, access axis)
- Printer: both `crosses` (every axis, ours) and `crosses_access` (main) are
  kept; interface printing gets `crosses_access` too, filtered like `crosses`
  by `Interface_file.in_interface` (abstract types hide crossing).
- `Mode.Var.Node.above` now takes sources and `~more`: our two uses
  (`Scheme.modes_constrained_by_weak`, `still_general`'s `modes_general`)
  follow meets too (conservative).
- `Sig_val`: unwritten access defaults to `writable`; `Meet_vars` handled in
  modality comparison (`matches_type_decl`) and `Sig_val`.
- Interfaces now print access constraints (`access('m0) <= access('m1)`):
  hand-written sigs need them (test_sig_modes updated).

## Review round 7 (tests: `lib/driver/test/test_seal_review_round7.ml`, cram
## `interfaces_round7.t`; rules in docs/syntax.md "Signatures and sealing")
- `val mut`: `match_value` no longer relaxes curries (`curries_relate`, the
  old `relate_curries`, is now only a check for read-only `val`s); a `val mut`
  is unified exactly (`sub_value ~exact:true`), curries included.
- Mode subsumption (item 6, done): `sub_value` relates the impl's instance
  and the sig's type OCaml-style. Along the result spine of arrows: each
  argument side `sig <= impl`, each result side `impl <= sig`
  (`Arrow_modes.sub_side ~crossing`, ignoring axes the side's type crosses,
  via `Scope.mode_crossing`; `While_pointer_free` counts as never), curries
  left to `curries_relate`. Argument/result *types* and everything else go
  through `Unify.sub_ty` (its own variance rules). Then `still_general`
  checks as before that the sig's variables weren't constrained.
- print-interface: `Signature.Value.access` (from the value's `held` for a
  `let mut`), printed `@@ read_only` unless the type crosses access;
  `Sig_val.access`; the "needs `@@ …`" hint uses all three axes
  (`value_mode`). `Interface_file.print` is the one entry point, applying the
  `in_interface` filter (bin/stag/main.ml used raw `crosses_access`).
- Printer: a curried arrow whose result side is default and whose curry is
  what an unannotated sig would elaborate to (`curried_default`) prints its
  result bare. `~curried_moded:true` keeps the old form, used for the
  `Signature_value_returns_function` suggestion, which is now the sig's own
  type with the result's mode written (`int @ local -> (int -> int) @ local`).
- Exception views: a transparent target is no longer a shortcut: each view
  visible from F (not owned by F's ancestors) is compared with the target,
  with `equivalent ~stands_for`: a view's own abstract types (sealed at it,
  `Module_scope.abstract_in_seal`) equal anything.
- `check_signature` rejects `@@ meet(...)`; `Type_env` `curry` reads the
  result's locality through `Side.on_axis` (no separate `Var_at` arm); in
  `matches_type_decl` `Var_at`/`Meet_vars` share the "not atoms" arm
  (declarations reject both earlier); equivalent
  `val` modality spellings compare equal in module-type matching
  (`modalities_spelled_out`). A *field's* `@@ writable` is not its default
  (`read_only` is the top), so it stays distinct from none.
- `Arrow_modes.sub_curry` (locality only) exists; `sub` still equates
  curries.

### Round 7 review fixes
- Module types aren't recursive (as in OCaml): a module type's scope hides
  its own name (`Module_scope.without`, at its stored scope and where its
  definition is elaborated); `Interface_stub` resolves a module type from the
  ones before it. A signature's module types (in a `.stagi` too) name its
  earlier ones, as in OCaml (`Outer.module_types`, built in order in
  `elaborate_items`: includes see the items before them; a module type's body
  sees the whole signature's types and modules).
 Used to loop forever; new on this branch (main has no
  module types).
- `sub_value` relates types by `Unify.sub_ty` (variance kept: a function
  argument or tuple component may be a submode), then `Unify.fix_join`s each
  sig variable with the impl variables its sub-edges link, so their kinds and
  layouts reach it and its printing differs (rejected). "Not as general"
  errors print kinds (`Type.Printer.kinds`).
- A bare curried result's default joins the arguments so far on every axis
  (`Arrow_modes.join_known`, in `Type_env` elaboration and the printer's
  `curried_default`), not just locality: `read_only`/`external` partial
  applications match it and print back bare. A written result mode still
  defaults only its locality to the arguments'.
- A mismatch differing only in modes `to_string_hum` drops shows the modes.

### Gaps (round 7)
- A sealed `(int -> int) @ local` result prints as `@ local read_only` when
  the impl's is (harmless: function types cross access); pre-existing.
- Module type cycles (`module type S = T`, `module type T = S`, through
  modules or seals) are reported where expanded ("defined in terms of
  itself", `Module_scope.expanding`); declaration-time checks see only earlier
  module types, so they mostly say "Unbound". A cycle passing through a
  seal's elaboration leaves that seal empty (an error is reported anyway).
- A curried result written with a mode defaults its unnamed axes to the
  arguments' join as well; the printer writes an axis whenever it or the join
  differs from the default (`side_atoms`), and prints a moded result's inner
  arrow afresh.
- Not done: `stag check`'s (modes-less) summary prints an impl's curried
  result with its mode (`… -> (int -> int) @ external`) even where the bare
  form would read back the same, and leaves out `gc` below an `external`
  join, so a mismatch message can show `@ local` for a written `@ local gc`.

## Review round 9 (tests: `lib/driver/test/test_seal_review_round9.ml`, cram
## `interfaces_round9.t`)
- Printer (no modes printer: `stag check`, `to_string_hum`): `effective` turns
  a `Var` side into `Fixed` of what it reads back as (`shown`: its point on
  each axis it is pinned to, else as `var_at_atoms` showed it), so a curried
  result's atoms are relative to the arguments' join (`side_atoms ~curried`)
  on every axis. `stag check` output of mode-monomorphic values reads back
  exactly (cram: sealing by it and by print-interface's, both ways). Pinned
  `portable`/`static` now print outside curried results too.
- `Scope.mode_crossing`: a type whose unknown layouts are all annotated
  pointer-free (`Mode.Layout.bound`) crosses like `immediate`, so `sub_value`
  sees a sig's `'a : pointer_free`. `Printer.where` prints `with 'a :
  pointer_free` without modes too (`Printer.kinds` removed): errors and `stag
  check` show kinds.
- Named module types are cached per program (`program.expansions`, keyed by
  canonical name and `self`); a cycle's outermost `[]` isn't cached. Cost test
  (`typecheck.module_types`): quadratic, not linear, since each module type's
  declaration check expands its includes afresh at its own `self`.
- `sealed_items` resets `sig_` to `None` when elaboration raises.
- Partial applications cross access (`Mode_rules.Function`): an annotation
  `ptr[int] @ read_only -> (int -> int) @ writable` is accepted, as sig
  matching did. Mode-polymorphic curried functions lose their `writable`
  bound on earlier arguments (test_mode_poly outputs changed accordingly).
- Repeated `val`s in a signature: as in OCaml (checked with 5.5), a later one
  replaces the earlier (even at another type). Duplicate types, modules,
  exceptions, module types stay errors, though OCaml accepts `include S
  include S` of a type or module.

### Gaps (round 9)
- No end-to-end repro found for a cycle through a seal reaching
  `sealed_items` (declaration order elaborates seals first); the reset is
  untested.
- Expansion caching keyed by `self`: making it self-independent (elaborate at
  a placeholder self, substitute) would make the cost test linear.
- Sig-local module types (`Outer` branch) aren't cached.
