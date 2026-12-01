# Handoff: plans.md §2 step 1A (signatures and sealing)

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

## Remaining (design decided)
1. **Sig elaboration** to a flat item tree: non-local type paths → `Decl_path.Resolved` at the
   sig's definition scope; `include S` splices items; `with type t = ty` replaces abstract `t`
   by an alias; `with module M = P` replaces `M`'s abstract types with `Resolved "P.t"`.
2. Nested `module M : S` items, `module type` items, `exception` items, multi-name sig paths.
3. **Module aliases** (user request): `module N = M` and `module N = M.Sub`, also as a sig item
   `module N = M`, with OCaml strengthening (`N.t` *is* `M.t`, same identity, abstract or not).
   Implement as an alias in `Module_scope` (lookups through N resolve to M's canonical names, so
   types/values keep M's identity and `crossed_seal` applies to M's seals); `with module` and
   alias sig items strengthen to `Resolved "M.t"`.
4. (done: val modes, sig output)
5. Docs (syntax.md/semantics.md), then mark step 1A done in plans.md.
