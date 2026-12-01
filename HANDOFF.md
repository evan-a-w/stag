# Handoff: plans.md §2 step 1A (signatures and sealing)

## Done (committed)
- Syntax (`lib/syntax/src/syntax.ml`): `Toplevel.Sealed_module (name, mty, body)`,
  `Toplevel.Module_type (name, mty)`, and `Syntax.Module_type` (`Path`, `Sig items`,
  `With (mty, With_type decl | With_module (name, path))`), items `Type`, `Val {name; mut_; ty}`
  (modalities as `ty @@ m`, i.e. `Type_expr.Modality`), `Exception`, `Module`,
  `Module_type`, `Include`. Keywords `sig`, `val`.
- Parser (`module_type`, `constraints`, `sig_item` in the toplevel rec group), printer
  (`module_type`, `sig_item`), relocate/traverse cases. Tests: `lib/syntax/test/test_signatures.ml`.
- Lift (struct quotes) raises on signatures: they are not representable in `Stag.Toplevel` yet.
  TODO: reject them with a proper type error in struct quotes instead.
- Module_scope: `Namespace.Module_type`; sealed modules register as modules with
  `module_.seal = Some (mty, declaring scope)`; module types stored in `module_.module_types`.
  Nothing reads these yet.
- Typechecker: both constructs report `Signatures_unsupported` (test
  `lib/driver/test/test_sealing.ml`). The body of a sealed module is still registered/checked as
  an ordinary module. LSP/driver/treewalk just handle the new constructors.

## Design decided (not yet implemented)
1. **Sig elaboration** (new module, e.g. `Module_sig`): resolve a module type to a flat item tree.
   Type paths not naming a sig-local item are rewritten to `Decl_path.Resolved canonical` (resolved
   at the sig's definition scope); sig-local names stay relative. `include S` splices items;
   `with type t = ty` replaces abstract `t` by an alias (ty resolved at the `with` site);
   `with module M = P` replaces `M`'s abstract types with `Resolved "P.t"` (strengthening).
   There are no module aliases (`module N = M`) in the language yet, so alias strengthening
   only arises via `with module`.
2. **Visibility rule:** for a member with canonical name N, seen from scope σ, the view is the
   sig of the *outermost* sealed ancestor module of N's module that does not enclose σ.
   Implement as a post-filter in `Module_scope.find_path` (multi-name branch): while descending
   via `open_module`, find the first module with `seal <> None` that σ is not inside; check the
   remaining relative path is exposed by its sig (values: `val`; types: `type`; constructors /
   fields: a non-abstract variant/record item; exceptions; modules; module types). Needs a
   callback from the typechecker (sig elaboration lives there).
3. **Type opacity:** in `Type_env` elaboration (Alias branch around `type_env.ml:1134`), thread a
   *viewpoint* scope separate from the resolution scope; if N is abstract in the crossed sig,
   produce `TCon (N, args)` instead of expanding. Expanding an alias body keeps the viewpoint, so
   `type v = t list` inside M is seen as `M.t list` outside. Known leak: constructor/field types are
   cached per declaration, so a record field of a sealed-alias type leaks the real type outside.
4. **Value schemes from outside:** the sig's `val` type, elaborated with resolution scope = end of
   the sealed module and viewpoint = use site, generalized. `val mut` controls assignment outside.
5. **Matching** (inside view, at the end of the sealed module): values by checking
   `(x : ty)` as an annotated variable use (reuses instantiation + mode subsumption), then checking
   the annotation's type variables stay distinct and unbound; types by arity, alias equality via
   unification, variants/records constructor-by-constructor (rename params positionally);
   exceptions by args; submodules recursively (the viewpoint makes nested sealed types opaque).
   Errors: missing item, type mismatch, mode mismatch, abstract type exposure.
6. **Codegen:** sealed alias types reach the typed program as `TCon "M.t"`; the signature handed to
   the runtime resolver keeps the real `Alias` decl. Downstream partially expands aliases
   (`Mono_type.expand_aliases`, `Stag_runtime_types` shape). If backends fail, add a pass after
   checking that relinks/expands these TCons in `Typed.Program` (types live in only 4 fields:
   pattern/expr `ty`, toplevel `scheme`, ident info `ty`).

## Next steps
Implement 1-6, replace `Signatures_unsupported`, add expect tests (abstraction, `with type`,
every mismatch, `val mut`, modes) and a differential `tests/*.stag` across backends, then document
in syntax.md/semantics.md and mark step 1A done in plans.md.
