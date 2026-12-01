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
    sealed module's end with viewpoint = use site, fresh vars (= instantiation). The var_ref /
    mode handling still come from the real binding (modes of the sig are ignored).
  - `val mut`: assignment from outside needs `val mut` (`Signature_immutable`); `val mut` of a
    non-`let mut` is `Assign_to_immutable` at the sig item.
  - Matching (`match_seal`, after `check_declarations`' iteration): values by checking
    `(x : ty)` in the sealed module's end scope, then unifying with a fresh elaboration and
    requiring its vars to stay distinct and unbound (`Signature_value_mismatch`); missing items
    (`Signature_missing`); types: abstract → same arity, otherwise the declarations must be
    syntactically equal ignoring locations (`Signature_type_mismatch`; params must have the
    same names, and `Int.t` vs `int` differ — should compare elaborated types instead).
  - Backends: `items`/`signature` in typecheck.ml treat a sealed module like a module, so the
    runtime resolver and `stag check` output see the real module (the printed signature shows
    the implementation, not the sig — fix when doing `.stagi`/print-interface).

## Known gaps / bugs
- Type opacity leak: alias bodies expand at their declaring scope, so `type v = t list` inside
  M is seen as `int list` outside (not `M.t list`); record field/constructor types cached per
  declaration leak too. Fix: keep the viewpoint when expanding alias bodies (design 3 below).
- Sig `val` types resolve at the end of the sealed module, so a sig name that M shadows (a
  non-sig-local type) resolves to M's. Should resolve non-local names at the sig's definition
  scope (design 1).
- Single-name paths reaching a sealed module's members (none today: no `open`) aren't filtered.
- Mode subsumption/modalities in `val` (`ty @@ m`) not checked against the implementation.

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
4. Viewpoint kept through alias expansion (gap above); mode subsumption in matching.
5. Docs (syntax.md/semantics.md), then mark step 1A done in plans.md.
