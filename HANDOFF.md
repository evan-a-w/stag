# Handoff: `mut` place parameters (plans.md §1, step 4 part A)

## Done (committed)

- Syntax: `Annot.t` has `mut_ : bool` (only meaningful on a parameter:
  `(mut n)`, `(mut n : int)`); `Expr.Mut_arg` is `(mut e)` at a call site
  (parsed when `(` is followed by `mut`). The type `mut t -> u` parses as
  `Arrow (Mut t, u)` (the existing `Type_expr.Mut`, previously only for code
  contexts); `mut t` not followed by `->` is a parse error. Printer, relocate,
  traverse, lsp and erase handle both; `Lift` raises on them (quotes).
- Typed IR: `Typed.Expr.Desc.Mut_arg of 'e`.
- Typecheck: currently *rejects* both with `Mut_unsupported` ("[mut]
  parameters/arguments are not yet supported"): `Function_type.create` for
  params, `expr_type` for `Mut_arg`.
- Treewalk, `runtime_eval/lower.ml`, `core_ir/static_lift.ml`: `Mut_arg` gives
  a "not yet supported" error.
- Tests: `lib/syntax/test/test_printer.ml` (round trip/printing),
  `lib/driver/test/test_mut_param.ml` (current rejection).

## Decisions (agreed with the user / proposed; document in docs when done)

- Type representation: `mut a -> b` = `TArrow (TCon ("mut", [ATy a]), b, _)`.
  Elaborate `Type_expr.Mut` in an arrow's domain to it (type_env.ml ~973
  builds arrows); print it as `mut a` (Type printing). Unification then keeps
  `mut a -> b` and `a -> b` distinct for free.
- No values of type `mut[_]`: make `Unify` refuse to bind a type variable to
  `TCon ("mut", _)` (so `apply incr (mut c)` with
  `apply : ('a -> 'b) -> 'a -> 'b` is rejected; prevents smuggling the address
  through polymorphic code).
- Call site: `f (mut place)` types `place` (any assignable place: let-mut var,
  mut param, `p.*.f`, `a.[i]`, `.@`) at `τ` and the argument at `mut[τ]`.
  `Mut_arg` anywhere but as an application argument is an error.
- Saturation: in an application spine containing a `mut` argument, the result
  type after the last argument must be resolved and not an arrow (else error:
  partial application with a `mut` argument). Conservative when the result is
  an unresolved variable; document.
- Closures/quotes may not capture a mut param: in `Uses.use_entry`, if the
  entry is a mut param (add a `mut_params` set in `Program_env` next to
  `mutable_idents`) and the crossed locks (`Env.Lock`, see `Env.mli`) include
  `Closure`/`Quote`, error. Inner levels merged by `Function_type` share the
  closure lock, so `fun (mut a) b -> ...` is fine (saturation covers it).
  `&n` of a mut param: reject (address would escape).
- In the callee, the param is a mutable variable (add to `mutable_idents` in
  `check_body` when `annot.mut_`); its type is the annotated/fresh `τ`, while
  the arrow's argument is `mut[τ]` (`Function_type.create`, the `args_with_c`
  map, ~line 85).
- Exclusivity (static, per application spine): collect mut places as
  root var + steps (Field, Deref, Index (any index overlaps any)); two mut
  places overlap if one path is a prefix of the other; any other argument
  mentioning (reading/writing) a place overlapping a mut place is an error.
  Aliasing through pointers/closures is unchecked (document).
- Modes: simplest is to equate the mut param's mode with the place's
  (copy-in and copy-out both). Not yet investigated in `Mode_rules.apply`.
- Tail calls: a call with a `mut` argument of a caller-local place is not a
  tail call (matters for compiled backends; treewalk uses heap cells).
- Treewalk plan: add `Value.Mut_ref of { cell; path }` (what a mut param's
  slot holds). `Mut_arg place` evaluates `store_place` to a `Mut_ref`;
  `lookup` of a slot holding `Mut_ref` loads through it (`Value.load`);
  `Assign` to such a slot stores through it (`Value.store`); `store_place` of
  `Var` whose slot holds `Mut_ref` returns its `{cell; path}` (so passing a
  mut param on, and `n.f <- v`, work).

## Next steps

1. Type elaboration/printing of `mut` arrows + Unify restriction.
2. Replace the two `Mut_unsupported` rejections with the typing above
   (saturation, capture, exclusivity), keeping `Mut_unsupported` only for
   quotes.
3. Treewalk as above; tests (callee writes visible; field/element/pointee
   places; exclusivity errors; partial application error; capture error).
4. Docs: syntax.md, semantics.md, modes.md; update plans.md §1.
