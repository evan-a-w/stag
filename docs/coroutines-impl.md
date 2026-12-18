# Coroutines: implementation notes (Milestones A and B)

Working design for coroutines, from typechecking through every engine
(Treewalk, Runtime_eval, Core IR/LLVM, `Stag.Code.run`). `docs/plans.md` §2–§3 is the language design; this file
records how the implementation realises it. Keep it current as work lands.

## Types (`lib/types/`) — done

- `Type.TCoroutine { arg; yield; ret; frame; modes : Coroutine_modes.t }` is
  `(a @ ma =[y @ my]=> r @ mr)[frame]`. Variance: `arg`/`modes.arg`
  contravariant, `yield`/`ret` and their modes covariant, `frame` invariant.
  Unified exactly by `Unify.unify_ty`, by variance in `Unify.sub_ty`
  (`Coroutine_modes.sub`). Coroutine modes never cross.
- `a @ ma => b @ mb` is `TCoroutine` with `ret = Type.never` and
  `modes.ret = Coroutine_modes.unboxed_closure_ret` (`Fixed Mode.Const.min`);
  the printer prints exactly that shape back as `(a => b)[k]`.
- `Type.TFrame { id : Frame_id.t; args : ty list }` is a nominal frame type.
  `Frame_id.Literal of Coroutine_id.t` is a coroutine literal's (fresh per
  literal, `{ id : int; loc }`, compared by `id`); its `args` are
  `[arg; yield; ret] @ captured types` so generalisation and instantiation of an
  enclosing function reach every type the frame depends on.
  `Frame_id.Sealed { value; index }` is the `index`th `[_]` frame in a
  signature's `val value` (see sealing); its `args` are the val's type
  variables. Two different ids never unify
  (`Unification_error.Distinct_coroutine_frames`).
- `TCoroutine` is sized iff its frame is; `TFrame` is sized. A frame (and so a
  coroutine) is never pointer-free conservatively from its args
  (`Value_layout`) and never crosses modes. `Stag_runtime_types` reports
  `Shape_error.Coroutine_frame` until frames are laid out (Milestone B).
- Printing: a literal frame prints `<coroutine at FILE:L:C>`, a sealed one
  `<frame N of M.v>`, except with `Printer.create ~signature:true` (interfaces)
  where any `TFrame` prints `_`, which reads back as `[_]` (sealing).

## Type expressions (`Type_env.elaborate`)

- `Coroutine { arg; yield; ret; frame }` / `Unboxed_arrow { arg; ret; frame }`
  elaborate to `TCoroutine`; `t @ m` on `arg`/`yield`/`ret` gives that side's
  mode through the same `side` helper as an arrow's (unwritten sides are
  `Vars.unwritten`, as an arrow's: fresh in annotations, the default in
  declarations), and `yield`/`ret` get an arrow result's floor. `a => b` is
  `ret = Type.never`, `modes = Coroutine_modes.unboxed_closure`.
- `frame = Some (Type ty)`: `ty` elaborated normally (an `unsized` abstract
  type or `'k : unsized` makes the coroutine unsized).
- `frame = None | Some Wildcard` (`[_]`, or no frame written): `Vars.frame_wildcard`.
  - In a type declaration (`Vars.Params`): `Frame_wildcard_in_declaration`
    (a declaration has no variables to give it; name the frame as a param).
  - In annotations (`Vars.Annotation`): a fresh sized type variable, also
    queued in `Annotation_vars.frame_wildcards`.
  - In a signature `val` (`Compiled_sig_elab`), after elaborating its type
    and before generalising, `Frame_seal.seal_val` takes the queued wildcard
    variables and computes each one's variance in the val's type
    (`Param_variance.of_frames`: the ordinary variance walk, except that a
    coroutine's frame slot counts at the coroutine's own variance rather than
    invariantly — "gives out a coroutine with that frame" vs "takes one in").
    One in a covariant or invariant position is linked to
    `TFrame { id = Sealed { value = <sig self>.<val>; index }; args }`, `index`
    its position among the val's wildcards and `args` the val's other type
    variables in first-occurrence order (`Type.ty_vars`); one only in
    contravariant positions stays a variable, generalised with the rest, so
    `val run : (unit =[int]=> int)[_] -> int` is frame-polymorphic and
    `val make : int -> (unit =[int]=> int)[_]` returns one sealed frame type.
  - Sealed ids name the sig's self module, so `Compiled_sig` substitution
    (instantiate/rebase/strengthen, functor application, unpacking a
    first-class module at a fresh self) renames them like any path
    (`Type.map_coroutine_children ~frame_id:(Frame_id.map_value ...)`).

## Sealing (`Sig_match.check_value_type`, `Frame_seal`, `Frames`)

- `Frame_seal.open_` rewrites the instantiated expected type: every occurrence
  of a `Sealed { value = <this val>; _ }` frame becomes one fresh variable per
  frame id (`Type.rewrite_frames`). The usual `sub_value` check runs against
  that. If it succeeds, `Frame_seal.witnesses` requires each variable to be
  determined: the frame's args still distinct unbound variables and its
  solution mentioning no other variable (else `Sealed_frame_not_determined`).
  If the implementation gives the sealed frame itself back, nothing is
  recorded. The witness (`Frame_witness.t`: fresh generic params and
  the definition over them) goes into the program's `Frames.t`
  (`Frames.record_sealed`), first record wins; `Frames.expand_sealed`
  instantiates it, and `Frames.resolve` sees through any number of sealings.
- An abstract interface type (`type read_k['a]`, `type k : unsized`) that the
  implementation does not define is no longer immediately `Missing`: it is
  registered in a `Frame_seal.Abstract_types.t` for the signature match. In
  each val's expected type, an undetermined one is opened as a fresh variable
  per occurrence and a determined one expanded by its witness. The first val
  mentioning it determines it (args distinct variables, solution only over
  them; later occurrences in the same val unify with that), else
  `Abstract_type_not_inferred`. The inferred definition is declared in the
  implementation module as an alias (`Type_env.declare_compiled_type`), so
  later vals, lowering and expansion see one definition; a sized `type k` whose
  inferred definition is unsized is a `Signature_type_mismatch`. One no val
  determines is reported as the usual `Signature_missing`.

## Typechecking (`lib/typecheck/src/typecheck.ml`)

- `Scope.t.coroutine : Scope.Coroutine_ctx.t option`: the innermost coroutine
  being checked (its id, arg/yield/ret types and mode vars, `unboxed_closure`,
  and the yielding-let bookkeeping). Cleared by every `->` function and every
  non-yielding local function.
- `fun p => e`: fresh `Coroutine_id`, mode vars for arg/yield/ret; `p` checked
  against `arg` as a parameter; body checked against `ret` like a function body
  (stage ≥ portable, returns at `ret` mode). The frame value is unboxed: no
  allocation site; captures go through a closure lock whose mode is joined into
  the expected mode, so the frame is at least as local/nonportable as what it
  captures. Frame args = `[arg; yield; ret] @ captured local types`.
- `fun p =>> e`: same, `ret = never`, body checked against `yield` at the yield
  mode; `yield`/`yield_from` rejected directly inside it.
- `yield e`: `e : yield @ yield_mode`; result `arg` at a mode ≥ arg mode with
  stage ≥ portable (it differs per resume).
- `yield_from c a`: `c` a coroutine value/place or `ptr[coroutine]` (Phase 5
  generalises to `{C : Coroutine}`); child arg/yield equal the enclosing ones;
  `a : arg`; result child `ret`.
- Yielding local lets (functions whose body yields, not crossing `->`/`=>`):
  every use is a saturated direct call; recursive calls (SCC) are tail calls;
  no recursive call inside a `match ... with exception` scrutinee. Marked in
  `Typed.Expr.Let` (`yielding : bool`) and on calls (`Typed.Expr.Desc.App`
  stays; the plan finds the callee by ident).

## Suspension plans (`lib/eval/src/suspension_plan.ml`)

- `Suspension_plan.create` turns a checked literal into a CFG of blocks split
  only where it can suspend: `yield`, each `yield_from`'s resume loop, and calls
  of yielding local functions (which become blocks with params; recursive
  calls jump). A `match` whose scrutinee suspends gets `Handler`s for its
  `exception` arms, protecting the scrutinee's blocks. `let mut`s become frame
  cells (`Let_mut`). Each `Suspension` lists the locals live at its resume.
- One plan per literal, shared: the typechecker checks it, Treewalk interprets
  it, Milestone B's backends lower it. `test_suspension_plan.ml` prints
  `summary`s.
- Typecheck builds it after each literal that checked without errors
  (`check_suspensions`): every live local with a mode must be at most `Global`
  in locality (`Mode_rules.Coroutine.live_across`; the expression's mode is
  `Typed.Expr.Made.at`), so nothing `local` or regional is kept across a
  suspension; and enqueues a `Frame_recursion.Pending` into
  its component's `Scc_frame` (`add_frame_check`), drained when that component
  finishes (`scc_finish.ml`), once its types are final: a
  frame holding (through captures or live locals, by value: `box`, `ptr`,
  arrays, offsets and raw pointers are indirections) itself is
  `Recursive_frame`.
- What a frame holds is recorded per literal as a `Frame_decl.t`
  (`lib/types`) in the program's `Frames.t` (`Frames.record_literal`): the
  frame's args, each value held with its storage (`Value`; `Cell`, a pointer
  to a shared `let mut` cell; `Static`, a polymorphic local, nothing), and
  which are held at the start and at each suspension. `Coroutine_frame_info`
  (the synthesised `Free`/`Copy`) reads it; so does every engine's layout.
  Recording a literal forces the prelude's `step` to be laid out.

## Prelude: `Coroutine`, `Fn`, `Fn_mut`

- Written in `stdlib/prelude/prelude.stag`, not synthesised by the compiler:
  `module type Coroutine` (sized `type t`, so combinators can hold coroutines
  by value; `arg`, `yield`, `ret`,
  `resume : ptr[t] @ local -> arg -> step[yield, ret]`), `implicit module
  Coroutine_frame` for every sized coroutine type (over
  `Intrinsic.coroutine_resume`), `Fn`/`Fn_mut` (`type t : unsized`; `call`
  takes the callee by `ptr`, `read_only` for `Fn`), `Arrow_fn` (every `->`),
  `Unboxed_closure_fn_mut` (`a => b`), and the fallbacks `Fn_mut_of_fn` and
  `Fn_mut_of_coroutine` (every `Coroutine`: frames, sized or not, through
  `Coroutine_frame`, and user ones such as `Fuse`). `Coroutine.t` is unsized,
  as it is only resumed through a pointer; a combinator holding coroutines by
  value takes their types as sized type parameters
  (`implicit module Fuse_co ['a, 'b] {A : Coroutine with type t = 'a} ...`).
  One source of truth: the instances are ordinary implicit modules.
- An implicit module's type parameter may be declared `'k : unsized`
  (`Type_decl.Param.Unsized_ty`); any other declaration's may not
  (`Unsized_type_parameter`). Others are sized
  (`Local_module.fresh_type_args`, `Implicit_resolve.instantiate_types`).
- Implicit resolution (`Implicit_resolve.match_candidate`):
  - a target the candidate determines from the targets before it in its
    signature (its type's variables all theirs, as `Fn_mut`'s `ret` of its
    `t`) is an output: matching improves the goal's variables there (a
    functional dependency) instead of requiring them to stay unbound;
  - an instance whose input targets match the goal's is the instance: if a
    target it determines then does not match, that is an error, not a reason
    to try a fallback (`Output_mismatch`);
  - overlapping instances are not ranked by specificity (incoherent across
    polymorphic wrappers): an instance that another overlaps is a fallback;
  - an obligation bubbled out of a `let` (it mentions an outer variable)
    lowers its targets' variables to the outer rank, so the `let` does not
    generalise what it will determine.
- `resume`, `call`, `call_read_only` are what overloaded application and
  generic code use (`Prelude_name`); `resume_frame` and `call_unboxed_closure`
  are the instances' bodies.
- `yield_from c a` on a non-builtin type (a user `TCon`, a package) resumes
  through the prelude's `resume` with an implicit `{C : Coroutine}`, under the
  same mode rules as a built-in child's (`forwards`, `child_arg`, `returned`,
  of the modes `resume` takes its argument and gives its step at)
  (`Typed.Expr.Desc.Yield_from.resume`, with `yield_ty` the child's yield
  type); a concrete coroutine uses `Intrinsic.Coroutine_resume` directly.
- Implicit functors with type parameters, or whose arguments have them, are
  materialised per use (`applies_type_parameterised`): the body is checked
  with the functor's type parameters bound to fresh variables
  (`Implicit_instance`, by the identity of the parameters' type, row and
  mode variables, through `Local_lookup.implicit_instance`),
  which its arguments determine.
- `with type t = 'k`: a variable right-hand side is made sized only when the
  constrained type is sized (`Compiled_sig.apply_with_type` returns its size);
  `'k : unsized` constrains an unsized type.

## Overloaded application (`callable_application` in `typecheck.ml`)

For a written callee whose type its parts determine without checking it — a
variable (local, local-module or package value, toplevel), a field of one, a
dereference `p.*`, an address `&c`, a literal — applied to a written argument:

- arrow, type variable, implicit function or error: ordinary application;
- a `ptr`: `call f x`, through `Fn_mut` (a frame by `Fn_mut_of_coroutine`);
- the callee is looked up as its check looks it up (`callee_path_type` shares
  local, local implicit function, local module and sealed toplevel lookups),
  so a value sealed at an abstract type is not a function;
- the callee's classification is a probe rolled back (`Unify.atomically`):
  looking into a field unifies its record with the place's type; errors are
  of the type `f`'s own check finds;
- a builtin non-callable (box, tuple, record, variant, code, literals):
  `Not_callable`; an immutable coroutine: `Callable_not_mutable`;
- anything else, a coroutine or a user type or package:
  `[@nontail] call (&f) x` when the place is mutable, else
  `call_read_only (&f) x`.

Any other callee is ordinary application.

### Recursive initialisers

A recursive value can suspend while building closures that refer to it.
From declaration until initialisation, the frame holds a `Pending` cell.
It owns no value to free. Once initialised the same cell has ordinary
`Cell` storage at subsequent suspensions. Automatic `Copy` is unavailable
for a frame that can hold a pending cell because existing closures would
still point at the original cell.

Cancellation can also reach the unfinished cell through a destructor
that calls a saved closure. The plan follows dependencies from the cell
through local bindings, pattern bindings and block arguments. For any
such value held across a suspension while the cell is pending, automatic
frame `Free` requires a trivial `Free` operation.

A shallow assignment shares the cell and its initialisation guard. The first
resume to finish the initialiser publishes its value. A later attempt to
initialise the same cell raises `Coroutine_done` after evaluating the
initialiser, preserving the value already seen by its closures.

## `Free` and `Copy` of frames (`Implicit_synth`)

A literal's frame (`TFrame (Literal id)`) gets `Free`/`Copy` when everything it
holds does (`Coroutine_frame_info.held_at`, which matches the frame's
arguments under `Unify.atomically`, so a failing candidate changes nothing):
the plan `Coroutine_frame { layout; held }` resolves each held type's
instance, and the body is `Typed.Expr.Desc.Coroutine_frame { op; frame;
captures; live }`: the instance of each capture and of each value live at each
suspension (`Coroutine_frame_info.Layout`, the plan's order), `None` where
trivial. `Copy` is refused for a frame capturing a `let mut` from outside (a
copy would share its cell). The frame frees its captures in every state,
`Done` included, by convention owning them: a body must not free, return, yield
or store a capture with a non-trivial `Free` (it hands out `copy t`), which
the checker doesn't enforce (docs/uniqueness.md is the planned design). Treewalk and Milestone B's
backends run the same table.

A literal in a function with implicit parameters holds, first, the values of
the implicit arguments its body reaches (of each `val` of the parameter's
signature without type variables of its own, `Instance_param`: those it names,
as `C.copy`, and all of those of a parameter or module of it chosen as an
implicit argument in it), by reference (`Instance` storage), alike in every
check of the function: the generic one, a static specialisation (where each is
bound by a `let` around the literal) and an inline one with a local instance
(where the frame holds the instance's own local). The generic check decides
which (`Frame_members.decide`) once its body's implicit arguments are chosen,
in a pending check. A local alias can change the path of a chosen module,
so this check also recognises its values by binder identity. The generic
check expands calls to local implicit functions within the coroutine to
include the outer locals those functions capture.
Each checked literal has its own write-once
`Held_instances` decision, even when a copy shares the literal's id.
Until that decision, walks see every candidate slot so the frame extension
retains all the variables it might need. Engines use
`Typed.Expr.bind_held_instances` to bind just the chosen values.
In a recursive group the body may be available while its implicit calls
still depend on another member of the group. Specialisation waits for the
pending checks to finish. If the caller's component has been absorbed in
the meantime, the active member takes responsibility for any new checks.
The generic check records the decision with its implicit choices
(`Program_env.record_frame_members`), and each specialisation replays it
(`Implicit_specialize.frame_members_at`), so the layout doesn't depend on the
argument. A `Copy` or `Free` of a frame leaves out what it holds by reference
(`Coroutine_frame_info.held_at`), so choosing one doesn't depend on the
decision either. A call's specialisation gives out frames of
its own literal where the function's type has the generic check's literal (or
a sealed frame standing for it): `subtypes_specialisation` checks the two are
laid out alike (`Frame_decl.same_shape`) and hold the same types once each
declaration is instantiated at the arguments the code gives it (`same_held`),
and records both as resumed through the frame, not by type
(`Frames.mark_resumed_through_frame`). The parameters' abstract types (a
`{C : Copy}` whose `C.t` is left abstract) that the generic check's literal
holds by value are arguments of its frame (`Frames.instance_types`, appended
to the extension; `Frame_decl.abstract_self_types` makes them the
declaration's variables), so each specialisation substitutes its argument's
types for them, and the frame is laid out by them. Each distinct application
of an abstract constructor gets its own variable. For example, `K.t[int]`
and `K.t[string]` can have different layouts. The call interprets the
applications once it has resolved the implicit argument. For a local
implicit function, the checker adds these types to the frame extension
before generalising the function so that each call substitutes its own
arguments. Only the remaining tail of the extension is shared.
A local instance's `val` with type variables
of its own is instantiated at each use, so a coroutine holds what it refers
to apart (`Frame_decl.held_apart`): a specialisation to such an instance is
laid out otherwise, an error (`Specialised_coroutine_layout`) naming the
value. A sealed frame is abstract: it is not resumed by type either (see
plans.md).

## Packages' existential types

A package type's abstract type that the packed module does not define is a
fresh variable, fixed by the values matched against it
(`Local_module.Sig_type.Inferred`), so `(module struct let mut co = fun ... end
: S)` packs a frame under `S`'s `type k`. Unlike a named ascription's
inferred abstract type (`Frame_seal.Abstract_types`), it may mention the
enclosing function's type variables: a package is a value.

## Treewalk

- `Value.Coroutine` holds the plan, the captured env, and a state
  (`Start | Suspended { resume; live } | Done | Running`); `live` are the slots
  of the locals live at the suspension. A live local missing at a suspension
  is an internal error.
- Resuming marks the frame `Running`, runs blocks until a `Suspend` (storing the
  live slots) or `Return` (`Done`); resuming `Done` raises `Coroutine_done`, a
  `Running` one `Coroutine_running`; an exception escaping leaves it `Done`.
  The caller's viewpoint is restored however the run ends.
- `Coroutine_frame` `Copy` copies the captures (and, when suspended, the live
  values) through their instances into fresh slots; `Free` frees them in place;
  both raise `Coroutine_running` on a running frame. A `yield_from` child is a
  live value whose instance is its frame's, so it is copied or freed in turn.
- Treewalk lays frames out (for `Stag.Layout.size_of`) through
  `Runtime_types`, from the same `Frames.t` as the compiled engines.

## Suspension plan details

- A place `yield_from` resumes is split into its path (locals, fields, the
  element or pointee of a bound temporary) and the operands it evaluates (a
  dereferenced pointer, an array and index, offsets): those are bound once,
  before the first resume; the path's address is taken anew at each one.
- A yielding local function called more than its arity jumps with its first
  `arity` arguments and applies the result to the rest, evaluated once it
  returns (an application evaluates its function first).
- Each inlined copy of a yielding local function has binders of its own
  (`Code_instantiate.refresh`), so every binder of a plan is bound once.
- Temporaries the plan introduces keep their expression's mode
  (`Made.at`), so `check_suspensions` sees every live value; a live local
  without one is an internal error.
- Frame recursion is checked over all the literals of a component at once:
  an edge from a frame to each frame it holds by value (sealed ones through
  their witnesses), and any cycle is `Recursive_frame`.
- A frame's last argument, its extension, is the variables of what it holds
  that its other arguments do not mention, so its instances hold their own.
  Those are only known as types are, so it is an open tuple: before each `let`
  generalises (`Frame_recursion.extend`), the held variables it generalises
  are added and a new tail of the `let`'s rank is left (so the `let` does not
  generalise the tail); the component's finish closes it with those of rank
  above 0 (`Frame_recursion.finish`). An instance of a frame's held types is
  made at the highest rank of its arguments' variables, so matching it to
  them lowers none of theirs (`Coroutine_frame_info.held_at`). An implicit
  instance holding a frame not finished yet is materialised per use. Completing it when the literal is
  checked is too early: a held type may still be a variable a recursive use
  later binds to the frame itself.
- Treewalk runs a resume's blocks each in an env flattened onto the resume's
  (`Env.flatten`): the same slots, so closures keep theirs, but a loop's
  envs do not chain.

## Milestone B: layouts and compiled engines

### One store of frames

`Program_env` creates the program's `Frames.t` and gives it to the
interpreter (`Interpreter_intf.set_frames`), which gives it to
`Runtime_types.set_frames`: the typechecker records into it, and Treewalk,
Runtime_eval, Core IR and the JIT read the same declarations, so a frame has one
layout everywhere. `Type_match` (now in `lib/types`) walks `TCoroutine` and
`TFrame`, so matching a literal's frame args to an instance's gives its held
types.

### Frame shape (`Stag_runtime_types`)

A concrete frame `TFrame { id = Literal c; args }` (a sealed one first expanded
through its witness, `Frames.expand_sealed`) is laid out as

```
Struct [ Ptr (* the resume function's closure *)
       ; Union [ Struct held(Start); Struct held(Suspended 0); ...
               ; Struct []  (* Done *); Struct [] (* Running *) ] ]
```

with `Repr.Default`, the union's cases `Frame_decl.cases` and each held value's
type instantiated by matching `Frame_decl.args` to `args` (`Cell` a pointer,
`Static` nothing). `Stag.Layout.size_of` of a frame is this shape's size, in
every engine and in `Runner_ops`' operations module before a package erases
the frame to an unsized `k`. A literal without a declaration is
`Shape_error.Unknown_frame`, one given the wrong number of args `Frame_arity`.

### Resuming: by type, or through the frame

Code shared over a frame variable behind a pointer (weak keys, `default_poly`
instances) and a package's abstract `k` can't name the frame they resume. So a
frame stores its resume function (a closure without captures, one static
`Global` of kind `Function`, so making a frame allocates nothing; in a
`Stag.Code.run`, whose functions hold the run's owner, a closure made on the
heap) in its first word, written when the literal is made.

Where the frame's type is known, `Intrinsic.Coroutine_resume` (and `resume`,
`c x`, `yield_from`, a `{C : Coroutine}` instance's) is a `Call_direct` of the
literal's resume by type (`Lower.resume_by_type`), which LLVM can inline: the
type, instantiated in the instance being lowered and with sealed frames seen
through, names a literal (`TFrame (Literal id)`), without weak or generic
variables (nor in a `default_poly` template), and

- `Frames.resumes_by_type id`: no enclosing `let` generalises a variable the
  literal's code mentions (its expressions' types, its binders' types and
  modes) that its frame's arguments don't take: type variables as the frame is
  extended (`Frame_recursion.mark_site_dependent`), mode variables once the
  toplevel generalises (`Frame_recursion.generalized`; eg. a literal resuming
  a frame of its own enclosing function's result, at that function's modes);
  and it has no copy (`record_copy` marks it: a copy's splices may differ);
- none of its captures is `Static` (instantiated where the frame is made);
- lowering reaches its literal (`Lower.add_literals`, from each toplevel and
  each `compile_expr`'s expression, not within quotes or splices' code).

The resume is then lowered once per `Resume_key` (the literal, the type's
`Mono_type.Key`, the substitution's full mode key `Instance_modes` (local
sides, pins and atoms, as `Mono_key`'s), and the run), under the
substitution `Mono_type.Subst.match_scheme` makes of the literal's type to
the instance, memoised before it is lowered (so a frame resuming itself finds
it). A literal made where it resumes by type stores the same function in its
first word, so its frames resume the same however they are resumed.
Otherwise the resume loads the word and calls it on `(ptr[frame], arg)`.

### Resume functions (`Runtime_eval.Lower`)

Per literal by type, or (when not) at a site (`Frame_instance`: the plan, the
declaration, the instance, the bindings of its polymorphic captures, its
layout), one resume function, as `Compiled.Expr.Machine { entry; blocks }`: `entry`
destructures the argument, dispatches on the state's case (`Done` raises
`Coroutine_done`, `Running` `Coroutine_running`), restores the case's held
values into their slots, stores `Running`, and `Goto`s the start or the
suspension's resume block. A plan block is a `Machine` block: its jumps are
`Goto`s (so a yielding tail-recursive local function runs in constant stack),
`Suspend` stores the live values into their case and returns
`Yield`, `Return` stores `Done` and returns `Return`. Each block is protected
by its plan handlers (their binders' slots shared across blocks) and a last
handler storing `Done` and re-raising, so an escaping exception leaves the
frame done. `Coroutine_frame` (`Copy`/`Free`) dispatches on the case and copies
or frees each held value, in Treewalk's order, through its instance.

A local is polymorphic (`Typed.Ident_info.polymorphic`) if its `let`
generalises variables of its own type, decided once as it is generalised:
its type gains generic variables when an enclosing `let` is generalised later,
which leave it one value per frame. A polymorphic local's instances are made
where they are used, so what its body refers to must be where the resume is. `Typed.Expr.Desc.Coroutine`'s
`reached` (from `Suspension_plan.definition_reaches`, recorded for every
generalised local in `Program_env.polymorphic_reaches`) is the monomorphic
locals the literal refers to only through the polymorphic locals it captures;
the plan counts a use of a polymorphic local as a use of what it reaches, so
these are held (and live across suspensions) like any other. A polymorphic
capture's binding in the resume (`static_binding`) has its `sub_captures`
cleared, so its instances find what they refer to in the frame, not in the
function that made it, and a fresh `scope_id`, so its instances are the
resume's own, not those compiled against where the creating function held
what they refer to. Any other binding of one there is an internal error.

`held` locals' placement (a heap cell or a frame slot) is
`Frame_decl.Held.storage`, the one record of it, not recomputed.

Lets in a resume are lowered monomorphically when not polymorphic (a frame holds one value per local), and `Local_uses` counts a
coroutine body as one closure deeper.

### Core IR and LLVM

`Compiled.machine` checks that each `Goto` is in tail position of a block
(not under a `Region`, a `Match` scrutinee, a `Seq`'s first or a `Let`'s
body), and runtime_eval returns `Step_result.Goto` from a block to its
`Machine`.

`Machine` blocks become CFG blocks (`Fn_ctx.machine_blocks`) and `Goto` a
`Jump`; region summaries see through both. Frames are ordinary values of their
shape to the GC: held pointers are in the union's cases' bitmaps.

### `Stag.Code.run`

The code wire carries `Coroutine`, `Yield` and `Yield_from`
(`Code_wire_tags.Expr`; `stag_quote.c` builds, instantiates, erases and
serialises them like the other nodes), and decoded code is checked as written
code is, so a quoted coroutine gets a plan and a declaration at its run. A
`Coroutine_frame` is synthesised, never written, so is never code.

A copy of a literal in code, generated (a run's copy of the tree) or decoded
(the wire carries each `Coroutine`'s `Coroutine_id`), is checked as that
literal (`Source.Expr`'s `Coroutine.literal`): the code's types, and what it
refers to (as the instances of implicits specialised for the literal), name
its frame. So `mk 1` and `mk "s"` in code are the literal's frame at two
arguments, as in the program. A literal's frame holds what it refers to as it
runs, not what its quote's splices refer to as they build it
(`Captures.run_time_free_locals`), so a copy whose splices are settled holds
the same. A copy never replaces the literal's declaration
(`Frames.record_copy`): it records one only where the literal has none (a run
of code from elsewhere), and otherwise must have the same shape
(`Frame_decl.same_shape`; the held types then agree at the same arguments, as
each of their variables is one), or is `Coroutine_copy_mismatch`: a copy whose
spliced code refers to locals of the code around it, or of a literal of
another program (same id, other location).

### Lifting frames (`Persistent_lift`)

`Runtime_types.frame_parts` gives a coroutine's frame as the types of its
parts (the resume closure's, `Frame_decl.Resume.closure`, and each case's
held types): the same function the shape is computed from. Persistent lifting
walks a frame as its resume closure and the fields of the case its state is
in, so a frame (suspended or not) made at compile time and embedded in code or
a global keeps its state, its heap values and its resume function.
