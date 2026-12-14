# Incremental Computation Framework (`Incr`)

Design notes for Stag's incremental computation library, built on unboxed
stackless coroutines, first-class modules (`unsized`), functors, modes, and
runtime code generation (`Stag.Code.run`).

Targets two primary workloads:

- **Excel-like reactive spreadsheets:** large DAGs of fine-grained formulas,
  dynamic dependencies (`IF`, `INDIRECT`), early cutoff, per-node cycle and
  error isolation, and lazy necessary-only recomputation via observers.
- **Incremental SQL evaluators:** both scalar/aggregate value nodes and
  persistent delta-propagating stream operators (`filter`, `map`, `join`,
  `group_by`, `top_k`, `Incr_map`), with future runtime compilation and fusion
  of hot subgraphs.

---

## Core principles

1. **Direct-style dependencies via `yield_from`, not monadic `bind`.**
   Every node body is a stackless coroutine `(unit =[Req.t]=> 'a)['k]` (or
   `(unit =[Req.t]=> never)['k]` for persistent stream operators). Reading a
   dependency uses `yield_from (Incr.read dep) ()`, whose return type `'a` is
   polymorphic at every call site while `Req.t` stays monomorphic. No GADTs,
   no monadic `let%bind` allocations, and `peek_unchecked` stays private to
   `Incr` so callers can never read stale or untracked nodes.
2. **Pure by default; side effects in `Expert`.**
   `Incr.node` relies on a caller contract, not a mode check. Nodes and cutoffs
   must be deterministic given tracked input versions. Use immutable or
   versioned data and isolate mutable state between snapshots. Violations can
   cause stale results or repeated effects, but must not compromise memory safety.
   `Incr.Expert` allows unrestricted side effects (with opt-in checkpointing).
3. **Per-node error and cycle isolation.**
   Each node caches `Node_value.t['a] = Unset | Value of 'a | Error of exn |
   Cycle`. A circular dependency or raised exception poisons only that node and
   its transitive dependents (which can observe or recover from it via
   `read_result`) rather than aborting stabilization for the rest of the graph.
4. **Minimal boxing and `local` allocation by default.**
   - `Node_cell.t['a]` stores graph metadata (`Node_meta.t`) and the typed cache
     (`Node_value.t['a]`) **inline in one heap block**—no extra `box` around
     `'a`. `Incr.t['a]` is a 1-word `ptr[Node_cell.t['a]]`.
   - `Var.t['a]` and `Incr.return` need no runner package: **1 heap block
     total**.
   - Stabilization walks concrete `ptr[Node_meta.t]` pointers directly without
     unpacking any first-class module on the hot scheduling path.
   - Temporary stabilization scratch buffers, dependency diffs, and transient
     single-epoch deltas use `region_` / `local` / `stack_` allocation.
   - `read_local`, `Cutoff.t`, and `Observer.with_value` borrow cached values
     via `ptr['a] @ local read_only` (zero-copy; Stag's no-`local`-across-`yield`
     rule guarantees borrows never dangle across a suspension).

---

## Memory layout and runtime representation

### Single-block `Node_cell` + swappable `RUNNER`

```ocaml
module Node_value = struct
  type t['a] =
    | Unset
    | Value of 'a
    | Error of exn
    | Cycle
end

module Node_meta = struct
  type t =
    { id : int
    ; mutable height : int
    ; mutable changed_at : int
    ; mutable recomputed_at : int
    ; mutable necessary_count : int
    ; mutable in_recompute_heap : bool
    ; mutable heap_index : int
    ; mutable state : Node_state.t          (* Clean | Dirty | Computing *)
    ; parents : array[ptr[t]]               (* reverse deps: dependents *)
    ; children : array[ptr[t]]              (* current forward deps *)
    ; mutable runner : option[(module RUNNER)]
    ; mutable checkpoints : Checkpoint_list.t
    }
end

(* One heap block per node: concrete metadata + inline unboxed value cache.
   Requires Go-style mixed layout so Box.at (.meta) is addressable for any 'a. *)
module Node_cell = struct
  type t['a] =
    { mut meta : Node_meta.t
    ; mut cache : Node_value.t['a]
    }
end

(* Exposed typed handle: 1 word, zero extra indirection. *)
type t['a] = ptr[Node_cell.t['a]]
```

- `Var.create` and `Incr.return` set `meta.runner = None` (single allocation).
- Computed nodes allocate one `Node_cell` plus one `(module RUNNER)` block.
- Keeping `meta.runner` mutable lets `Expert.swap_runner` hot-swap an
  interpreted node with a JIT-compiled native specialization without
  invalidating any `Incr.t['a]` handle, observer, or graph edge.

### Type-erased `RUNNER` and shared vtable

Wrapping the user's coroutine `(unit =[Req.t]=> 'a)['k]` to update
`cell.cache`, apply `cutoff`, and return `changed : bool` eliminates `type r`
from `RUNNER` completely:

```ocaml
module Req = struct
  type t =
    | Need of ptr[Node_meta.t]      (* ensure dep is stabilized & record edge *)
    | Checkpoint                    (* explicit checkpoint hint *)
    | Emit_changed of bool          (* persistent stream node finished epoch *)
end

(* Captureless method table: packed once per concrete 'k as an immortal/shared
   package so each node block pays only 1 word for all runner operations. *)
module type RUNNER_OPS = sig
  type k : unsized
  val frame_bytes : int
  val step : ptr[(unit =[Req.t]=> bool)[k]] @ local -> step[Req.t, bool]
  val reset :
    dst:ptr[(unit =[Req.t]=> bool)[k]] @ local
    -> src:ptr[(unit =[Req.t]=> bool)[k]] @ local
    -> unit
  val snapshot :
    ptr[(unit =[Req.t]=> bool)[k]] @ local
    -> box[(unit =[Req.t]=> bool)[k]]
  val restore :
    dst:ptr[(unit =[Req.t]=> bool)[k]] @ local
    -> src:box[(unit =[Req.t]=> bool)[k]]
    -> unit
end

module type RUNNER = sig
  type k : unsized
  val ops : (module RUNNER_OPS with type k = k)
  val mut co : (unit =[Req.t]=> bool)[k]
  val fresh : (unit =[Req.t]=> bool)[k]
end
```

Notice how all three execution modes share the **exact same `RUNNER`**:

1. **Value nodes (Excel cells, derived expressions):** run `co` to `Return
   changed` (or catch an exception and store `Error exn`), updating `cell.cache`
   in place and returning whether `cutoff` detected a change.
2. **Persistent stream / SQL delta operators:** never return; each epoch resumes
   `co` until `Yield (Emit_changed changed)`, keeping operator state (hash join
   tables, group-by aggregates, top-K heaps) inline inside the coroutine frame.
3. **JIT-compiled / fused runners:** produced via `Stag.Code.run` and installed
   with `Expert.swap_runner`.

---

## Adaptive checkpointing

Stag coroutines are plain copyable values, so saving a mid-computation
checkpoint is just copying the frame (`O.snapshot (&R.co)`). Checkpointing
every `yield` would waste memory on trivial Excel cells (`A1 + B1`), so the
runtime checkpoints **adaptively**:

- `State.Config.t` configures:
  - `min_checkpoint_ns : int` (or work/dep-read threshold): only snapshot when
    the stretch of work since the last checkpoint exceeded this cost.
  - `max_checkpoint_frame_bytes : int`: skip checkpointing if
    `O.frame_bytes` exceeds the limit (uses compiler `size_of`).
  - `max_checkpoints_per_node : int`: bound per-node checkpoint memory.
- **Pure nodes (`Incr.node`):** adaptive checkpointing is enabled automatically.
  Callers promise replay safety. Copying a frame does not undo mutations
  through shared pointers, and `portable` does not rule out effects.
- **Impure nodes (`Incr.Expert.node`):** default to restarting from `fresh`,
  with opt-in `~checkpoint:true` or explicit `yield_from (Incr.checkpoint ()) ()`
  at points the caller knows are safe to replay from. Even a fresh restart
  can repeat effects.
- **Invalidation & rollback:** each checkpoint is tagged with the child
  dependency index `i` at which it was taken. When dependency `k` changes, the
  stabilizer finds the latest checkpoint with `i <= k`, restores it via
  `O.restore`, drops checkpoints with `i > k` (and unsubscribes stale dynamic
  dependencies if the resumed path diverges), and resumes from `i`. If no
  checkpoint exists with `i <= k`, it calls `O.reset ~dst:(&R.co) ~src:(&R.fresh)`.

---

## Stabilization and cycle / error semantics

- **Height-ordered push-pull (Jane Street `Incremental` model):**
  - Only **necessary** nodes (`necessary_count > 0`, reachable from an active
    `Observer.t`) are scheduled in the height-indexed recompute heap.
  - Dynamic dependencies discovered during `step` (`Yield (Need dep)`):
    - If `dep.state = Computing` (currently on the active stabilization stack):
      **cycle detected!** Mark the current node's cache as `Cycle`, record the
      dependency so future changes that break the cycle re-trigger it, and
      finish this node without aborting stabilization of unrelated subgraphs.
    - If `dep` is already clean (`recomputed_at = current_epoch`): fast path in
      `Incr.read` avoids yielding at all.
    - If `dep` is dirty or has `height >= self.height`: bump `self.height`
      (adjusting the recompute heap) and stabilize `dep` first (or suspend
      `self` back into the heap at its new height).
  - **Cutoff:** `Cutoff.t['a]` compares `old` and `new` caches by `ptr['a] @
    local read_only`; if unchanged, `changed_at` is not bumped and dependents
    are not recomputed.
  - **Cooperative stabilization:** `stabilize_with_fuel state ~fuel` pauses and
    returns `` `Incomplete | `Done `` so interactive UIs (spreadsheets) stay
    responsive under massive recalculations.
  - **Error propagation:**
    - `Incr.read n`: if `n` holds `Value v`, returns `v`; if `Error exn`,
      propagates `Error exn` to the reading node (stored in its `Node_value`);
      if `Cycle`, propagates `Cycle`.
    - `Incr.read_result n`: returns `Node_value.t['a]` (or `Result`) directly so
      a formula like `IFERROR(A1, 0)` can catch errors or cycles locally!

---

## Surface API

### Functor for graph isolation

```ocaml
module type S = sig
  module State : sig
    module Config : sig
      type t =
        { min_checkpoint_ns : int
        ; max_checkpoint_frame_bytes : int
        ; max_checkpoints_per_node : int
        }

      val default : t
    end

    type t
    val create : ?config:Config.t -> unit -> t
    val stabilize : t -> unit
    val stabilize_with_fuel : t -> fuel:int -> [ `Done | `Incomplete ]
  end

  type t['a]

  module Value : sig
    type t['a] =
      | Value of 'a
      | Error of exn
      | Cycle
  end

  module Cutoff : sig
    type t['a] = ptr['a] @ local read_only -> ptr['a] @ local read_only -> bool

    val never : t['a]
    val always : t['a]
    val of_equal : ('a @ local read_only -> 'a @ local read_only -> bool) -> t['a]
    val poly_equal : t['a]
  end

  module Var : sig
    type t['a]
    val create : State.t -> 'a -> t['a]
    val set : t['a] -> 'a -> unit
    val value : t['a] -> 'a
    val watch : t['a] -> t['a]  (* outer Incr.t['a] *)
  end

  module Observer : sig
    type t['a]
    val create : t['a] -> t['a]
    val value : t['a] -> Value.t['a]
    val value_exn : t['a] -> 'a
    val with_value : t['a] -> (ptr['a] @ local read_only -> 'b) -> Value.t['b]
    val on_update_exn : t['a] -> f:(Value.t['a] -> unit) -> unit
    val disallow_future_use : t['a] -> unit
  end

  (* Coroutine read primitives (used via `yield_from`). *)
  type req
  val read : t['a] -> (unit =[req]=> 'a)[Read_k]
  val read_local : t['a] -> (unit =[req]=> ptr['a] @ local read_only)[Read_local_k]
  val read_result : t['a] -> (unit =[req]=> Value.t['a])[Read_result_k]
  val checkpoint : unit -> (unit =[req]=> unit)[Checkpoint_k]

  (* Caller promises replay safety; adaptive checkpointing enabled. *)
  val return : State.t -> 'a -> t['a]
  val node
    :  ?cutoff:Cutoff.t['a]
    -> State.t
    -> (unit =[req]=> 'a)['k]
    -> t['a]

  (* Static-arity fast paths (no dynamic dependency diffing or checkpoints). *)
  val map : ?cutoff:Cutoff.t['b] -> t['a] -> f:('a @ local read_only -> 'b) -> t['b]
  val map2
    :  ?cutoff:Cutoff.t['c]
    -> t['a]
    -> t['b]
    -> f:('a @ local read_only -> 'b @ local read_only -> 'c)
    -> t['c]
  val both : t['a] -> t['b] -> t['a * 'b]
  val bind : t['a] -> f:('a -> t['b]) -> t['b]

  (* Time & dynamic scopes (Jane Street Incremental parity). *)
  module Scope : sig
    type t
    val top : State.t -> t
    val is_necessary : t -> bool
  end

  module Clock : sig
    type t
    val create : State.t -> start:int -> t
    val advance : t -> to_:int -> unit
    val at : t -> int -> t[[ `Before | `After ]]
    val step_function : t -> init:'a -> (int * 'a) list -> t['a]
  end

  (* Persistent delta-stream layer for Incremental SQL & Incr_map. *)
  module Stream : sig
    type delta_node['d] = t['d]

    val stateful
      :  State.t
      -> (unit =[req]=> never)['k]
      -> emit_type:Stag.Type.t['d]
      -> delta_node['d]
  end

  (* Expert API: arbitrary side effects, manual graph edits, runner hot-swap. *)
  module Expert : sig
    val node
      :  ?cutoff:Cutoff.t['a]
      -> ?checkpoint:bool
      -> State.t
      -> (unit =[req]=> 'a)['k]
      -> t['a]

    module Dependency : sig
      type t['a]
      val create : ?on_change:('a @ local read_only -> unit) -> t['a] -> t['a]
      val value : t['a] -> ptr['a] @ local read_only
    end

    module Node : sig
      type node['a] = t['a]
      val create : State.t -> (unit -> 'a) -> node['a]
      val add_dependency : node[_] -> Dependency.t[_] -> unit
      val remove_dependency : node[_] -> Dependency.t[_] -> unit
      val make_stale : node[_] -> unit
      val set_cutoff : node['a] -> Cutoff.t['a] -> unit
      val swap_runner : node['a] -> (module RUNNER) -> unit
    end
  end
end

module Make () : S
```

### Example: Excel formula cell with `IFERROR` and dynamic branch

```ocaml
let cell_c1 =
  Incr.node state (fun () =>
    match yield_from (Incr.read_result cell_a1) () with
    | Error _ | Cycle -> 0.0
    | Value a ->
      if a > 0.0 then
        let b = yield_from (Incr.read cell_b1) () in
        a *. b
      else
        yield_from (Incr.read cell_d1) ())
```

### Example: Zero-copy large-struct read

```ocaml
let total_rows =
  Incr.node state (fun () =>
    let tbl = yield_from (Incr.read_local big_table) () in
    (* `tbl : ptr[Table.t] @ local read_only`: borrowed directly from the
       upstream node's cache without copying; Stag's coroutine mode check
       forbids keeping `tbl` live across the next `yield_from`. *)
    Table.row_count tbl)
```

---

## Incremental SQL & `Incr_map` layer (built on `Stream` + functors)

- `module Incr_map.Make (K : ORD)` provides diff-based incremental maps
  (`mapi`, `filter_mapi`, `merge`, `unordered_fold`, `index_by`, `join`,
  `subrange`), where each operator is a persistent coroutine holding its
  maintained index inline and processing only the changed keys per stabilization
  epoch.
- Transient diff batches (`array[Key_change.t['k, 'v]] @ local`) can be
  allocated in the stabilization step's `region_` when consumed synchronously by
  downstream operators in the same epoch, avoiding heap churn on single-row
  updates.
- For SQL queries (`SELECT` / `WHERE` / `JOIN` / `GROUP BY` / `ORDER BY ...
  LIMIT`), each relational operator maps directly to a persistent `Stream` node
  over Z-set / keyed-table deltas, composable with regular scalar `Incr.t`
  nodes (e.g. query parameters or scalar subqueries).

---

## Future: Fused `RUNNER` runtime code generation (`Stag.Code.run`)

Planned after the base library works end-to-end:

- **Graph/Plan IR (`Incr.Plan`):** represent a static subgraph of Excel cells or
  a SQL relational pipeline as an explicit data structure (`Plan.t`), with
  known external inputs (`array[ptr[Node_meta.t]]`) and internal intermediate
  expressions.
- **Staged fusion:** at run time, walk `Plan.t` to generate a single typed quote
  `<(unit =[req]=> bool)[...]>`:
  - Inlines intermediate cell formulas / SQL expressions (eliminating per-cell
    node headers, heap allocations, dependency edges, and cutoff dispatch for
    fused interior nodes).
  - Specializes column layouts, predicates, and aggregations to the concrete
    schema.
  - Emits one specialized `(module RUNNER)` via `Stag.Code.run`.
- **Hot-swapping:** install the compiled fused `RUNNER` into the live graph via
  `Expert.Node.swap_runner`, keeping existing `Var`s and `Observer`s intact.
- **De-optimization / fallback:** if a dynamic dependency changes topology (e.g.
  an Excel cell formula is edited), swap back to interpreted nodes or re-fuse
  just the affected region.

---

## Compiler prerequisites (tracked across Milestones 1–5)

1. **First-class modules over sized values** *(Milestone 1, done)* — `(module S)`,
   `(val e)`, `let module`.
2. **Go-style mixed layout** *(Milestone 2, done)* — makes `Node_cell` (mixing
   scalars and pointers) addressable so `Box.at cell (.meta)` gives a 1-word
   interior `ptr[Node_meta.t]`, and makes coroutine frames addressable for
   `resume`.
3. **First-class modules with `unsized` types** *(Milestone 3, done)* — `type k :
   unsized` for `RUNNER` and `RUNNER_OPS`, inline unsized `val mut co` and
   `val fresh`, and `&R.co` / `&R.fresh` local pointers.
4. **Modular implicits + prelude `Copy` / `Free`** *(Milestone 4, done)* —
   signature-indexed modular implicits and prelude `Free` / `Copy` (`free` /
   `copy`, see [modular_implicits.md](modular_implicits.md)) so
   `RUNNER_OPS.snapshot` / `reset` / `restore` / checkpoint eviction can
   deep-copy or CoW-snapshot and release non-GC/refcounted frame state while
   keeping `Incr.t` handles aliased (and leaving GC-only values as a no-op
   `free`).
5. **Coroutines + `DYN_CO` + `size_of`** *(Milestone 5)* — `(a =[y]=> r)['k]`,
   yielding local tail-recursive `let`s, `yield_from`, `never`, bit-copyable
   frames with compiler-synthesised `FREE`/`COPY` implicits,
   no-`local`-across-`yield` enforcement, and
   `Stag.Layout.size_of : Stag.Type.t['a] -> int` so `RUNNER_OPS.frame_bytes`
   can feed the adaptive checkpointer's size limit without runtime reflection
   overhead.
