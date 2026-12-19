# Choosing a Core collection

## Keys

`Hash` includes `Eq`. Implement both `equal` and `hash` for a custom key.
Equal keys must have equal hashes. Keep both stable while a key is stored.
A hash is for in-memory use and can change between releases.

```ocaml
module By_length : Hash with type t = string = struct
  type t = string
  let hash (s : string @ local read_only) = Core.String.length s
  let equal (a : string @ local read_only) (b : string @ local read_only) =
    Core.Int.equal (hash a) (hash b)
end

let names = Core.Hashtbl.create {By_length} 16
let example =
  Core.Hashtbl.set names "red" 1;
  Core.Hashtbl.find names "sky"
```

This finds `Some 1`. Omit the module argument to use the implicit instance
for the key type. When the constructor has no key argument, supply the type
there, for example `let ids : Core.Hashtbl.t[string, int] = Core.Hashtbl.create 16`.
The table retains the chosen operations across resizes
and copies. `Hashtbl.add` returns false for an existing key. `set` replaces
the value. Expect amortised constant time with well-distributed hashes
and linear time if all hashes collide. Iteration order is unspecified.
Avoid mutation from iteration callbacks.

## Collection guide

| Modules | Behaviour |
| --- | --- |
| `Hashtbl`, `Hash_set` | Mutable hashed bindings and membership. |
| `Ordered_map`, `Set`, `Multimap` | Persistent AVL trees. Lookup and update take logarithmic time. Traversal is in key order. Multimap values are newest first. |
| `Vec`, `Stack` | Growable arrays with amortised constant-time push. |
| `Deque`, `Queue` | Ring buffer with amortised constant-time operations at either end. Queue exposes FIFO operations. |
| `Doubly_linked` | Constant-time insertion and removal by handle. Removing a detached handle returns `None`. |
| `Heap` | Minimum first. Constant-time peek and logarithmic push and pop. |
| `Nonempty_list`, `Seq` | A guaranteed head, or a lazy sequence whose thunk runs on each force. |
| `Bytes`, `Buffer` | Mutable character storage, or a builder that joins accumulated fragments when taking a snapshot. |

`Ordered_map.empty ()`, `Set.empty ()` and `Heap.create ()` use `Ord`.
Use `empty_with` or `create_with` to pass a comparator directly.
The existing `Map` API still takes a comparator per operation.
Binary set operations use the left set's ordering. Intersection, difference
and subset rebuild the right index under this ordering, so they also work
when custom comparators disagree about equality.

## Compiler use

- `Intern` assigns dense IDs starting at zero. IDs belong to one table.
- `Worklist` queues a key at most once until it is dequeued.
- `Memo` caches successful calls. Recursive calls must make progress.
- `Graph` stores directed edges in insertion order and permits parallel edges.
  It supports breadth-first and depth-first traversal, topological sorting
  (`None` on cycles) and strongly connected components.
- `Union_find` uses union by size and path compression. Representatives
  can change after a union.
- `Bitset` packs a fixed range of indices into 64-bit words. Binary
  operations require equal lengths and return a fresh bitset.
- `Trie` stores string keys persistently. `longest_prefix` returns the
  matched length and value. The empty string is a valid key.
