# Learn stag in Y minutes

stag is a staged ML: OCaml-like syntax, by-value records and variants,
explicit pointers, typed quotes (`.< e >.`) and splices (`.~e`) that run code
at compile time (or at run time with `Stag.Code.run`), first-class and
`unsized` modules, modular implicits, and OxCaml-style modes tracking *when*
(stage), *where from* (provenance), *how long* (locality), and *whether
writable* (access) a value is. It is implemented in OCaml. It compiles to LLVM
IR that `clang` turns into native binaries (see [semantics.md](semantics.md);
`stag run` interprets over the real runtime).

```sh
stag check FILE.stag           # typecheck, print the signature
stag check -modes FILE.stag    # ... with every mode and mode constraint
stag print-interface FILE.stag # print an inferred .stagi interface
stag run FILE.stag             # typecheck and evaluate
stag test FILE.stag            # run let%expect_test tests (-promote to accept)
stag fmt -inplace FILE.stag
```

Comments below show what the checker prints (`val x : t`), and the value a
toplevel ends up with (`val x : t = v`), what is printed (`prints: ...`) and
error messages (`Error: ...`). Each code block is a program of its own, the file
`doc.stag` (so the module `Doc`), and they are all checked and run by `lib/driver/test/test_learn_stag.ml`, which fails
if a comment no longer holds. For the details, see [syntax.md](syntax.md),
[semantics.md](semantics.md) and [modes.md](modes.md).

## Basics

```stag
(* Comments are (* nestable *) as in OCaml. *)

let answer = 42                    (* val answer : int = 42 *)
let million = 1_000_000            (* val million : int = 1000000 *)
let negative = -7                  (* val negative : int = -7 *)
let greeting = "hello\tworld\n"    (* val greeting : string *)
let raw = {|no \escapes here|}     (* val raw : string = "no \\escapes here" *)
let letter = 'x'                   (* val letter : char = 'x' *)
let yes = true                     (* val yes : bool = true *)
let nothing = ()                   (* val nothing : unit = () *)

(* There are no infix operators (yet), and no binary minus: arithmetic and
   comparison are functions. `-` only makes a literal negative. *)
let sum = Int.add 1 2                       (* val sum : int = 3 *)
let diff = Int.sub 10 (-3)                  (* val diff : int = 13 *)
let quotient = Int.div 17 5                 (* val quotient : int = 3 *)
let smaller = Int.lt 1 2                    (* val smaller : bool = true *)
let joined = String.append "foo" "bar"      (* val joined : string = "foobar" *)
let shown = Int.to_string 42                (* val shown : string = "42" *)
let flipped = Bool.not true                 (* val flipped : bool = false *)

(* Functions. Every function is curried. *)
let add x y = Int.add x y          (* val add : int -> int -> int *)
let add5 = add 5                   (* val add5 : int -> int *)
let eight = add5 3                 (* val eight : int = 8 *)
let twice f x = f (f x)            (* val twice : ('a -> 'a) -> 'a -> 'a *)
let square = fun x -> Int.mul x x  (* val square : int -> int *)
let sixteen = twice square 2       (* val sixteen : int = 16 *)
let shout (s : string) : string = String.append s "!"
(* In an annotation, `_` is a type left to inference. *)
let size (a : array[_]) = Array.length a  (* val size : array['a] -> int *)

(* Every `let` is recursive: there is no `rec`. There is no `if` either:
   match on a bool. As a `let` is recursive, a value can't use the one it
   shadows, nor itself: `let s = String.length s` is an error (the `s` is
   the one being defined). Write `let nonrec s = String.length s` to use the
   outer `s` (`type nonrec` is the same for types). *)
let fact n =
  match Int.equal n 0 with
  | true -> 1
  | false -> Int.mul n (fact (Int.sub n 1))
let fact10 = fact 10               (* val fact10 : int = 3628800 *)
let word = "hello"
let word_length = let nonrec word = String.length word in word
(* val word_length : int = 5 *)

(* Toplevels may be used before they are defined, and mutually recursive. *)
let is_even n = match n with 0 -> true | _ -> is_odd (Int.sub n 1)
let is_odd n = match n with 0 -> false | _ -> is_even (Int.sub n 1)
let even10 = is_even 10            (* val even10 : bool = true *)

(* `e1; e2` sequences, `let ... in` is local. *)
let hello =
  let name = "stag" in
  print_string "hello, ";
  print_endline name               (* prints: hello, stag *)
```

## Records, tuples and variants

Records, tuples and variants are *values*, copied as a whole, like C structs:
there are no mutable fields (mutation goes through pointers, below).

```stag
type point = {x : int; y : int}     (* type point = { x : int; y : int } *)
let origin = {x = 0; y = 0}         (* val origin : point = {Doc.x = 0; y = 0} *)
let moved = {origin with y = 5}     (* val moved : point = {Doc.x = 0; y = 5} *)
let y = moved.y                     (* val y : int = 5 *)

let pair = (1, "one")               (* val pair : int * string = (1, "one") *)

type shape = Circle of int | Rect of int * int | Empty
let shapes = (Circle 2, Rect (3, 4), Empty)

(* Type parameters are written in brackets, after the name. *)
type tree['a] = Leaf | Node of 'a * ptr[tree['a]] * ptr[tree['a]]

(* Polymorphic variants and polymorphic (structural) records use backticks. *)
let tag = `Num 7                    (* val tag : [`Num of int; ..'a] *)
let person = {`name = "ada"; `age = 36}
(* val person : {`age : int; `name : string} *)
let older = {person with `age = Int.add person.`age 1}
let with_id = {`id = 1 | person}   (* extend *)
let without_age = person \ `age    (* restrict *)
(* val without_age : {`name : string} *)

(* Functions on polymorphic records are row-polymorphic. *)
let get_name r = r.`name
(* val get_name : {`name : 'a; ..'b} -> 'a *)
```

## Pattern matching

```stag
type shape = Circle of int | Rect of int * int | Empty

let area s =
  match s with
  | Circle r -> Int.mul 3 (Int.mul r r)
  | Rect (w, h) -> Int.mul w h
  | Empty -> 0
let areas = (area (Circle 2), area (Rect (3, 4)))  (* val areas : int * int = (12, 12) *)

(* Literals, tuples, records, wildcards, nesting. Arms extend as far as
   possible, so parenthesize nested matches. *)
let describe p =
  match p with
  | (0, _) -> "zero"
  | (1, "one") -> "one, spelled out"
  | (n, _) -> Int.to_string n
let d = describe (1, "one")         (* val d : string = "one, spelled out" *)

let size v =
  match v with
  | `Num n -> n
  | `Str s -> String.length s
  | `Nothing -> 0
(* val size : [`Nothing | `Num of int | `Str of string] -> int *)

let name_of r = match r with {`name = n; ..} -> n

(* Exceptions: declared like constructors, handled by `exception` arms of a
   match (there is no `try`). *)
exception Not_found of string
let lookup k = match k with "a" -> 1 | _ -> raise (Not_found k)
let safe k =
  match lookup k with
  | v -> v
  | exception Not_found _ -> -1
let found = (safe "a", safe "b")    (* val found : int * int = (1, -1) *)

(* Or-patterns: either alternative, binding the same variables. *)
let corners s =
  match s with
  | Circle _ | Empty -> 0
  | Rect (n, _) | Rect (_, n) -> n  (* the first that matches binds n *)
let c = corners (Rect (3, 4))       (* val c : int = 3 *)
let small n = match n with 1 | 2 | 3 -> true | _ -> false
let s = (small 2, small 7)          (* val s : bool * bool = (true, false) *)
let either v = match v with `L n | `R n -> n
(* val either : [`L of 'a | `R of 'a] -> 'a *)
```

A match must be exhaustive: the error names a value no arm matches. An arm
that can never match is a warning.

```stag-error
type shape = Circle of int | Rect of int * int | Empty
let f s = match s with Circle _ -> 0 | Rect (0, _) -> 1
(* Error: This match is not exhaustive [non-exhaustive]: it does not cover `Empty` *)
```

```stag
let g n = match n with 0 -> "zero" | _ -> "other" | 1 -> "one"
(* Warning: This case is unused [unused-arm] *)

(* Warnings are set as in OCaml, by name: [@warning "..."] after an
   expression, [@@warning "..."] after a declaration, [@@@warning "..."] for
   the rest of the module. "-" turns one off, "+" makes it a warning, "@" an
   error; `stag check -w SPEC` sets the defaults. *)
let h n = (match n with 0 -> "zero" | _ -> "other" | 1 -> "one") [@warning "-unused-arm"]
let partial n = match n with 0 -> "zero"
[@@warning "+non-exhaustive"]
```

Both alternatives of an or-pattern must bind the same variables.

```stag-error
let g s = match s with Circle r | Empty -> 0 | Rect _ -> 1
(* Error: The variable r is bound by only one side of this or-pattern *)
```

## Pointers

`ptr[t]` is the mutable pointer type, `Ptr.make e` allocates, `p.*` (or `*p`)
reads, `p.* <- v` stores. `box[t]` is its immutable counterpart: `Box.make e`
allocates, `b.*` and `*b` read, and nothing can store into it. Recursive types
must go through a pointer or a box (or a function): the prelude's `list` is
`Nil | Cons of box['a * list['a]]`.

```stag
let p = Ptr.make 1                  (* val p : ptr[int] *)
let one = p.*                       (* val one : int = 1 *)
let stored = p.* <- 2; p.*          (* val stored : int = 2 *)

type point = {x : int; y : int}
let q = Ptr.make {x = 1; y = 2}
let copy = q.*                      (* records are values: a copy *)
let after =
  q.*.x <- 10;                      (* store into a field of the pointee *)
  (q.*, copy)
(* val after : point * point = ({Doc.x = 10; y = 2}, {Doc.x = 1; y = 2}) *)

(* `*p` in a pattern matches the pointee. *)
type tree = Leaf of int | Branch of ptr[tree * tree]
let rec_sum t =
  match t with
  | Leaf n -> n
  | Branch *(l, r) -> Int.add (rec_sum l) (rec_sum r)
let tree = Branch (Ptr.make (Leaf 1, Branch (Ptr.make (Leaf 2, Leaf 3))))
let total = rec_sum tree            (* val total : int = 6 *)
```

```stag-error
type bad = Bad of int * bad        (* Error: recursive *)
```

```stag
let b = Box.make (1, 2)             (* val b : box[int * int] *)
let pair = b.*                      (* val pair : int * int = (1, 2) *)
(* An unannotated dereference is of a ptr: annotate a box you are given. *)
let first (b : box[int * int]) = match b.* with (x, _) -> x
```

```stag-error
let b = Box.make 1
let bad (u : unit) = b.* <- 2
(* Error: A box is immutable *)
```

## Mutable variables

`let mut` binds a variable that `<-` assigns. Closures capture it by reference.

```stag
let count_to n =
  let mut total = 0 in
  let add k = total <- Int.add total k in
  add n;
  add n;
  total
let c = count_to 3                  (* val c : int = 6 *)

(* A toplevel `let mut` is a mutable global. *)
let mut counter = 0
let tick u = counter <- Int.add counter 1
let ticked = tick (); tick (); counter    (* val ticked : int = 2 *)
```

```stag-error
let x = 1
let f u = x <- 2                   (* Error: x is not mutable *)
```

## Places, `&x` and offsets

`&` takes a local pointer to a place: a `let mut` local (giving a `writable`
pointer), an immutable local (giving a `read_only` pointer), or a field or
dereference of one. `offset[s, a]` is a first-class typed byte offset into a
record (`(.field)`), composed with `Offset.compose` and projected with `x.@o`
or `&x.@o`.

```stag
type point = {x : int; y : int}
type seg = {a : point; b : point}

let bump_x _ =
  let mut p = {x = 1; y = 2} in
  let px = &p.x in
  px.* <- 10;
  p.x
let bumped = bump_x ()              (* val bumped : int = 10 *)

(* Immutable locals can be addressed too: the pointer is read_only. *)
let peek _ =
  let p = {x = 3; y = 4} in
  let r = &p in
  r.*.y
let peeked = peek ()                (* val peeked : int = 4 *)

(* First-class field offsets: write `(.f)` or `(.a.b)`, or compose them, and
   project through values or pointers. *)
let off_by : offset[seg, int] = Offset.compose (.b) (.y)
let read_by (s : seg) = s.@off_by
let seg_y = read_by {a = {x = 1; y = 2}; b = {x = 3; y = 9}}
(* val seg_y : int = 9 *)

let set_by _ =
  let mut s = {a = {x = 1; y = 2}; b = {x = 3; y = 4}} in
  let p = &s.@off_by in
  p.* <- 99;
  s.b.y
let updated_y = set_by ()           (* val updated_y : int = 99 *)
```

```stag-error
let bad _ =
  let x = 1 in
  let p = &x in
  p.* <- 2
(* Error: This is read_only *)
```

## Arrays

`array[t]` is a growable mutable array: `[|a; b; c|]` is a literal, `a.[i]`
reads, `a.[i] <- v` writes, `Array.push` appends, `Array.length` gives the
length (`Array.capacity` how many it holds before a push grows it), and `[|a; b|]` / `[|a; ..|]` match in patterns.

```stag
let xs = [|10; 20; 30|]             (* val xs : array[int] *)
let len = Array.length xs           (* val len : int = 3 *)
let after =
  xs.[1] <- 25;
  Array.push xs 40;
  (xs.[1], Array.length xs)
(* val after : int * int = (25, 4) *)

let doubled = Array.map (Int.mul 2) [|1; 2; 3|]
let first_or_zero a =
  match a with
  | [| |] -> 0
  | [| x; .. |] -> x
let f0 = first_or_zero doubled      (* val f0 : int = 2 *)
```

## Lists, options and results

```stag
let xs = [1; 2; 3]                  (* val xs : list[int] *)
let rec_len l = match l with [] -> 0 | Cons *(_, rest) -> Int.add 1 (rec_len rest)
let first l = match l with [] -> None | [x] -> Some x | Cons *(x, _) -> Some x
let hd = first xs                   (* val hd : option[int] = Some 1 *)

(* The core library is the prelude's module Core. *)
let doubled = Core.List.map (Int.mul 2) xs   (* val doubled : list[int] *)
let total = Core.List.fold_left Int.add 0 xs (* val total : int = 6 *)
let evens = Core.List.filter (fun x -> Int.equal (Int.rem x 2) 0) [1; 2; 3; 4]
let found = Core.List.find (Int.equal 5) xs  (* val found : option[int] = None *)
let default = Core.Option.value found 0      (* val default : int = 0 *)
let parsed = Core.Int.of_string "12"         (* val parsed : option[int] = Some 12 *)
let res = Core.Result.map (Int.add 1) (Ok 1)
let words = Core.String.concat ", " ["a"; "b"]  (* val words : string = "a, b" *)
let sexp = Core.Sexp.to_string (Core.Sexp.List [Core.Sexp.Atom "a"; Core.Sexp.Atom "b c"])
(* val sexp : string *)
```

## Modules, files and tests

```stag
module Geometry = struct
  type point = {x : int; y : int}
  let origin = {x = 0; y = 0}
  module Inner = struct
    let unit_x = {x = 1; y = 0}
  end
end

let o = Geometry.origin
let ux = Geometry.Inner.unit_x.x    (* val ux : int = 1 *)
(* Fields and constructors are found through the type when it is known. *)
let get_x (p : Geometry.point) = p.x

(* A root path, starting with `.`, names a declaration from the root, whatever
   shadows it locally. This file is doc.stag, so its module is Doc. *)
let x = 10
let shadowed = let x = 1 in .Doc.x (* val shadowed : int = 10 *)
let prim = .Int.add 1 2            (* the prims and prelude are roots too *)

(* Expect tests, as ppx_expect: `stag test` corrects the [%expect]s. *)
let%expect_test "addition" =
  print_int (Int.add 1 2);
  [%expect {| 3 |}]

(* Benchmarks, run by `stag bench`. *)
let%bench "fact" = Int.mul 2 3
```

Each file is a module (`foo_bar.stag` is `Foo_bar`), and files may refer to
each other in any order. A `foo.stagi` beside `foo.stag` is its interface,
sealing the file's module (hiding internal values and making types abstract;
`stag print-interface FILE.stag` prints an inferred interface). Signatures can
also seal submodules directly (`module M : S = struct ... end`), constrain
types (`S with type t = int`), `include` other modules or signatures, and
`open` a module's members into scope.

```stag
module type Counter = sig
  type t
  val make : int -> t
  val inc : t -> int
end

module Counter : Counter = struct
  type t = ptr[int]
  let make n = Ptr.make n
  let inc c =
    let next = Int.add c.* 1 in
    c.* <- next;
    next
end

let c = Counter.make 0
let first_two = (Counter.inc c, Counter.inc c)
(* val first_two : int * int = (1, 2) *)
```

Projects are built by `stag-build`, from a `stag-project` file at the root and
one `stag` stanza file per directory, dune-style (see
[README.md](../README.md#stag-build)):

```stag-project
-- math/stag
(library (name math))
-- math/arith.stag
let square x = Int.mul x x
let%expect_test "square" =
  print_int (square 7);
  [%expect {| 49 |}]
-- ffi/stag
(library (name ffi) (compile_time_c_calls))
-- ffi/c.stag
external labs : int -> int = "labs"
-- bin/stag
(executable (name main) (libraries math ffi))
-- bin/main.stag
(* Library `math`'s file arith.stag is Math.Arith. *)
let main = print_endline (Int.to_string (Math.Arith.square 7))   (* prints: 49 *)
(* `(compile_time_c_calls)` lets ffi's externals run at compile time. *)
let at_compile_time = .~(match Ffi.C.labs (-3) with 3 -> .<"three">. | _ -> .<"?">.)
let print_it = print_endline at_compile_time    (* prints: three *)
```

`stag-build build` checks every stanza, `stag-build exec main` runs the
executable, `stag-build test` runs the expect tests of libraries and tests.

### Functors

A functor is a module parameterised by modules, as in OCaml. Its body is
checked once, its parameters abstract; each application is expanded at compile
time, like a polymorphic function's instance, so functors cost nothing at run
time.

```stag
module type ORD = sig
  type t
  val compare : t -> t -> int
end

module Max (O : ORD) = struct
  type t = O.t
  let max a b = match O.compare a b with -1 -> b | _ -> a
end

module Int_ord = struct
  type t = int
  let compare a b = Int.compare a b
end

module M = Max (Int_ord)
let m = M.max 3 9                           (* val m : Int_ord.t = 9 *)
(* Applicative: Max(Int_ord) is the same module wherever written. *)
let n : Max(Int_ord).t = M.max 1 2

(* Several parameters, a result signature, anonymous functors. *)
module Pick (A : ORD) (B : ORD) : sig val first : A.t -> B.t -> A.t end =
  struct
    let first a _ = a
  end
module Also = functor (O : ORD) -> struct let same a = O.compare a a end
```

A splice in a functor's body sees the parameters as their signatures describe
them (abstract types stay abstract), whatever the arguments, so it generates
the same for every application (it runs for each, so its printing repeats). It
can't use a parameter's values, nor a toplevel that may use one when run.

An argument written as `struct ... end` makes a fresh instance (and fresh
types) each time, as in OCaml. Applications to the same module paths share one
instance, its state and exceptions included.

A signature may declare a functor, and hides what its result does, as
OCaml's. The implementation's parameters may ask for less than the
signature's (here, no `compare`), never more:

```stag
module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Int_ord = struct
  type t = int
  let compare a b = Int.compare a b
end

module Sets : sig
  module Make (O : ORD) : sig type t val empty : t end
end = struct
  module Make (O : sig type t end) = struct
    type t = list[O.t]
    let empty = Nil
  end
end
module S = Sets.Make (Int_ord)
let e : Sets.Make(Int_ord).t = S.empty     (* S.t is abstract *)
```

### First-class modules and `unsized` types

A module matching a signature `S` can be packed into a first-class value of
type `(module S)` (with `(module M : S)` or `(module struct ... end : S)`) and
unpacked back into a local module with `let module M = (val pkg : S) in ...`.
Abstract types declared `type t : unsized` allow packing implementations of
different byte sizes behind the same package signature: values of an `unsized`
type live behind pointers (`&M.state`, `ptr[t]`, `box[t]`), and generic
functions can opt into them with `'a : unsized`.

```stag
module type Source = sig
  type t : unsized
  val mut state : t
  val step : ptr[t] @ local -> int
end

let make_counter start : (module Source) =
  (module struct
    type t = int
    let mut state = start
    let step (p : ptr[int] @ local) =
      let v = p.* in
      p.* <- Int.add v 1;
      v
  end : Source)

let make_fib _ : (module Source) =
  (module struct
    type t = int * int
    let mut state = (0, 1)
    let step (p : ptr[int * int] @ local) =
      match p.* with
      | (a, b) -> p.* <- (b, Int.add a b); a
  end : Source)

let next (s : (module Source)) =
  let module S = (val s : Source) in
  S.step (&S.state) [@nontail]

let results =
  let a = make_counter 10 in
  let b = make_fib () in
  (next a, next a, next b, next b, next b)
(* val results : int * int * int * int * int = (10, 11, 0, 1, 1) *)
```

### Modular implicits, `Free` and `Copy`

Modular implicits provide zero-cost, monomorphised ad-hoc polymorphism using
ordinary module signatures. Declare instances with `implicit module` (ground,
alias, type-parameterised `['a]`, or implicit functors `{E : S}`), require them
with `{M : S}`, override explicitly with `{M}`, or bind locally with
`let implicit module`. `[@@implicit.fallback]` marks a lower-priority default.

```stag
module type Printable = sig
  type t
  val render : t -> string
end

implicit module Int_printable : Printable with type t = int = struct
  type t = int
  let render n = Int.to_string n
end

implicit module Pair_printable {A : Printable} {B : Printable}
  : Printable with type t = A.t * B.t = struct
  type t = A.t * B.t
  let render p =
    match p with
    | (a, b) ->
      Core.String.concat "" ["("; A.render a; ", "; B.render b; ")"]
end

let render {P : Printable} (x : P.t) : string = P.render x

let rendered = render (1, 2)        (* val rendered : string = "(1, 2)" *)

(* Local override inside an expression. *)
let hex_like =
  let implicit module Custom : Printable with type t = int = struct
    type t = int
    let render n = String.append "#" (Int.to_string n)
  end in
  render (3, 4)
(* val hex_like : string = "(#3, #4)" *)
```

The prelude defines `Free` (`val free : t @ local -> unit`), `Copy`
(`include Free; val copy : t -> t`), and generic `free` and `copy`.
Deeply immutable (`Access`-crossing) values get zero-cost `Free` and `Copy`
automatically; tuples, structural records, closed polymorphic variants, and
`box[t]` get compiler-synthesised `Free` and `Copy`; `option`, `list`,
`result`, `Array`, `Core.Map`, and `Core.Lru` provide instances; and
`Core.Copy.derive` / `Core.Free.derive` generate instances for nominal types.
Raw `ptr[t]` intentionally has no default `Copy`/`Free`: choose `Shared.t`
(aliased handle), `Owned.t` (deeply owned cell), or opt in with
`{Ptr.Deep.Copy}` / `{Ptr.Shallow.Copy}`.

```stag
(* Deep copy of mutable containers and structural combinations. *)
let a = [|1; 2; 3|]
let b = copy a
let isolated =
  b.[0] <- 99;
  (a.[0], b.[0])                    (* val isolated : int * int = (1, 99) *)

(* Owned.t deep-copies; Shared.t shares the handle. *)
let pair = (Owned.make 10, Shared.make 20)
let pair2 = copy pair
let ownership =
  match pair2 with
  | (o, s) ->
    Owned.set o 11;
    Shared.set s 22;
    (Owned.get (match pair with (o0, _) -> o0),
     Shared.get (match pair with (_, s0) -> s0))
(* val ownership : int * int = (10, 22) *)

(* Deriving Copy/Free and Sexp via modular implicits. *)
type bag = {items : array[int]; tag : string}
include .~(Core.Copy.derive (type bag))
include .~(Core.Sexp.derive (type bag))

let orig = {items = [|1; 2|]; tag = "a"}
let cloned = copy orig
let bag_ok =
  cloned.items.[0] <- 7;
  (orig.items.[0], cloned.items.[0], Core.Sexp.to_string (Core.Sexp.encode orig))
(* val bag_ok : int * int * string = (1, 7, "((items(1 2))(tag a))") *)

(* Row-polymorphic functions propagate row-level Copy/Free constraints. *)
let dup_record (r : {`id : int; ..'r} with ..'r : Copy) = (r, copy r)
```

```stag-error
(* Raw pointers require an explicit ownership choice. *)
let p = Ptr.make 1
let bad = copy p
(* Error: No implicit `Copy` for ptr[int] *)
```

## Coroutines

`fun p => e` is a coroutine: a computation that can stop at each `yield v`,
handing `v` to whoever runs it, and carry on from there when resumed. Its type
`(a =[y]=> r)['k]` says it takes an `a` each resume, yields `y`s and finally
returns an `r`; `'k` is its frame, a type of its own holding what it keeps
between resumes. The coroutine is that frame, by value: no allocation, no
stack of its own. `resume (&c) x` (or just `c x`, for a mutable `c`) runs it to
its next `yield` or its end, giving a `step[y, r]`: `Yield y` or `Return r`.

```stag
let count (upto : int) = fun (_ : unit) =>
  let loop i =
    match Int.lt i upto with
    | true -> yield i; loop (Int.add i 1)
    | false -> "done"
  in
  loop 0

let drain (c : ptr[(unit =[int]=> string)['k]] @ local) =
  let go (total : int) =
    match resume c () with
    | Yield i -> go (Int.add total i)
    | Return s -> print_endline s; total
  in
  go 0 [@nontail]

let total =
  let mut c = count 4 in
  drain (&c)
(* prints: done *)
(* val total : int = 6 *)
```

A local function that yields is part of its coroutine's control flow, not a
closure: its tail calls are jumps, so `loop` above runs in constant stack
however long it goes. The value a `yield` gives back is the next resume's
argument, so a coroutine can be fed:

```stag
let summer = fun (first : int) =>
  let loop total =
    let next = yield total in
    match Int.equal next 0 with
    | true -> total
    | false -> loop (Int.add total next)
  in
  loop first

let fed =
  let mut c = summer in
  let _ = c 1 in
  let _ = c 2 in
  let _ = c 3 in
  match c 0 with
  | Yield _ -> 0
  | Return total -> total
(* val fed : int = 6 *)
```

`yield_from c x` runs another coroutine to its end, yielding what it yields,
and gives what it returns. `fun p =>> e` is an unboxed closure: a coroutine
that never returns (`(a =[b]=> never)['k]`, also written `a => b`), each call
of which resumes it, yielding its body's value. Both are values like any other:
`copy` forks a frame mid-run, and `free` frees what it holds.

A frame owns what it captures, in every state (finished included): freeing it
frees them, and copying it copies them. So a coroutine's body must not `free`,
return, yield or store a capture whose `free` does something: that would free
it twice. It hands out `copy t` instead. The checker doesn't enforce this yet
(see docs/uniqueness.md).

```stag
let pair = fun (_ : unit) => yield 1; yield 2; 3

let both = fun (_ : unit) =>
  let a = yield_from pair () in
  let b = yield_from pair () in
  Int.add a b

let firsts =
  let mut c = both in
  let first = match c () with | Yield y -> y | Return r -> r in
  let mut fork = copy c in
  let second = match c () with | Yield y -> y | Return r -> r in
  let forked = match fork () with | Yield y -> y | Return r -> r in
  (first, second, forked)
(* val firsts : int * int * int = (1, 2, 2) *)

let counter =
  let mut total = 0 in
  let mut add = fun (n : int) =>> (total <- Int.add total n; total) in
  let _ = add 3 in
  add 4
(* val counter : int = 7 *)
```

A signature's `val` giving out a coroutine whose frame it writes `_` seals the
frame: users resume it, but can't copy or free it, as they don't see what it
holds. `[_ : Copy]` (or `[_ : Free]`) says they can, and the implementation's
frame must then allow it, whatever the `val`'s type variables are, so long as
they do too. A copy is made as the module would make it, with its own instances
for what the frame holds:

```stag
module Gen : sig
  val count : int -> (unit =[int]=> unit)[_ : Copy]
end = struct
  let count (n : int) = fun (_ : unit) =>
    let loop (i : int) = match Int.lt i n with
      | true -> yield i
      | false -> ()
    in
    loop 0
end

let forked =
  let mut c = Gen.count 2 in
  let mut d = copy c in
  match c (), d () with
  | Yield a, Yield b -> Int.add a b
  | _ -> 0
(* val forked : int = 0 *)
```

Resuming a coroutine that has returned raises `Coroutine_done`, and resuming
one from inside itself `Coroutine_running`; an exception escaping one leaves it
done. Its frame is laid out like any other type, so `Stag.Layout.size_of` gives
its size: a word for what resumes it, then a union of what it holds at its start
and at each `yield`.

A combinator holding coroutines by value is an implicit module of the
prelude's `Coroutine` signature, which `resume` and `yield_from` use, so
anything implementing it runs as a coroutine does:

```stag
type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

implicit module Fuse
  ['a, 'b]
  {A : Coroutine with type t = 'a}
  {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse['a, 'b]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse['a, 'b]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    match c.*.in_second with
    | false ->
      (match A.resume (&c.*.a) x with
       | Yield y -> Yield y
       | Return _ ->
         c.*.in_second <- true;
         B.resume (&c.*.b) x)
    | true -> B.resume (&c.*.b) x
end

let one = fun (_ : unit) => yield 1; "one"
let two = fun (_ : unit) => yield 2; "two"

let fused =
  let mut f = { a = one; b = two; in_second = false } in
  let first = match f () with | Yield y -> y | Return _ -> 0 in
  let second = match f () with | Yield y -> y | Return _ -> 0 in
  match f () with
  | Yield _ -> (first, second, "")
  | Return s -> (first, second, s)
(* val fused : int * int * string = (1, 2, "two") *)
```

Coroutines of different frames can share a type by being packed behind an
`unsized` abstract type: the package knows its frame, and a pointer to it
resumes it whatever it is.

```stag
module type Dyn_co = sig
  type k : unsized
  val mut co : (unit =[int]=> int)[k]
  val frame_bytes : int
end

let size_behind (_ : ptr['a] @ local) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let dyn (n : int) : (module Dyn_co) =
  (module struct
    let mut co = fun (_ : unit) => yield n; Int.add n 1
    let frame_bytes = size_behind (&co)
  end : Dyn_co)

let run_dyn (d : (module Dyn_co)) =
  let module D = (val d) in
  let first = match resume (&D.co) () with | Yield y -> y | Return r -> r in
  let last = match resume (&D.co) () with | Yield y -> y | Return r -> r in
  Int.add (Int.add first last) D.frame_bytes
(* val run_dyn : (module Dyn_co) -> int *)

let dyn_total = run_dyn (dyn 10)
(* val dyn_total : int = 45 *)
```

## Staging

```stag
(* A quote is a value: code, of type <t>{context}, the context being the free
   variables the code needs (open, ..'a, as more may be added). *)
let one = .< 1 >.                   (* val one : <int>{..'a} *)
let plus_x = .< Int.add x 1 >.      (* val plus_x : <int>{x : int; ..'a} *)

(* A splice inside a quote inserts code into code. *)
let two = .< Int.add .~one .~one >.

(* A splice outside any quote runs at compile time, and the code it gives
   takes its place. *)
let three = .~(.< Int.add 1 2 >.)   (* val three : int = 3 *)
let loud = .~(print_endline "compiling"; .< 0 >.)   (* prints: compiling *)

(* The splice's free variables are taken from the scope at the splice... *)
let f x = .~plus_x                  (* val f : int -> int *)
let f2 = f 1                        (* val f2 : int = 2 *)
(* ...or given explicitly, by substitutions. *)
let g y = .~plus_x.{x = Int.mul y 10}
let g2 = g 2                        (* val g2 : int = 21 *)

(* The classic: power, unrolled at compile time. *)
let power n x =
  match n with
  | 0 -> .< 1 >.
  | _ -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
let cube x = .~(power 3 .< x >.)    (* val cube : int -> int *)
let c = cube 3                      (* val c : int = 27 *)

(* Code can be turned into syntax, and declarations generated from it. An
   inline expansion shows what a declaration splice generates, and `stag test`
   corrects it if it is stale. *)
include%inline .~[Stag.Toplevel.let_ "square" ["y"] (Stag.Code.erase (power 2 .< y >.))]
  let square y = Int.mul y (Int.mul y 1)
end%inline

(* Closed code can also be compiled and run at run time with Stag.Code.run
   (compiled binaries opt in with `stag compile -runtime-codegen`). *)
let run_cube = Stag.Code.run .< fun x -> .~(power 3 .< x >.) >.
let twenty_seven = run_cube 3       (* val twenty_seven : int = 27 *)
```

A name in scope inside a quote always means that variable. The quote embeds its
value if the stage axis of modes (below) allows it: `const` and `portable`
values. Anything else is an error. Names not in scope are free variables of the
quote, provided where the code is spliced, and `forget x in e` takes `x` out of
scope in `e`, so a quote in `e` can use a free `x`.

```stag
let n = 3                           (* a toplevel constant: const *)
let uses_n = .< Int.add n 1 >.      (* val uses_n : <int>{..'a} *)

(* Local constants, and plain data (ints, ...), are embedded. *)
let local_const = let k = "s" in .< k >.          (* val local_const : <string>{..'a} *)
let local_int = let k = Int.add 1 2 in .< k >.    (* val local_int : <int>{..'_a} *)

(* A computed string, a function's argument, or a closure capturing one, can't
   be embedded. `forget` makes the quote's `k` and `x` free variables instead:
   whatever `k` and `x` are where the code is spliced, not these. *)
let computed = let k = Int.to_string 3 in forget k in .< k >.
(* val computed : <'_a>{k : '_a; ..'_b} *)
let argument x = forget x in .< x >. (* val argument : 'a -> <'b>{x : 'b; ..'c} *)

(* Annotating an argument portable embeds it, but then callers must pass
   portable values. *)
let lift (x @ portable) = .< x >.   (* val lift : 'a @ portable -> <'a>{..'b} *)
let lifted = .~(lift 5)             (* val lifted : int = 5 *)

(* Code may assign a mutable free variable: its context says `mut`. *)
let incr = .< x <- Int.add x 1 >.   (* val incr : <unit>{x : mut int; ..'a} *)
let twice_incr u =
  let mut x = 0 in
  .~incr;
  .~incr;
  x
let two = twice_incr ()             (* val two : int = 2 *)
```

Without `forget`, using a variable the quote can't embed is an error:

```stag-error
let argument x = .< x >.
(* Error: The quote can't embed x, as it may not be portable. Bind it as (x @ portable) to embed it, or write [forget x in ...] to make x a free variable of the quote *)
```

A forgotten name is out of scope outside quotes too:

```stag-error
let shadowed x = let y = 1 in forget y in Int.add x y
(* Error: y is not in scope here: it was forgotten by [forget y in ...] *)
```

Compile-time code only sees what exists at compile time: no mutable globals,
and no C calls unless the library allows them.

```stag-error
let mut counter = 0
let at_compile_time = .~(match counter with 0 -> .< "zero" >. | _ -> .< "more" >.)
(* Error: counter *)
```

## Reflection and generated declarations

Types are values too, for writing derivers: `type t` is a `Stag.Type.t[t]`,
and declarations are generated as data (`Stag.Toplevel.t`, mirroring the
syntax), by declaration splices (`include .~e`, `module M = .~e`).

```stag
type color = Red | Green | Blue of int
let t = type color                  (* val t : Stag.Type.t[color] *)

(* The core library's sexp deriver, as ppx_sexp_conv. *)
include .~(Core.Sexp.derive (type color))
let s = Core.Sexp.to_string (sexp_of_color (Blue 3))   (* val s : string = "(Blue 3)" *)
let back = color_of_sexp (Core.Sexp.Atom "Red")          (* val back : result[color, Core.Sexp.Of_sexp_error.t] = Ok Doc.Red *)

(* Reflecting a declaration, at compile time. *)
let constructors ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type.decl r with
     | Some {kind = Stag.Type.Kind.Variant cs; _} -> Core.List.length cs
     | _ -> 0)
  | _ -> 0
let n_colors = .~(Stag.Expr.int (constructors (type color)))   (* val n_colors : int = 3 *)

(* A struct quote builds declarations; antiquotes splice syntax into it. *)
let make_answer v = .< struct let answer = .~(Stag.Expr.int v) end >.
module Answer = .~(make_answer 42)
let answer = Answer.answer          (* val answer : int = 42 *)
```

### Macros and signature splices

Macros are ordinary Stag functions applied to syntax items at compile time
via `%apply.Path` or `%apply.(expr)`—covering per-item declarations
(`kw%apply`), whole blocks (`include%apply`), positional block defaults
(`default %apply`), whole-tail transforms (`%%apply`), and local `let%apply`
expressions. Signatures (`sig ... end` and `.stagi` files) also support
signature splices (`include .~e` producing `list[Stag.Sig_item.t]`) and
`default %apply.Stag.Sig.const_vals` / `default %apply.(Stag.Sig.modality [...])`.

```stag
(* Per-item macro: derive Sexp conversions directly on a type declaration. *)
type%apply.Core.Sexp.derive_decl fruit = Apple | Pear
let apple_sexp = Core.Sexp.to_string (sexp_of_fruit Apple)  (* val apple_sexp : string = "Apple" *)

(* Parameterised per-item macro using %apply.(expr). *)
let with_alias suffix (tl : Stag.Toplevel.t) : list[Stag.Toplevel.t] =
  match tl with
  | Stag.Toplevel.Let (name, _, _, _, _) ->
    [tl; Stag.Toplevel.let_ (String.append name suffix) [] (Stag.Expr.var name)]
  | _ -> [tl]

let%apply.(with_alias "_copy") base_n = 7
let copied = base_n_copy            (* val copied : int = 7 *)

(* Block macro: list[Stag.Toplevel.t] -> list[Stag.Toplevel.t]. *)
let dup_block (tls : list[Stag.Toplevel.t]) : list[Stag.Toplevel.t] =
  Core.List.concat_map (with_alias "_v2") tls

include%apply.dup_block (struct
  let a = 10
  let b = 20
end)
let sum_v2 = Int.add a_v2 b_v2      (* val sum_v2 : int = 30 *)

(* Positional default %apply in signatures, plus signature splice include .~e. *)
let make_val name =
  [Stag.Sig_item.Val {`name = name; `mut_ = false; `ty = Stag.Type_expr.con "int" []}]

module S : sig
  default %apply.Stag.Sig.const_vals
  val x : int
  include .~(make_val "y")
  default %apply.(Stag.Sig.modality ["portable"; "static"])
  val label : string
end = struct
  let x = 1
  let y = 2
  let label @ portable = "ok"
end
let const_sum = .~(Stag.Expr.int (Int.add S.x S.y))   (* val const_sum : int = 3 *)
let portable_label @ portable = S.label               (* val portable_label : string = "ok" *)

(* Whole-tail %%apply over the rest of a module. *)
module Wrapped = struct
  %%apply.dup_block
  let k = 5
end
let k2 = Wrapped.k_v2               (* val k2 : int = 5 *)

(* Expression macro: let%apply transforms a local let expression. *)
let bind_opt (e : Stag.Expr.t) : Stag.Expr.t =
  match e with
  | Stag.Expr.Let *(name, _, _, _, rhs, body) ->
    Stag.Expr.Match
      (Ptr.make
         (rhs,
          [(Stag.Pattern.construct "None" [], Stag.Expr.construct "None" []);
           (Stag.Pattern.construct "Some" [Stag.Pattern.Var name], body)]))
  | _ -> e

let add_opts (o1 : option[int]) (o2 : option[int]) =
  let%apply.bind_opt x = o1 in
  let%apply.bind_opt y = o2 in
  Some (Int.add x y)

let added = add_opts (Some 2) (Some 3)       (* val added : option[int] = Some 5 *)
let missing = add_opts (Some 2) None         (* val missing : option[int] = None *)
```

## Modes

Every value has a mode, a point on four independent axes, each ordered from
most to least restrictive about the value (`a <= b`: an `a` may be used where
a `b` is expected):

- **stage** `const <= portable <= nonportable`: `const` is known at compile
  time (literals, toplevel constants, closures of them); `portable` may be
  embedded in code for a later stage; `nonportable` is anything else.
- **provenance** `static <= gc <= external`: what memory the value may reach:
  static data, the GC heap, or memory the GC doesn't manage (from C).
- **locality** `global <= regional <= local`: as OxCaml. `local` values live in
  the current function's region (a stack) and can't escape it; `regional` is
  local to an enclosing region.
- **access** `writable <= read_only`: whether a value may be mutated through.
  `read_only` is deep: anything reached through a `read_only` pointer, array,
  record, or box is `read_only` too. Deeply immutable types (reaching no `ptr`
  or `array`) cross the access axis automatically.

Modes are inferred: nothing above needed one. They only show up when something
doesn't fit, or when asked for. A ```` ```stag modes ```` block of this
document prints signatures with modes; by default only modes other than the
defaults are printed.

```stag
(* `read_only` lets a function promise not to mutate a pointer or array. *)
let sum_pair (p : ptr[int * int] @ local read_only) =
  match p.* with (a, b) -> Int.add a b
let ro_sum = sum_pair (Ptr.make (4, 5))   (* val ro_sum : int = 9 *)
```

```stag-error
let try_write (p : ptr[int] @ read_only) = p.* <- 1
(* Error: This is read_only *)
```

```stag
(* stack_ allocates locally: the closure lives in sum3's region. *)
let sum3 a b c =
  let add = stack_ (fun x -> Int.add x a) in
  Int.add (add b) (add c)
let s = sum3 1 2 3                  (* val s : int = 7 *)

(* Pointer-free data (ints, bools, records of them, ...) crosses modes: it is
   the same value anywhere, so a local int is returned freely. *)
let read_local (p : ptr[int] @ local) = p.*
(* val read_local : ptr[int] @ local -> int *)
(* Crossing waits for the type: [c] is known to be an int only once it is
   compared, yet it crosses. *)
let sign (p : ptr[int] @ local) f =
  let c = f p in
  match Int.lt c 0 with
  | true -> c
  | false -> 0
(* val sign : ptr[int] @ local -> (ptr[int] @ regional -> int) -> int *)
(* A type variable may be bounded to pointer-free types (with 'a :
   pointer_free), so its values cross: a local argument is returned global. *)
let keep : 'a @ 'm -> 'a @ global with 'a : pointer_free = fun x -> x
(* val keep : 'a -> 'a with 'a : pointer_free *)
let kept (x : int @ local) = keep x     (* val kept : int @ local -> int *)

(* exclave_ ends the region early, so a function can return a value allocated
   in its caller's region. *)
let make_local x = exclave_ stack_ (Ptr.make x)
(* val make_local : 'a -> ptr['a] @ local *)
let used = read_local (make_local 5)    (* val used : int = 5 *)

(* The components of a by-value tuple or record keep their own modes: the
   global pointer can be returned though its pair holds a local one. *)
let second x =
  let pair = (stack_ (Ptr.make x), Ptr.make x) in
  match pair with (_, g) -> g
(* val second : 'a -> ptr['a] *)
```

```stag-error
(* A local value can't escape its region. *)
let leak x = stack_ (Ptr.make x)
(* Error: This is local, because it is allocated by [stack_] *)
(* ... but must be at most regional, because the function returns it, ending
   its region (return it with [exclave_] instead) *)
```

While a weak variable's type isn't known, a constraint crossing would spare
waits on it, and `stag check -modes` (which prints modes in full) prints it
with what it waits on: after `let cell = Ptr.make (loop ())`, a function storing a local
argument into `cell` is `'_a @ 'm0 -> unit with local <= 'm0 and 'm0 <= global
unless pointer_free('_a)`. This form is only printed, never written.

```stag-error
(* An instance of a pointer-free variable at a type with pointers is an error
   where it is used. *)
let keep : 'a @ 'm -> 'a @ global with 'a : pointer_free = fun x -> x
let s = keep "s"
(* Error: This type has pointers, because its type turned out to be string *)
```

```stag-error
(* A tail call ends the caller's region first, so it can't be passed what is
   local to it... *)
let g (p : ptr[int] @ local) = p.*
let f x = let p = stack_ (Ptr.make x) in g p
(* Error: because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) *)
```

```stag
(* ...unless it is marked non-tail. *)
let g (p : ptr[int] @ local) = p.*
let f x = let p = stack_ (Ptr.make x) in g p [@nontail]
let seven = f 7                     (* val seven : int = 7 *)
```

`[@nontail]` only helps when the call's result doesn't outlive the region. To
return a value built from a local result, the call must give it in the
caller's region, with `exclave_`:

```stag-error
let lb (x : int) = exclave_ stack_ (Box.make x)
let wrap (x : int) = Box.make (lb x)
(* Error: ... but must be at most regional, because the function returns it,
   ending its region (return it with [exclave_] instead) *)
```

```stag
let lb (x : int) = exclave_ stack_ (Box.make x)
let wrap (x : int) = exclave_ Box.make (lb x)
```

### Where allocations go, and regions

An allocation under `exclave_` is made where its caller wants it: on the heap
if the result is used `global`ly, in the caller's region if `local`ly. The same
function serves both, so code can be "GC or arena" by how it is used. Without
`exclave_`, a returned allocation is made on the heap and cannot hold `local`
or `regional` pointers (use `exclave_` to allocate in the caller's region, or
`Unsafe.assume_global` as an escape hatch).

```stag modes
let mk (x : int) = exclave_ Box.make x
(* val mk : int @ _ -> box[int] @ 'm0 with gc <= 'm0 *)
let unbox (b : box[int]) = match b with *n -> n
let kept : box[int] = mk 1          (* on the heap *)
let temp (u : unit) = let b @ local = mk 2 in unbox b [@nontail]
(* in temp's region *)
```

`region_ e` evaluates `e` in a region of its own, freed when it ends, like a
function body: nothing local to it can be its value.

```stag
let mk (x : int) = exclave_ Box.make x
let unbox (b : box[int]) = match b with *n -> n
let total = region_ (let a @ local = mk 1 in let b @ local = mk 2 in Int.add (unbox a) (unbox b))
(* val total : int = 3 *)
```

```stag-error
let mk (x : int) = exclave_ Box.make x
let leaks (u : unit) = region_ (let b @ local = mk 1 in b)
(* Error: but must be at most regional, because the [region_] returns it, ending its region (return it with [exclave_] instead) *)
```


### Annotations

`(e @ m)` checks that `e` is at most `m`. On a binding, `let x @ m = e` and a
parameter `(x @ m)` are *exact*: `x` has mode `m` from then on. Modes on
arrows: `t @ m -> u @ n`. Mode variables `'m` are shared across one
toplevel's annotations, and `with` adds constraints between them.

```stag
(* A portable parameter can be embedded in code; callers must pass one. *)
let embed (x @ portable) = .< x >.

(* `@ local`: the parameter is borrowed, so callers may pass local values. *)
let first (p : (int * int) @ local) = match p with (a, _) -> a

(* Prims only read their arguments, so take local (and external) ones. *)
let len (s : string @ local) = String.length s

(* Any expression can be annotated, which only checks it. *)
let sum = (Int.add 1 2 : int @ portable)    (* val sum : int = 3 *)

(* A mode variable makes the result exactly as the argument (printed without
   modes, this is just string -> string). *)
let same (x : string @ 'm) : string @ 'm = x

(* A locality with a mode variable fixes the locality, the variable giving
   the stage and provenance: a cache's comparison is ['k @ local 'p -> ...]. *)
let first_len (f : string @ local 'm -> int) (s : string @ 'm) = f s

(* `with` bounds variables (written results are at least portable). *)
let capped : 'a @ 'm -> 'a @ 'n with 'n <= portable = fun x -> x
let ok = capped 1                   (* val ok : int = 1 *)
```

An arrow written without modes has the default ones, `global nonportable gc`,
as OCaml code would expect: annotating `(f : string -> string)` makes `f` take
and return global values. Write mode variables to keep it polymorphic.

```stag-error
let apply (f : string -> int) x = f x
let use (x @ local) = apply (fun y -> 0) x
(* Error: because its type is written without a mode *)
```

```stag
let apply (f : string @ 'm -> int) x = f x
let use (x @ local) = apply (fun y -> 0) x
```

```stag-error
let capped : 'a @ 'm -> 'a @ 'n with 'n <= portable = fun x -> x
let bad = capped (Int.to_string 3)
(* Error: This is nonportable *)
```

```stag-error
(* `(x @ m)` only checks; `let x @ m = e` makes `x` exactly `m`. *)
let s = "s"
let checked = (s @ external)       (* still static: fits a gc cell *)
let exact @ external = s           (* now external: doesn't *)
let cell = Ptr.make "c"
let ok = cell.* <- checked
let bad = cell.* <- exact
(* Error: This is external, because it is annotated external *)
```

```stag-error
(* Toplevels are global, and so must be what is stored through a pointer. *)
let store (p : ptr[ptr[int]]) x = p.* <- stack_ (Ptr.make x)
(* Error: must be at most global *)
```

### Modalities

`t @@ m` on a record field, constructor argument or pointee bounds what it may
hold. On a value it is a *meet*: reading a field `@@ global` from a local
record gives a global value. Through a pointer it is *exact*: every alias of
the cell agrees on `m`, so a store takes at most `m` and a read gives `m`.

```stag
type boxed = { inner : ptr[int] @@ global; other : ptr[int] }
let get_inner (b : boxed @ local) = b.inner   (* a global value: returnable *)
(* val get_inner : boxed @ local -> ptr[int] *)

(* ptr[t] is ptr[t @@ gc]; external data (from C) needs a pointee that says so. *)
let cell : ptr[string @@ external] = Ptr.make "s"
let put (s @ external) = cell.* <- s
```

```stag-error
let cell = Ptr.make "s"
let put (s @ external) = cell.* <- s
(* Error: must be at most gc *)
```

Types can take mode parameters (`'p : mode`), applied as `cell[t, m]`; `ptr`
itself is `ptr['a, 'p : mode]`, with `ptr[t @@ m]` sugar for `ptr[t, m]`.

```stag
type cell['a, 'p : mode] = { value : 'a @@ 'p }
let gc_cell : cell[string, gc] = { value = "x" }
let read_cell (c : cell['a, 'p]) = c.value

(* A declared arrow may take and give values of a mode parameter. The closure
   of [cmp a] holds [a], so is of ['p] too. *)
type sorter['k, 'p : mode] = { cmp : 'k @ 'p -> ('k @ 'p -> int) @ 'p }
let by_length : sorter[string, external] =
  { cmp = fun a b -> Int.sub (String.length a) (String.length b) }
```

### Variance

Where a value is used at a type (an argument, an annotation, a binding's or a
field's type), only the types' shapes must match: their modes need only fit,
each as its position says. A function taking more, or returning less, may be
used as one that doesn't: arguments are *contravariant*, results, immutable
fields and a `box`'s contents *covariant*. A pointer's contents are
*invariant*, as every alias of the cell must agree. A type's mode parameter
gets the variance of where it is used. Where nothing is used as the other, as
a match's arms, types are equal.

```stag
let apply (f : string -> int) = f "a"
let local_ok = apply (fun (s @ local) -> String.length s)  (* val local_ok : int = 1 *)
let fs : list[string -> int] = [fun (s @ local) -> String.length s]

type tagged['p : mode] = { payload : string @@ 'p }
let widen (t : tagged[gc]) : tagged[external] = t
```

```stag-error
let apply (f : string @ local -> int) = f "a"
let bad = apply (fun (s : string) -> let g @ global = s in String.length g)
(* Error: must be at most global *)
```

```stag-error
let p : ptr[string] = Ptr.make "a"
let widen (q : ptr[string @@ external]) = q
let bad = widen p
(* Error: This expression has type ptr[string] but an expression was expected of type ptr[string @@ external] *)
```

### Reading printed signatures

With modes printed, each arrow side gets a variable, `'m0`, `'m1`, ... and a
`with` clause lists the constraints between them. A variable written
once and constrained by nothing prints as `_`, which reads back as any mode. Read `a <= b` as "a flows
into b". A plain `'m0 <= 'm1` holds on every axis; `stage(..)`, `provenance(..)`,
`locality(..)`, `access(..)` pick one axis; `meet(x, c)` caps by a modality `c`; `release(x)`
is a regional value seen once its region ends (it becomes `local`);
`static_if_const(..)` / `const_if_static(..)` are the links between stage and
provenance (a `const` value is `static`; a value allocated at run time is
`gc` unless `const`).

```stag modes
let id x = x
(* val id : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) *)

type r = { x : string @@ gc; y : string }
let get_x (r : r) = r.x
(* val get_x : r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1) *)

let embed (x @ portable) = .< x >.
(* val embed : 'a @ 'm0 -> <'a @ 'm1>{..'b} @ 'm2 with portable <= 'm0 and access('m0) <= access('m1) and 'm0 <= global portable gc and gc <= 'm2 *)
(* What is lifted into code is copied as static data, so must be in the GC heap: [gc]. *)

let mk (x : ptr[int] @ local) = exclave_ stack_ (Ptr.make 1)
(* val mk : ptr[int] @ 'm0 -> ptr[int @@ _] @ 'm1 with local <= 'm0 and local nonportable gc <= 'm1 *)

let same (x : string @ 'm) : string @ 'm = x
(* val same : string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0) *)
(* [release(..) <= ..] on one variable: 'm isn't regional, as a regional argument is local to the caller once returned. *)

let static_if : 'a @ 'm -> 'a @ 'n with provenance('n) <= static_if_const(stage('m)) = fun x -> x
(* val static_if : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and provenance('m1) <= static_if_const(stage('m0)) *)
```

Mode bounds can also be written inline on a mode variable (`'m[<= global]`,
`_[>= portable]`, `'out[>= gc, >= stage('f, 'xs)]`), and axis projections in
`with` clauses accept multiple arguments as projected joins
(`stage('f, 'xs) <= stage('out)` means `stage('f) <= stage('out) and
stage('xs) <= stage('out)`):

```stag
module Modes_sig : sig
  default %apply.Stag.Sig.const_vals
  val map_global :
    ('a @ ('m <= regional >= portable) -> 'b @ ('n <= global)) @ 'f ->
    list['a] @ 'm ->
    list['b] @ 'n[>= gc, >= stage('f, 'm)]
  val first_or :
    option['a] @ 'm -> 'a @ 'n -> 'a @ 'out[>= 'm, >= 'n]
    with release(locality('m, 'n)) <= locality('out)
  val init_chars : int @ _ -> (int @ _[>= portable] -> char @ _) @ _ -> string
end = struct
  let map_global f xs = Core.List.map f xs
  let first_or o d = Core.Option.value o d
  let init_chars n f = Core.String.init n f
end

let mapped = Modes_sig.map_global (fun n -> Int.add n 1) [1; 2; 3]
let mapped_s = Core.Sexp.to_string (Core.Sexp.sexp_of_list Core.Sexp.sexp_of_int mapped)  (* val mapped_s : string = "(2 3 4)" *)
let picked = Modes_sig.first_or None 9                                                    (* val picked : int = 9 *)
let chars = Modes_sig.init_chars 3 (fun _ -> 'a')                                          (* val chars : string = "aaa" *)
```

### Example: a map and a cache

`Core.Map` (a persistent AVL tree) and `Core.Lru` (a cache of nodes linked by
pointers, indexed by a map) are written once for every mode. Their last
parameter is the provenance of the keys and values held: a map of GC
strings is also one of possibly external strings (it is covariant), but a
cache, being mutable, is invariant. What they build goes where the caller
wants it, as their builders return it with `exclave_`, and `int` values
cross every axis. A comparison takes keys of the map's or cache's
provenance: `Core.String.compare` takes any, while one only for GC keys
suits only a GC map or cache. A pair's components keep their own modes, so
`concat` can match `(l, r)` without either map's mode constraining the
other's.
A value used at compile time and lifted into code must be `portable`, and
at most `gc` (static data can't refer outside the GC heap); the code then
holds it as a constant (`const static`).

```stag
let m = Core.Map.of_list Core.Int.compare [(1, "a"); (2, "b")]
let wide : Core.Map.t[int, string, external] = m
let size (u : unit) =
  let local_m @ local = Core.Map.add Core.Int.compare m 3 "c" in
  Core.Map.cardinal local_m [@nontail]
let three = size ()                   (* val three : int = 3 *)

let keywords = .~(
  let table @ portable =
    Core.Map.of_list Core.String.compare [("let", 1); ("in", 2)] in
  .< table >.)
let is_let = Core.Map.mem Core.String.compare keywords "let"  (* val is_let : bool = true *)
let static_keywords @ const static = keywords

let cache : Core.Lru.t[int, string, gc] = Core.Lru.create 2 Core.Int.compare
let used =
  Core.Lru.add cache 1 "a";
  Core.Lru.add cache 2 "b";
  Core.Lru.add cache 3 "c";
  Core.Lru.find cache 1               (* val used : option[string] = None *)
```

```stag-error
let cache : Core.Lru.t[int, string, gc] = Core.Lru.create 2 Core.Int.compare
let as_external : Core.Lru.t[int, string, external] = cache
(* Error: but an expression was expected of type Core.Lru.t[int, string, external] *)
```

## Input and output

Besides `print_*`, prims write to stderr, read stdin, read and write whole
files, and give the program's arguments: `stag run main.stag -- a b` makes
`argv ()` return `["a"; "b"]`. Failed system calls (including writes to stdout)
raise `Sys_error`, and `exit` ends the program with an exit code in 0..255;
others are errors. Output is flushed before reading stdin, writing to stderr,
calling C, and on exit (by `exit`, returning, or an uncaught exception), so it
keeps its order. `prerr_*` writes straight to stderr, so an expect test doesn't
see it.

```stag
let args = argv ()                  (* val args : list[string] = Nil *)
let missing =
  match read_file "/nonexistent/stag.txt" with
  | contents -> contents
  | exception Sys_error message -> message
(* val missing : string = "/nonexistent/stag.txt: No such file or directory" *)

(* Echoes stdin to stdout, line by line, then exits with [code]. *)
let echo_then_exit code =
  let loop _ =
    match read_line () with
    | Some line -> print_endline line; loop ()
    | None -> flush (); exit code
  in
  loop ()
(* val echo_then_exit : int -> 'a *)
let copy src dst = write_file dst (read_file src)
let warn message = prerr_endline (String.append "warning: " message)
```

At compile time, programs may print, but not read or write files, read
stdin, see their arguments or exit, so checking a program never changes
anything, and depends only on its sources.

```stag-error
let x = .~(write_file "out.txt" ""; .< 1 >.)
(* Error: write_file can't be called at compile time *)
```

## C functions

`external` binds a C function, called through libffi. Its type says the C
types: `int`, `bool` and `char` as themselves (an `int` is an `int64_t`), C's
integer types as `C.int`, `C.uint8`, `C.size_t` etc., and `unit` results as
`void`. Stag sees each C integer type as an `int`: arguments are range checked,
and so are results, as an `int` is signed 64-bit. A `string` argument is passed as a
`const char *` to a NUL-terminated copy, valid only during the call.

```stag
external labs : int -> int = "labs"
let a = labs (Int.sub 0 42)         (* val a : int = 42 *)
external strlen : string -> C.size_t = "strlen"
let n = strlen "hello"              (* val n : int = 5 *)
external toupper : C.int -> C.int = "toupper"
let upper = Core.Char.of_code_exn (toupper (Core.Char.code 'a'))   (* val upper : char = 'A' *)
```

Other pointers can't cross yet, so neither can a `string` result.

```stag-error
external getenv : string -> string = "getenv"
(* Error: string would be returned by C as a pointer *)
```

Buffered output is flushed before every C call, so a C function writing to the
same file descriptors, or calling `exit`, sees it in order. C's stdio has its
own buffers, though: C's `stdout` is flushed only by C, and C reading stdin
doesn't see what stag has buffered of it, nor stag what C has.

At compile time, C calls are only allowed in libraries whose stanza says
`(compile_time_c_calls)` (see the project above).
