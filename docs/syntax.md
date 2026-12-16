# Syntax

The concrete syntax of stag. The parser is a hand written recursive descent
parser (no parser generators), producing `Syntax` with a `Loc.t` on every
node, for good errors.

## Lexical

- Comments `(* ... *)`, nesting, as OCaml.
- Literals: integers (OCaml's native `int`; a literal out of its range is a
  lexing error; digits may be separated by `_`, as in `1_000`, but not lead
  with one; a `-` directly before a digit makes it negative, as in `-1`, in
  expressions and patterns), `true`, `false`, chars `'c'`, strings `"s"`,
  quoted strings `{|raw|}` and `{id|raw|id}` (no escapes; `id` is lowercase
  letters and `_`), `()`. `-` is otherwise not a token: there is no binary
  minus, so `f -1` and `x-1` are `f (-1)` and `x (-1)` (write `Int.sub`).
  Printed values parenthesize negative arguments, `Some (-1)`, as OCaml does,
  so they will still parse once infix operators follow OCaml.
  Nominal records print with their unqualified field names, `{x = 1; y = None}`,
  which parse back where the record's type is known (see Type-directed fields).
- Escapes, in chars and strings: `\n \t \r \b`, `\ ` (space), `\\ \" \'`,
  `\ddd` (3 decimal digits, at most 255) and `\xhh` (2 hex digits). In
  strings, a `\` at the end of a line skips the newline and the spaces and
  tabs that start the next line.
- `lowercase_ident`: values, types, fields, type params. `Capitalized_ident`:
  constructors and modules. `` `Tag ``: polymorphic variant tags and
  polymorphic record fields (both are structural labels). `'a`: type
  variables.
- Paths: `M.N.x`, `M.t`, `M.C`. A path is a sequence of capitalized names
  followed by the final name; `r.x` with lowercase `r` is a field access.
- Root paths: `.M.N.x`, `.int`, `.Some`: a path from the root scope (see
  Root paths). A `.` directly followed by a letter or `_` is the root token,
  unless the character directly before it (nothing between, not even a
  comment) can end an atom: a letter, digit, `_`, `'`, `)`, `]`, `}`, `"` or
  `.`; then it is a `.` (a path's or a field access's). So `f .M.x`,
  `(.int)`, `.~.Gen.c`, `{.M.x = 1}`, `list[.option[int]]` and
  `(* c *).x` start root paths, and `r.x`, `M.x`, `(e).x`, `"s".x` do not.
  The longest tokens `.<` `.~` `..` `.{` are unaffected (`..x` is `..` then
  `x`).
- Keywords: `let rec nonrec in match with fun exception external type of module
  struct end forget`, `true false`, and `stack_ exclave_ region_` (see
  [Modes](#modes)), so these are not identifiers anywhere, even qualified
  (`M.stack_`). Mode names (`local`, `const`, ...) are not keywords, but
  `external`: it is the `external` mode after `@`, unless it starts a
  declaration (`external name :`).
  `rec` is reserved, as lets are recursive unless written `let nonrec`. So a
  value may not use itself while it is computed, checked as toplevels are:
  `let n = Int.add n 1` is an error, even where it shadows another `n`
  (`let nonrec n = Int.add n 1` uses the outer one). A function it only builds
  may refer to it (`let f = fun x -> f x`), one it calls may not. Code spliced
  in it may too (`let f = .~body`, with `body` a quote of a function using
  `f`): what the code does with it is checked where the code is spliced. An
  explicit substitution (`.{f}`) counts as a use.
- `@` introduces a mode (see [Modes](#modes)); `@@` introduces a
  modality, of a record field, a constructor argument or `ptr`'s argument.
  `[@`, `[@@` and `[@@@` start attributes (see [Attributes](#attributes)).
- Staging tokens: `.<` `>.` `.~`, and `.{` (a splice's substitutions).
- Expect test tokens: `let%expect_test`, `[%expect`. Benchmarks: `let%bench`.
  Inline expansions: `include%inline`, `module%inline`, `end%inline`.

## Types

As printed by `Type.to_string_hum`, so printed types parse back:

```
int    list['a]    M.t    with_x[{..'a}]        (* args postfix in brackets *)
'a -> 'b * 'c                                    (* -> right assoc, * n-ary *)
{`x : int; `y : bool; ..'r}   {..'r}   {}       (* polymorphic record *)
[`A of int | `B; ..'r]   [..'r]   []             (* polymorphic variant *)
<'a>{x : int; ..'r}                              (* code type and context *)
<'a @ 'm>{}   <(int -> int) @ local>{}          (* the mode of the code's value *)
<unit>{x : mut int; ..'r}                        (* code assigning x *)
<int>{x : immut int; ..'r}                       (* code not assigning x *)
(int =[string]=> bool)['k]                       (* coroutine: arg, yield, return; frame 'k *)
(int =[string]=> bool)[_]                        (* its frame left to inference *)
(int =[string]=> bool)[_ : Copy]                 (* in a signature: sealed, and copyable *)
int => string                                    (* (int =[string]=> never)[_]: an unboxed closure *)
ptr[_]    list[_ * int]    _                     (* in an annotation only: a type to infer *)
```

`_` as a type, in an annotation only, is a type left to inference, each `_` its
own, of any layout (so `ptr[_]` may point at an unsized frame); a declaration or
a signature's `val` names its types instead. As a type argument whose parameter
is a mode, `_` is the anonymous mode (`ptr[int, _]`).

A coroutine type `(a =[y]=> r)[k]` is its frame `k` by value: `k` is a frame
variable, `_`, or (printed only) a literal frame `<coroutine at FILE:L:C>` or a
sealed one. A frame variable declared `'k : unsized` admits frames behind
pointers only (as `'a : unsized` does types). A coroutine's modes are written
on its sides as an arrow's are (`(a @ local =[y]=> r @ local)['k]`).

In a signature, a `_` frame a `val` gives out is sealed: users see one frame,
not what it holds, so they can only resume it. `[_ : Copy]` (or `[_ : Free]`)
also lets them copy and free it (or only free it): the implementation's frame
must then have `Copy` (`Free`) whenever what it is over (the `val`'s type
variables) does. It is copied (freed) with the implementation's instances
for what it holds, given the user's for what it is over, never with instances
seen where it is used. An inferred interface writes each frame given out with
the most it allows, and a frame a `val` takes as `_`. Only a frame the `val`
gives out may say so.

A type argument in brackets is a type, or a row `{...}` (record-style row,
used for row parameters). A `{...}` argument always parses as a row; given to
a type parameter (rather than a row parameter) it is the record type of that
row (so `list[{}]` is a list of empty records). Rows are of polymorphic
records, so their labels are written with backticks (`` with_x[{`y : int}] ``),
everywhere except in the context of a code type, whose entries are variables,
written without (`<int>{x : int}`). A context entry carries a read mode and (when
not `immut`) a write mode: `{x : ptr[int] @ read_only}`, `{x : mut ptr[int] @ global}`,
`{x : mut ptr[int] @ local <- global}` (read at `local`, write at `global`), or
`{x : mut ptr[int] <- local}` (default read mode, write at `local`). Written with a
single `@ m`, both read and write modes are `m`; written without `@ m` or `<- m`,
the omitted mode is the default `global nonportable gc writable`, consistent with
bare `<t>{ctx}`. A context entry of type `mut t` is a
variable the code assigns, one of type `immut t` a variable it doesn't, and
one of type `t` either (`immut` is a keyword only there, before a type);
`mut` and `immut` are only allowed there. A code type's `@ m` is the mode of
the code's value (see modes.md, Code modes); written without, it is a
declaration's default, as on an arrow. Type arguments are written once, after the
name (`list[int]`, not `int list` or `list[a][b]`). A constructor's argument of
function type is parenthesized: `C of (int -> int)`. `C of int * int` has two
arguments, `C of (int * int)` one, a tuple. Weak variables (`'_a`) are
printed but never written.

Everything else a printed type says can be written, so a printed signature
reads back as exactly itself: presence variables (`` `x?'p : t `` in a row,
`x?'p : t` in a context: the entry may be there or not), assignment variables
(`x : mut?'a t`: the code may assign `x` or not), absent labels (`-x`), `as`
cycles, and, after a signature `val`'s type (not an annotation's), a `where`
clause of the constraints between its row and presence variables:

```ocaml
val power : int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
val with_y : <'a>{y?'p : immut int; ..'c} -> <'a>{..'d}
    where ..'c <= {..'d} except [y]
val tw : <'a>{x?'b : immut int; ..'c} -> <'a>{x?'d : mut?'e 'f; ..'g}
    where 'b <= 'd, 'b => int = 'f, ..'c <= {x?'d : mut?'e 'f; ..'g} except [x]
val use : <'a>{x?'c : mut?'d ptr[int] @ 'm4 <- 'm5; ..'e} -> <'a>{..'f}
    where 'd => assign(x : ptr[int] @ 'm5 <= 'm10 under [closure 'm9]),
      ..'e <= {..'f} except [x] under [closure 'm9]
```

The constraints, separated by commas:

- `..'r <= {row} [except [x; y]] [under [locks]]`: a row bound. Every entry
  of `'r`'s row (but those `except` lists, which code splicing it binds) is in
  `row`, at a type and modes the entry's are usable as, seen through `locks`
  (innermost first: `closure 'm`, the closure of mode `'m` the code is spliced
  in, `region` or `exclave`; a bare `closure`, as printed without modes, is
  the closure of an arrow written without a mode).
- `'p <= 'q`: if presence `'p` is present, so is `'q`.
- `'p => t1 = t2`: if `'p` is present, `t1` and `t2` are the same type.
- `'a => assign(x : t @ 'm <= 'n [under [locks]])`: if the assignment
  variable `'a` is `mut` (the code assigns `x`), a value of `x`'s write mode
  `'m` can be assigned to the variable of mode `'n` it is provided by, seen
  through `locks`.

The modes they name are constrained in the `with` clause after it (see
[Modes](#modes)). A `where` clause on a `.stagi`'s `val` is checked: the
signature's bounds must entail the implementation's (see modes.md, Sealing
bounds), so a signature leaving one out, which would let callers use the value
more freely than it allows, is an error, while one that is stronger or implies
it through others is accepted. `(t as 'a)` where `t` has no `'a` is an
error.

## Expressions

```ocaml
let f x (y : int) : t = e in body   (* lets are recursive: no `rec` *)
let nonrec x = e in body            (* x is not bound in e: the outer x is *)
let mut x = e in body   let mut x : t = e in body  (* mutable variable, see below *)
x <- e   M.x <- e                   (* assignment, of type unit *)
e1; e2                              (* Stag.Expr.Seq: runs as let _ = e1 in e2 *)
fun x (y : int) _ -> e              (* anonymous function, of let's params *)
match e with | p -> e | ...         (* leading | optional; arms are e1; e2 level *)
f x y                               (* application, left assoc *)
(x : t)   (e : t)   (e @ m)         (* annotations: Expr.Var's, else Expr.Annotated *)
(a, b, c)   ()   (e)
[a; b; c]   []                      (* the prelude's list, see List literals *)
[| a; b; c |]   [| |]               (* mutable, resizable array['a], see Arrays *)
a.[i]   a.[i] <- v                  (* array indexing and indexed assignment *)
C   C e   C (a, b)   C ((a, b))     (* C (a, b): 2 args, or 1 tuple if C has 1 *)
{x = 1; M.y = 2}   r.x   r.M.x      (* nominal records *)
{r with x = 1; M.y = 2}             (* nominal update, may change type params *)
{`x = 1; `y = true}   r.`x          (* polymorphic records *)
{`x = v; `y = w | r}                (* extend *)
r \ `x                              (* restrict *)
{r with `x = v}                     (* update *)
`A   `A e                           (* polymorphic variant *)
.< e >.                             (* quote *)
.~e   .~(f x)                       (* splice: all in scope (subs = None) *)
.~e.{}                              (* explicit, nothing provided (Some []) *)
.~e.{x = e1; y}                     (* explicit; `y` alone is a variable: (y, None) *)
type t   type list[int]   type (a * b)  (* a type as a value, see Reflection *)
forget x, y in e                    (* e without x and y in scope, see Forget *)
fun p => e                          (* coroutine, see Coroutines *)
fun p =>> e                         (* unboxed closure: a coroutine yielding e each resume *)
yield e   yield_from c x            (* in a coroutine *)
```

Splice binds tighter than application (`.~f x` is `(.~f) x`), and looser than
field access (`.~r.x` is `.~(r.x)`). The substitutions `.{...}` follow the
spliced expression (`.~r.x.{y}` is `.~(r.x)` providing `y`), and are only
written after a splice; `.~f {x = 1}` applies `.~f` to a record. A splice
outside any quote is a toplevel (compile-time) splice, of code or of
syntax (see Syntax splices).

Precedence, loosest first:

| Construct                                  | Associativity      |
| ------------------------------------------ | ------------------ |
| `let ... in`, `match`, `fun`, `forget` (extend right) |                    |
| `e1; e2`                                   | right              |
| `x <- e`, `p.* <- e`, `a.[i] <- e`       | right              |
| `e1, e2`                                   | n-ary              |
| `C e`, `` `A e ``, `type t`               | right (`C D x`)    |
| application `f x`                          | left               |
| splice `.~e`, `.~e.{...}`                  | prefix             |
| `e.x`, `e.M.x`, `e.(.M.x)`, `` e.`x ``, `` e \ `x ``, `e.*`, `e.[i]`, `e.@o` | left, postfix |

`let`, `match` and `fun` may also start a tuple component (`a, let x = 1 in x, y` is
`(a, let x = 1 in (x, y))`), but not an argument (`f (fun x -> x)`). Restriction is postfix like field access, so
`` f r \ `x `` is `` f (r \ `x) ``. Record field values, extended records (after `|`)
and substitutions are at the tuple level (`{x = 1, 2}`), and a `let`, `match`
or `fun` there ends at the next `;` rather than sequencing (`{x = let a = 1 in a; y = 2}`
has two fields; parenthesize to sequence); the record of an update
`{e with ...}` is at the splice level. Trailing `;` is allowed in `{...}`.
As in OCaml (and likewise in patterns), parentheses around a constructor's
argument hold its arguments, unless they directly hold a tuple's own
parentheses: `C (a, b)` is parsed as two arguments and `C ((a, b))` as one, a
tuple. Several arguments given to a constructor declared with one (`Some (a,
b)`, `C of (int * int)`, `C of 'a`) are that argument as a tuple, decided by
the typechecker from the declaration (and so also for generated code: `C` of
`[a; b]` in `Stag.Expr.Construct`). A constructor declared with several
(`C of int * int`) takes exactly that many: `C ((a, b))` is an arity error. A
polymorphic variant has at most one argument, so `` `A (a, b) `` is always
`` `A `` of a tuple. A parenthesized expression's location includes its
parentheses.

### Coroutines

`fun p => e` is a coroutine taking `p` on its first resume. In its body, `yield
e` suspends it, giving `Yield e` to the resumer, and is the next resume's
argument; `yield_from c x` runs the coroutine `c` (a place, or a `ptr` to one)
to its end, resuming it first with `x` and then with what this one is resumed
with, yielding what it yields, and is its return value. A local function whose
body yields is part of its coroutine (its calls in tail position are jumps), so
it can't escape it. `fun p =>> e` is a coroutine that, each resume, binds `p` and
yields `e`: of type `a => b`, it never returns.

`resume (&c) x` (the prelude's, over the `Coroutine` implicit module of `c`'s
type) runs `c` to its next suspension, giving a `step[y, r]` (`Yield y` or
`Return r`); `c x` does the same for a mutable `c` (or a `ptr` to one) whose
type has no other application. Resuming a returned coroutine raises
`Coroutine_done`, one already running `Coroutine_running`, and an exception
escaping a coroutine leaves it returned.

`yield e` takes a tuple item, as `stack_ e` does (`yield a; b` is
`(yield a); b`), and `yield_from c x` takes exactly two arguments, each an
application's argument (`yield_from (f y) ()`).

### Forget

`forget x, y in e` takes `x` and `y` out of scope in `e`: locals and
toplevels of those names, so they don't resolve to an outer binding either.
Only plain names are forgotten; qualified paths (`M.x`, `.x`) are
unaffected. Outside a quote, using a forgotten name is an error. Inside a
quote (whether `forget` is outside the quote or inside it), a forgotten name
is a free variable of the quote, to be provided where the code is spliced
(implicitly or by `.{x = ...}`). A binding inside `e` (`let x = ... in`, a
parameter, a pattern) binds `x` again as usual. Naming a variable twice is an
error. `forget` works at the level it is written, and in the quotes nested in
`e`: a splice in `e` back to an earlier level, where `x` is a variable, still
sees it, so `.< forget x in .~(f x) >.` passes the outer `x` to `f` while the
quote's own `x` is free.

A name in scope inside a quote always means that variable. A local of an
earlier level is embedded in the code if the quote may use its value (it is
`portable`, or its type crosses stage, see [modes.md](modes.md)); otherwise
using it is an error, which suggests `forget` (and `(x @ portable)` where
that could hold). A local of the quote's level bound in another quote has no
value to embed: it is a free variable of the quote, provided by a substitution
where the code is spliced (an implicit one, if spliced in its scope). A toplevel the quote can't embed is referred to by symbol:
the code names that toplevel wherever it is spliced, so no local there can
capture it, no substitution can replace it, and `forget` at the splice doesn't
hide it. So the quote's free variables are exactly the names not in scope
and the locals of other quotes:

```ocaml
let argument x = .< x >.             (* error: x may not be portable *)
let argument x = forget x in .< x >. (* a free x: 'a -> <'b>{x : 'b; ..'c} *)
let embedded (x @ portable) = .< x >. (* x's value: 'a -> <'a>{..'b} *)
```

An implicit splice `.~c` provides each free variable of `c` as the same name
written at the splice would be: a local there (of any level, embedded as
above), else a toplevel in scope; a name forgotten there stays free. What
the splice binds is decided by the definition it is in alone (the `let`'s
definition, or the toplevel's), whatever order that is inferred in: entries
of a context only known once the definition is inferred are resolved then.
A context the definition is polymorphic in passes through untouched, as its
type says, to be resolved where the result is spliced. An entry that only
reaches the splice later, from outside the definition (code given to a
function its definition doesn't generalize, an annotation after the
definition, a recursive sibling), is an error if the name written at the
splice would be bound there (by a local, or by a toplevel of the module,
wherever in it that is defined, even by an include after the splice),
rather than bound or passed through depending on what was known when:
annotate the code's context so that it names it
before the splice, or write `forget n in .~c` to keep it free:

```ocaml
let code = forget n in .< Int.add n 1 >.
let wrap c = let n = 5 in .< .~c >.   (* polymorphic: n passes through *)
let r = let n = 42 in .~(wrap code)   (* 43 *)
let known (n @ portable) = .< .~code >.
let a = .~(known 100)                  (* 101 *)
let late = (fun c -> let g (n @ portable) = .< .~c >. in g 5) code
                                       (* error: n reaches g's splice late *)
let early =
  (fun (c : <int>{n : int}) -> let g (n @ portable) = .< .~c >. in g 5) code
                                       (* 6 *)
```

Breaking changes: a local of an earlier level sharing a name with a free
variable of the spliced code is now embedded where the code's context is
known at the splice (as the name written there would be), where it
used to be an error or left free. A recursive sibling's use no longer
decides what a splice binds, so code reaching a splice only through a
sibling, of a name a toplevel binds there, is now rejected, where it used
to be bound for every caller:

```ocaml
let n = 5
let f c = match g with _ -> .< .~c >.
let g u = match u with _ -> f (forget n in .< Int.add n 1 >.)
let code = forget n in .< Int.mul n 2 >.
let a = let n = 100 in .~(f code)  (* error: n reaches f's splice late;
                                      used to be 200 *)
```

A toplevel splice's code runs before the code it generates is checked where
it is spliced, so a value it embeds is made at the types it has when the
splice has run: a weak variable (type, row or presence) not known then is
taken as `unit`, an empty row or absent while it runs, and the generated code
could use the value at another type, which it doesn't have. So a value the
generated code embeds may not have a weak variable in its type when the splice
has run (it is an error, asking to annotate it), whatever the type: functions,
data (a weak `option['_a]` from `mk ()`), code (whose own embedded values were
made when it was) and `Stag.Type.t['_a]` alike. A generalized value
(`let f x = x in .< f >.`, `let n = None in .< n >.`) is made anew at each
type the code uses it at, so may have generalized variables. Modes, and
whether code assigns an entry of its context (`x : int` in
`<int>{x : int}`, which may be either), don't change a value's
representation, so they may be unknown:

```ocaml
let mk _ = fun x -> x
let f : int -> int = .~(let f = mk () in .< f >.)  (* error: f : '_a -> '_a *)
let f : int -> int = .~(let f : int -> int = mk () in .< f >.)  (* ok *)
let g : int -> int = .~(let f x = x in .< f >.)  (* ok: generalized *)
```

The check runs as soon as the splice finishes, on every value the generated
code embeds — at its instantiated capture-site type (before defaulting weak
variables), transitively including values captured inside embedded
generalized functions and values. Everything that constrains the splice's
types before it runs has already been checked, and checking before the
generated code is re-checked ensures no later use can mask a weak variable
the value was already made with. Monomorphic embedded values keep their
instantiated capture-site type when re-checked, so they are never
re-instantiated at an unrelated type.

### List literals

`[a; b; c]` is sugar for `Cons (a, Cons (b, Cons (c, Nil)))` and `[]` for
`Nil`, in expressions and patterns, always naming the prelude's `Cons` and
`Nil` (as refs, like `Stag.Code.erase`'s, see Hygienic code): what
`Cons`, `Nil` or `list` name where the literal is written doesn't change it,
so `[1; 2]` is a `.list[int]` even beside a local `type list['a] = Nil | Cons`.
Items are at the tuple level, as record field values (`[a, b; c]` is
`[(a, b); c]`), and a `let`, `match` or `fun` item ends at the next `;`. A
trailing `;` is allowed. The literal's outer `Cons` spans the whole literal,
each inner one from the `;` before its item to the `]`, and the final `Nil`
the `]` (or the whole `[]`).

The printer prints a chain of the prelude's resolved `Cons` ending in its
`Nil` as a literal (so erased code shows lists as literals, eg. `[.A.x; y]`),
broken like records, one item per line with a trailing `;`, and docked after
`=` or a constructor (`Core.Sexp.List [`). A resolved `Cons` not ending in
`Nil` is printed as a root path, `.Cons (x, rest)`, and `Cons (a, Nil)` as
written stays as written.

### Root paths

A root path, `.M.x`, names a declaration from the root scope, which
declarations of the program's modules, local or not, never shadow. The root
scope holds the program's root modules (its files, or stag-build's libraries
and an executable's files), then the prelude's root names that none of them
shadows, then the prims' (`.String.length`, unless the program has a root
module `String`) and builtin types (`.int`). A root path may name a value,
constructor, field or type, through modules, wherever its path may be
written: `.raise (.Failure "x")`, `match o with .Some x -> x`,
`{.A.M.x = 1}`, `{r with .A.M.x = 1}`, `{.A.M.x = n}` in a pattern,
`x : .option[.int]`. A field access by a root path is parenthesized, `r.(.A.M.x)`
(only a root path may be). Binders are names, never root paths. In a file
`a.stag`, `.A.x` is its toplevel `x` from anywhere in it, even under a local
`x` or a module of its own `A`; `.x` alone is unbound unless a root module or
the prelude declares `x`.

`type` takes an atomic type: a name, possibly applied (`type M.t[int]`), or a
parenthesized type (`type (int -> t)`); as an argument it is parenthesized
(`f (type t)`).

`match` arms extend as far as possible, as in OCaml (wrap nested matches in
parentheses).

`fun` takes at least one parameter, each as a `let`'s: `x`, `_` or `(x : t)`
(no patterns; match instead), with distinct names. `fun x y -> e` is `let f x y = e in f` for a fresh `f`: its
type is that of such a let (so `let id = fun x -> x` is generalized, being a
value), and it has no name to recurse by.

### Pointers

`Ptr.make e` allocates a GC-managed `ptr[t]` holding the result of
evaluating `e : t`. Both `p.*` and `*p` read that value. In a pattern,
`*p` matches the pointee with pattern `p`. Dereferencing binds more
tightly than function application; for example, `f *p` calls `f` with the
pointee, not with the pointer.

`Box.make e` allocates an immutable `box[t]`, read the same way (`b.*`,
`*b`, and `*p` in patterns) but never stored to. A box is covariant in its
contents' modes, a pointer invariant; the prelude's `list` is built of boxes.
An unannotated dereference is of a `ptr`, so a function dereferencing a
box it is given annotates it: `let get (b : box['a]) = b.*`.

A mode written `_` (`t @ _`, `cell[t, _]`) is a fresh variable, related to
nothing: a `with` constraint can't name it, and a declaration can't use it.

`ptr[t @@ m]` says what stage and provenance (see [Modes](#modes)) the
values in the pointer's cell may have, as atoms (`portable external`) or a
mode variable, as in
`get : ptr['a @@ 'm0] -> 'a @ 'm1 with 'm0 <= 'm1`.
`ptr[t]` is `ptr[t @@ nonportable gc]`; `ptr[t @@ m]` is sugar for `ptr[t, m]`,
`ptr` being declared `ptr['a, 'p : mode]`. A cell's locality is always
`global`, so a locality atom is an error. A store through it takes values
of at most `m`, and a read through it is exactly `m` (on those axes),
whatever the pointer's own mode, but at least `portable`, as the cell may
change between evaluations. `Ptr.make e` infers `m` from `e` and the
cell's uses.

In an annotation, a mode argument may be the meet of two variables,
`ptr['a @@ meet('m, 'n)]`: a fresh variable at most both, and at least their
meet (`meet('m, 'n) <= 'o` below), as in
`Ptr.at : ptr['s @@ 'm] -> offset['s, 'a @@ 'n] -> ptr['a @@ meet('m, 'n)]`.
It is not a mode of a value, a side of a `with` constraint, or in a
declaration. There is no `join`.

Recursive data types must cross a pointer or another indirection (such
as a function) before returning to the same type. For example:

```
type tree = Leaf of int | Branch of ptr[tree * tree]
let left t = match t with Branch *(l, _) -> l | Leaf _ -> t
```

List literals and patterns keep their syntax. The equivalent constructors
are `Nil` and `Cons` of a pointer to an element-and-tail pair. Constructing
a nonempty list therefore allocates even when its elements are values.

### Arrays

`[| e1; e2; ... |]` (with an optional trailing `;`) and `[| |]` allocate a
mutable, resizable `array[t]`. `array['a]` is invariant in `'a`, `nonportable`,
of `gc` provenance, and holds only `global` `gc` elements (like `ptr['a]`).
An array header itself may be stack-allocated (`stack_ [| 1; 2 |]` or
`exclave_ [| ... |]`); growing a stack-allocated array via `Array.push` moves
its backing buffer onto the GC heap while keeping its elements global.

`a.[i]` reads element `i` (0-based) and `a.[i] <- v` mutates it in place,
evaluating `a`, then `i`, then `v`, and returning `unit`. Both raise
`Invalid_argument "index out of bounds"` when `i` is out of range.
`a.[i]` is postfix like `a.*` and `a.x` (so `f a.[i]` is `f (a.[i])`, and
`a.[i].[j] <- v` indexes twice before storing), and `a.[i] <- v` binds at the
same precedence as `p.* <- v` and `x <- v`. The prelude's `Array` module
provides `length`, `get`, `set`, `make`, `push`, `pop`, `clear`, `copy`,
`empty`, `init`, `of_list`, `to_list`, `iter`, `map`, and `fold_left`.

### Stores

`p.* <- v` (or `*p <- v`) stores `v` in the pointee of `p : ptr[t]`, with
`v : t`, and is a `unit`. It is the one way to mutate: records have no mutable
fields, and `r.x <- v` on a record value is an error. A field of a pointee is
stated by the destination: `p.*.x <- v` stores `v` in the `x` of the record `p`
points to, as does a longer path (`p.*.a.b <- v`), which copies the records
along the path. Records are values, so a store to one is not seen by holders
of a previous copy; it is seen through every pointer to the same pointee.
Stores need a `writable` pointer (or array): one that is `read_only`, or read
out of a `read_only` one, can only be read (see
[semantics.md](semantics.md#modes)).

The destination is evaluated once, before the value. `<-` binds as in
[`let mut`](#mutable-variables): `p.*.x <- v; e` and `f (p.*.x <- v)`
parse as expected, and the value extends as far right as possible.

### Type-directed fields and constructors

As OCaml's disambiguation, an unqualified field (`x`, not `M.x`) or
constructor (`A`) is looked up in the nominal type it is known to belong to,
whether or not that type's names are in scope, and otherwise lexically (the
innermost declaration in scope, as for other names). The known type wins over
the lexical one: `v.x` with `v : N.r` is `N.r`'s `x` even where another type's
`x` shadows it, and if `N.r` has no field `x` it is an error (`The record type
N.r has no field x`, `The variant type M.v has no constructor C`), rather than
a fallback. A qualified name or a `Stag.Path.Ref` always names its
declaration. The known type is (after expanding aliases):

- `e.x`: the type of `e`, which is checked first.
- `{r with x = ...}`: the type of `r`, checked first, else the expected type.
- `{x = ...}` and record patterns: the expected type if any, else the type of
  the first qualified field if any, else the first of the types the fields
  are of in scope, in field order, that has all of them. All fields must be
  of that type: a qualified field of another is the error.
- `C ...` and constructor patterns: the expected type.

As in OCaml, `{r with x = ...}` is of `r`'s type but for the type parameters
only in the types of the fields it gives: `{a with v = "s"}` with
`a : p[int]` and `type p['a] = {v : 'a; w : int}` is a `p[string]`.

The expected type of an expression is what its context is known to require
at the point it is checked, as inference proceeds left to right: an annotated
`let` or return type, a function's parameter type in an application (the
function is checked first), a constructor's argument types or a field's type
once the constructor or field is resolved, a component of an expected tuple,
polymorphic record or variant, a `match` arm's or `let` body's or `e2` of
`e1; e2` the type of the whole, `e` in `.< e >.` the code type's inner type,
`e` in `.~e` the code type `<T>{..}` of the splice's type `T`.
A pattern's expected type is the scrutinee's, and inside it each
sub-pattern's that of its position. Where the type is only known later (eg. a
parameter whose type is fixed by a later use), the lookup is lexical. So the
order matters, and nothing warns of it (there is no `-principal`):
`let f v = let _ = (v : N.r) in v.x` finds `N.r`'s `x`, but
`let f v = let _ = v.x in (v : N.r)` the `x` in scope. Inside a quote, a
toplevel still being checked by another toplevel has a type of its own there,
unified with the toplevel's once its component is finished (see modes.md), so in
`.< N.v.x >.` the `x` is then the one in scope whatever `N.v`'s type.

## Patterns

```ocaml
_   x   1   'c'   "s"   true   ()   (p, q)
C   C p   C (p, q)   C ((p, q))     (* as in expressions *)
[p; q]   []                         (* list literals, as in expressions *)
[| p; q |]   [| |]                  (* exact-length array patterns *)
[| p; q; .. |]   [| .. |]           (* prefix array patterns; rest is discarded *)
{x = p; M.y = q}   {x = p; _}       (* nominal: any fields; a final _ as in OCaml *)
`A   `A p
{`x = p}   {`x = p; ..}   {`x = p; ..rest}   (* closed, open, bind rest *)
exception p                         (* only at the top of a match arm *)
p | q                               (* or-pattern: the first that matches *)
```

`|` binds loosest, so `A, x | B, x` is `(A, x) | (B, x)`, and is left
associative; a match arm may start with one more `|`, as `| A | B -> e`.
Alternatives nest anywhere (`Some (A n | B n)`), and both must bind the same
variables, at the same types. A variable's mode is the join of its modes in
each alternative: if it is bound to a local part in one, it is local. In an
exception arm, `exception E | exception F` is `exception (E | F)`; an
alternative mixing value and exception patterns is an error.

### Exhaustiveness

A match must cover every value of its scrutinee's type: one it does not is an
error naming a value no arm matches, as `This match is not exhaustive
[non-exhaustive]: it does not cover `B (C _)``. Variants (nominal, by their
constructors; polymorphic, by the tags their inferred type may have: a type
left open, as `[> `A]`, needs a catch-all), records, tuples, pointers
(`*p`), arrays (exact `[| p; q |]` and prefix `[| p; .. |]`), or-patterns and nested patterns are covered precisely; literals of
`int`, `char` and `string` need a catch-all, `bool` and `unit` don't. An arm
no value reaches, as the cases before it match all it does, is a warning,
`This case is unused [unused-arm]`. Exception arms never make a match
non-exhaustive (an exception no arm matches propagates), but one the
exception arms before it cover is unused too. A match in a quote is checked
where it is written, once, and not again in the code it is spliced into; one a
syntax splice builds (as `Stag.Expr.Match`) is checked where it is spliced.
A match whose other values can't happen can end in
`| _ -> raise (Failure "...")`.

### Attributes

```ocaml
e [@warning "-unused-arm"]                  (* an expression's *)
let f x = e [@@warning "-non-exhaustive"]   (* an item's: after it *)
[@@@warning "@unused-arm"]                  (* floating: the rest of the module *)
f x [@nontail]                              (* see Modes *)
```

Attributes are written as in OCaml, `[@name "payload"]` after an expression,
`[@@name "payload"]` after a declaration (a module's applies to its
declarations), and `[@@@name "payload"]` on its own, for the declarations after
it in its module (and their modules). The attributes are `[@nontail]` and
`warning`, which configures warnings by a spec: items separated by spaces or
commas, each a sign, `-` (off), `+` (a warning) or `@` (an error), then a
warning's name or `all`, later items winning. The warnings are
`non-exhaustive` (an error by default) and `unused-arm` (a warning). An
unknown attribute, or a `warning` without a valid spec, is a syntax error.
`stag check`, `run`, `test` and `bench` take `-w SPEC` (any number of times),
which sets the program's defaults that attributes change; the language server
shows warnings as warnings. A program's warnings don't include the prelude's.

## Exceptions

```ocaml
exception E                         (* a declaration, like a constructor of exn *)
exception F of int * string
raise (F (1, "x"))                  (* raise : exn -> 'a *)
match f x with
| y -> y                            (* value arms *)
| exception F (n, s) -> n           (* exception arms *)
| exception e -> raise e            (* any exception, re-raised *)
```

`exn` is a builtin type, extended by each `exception` declaration (in a
module, or generated by a declaration splice as `Stag.Toplevel.Exception`).
Exceptions are told apart by declaration, not name: `M.E` and `N.E` differ.
An exception's arguments may not mention type variables. `E args` is a value
of type `exn`, matched like any constructor (there is no exhaustiveness
checking: as for other types, an exception that no case matches is a match
failure at run time, so a match on `exn` usually wants a catch-all); values
print by path, as `M.E (1, "x")`.

There is no `try`: exceptions are handled by `exception p` arms of a `match`,
which catch what is raised while evaluating the scrutinee (not its arms), as
in OCaml. A match needs at least one value arm; exception arms return the
same type as value arms. `exception p` is a pattern only at the top of an arm
(`(exception E, x)` is an error). An exception no arm matches propagates.

Uncaught, an exception is an error at the `raise`: `Uncaught exception M.E (1,
"x")`, failing its expect test, or, raised at compile time (in a toplevel or
declaration splice), a compile error at the splice. Code quoted at one level
and run at another raises and handles exceptions as any code does.

Exceptions are for errors and the rare function that may fail in expected
cases; such a function's name ends in `_exn` (`Int.of_string_exn`). Prims
raise the prelude's `Division_by_zero`, `Invalid_argument of string` (bad
indices, `Char.of_code` out of range) and `Failure of string`. Exceeding an
evaluation limit (fuel, depth, time) and match failure are not exceptions,
and can't be handled.

### Mutable variables

`let mut x = e` binds a variable that `x <- e'` assigns. It binds only a
variable, optionally annotated (`let mut x : t = e`), with no parameters. It is
never recursive (and takes no `nonrec`): in `let mut x = x + 1 in ...` the `x`
on the right is the outer one. Its type is never generalized (`let mut l = []`
has a weak type, fixed by its uses). Only a variable bound by `let mut` can be
assigned; `<-` takes a path (`x`, `M.x`). Fields are assigned through a
pointer (see [Stores](#stores)): records have no mutable fields.

`&x` is a `local` `ptr[t]` to the cell of a local `x : t` of the same stage:
`writable` for a `let mut` local (reads and stores through it are of `x`), and
`read_only` for an immutable local (`let`, parameter, pattern binding, or
concrete `let module M = struct ... end` binding). `&S.x` also takes the
address of an unpacked package's `val` (`read_only`, including unsized `val`s)
or `val mut` slot, inheriting the package's locality and provenance. `&` also
takes the address of a field of one (`&x.f.g`), of a pointee or a field of it
(`&p.*`, `&p.*.f`), and of an array element or a field of it (`&a.[i]`,
`&a.[i].f`); through a `box`, `&b.*.f` is a `box`. See
[semantics.md](semantics.md#pointers) for which parts can be addressed. A
toplevel or any other non-place expression has no address to take.

An offset literal is a non-empty field path in parentheses starting with a
dot: `(.b)`, `(.a.b)`, `` (.`x.b) `` (a structural record's field),
`(.M.f)`, `(.(.M.f))` (a root path). `e.@o`, with `o` an atom (a variable,
literal or parenthesized expression), is the part of the place `e` at offset
`o`: `p.*.@o`, `p.*.@(.a.b) <- v`, `&p.*.@o.c`, `x.@o` of a local `x`.
`.@` lexes as one token. Its type is `offset[s, t]`, or `offset[s, t @@ m]`
through fields with modalities (as `ptr[t @@ m]`, `m` a mode argument). See
[semantics.md](semantics.md#offsets).

A closure captures a mutable local by reference: it shares the variable with
the code that binds it. Mutable locals are values of their level only: a
quote can't use one bound outside it, nor can compile-time code use a runtime
one. A closure capturing one is `nonportable` (see [modes.md](modes.md)), so
a quote can't use it either (see [Forget](#forget)).

Toplevel `let mut x = e` declares a mutable global, assignable from anywhere
it is in scope (`M.x <- 1`). Its value can't need itself (see Evaluation),
but a function it holds may use it. It is
initialized in file order, or on demand when used earlier, like other
toplevels. It exists only at runtime: compile-time code (a toplevel splice)
may not use it, nor any toplevel that reaches one through the toplevels it
refers to. Mentioning one inside a quote is fine, even in compile-time code
(`.~(.<counter <- 1>.)`): code refers to a mutable global by ref, not as a
variable of the quote's context, so the generated code updates the program's
global when it runs. Expect tests run in order on one instance of the
program, so they see each other's assignments.

Code may assign a free variable of its quote: `.<x <- x + 1>.` has type
`<unit>{x : mut int; ..'r}`. Its context entry is then `mut`, and code
combining it with code that only reads `x` assigns `x` too. Where the code is
spliced, a `mut` entry must be provided by a mutable variable: a `let mut`
local in scope at the splice (implicitly, or by name in a substitution, `.{x}`
or `.{x = y}`), or a mutable toplevel (`.{x = M.counter}`); the code then
assigns that variable. Any other provider (`.{x = 1}`, an immutable variable)
is an error. Code that only reads `x` may be combined with code assigning it, or
spliced where `x` is immutable, so whether it assigns `x` is a variable,
like `x?'a` for presence: an entry `x : t`, in an annotation or printed, may
be assigned or not. An entry that may not be assigned, as code spliced under
a plain `let x` has, is `x : immut t`. A printed type names the variable,
`x : mut?'a t`, only where two entries share it or it is in a bound, so a
printed `x : t` reads back as the same type. Records' and
variants' entries are never `mut`, also through a row variable shared with a
context.

A substitution that is a variable is the variable itself: the code assigns it
if it is mutable, and reads its current value. Any other substitution is
evaluated once, in the order written, before the code runs, so
`.~c.{a = y; b = y <- 5}` gives `a` the value `y` has after `b`'s assignment.
This is the same at a toplevel splice and in a quote.

A substitution must be of a free variable of the code: substituting a name
the code's context is known not to have (it is closed without it, or the
entry is absent) is an error, as is one the code run at a toplevel splice
turns out not to use when its type doesn't list it. A toplevel used in a
quote is never a free variable (see modes.md), so `.~(.<n>.).{n = 1}` is an
error for `let n = 3` or `let n = Int.to_string 3`. Nor is a free variable of a quote inside the
generated code: in `.~(.< .<x>. >.).{x = 1}`, the inner `x` is provided where
that inner code is spliced, not by the substitution, so it is an error too.

### Modes

The syntax of modes (see [modes.md](modes.md) and
[semantics.md](semantics.md#modes)), all three axes checked. The interpreter
allocates everything on its heap, so `stack_`, `exclave_`, `region_` and `[@nontail]` evaluate as their body.

A binding's annotation is the variable's mode: `let x @ m = e` needs `e`'s
mode to be at most `m`, and `x` is then `m` on the axes `m` names (and `e`'s
mode on the others), as are parameters `(x @ m)` and `let mut x @ m`. An
expression's annotation `(e @ m)` (on any expression) only checks: it bounds
`e`'s mode, which it keeps. So `let n @ portable = 1` is a `portable` `n`, while
`let n = (one @ portable)` is as `const` as `one`.

A mode, after `@`, is a mode variable (`'m`, standing for every axis), or one
or more of `const portable nonportable` (stage), `static gc external`
(provenance), `global regional local` (locality) and `writable read_only`
(access), at most one per axis:
`@ local portable`, or a locality then a mode variable, `@ local 'm`, the
variable giving the stage and provenance (only on a type or binding: a `with`
constraint relates whole variables or axes).

A function type's side written without a mode, or the axes its mode doesn't
name, are the default, `global nonportable gc writable`, in an annotation as
in a declaration: `(f : int -> int)` takes and returns global values, and
`int @ local -> int` is `int @ local nonportable gc -> int`. A mode variable
keeps a side polymorphic: `(f : int @ 'm -> int @ 'n)`. In a signature `val`,
`a @ 'm0 -> @('m1) b -> c` gives a curried arrow's partial application mode `'m1`
while keeping its `curry` unbounded (unlike `a @ 'm0 -> (b -> c) @ 'm1`, which
describes a function returning a function value).

A type's side, after `@`, may also be a mode computed from a variable:

- `exclave(m)`: `m` with its locality released (`regional` becomes `local`, as
  a value of a region seen from the enclosing one, what `exclave_` returns):
  `val some : 'a @ 'm -> option['a] @ exclave('m)`.
- `(m <= atoms)` and `(m >= atoms)`: `m` met (`<=`) or joined (`>=`) with the
  atoms on their axes, the others as `m`'s; several apply left to right, as in
  `('m <= regional >= portable)`. Without `m`, the first's identity: `(<=
  global)` is `nonportable external global read_only`, `(>= nonportable gc)` is
  `nonportable gc global writable`.
- Inline mode variable bounds: `'m[<= global, >= portable]`,
  `_[>= portable]`, `'out[>= gc, >= stage('f, 'xs)]`. Each clause inside
  `[...]` is `<= target` or `>= target`, where `target` is mode atoms, a mode
  variable (`'n`), or an axis projection (`stage('m)`, `provenance('m)`,
  `locality('m)`, `access('m)`) or projected join (`stage('f, 'xs)`). An
  anonymous `_[...]` introduces a fresh mode variable with just those bounds.
  In `with` clauses, axis projections also accept multiple mode expressions as
  projected joins: `stage('f, 'xs) <= stage('out)` is shorthand for
  `stage('f) <= stage('out) and stage('xs) <= stage('out)`, and
  `release(locality('m0, 'm1)) <= locality('m2)` expands per argument.

A curried arrow's `-> @(...)` takes these too, its brackets also the bounds':
`a @ 'm -> @('m >= gc) b -> c`, `-> @(<= global)`, `-> @(exclave('m) >=
nonportable gc)` (`-> @(('m >= gc))` is the same, printed bracketed once).

The side is then a variable of its own, related to `m`'s as the side is used:
where the type gives a value out (a function's result), at least the computed
mode (`release(locality('m)) <= locality('n)` and `'m <= 'n` on the other axes
for `exclave('m)`); where it takes one in (an argument), at most; both where it
is either. A mode a value is taken in at can't be at most a join with a
variable (`t @ ('m >= gc) -> ...`), which no constraint says: write it with
`with`.

```ocaml
let x @ const = 1                       (* a binder's mode *)
let f (x @ local) (y : int @ 'm) : int @ global = ...
let mut name : string @ gc = ""
(e : t @ m)   (x @ local)               (* an annotated expression *)
int @ local -> int @ local              (* a function type's argument/result *)
'a @ 'm -> 'b @ 'n
stack_ e                                (* allocate e's allocations in the current region *)
exclave_ e                              (* end the region, then evaluate e *)
region_ e                               (* evaluate e in a region of its own *)
f x [@nontail]                          (* not a tail call *)
type r = {x : int @@ global; y : int}   (* always global, even in a local r *)
type t = A of int @@ global portable * int
type cell['a, 'p : mode] = {v : ptr['a @@ 'p]}
cell[string, external]   cell['a, gc portable]   cell['a, 'm]
```

`@` binds looser than `*` and tighter than `->`: `int * int @ local -> int`
is `(int * int) @ local -> int`. A mode is written only on a binder, an
annotation, or a function type's argument or result: `list[int @ local]` and
`(int @ local) -> int` are errors. `stack_`, `exclave_` and `region_` take a
tuple's item: an application, or a `let`, `match` or `fun` (which extend as far
right as they do). So `stack_ (Box.make 1), Box.make k` is a pair of a local
and a global box, and `region_ f x; g y` runs only `f x` in the region
(`region_ (f x; g y)` runs both). `[@nontail]` follows an application, but not as a
constructor's argument, where it would read as applying to the construction:
`C (f x [@nontail])`, not `C (f x) [@nontail]`.

A modality `t @@ m` (atoms, at most one per axis, or a mode variable) is
written only on a record field, a constructor argument or `ptr`'s type
argument. Its locality can only be `global` (`regional` and `local` are
relative to a region). It binds looser than `->`: `{f : int -> int @@ portable}` is a
portable function field. An exception's arguments are always global, so
take none. A declaration's mode parameters are declared `'p : mode`, and are
on stage and provenance only (a locality atom in a mode argument is an
error); a type argument of several atoms is a mode, and one of one atom or
a variable is read as a mode or a type by the declaration's parameter. A
declared arrow's side may name a mode parameter (`{compare : 'k @ 'p -> int}`)
for its stage and provenance; its locality is `global`, as an unwritten
side's, unless written with it, `'k @ local 'p`. No other mode variable is allowed in a declaration. A
name in an annotation is a mode variable or a type variable, not both.

An annotation's type may end with constraints between mode variables, or
between a variable and a mode, joined by `and`; each relates at least one
variable:

```ocaml
let compose : ('b @ 'n -> 'c) -> ('a -> 'b @ 'm) -> 'a -> 'c
    with 'm <= 'n and portable <= 'm = ...
let h (x : int @ 'm with 'm <= portable) = x
```

`with` is only in an annotation's type, never in a function type's argument or
in a declaration. `and` is not a keyword (there is no `let ... and`), so
following constraints it always continues them. A constraint between two
variables relates every axis; `stage('m) <= stage('n)` (or `locality(...)`,
`provenance(...)`) relates only that one, naming the same axis on both sides.
One between a variable and modes bounds the axes the modes name
(`portable external <= 'm`). A constraint on one axis may apply functions to
its sides: `meet(t, c)` and `release(t)` on the left of `<=`,
`static_if_const(t)` and `const_if_static(t)` on the right:

A constraint may instead be a kind on a type variable (`..'r` for a row):
`'a : pointer_free` requires every instance to be pointer-free so its values
cross modes (see modes.md, crossing), and `'a : unsized` permits instantiating
`'a` with an `unsized` abstract type (behind `ptr`, `box`, `Stag.Type.t`, etc.,
where written annotations otherwise default type variables to sized).

```
constraint := side <= side                     (every axis, or the atoms' axes)
            | meet('m, 'n, ...) <= 'o          (every axis)
            | left <= right                    (one axis)
            | meet(axis('m), axis('n), ...) <= axis('o)  (one axis)
            | 'a : pointer_free
            | 'a : unsized
side       := mode | 'm
left       := axis('m) | meet(left, atom) | release(left)
right      := axis('m) | static_if_const(right) | const_if_static(right)
axis       := stage | locality | provenance
```

`release` takes a locality term, `static_if_const` a stage term (giving a
provenance one) and `const_if_static` a provenance term (giving a stage one);
`meet`'s atom is of its term's axis, and both sides end on the same axis.
`meet` of two variables (or of the same axis of two) bounds their meet,
which the other forms can't express: it is only on the left, of whole
variables or of plain axis terms.
modes.md (Printed constraints) says what each means and where it arises.
Printed types use the same syntax, and read back as exactly themselves:

```ocaml
let stage_only : string @ 'm -> string @ 'n with stage('m) <= stage('n) = ...
let field : r2 @ 'm -> string @ 'n
    with meet(provenance('m), gc) <= provenance('n) = ...
```

In reflected syntax, a binder's or variable's annotation is a
``Stag.Annot.t = {`ty : option[Type_expr.t]; `mode : option[Mode_expr.t]}``
(`Stag.Annot.none`, `Stag.Annot.ty t`). Reflected syntax is checked to have
modes and modalities only where the parser allows them, so the annotation's
`` `ty `` has no mode of its own.

## Declarations

```ocaml
let f x y = e                          (* toplevels are order independent *)
let nonrec x = e                       (* x in e is the outer x, as in a local *)
let mut counter = 0                    (* mutable global *)
type nat = Z | S of nat
type list['a] = Nil | Cons of 'a * list['a]
type with_x[{..'r}] = {`x : int; ..'r} (* alias *)
type point = {x : int; y : int}        (* nominal record *)
type void = |                          (* empty variant *)
type t                                 (* abstract *)
type nonrec t = list[t]                (* the t on the right is the outer t *)
module M = struct ... end
module M : S = struct ... end          (* sealed, see below *)
module N = M                           (* an alias *)
module M = .~e                         (* declaration splices, see below *)
include .~e
external labs : int -> int = "labs"   (* a C function, see below *)
```

### Signatures and sealing

```ocaml
module type ORD = sig
  type t                              (* abstract, sized *)
  type u : unsized                    (* abstract, unsized: behind ptr/box/package *)
  type box['a] = Box of 'a            (* must match the definition exactly *)
  val compare : t -> t -> int
  val mut count : int                 (* a mutable global, writable outside *)
  val k : int @@ const                (* modalities on items *)
  exception Bad of string
  module Inner : sig type u end
  module Alias = M                    (* an alias of M, see below *)
  module type S = sig ... end
  include OTHER
end

module M : ORD = struct ... end
module N : ORD with type t = int = struct ... end
module O : ORD with type Inner.u = int = struct ... end
module P : sig module K : KEY end with module K = Key = struct ... end

module A = M                          (* aliases *)
module B = M.Inner
module C : ORD = M                    (* a sealed view of M *)
```

- A signature restricts what is visible from outside a module: items it
  doesn't declare are hidden, and its abstract types are distinct from their
  definitions outside. Inside the module, everything is as written.
- Declarations stay order independent, signature items included. A module
  type isn't recursive: its own name in its definition is the enclosing
  scope's, as in OCaml.
- `with type T = ty` defines an abstract type `T` (possibly of a nested module,
  `M.t`); `with module M = P` makes the abstract types of `M` (recursively)
  aliases of `P`'s. It constrains only types (and the submodules holding
  them): `M`'s values, exceptions and functors are still provided by the
  module the signature seals, so `P` need not have them, unlike in OCaml.
- A `let mut` exported by a plain `val` is read-only outside; `val mut` keeps
  it writable. It is still mutable, so reading it is `nonportable`
  and a plain `val` of it can't be `@@ portable` or `@@ const`.
- A weakly polymorphic value (`'_a`, as a `let mut`'s contents always are)
  doesn't match a `val` with type variables in their place: uses from
  outside would take it at several types. So a `val mut`'s type, and a `val`
  exporting a `let mut`, are monomorphic, as in OCaml.
- A `val`'s type is written as an annotation's (see [Modes](#modes)): mode
  variables keep its sides polymorphic, and `with` constraints may follow it,
  after its modality: `val get : r @ 'm -> string @ 'n @@ const with 'm <= 'n`.
  The modality (atoms only) is the value's own mode from outside, `nonportable
  gc writable` on the axes it doesn't name (`static` with `const`): what values
  computed at run time have, so an unannotated `val` takes any of them (modes
  cross as the type allows: an `int` is `portable` whatever computed it). The
  access default being `writable`, a value only readable says so:

  ```ocaml
  module R : sig
    val ro : ptr[int] @@ read_only     (* without it: not within the modality *)
  end = struct
    let view (p : ptr[int]) : ptr[int] @ read_only = p
    let ro = view (Ptr.make 1)
  end
  ```

  The error for a value not within the modality says the one its mode needs.
  The module's value must be at least as general, as in OCaml: its type an
  instance of the module's, taking arguments at modes at least as general
  (`val f : int -> int` matches `let f (x : int @ local) = x`, and `val get :
  ptr[int] -> int` one taking a `read_only` pointer) and giving results at
  modes no more general than its (axes a side's type crosses don't count). Its mode
  variables are related only as the `val`'s constraints do, and not to any
  mode the module's other values share (as a `let mut`'s contents, captured by
  the function, or a weak type's mode argument), even one not in the value's
  type (see [modes.md](modes.md#signature-mode-generality)); the error shows
  the value's modes with its `with` constraints, to copy. A `val mut`'s type,
  written to as well as read, must be the module's exactly.
- `default %apply.Path` / `default %apply.(expr)` sets a positional,
  block-scoped default signature macro (`Stag.Sig_item.t ->
  list[Stag.Sig_item.t]`) for all subsequent items in its `sig ... end` (or
  interface file), without reaching nested or included signatures. In
  particular, `default %apply.Stag.Sig.const_vals` attaches `@@ const` to
  subsequent `val`s written without a modality,
  `default %apply.(Stag.Sig.modality ["portable"; "static"])` attaches a custom
  modality, and `default %apply.Stag.Sig.id` clears the active default.
  `default` is contextual, only special before `%apply`. (The old
  `default @@ m` syntax has been removed.)
- A curried arrow's result written without a mode (`val f : int @ local -> int
  -> int`) and one written with it (`(int -> int) @ local`) differ in what a
  partial application may be, so `print-interface` keeps each as written. Either
  way, the result's axes not written are the join of the arguments' before it
  (`ptr[int] @ local external -> int -> int` returns a `local external`
  function).
- A module type sees every module type of its module or signature, before it
  or after, as a type does (and a type sees every module type, so
  `type h = { r : (module S) }` may come before `module type S`); its own name
  in it is the enclosing scope's, and a cycle is an error.
- `print-interface` leaves out the default modality (so prints `@@ const` for
  most functions, which compile-time code may then use), starts a signature
  with `default %apply.Stag.Sig.const_vals` (or
  `default %apply.(Stag.Sig.modality [...])` for other dominant modalities)
  where that saves writing modalities (a `val` of the language default then
  printing `@@ nonportable`; a `[%%generated]` block's `val`s follow the
  default modality macro before it), and the unconstrained mode (`@ _`) of a
  function type's side whose type crosses every mode axis (holds no pointers,
  as the interface sees it): read back as the default, it is as general.
- `module N = M` makes `N` another name for `M`: `N.t` is `M.t`, `N.A` is the
  constructor `M.A`, and `M`'s own seal applies through `N`. A cycle of
  aliases is an error. In a signature, `module N = M` requires the module's
  `N` to be an alias of `M`.
- `module N : S = M` checks `M` against `S`, and `N` is a fresh sealed view of
  `M`: through `N`, only `S`'s items are visible, with `S`'s types (so `N.t` is
  abstract when `S` declares `type t`, and distinct from `M.t`). A variant or
  record `S` declares is `N`'s own type, as in OCaml: `N.Box` makes an `N.b`,
  not an `M.b`, its arguments of `N`'s types. An alias `module N = M` a
  signature describes (`module N : sig ... end` in the sealed module's
  signature) is such a view too, from outside: each path keeps its own
  signature's abstraction (`I.t` abstract, `J.t = int` for `J = I`). Inside
  the sealed module, it is a plain alias, as in OCaml: `J.b` is `I.b` there.
- An exception is the same through every view of its module (aliases of views
  followed) and through the module itself. Seen from a module that sees the
  module itself through no seal, the views may give it any arguments: what
  converting through them reveals, the module itself shows. Otherwise a view
  belongs to the module declaring it, the module itself (seen through a seal)
  to the root, and seen from any module enclosing a view's, every two visible
  paths that don't both belong to modules enclosing it must give the exception
  equivalent arguments: the same types, or variants and records whose
  constructors or fields take equivalent types (so two views' identical
  concrete variants may differ nominally). An abstract type is only equivalent
  to itself: raising through one path and catching through the other would
  reveal it. To share a view's types with another's, declare `module J = I` in
  the signature (or define a sealed alias as `module J = I`). An exception's
  arguments in a signature are those of a declaration: no type or mode
  variables.
- A `val`'s curried arrow `a -> b -> c`, its result written without a mode,
  is a curried function: when its partial application may be local (holding a
  `local` argument), a tail call may give it further arguments, as for a
  curried function in the same module (`val iter : (int -> unit) @ local ->
  list[int] -> unit` allows `L.iter f l`). A result written with a mode,
  `a -> (b -> c) @ local`, may be a function value returned, which can't take
  further arguments in a tail call when it is `local` (mark it `[@nontail]`);
  an implementation returning a function value that may be local needs it.
  A signature may bound what its implementation leaves unbounded (as
  print-interface writes a curried function's result with a mode variable),
  never the reverse.
- `stag check` prints the signature of each module, with its aliases and
  module types. A mode-polymorphic value's type prints concisely, as one
  instance without mode variables, which the module matches but which may
  be narrower than the value (an argument printed `writable` or `global`
  where the value also accepts `read_only` or `local` ones). `stag
  print-interface` prints the exact polymorphic form, for writing
  interfaces.

### Functors

```ocaml
module Make (O : ORD) : SET with type elt = O.t = struct ... end
module F (A : S) (B : T) = struct ... end      (* several parameters *)
module G = functor (O : ORD) -> struct ... end (* anonymous *)
module S = Make (Int_ord)                      (* application *)
module R : SET = Make (Int_ord)                (* sealed application *)
module U = Make (struct type t = int let compare = Int.compare end)
type t = Make(Int_ord).t                       (* applicative paths *)

module type MAKER = functor (O : ORD) -> SET   (* functor types *)
module L : sig
  module Make (O : ORD) : SET with type elt = O.t
end = struct ... end
```

- Applicative, as OCaml: `Make(Int_ord)` names the same module (types, values,
  exceptions and state) wherever it is written, through `module S = Make
  (Int_ord)` or applicative paths `Make(Int_ord).t` and chained applications
  `F(A).G(B).u`. An argument path is followed through aliases first;
  applications in signatures check their arguments too. A `struct ... end`
  argument is generative: each such application is a fresh module, with fresh
  types. A functor's parameters are visible only within its body (`M.O` is
  unbound outside `module M = F (A)`).
- A functor's body is checked once, its parameters modules made of their
  signatures' items (abstract types fresh). Its errors are reported there, not
  at applications; an application checks each argument against its
  parameter's signature (as sealing does, modes and `val mut` included),
  reporting mismatches at the application.
- Applications are monomorphised: each distinct instance is the body
  specialised to its arguments, as a polymorphic function's instance is.
- Splices in a functor's body are evaluated in the body and in each instance,
  and see the same in both: its parameters through their signatures, not the
  arguments (`Stag.Type.decl (type O.t)` is `None` for an abstract `O.t`,
  whatever the argument). Reflected paths are code that names the
  declaration where the splice is, and are the same in the body and every
  instance: within them, the functor's members (its parameters, its items,
  and instances the body makes from its parameters) are named through the
  functor (`Stag.Type_ref.path` of `O.t` ends `["F"; "O"; "t"]`, of `G(O).g`
  `["G(.F.O)"; "g"]`), which each instance resolves to its own. Outside an
  instance, its members are named by its application (`["F(.A)"; "u"]`) and
  its parameter's types reflect as the argument's. A splice must expand the
  same in every instance as in the body: one that doesn't (within `F (A)`,
  `G (A)` and `G (O)` are the same module, so a splice telling them apart
  can) is an error at the splice. Generated paths may apply functors
  (`.G(.A).g`), making instances no source wrote, and may name a `struct`
  argument's hidden module (`.H(.N.J#1)`) only as the argument of the
  application it was written in. A splice can't use a parameter's values, which
  are only known per application, directly, through a toplevel that may use one
  when run, or via `Stag.Code.run` at compile time.
- A functor is not a module: it can only be applied (`module A = F` and `F.x`
  are errors). Functors are not first-class values.
- In a signature, `module F (X : S) : T` (or `module F : functor (X : S) -> T`)
  requires a functor of as many parameters, matched as OCaml does: each of
  its parameters must accept every module `S` describes (contravariance:
  `S` may say more than the implementation's, not less), and its result,
  applied to modules of the signature's parameters, must match `T`, where
  `T` names the parameters (`SET with type elt = X.t`). Applications through
  the seal see the signature's functor: arguments are matched against its
  parameters, and the types `T` leaves abstract are abstract (`F(A).t` is
  still one type wherever written, and a re-sealing view can share it via
  `type u = V1.F(O).u`). Module-type equality compares functor module types
  structurally up to parameter renaming; `S with module M = P` strengthens
  abstract types of `M` to `P`'s and checks that manifest types of `M` match
  `P`'s. `print-interface` and `.stagi` files write functors
  this way, and a generative instance as a plain module (no path names it).

### First-class modules

A module matching a signature `S` can be packed into a runtime value of package
type `(module S)` (with optional `with type` constraints) and unpacked back into
a local module:

```ocaml
type pkg = (module S with type t = int)

let p : (module S) = (module M : S)
let q : (module S) = (module struct type t = int; let v = 1 end : S)

let use (p : (module S)) =
  let module M = (val p : S) in
  M.v
```

- `let module M (: S)? = me in e` binds a local module (a path, functor
  application, `struct ... end`, `(val e : S)`, or `(me : S)`). Any fresh
  abstract or nominal type introduced by `M` cannot escape `e`.
- A signature `S` may declare abstract unsized types (`type t : unsized`),
  abstract value slots (`val x : t`, `val mut y : t`), and functions whose
  arguments/results stay behind pointers/boxes or take `'a : unsized`
  parameters; unpacked package values support `&M.x` (`read_only`) and `&M.y`
  (`writable` / slot's access mode).

### Modular implicits

Signature-indexed modular implicits pass modules matching a signature
automatically at compile time, monomorphised with zero dictionary-passing
overhead (see [modular_implicits.md](modular_implicits.md)):

```ocaml
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show n = Int.to_string n
end

implicit module My_show = Int_show
implicit module List_show {E : Show} : Show with type t = list[E.t] = struct ... end
implicit module Handle_copy ['a] : Copy with type t = Handle.t['a] = struct ... end

let show {S : Show} (x : S.t) : string = S.show x
let f = fun {S : Show} (x : S.t) -> S.show x
let explicit = show {Int_show} 42

let local_override x =
  let implicit module Custom : Show with type t = int = struct ... end in
  show x
```

- **Declaration forms:** `implicit module Name ['a, 'm : mode] {P : S} : T = struct ... end`
  (signature annotation required for `struct`), `implicit module Name ... (: T)? = Path`,
  and `implicit module Name ... (: T)? = Functor (Arg, ...)`. In signatures and
  `.stagi` files: `implicit module Name ['a] {P : S} : T`.
- **Fallback priority:** `[@@implicit.fallback]` on an `implicit module`
  declaration or signature item marks a lower-priority default searched after
  all ordinary lexical and companion candidates, before compiler synthesis.
  `(let implicit module M : S = struct ... end in e) [@implicit.fallback]`
  conditionally introduces `M` only when the enclosing scope has no matching
  implicit.
- **Function types and row constraints:** `{M : S} -> t` is an implicit arrow
  (top-level of a value/function type only). Open structural rows support
  row-level implicit constraints `..'r : Copy` and `..'r : Free` in `with`
  clauses.
- **Prelude `Free` / `Copy`:** `Free` (`val free : t @ local -> unit`),
  `Copy` (`include Free`; `val copy : t -> t`), `free`, `copy`, automatic
  `Access`-crossing and structural synthesis (tuples, structural records,
  closed polymorphic variants, recursive `box`), prelude `option`/`list`/
  `result`/`Array`/`Box.Deep`/`Shared`/`Owned`/`Ptr.Deep`/`Ptr.Shallow`
  instances, `Core.Sexp` / `Core.Lru` / `Core.Map` implicits, and
  `Core.Copy.derive` / `Core.Free.derive`.

### Interface files

`foo.stagi` beside `foo.stag` is its interface: the items of a `sig ... end`,
without the `sig` and `end`. It seals the file's module as `module Foo : sig
... end = struct ... end` would (abstract types, hidden values, `val mut`, and
mismatches reported in the `.stagi`, with a note at the definition). It's
optional: a file without one exports everything. `stag` picks up the `.stagi`
of each `.stag` it is given; an interface given without its implementation
is an error.

```ocaml
(* counter.stagi *)
type t
val make : int -> t
val get : t -> int
val mut total : int
```

A library's interface is the `.stagi` of its name with no `.stag` of that name
(`math/math.stagi` for library `math`): it seals the library module `Math`,
whose items are its files' modules, so it can hide internal files:

```ocaml
(* math/math.stagi *)
module Ops : sig
  val quadruple : int -> int
end
```

`stag print-interface foo.stag [OTHER...]` prints the inferred interface of
`foo.stag` (ignoring its `.stagi`), as a starting point; checking the printed
text as the `.stagi` matches. Modes print in full (mode variables, `with`
constraints, values' modalities), so the printed interface seals the file at
exactly its inferred modes.

`[%%generated]` holds generated items, which need no hand-written interface:
the build keeps its contents equal to the inferred interface of everything the
rest of the `.stagi` doesn't declare (`[%%generated M]`: of the items named
`M`, in any namespace). When a block is out of date, it is an error and the
corrected `.stagi` is written, as for `[%expect]`: `stag check` writes
`foo.stagi.corrected` and prints the diff, `stag-build` writes
`_stag/PATH.corrected` for `stag-build promote`, and `stag print-interface
-corrected foo.stag` prints the corrected `.stagi`, for a dune rule to diff (so
`dune promote` accepts it). Errors inside a stale block are not reported, as
they follow from it.

```ocaml
(* foo.stagi *)
type t
val handwritten : int -> int

[%%generated
  val to_sexp : t -> Sexp.t
  val of_sexp : Sexp.t -> t
]
```

### External functions

`external name : t = "symbol"` declares the C function `symbol`, found in the
process (by `dlsym`, in the interpreter, which calls it through libffi), as
the toplevel function `name : t`. `t` is an ordinary curried arrow, with no
type variables: `a -> b -> r` is C's `r symbol(a, b)`, and `unit -> r` is
`r symbol(void)`. Each argument and the result is `int` (C's `int64_t`),
`bool`, `char` or one of C's integer types, the prelude's `C.int8 int16 int32
int64 uint8 uint16 uint32 uint64 int uint long ulong size_t`; the result may be
`unit` (`void`), and an argument `string`. The C integer types are abstract,
meaningful only in an external's type: stag sees each as an `int`, so
`external abs : C.int -> C.int = "abs"` is `val abs : int -> int`, and
converting is checked: an argument out of the C type's range, or a result out
of `int`'s signed 64-bit range, raises `Failure`. A `string` argument is passed as a
`const char *` to a NUL-terminated copy, valid only during the call; a string
holding a NUL raises `Failure`. Other pointers (a `string` result,
`ptr[...]`) are not supported yet, and other types are rejected. The symbol
must be non-empty, with no NUL character. The C function must have exactly
that signature: nothing checks it. For instance C's `isdigit` returns an
`int`, so `external isdigit : char -> bool = "isdigit"` misreads its result
(only the low byte is read as a `bool`): declare it `char -> C.int`. An
external is a toplevel function like any other: it can be partially applied
and passed around, and C is called once it has all its arguments. The
program's buffered output (stdout and stderr) is flushed before each call, so
C writing to the same file descriptors, or calling `exit`, keeps its order.

C is called at compile time only if the library declaring the external allows
it: the prelude's always may, and a stag-build library, executable or test
opts in with the stanza field `(compile_time_c_calls)` (see
[README.md](../README.md#stag-build)). Calling another external while running
compile-time code (a toplevel splice, or a toplevel it uses) is an error,
when the call happens, naming the external and its library. The check is on
the library declaring the external, so a permitted library's functions that
call its externals may be called at compile time from anywhere. Calls at
runtime are always allowed. Files checked outside a project (`stag check`,
`stag run`, an editor buffer outside any project) may not call externals at
compile time. This keeps opening or checking a file from running arbitrary C
code.

Modes written in `t` are trusted, as C code is not checked, and unwritten
ones are a declaration's defaults, `global nonportable gc` (see
[modes.md](modes.md#arrow-modes)):
`external f : int @ portable -> int @ portable = "f"` returns portable
values, while a plain `int -> int` returns nonportable `gc` ones
(`@ external` declares a result outside the GC's heap). The values C passes
are pointer-free, so cross modes (but never to `const`): for now the modes
matter in the external's type, as where it is passed as a function value of
an annotated type. The external itself, a code pointer, has no mode of its
own to declare: as a toplevel function it is `static` and `const`, so may be
used anywhere.

```ocaml
external srand48 : int -> unit = "srand48"
external lrand48 : unit -> int = "lrand48"
let seeded = srand48 7; lrand48 ()
```

## Primitives

Built-in functions, implemented by the interpreter, available in every program
at any level (in quotes and at compile time too, like `const` toplevels):

```ocaml
print_string : string -> unit      print_endline : string -> unit
print_int : int -> unit            print_char : char -> unit
Int.add sub mul div rem : int -> int -> int     Int.neg : int -> int
Int.equal lt le gt ge : int -> int -> bool      Int.compare : int -> int -> int
Int.to_string : int -> string      Int.of_string_exn : string -> int
String.append : string -> string -> string      String.length : string -> int
String.get : string -> int -> char              String.sub : string -> int -> int -> string
String.equal : string -> string -> bool         String.compare : string -> string -> int
Char.equal : char -> char -> bool  Char.code : char -> int
Char.of_code : int -> char         Char.to_string : char -> string
Bool.not : bool -> bool            Bool.equal : bool -> bool -> bool
prerr_string : string -> unit      prerr_endline : string -> unit
flush : unit -> unit               argv : unit -> list[string]
read_line : unit -> option[string] read_all_stdin : unit -> string
read_file : string -> string       write_file : string -> string -> unit
```

`prerr_string` and `prerr_endline` write to stderr, flushing stdout first and
stderr after, so a terminal shows the two in the order written (an expect
test captures only stdout). `flush` flushes both. `read_line` reads a line of
stdin without its newline (`\n` or `\r\n`; a lone `\r` is kept, even ending
the input), `None` at its end; `read_all_stdin` reads the rest of stdin; both
flush stdout first, so a prompt shows. `read_file path` and `write_file path
contents` read and replace a whole file. `argv ()` is the program's arguments,
without its name: those after `--` in `stag run FILE... -- ARG...`, and none
otherwise. A failed system call raises the prelude's `Sys_error` with the
system's message (`"f.txt: No such file or directory"`), as do the prims
that print when writing stdout fails. Their results are `gc` strings.

Checking must not act on the world, beyond printing: `read_file`,
`write_file`, `read_line`, `read_all_stdin`, `argv` and `exit` (see Prelude)
are runtime errors at compile time. Reading files is denied too, as the build
wouldn't know to recheck the program when they change.

They are outside the program's root module, so the program's own definitions
shadow them: a toplevel `print_int` hides the prim, and a module `Int` hides
all of `Int.*`. A root path still names them (`.Int.add`, `.print_int`),
unless a root module of the program (eg. a file `int.stag`) shadows it. Division by zero, out of bounds indices, unparsable
`Int.of_string_exn` and invalid `Char.of_code` raise exceptions (see
Exceptions).

## Prelude

A prelude, written in stag, is in scope in every program, outside its root
module (inside the prims), so the program's definitions shadow it as they do
prims:

```ocaml
type list['a] = Nil | Cons of 'a * list['a]
type option['a] = None | Some of 'a
type result['a, 'e] = Ok of 'a | Error of 'e
exception Division_by_zero
exception Invalid_argument of string
exception Failure of string
exception Sys_error of string
val raise : exn -> 'a
val exit : int -> 'a              (* ends the program with that code, in 0..255 *)
module Sys = struct val opaque_identity : 'a -> 'a end
                                  (* [x], whose computation compiled code can't optimise away *)
module C = struct type int8 ... end   (* C's integer types, for externals *)
module Stag = struct ... end      (* the syntax as data, see below *)
module Core = struct ... end      (* the core library, see below *)
```

Its toplevels are checked only when used. Its names are root paths too
(`.option`, `.Core.Int.to_string`), reachable under local declarations of
their names, until a root module of the program shadows them (eg. a file
`stag.stag` shadows `.Stag`): then the prelude's are not reachable, and an
unbound path through the shadowing module says so. Messages and signatures
write the prelude's names unqualified (`option[int]`), except where the
program shadows them, as their root path, `.option[int]`; where a root module
shadows them, no syntax names them and they are written `prelude.Core.Sexp.t`
(`<prelude.Core.Sexp.t>` for a ref in printed code, which does not parse).
The program's shadowed names are written likewise, as their root path
(`.A.t`). Its locations are in the file `<prelude>`. In a message, a prelude type or module
is shadowed if a type or module of its name is declared in a module enclosing
the error, other than by an include (so that it does not depend on which includes
checking had run when it stopped); a spliced module's declarations count.

## Core library

The prelude's module `Core` is a small standard library, written in stag in
`stdlib/core/`: each file is a submodule named after it
(`stdlib/core/list.stag` is `Core.List`), and the files refer to each other as
siblings (`List.map` within `stdlib/core/` is `Core.List.map`). Like the rest of the
prelude it is checked only when used, so a program that does not use it is
unaffected, and a program's (or stag-build library's) own `Core` shadows it.
Its locations are in the files `<core>/list.stag` etc.

Its names and argument orders are those of OCaml's Stdlib where it has the
function (functions first, `String.sub s pos len`), with a few from Base
(`Option.first_some`, `String.strip`). Partial functions return options
(`List.hd`, `List.nth`, `Int.of_string`, `List.map2` on lists of different
lengths), and most have an `_exn` variant raising `Failure` (`List.hd_exn`,
`Int.of_string_exn`, `Option.value_exn`, `Result.ok_exn`); `Sexp.of_string_exn`
raises `Sexp.Parse_error of Sexp.Parse_error.t`, and `Sexp.of_sexp_exn
int_of_sexp t` raises `Sexp.Of_sexp_error of Sexp.Of_sexp_error.t`. Out of
range indices (`String.get`, `String.sub`) and division by zero are
programming errors, raising the prelude's `Invalid_argument` and
`Division_by_zero` as the prims do. Functions on lists run in constant stack.
Each file's helpers are in its submodule `Internal`, and `Sexp_printer`,
`Sexp_parser` and `Sexp_derive` are `Sexp`'s, not meant for use outside
`stdlib/core/`.

- `Core.List`, `Core.Option`, `Core.Result`: the usual combinators on the
  prelude's types (`map`, `fold_left`, `filter_map`, `find`, `zip`, `assoc`, a
  stable `sort`, `Option.value`, `Result.bind`, `Result.all`, ...).
- `Core.Int`, `Core.Char`, `Core.Bool`, `Core.String`: the prims of their
  name, re-exported, and helpers on them (`String.concat sep parts`,
  `split_on_char`, `strip`, `escaped`, `capitalize`, `Char.is_digit`, ...).
- `Core.Sexp`: `type t = Atom of string | List of list[t]`, printed and parsed
  exactly as by OCaml's Sexplib and Parsexp (checked against them in
  `lib/driver/test/test_core_sexp.ml`). `to_string` is Sexplib's machine format
  (`(a"b c"(d)e()f)`), and `to_string_hum` its human one, packing lists onto
  lines of 78 columns as `Format` does. `of_string` (one sexp) and
  `of_string_many` accept what Parsexp's `Single` and `Many` do, comments
  included, and fail with its messages, as `result[_, Parse_error.t]`: a
  message with the offset, line (from 1) and column (from 0) of the error.
  The printers, the parser and the deriver below are `Sexp_printer`,
  `Sexp_parser` and `Sexp_derive` (`stdlib/core/sexp_*.stag`), which `Sexp` calls.
- Conversions for derived code: `sexp_of_X`, `X_of_sexp` and
  `X_of_sexp_exn` for `unit`, `bool`, `int`, `char`, `string`, `list`,
  `option` and `result` (and `sexp_of_pair`, `pair_of_sexp`, and the same
  for triples), the container ones taking those of their elements (the
  `of_sexp` ones, for both). `X_of_sexp` returns `result[X, Of_sexp_error.t]`:
  a message and the sexp that failed, which for containers is the innermost
  failing element; `X_of_sexp_exn` raises `Of_sexp_error` with it.
  `bool_of_sexp` accepts `true`, `false`, `True` and `False`, as Sexplib does.
  `Sexp.sexp_of_t` and `Sexp.t_of_sexp` are the identity, and
  `Of_sexp_error.t` and `Parse_error.t` have conversions as records.
- `Core.Sexp.derive (type t)`: ppx_sexp_conv's `[@@deriving sexp]`, a
  declaration splice (`include .~(Core.Sexp.derive (type t))`) generating
  `sexp_of_t`, `t_of_sexp_exn` (raising `Sexp.Of_sexp_error`) and `t_of_sexp`
  (`Core.Sexp.Deriving.catch t_of_sexp_exn`, returning `result`) from the
  reflected declaration; for type `foo`, `sexp_of_foo` etc. The encoding and
  error messages are ppx_sexp_conv's: `A`, `(B x)`, `(C x y)` for constructors
  (also read with a lowercase first letter, `(c x y)`; a polymorphic variant
  tag's argument is one value, `(D (x y))`), `((x 1) (y 2))` for records
  (fields in any order, read fastest in the declared one; missing, extra and
  duplicate fields are errors), `(a b)` for tuples, and Core's conversions for
  the types above. Anonymous tuples and polymorphic variants are converted in
  place. A parameterised type's conversions take those of its parameters
  first, named `_of_a` for `'a` (`sexp_of_t _of_a v`, `t_of_sexp _of_a sexp`,
  `_of_a` returning a `result` for both `of_sexp`s). Other types are
  converted by name and root path, `u` of `a.stag` by `.A.sexp_of_u` and
  `.A.u_of_sexp_exn`, so a local module or value of the same name where the
  code is spliced doesn't capture them, and `M.t` can be derived outside
  `M`; `t` itself is named bare, as it is generated beside the splice, so
  recursive types work, and mutually recursive ones when derived in one
  include (`include .~(List.append (derive (type a)) (derive (type b)))`). A
  hand-written conversion of a type `u` must provide `sexp_of_u`,
  `u_of_sexp` and `u_of_sexp_exn`. As with ppx_sexp_conv, non-regular
  recursive types (`B of t[list['a]]`) fail to type the generated code.
  What the code refers to in `Core` and the prelude is by ref, so shadowing
  `Core`, `List`, `Cons` etc. where it is spliced doesn't change it. Abstract
  types, functions, code, row parameters and arguments, polymorphic records,
  empty variants, open polymorphic variants, the prelude's types and a type
  named `sexp` fail at compile time. Unlike ppx_sexp_conv, error messages
  name the conversion without the file (`t_of_sexp: ...`, not
  `a.ml.t_of_sexp: ...`), and there are no attributes (`[@sexp.option]`,
  `[@default]`, `[@@sexp.allow_extra_fields]`, ...). `tests/core_derive_sexp.stag`
  shows the generated code, by inline expansions.
- `Core.Sexp.sexp_of (type τ)`, `Core.Sexp.of_sexp (type τ)` and
  `Core.Sexp.of_sexp_raising (type τ)` (`Stag.Type.t['a] -> Stag.Expr.t`):
  ppx_sexp_conv's `[%sexp_of: τ]` and `[%of_sexp: τ]`, the syntax of the
  conversion of any type expression `τ` (`τ -> Sexp.t`,
  `Sexp.t -> result[τ, Of_sexp_error.t]` and `Sexp.t -> τ`, raising
  `Of_sexp_error`), as `derive` converts its fields: named types by their
  conversions' root paths (`type list[int]` gives
  `.Core.Sexp.sexp_of_list .Core.Sexp.sexp_of_int`), tuples and polymorphic
  variants in place, and `'a` by `_of_a` where it is spliced (returning a
  `result`, as for `derive`). They are used as syntax splices
  (`let s = .~(Core.Sexp.sexp_of (type list[int])) [1; 2]`,
  `let f _of_a v = .~(Core.Sexp.sexp_of (type list['a])) v`), or in
  generated declarations. A type with a polymorphic variant is annotated
  in the expression, so that it has exactly its converter's type (rather
  than an open row). The generator is named `of_sexp_raising`, not
  `of_sexp_exn`, as `Core.Sexp.of_sexp_exn` is already taken (it runs an
  `of_sexp` conversion, raising its error). What can't be converted fails
  at compile time naming the generator (`Sexp.of_sexp: functions have no
  sexp conversion`, `Sexp.derive: ...` for `derive`), while the generated
  code's parse errors at runtime name the conversion (`of_sexp: ...`).
  `tests/core_sexp_conv.stag` shows the generated code.

Since a file of `stdlib/core/` shadows the prims of its name (`Core.String` hides
`String.length`), the prelude (only) can name any prim `Prim.<prim>`
(`Prim.String.length`), a path that nothing shadows. This is for values only;
prims have no types or modules.

## Declaration splices

Declarations are generated as data: the syntax is defined in stag, in the
prelude's module `Stag` (`Stag.Type_expr.t`, `Stag.Expr.t`, `Stag.Toplevel.t`,
etc., mirroring `Syntax`, with helpers such as `Stag.Expr.var`,
`Stag.Expr.fun_`, `Stag.Expr.list` (a list literal, of the prelude's `Cons`
and `Nil` wherever spliced), `Stag.Toplevel.let_`), and a declaration splice of a list of declarations is
run at compile time, converted to syntax and checked where it is spliced, as a
ppx's output would be. Shapes may be computed (constructors from data), which
typed quotes cannot express.

```ocaml
module Ops = .~(make_ops names)     (* e : list[Stag.Toplevel.t] *)
include .~(make_ops names)          (* into the current module, in its place *)
```

Signatures (`sig ... end` and `.stagi` files) also support signature splices:

```ocaml
module type S = sig
  include .~(make_sig_items names)  (* e : list[Stag.Sig_item.t] *)
end
```

### Macros (`%apply`, `include%apply`, `default %apply`, `%%apply`, `let%apply`)

Compile-time AST macros are ordinary Stag functions applied directly to syntax
items before typechecking (see [macros.md](macros.md)). A macro target is
either `.Path.macro` or `.(expr)`:

```ocaml
(* Per-item macros: Stag.Toplevel.t -> list[Stag.Toplevel.t] in structures,
   Stag.Sig_item.t -> list[Stag.Sig_item.t] in signatures. *)
type%apply.Core.Sexp.derive_decl color = Red | Green | Blue
val%apply.Stag.Sig.const_vals length : list['a] @ _ -> int @ _
let%apply.(wrap "tag") f x = x

(* Block macros: list[Stag.Toplevel.t] -> list[Stag.Toplevel.t] or
   list[Stag.Sig_item.t] -> list[Stag.Sig_item.t]. *)
include%apply.M.rewrite (struct let x = 1 end)
include%apply.M.rewrite_sig (sig val x : int end)

(* Positional block-scoped default macro for subsequent items: *)
default %apply.Stag.Sig.const_vals
default %apply.Core.Sexp.derive_decl

(* Whole-file / whole-tail macro over all remaining items in the block: *)
%%apply.M.transform_rest

(* Expression macro on local let: Stag.Expr.t -> Stag.Expr.t *)
let%apply.Option.bind x = lookup k in body
```

Supported item keywords for per-item `%apply` are `let`, `val`, `type`,
`exception`, `module`, `module type`, `implicit module`, and `include`. When
both `default %apply.D` and per-item `kw%apply.M` apply to an item, `M` runs
first and `D` runs on every item `M` produces.

Declaration splices may be in any module, and may generate declaration
splices. `e` is checked in the module the splice is written in, at compile
time (as a toplevel splice). Names in generated declarations are as written
(`"M.x"` is a path, `"A"` a constructor or tag), resolved where they are
spliced, except that types, constructors, fields and values may be named by
a `Stag.Path.Ref` (see Reflection and Hygienic code), which names the same declaration wherever
it is spliced, and every node is located at the splice. Values that are not syntax
(eg. a tuple of one component, an uppercase let name) are errors at the
splice; negative int literals are allowed. Errors in generated declarations
are reported at the splice, naming the declaration and showing it. Generated expect tests
run, but are not corrected.

Written declarations are visible throughout their module, in any order. What
an include generates is visible only after the include: to the declarations
after it in its module (and in the modules declared after it there), and from
outside the module. From there it shadows outer names, as in OCaml; code
before it, including its own expression, never sees it. A name is looked up
among the module's written declarations, then what the includes before it
generate, then outward, from the module's place in
the enclosing one, then in the prelude and prims. Splices run on demand,
once: an include when a lookup needs what it generates, a spliced module
(whose name is known statically) when a path enters it, others when checking
reaches them, in order. A lookup that needs what a running splice generates
is an error, eg. a generator written after the include that uses it: write it
before the include, or in another module. A name not found past a running
include is unbound, noting that the include may define it; one found further
out (or a prim) is an error, as the include may shadow it. A name an include
generates, used before it, is unbound, noting the include. A failed splice fails wherever it
is reached. A name both spliced and written in a module, or generated by two
includes of a module, is a duplicate. Spliced types are named by the splice's
path, so splicing twice gives distinct types. Signatures list an include's
declarations in its place.

### Inline expansions

As ppx_deriving's `[@@deriving_inline]`, a declaration splice may show what it
generates in the source, between the splice and `end%inline`:

```ocaml
include%inline .~(value "x" (Stag.Expr.int 1))
  let x = 1
end%inline

module%inline M = .~(make_ops names)
  let add = ...
end%inline
```

The expansion is declarations, parsed but not checked: what is declared is
what the splice generates, as without `%inline`, so that a stale expansion
never changes the program's meaning. `stag check`, `stag run` and `stag-build
build` warn of each stale expansion; testing (`stag test`, `stag-build test`)
fails on them, and corrects them as expect tests are, in the same corrected
file.

An expansion is up to date when it prints as the generated declarations do
(so modulo layout and comments), each resolved reference and root path of the
generated code (types, constructors, fields, values and modules) printed as the
shortest suffix of its declaration's full path naming it where it is used in
the expansion, read as if written in place of the splice: the generated
declarations (of earlier expansions, and of this one, also within its modules)
are in scope there, and a single name is not one bound locally where it is
used. Else it is printed as its root path (`.M.t`) if that names it there. One
that neither names (a prelude declaration a root module shadows) is printed
`<prelude.M.t>`, which doesn't parse, so its expansion is always stale. So
`.A.sexp_of_u` written by a generator in `a.stag` prints as `sexp_of_u` where
nothing shadows it, `M.sexp_of_u` for `u` of `M` from outside `M`, and stays
`.A.sexp_of_u` where a local `sexp_of_u` would capture it. The
correction is the generated declarations printed so, indented by 2 from the
leading whitespace of the splice's line, with the file's line endings,
replacing the expansion and its comments but not comments on the splice's line
(an empty expansion is written `include%inline .~e end%inline`).

The declarations of an up to date expansion are located as written, so errors
in them, hover, definitions and the editor's outline point into the expansion
rather than at the splice. Splices within an expansion don't run. Generated
splices have no expansion. Formatting formats the expansion, keeping its
comments.

### Struct quotes

A struct quote is sugar for building declarations as data:

```ocaml
let make names body : list[Stag.Toplevel.t] =
  .< struct
    type t = .~(variants names)
    let f (x : .~ty) = .~body
    include .~(more names)
  end >.
```

Its declarations are untyped syntax, exactly the `list[Stag.Toplevel.t]` that
the `Stag` constructors would build: nothing in them is checked or resolved
where the quote is written, but where it is spliced (`include .~e`,
`module M = .~e`). So a name in it is a `Stag.Path.Name`, resolved at the
splice like those of any generated syntax, and a root path `.M.x` stays one
(naming the same declaration wherever it is spliced). To refer to a
declaration of the generator's own scope whatever is in scope at the splice,
embed erased code, `.~(Stag.Code.erase <..>)`, whose references are refs.

An antiquote `.~e` outside any quote within it is evaluated when the quote is
(the antiquotes in order), and spliced in according to its position:

- `include .~e` and `module M = .~e`: `e : list[Stag.Toplevel.t]`, its
  declarations in place (or as `M`'s). There is no bare `.~e` item: a list
  covers one declaration or none, and `include` reads as what it does;
- a type: `e : Stag.Type_expr.t`;
- a type declaration's definition, `type t[...] = .~e`:
  `e : Stag.Type_decl.Kind.t`;
- an expression: `e : Stag.Expr.t` (an antiquote with substitutions,
  `.~e.{x}`, is an error). Typed code goes in through
  `.~(Stag.Code.erase c)`, keeping its hygiene.

Binders are names as written; to bind a computed name, build that declaration
with the `Stag` constructors and append it.

A quote or struct quote within a struct quote is quoted with it, a splice
within that unquoting back into it, as for nested expression quotes: in
`.< struct let q = .< .~x >. end >.`, `.~x` is part of the generated syntax.
An `include%inline` in a struct quote is an error (generated declarations have
no expansions). The quote is expanded where it is checked into the
constructors' applications, so its errors (an antiquote of the wrong type) are
reported at the antiquote. A struct quote is a `Stag.Expr.Struct_quote` as data, and type
and definition antiquotes are `Stag.Type_expr.Splice` and
`Stag.Type_decl.Kind.Splice`.

### Type splices

Outside quotes, `.~e` may stand for a type, `e : Stag.Type_expr.t`, or for a
type declaration's definition, `e : Stag.Type_decl.Kind.t`, evaluated at
compile time:

```ocaml
type point = .~(Gen.record ["x"; "y"])
let origin : .~(Gen.ty "point") = {x = 0; y = 0}
let n = (x : .~(Gen.ty "int"))
type pair = (.~a * .~b)  (* not `type pair = .~a * .~b`: see below *)
```

After `type t =`, `.~e` is the definition; a type starting with a splice is
parenthesized there.

A declaration holding type splices is still the declaration as written: its
name is known up front (for `type t = .~e`, only its definition is computed),
so it may be used before it, shadows outer names throughout its module, and
keeps its source locations (errors, expect test corrections, the editor). When
the declaration is checked, on demand, each type splice is evaluated as a
compile-time expression (the usual rules on which toplevels it may use apply,
and its errors are at the `.~`), and the syntax it gives takes its place. An
error in that syntax is reported at the `.~` with a note printing it. Types
may refer to each other through splices, in any order. While `type t = .~e` is
being computed, `t` is nominal: `e` may name it, but needing its definition
(eg. reflecting on its declaration, or `e` giving an alias, which would then
have been used as nominal) is an error. Each type splice is evaluated once,
however often its declaration is used. What a splice gives may not itself hold
type splices (so evaluation ends); generated declarations may hold them
(`Stag.Type_expr.Splice`, `Stag.Type_decl.Kind.Splice`), evaluated the same
way when checked where they are included. A type splice within a quote or
compile-time code is an error, as nothing evaluates it there.

The constructors and fields `type t = .~e` defines are only known once `e` is
evaluated, so, like an include's declarations, they are visible only after the
declaration: a lookup of a constructor or field not otherwise found evaluates
the module's definition splices before it (in order, as it forces includes),
and none after it. Code `e` uses that is still being checked (eg. a function
before the declaration naming one of its constructors) can't see them: the
name is unbound, noting the splice. A splice that fails (its errors are
reported, and checking continues) makes its declaration failed: uses of it
are not reported again, and compile-time code using it is not run.

### Syntax splices

Outside quotes, `.~e` with `e : Stag.Expr.t` is a syntax splice: `e` is
evaluated at compile time, as a toplevel splice of code is, and the
expression it gives is checked in place of the splice, as if written there:

```ocaml
let one = .~(Stag.Expr.int 1)
let f x = .~(Stag.Expr.var "x")              (* the parameter x *)
let s = .~(Core.Sexp.sexp_of (type list[int])) [1; 2]
```

Its names resolve where it is spliced (locals included; refs and root paths
as such), and it is checked at the type expected there (an annotation's, a
constructor's argument's, ...), which also tells its constructors and fields
apart. Whether `.~e` splices syntax or code is decided by the type `e` has
(of neither is an error); a splice of syntax takes no substitutions `.{...}`
and can't give an `[%expect]` (all of it is at the splice, so it could not be
corrected). Errors in the expression, a mismatch with the expected type
included, are reported at the `.~`, with a note printing it. Within quotes,
a splice is of code (a `Stag.Expr.t` there is a type error).

## Reflection

Types are values, for deriving: `type τ` has type `Stag.Type.t[τ]`, where `τ`
is checked as an annotation where it is written (so unbound names and arity
errors are reported there; a parameterised type is written applied, eg.
`type tree['a]`). The parameter is the reflected type, its variables standing
for any type: each `type` expression has its own type variables, so
`let f (x : 'a) = type 'a` has type `'a -> Stag.Type.t['b]`.
`Stag.Type.t['a]` and the refs `Stag.Type_ref.t`, `Stag.Constructor_ref.t`
and `Stag.Field_ref.t` are abstract: only reflection makes them.

```ocaml
Stag.Type.expr : Stag.Type.t['a] -> Stag.Type_expr.t
Stag.Type.decl : Stag.Type_ref.t -> option[Stag.Type.Decl.t]
Stag.Type_ref.name : Stag.Type_ref.t -> string   (* also Constructor_ref, Field_ref *)
Stag.Type_ref.path : Stag.Type_ref.t -> Stag.Type_ref.Path.t
  (* Program ["A"; "M"; "t"], Prelude ["int"], Prelude ["Core"; "Sexp"; "t"] *)

module Stag.Type.Kind : sig
  type t =
    | Variant of list[Constructor_ref.t * list[Type_expr.t]]
    | Record of list[Field_ref.t * Type_expr.t]
    | Alias of Type_expr.t
end
module Stag.Type.Decl : sig
  type t = { params : list[Type_decl.Param.t]; kind : Kind.t }
end
```

A ref is a declared type, constructor or field, by identity, and `name` is
the name it is declared with. A type ref's `path` is the names of its path
from the root scope: `Program` for the program's, the file's module, then
the modules it is in (`.A.M.t`), and `Prelude` for the prelude's, which
the program's root modules may shadow (a file `core.stag` beside the
prelude's `Core`), as a path from within the prelude, a builtin's just its
name. `expr` gives the type with each type it names
as a `Stag.Path.Ref` (`Stag.Type_expr.Con (Ref list, ...)`); `decl` gives a
type's declaration (its constructors and fields as refs, its types as for
`expr`), or `None` if it is abstract, as are the builtin types. A type
variable is given as `Stag.Type_expr.Var "a"`, deliberately unhygienic: where
it is spliced, it is the type parameter (or annotation variable) of that
name there. `Stag.Path.t['r]` (`Name of string | Ref of 'r`) names types
(`Path.t[Type_ref.t]`), constructors (`Path.t[Constructor_ref.t]`) and fields
(`Path.t[Field_ref.t]`) in generated syntax: a `Ref` names its declaration
wherever it is spliced, even where its name is shadowed or not in scope.

```ocaml
type t = A | B of int * t
include .~(Show.derive (type t))     (* t's to_string, in the same module *)
```

Reflecting a declaration checks it, on demand: a declaration that depends on
what the splice reflecting it generates is an error, as for other lookups
that need a running splice. Reflection values are ordinary values, so they
can exist at run time too, eg. a `type τ` in a runtime function, and `expr`
and the refs' `name` work there; only `decl`, which queries the typechecker,
is a runtime error at run time.

### Hygienic code

Generated syntax refers to library values hygienically by erasing typed code:

```ocaml
Stag.Code.erase : <'a @ 'm>{..'r} -> Stag.Expr.t
Stag.Value_ref.name : Stag.Value_ref.t -> string
```

`erase c` is the syntax of `c` with what it refers to outside it resolved
where the quote was checked, as `Stag.Path.Ref`s: toplevel values and prims
(`Stag.Expr.Var (Ref r, None)`, `r : Stag.Value_ref.t`), constructors and
fields. The code's free variables (its context entries) are
`Stag.Path.Name`s, resolved where the syntax is spliced: they are the holes
that generated binders, or the splice site, provide. Its own binders keep
their names, but are renamed (eg. `x_1`) where one would capture a variable
of the same name bound elsewhere, or a free one; a renamed binder providing
an implicit splice `.~c` (in a nested quote) provides it explicitly,
`.~c.{x = x_1}`. Type annotations (on parameters, a let's result, and
`(e : t)`) are kept as written, the types they name as refs (printed as
root paths, eg. `(y : .int)`), so generated code has the types its quote
did; types as values are given as by `Stag.Type.expr`.

```ocaml
(* gen.stag *)
let atom = .< Core.Sexp.Atom (Core.Int.to_string x) >.      (* free x *)
let derive_int name =
  [Stag.Toplevel.let_ name ["x"] (Stag.Code.erase atom)]

(* a.stag *)
module Core = struct end
include .~(Gen.derive_int "sexp_of_n")   (* still the prelude's Core.Sexp.Atom *)
```

A `Value_ref` names the toplevel wherever it is spliced, even where its name
is shadowed or not in scope, and its type is the toplevel's (generalized
there), as if named by a path there. Whatever made it was visible where the
quote was checked, so it exists by the time a splice can use it; checking it
on demand is subject to the usual rules (eg. a toplevel that needs what the
running splice generates is an error). Toplevels referred to from inside a
quote but not yet checked are refs too (by symbol), so a splice never provides
them.

A ref is a structured declaration name (`Module_path.t` + member name)
together with the *views* it is seen through: the sealed views (`module N :
S = M`, or an alias `module N = M` that a signature describes) its path
crossed, outermost first, each pairing the view's own `Module_path.t` with
its immediate target's `Module_path.t` (transparent aliases followed,
stopping at views). Transparent aliases (`module L = Core.List`) are not
views and are never recorded, so a ref written through a private alias
still names the declaration itself. Rewriting a ref through its views folds
them innermost to outermost, checking prefix containment at each step, so
nested views (a view inside a view, or a view of a module that already
contains a view of a sibling) compose accurately. Spliced syntax is checked
as a path written there would be, through the seals between there and the
declaration (abstract types stay abstract, the signature's modalities apply,
a hidden declaration is unbound, a `let mut` the signature declares `val`
can't be assigned), and through its views: a ref seen through `Outer.B` is
`Outer.B`'s member, with `Outer.B`'s types, constructors and modalities, as
`Outer.B.x` written at the splice would be, whatever other views of the same
module exist. Views apply to every kind of ref: values, constructors,
fields, types, exceptions and offsets, the prelude's included.

Code checked inside a module names that module's members without views.
Views are recorded only statically on ref nodes (from the path the user
wrote), never attached to values at run time. `Stag.Code.erase` emits each
ref with its own static views (without leaking views across unrelated
sub-expressions, such as from an assignment's target into its right-hand
side). When spliced syntax contains a view-less ref to a declaration that a
seal hides at the splice site, it is resolved statically through the view
exposing it if exactly one does; if several views expose it, it is an
ambiguity error (`Ambiguous_view`), never a guess. As a consequence, code
quoted inside a hidden module, obtained through one of two views, and then
erased is rejected as ambiguous when spliced; typed code (`.~q`,
`Stag.Code.run q`) is unaffected because it re-checks from its quote's
viewpoint.

Typed code is encapsulated like a closure: spliced as code (`.~S.q`) or run
(`Stag.Code.run S.q`, including under `-runtime-codegen`), each quote is
re-checked from the viewpoint (module path) where that quote was originally
type-checked, with each ref's own views intact. Code quoted inside a sealed
module sees past that module's seal (so `S.code_mut` may assign `S`'s
private `let mut`, and `S`'s abstract alias types open to their definitions
at `S`'s viewpoint while staying abstract to the caller); code quoted
outside a sealed module still respects its seal (its `@@ read_only` and
`@@ nonportable` modalities, abstract types, nominal view types, and
immutability). Only syntax is checked through the caller's seals: what
`erase` gives, reflection, and generated syntax the caller builds, and the
substitutions a splice supplies.

A local the code embeds (a local function
of the code that made it, used in the quote) has no name where the code is
spliced: `erase` is a runtime error naming it. A splice inside a nested quote
of the code takes its entries from what is in scope where spliced, by name,
as written. `erase` works at run time too; only splicing needs compile time.
Printed (eg. in a message about generated code), a ref is the root path of
its declaration (`.A.helper`, `.Core.Sexp.Atom`, `.raise`, prims by their
public path, `.String.length`), which reads back as the same declaration
wherever it is spliced, even under binders or declarations of its name; a
prelude's declaration whose root module the program shadows has no syntax and
is printed `<prelude.Core.Sexp.Atom>`. Generated code may write root paths
itself too, as names: `Stag.Expr.var ".raise"`, `Stag.Path.Name ".A.M.x"`.

### Running code

```ocaml
Stag.Code.run : <'a @ global 'm>{} -> 'a @ 'n with 'm <= 'n and nonportable <= 'n
```

`run c` evaluates closed code (an empty context: its free variables are all
bound inside it) and returns its value. The code's references to toplevels
are to the running program's own: a mutable global the code assigns is the
program's. Values the code embeds are those it was built with. The code is
inferred anew at the type `run` is used at, as a toplevel splice's code is, so
polymorphic code runs at each type it is used at, and each piece of code
spliced into it at its own instance. Exceptions the code raises escape `run`. In a
toplevel splice, `run` runs at compile time, as the splice does. The result
has the mode the code's type records (see modes.md, Code modes), but is
`nonportable`, and the code's value must be `global`: it runs in a region of
its own.

```ocaml
let power n x =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
let cube = Stag.Code.run .< fun y -> .~(power 3 .< y >.) >.   (* y * (y * (y * 1)) *)
```

The interpreters run code. A compiled program runs it only if built with
`stag compile -runtime-codegen` (or stag-build's `(runtime_codegen)` field;
otherwise compiling one that uses `run` is an error): the binary checks the
code against its embedded program, compiles it with `clang` (which must be on
`PATH` at run time; about 100 ms per new piece of code: running the same
code again at the same `run` reuses it) and loads it, so the code calls
the binary's own functions and reads and writes its globals. Compiled code is
never freed. The compiler is a shared library, `stag_jit_runner.so`, found
through `$STAG_JIT_LIB` or next to the `stag` that built the binary.

## Files

Files are modules, as in OCaml: `foo_bar.stag` is the module `Foo_bar`,
containing the file's declarations. A file name must be a letter followed by
letters, digits, `_` and `'`, then `.stag`. A program is a set of files, and
since toplevels in any module may refer to each other in any order, files may
refer to each other in any order too.

Evaluation: toplevels are evaluated in file order. Files are in dependency
order: a file depends on the files its toplevels refer to at runtime (not
only in the compile-time code of a toplevel splice); strongly connected
components of files come after those they depend on, ties broken by the order
the files are given, and the files of a component are in the order given.
Within a file, toplevels are evaluated top to bottom. A toplevel used before
its turn (eg. by an earlier one, or one in an earlier file of a cycle) is
evaluated on demand at that point, once. Toplevels used by toplevel splices
are evaluated at compile time, once. The exception: if the typechecker abandons
a compile-time evaluation part way (eg. a splice needs a type whose definition
is not yet computed, and is retried later), the toplevel it was evaluating is
evaluated again from the start when next used, so its side effects may repeat.
Prelude toplevels are evaluated on demand only.

Computing a toplevel's value may not need that value: this is checked, not
found when run. A value needs the toplevels it uses, except functions it only
refers to (not calls) and those in closures it only builds or in the code a
quote builds; calling, matching on or passing a toplevel to a function is taken
to need everything that toplevel refers to when run. So `let x = f 1` with `let
f y = x` is rejected (`The value of x may be needed to compute itself: x -> f
-> x`), even if `f` would not read `x`, while `let xs = `Cons (1, fun _ -> xs)`
and recursive functions are fine.

## Expect tests

As OCaml's ppx_expect:

```ocaml
let%expect_test "power" =
  print_int (Int.add 3 2);
  [%expect {| 5 |}]
```

`let%expect_test "name" = e` is a toplevel (in any module) whose body has type
`unit`. `[%expect {|...|}]` (or `[%expect "..."]`, or `[%expect]` for empty)
has type `unit` and is allowed only in a test's body where it runs while the
test runs: at the body's level, so not in a quote's code nor in a toplevel
splice (which runs at compile time), but in a splice within a quote, which runs
when the quote is evaluated (`.<.~([%expect]; .<()>.)>.`).

Tests run only when testing (`stag test`), after the program's toplevels are
evaluated, in order. Each `[%expect]` compares the output printed since the
previous one with its string, both normalized: leading and trailing blank lines
and trailing whitespace removed, and the indentation common to all lines
removed (as a common prefix, so a tab and spaces differ). Output after the last
`[%expect]` must be empty. An `[%expect]` reached more than once is checked
once if its outputs are all the same, and is an error if they differ. A
runtime error fails the test, and stops it; the output since the last
`[%expect]` is shown with it. Mismatches are corrected in a copy of the file:
`{| 5 |}` for one line, otherwise a block indented from the `[%expect]`'s line
by its leading whitespace, and trailing output as a new `[%expect]` after the
test's body (parenthesized if it ends in a `match`). A test's local bindings
are not visible to other tests.

## Benchmarks

As OCaml's ppx_bench:

```ocaml
let%bench "fib" = fib 20                  (* e is evaluated once per iteration *)
let%bench "sort" n in [100; 1000] = sort (random_list n)  (* times random_list too *)
```

`let%bench "name" = e` is a toplevel (in any module) whose body `e` may have
any type; its value is discarded. `let%bench "name" x in [a; b; ...] = e` (at
least one argument, all of one type, written as a list literal) is a bench
per argument, named
`name/A` after the argument's value as printed (`sort/100`, `str/"a"`,
truncated with `...` past 40 characters; compiled, with `stag bench
-compiled`, after its source text), with `x` bound to it in `e` only.
Bodies and arguments are checked at level 0 as toplevel lets are, and like
expect tests are evaluated only when benchmarking (`stag bench`, `stag-build
bench`), after the program's toplevels, each argument just before its bench
runs, and only if that bench is selected. Unparameterised names are unique in
a program; a parameterised bench whose expanded name another has fails. A
runtime error, in the body or an argument, stops its bench and is reported;
the others still run.

## Later

### Declaration splices

Typed declaration quotes (code types of signatures, `<sig ... end>{ctx}`) and
`let module` may come later, beside struct quotes.

### Modalities and code modes

```ocaml
val n : int @@ const      (* modalities on signature items *)
<t @ m>{ctx}              (* code modes *)
```

### Other

- A stag-build library named `core` shadows the prelude's `Core` in the whole
  program, `.Core` included. Derivers living in the prelude's `Core` (eg. a
  `Sexp.derive` in `stdlib/core/sexp_derive.stag`) are unaffected: inside their
  quotes they refer to sibling modules relatively (`Int.to_string`), and the
  code they generate holds refs, so a user's `core` doesn't capture them. Code
  outside `Core` can still not name it then.

`if`, infix operators (`let (+) x y = ...`, OCaml precedences),
interface files.
