Interfaces carry exact modes: print-interface prints mode variables, `with`
constraints and values' modalities, and the printed interface seals the file
at exactly its inferred modes.

  $ cat > a.stag <<'X'
  > type cell['a, 'p : mode] = {v : ptr['a @@ 'p]}
  > type r2 = {s : string @@ gc; t : string}
  > type f = {run : int -> int @@ portable}
  > let id (x : string @ 'm) : string @ 'm = x
  > let stage_only (x : string @ 'm) : string @ 'n with stage('m) <= stage('n) = x
  > let get (c : cell['a, 'p]) = c.v.*
  > let make_cell (x : string) = {v = Ptr.make x}
  > let deref (p : ptr[string]) = p.*
  > let boxed (s : string) = Box.make s
  > let unbox (b : box[string]) = b.*
  > let field (r : r2) = r.s
  > let borrow (x @ local) = x
  > let run (f : f) (n : int) = f.run n
  > let compose f g x = f (g x)
  > let mut count = 0
  > external ext : int -> int = "ext"
  > let k @ const = 3
  > let portable_s @ portable = "x"
  > X
  $ stag print-interface a.stag > a.stagi
  $ cat a.stagi
  type cell['a, 'm0 : mode] = { v : ptr['a @@ 'm0] }
  type r2 = { s : string @@ gc; t : string }
  type f = { run : (int -> int) @@ portable }
  val id : string @ 'm0 -> string @ 'm0 @@ const with release(locality('m0)) <= locality('m0)
  val stage_only : string @ 'm0 -> string @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
  val get : cell['a, 'm1] @ 'm0 -> 'a @ 'm2 @@ const with access('m0) <= access('m2) and 'm1 <= 'm2
  val make_cell : string @ 'm0 -> cell[string, 'm2] @ 'm1 @@ const with 'm0 <= 'm2 and 'm0 <= global and portable <= 'm2 and nonportable gc <= 'm1
  val deref : ptr[string] @ _ -> string @ 'm0 @@ const with nonportable gc <= 'm0
  val boxed : string @ 'm0 -> box[string] @ 'm1 @@ const with 'm0 <= 'm1 and 'm0 <= global and gc <= 'm1
  val unbox : box[string] @ 'm0 -> string @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
  val field : r2 @ 'm0 -> string @ 'm1 @@ const with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
  val borrow : 'a @ 'm0 -> 'a @ 'm1 @@ const with local <= 'm0 and 'm0 <= 'm1
  val run : f @ 'm0 -> (int -> int) @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
  val compose : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> (('c @ 'm5 -> 'a @ 'm6) @ 'm4 -> ('c @ 'm8 -> 'b @ 'm9) @ 'm7) @ 'm3 @@ const with 'm0 <= 'm7 and release(locality('m0)) <= locality('m7) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm2 <= 'm9 and 'm4 <= 'm7 and release(locality('m4)) <= locality('m7) and portable <= 'm5 and 'm6 <= 'm1 and 'm6 <= regional and stage('m8) <= stage('m5) and provenance('m8) <= provenance('m5) and meet(locality('m8), regional) <= locality('m5) and access('m8) <= access('m5) and gc <= 'm7 and gc <= 'm3
  val mut count : int @@ static
  val ext : int -> int @@ const
  val k : int @@ const
  val portable_s : string @@ portable static
  $ stag check -modes a.stag
  module A : sig
    type cell['a, 'm0 : mode] = { v : ptr['a @@ 'm0] }
    type r2 = { s : string @@ gc; t : string }
    type f = { run : (int @ '_m0 -> int @ '_m1) @@ portable }
    val id : string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0)
    val stage_only : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val get : cell['a, 'm1] @ 'm0 -> 'a @ 'm2 with access('m0) <= access('m2) and 'm1 <= 'm2
    val make_cell : string @ 'm0 -> cell[string, 'm2] @ 'm1 with 'm0 <= 'm2 and 'm0 <= global and portable <= 'm2 and nonportable gc <= 'm1
    val deref : ptr[string] @ _ -> string @ 'm0 with nonportable gc <= 'm0
    val boxed : string @ 'm0 -> box[string] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global and gc <= 'm1
    val unbox : box[string] @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val field : r2 @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
    val borrow : 'a @ 'm0 -> 'a @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    val run : f @ 'm0 -> (int -> int) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val compose : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> (('c @ 'm5 -> 'a @ 'm6) @ 'm4 -> ('c @ 'm8 -> 'b @ 'm9) @ 'm7) @ 'm3 with 'm0 <= 'm7 and release(locality('m0)) <= locality('m7) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm2 <= 'm9 and 'm4 <= 'm7 and release(locality('m4)) <= locality('m7) and portable <= 'm5 and 'm6 <= 'm1 and 'm6 <= regional and stage('m8) <= stage('m5) and provenance('m8) <= provenance('m5) and meet(locality('m8), regional) <= locality('m5) and access('m8) <= access('m5) and gc <= 'm7 and gc <= 'm3
    val mut count : int
    val ext : int -> int
    val k : int
    val portable_s : string
  end

The printed interface is its own correction, as a [%%generated] block too.

  $ stag print-interface -corrected a.stag | diff a.stagi -
  $ printf '[%%%%generated]\n' > a.stagi
  $ stag print-interface -corrected a.stag > a.stagi.corrected
  $ mv a.stagi.corrected a.stagi
  $ stag check a.stag > /dev/null
  $ stag print-interface -corrected a.stag | diff a.stagi -

Uses from outside get the interface's modes: `id` keeps a local argument
local, `stage_only` relates only stages, a `const` value is usable at
`const`, and `field` meets the provenance with the field's `gc`.

  $ cat > b.stag <<'X'
  > let keep_local (s @ local) = exclave_ A.id s
  > let c @ const = A.k
  > let field_of (r : A.r2) = A.field r
  > let in_quote = .< A.k >.
  > X
  $ stag check -modes a.stag b.stag | sed -n '/^module B/,$p'
  module B : sig
    val keep_local : string @ 'm0 -> string @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    val c : int
    val field_of : A.r2 @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
    val in_quote : <int @ _>{..'a}
  end
  $ cat > c.stag <<'X'
  > let escape (s @ local) = let r @ global = A.id s in r
  > let not_const @ const = A.portable_s
  > X
  $ stag check a.stag c.stag
  File "c.stag", line 1, characters 33-39:
  1 | let escape (s @ local) = let r @ global = A.id s in r
                                       ^^^^^^
  Error: This is local, because it is annotated local (at c.stag:1:16-21), then s is passed to the function (at c.stag:1:25-53), then s is used (at c.stag:1:47-48), then its type turned out to be string, which has pointers, then it is passed to a function (at c.stag:1:42-48), then it is annotated release(locality('m0)) <= locality('m0) (at a.stagi:5:71-92), then the function returns it (at c.stag:1:42-48), then it is bound by an annotated let (at c.stag:1:33-39), but must be at most global, because it is annotated global (at c.stag:1:33-39)
  File "c.stag", line 2, characters 24-36:
  2 | let not_const @ const = A.portable_s
                              ^^^^^^^^^^^^
  Error: This is portable, because the signature gives A.portable_s mode portable (at a.stagi:19:29-44), then A.portable_s is used (at c.stag:2:24-36), but must be at most const, because it is annotated const (at c.stag:2:16-21), then it is bound by an annotated let (at c.stag:2:16-21)
  [1]

Sealing checks the implementation's modes against the interface's: a value
whose modes are less general than the interface's is an error, whether a side
is fixed (`only_global`) or two sides the interface leaves unrelated are
related (`related`, `stage_only`); a more general one is fine (`poly`). A
value's modality must hold of it.

  $ cat > e.stag <<'X'
  > let only_global (x : string @ global) : string @ global = x
  > let related (x : string @ 'm) : string @ 'm = x
  > let stage_only (x : string @ 'm) : string @ 'n with stage('m) <= stage('n) = x
  > let poly (x : string @ 'm) : string @ 'm = x
  > let nonconst = Ptr.make 1
  > X
  $ cat > e.stagi <<'X'
  > val only_global : string @ 'm -> string @ 'm
  > val related : string @ 'm -> string @ 'n
  > val stage_only : string @ 'm -> string @ 'n with stage('m) <= stage('n)
  > val poly : string @ local -> string @ local
  > val nonconst : ptr[int] @@ const
  > X
  $ stag check e.stag
  File "e.stagi", line 1, characters 0-44:
  1 | val only_global : string @ 'm -> string @ 'm
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value only_global has type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and 'm0 <= global and 'm1 <= global, which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
  File "e.stag", line 1, characters 0-59:
  1 | let only_global (x : string @ global) : string @ global = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  File "e.stagi", line 2, characters 0-40:
  2 | val related : string @ 'm -> string @ 'n
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value related has type string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0), which is not as general as the type string @ 'm0 -> string @ 'm1 of the signature
  File "e.stag", line 2, characters 0-47:
  2 | let related (x : string @ 'm) : string @ 'm = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  File "e.stagi", line 3, characters 0-71:
  3 | val stage_only : string @ 'm -> string @ 'n with stage('m) <= stage('n)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value stage_only has type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1), which is not as general as the type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) of the signature
  File "e.stag", line 3, characters 0-78:
  3 | let stage_only (x : string @ 'm) : string @ 'n with stage('m) <= stage('n) = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  File "e.stagi", line 5, characters 27-32:
  5 | val nonconst : ptr[int] @@ const
                                 ^^^^^
  Error: This is nonportable, because Ptr.make allocates it at run time, then the function returns it (at e.stag:5:15-25), then E.nonconst is used (at e.stagi:5:0-32), but must be at most const, because the signature gives nonconst mode const (the value's mode needs no modality) (at e.stagi:5:27-32)
  File "e.stagi", line 5, characters 27-32:
  5 | val nonconst : ptr[int] @@ const
                                 ^^^^^
  Error: This is gc, because Ptr.make allocates it at run time, then the function returns it (at e.stag:5:15-25), then E.nonconst is used (at e.stagi:5:0-32), but must be at most static, because the signature gives nonconst mode static (the value's mode needs no modality) (at e.stagi:5:27-32)
  [1]

Constraints are read as an annotation's, and a value's modality can't be a
variable.

  $ cat > e.stagi <<'X'
  > val related : string @ 'm -> string @ 'n with stage('m) <= locality('n)
  > X
  $ stag check e.stag
  File "e.stagi", line 1, characters 46-71:
  1 | val related : string @ 'm -> string @ 'n with stage('m) <= locality('n)
                                                    ^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The sides of `<=` are on different axes, stage and locality
  [1]
  $ cat > e.stagi <<'X'
  > val poly : string @ local -> string @ local @@ 'v
  > X
  $ stag check e.stag
  File "e.stagi", line 1, characters 47-49:
  1 | val poly : string @ local -> string @ local @@ 'v
                                                     ^^
  Error: This mode is invalid: a signature item's modality can't be a variable
  [1]

A `val` written with the type a function is annotated with may still be more
general than the function: returning `x` relates the result's locality to
the argument's by `release` (a regional argument is local once returned), so
`string @ 'm -> string @ 'm` claims too much.

  $ cat > e.stagi <<'X'
  > val poly : string @ 'm -> string @ 'm
  > X
  $ stag check e.stag
  File "e.stagi", line 1, characters 0-37:
  1 | val poly : string @ 'm -> string @ 'm
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value poly has type string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0), which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
  File "e.stag", line 4, characters 0-44:
  4 | let poly (x : string @ 'm) : string @ 'm = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  [1]
  $ cat > e.stagi <<'X'
  > val poly : string @ 'm -> string @ 'm with release(locality('m)) <= locality('m)
  > X
  $ stag check e.stag
  module E : sig
    val poly : string -> string
  end

A side of a type crossing every mode axis is printed without its unconstrained
mode: as the default, it reads back as general. Uses from outside pass it a
local argument and take its result at portable, with or without the interface.

  $ cat > g.stag <<'X'
  > let double (x : int) = Int.add x x
  > let boxed (x : int) = Box.make x
  > X
  $ stag print-interface g.stag | tee g.stagi
  val double : int -> int @@ const
  val boxed : int -> box[int] @ 'm0 @@ const with gc <= 'm0
  $ cat > h.stag <<'X'
  > let local_arg (x @ local) = G.double x
  > let p @ portable = G.double 1
  > X
  $ stag check g.stag h.stag | sed -n '/^module H/,$p'
  module H : sig
    val local_arg : int @ local -> int
    val p : int
  end
  $ stag print-interface -corrected g.stag | diff g.stagi -

A signature leaving out a mode constraint of its implementation is rejected,
showing the implementation's modes with their `with` clause to copy.

  $ cat > p.stag <<'X'
  > let poly (x : string) = x
  > X
  $ cat > p.stagi <<'X'
  > val poly : string @ 'm -> string @ 'm
  > X
  $ stag check p.stag
  File "p.stagi", line 1, characters 0-37:
  1 | val poly : string @ 'm -> string @ 'm
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: The value poly has type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1), which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
  File "p.stag", line 1, characters 0-25:
  1 | let poly (x : string) = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^
  Note: The module defines it here
  [1]

Round-trip property: print-interface followed by check succeeds for meets
through internal cells (S1.1), fixed lower-rank mutables (S1.2), code modes
without a portable floor (S1.3), and a variety of mode-polymorphic programs.

  $ cat > rt_s1_1.stag <<'X'
  > let read pair = match pair with | (p, o) -> (Ptr.at p o).*
  > X
  $ stag print-interface rt_s1_1.stag > rt_s1_1.stagi
  $ stag check rt_s1_1.stag > /dev/null
  $ cat > rt_s1_2.stag <<'X'
  > let mut x @ global nonportable gc = "a"
  > let f (s : string @ 'm) = match true with | true -> exclave_ s | false -> x
  > X
  $ stag print-interface rt_s1_2.stag > rt_s1_2.stagi
  $ stag check rt_s1_2.stag > /dev/null
  $ cat > rt_s1_3.stag <<'X'
  > let f _ = .< (fun x -> x) "hi" >.
  > X
  $ stag print-interface rt_s1_3.stag > rt_s1_3.stagi
  $ stag check rt_s1_3.stag > /dev/null
  $ cat > rt_many.stag <<'X'
  > type r = { a : string @@ gc; b : ptr[int] }
  > let mut g @ global nonportable gc = "g"
  > let id x = x
  > let apply f x = f x
  > let compose f g x = f (g x)
  > let deref_at p o = (Ptr.at p o).*
  > let comp_off o1 o2 = Offset.compose o1 o2
  > let code_id _ = .< fun x -> x >.
  > let code_app _ = .< (fun x -> x) "s" >.
  > let code_poly (f : (unit -> ptr[int] @ 'm) @ portable) = .< f () >.
  > let pick (s : string @ 'm) b = match b with | true -> exclave_ s | false -> g
  > let ro_read (p : ptr[int] @ read_only) = p.*
  > let ctx_write = .< forget x in x.* <- 42 >.
  > let ctx_read = .< forget x in x.* >.
  > let ctx_id = .< forget x in x >.
  > let ctx_assign_local = .< forget x in x <- stack_ (Ptr.make 1) >.
  > let ctx_arrow = .< forget f in f 1 >.
  > let wildcard_closed (c : <int>{}) = .< fun _ -> .~c >.
  > let wildcard_splice = .< fun _ -> .~(.< 1 >.) >.
  > let wildcard_let = .< let _ = 1 in forget x in x >.
  > X
  $ stag print-interface rt_many.stag > rt_many.stagi
  $ stag check rt_many.stag > /dev/null

Wildcard binders never produce context-row labels (even with open contexts):

  $ cat > wild_open.stag <<'X'
  > let f c = .< fun _ -> .~c >.
  > let g c = .< let _ = 1 in .~c >.
  > let h c = .< let mut _ = 1 in .~c >.
  > let k c = .< match 1 with | _ -> .~c >.
  > X
  $ stag check wild_open.stag
  module Wild_open : sig
    val f : <'a>{..'b} -> <'c -> 'a>{..'d} where ..'b <= {..'d}
    val g : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
    val h : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
    val k : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
  end

Context entries have separate read (`@ r`) and write (`<- w`) modes:

  $ cat > entry_modes.stag <<'X'
  > let rw (c : <unit>{x : mut ptr[int] @ local <- global}) =
  >   .< let mut x = stack_ (Ptr.make 0) in .~c; x.* >.
  > let write_only (c : <unit>{x : mut ptr[int] <- regional}) = c
  > let read_write_poly (c : <int>{x : mut ptr[int] @ 'r <- 'w}) = c
  > X
  $ stag print-interface entry_modes.stag > entry_modes.stagi
  $ cat entry_modes.stagi
  val rw : <unit>{x : mut ptr[int] @ local <- global} @ 'm0 -> <int @ 'm2>{..'a} @ 'm1 @@ const with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and 'm0 <= global and nonportable gc <= 'm2 and gc <= 'm1
  val write_only : <unit>{x : mut ptr[int] <- regional} @ 'm0 -> <unit>{x : mut ptr[int] <- regional} @ 'm1 @@ const with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1)
  val read_write_poly : <int>{x : mut ptr[int] @ 'm1 <- 'm2} @ 'm0 -> <int>{x : mut ptr[int] @ 'm1 <- 'm2} @ 'm3 @@ const with stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and release(locality('m0)) <= locality('m3)
  $ stag check entry_modes.stag > /dev/null
  $ cat > bad_write_local.stag <<'X'
  > let f (c : <unit>{x : mut ptr[int] <- local}) =
  >   .< let mut x = Ptr.make 0 in .~c; x.* >.
  > X
  $ stag check bad_write_local.stag
  File "bad_write_local.stag", line 2, characters 31-34:
  2 |   .< let mut x = Ptr.make 0 in .~c; x.* >.
                                     ^^^
  Error: This is local, because it is annotated local (at bad_write_local.stag:1:38-43), then it is assigned to x (at bad_write_local.stag:2:31-34), but must be at most global, because its type is written without a mode (at bad_write_local.stag:1:26-34), then x is used (at bad_write_local.stag:2:31-34)
  [1]
  $ cat > bad_immut_write.stag <<'X'
  > let f (c : <unit>{x : immut int <- local}) = c
  > X
  $ stag check bad_immut_write.stag
  File "bad_immut_write.stag", line 1, characters 32-34:
  1 | let f (c : <unit>{x : immut int <- local}) = c
                                      ^^
  Error: An `immut` context entry is never assigned, so has no write mode `<- ...`
  [1]

Presence-guarded `If_assigned` constraints and row-bound lock chains are shown
by `check -modes`, and `print-interface` fails loudly rather than printing a
weaker type:

  $ cat > if_assigned.stag <<'X'
  > let use c = .< let mut x = Ptr.make 0 in let g _ = .~c in g () >.
  > let use_reg c = .< let mut x = stack_ (Ptr.make 0) in region_ (.~c); x.* >.
  > let wrap c = .< let g _ = .~c in g () >.
  > X
  $ stag check -modes if_assigned.stag
  module If_assigned : sig
    val use : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; x?'c : mut?'d ptr[int @@ 'm6] @ 'm4 <- 'm5; ..'e} @ 'm0 -> <'a @ 'm8>{..'f} @ 'm7 where 'd => assign(x : ptr[int @@ 'm6] @ 'm5 <= 'm10 under [closure 'm9]), ..'e <= {..'f} except [g; x] under [closure 'm9] with 'm0 <= 'm7 and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm8 and nonportable <= 'm4 and gc <= 'm7 and nonportable gc <= 'm10 and provenance('m10) <= provenance('m4) and meet(locality('m10), regional) <= locality('m4) and access('m10) <= access('m4) and 'm10 <= 'm9 and meet(locality('m9), regional) <= locality('m2)
    val use_reg : <'a @ 'm1>{x?'b : mut?'c ptr[int @@ 'm4] @ 'm2 <- 'm3; ..'d} @ 'm0 -> <int @ 'm6>{..'e} @ 'm5 where 'c => assign(x : ptr[int @@ 'm4] @ 'm3 <= 'm7 under [region]), ..'d <= {..'e} except [x] under [region] with 'm0 <= 'm5 and 'm0 <= global and 'm1 <= regional and regional nonportable <= 'm2 and 'm4 <= 'm6 and nonportable <= 'm6 and gc <= 'm5 and local nonportable gc <= 'm7 and provenance('m7) <= provenance('m2) and access('m7) <= access('m2)
    val wrap : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm5>{..'d} @ 'm4 where ..'c <= {..'d} except [g] under [closure 'm6] with 'm0 <= 'm4 and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm5 and gc <= 'm4 and nonportable gc <= 'm6 and meet(locality('m6), regional) <= locality('m2)
  end
  $ stag print-interface if_assigned.stag
  Error: cannot print interface for use: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val use : <'a @ 'm1>{g?'b : immut (unit -> 'a @ 'm3) @ 'm2; x?'c : mut?'d ptr[int @@ 'm6] @ 'm4 <- 'm5; ..'e} @ 'm0 -> <'a @ 'm8>{..'f} @ 'm7 @@ const where 'd => assign(x : ptr[int @@ 'm6] @ 'm5 <= 'm10 under [closure 'm9]), ..'e <= {..'f} except [g; x] under [closure 'm9] with stage('m0) <= stage('m7) and provenance('m0) <= provenance('m7) and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm8 and nonportable <= 'm4 and gc <= 'm7 and nonportable gc <= 'm10 and provenance('m10) <= provenance('m4) and meet(locality('m10), regional) <= locality('m4) and access('m10) <= access('m4) and 'm10 <= 'm9 and meet(locality('m9), regional) <= locality('m2))
  Error: cannot print interface for use_reg: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val use_reg : <'a @ 'm1>{x?'b : mut?'c ptr[int @@ 'm4] @ 'm2 <- 'm3; ..'d} @ 'm0 -> <int @ 'm6>{..'e} @ 'm5 @@ const where 'c => assign(x : ptr[int @@ 'm4] @ 'm3 <= 'm7 under [region]), ..'d <= {..'e} except [x] under [region] with stage('m0) <= stage('m5) and provenance('m0) <= provenance('m5) and 'm0 <= global and 'm1 <= regional and regional nonportable <= 'm2 and 'm4 <= 'm6 and nonportable <= 'm6 and gc <= 'm5 and local nonportable gc <= 'm7 and provenance('m7) <= provenance('m2) and access('m7) <= access('m2))
  Error: cannot print interface for wrap: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val wrap : <'a @ 'm1>{g?'b : immut (unit -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm5>{..'d} @ 'm4 @@ const where ..'c <= {..'d} except [g] under [closure 'm6] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm5 and gc <= 'm4 and nonportable gc <= 'm6 and meet(locality('m6), regional) <= locality('m2))
  [1]
  $ printf '[%%%%generated]\n' > if_assigned.stagi
  $ stag check if_assigned.stag
  File "if_assigned.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: cannot print interface for use: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val use : <'a @ 'm1>{g?'b : immut (unit -> 'a @ 'm3) @ 'm2; x?'c : mut?'d ptr[int @@ 'm6] @ 'm4 <- 'm5; ..'e} @ 'm0 -> <'a @ 'm8>{..'f} @ 'm7 @@ const where 'd => assign(x : ptr[int @@ 'm6] @ 'm5 <= 'm10 under [closure 'm9]), ..'e <= {..'f} except [g; x] under [closure 'm9] with stage('m0) <= stage('m7) and provenance('m0) <= provenance('m7) and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm8 and nonportable <= 'm4 and gc <= 'm7 and nonportable gc <= 'm10 and provenance('m10) <= provenance('m4) and meet(locality('m10), regional) <= locality('m4) and access('m10) <= access('m4) and 'm10 <= 'm9 and meet(locality('m9), regional) <= locality('m2))
  File "if_assigned.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: cannot print interface for use_reg: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val use_reg : <'a @ 'm1>{x?'b : mut?'c ptr[int @@ 'm4] @ 'm2 <- 'm3; ..'d} @ 'm0 -> <int @ 'm6>{..'e} @ 'm5 @@ const where 'c => assign(x : ptr[int @@ 'm4] @ 'm3 <= 'm7 under [region]), ..'d <= {..'e} except [x] under [region] with stage('m0) <= stage('m5) and provenance('m0) <= provenance('m5) and 'm0 <= global and 'm1 <= regional and regional nonportable <= 'm2 and 'm4 <= 'm6 and nonportable <= 'm6 and gc <= 'm5 and local nonportable gc <= 'm7 and provenance('m7) <= provenance('m2) and access('m7) <= access('m2))
  File "if_assigned.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: cannot print interface for wrap: its type has presence-guarded or row-bound constraints with no .stagi syntax yet (val wrap : <'a @ 'm1>{g?'b : immut (unit -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm5>{..'d} @ 'm4 @@ const where ..'c <= {..'d} except [g] under [closure 'm6] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm5 and gc <= 'm4 and nonportable gc <= 'm6 and meet(locality('m6), regional) <= locality('m2))
  [1]
