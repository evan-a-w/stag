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
    val f : <'a>{..'b} -> <'c -> 'a>{..'d} where ..'b <= {..'d} under [closure]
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
  default %apply.Stag.Sig.const_vals
  val rw : <unit>{x : mut ptr[int] @ local <- global} @ 'm0[<= global] -> <int @ _[>= nonportable gc]>{..'a} @ ('m0 >= gc)
  val write_only : <unit>{x : mut ptr[int] <- regional} @ 'm0 -> <unit>{x : mut ptr[int] <- regional} @ exclave('m0)
  val read_write_poly : <int>{x : mut ptr[int] @ 'm0 <- 'm1} @ 'm2 -> <int>{x : mut ptr[int] @ 'm0 <- 'm1} @ exclave('m2)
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
by `check -modes`, and printed by `print-interface` in `where` clauses, so the
interface printed seals its implementation:

  $ cat > if_assigned.stag <<'X'
  > let use c = .< let mut x = Ptr.make 0 in let g _ = .~c in g () >.
  > let use_reg c = .< let mut x = stack_ (Ptr.make 0) in region_ (.~c); x.* >.
  > let wrap c = .< let g _ = .~c in g () >.
  > X
  $ stag check -modes if_assigned.stag
  module If_assigned : sig
    val use : <'a @ 'm0>{g?'b : immut (unit @ _ -> 'a @ 'm1) @ 'm2; x?'c : mut?'d ptr[int @@ 'm3] @ 'm4 <- 'm5; ..'e} @ 'm6 -> <'a @ 'm7>{..'f} @ 'm8 where 'd => assign(x : ptr[int @@ 'm3] @ 'm5 <= 'm10 under [closure 'm9]), ..'e <= {..'f} except [g; x] under [closure 'm9] with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= regional and nonportable <= 'm1 and 'm1 <= 'm7 and nonportable <= 'm2 and nonportable <= 'm4 and 'm6 <= 'm8 and 'm6 <= global and gc <= 'm8 and nonportable gc <= 'm10 and provenance('m10) <= provenance('m4) and meet(locality('m10), regional) <= locality('m4) and access('m10) <= access('m4) and ownership('m10) <= ownership('m4) and 'm10 <= 'm9 and meet(locality('m9), regional) <= locality('m2)
    val use_reg : <'a @ 'm0>{x?'b : mut?'c ptr[int @@ 'm1] @ 'm2 <- 'm3; ..'d} @ 'm4 -> <int @ 'm5>{..'e} @ 'm6 where 'c => assign(x : ptr[int @@ 'm1] @ 'm3 <= 'm7 under [region]), ..'d <= {..'e} except [x] under [region] with 'm0 <= regional and 'm1 <= 'm5 and regional nonportable <= 'm2 and 'm4 <= 'm6 and 'm4 <= global and nonportable <= 'm5 and gc <= 'm6 and local nonportable gc <= 'm7 and provenance('m7) <= provenance('m2) and access('m7) <= access('m2) and ownership('m7) <= ownership('m2)
    val wrap : <'a @ 'm0>{g?'b : immut (unit @ _ -> 'a @ 'm1) @ 'm2; ..'c} @ 'm3 -> <'a @ 'm4>{..'d} @ 'm5 where ..'c <= {..'d} except [g] under [closure 'm6] with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= regional and nonportable <= 'm1 and 'm1 <= 'm4 and nonportable <= 'm2 and 'm3 <= 'm5 and 'm3 <= global and gc <= 'm5 and nonportable gc <= 'm6 and meet(locality('m6), regional) <= locality('m2)
  end
  $ stag print-interface if_assigned.stag
  default %apply.Stag.Sig.const_vals
  val use : <'a @ 'm0[<= regional]>{g?'b : immut (unit @ _ -> 'a @ 'm1[>= nonportable, >= 'm0]) @ 'm2[>= nonportable]; x?'c : mut?'d ptr[int @@ 'm3] @ 'm4[>= nonportable] <- 'm5; ..'e} @ 'm6[<= global] -> <'a @ _[>= 'm1]>{..'f} @ ('m6 >= gc) where 'd => assign(x : ptr[int @@ 'm3] @ 'm5 <= 'm8 under [closure 'm7]), ..'e <= {..'f} except [g; x] under [closure 'm7] with release(locality('m0)) <= locality('m1) and nonportable gc <= 'm8 and provenance('m8) <= provenance('m4) and meet(locality('m8), regional) <= locality('m4) and access('m8) <= access('m4) and ownership('m8) <= ownership('m4) and 'm8 <= 'm7 and meet(locality('m7), regional) <= locality('m2)
  val use_reg : <'a @ _[<= regional]>{x?'b : mut?'c ptr[int @@ 'm0] @ 'm1[>= regional nonportable] <- 'm2; ..'d} @ 'm3[<= global] -> <int @ _[>= nonportable, >= 'm0]>{..'e} @ ('m3 >= gc) where 'c => assign(x : ptr[int @@ 'm0] @ 'm2 <= 'm4 under [region]), ..'d <= {..'e} except [x] under [region] with local nonportable gc <= 'm4 and provenance('m4) <= provenance('m1) and access('m4) <= access('m1) and ownership('m4) <= ownership('m1)
  val wrap : <'a @ 'm0[<= regional]>{g?'b : immut (unit @ _ -> 'a @ 'm1[>= nonportable, >= 'm0]) @ 'm2[>= nonportable]; ..'c} @ 'm3[<= global] -> <'a @ _[>= 'm1]>{..'d} @ ('m3 >= gc) where ..'c <= {..'d} except [g] under [closure 'm4] with release(locality('m0)) <= locality('m1) and nonportable gc <= 'm4 and meet(locality('m4), regional) <= locality('m2)
  $ printf '[%%%%generated]\n' > if_assigned.stagi
  $ stag check if_assigned.stag
  --- if_assigned.stagi
  +++ if_assigned.stagi.corrected
  @@ -1,1 +1,5 @@
  -[%%generated]
  +[%%generated
  +  val use : <'a @ 'm0[<= regional]>{g?'b : immut (unit @ _ -> 'a @ 'm1[>= nonportable, >= 'm0]) @ 'm2[>= nonportable]; x?'c : mut?'d ptr[int @@ 'm3] @ 'm4[>= nonportable] <- 'm5; ..'e} @ 'm6[<= global] -> <'a @ _[>= 'm1]>{..'f} @ ('m6 >= gc) @@ const where 'd => assign(x : ptr[int @@ 'm3] @ 'm5 <= 'm8 under [closure 'm7]), ..'e <= {..'f} except [g; x] under [closure 'm7] with release(locality('m0)) <= locality('m1) and nonportable gc <= 'm8 and provenance('m8) <= provenance('m4) and meet(locality('m8), regional) <= locality('m4) and access('m8) <= access('m4) and ownership('m8) <= ownership('m4) and 'm8 <= 'm7 and meet(locality('m7), regional) <= locality('m2)
  +  val use_reg : <'a @ _[<= regional]>{x?'b : mut?'c ptr[int @@ 'm0] @ 'm1[>= regional nonportable] <- 'm2; ..'d} @ 'm3[<= global] -> <int @ _[>= nonportable, >= 'm0]>{..'e} @ ('m3 >= gc) @@ const where 'c => assign(x : ptr[int @@ 'm0] @ 'm2 <= 'm4 under [region]), ..'d <= {..'e} except [x] under [region] with local nonportable gc <= 'm4 and provenance('m4) <= provenance('m1) and access('m4) <= access('m1) and ownership('m4) <= ownership('m1)
  +  val wrap : <'a @ 'm0[<= regional]>{g?'b : immut (unit @ _ -> 'a @ 'm1[>= nonportable, >= 'm0]) @ 'm2[>= nonportable]; ..'c} @ 'm3[<= global] -> <'a @ _[>= 'm1]>{..'d} @ ('m3 >= gc) @@ const where ..'c <= {..'d} except [g] under [closure 'm4] with release(locality('m0)) <= locality('m1) and nonportable gc <= 'm4 and meet(locality('m4), regional) <= locality('m2)
  +]
  File "if_assigned.stagi", line 1, characters 0-13:
  1 | [%%generated]
      ^^^^^^^^^^^^^
  Error: This [%%generated] block is out of date: its correction is written to the .corrected file
  [1]
  $ stag print-interface if_assigned.stag > if_assigned.stagi && stag check if_assigned.stag > /dev/null && echo sealed
  sealed
