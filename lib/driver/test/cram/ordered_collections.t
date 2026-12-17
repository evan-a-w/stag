An empty binding cannot be introduced through the ordered map API.

  $ echo 'let invalid (m : Core.Multimap.t[int, int]) = Core.Ordered_map.add m 1 []' > invalid.stag
  $ stag check invalid.stag 2>&1 | grep '^Error:'
  Error: This expression has type Core.Multimap.t[int, int] but an expression was expected of type Core.Ordered_map.t['_a, '_b]

  $ cat > ordered_collections.stag <<'EOF'
  > let values xs =
  >   print_endline (Core.String.concat "," (Core.List.map Core.Int.to_string xs))
  > let number n = print_endline (Core.Int.to_string n)
  > let flag (b : bool) = print_endline (show b)
  > let custom =
  >   let by_abs x y = Core.Int.compare (Core.Int.abs x) (Core.Int.abs y) in
  >   let a = Core.Set.singleton (Core.Int.neg 1) in
  >   let b = Core.Set.add (Core.Set.empty_with by_abs) 1 in
  >   flag (Core.Set.subset a b);
  >   values (Core.Set.to_list (Core.Set.diff a b));
  >   values (Core.Set.to_list (Core.Set.inter b a));
  >   number (Core.Set.cardinal (Core.Set.union a b));
  >   let key = Core.String.make 512 'x' in
  >   let t = Core.Trie.add Core.Trie.empty key 1 in
  >   flag (Core.Trie.mem t key);
  >   flag (Core.Trie.is_empty (Core.Trie.remove t key))
  > let copies =
  >   let s = Core.Set.singleton 12 in
  >   values (Core.Set.to_list (copy s));
  >   let m = Core.Multimap.add (Core.Multimap.empty ()) 3 8 in
  >   values (Core.Multimap.find (copy m) 3);
  >   let a = Core.Bitset.create 10 in
  >   let b = copy a in
  >   Core.Bitset.add b 4;
  >   flag (Core.Bitset.mem a 4);
  >   let t = Core.Union_find.create 2 in
  >   flag (Core.Union_find.union (copy t) 0 1);
  >   flag (Core.Union_find.same t 0 1)
  > let sets =
  >   let a = Core.Set.of_list [3; 1; 2; 3] in
  >   let b = Core.Set.add (Core.Set.singleton 4) 2 in
  >   values (Core.Set.to_list (Core.Set.union a b));
  >   values (Core.Set.to_list (Core.Set.inter a b));
  >   values (Core.Set.to_list (Core.Set.diff a b));
  >   values (Core.Set.to_list (Core.Set.remove a 2));
  >   values (Core.Set.to_list a);
  >   flag (Core.Set.subset b a)
  > let maps =
  >   let a = Core.Ordered_map.of_list [(2, 3); (1, 2); (2, 4)] in
  >   let b = Core.Ordered_map.add (Core.Ordered_map.empty ()) 2 10 in
  >   let c = Core.Ordered_map.union (fun _ x y -> Some (Core.Int.add x y)) a b in
  >   Core.Ordered_map.iter (fun k v -> values [k; v]) c;
  >   let m = Core.Multimap.add (Core.Multimap.empty ()) "x" 1 in
  >   let m2 = Core.Multimap.add m "x" 2 in
  >   values (Core.Multimap.find m2 "x");
  >   values (Core.Multimap.find m "x");
  >   flag (Core.Multimap.is_empty (Core.Multimap.remove m2 "x"))
  > let classes =
  >   let t = Core.Union_find.create 4 in
  >   flag (Core.Union_find.union t 0 1);
  >   flag (Core.Union_find.union t 2 3);
  >   flag (Core.Union_find.union t 3 0);
  >   flag (Core.Union_find.union t 1 2);
  >   number (Core.Union_find.size t 1);
  >   flag (Core.Union_find.same t 0 (Core.Union_find.add t));
  >   values (Array.to_list (Core.Union_find.representatives t))
  > let bits =
  >   let a = Core.Bitset.create 130 in
  >   Core.List.iter (Core.Bitset.add a) [0; 63; 64; 127; 129; 63];
  >   let b = Core.Bitset.copy a in
  >   Core.Bitset.remove b 63;
  >   Core.Bitset.add b 128;
  >   values (Core.Bitset.to_list (Core.Bitset.diff a b));
  >   values (Core.Bitset.to_list (Core.Bitset.inter a b));
  >   values (Core.Bitset.to_list (Core.Bitset.union a b));
  >   number (Core.Bitset.cardinal a);
  >   number (Core.Bitset.cardinal (Core.Bitset.create 0))
  > let prefixes =
  >   let root = Core.Trie.add Core.Trie.empty "" 0 in
  >   let a = Core.Trie.add root "let" 1 in
  >   let b = Core.Trie.add a "letter" 2 in
  >   let c = Core.Trie.remove b "let" in
  >   let prefix t s =
  >     match Core.Trie.longest_prefix t s with
  >     | Some (n, v) -> values [n; v]
  >     | None -> print_endline "none"
  >   in
  >   prefix a "letter";
  >   prefix b "letters";
  >   prefix c "let";
  >   flag (Core.Trie.mem (Core.Trie.subtrie c "let") "ter");
  >   flag (Core.Trie.is_empty (Core.Trie.remove root ""))
  > let sequences =
  >   let s = Core.Seq.unfold (fun i -> Some (i, Core.Int.succ i)) 0 in
  >   let even = Core.Seq.filter (fun i -> Core.Int.equal (Core.Int.rem i 2) 0) s in
  >   values (Core.Seq.to_list (Core.Seq.take 4 (Core.Seq.map Core.Int.succ even)));
  >   let xs = Core.Nonempty_list.cons 1 (Core.Nonempty_list.create 2 [3; 4]) in
  >   number (Core.Nonempty_list.reduce Core.Int.add xs);
  >   number (Core.Nonempty_list.last xs)
  > EOF
  $ stag run ordered_collections.stag > interpreted
  $ stag compile ordered_collections.stag -o native && ./native > compiled
  $ diff -u interpreted compiled
  $ cat interpreted
  false
  -1
  1
  2
  true
  true
  12
  8
  false
  true
  false
  1,2,3,4
  2
  1,3
  1,3
  1,2,3
  false
  1,2
  2,14
  2,1
  1
  true
  true
  true
  true
  false
  4
  false
  2,2,2,2,4
  63
  0,64,127,129
  0,63,64,127,128,129
  5
  0
  3,1
  6,2
  0,0
  true
  true
  1,3,5,7
  10
  4
