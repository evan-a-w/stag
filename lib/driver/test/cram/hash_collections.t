A custom key module keeps its equality through resizing and collisions.

  $ cat > hash_test.stag <<'EOF'
  > module Int = Core.Int
  > module T = Core.Hashtbl
  > module S = Core.Hash_set
  > module Collide : Hash with type t = int = struct
  >   type t = int
  >   let equal (a : int @ local read_only) (b : int @ local read_only) = Int.equal (Int.abs a) (Int.abs b)
  >   let hash (_ : int @ local read_only) = Int.min_value
  > end
  > module Pair = Pair_hash (Collide) (Int_hash)
  > let main =
  >   let pairs = T.create {Pair} 0 in
  >   T.set pairs (3, 4) 17;
  >   print_endline (show (T.find_exn pairs (-3, 4)));
  >   print_endline (show (T.mem pairs (3, -4)));
  >   let t = T.create {Collide} 0 in
  >   let fill i =
  >     match Int.lt i 100 with
  >     | true -> T.set t i (Int.mul i i); fill (Int.succ i)
  >     | false -> ()
  >   in
  >   fill 0;
  >   print_endline (show (T.length t));
  >   print_endline (show (T.fold (fun _ v acc -> Int.add v acc) t 0));
  >   print_endline (show (T.add t (-30) 100));
  >   print_endline (show (T.find_exn t (-30)));
  >   T.remove t 99;
  >   T.remove t (-30);
  >   T.remove t 30;
  >   T.remove t 0;
  >   print_endline (show (T.length t));
  >   print_endline (show (T.mem t 30));
  >   print_endline (show (T.find_or_add t 1 (fun (_ : unit) -> raise (Failure "called"))));
  >   T.update t 1 (fun _ -> 42);
  >   print_endline (show (T.find_exn t (-1)));
  >   T.change t 1 (fun _ -> None);
  >   print_endline (show (T.mem t 1));
  >   let copied = copy t in
  >   T.clear t;
  >   print_endline (show (T.find_exn copied (-2)));
  >   print_endline (show (T.is_empty t));
  >   let s = S.of_list [("a", Some 1); ("b", Some 2); ("a", Some 1)] in
  >   print_endline (show (S.length s));
  >   print_endline (show (S.add s ("a", Some 1)));
  >   S.remove s ("a", Some 1);
  >   print_endline (show (S.mem s ("a", Some 1)));
  >   print_endline (show (S.mem s ("b", Some 2)));
  >   print_endline (show (equal [1;2] [1;2]))
  > let more =
  >   let w : Core.Worklist.t[int] = Core.Worklist.create () in
  >   Core.Worklist.enqueue w 5;
  >   Core.Worklist.enqueue w 5;
  >   Core.Worklist.enqueue w 2;
  >   print_endline (show (Core.Worklist.length w));
  >   Core.Worklist.drain (fun i -> print_endline (show i)) w;
  >   Core.Worklist.enqueue w 5;
  >   print_endline (show (Core.Worklist.length w));
  >   let names : Core.Intern.t[string] = Core.Intern.create () in
  >   print_endline (show (Core.Intern.intern names "a"));
  >   print_endline (show (Core.Intern.intern names "b"));
  >   print_endline (show (Core.Intern.intern names "a"));
  >   print_endline (Core.Intern.get names 1);
  >   let calls = Ptr.make 0 in
  >   let fib = Core.Memo.recursive (fun f n ->
  >     calls.* <- Int.succ calls.*;
  >     match Int.lt n 2 with
  >     | true -> n
  >     | false -> Int.add (f (Int.pred n)) (f (Int.sub n 2))) in
  >   print_endline (show (fib 20));
  >   print_endline (show calls.*)
  > let probe (t : T.t[string, int]) (k : string @ local) =
  >   print_endline (show (T.mem t k));
  >   print_endline (show (T.find_exn t k));
  >   T.remove t k [@nontail]
  > let local_key =
  >   let t = T.of_list [("x", 123)] in
  >   probe t "x";
  >   print_endline (show (T.length t));
  >   let keys = S.of_list [[(1, true, 'x')]; [(1, true, 'x')]; []] in
  >   print_endline (show (S.length keys));
  >   let results : S.t[result[int,string]] = S.of_list [Ok 1; Error "a"; Ok 1] in
  >   print_endline (show (S.length results))
  > module G = Core.Graph
  > let graph =
  >   let g : G.t[int] = G.create () in
  >   G.add_edge g 1 2;
  >   G.add_edge g 1 3;
  >   G.add_edge g 2 4;
  >   G.add_edge g 3 4;
  >   G.add_vertex g 5;
  >   print_endline (show (G.vertices g));
  >   print_endline (show (G.bfs g 1));
  >   print_endline (show (G.dfs g 1));
  >   print_endline (show (G.dfs g 5));
  >   print_endline (show (G.bfs g 6));
  >   print_endline (show (G.topological_sort g));
  >   G.add_edge g 4 2;
  >   G.add_edge g 5 5;
  >   print_endline (show (G.topological_sort g));
  >   print_endline (show (G.strongly_connected_components g))
  > EOF
  $ stag run -fuel 2000000 hash_test.stag > interpreted
  $ stag compile hash_test.stag -o native && ./native > compiled
  $ diff -u interpreted compiled
  $ cat interpreted
  17
  false
  100
  328350
  false
  900
  97
  false
  1
  42
  false
  4
  true
  2
  false
  false
  true
  true
  2
  5
  2
  1
  0
  1
  0
  b
  6765
  21
  true
  123
  0
  2
  2
  [1; 2; 3; 4; 5]
  [1; 2; 3; 4]
  [1; 2; 4; 3]
  [5]
  []
  Some([5; 1; 3; 2; 4])
  None
  [[5]; [1]; [3]; [2; 4]]
