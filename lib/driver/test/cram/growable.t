Array-backed collections, including self-append, ring wraparound and growth,
independent copies, and heap construction with both orderings.

  $ cat > growable.stag <<'EOF'
  > let values xs =
  >   print_endline (Core.String.concat "," (Core.List.map Core.Int.to_string xs))
  > let item x =
  >   match x with
  >   | None -> print_endline "empty"
  >   | Some i -> print_endline (Core.Int.to_string i)
  > let vectors =
  >   let v = Core.Vec.of_list [1; 2; 3] in
  >   Core.Vec.append v v;
  >   item (Core.Vec.swap_remove v 0);
  >   values (Core.Vec.to_list v);
  >   Core.Vec.truncate v 2;
  >   item (Core.Vec.last v);
  >   let s = Core.Stack.of_list [1; 2] in
  >   Core.Stack.push s 3;
  >   item (Core.Stack.pop s);
  >   values (Core.Stack.to_list s)
  > let deques =
  >   let d = Core.Deque.of_list [1; 2; 3; 4] in
  >   item (Core.Deque.pop_front d);
  >   Core.Deque.push_back d 5;
  >   Core.Deque.push_front d 0;
  >   values (Core.Deque.to_list d);
  >   item (Core.Deque.pop_back d);
  >   item (Core.Deque.peek_front d);
  >   let c = copy d in
  >   Core.Deque.clear d;
  >   item (Core.Deque.pop_front d);
  >   values (Core.Deque.to_list c);
  >   Core.Deque.push_front d 9;
  >   item (Core.Deque.pop_back d);
  >   let q = Core.Queue.create () in
  >   Core.Queue.enqueue q 1;
  >   Core.Queue.enqueue q 2;
  >   item (Core.Queue.dequeue q);
  >   item (Core.Queue.peek q)
  > let drain h =
  >   match Core.Heap.pop h with
  >   | None -> print_endline "empty"
  >   | Some x ->
  >     print_int x;
  >     print_string " ";
  >     drain h
  > let descending a b = Core.Int.compare b a
  > let heaps =
  >   let h = Core.Heap.of_list [4; 1; 3; 2; 1] in
  >   Core.Heap.push h 0;
  >   Core.Heap.push h 3;
  >   let c = copy h in
  >   Core.Heap.clear h;
  >   item (Core.Heap.peek h);
  >   drain c;
  >   drain (Core.Heap.of_list_with descending [4; 1; 3; 2; 1])
  > let extra =
  >   let h : Core.Heap.t[int] = Core.Heap.create () in
  >   Core.Heap.push h 2;
  >   Core.Heap.push h 1;
  >   drain h;
  >   let fail = Ptr.make false in
  >   let cmp a b =
  >     match fail.* with
  >     | true -> raise (Failure "comparator")
  >     | false -> Core.Int.compare a b
  >   in
  >   let t = Core.Heap.of_list_with cmp [3; 2; 1] in
  >   fail.* <- true;
  >   (match Core.Heap.pop t with
  >    | exception Failure s -> print_endline s
  >    | _ -> print_endline "unexpected");
  >   fail.* <- false;
  >   drain t
  > let links =
  >   let t = Core.Doubly_linked.create () in
  >   let h = Core.Doubly_linked.push_back t 2 in
  >   let a = Core.Doubly_linked.insert_before h 1 in
  >   let b = Core.Doubly_linked.insert_after h 3 in
  >   let c = copy t in
  >   values (Core.Doubly_linked.to_list c);
  >   item (Core.Doubly_linked.remove h);
  >   item (Core.Doubly_linked.remove h);
  >   values (Core.Doubly_linked.to_list t);
  >   item (Core.Doubly_linked.pop_back t);
  >   Core.Doubly_linked.clear t;
  >   item (Core.Doubly_linked.remove a);
  >   (match Core.Doubly_linked.value b with
  >    | exception Invalid_argument s -> print_endline s
  >    | _ -> print_endline "unexpected")
  > let bytes =
  >   let b = Core.Bytes.of_string "abcdef" in
  >   Core.Bytes.blit b 0 b 1 5;
  >   print_endline (Core.Bytes.to_string b);
  >   Core.Bytes.blit b 1 b 0 5;
  >   Core.Bytes.fill b 4 2 'x';
  >   print_endline (Core.Bytes.to_string b);
  >   (match Core.Bytes.blit b 0 b 1 6 with
  >    | exception Invalid_argument s -> print_endline s
  >    | _ -> print_endline "unexpected");
  >   let t = Core.Buffer.create () in
  >   Core.Buffer.add_bytes t b;
  >   Core.Bytes.set b 0 'z';
  >   Core.Buffer.add_char t '!';
  >   let c = copy t in
  >   Core.Buffer.add_buffer t t;
  >   print_endline (Core.Buffer.contents t);
  >   Core.Buffer.clear t;
  >   print_endline (Core.Buffer.contents c)
  > EOF
  $ stag run growable.stag > interpreted
  $ stag compile growable.stag -o native && ./native > compiled
  $ diff -u interpreted compiled
  $ cat interpreted
  1
  3,2,3,1,2
  2
  3
  1,2
  1
  0,2,3,4,5
  5
  0
  empty
  0,2,3,4
  9
  1
  2
  empty
  0 1 1 2 3 3 4 empty
  4 3 2 1 1 empty
  1 2 empty
  comparator
  1 2 3 empty
  1,2,3
  2
  empty
  1,3
  3
  empty
  Doubly_linked: detached handle
  aabcde
  abcdxx
  Bytes: invalid range
  abcdxx!abcdxx!
  abcdxx!
