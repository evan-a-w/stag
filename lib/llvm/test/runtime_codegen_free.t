What a run of compiled code makes outlives it: closures, partial
applications, exceptions, code values, and a function tail-called after its
closure is gone, each used after [churn] has run many distinct pieces of
code, whose run objects are unloaded once nothing they made is reachable:

  $ cat > free.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) .~(build i) >. in
  >     garbage 20000;
  >     churn_from (Int.add i 1) (Int.sub n 1)
  > let churn (n : int) = churn_from 1 n
  > exception Carried of (int -> int)
  > let closure = Stag.Code.run .< let k = Ptr.make 1 in fun (x : int) -> Int.add x k.* >.
  > let partial = (Stag.Code.run .< let k = Ptr.make 2 in fun (a : int) (b : int) -> Int.add (Int.add a b) k.* >.) 10
  > let raised =
  >   match Stag.Code.run .< let k = Ptr.make 3 in Int.add 0 (raise (Carried (fun (x : int) -> Int.add x k.*))) >. with
  >   | exception Carried f -> f
  >   | n -> fun (x : int) -> n
  > let code = Stag.Code.run .< fun (x @ portable) -> .< let id y = y in Int.add (id x) 4 >. >.
  > let built = code 100
  > let tail_called =
  >   let go (u : unit) =
  >     (Stag.Code.run
  >        .< let last (x : int) = Int.add x 1 in
  >           let helper (x : int) = let _ = churn 30 in last x in
  >           fun (u : unit) -> helper 41 >.) ()
  >   in
  >   go ()
  > let main =
  >   let _ = churn 30 in
  >   print_int (closure 100);
  >   print_string " ";
  >   print_int (partial 20);
  >   print_string " ";
  >   print_int (raised 100);
  >   print_string " ";
  >   print_int (Stag.Code.run built);
  >   print_string " ";
  >   print_int tail_called;
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen free.stag -o free
  $ STAG_JIT_DEBUG=1 ./free 2> jit.log
  101 32 103 104 42
  $ stag compile -runtime-codegen -runtime stag free.stag -o free_stag_rt
  $ STAG_JIT_DEBUG=1 ./free_stag_rt 2> jit_stag_rt.log
  101 32 103 104 42

Each of the 66 distinct pieces of code is compiled once; all but those whose
results are kept, and the 16 most recently used, are unloaded, so at most a
bounded number of run objects is ever loaded:

  $ for log in jit.log jit_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  > done
  66
  45
  22
  66
  45
  22
