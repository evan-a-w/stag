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
bounded number of run objects is ever loaded; and what an object emits (its
items and those they name) doesn't grow with the code compiled before it, as
unloaded code is gone from the program:

  $ for log in jit.log jit_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  66
  45
  22
  9
  66
  45
  22
  9

A run function's tail call pops its frame, and with it what holds the run
object, before the callee runs; so the call has to be a real tail call (a
[musttail] call of a [tailcc] function), or the callee would return into an
unloaded object. Tail calls whose callee takes arguments on the stack, called
directly or through a closure, from a run object to the program's code while
that unloads it:

  $ cat > tail.stag <<'EOF'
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
  > let big (a : int) (b : int) (c : int) (d : int) (e : int) (f : int) (g : int) (h : int) (i : int) (j : int) =
  >   garbage 50000;
  >   let _ = churn 40 in
  >   garbage 50000;
  >   Int.add a (Int.add b (Int.add c (Int.add d (Int.add e (Int.add f (Int.add g (Int.add h (Int.add i j))))))))
  > let direct (u : unit) =
  >   (Stag.Code.run .< let k (x : int) = big x 1 2 3 4 5 6 7 8 9 in fun (u : unit) -> k 41 >.) ()
  > let indirect (u : unit) =
  >   (Stag.Code.run
  >      .< let k (f : int -> int -> int -> int -> int -> int -> int -> int -> int -> int -> int) (x : int) =
  >           f x 1 2 3 4 5 6 7 8 9
  >         in
  >         fun (u : unit) -> k big 42 >.) ()
  > let main =
  >   print_int (direct ());
  >   print_string " ";
  >   print_int (indirect ());
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen tail.stag -o tail
  $ ./tail
  86 87
  $ stag compile -runtime-codegen -runtime stag tail.stag -o tail_stag_rt
  $ ./tail_stag_rt
  86 87

The JIT always compiles run objects at -O2; -O 0 affects the program's own
code (where [direct] and [indirect] tail-call from):

  $ stag compile -O 0 -runtime-codegen tail.stag -o tail_o0
  $ ./tail_o0
  86 87

Run code whose splices are settled once its definitions are inferred, and
whose spliced code embeds an earlier stage's local (bound around the splice),
is unloaded as any other: each of the 60 pieces of code is compiled once, all
but the 16 most recently used and those running are unloaded, and what each
emits doesn't grow:

  $ cat > settled.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) (acc : int) =
  >   match n with
  >   | 0 -> acc
  >   | _ ->
  >     let r =
  >       Stag.Code.run
  >         (Stag.Code.run
  >            .< let k = 2 in
  >               let settled c = .< Int.add 1 .~c >. in
  >               let embeds (c : <int>{k : int}) = .< .~c >. in
  >               let n = .~(build i) in
  >               settled (embeds .< Int.add k n >.) >.)
  >     in
  >     garbage 20000;
  >     churn_from (Int.add i 1) (Int.sub n 1) (Int.add acc r)
  > let main = print_int (churn_from 1 30 0); print_endline ""
  > EOF
  $ stag compile -runtime-codegen settled.stag -o settled
  $ STAG_JIT_DEBUG=1 ./settled 2> settled.log
  555
  $ stag compile -runtime-codegen -runtime stag settled.stag -o settled_stag_rt
  $ STAG_JIT_DEBUG=1 ./settled_stag_rt 2> settled_stag_rt.log
  555
  $ for log in settled.log settled_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  60
  42
  18
  13
  60
  42
  18
  13
