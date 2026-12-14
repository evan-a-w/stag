open! Import

let check = File_check.check

let both source =
  List.iter
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      print_endline ("== " ^ name);
      File_check.check ~interpreter ~run:true source;
      print_endline "")
;;

let%expect_test "running code" =
  check
    ~run:true
    {|
let run = Stag.Code.run
let gen n = .< fun x -> Int.add x n >.
let add2 = run (gen 2)
let shown = print_int (add2 40)
|};
  [%expect
    {|
    module A : sig
      val run : <'a>{} -> 'a
      val gen : int -> <int -> int>{..'a}
      val add2 : int -> int
      val shown : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "only closed code can be run" =
  check {|let f = .~(.< Stag.Code.run .< x >. >.)|};
  check {|let f y = Stag.Code.run (forget y in .< y >.)|};
  [%expect
    {|
    File "a.stag", line 1, characters 28-35:
    1 | let f = .~(.< Stag.Code.run .< x >. >.)
                                    ^^^^^^^
    Error: The row {`x : '_a; ..'_b} is incompatible with the row {}
    The label x is missing.
    File "a.stag", line 1, characters 37-44:
    1 | let f y = Stag.Code.run (forget y in .< y >.)
                                             ^^^^^^^
    Error: The row {`y : '_a; ..'_b} is incompatible with the row {}
    The label y is missing.
    |}]
;;

let%expect_test "run's result is nonportable" =
  check
    {|
let f (g @ portable) = g
let h = f (Stag.Code.run .< fun x -> x >.)
|};
  [%expect
    {|
    File "a.stag", line 3, characters 8-42:
    3 | let h = f (Stag.Code.run .< fun x -> x >.)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is nonportable, because Stag.Code.run gives it, then the function returns it (at a.stag:3:10-42), then it is passed to a function (at a.stag:3:8-42), but must be at most portable, because it is annotated portable (at a.stag:2:11-19)
    |}]
;;

let%expect_test "run in a toplevel splice runs at compile time" =
  check
    ~run:true
    {|
let generated = .~(Stag.Code.run .< .< 6 >. >.)
let shown = print_int generated
|};
  [%expect
    {|
    module A : sig
      val generated : int
      val shown : unit
    end
    --- output ---
    6
    |}]
;;

let%expect_test "code run at compile time can't use the toplevel being checked" =
  check
    ~interpreter:Stag_runtime_eval.interpreter
    {|let b : int = .~(let v = Stag.Code.run .< b >. in .< v >.)|};
  [%expect
    {|
    File "a.stag", line 1, characters 14-58:
    1 | let b : int = .~(let v = Stag.Code.run .< b >. in .< v >.)
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This toplevel splice failed at compile time: a.stag:1:42-43: The toplevel A.b is used at compile time before it is fully checked (it is in the same recursive group as this splice)
    |}]
;;

let%expect_test "code is checked where it is run" =
  check
    ~interpreter:Stag_runtime_eval.interpreter
    ~run:true
    {|
let gen _ = .< fun x -> x >.
let r = Stag.Code.run .< (.~(gen 0) 1, .~(gen 0) "one") >.
let shown = match r with | n, s -> print_int n; print_endline s
|};
  [%expect
    {|
    module A : sig
      val gen : 'a -> <'b -> 'b>{..'c}
      val r : int * string
      val shown : unit
    end
    --- output ---
    1one
    |}]
;;

let%expect_test "Stag.Code.run gives a value at its result's mode" =
  check
    {|
let p = Ptr.make 0
let ro : ptr[int] @ read_only = p
let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
|};
  check
    {|
let ext : string @ nonportable external = "hello"
let main = let g : string @ gc = Stag.Code.run .< ext >. in print_endline g
|};
  check
    {|
let main =
  let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
  print_int b.*
|};
  check
    {|
let main =
  let a : ptr[int] @ global = Stag.Code.run .< let mut x = 42 in &x >. in
  print_int a.*
|};
  both
    {|
let p = Ptr.make 1
let main =
  (Stag.Code.run .< p >.).* <- 42;
  let b = Stag.Code.run .< Box.make 2 >. in
  print_int (Int.add p.* b.*)
|};
  [%expect
    {|
    File "a.stag", line 4, characters 11-37:
    4 | let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
                   ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:20-29), then A.ro is used (at a.stag:4:29-31), then Stag.Code.run gives it, then the function returns it (at a.stag:4:11-35), then it is read from a pointer's cell, which may hold it (at a.stag:4:11-37), then it is dereferenced (at a.stag:4:11-37), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:4:11-37)
    File "a.stag", line 3, characters 28-30:
    3 | let main = let g : string @ gc = Stag.Code.run .< ext >. in print_endline g
                                    ^^
    Error: This is external, because it is annotated external (at a.stag:2:19-39), then A.ext is used (at a.stag:3:50-53), then Stag.Code.run gives it, then the function returns it (at a.stag:3:33-56), then it is bound by an annotated let (at a.stag:3:28-30), but must be at most gc, because it is annotated gc (at a.stag:3:28-30)
    File "a.stag", line 3, characters 44-70:
    3 |   let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
                                                    ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This expression has type <box[int] @ local>{..'_a} but an expression was expected of type <box[int]>{}
    Their modes differ: This is local, because it is allocated by [stack_] (at a.stag:3:47-67), then it is part of the value (at a.stag:3:47-67), but must be at most global, because Stag.Code.run runs the code in a region of its own
    File "a.stag", line 3, characters 44-70:
    3 |   let a : ptr[int] @ global = Stag.Code.run .< let mut x = 42 in &x >. in
                                                    ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This expression has type <ptr[int] @ local>{..'_a} but an expression was expected of type <ptr[int]>{}
    Their modes differ: This is local, because it is the address of x, which may be in its region (at a.stag:3:65-67), then it is the address of x (at a.stag:3:65-67), but must be at most global, because Stag.Code.run runs the code in a region of its own
    == treewalk
    module A : sig
      val p : ptr[int]
      val main : unit
    end
    --- output ---
    44
    == runtime_eval
    module A : sig
      val p : ptr[int]
      val main : unit
    end
    --- output ---
    44
    |}]
;;

let%expect_test "a code type records its value's mode" =
  check
    {|
let ro : ptr[int] @ read_only = Ptr.make 0
let q = .< ro >.
let annotated : <ptr[int] @ read_only>{} = .< ro >.
let default : <ptr[int]>{} = .< ro >.
|};
  check
    {|
let ro : ptr[int] @ read_only = Ptr.make 0
let f (c : <ptr[int] @ 'm>{}) : ptr[int] @ 'm = Stag.Code.run c
let w = f .< ro >.
let main = w.* <- 1
|};
  [%expect
    {|
    File "a.stag", line 5, characters 29-37:
    5 | let default : <ptr[int]>{} = .< ro >.
                                     ^^^^^^^^
    Error: This expression has type <ptr[int] @ read_only>{..'_a} but an expression was expected of type <ptr[int]>{}
    Their modes differ: This is read_only, because it is annotated read_only (at a.stag:2:20-29), then A.ro is used (at a.stag:5:32-34), but must be at most writable, because its type is written without a mode (at a.stag:5:15-23)
    File "a.stag", line 5, characters 11-14:
    5 | let main = w.* <- 1
                   ^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:2:20-29), then A.ro is used (at a.stag:4:13-15), then Stag.Code.run gives it, then the function returns it (at a.stag:3:48-63), then the function returns it (at a.stag:4:8-18), then A.w is used (at a.stag:5:11-12), then it is read from a pointer's cell, which may hold it (at a.stag:5:11-14), then it is dereferenced (at a.stag:5:11-14), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:5:11-14)
    |}]
;;

let%expect_test "run is polymorphic in the code's mode" =
  both
    {|
let run c = Stag.Code.run c
let ro : ptr[int] @ read_only = Ptr.make 0
let a : ptr[int] @ read_only = run .< ro >.
let b : ptr[int] = run .< Ptr.make 1 >.
let main = b.* <- 2; print_int (Int.add a.* b.*)
|};
  check
    {|
let run c = Stag.Code.run c
let ro : ptr[int] @ read_only = Ptr.make 0
let main = let w : ptr[int] = run .< ro >. in w.* <- 1
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val run : <'a>{} -> 'a
      val ro : ptr[int]
      val a : ptr[int]
      val b : ptr[int]
      val main : unit
    end
    --- output ---
    2
    == runtime_eval
    module A : sig
      val run : <'a>{} -> 'a
      val ro : ptr[int]
      val a : ptr[int]
      val b : ptr[int]
      val main : unit
    end
    --- output ---
    2
    File "a.stag", line 4, characters 46-49:
    4 | let main = let w : ptr[int] = run .< ro >. in w.* <- 1
                                                      ^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:20-29), then A.ro is used (at a.stag:4:37-39), then Stag.Code.run gives it, then the function returns it, by a tail call (at a.stag:2:12-27), then the function returns it (at a.stag:4:30-42), then w is used (at a.stag:4:46-47), then it is read from a pointer's cell, which may hold it (at a.stag:4:46-49), then it is dereferenced (at a.stag:4:46-49), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:4:46-49)
    |}]
;;

let%expect_test "mode polymorphism doesn't hide the mode of embedded closures" =
  check
    {|
let p = Ptr.make 0
let ro : ptr[int] @ read_only = p
let get_ro _ = ro
let gen (f : (unit -> ptr[int] @ 'm) @ portable) = .< f () >.
let main = let w : ptr[int] = Stag.Code.run (gen get_ro) in w.* <- 42; print_int p.*
|};
  check
    {|
let mk_local _ = exclave_ (stack_ (Box.make 999))
let gen (f : (unit -> box[int] @ 'm) @ portable) = .< f () >.
let clobber _ = let a @ local = stack_ (Box.make 111) in let b @ local = stack_ (Box.make 222) in Int.add a.* b.*
let main = let b : box[int] @ global = Stag.Code.run (gen mk_local) in let _ = clobber () in print_int b.*
|};
  [%expect
    {|
    File "a.stag", line 6, characters 60-63:
    6 | let main = let w : ptr[int] = Stag.Code.run (gen get_ro) in w.* <- 42; print_int p.*
                                                                    ^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:20-29), then A.ro is used (at a.stag:4:15-17), then the function returns it (at a.stag:4:15-17), then the function returns it (at a.stag:5:54-58), then Stag.Code.run gives it, then the function returns it (at a.stag:6:30-56), then w is used (at a.stag:6:60-61), then it is read from a pointer's cell, which may hold it (at a.stag:6:60-63), then it is dereferenced (at a.stag:6:60-63), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:6:60-63)
    File "a.stag", line 5, characters 58-66:
    5 | let main = let b : box[int] @ global = Stag.Code.run (gen mk_local) in let _ = clobber () in print_int b.*
                                                                  ^^^^^^^^
    Error: This expression has type unit -> box[int] @ local but an expression was expected of type unit -> box[int]
    Their modes differ: This is local, because it is allocated by [stack_] (at a.stag:2:26-49), then it is part of the value (at a.stag:2:26-49), then the function returns it (at a.stag:2:17-49), but must be at most global, because Stag.Code.run runs the code in a region of its own, then the function returns it (at a.stag:3:54-58)
    |}]
;;

let%expect_test "a splice's value has its code's mode" =
  check
    {|
let mk_local _ = exclave_ (stack_ (Box.make 999))
let gen (f : (unit -> box[int] @ 'm) @ portable) = .< f () >.
let b : box[int] @ global = .~(gen mk_local)
let main = print_int b.*
|};
  check
    {|
let ro : ptr[int] @ read_only = Ptr.make 0
let f (c : <ptr[int] @ read_only>{}) = .< (.~c).* <- 1 >.
|};
  both
    {|
let ro : ptr[int] @ read_only = Ptr.make 5
let f (c : <ptr[int] @ read_only>{}) = .< (.~c).* >.
let main = print_int (Stag.Code.run (f .< ro >.))
|};
  [%expect
    {|
    File "a.stag", line 4, characters 28-44:
    4 | let b : box[int] @ global = .~(gen mk_local)
                                    ^^^^^^^^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at a.stag:2:26-49), then it is part of the value (at a.stag:2:26-49), then the function returns it (at a.stag:2:17-49), then the function returns it (at a.stag:3:54-58), then the code types are unified, then it is the value of the spliced code (at a.stag:4:28-44), but must be at most global, because it is annotated global (at a.stag:4:19-25), then it is bound by an annotated let (at a.stag:4:19-25)
    File "a.stag", line 3, characters 42-49:
    3 | let f (c : <ptr[int] @ read_only>{}) = .< (.~c).* <- 1 >.
                                                  ^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:23-32), then it is the value of the spliced code (at a.stag:3:42-47), then it is read from a pointer's cell, which may hold it (at a.stag:3:42-49), then it is dereferenced (at a.stag:3:42-49), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:3:42-49)
    == treewalk
    module A : sig
      val ro : ptr[int]
      val f : <ptr[int] @ read_only>{} -> <int @ read_only>{..'a}
      val main : unit
    end
    --- output ---
    5
    == runtime_eval
    module A : sig
      val ro : ptr[int]
      val f : <ptr[int] @ read_only>{} -> <int @ read_only>{..'a}
      val main : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "a polymorphic read_only constant is lifted into code" =
  both
    {|
let run c = Stag.Code.run c
let ro_none : option['a] @ read_only = None
let main = let _ = run .< ro_none >. in print_endline "ok"
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val run : <'a>{} -> 'a
      val ro_none : option['a]
      val main : unit
    end
    --- output ---
    ok

    == runtime_eval
    module A : sig
      val run : <'a>{} -> 'a
      val ro_none : option['a]
      val main : unit
    end
    --- output ---
    ok
    |}]
;;

let%expect_test "nested quotes run one level at a time" =
  both
    {|
let main =
  let c1 = Stag.Code.run .< .< let x = 42 in .< x >. >. >. in
  let c2 = Stag.Code.run c1 in
  print_int (Stag.Code.run c2)
|};
  both
    {|
let main =
  let y = 2 in
  let c1 = Stag.Code.run .< let x = 40 in .< let z = 1 in .< Int.add x (Int.add y z) >. >. >. in
  let c2 = Stag.Code.run c1 in
  print_int (Stag.Code.run c2)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val main : unit
    end
    --- output ---
    42
    == treewalk
    module A : sig
      val main : unit
    end
    --- output ---
    43
    == runtime_eval
    module A : sig
      val main : unit
    end
    --- output ---
    43
    |}]
;;

let%expect_test "code run while code is run" =
  both
    {|
let p = Ptr.make 1
let main =
  let inner = Stag.Code.run .< fun n -> Int.add n (Stag.Code.run .< Int.add p.* 1 >.) >. in
  print_int (inner (Stag.Code.run .< 39 >.))
|};
  both
    {|
let add k = Stag.Code.run .< Int.add k 1 >.
let main = let k = 3 in print_int (Stag.Code.run .< Int.add k (add 38) >.)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val p : ptr[int]
      val main : unit
    end
    --- output ---
    41
    == runtime_eval
    module A : sig
      val p : ptr[int]
      val main : unit
    end
    --- output ---
    41
    == treewalk
    module A : sig
      val add : int -> int
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val add : int -> int
      val main : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "S3: code mode subtyping applies inner type's mode crossing" =
  both
    {|
let run_local_int (c : <int @ local>{}) = Stag.Code.run c
let main = print_int (run_local_int .< 42 >.)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val run_local_int : <int @ local>{} -> int
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val run_local_int : <int @ local>{} -> int
      val main : unit
    end
    --- output ---
    42
    |}]
;;

let%expect_test "C3: quote context entries carry modes and reject mode \
                 violations statically"
  =
  (* Repro 1: write_x spliced with read_only via toplevel splice *)
  check
    {|
let write_x = .< forget x in x.* <- 42 >.
let mk (get : (unit -> ptr[int] @ 'm) @ portable) = .< let x = get () in .~write_x >.
let p_ro = Ptr.make 1
let get_ro _ : ptr[int] @ read_only = p_ro
let main = .~(mk get_ro); print_endline (Int.to_string p_ro.*)
|};
  (* Repro 2: write_x via Stag.Code.run *)
  check
    {|
let write_x = .< forget x in x.* <- 42 >.
let mk (get : (unit -> ptr[int] @ 'm) @ portable) = .< let x = get () in .~write_x >.
let p_rw = Ptr.make 1
let p_ro = Ptr.make 1
let get_rw _ = p_rw
let get_ro _ : ptr[int] @ read_only = p_ro
let main =
  Stag.Code.run (mk get_rw);
  Stag.Code.run (mk get_ro)
|};
  (* Repro 3: stack escape via store_x *)
  check
    {|
let mut leak : option[ptr[int]] = None
let store_x = .< forget x in leak <- Some x >.
let main =
  let x = stack_ (Ptr.make 42) in
  .~store_x
|};
  (* Repro 4: prog = .< fun (x : ptr[int] @ read_only) -> .~write_x >. *)
  check
    {|
let write_x = .< forget x in x.* <- 42 >.
let prog = .< fun (x : ptr[int] @ read_only) -> .~write_x >.
let main =
  let f = Stag.Code.run prog in
  let p = Ptr.make 1 in
  let ro @ read_only = p in
  f ro; print_endline (Int.to_string p.*)
|};
  (* Assigning a local into a global mutable via a quote *)
  check
    {|
let assign_local = .< forget x in x <- stack_ (Ptr.make 1) >.
let main =
  let mut x @ global = Ptr.make 0 in
  .~assign_local
|};
  (* Assigning a local inside region_ via an open-tail quote *)
  check
    {|
let f (c : <unit>{..'r}) = .< region_ (.~c) >.
let c_bad = .< forget x in x <- stack_ (Ptr.make 1) >.
let main =
  let mut x @ local = stack_ (Ptr.make 0) in
  .~(f c_bad)
|};
  (* Global closure inside a quote capturing a local via an open-tail quote *)
  check
    {|
let f c = .< let g _ @ global = .~c in g >.
let escape _ =
  let x = stack_ (Ptr.make 42) in
  .~(f .< forget x in x.* >.)
|};
  [%expect
    {|
    File "a.stag", line 6, characters 17-23:
    6 | let main = .~(mk get_ro); print_endline (Int.to_string p_ro.*)
                         ^^^^^^
    Error: This expression has type unit -> ptr[int] @ read_only but an expression was expected of type unit -> ptr[int]
    Their modes differ: This is read_only, because it is annotated read_only (at a.stag:5:26-35), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:2:29-32), then it is dereferenced (at a.stag:2:29-32), then it is read from a pointer's cell, which may hold it (at a.stag:2:29-32), then its type turned out to be ptr['_a], which has pointers, then x is used (at a.stag:2:29-30), then x is used (at a.stag:3:73-82), then the function returns it (at a.stag:3:63-69)
    File "a.stag", line 10, characters 20-26:
    10 |   Stag.Code.run (mk get_ro)
                             ^^^^^^
    Error: This expression has type unit -> ptr[int] @ read_only but an expression was expected of type unit -> ptr[int]
    Their modes differ: This is read_only, because it is annotated read_only (at a.stag:7:26-35), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:2:29-32), then it is dereferenced (at a.stag:2:29-32), then it is read from a pointer's cell, which may hold it (at a.stag:2:29-32), then its type turned out to be ptr['_a], which has pointers, then x is used (at a.stag:2:29-30), then x is used (at a.stag:3:73-82), then the function returns it (at a.stag:3:63-69)
    File "a.stag", line 6, characters 2-11:
    6 |   .~store_x
          ^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at a.stag:5:10-30), then it is part of the value (at a.stag:5:10-30), then x is used (at a.stag:6:2-11), but must be at most global, because A.leak is a toplevel (at a.stag:2:34-38), then A.leak holds it (at a.stag:2:34-38), then it is assigned to A.leak (at a.stag:3:29-43), then it is held (at a.stag:3:42-43), then its type turned out to be ptr[int], which has pointers, then x is used (at a.stag:3:42-43)
    File "a.stag", line 3, characters 48-57:
    3 | let prog = .< fun (x : ptr[int] @ read_only) -> .~write_x >.
                                                        ^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:34-43), then x is passed to the function (at a.stag:3:14-57), then x is used (at a.stag:3:48-57), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at a.stag:2:29-32), then it is dereferenced (at a.stag:2:29-32), then it is read from a pointer's cell, which may hold it (at a.stag:2:29-32), then its type turned out to be ptr['_a], which has pointers, then x is used (at a.stag:2:29-30)
    File "a.stag", line 5, characters 2-16:
    5 |   .~assign_local
          ^^^^^^^^^^^^^^
    Error: This is local, because it is allocated by [stack_] (at a.stag:2:39-58), then it is part of the value (at a.stag:2:39-58), then it is assigned to x (at a.stag:2:34-58), then it is assigned to x (at a.stag:5:2-16), but must be at most global, because it is annotated global (at a.stag:4:14-20)
    File "a.stag", line 6, characters 7-12:
    6 |   .~(f c_bad)
               ^^^^^
    Error: The row {x : mut '_b @ local <- global; ..'_c} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- local; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:3:32-51), then it is part of the value (at a.stag:3:32-51), then it is assigned to x (at a.stag:3:27-51), then it is assigned to x (at a.stag:2:38-43), but must be at most regional, because x outlives the [region_], which it is assigned in (at a.stag:2:38-43)
    File "a.stag", lines 4-5, characters 2-29:
    4 |   let x = stack_ (Ptr.make 42) in
    5 |   .~(f .< forget x in x.* >.)
    Error: This is local, because it is allocated by [stack_] (at a.stag:4:10-30), then it is part of the value (at a.stag:4:10-30), then x is used (at a.stag:5:2-29), then x is captured by a closure (at a.stag:2:32-35), then the closure is made (at a.stag:2:13-40), then g is used (at a.stag:2:39-40), then the code types are unified, then it is the value of the spliced code (at a.stag:5:2-29), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at a.stag:4:2-5:29)
    |}]
;;

(* No test tells apart, by output, the two readings of a locality an instance
   leaves open at a boundary (its lower bound, global, which both engines take,
   or its upper bound, local): a side left open is one no checked use
   constrains. Code is generic in the type variables it is instantiated at, so
   its run check constrains values of those types only through their binding's
   mode, never through the modes inside the types that instantiate them (it
   can't apply a value of type ['a]); the binding's mode was linked to the
   quote's embedded variable by the first check, which so already fixed what the
   run check needs. Both readings thus check the same programs and compute the
   same values: they differ only in where a closure is allocated (stack or
   heap), which no Stag program can observe. *)
let%expect_test "C6: mode instances on the locality axis are checked apart" =
  both
    {|
let wrap (x : 'a @ portable) = .< x >.
let main =
  let f_global (p : ptr[int] @ global) = p.* in
  let f_local (p : ptr[int] @ local) = p.* in
  let c1 = .< let g = .~(wrap f_global) in let p = Ptr.make 1 in g p >. in
  let c2 = .< let g = .~(wrap f_local) in let p = stack_ (Ptr.make 42) in g p >. in
  print_endline (Int.to_string (Stag.Code.run c1));
  print_endline (Int.to_string (Stag.Code.run c2))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42
    |}]
;;

(* One copy of [wrap] per mode instance on each axis: code made by [wrap f_a]
   embeds [f_a] at its own modes, which the run checks, so [c2], valid only at
   [f_b]'s modes, runs. *)
let%expect_test "mode instances on the stage axis are checked apart" =
  both
    {|
let wrap (x : 'a @ portable) = .< x >.
let main =
  let f_portable (h : (unit -> int) @ portable) = h () in
  let f_nonportable (h : (unit -> int) @ nonportable) = h () in
  let c1 = .< let g = .~(wrap f_portable) in g (fun _ -> 1) >. in
  let c2 = .< let g = .~(wrap f_nonportable) in let r = Ptr.make 42 in g (fun _ -> r.*) >. in
  print_endline (Int.to_string (Stag.Code.run c1));
  print_endline (Int.to_string (Stag.Code.run c2))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42
    |}]
;;

let%expect_test "mode instances on the provenance axis are checked apart" =
  both
    {|
let wrap (x : 'a @ portable) = .< x >.
let main =
  let f_gc (p : ptr[int] @ gc) = p.* in
  let f_external (p : ptr[int] @ external) = p.* in
  let c1 = .< let g = .~(wrap f_gc) in g (Ptr.make 1) >. in
  let c2 = .< let g = .~(wrap f_external) in let p @ external = Ptr.make 42 in g p >. in
  print_endline (Int.to_string (Stag.Code.run c1));
  print_endline (Int.to_string (Stag.Code.run c2))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42
    |}]
;;

let%expect_test "mode instances on the access axis are checked apart" =
  both
    {|
let wrap (x : 'a @ portable) = .< x >.
let main =
  let f_writable (p : ptr[int] @ writable) = p.* in
  let f_read_only (p : ptr[int] @ read_only) = p.* in
  let c1 = .< let g = .~(wrap f_writable) in g (Ptr.make 1) >. in
  let c2 = .< let g = .~(wrap f_read_only) in let p @ read_only = Ptr.make 42 in g p >. in
  print_endline (Int.to_string (Stag.Code.run c1));
  print_endline (Int.to_string (Stag.Code.run c2))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val main : unit
    end
    --- output ---
    1
    42
    |}]
;;

let%expect_test "instances read the bounds all their points imply" =
  (* Reading an instance asserts only the points joined to what it reads:
     checked here against asserting all of them, on every axis. *)
  Stag_eval.Mode_instance.with_connected_checked (fun () ->
    both
      {|
let wrap (x : 'a @ portable) = .< x >.
let id x = x
let main =
  let f_global (p : ptr[int] @ global) = p.* in
  let f_local (p : ptr[int] @ local) = p.* in
  let f_portable (h : (unit -> int) @ portable) = h () in
  let f_nonportable (h : (unit -> int) @ nonportable) = h () in
  let f_external (p : ptr[int] @ external) = p.* in
  let f_read_only (p : ptr[int] @ read_only) = p.* in
  let c1 = .< let g = .~(wrap f_global) in let p = Ptr.make 1 in g p >. in
  let c2 = .< let g = .~(wrap f_local) in let p = stack_ (Ptr.make 2) in g p >. in
  let c3 = .< let g = .~(wrap f_portable) in g (fun _ -> 3) >. in
  let c4 = .< let g = .~(wrap f_nonportable) in let r = Ptr.make 4 in g (fun _ -> r.*) >. in
  let c5 = .< let g = .~(wrap f_external) in let p @ external = Ptr.make 5 in g p >. in
  let c6 = .< let g = .~(wrap f_read_only) in let p @ read_only = Ptr.make 6 in g p >. in
  let c7 = .< let k = id (fun (x : int) -> x) in let h (u : unit) = k 7 in h () >. in
  print_endline
    (String.concat
       " "
       [ Int.to_string (Stag.Code.run c1)
       ; Int.to_string (Stag.Code.run c2)
       ; Int.to_string (Stag.Code.run c3)
       ; Int.to_string (Stag.Code.run c4)
       ; Int.to_string (Stag.Code.run c5)
       ; Int.to_string (Stag.Code.run c6)
       ; Int.to_string (Stag.Code.run c7)
       ])
|});
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val id : 'a -> 'a
      val main : unit
    end
    --- output ---
    1 2 3 4 5 6 7

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <'a>{..'b}
      val id : 'a -> 'a
      val main : unit
    end
    --- output ---
    1 2 3 4 5 6 7
    |}]
;;

let%expect_test "R4.1: open-tail closure/exclave locks do not add assignment \
                 constraints for unread-only entries"
  =
  both
    {|
let f c = .< let g _ = .~c in let r = g () in r >.
let ok _ =
  let x = stack_ (Ptr.make 42) in
  .~(f .< forget x in x.* >.)
let main = print_int (ok ())
|};
  both
    {|
let wrap c = .< fun _ -> exclave_ (.~c) >.
let ok _ =
  let x = stack_ (Ptr.make 42) in
  let f = .~(wrap (forget x in .< x >.)) in
  let r = f () in
  r.*
let main = print_int (ok ())
|};
  check
    {|
let f c = .< let g _ = .~c in g () >.
let bad_assign _ =
  let mut x = stack_ (Ptr.make 0) in
  .~(f .< forget x in x <- stack_ (Ptr.make 1) >.)
|};
  check
    {|
let wrap c = .< fun _ -> .~c >.
let bad_closure _ =
  let x = stack_ (Ptr.make 42) in
  let g @ global = .~(wrap (forget x in .< x.* >.)) in
  g
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val f : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val ok : 'a -> int
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val f : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val ok : 'a -> int
      val main : unit
    end
    --- output ---
    42
    == treewalk
    module A : sig
      val wrap : <'a>{..'b} -> <'c -> 'a>{..'d} where ..'b <= {..'d} under [exclave; closure]
      val ok : 'a -> int
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val wrap : <'a>{..'b} -> <'c -> 'a>{..'d} where ..'b <= {..'d} under [exclave; closure]
      val ok : 'a -> int
      val main : unit
    end
    --- output ---
    42
    File "a.stag", line 5, characters 7-49:
    5 |   .~(f .< forget x in x <- stack_ (Ptr.make 1) >.)
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The row {x : mut '_b @ local <- global; ..'_c} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- local; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:5:27-46), then it is part of the value (at a.stag:5:27-46), then it is assigned to x (at a.stag:5:22-46), but must be at most global, because it is assigned to x from a closure, which may be called from a shorter region (at a.stag:2:23-26)
    File "a.stag", line 5, characters 10-16:
    5 |   let g @ global = .~(wrap (forget x in .< x.* >.)) in
                  ^^^^^^
    Error: This is local, because it is allocated by [stack_] (at a.stag:4:10-30), then it is part of the value (at a.stag:4:10-30), then x is used (at a.stag:5:19-51), then x is captured by a closure (at a.stag:2:25-28), then the closure is made (at a.stag:2:16-28), then the code types are unified, then it is the value of the spliced code (at a.stag:5:19-51), then it is bound by an annotated let (at a.stag:5:10-16), but must be at most global, because it is annotated global (at a.stag:5:10-16)
    |}]
;;

let%expect_test "R4.5: run-time code elaboration preserves static name \
                 resolution in nested quotes"
  =
  both
    {|
let read_x = .< forget x in x.* >.
let prog = .<
  let x = Ptr.make 1 in
  let c = .< forget x in .~read_x >. in
  Stag.Code.run .< let x = Ptr.make 99 in .~c >.
>.
let main = print_int (Stag.Code.run prog)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val read_x : <'a>{x : ptr['a]; ..'b}
      val prog : <int>{..'a}
      val main : unit
    end
    --- output ---
    99
    == runtime_eval
    module A : sig
      val read_x : <'a>{x : ptr['a]; ..'b}
      val prog : <int>{..'a}
      val main : unit
    end
    --- output ---
    99
    |}]
;;

let%expect_test "R4.6: summary prints constrained Var_at code modes" =
  check
    {|
let run_static c : string @ static = Stag.Code.run c
let keep_portable (c : <string @ global 'm>{}) : <string @ global 'm>{} with 'm <= portable = c
|};
  [%expect
    {|
    module A : sig
      val run_static : <string @ static>{} -> string @ static
      val keep_portable : <string @ portable>{} -> <string @ portable>{}
    end
    |}]
;;

let%expect_test "R5.1: context entries separate read and write modes" =
  both
    {|
let wrap c = .< let g _ = .~c in g () >.
let run _ =
  let mut x = stack_ (Ptr.make 0) in
  .~(wrap (forget x in .< x <- Ptr.make 1 >.));
  let r = x.* in r
let main = print_int (run ())
|};
  both
    {|
let wrap c = .< let g _ = .~c in g () >.
let use c = .< let mut x = stack_ (Ptr.make 0) in .~(wrap c); let r = x.* in r >.
let run _ = .~(use (forget x in .< x <- Ptr.make 1 >.))
let main = print_int (run ())
|};
  both
    {|
let wrap c = .< let g _ = .~c in g () >.
let run _ =
  let mut x = stack_ (Ptr.make 10) in
  let v = .~(wrap (forget x in .< let a = x.* in x <- Ptr.make 20; a >.)) in
  Int.add v x.*
let main = print_int (run ())
|};
  check
    {|
let wrap c = .< let g _ = .~c in g () >.
let use c = .< let mut x = stack_ (Ptr.make 0) in .~(wrap c); let r = x.* in r >.
let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
|};
  check
    {|
let reg c = .< region_ (.~c) >.
let use c = .< let mut x = stack_ (Ptr.make 0) in .~(reg c); let r = x.* in r >.
let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
|};
  check
    {|
let wrap c = .< let g _ = .~c in g >.
let bad _ =
  let mut x = stack_ (Ptr.make 0) in
  .~(wrap (forget x in .< x >.))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    1
    == runtime_eval
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    1
    == treewalk
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val use : <'a>{g?'b : immut unit -> 'a; ..'c} -> <int>{..'d} where ..'c <= {x?'e : ptr[int] @ local; ..'f} except [g] under [closure], ..'f <= {..'d} except [x]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    1
    == runtime_eval
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val use : <'a>{g?'b : immut unit -> 'a; ..'c} -> <int>{..'d} where ..'c <= {x?'e : ptr[int] @ local; ..'f} except [g] under [closure], ..'f <= {..'d} except [x]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    1
    == treewalk
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    30
    == runtime_eval
    module A : sig
      val wrap : <'a>{g?'b : immut unit -> 'a; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [g] under [closure]
      val run : 'a -> int
      val main : unit
    end
    --- output ---
    30
    File "a.stag", line 4, characters 32-62:
    4 | let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The row {x : mut ptr[int @@ 'm1] @ local <- global; ..'_b} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- local; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:4:40-59), then it is part of the value (at a.stag:4:40-59), then it is assigned to x (at a.stag:4:35-59), but must be at most global, because it is assigned to x from a closure, which may be called from a shorter region (at a.stag:2:26-29) where ..'_b <= {} except [x]
    File "a.stag", line 4, characters 32-62:
    4 | let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The row {x : mut ptr[int @@ 'm1] @ local <- global; ..'_b} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- local; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:4:40-59), then it is part of the value (at a.stag:4:40-59), then it is assigned to x (at a.stag:4:35-59), then it is assigned to x (at a.stag:2:23-28), but must be at most regional, because x outlives the [region_], which it is assigned in (at a.stag:2:23-28) where ..'_b <= {} except [x]
    File "a.stag", lines 4-5, characters 2-32:
    4 |   let mut x = stack_ (Ptr.make 0) in
    5 |   .~(wrap (forget x in .< x >.))
    Error: This is local, because it is allocated by [stack_] (at a.stag:4:14-33), then it is part of the value (at a.stag:4:14-33), then it initializes x (at a.stag:4:2-5:32), then x is used (at a.stag:5:2-32), then x is captured by a closure (at a.stag:2:26-29), then its type turned out to be ptr[int], which has pointers, then the closure is made (at a.stag:2:16-34), then g is used (at a.stag:2:33-34), then the code types are unified, then it is the value of the spliced code (at a.stag:5:2-32), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at a.stag:4:2-5:32)
    |}]
;;

let%expect_test "R5.2: deferred If_assigned errors preserve mode reason chain \
                 and locations"
  =
  check
    {|
let use c = .< let mut x = stack_ (Ptr.make 0) in let g _ = .~c in g (); x.* >.
let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
|};
  check
    {|
let use c = .< let mut x = stack_ (Ptr.make 0) in region_ (.~c); x.* >.
let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
|};
  check
    {|
let use c = .< let mut x = stack_ (Ptr.make 0) in let g _ = .~c in g (); x.* >.
let f (c : <unit>{x : ptr[int] @ local <- local}) =
  let _ = use c in
  let _ = match true with | true -> c | false -> (forget x in .< x <- Ptr.make 1 >.) in
  ()
|};
  check
    {|
let use c = .< let mut x = stack_ (Ptr.make 0) in region_ (.~c); x.* >.
let f (c : <unit>{x : ptr[int] @ local <- local}) =
  let _ = use c in
  let _ = match true with | true -> c | false -> (forget x in .< x <- Ptr.make 1 >.) in
  ()
|};
  [%expect
    {|
    File "a.stag", line 3, characters 32-62:
    3 | let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The row {x : mut ptr[int @@ 'm1] @ regional <- local; ..'_b} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- global; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:3:40-59), then it is part of the value (at a.stag:3:40-59), then it is assigned to x (at a.stag:3:35-59), then the code types are unified, but must be at most global, because it is assigned to x from a closure, which may be called from a shorter region (at a.stag:2:60-63) where ..'_a <= {} except [g; x] under [closure]
    File "a.stag", line 3, characters 32-62:
    3 | let bad _ = .~(use (forget x in .< x <- stack_ (Ptr.make 1) >.))
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The row {x : mut ptr[int @@ 'm1] @ regional <- local; ..'_b} is incompatible with the row {x : mut ptr[int @@ 'm0] @ regional <- global; ..'_a}
    The modes of x don't match: This is local, because it is allocated by [stack_] (at a.stag:3:40-59), then it is part of the value (at a.stag:3:40-59), then it is assigned to x (at a.stag:3:35-59), then the code types are unified, but must be at most regional, because x outlives the [region_], which it is assigned in (at a.stag:2:58-63), then it is assigned to x (at a.stag:2:58-63) where ..'_a <= {} except [x] under [region]
    File "a.stag", line 5, characters 62-83:
    5 |   let _ = match true with | true -> c | false -> (forget x in .< x <- Ptr.make 1 >.) in
                                                                      ^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at a.stag:3:42-47), then the code types are unified, but must be at most global, because it is assigned to x from a closure, which may be called from a shorter region (at a.stag:2:60-63)
    File "a.stag", line 5, characters 62-83:
    5 |   let _ = match true with | true -> c | false -> (forget x in .< x <- Ptr.make 1 >.) in
                                                                      ^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at a.stag:3:42-47), then the code types are unified, then it is assigned to x (at a.stag:2:58-63), but must be at most regional, because x outlives the [region_], which it is assigned in (at a.stag:2:58-63)
    |}]
;;

let%expect_test "R5.5: static resolution for By_symbol toplevels and Providers \
                 under Stag.Code.run"
  =
  both
    {|
let cell = Ptr.make 10
let prog = .<
  let c = .< cell.* >. in
  Stag.Code.run c
>.
let main = print_int (Stag.Code.run prog)
|};
  both
    {|
let mk _ =
  let x = 42 in
  .< x >.
let prog =
  let c = mk () in
  .< let y = .~c in
     let wrap d = .< .~d >. in
     let z = Stag.Code.run .< let x = 7 in .~(wrap (forget x in .< x >.)) >. in
     Int.add y z >.
let main = print_int (Stag.Code.run prog)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val cell : ptr[int]
      val prog : <int>{..'a}
      val main : unit
    end
    --- output ---
    10
    == runtime_eval
    module A : sig
      val cell : ptr[int]
      val prog : <int>{..'a}
      val main : unit
    end
    --- output ---
    10
    == treewalk
    module A : sig
      val mk : 'a -> <int>{..'b}
      val prog : <int>{}
      val main : unit
    end
    --- output ---
    49
    == runtime_eval
    module A : sig
      val mk : 'a -> <int>{..'b}
      val prog : <int>{}
      val main : unit
    end
    --- output ---
    49
    |}]
;;

let%expect_test "toplevel initialization cycles through Stag.Code.run" =
  (* Direct cycle through [Stag.Code.run]. *)
  check {|let x : ptr[int] = Stag.Code.run .< x >.|};
  [%expect
    {|
    File "a.stag", line 1, characters 36-37:
    1 | let x : ptr[int] = Stag.Code.run .< x >.
                                            ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Through a helper wrapping [Stag.Code.run]. *)
  check
    {|
let run_code c = Stag.Code.run c
let x : ptr[int] = run_code .< x >.
|};
  [%expect
    {|
    File "a.stag", line 3, characters 31-32:
    3 | let x : ptr[int] = run_code .< x >.
                                       ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Through a helper function in the same component. *)
  check
    {|
let f (_ : unit) : ptr[int] = Stag.Code.run .< x >.
let x : ptr[int] = f ()
|};
  [%expect
    {|
    File "a.stag", line 3, characters 19-20:
    3 | let x : ptr[int] = f ()
                           ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.f -> A.x
    |}];
  (* Through a quoted toplevel value in the same component. *)
  check {|
let q : <ptr[int]>{} = .< x >.
let x : ptr[int] = Stag.Code.run q
|};
  [%expect
    {|
    File "a.stag", line 3, characters 33-34:
    3 | let x : ptr[int] = Stag.Code.run q
                                         ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.q -> A.x
    |}];
  (* Through a higher-order helper. *)
  check {|
let apply f a = f a
let x : ptr[int] = apply Stag.Code.run .< x >.
|};
  [%expect
    {|
    File "a.stag", line 3, characters 42-43:
    3 | let x : ptr[int] = apply Stag.Code.run .< x >.
                                                  ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Mutual cycle. *)
  check {|
let x : ptr[int] = Stag.Code.run .< y >.
let y : ptr[int] = x
|};
  [%expect
    {|
    File "a.stag", line 3, characters 19-20:
    3 | let y : ptr[int] = x
                           ^
    Error: The value of A.y may be needed to compute itself: A.y -> A.x -> A.y
    |}];
  (* Non-cyclic uses: building a quote without running it, or running it only
     inside a function, remain allowed. *)
  check
    ~run:true
    {|
let q : <ptr[int]>{} = .< x >.
let f (_ : unit) = Stag.Code.run q
let x : ptr[int] = Ptr.make 7
let main = print_int (f ()).*
|};
  [%expect
    {|
    module A : sig
      val q : <ptr[int]>{}
      val f : unit -> ptr[int]
      val x : ptr[int]
      val main : unit
    end
    --- output ---
    7
    |}];
  check
    ~run:true
    {|
let x : int =
  let _ = .< x >. in
  Stag.Code.run .< 1 >.
let main = print_int x
|};
  [%expect
    {|
    module A : sig
      val x : int
      val main : unit
    end
    --- output ---
    1
    |}];
  (* Indirect through a mutable pointer cell. *)
  check
    {|
let r : ptr[<ptr[int]>{} -> ptr[int]] = Ptr.make (fun _ -> Ptr.make 0)
let setup = r.* <- Stag.Code.run
let x : ptr[int] = r.* .< x >.
|};
  [%expect
    {|
    File "a.stag", line 4, characters 26-27:
    4 | let x : ptr[int] = r.* .< x >.
                                  ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Indirect through a helper dereferencing a mutable pointer cell. *)
  check
    {|
let r : ptr[<ptr[int]>{} -> ptr[int]] = Ptr.make (fun _ -> Ptr.make 0)
let setup = r.* <- Stag.Code.run
let run_it c = r.* c
let x : ptr[int] = run_it .< x >.
|};
  [%expect
    {|
    File "a.stag", line 5, characters 29-30:
    5 | let x : ptr[int] = run_it .< x >.
                                     ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Indirect through a mutable array cell. *)
  check
    {|
let a : array[<ptr[int]>{} -> ptr[int]] = [| fun _ -> Ptr.make 0 |]
let setup = a.[0] <- Stag.Code.run
let x : ptr[int] = a.[0] .< x >.
|};
  [%expect
    {|
    File "a.stag", line 4, characters 28-29:
    4 | let x : ptr[int] = a.[0] .< x >.
                                    ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Indirect through a mutable toplevel. *)
  check
    {|
let mut f : <ptr[int]>{} -> ptr[int] = fun _ -> Ptr.make 0
let setup = f <- Stag.Code.run
let x : ptr[int] = f .< x >.
|};
  [%expect
    {|
    File "a.stag", line 4, characters 24-25:
    4 | let x : ptr[int] = f .< x >.
                                ^
    Error: The value of A.x may be needed to compute itself: A.x -> A.x
    |}];
  (* Deep shared DAG of callees must finish in linear time in
     [make_toplevel_reaches_run]. *)
  let dag_defs =
    "let f30 (_ : unit) = 0\n"
    ^ String.concat
        ~sep:"\n"
        (List.init 30 ~f:(fun i ->
           let n = 29 - i in
           sprintf
             "let f%d (_ : unit) = Int.add (f%d ()) (f%d ())"
             n
             (n + 1)
             (n + 1)))
    ^ "\nlet x = let _ = f0 () in .< 1 >.\n"
  in
  check dag_defs;
  [%expect
    {|
    module A : sig
      val f30 : unit -> int
      val f29 : unit -> int
      val f28 : unit -> int
      val f27 : unit -> int
      val f26 : unit -> int
      val f25 : unit -> int
      val f24 : unit -> int
      val f23 : unit -> int
      val f22 : unit -> int
      val f21 : unit -> int
      val f20 : unit -> int
      val f19 : unit -> int
      val f18 : unit -> int
      val f17 : unit -> int
      val f16 : unit -> int
      val f15 : unit -> int
      val f14 : unit -> int
      val f13 : unit -> int
      val f12 : unit -> int
      val f11 : unit -> int
      val f10 : unit -> int
      val f9 : unit -> int
      val f8 : unit -> int
      val f7 : unit -> int
      val f6 : unit -> int
      val f5 : unit -> int
      val f4 : unit -> int
      val f3 : unit -> int
      val f2 : unit -> int
      val f1 : unit -> int
      val f0 : unit -> int
      val x : <int>{..'_a}
    end
    |}]
;;

let%expect_test "places wrapped in Annotated work for &" =
  both
    {|
module M = struct
  type r = { a : int; b : int }
end

let main =
  let mut x : M.r = { a = 1; b = 2 } in
  let pa = &(x : M.r).a in
  pa.* <- 15;
  let pb = &x.b in
  pb.* <- 25;
  print_int x.a;
  print_string " ";
  print_int x.b
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module M : sig
        type r = { a : int; b : int }
      end
      val main : unit
    end
    --- output ---
    15 25
    == runtime_eval
    module A : sig
      module M : sig
        type r = { a : int; b : int }
      end
      val main : unit
    end
    --- output ---
    15 25
    |}]
;;

(* Each interpreter builds the same capture table when a quote is evaluated, and
   checks it when the code runs, at compile time and at run time alike. *)

let%expect_test "running code that embeds a value at an unknown type, at run \
                 time"
  =
  both
    {|
let wrap (x @ portable) = .< let _ = Box.make x in 1 >.
let main =
  print_int (Stag.Code.run (wrap None));
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    Error: a.stag:2:29-52: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    Error: a.stag:2:29-52: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---
    |}]
;;

let%expect_test "running code whose embedded function captures a value at an \
                 unknown type, at run time"
  =
  both
    {|
let wrap (x @ portable) = let f (u : unit) = let _ = Box.make x in 1 in .< f () >.
let main = print_int (Stag.Code.run (wrap None)); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    Error: a.stag:2:75-79: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    Error: a.stag:2:75-79: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---
    |}]
;;

let%expect_test "running code that embeds a polymorphic local, at run time" =
  both
    {|
let wrap (x @ portable) = let id y = let _ = Box.make x in y in .< match (id 1, id true) with (a, _) -> a >.
let main = print_int (Stag.Code.run (wrap 4)); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1
    |}]
;;

let%expect_test "running code embedding closures that hold a value at an \
                 unknown type"
  =
  both
    {|
let mk (x @ portable) = fun (u : unit) -> let _ = Box.make x in 1
let wrap (a @ portable) (b @ portable) = let f @ portable = mk a in let g @ portable = mk b in .< Int.add (f ()) (g ()) >.
let main = print_int (Stag.Code.run (wrap 1 None)); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mk : 'a @ portable -> unit -> int
      val wrap : 'a @ portable -> 'b @ portable -> <int>{..'c}
      val main : unit
    end
    --- output ---
    2

    == runtime_eval
    module A : sig
      val mk : 'a @ portable -> unit -> int
      val wrap : 'a @ portable -> 'b @ portable -> <int>{..'c}
      val main : unit
    end
    --- output ---
    2
    |}]
;;

let%expect_test "running code embedding a computed closure, in data, whose \
                 environment holds a value at an unknown type"
  =
  both
    {|
let wrap (y @ portable) =
  let mk x = fun (u : unit) -> let _ = Box.make x in 1 in
  let p = (mk y, 0) in
  .< match p with (g, _) -> g () >.
let main = print_int (Stag.Code.run (wrap None)); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1
    |}]
;;

let%expect_test "running code embedding a function that runs embedded code \
                 holding a value at an unknown type"
  =
  both
    {|
let wrap (y @ portable) =
  let inner = .< let _ = Box.make y in 1 >. in
  let f (u : unit) = Stag.Code.run inner in
  .< match false with | true -> f () | false -> 7 >.
let main = print_int (Stag.Code.run (wrap None)); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    7

    == runtime_eval
    module A : sig
      val wrap : 'a @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    7
    |}]
;;

let%expect_test "running code embedding closures made at a known and an \
                 unknown type, either way round"
  =
  both
    {|
let mk (x @ portable) = fun (u : unit) -> let _ = Box.make x in 1
let wrap (a @ portable) (b @ portable) =
  let f @ portable = mk a in
  let g @ portable = mk b in
  .< Int.add (f ()) (g ()) >.
let main =
  print_int (Stag.Code.run (wrap 1 None));
  print_int (Stag.Code.run (wrap None 1));
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mk : 'a @ portable -> unit -> int
      val wrap : 'a @ portable -> 'b @ portable -> <int>{..'c}
      val main : unit
    end
    --- output ---
    22

    == runtime_eval
    module A : sig
      val mk : 'a @ portable -> unit -> int
      val wrap : 'a @ portable -> 'b @ portable -> <int>{..'c}
      val main : unit
    end
    --- output ---
    22
    |}]
;;

let%expect_test "running two instances of one quote" =
  both
    {|
let gen n = .< fun x -> Int.add x n >.
let a = Stag.Code.run (gen 1) 1
let b = Stag.Code.run (gen 2) 1
let main = print_int (Int.add a b); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val gen : int -> <int -> int>{..'a}
      val a : int
      val b : int
      val main : unit
    end
    --- output ---
    5

    == runtime_eval
    module A : sig
      val gen : int -> <int -> int>{..'a}
      val a : int
      val b : int
      val main : unit
    end
    --- output ---
    5
    |}]
;;

let%expect_test "a run's check leaves the code value, and earlier runs, alone" =
  (* Each run checks a copy owning every binder it hands the checker, the
     captured ones included: checking the second run at another mode can't reach
     the first run's closure or the code value. *)
  both
    {|
let make (f @ portable) = .< fun (x : int) -> f x >.
let code = make (fun x -> Int.add x 1)
let first = Stag.Code.run code
let second (u : unit) =
  let h @ local = Stag.Code.run code in
  let r = h 20 in
  r
let main =
  print_int (first 1);
  print_endline "";
  print_int (second ());
  print_endline "";
  print_int (first 300);
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val make : (int -> 'a) @ portable -> <int -> 'a>{..'b}
      val code : <int -> int>{}
      val first : int -> int
      val second : unit -> int
      val main : unit
    end
    --- output ---
    2
    21
    301

    == runtime_eval
    module A : sig
      val make : (int -> 'a) @ portable -> <int -> 'a>{..'b}
      val code : <int -> int>{}
      val first : int -> int
      val second : unit -> int
      val main : unit
    end
    --- output ---
    2
    21
    301
    |}]
;;

let%expect_test "code values built from one template, spliced together" =
  (* Their binders and captures share the template's numbers until embedding
     renames them (see [Static_lift.Template]). *)
  both
    {|
let show_expr (e : Stag.Expr.t) : string =
  match e with
  | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  | Stag.Expr.Var (Stag.Path.Name s, _) -> s
  | Stag.Expr.Var (Stag.Path.Ref r, _) -> Stag.Value_ref.name r
  | Stag.Expr.App p ->
    (match p.* with
     | f, x -> String.concat "" ["("; show_expr f; " "; show_expr x; ")"])
  | Stag.Expr.Let p ->
    (match p.* with
     | x, _, _, _, e, in_ ->
       String.concat "" ["(let "; x; " = "; show_expr e; " in "; show_expr in_; ")"])
  | Stag.Expr.Fun p ->
    (match p.* with
     | _, Cons b, body ->
       (match b.* with
        | (y, _), _ -> String.concat "" ["(fun "; y; " -> "; show_expr body; ")"])
     | _, Nil, body -> show_expr body)
  | _ -> "_"
let mk (n @ portable) = .< let x = n in fun (y : int) -> Int.add (Int.mul x 10) y >.
let a = mk 1
let b = mk 3
let side_by_side = .< Int.add ((.~a) 2) ((.~b) 4) >.
let nested = .< let f = .~a in let g = .~b in Int.add (f 2) (g 4) >.
let plain (u : unit) = .< let x = 5 in fun (y : int) -> Int.add x y >.
let plain_nested = .< let f = .~(plain ()) in let g = .~(plain ()) in Int.add (f 1) (g 2) >.
let main =
  print_endline (show_expr (Stag.Code.erase plain_nested));
  print_int (Stag.Code.run side_by_side);
  print_endline "";
  print_int (Stag.Code.run nested);
  print_endline "";
  print_int (Stag.Code.run plain_nested);
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val show_expr : Stag.Expr.t -> string
      val mk : int @ portable -> <int -> int>{..'a}
      val a : <int -> int>{-f; ..'_a} where ..'_a <= {} except [f], ..'_a <= {} except [f]
      val b : <int -> int>{-f; -g; ..'_a} where ..'_a <= {} except [f; g], ..'_a <= {} except [f; g]
      val side_by_side : <int>{}
      val nested : <int>{}
      val plain : unit -> <int -> int>{..'a}
      val plain_nested : <int>{}
      val main : unit
    end
    --- output ---
    (let f = (let x = 5 in (fun y -> ((add x) y))) in (let g = (let x = 5 in (fun y -> ((add x) y))) in ((add (f 1)) (g 2))))
    46
    46
    13

    == runtime_eval
    module A : sig
      val show_expr : Stag.Expr.t -> string
      val mk : int @ portable -> <int -> int>{..'a}
      val a : <int -> int>{-f; ..'_a} where ..'_a <= {} except [f], ..'_a <= {} except [f]
      val b : <int -> int>{-f; -g; ..'_a} where ..'_a <= {} except [f; g], ..'_a <= {} except [f; g]
      val side_by_side : <int>{}
      val nested : <int>{}
      val plain : unit -> <int -> int>{..'a}
      val plain_nested : <int>{}
      val main : unit
    end
    --- output ---
    (let f = (let x = 5 in (fun y -> ((add x) y))) in (let g = (let x = 5 in (fun y -> ((add x) y))) in ((add (f 1)) (g 2))))
    46
    46
    13
    |}]
;;

let%expect_test "running code embedding a local that is polymorphic only in \
                 its modes, which reaches a value at an unknown type"
  =
  both
    {|
let mk _ = fun z -> z
let q_and_h =
  let f = mk () in
  let h (_ : 'b) = let _ = Box.make f in 42 in
  (f, .< h 1 >.)
let a = .~(match q_and_h with (_, q) -> q)
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 7, characters 8-42:
    7 | let a = .~(match q_and_h with (_, q) -> q)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The code embeds f, of type '_a -> '_a, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

    == runtime_eval
    File "a.stag", line 7, characters 8-42:
    7 | let a = .~(match q_and_h with (_, q) -> q)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The code embeds f, of type '_a -> '_a, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type
    |}]
;;

let%expect_test "running polymorphic code at two types" =
  both
    {|
let c = .< fun k -> Stag.Code.run k >.
let a : int = Stag.Code.run c .< 1 >.
let b : string = Stag.Code.run c .< "s" >.
let main = print_int a; print_endline b
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val c : <<'a>{} -> 'a>{..'b}
      val a : int
      val b : string
      val main : unit
    end
    --- output ---
    1s

    == runtime_eval
    module A : sig
      val c : <<'a>{} -> 'a>{..'b}
      val a : int
      val b : string
      val main : unit
    end
    --- output ---
    1s
    |}]
;;

let%expect_test "running code that builds code, at two types" =
  both
    {|
let c = .< fun (x @ portable) -> .< x >. >.
let a : int = Stag.Code.run (Stag.Code.run c 1)
let b : string = Stag.Code.run (Stag.Code.run c "s")
let main = print_int a; print_endline b
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val c : <'a @ portable -> <'a>{..'b}>{..'c}
      val a : int
      val b : string
      val main : unit
    end
    --- output ---
    1s

    == runtime_eval
    module A : sig
      val c : <'a @ portable -> <'a>{..'b}>{..'c}
      val a : int
      val b : string
      val main : unit
    end
    --- output ---
    1s
    |}]
;;

let%expect_test "running code that builds code embedding a value at a known \
                 type, then at an unknown one"
  =
  both
    {|
let c = .< fun (x @ portable) -> .< let _ = Box.make x in 1 >. >.
let first = Stag.Code.run (Stag.Code.run c 1)
let wrap (y @ portable) = Stag.Code.run (Stag.Code.run c y)
let main = print_int (wrap None); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val c : <'a @ portable -> <int>{..'b}>{..'c}
      val first : int
      val wrap : 'a @ portable -> int
      val main : unit
    end
    Error: a.stag:2:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---

    == runtime_eval
    module A : sig
      val c : <'a @ portable -> <int>{..'b}>{..'c}
      val first : int
      val wrap : 'a @ portable -> int
      val main : unit
    end
    Error: a.stag:2:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---
    |}]
;;

let%expect_test "running code that builds code embedding a value at an unknown \
                 type"
  =
  both
    {|
let c = .< fun (x @ portable) -> .< let _ = Box.make x in 1 >. >.
let wrap (y @ portable) = Stag.Code.run (Stag.Code.run c y)
let main = print_int (wrap None); print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val c : <'a @ portable -> <int>{..'b}>{..'c}
      val wrap : 'a @ portable -> int
      val main : unit
    end
    Error: a.stag:2:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---

    == runtime_eval
    module A : sig
      val c : <'a @ portable -> <int>{..'b}>{..'c}
      val wrap : 'a @ portable -> int
      val main : unit
    end
    Error: a.stag:2:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
    --- output ---
    |}]
;;

let%expect_test "running code adds nothing to the engines' tables per run" =
  let growth ~code ~run =
    let sizes ~interpreter ~table_sizes runs =
      let source =
        sprintf
          {|
let code = %s
let loop n =
  match n with
  | 0 -> ()
  | _ -> let _ = %s in loop (Int.sub n 1)
let main = loop %d
|}
          code
          run
          runs
      in
      match
        Driver.check_files
          ~interpreter
          [ { Source_file.path = "a.stag"; contents = source } ]
      with
      | Error errors ->
        raise_s [%message "did not check" (errors : Driver.Error.t list)]
      | Ok driver ->
        ok_exn (Driver.eval driver);
        table_sizes (Driver.interpreter driver)
    in
    let growth ~interpreter ~table_sizes =
      List.filter_map
        (List.zip_exn
           (sizes ~interpreter ~table_sizes 1)
           (sizes ~interpreter ~table_sizes 50))
        ~f:(fun ((name, one), (_, fifty)) ->
          if fifty = one then None else Some (name, fifty - one))
    in
    print_s
      [%sexp
        { treewalk =
            (growth
               ~interpreter:Treewalk.interpreter
               ~table_sizes:(fun interpreter ->
                 Treewalk.table_sizes (Treewalk.of_interpreter interpreter))
             : (string * int) list)
        ; runtime_eval =
            (growth
               ~interpreter:Stag_runtime_eval.interpreter
               ~table_sizes:(fun interpreter ->
                 let runtime_eval =
                   Stag_runtime_eval.of_interpreter interpreter
                 in
                 let (_ : Stag_runtime.Rt.Gc_stats.t) =
                   Stag_runtime_eval.collect runtime_eval
                 in
                 Stag_runtime_eval.Lower.table_sizes
                   (Stag_runtime_eval.lower runtime_eval))
             : (string * int) list)
        }]
  in
  growth
    ~code:
      ".< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) (id 2) >."
    ~run:"Stag.Code.run code";
  [%expect {| ((treewalk ()) (runtime_eval ())) |}];
  growth
    ~code:".< fun (x @ portable) -> Stag.Code.run .< Int.add x 1 >. >."
    ~run:"Stag.Code.run code 1";
  [%expect {| ((treewalk ()) (runtime_eval ())) |}];
  growth ~code:".< Int.add 1 2 >." ~run:"Stag.Code.run code";
  [%expect {| ((treewalk ()) (runtime_eval ())) |}]
;;

(* The live heap after [Gc.compact], with the program run [few] and [many]
   times: what each run keeps, in bytes, if more than a word or so per run
   (tables that grow by doubling and level off keep nothing per run). *)
let%expect_test "running code keeps no memory per run" =
  let live ~interpreter ~collect ~defs ~code ~run runs =
    let source =
      sprintf
        {|
%s
let code = %s
let loop n =
  match n with
  | 0 -> ()
  | _ -> let _ = %s in loop (Int.sub n 1)
let main = loop %d
|}
        defs
        code
        run
        runs
    in
    match
      Driver.check_files
        ~interpreter
        [ { Source_file.path = "a.stag"; contents = source } ]
    with
    | Error errors ->
      raise_s [%message "did not check" (errors : Driver.Error.t list)]
    | Ok driver ->
      ok_exn (Driver.eval driver);
      (* Weak tables drop what OCaml has found dead. *)
      Gc.full_major ();
      collect (Driver.interpreter driver);
      Gc.compact ();
      let words = (Gc.stat ()).live_words in
      ignore (Sys.opaque_identity driver : Driver.t);
      words
  in
  let few = 100
  and many = 400 in
  let kept ~defs ~code ~run =
    List.map
      [ ( "treewalk"
        , Treewalk.interpreter
        , fun interpreter ->
            Treewalk.collect (Treewalk.of_interpreter interpreter) )
      ; ( "runtime_eval"
        , Stag_runtime_eval.interpreter
        , fun interpreter ->
            ignore
              (Stag_runtime_eval.collect
                 (Stag_runtime_eval.of_interpreter interpreter)
               : Stag_runtime.Rt.Gc_stats.t) )
      ]
      ~f:(fun (engine, interpreter, collect) ->
        (* Once first, so that what the first run in the process sets up once
           (eg. tables that grow to their size) is not counted. *)
        ignore (live ~interpreter ~collect ~defs ~code ~run few : int);
        let bytes_per_run =
          (live ~interpreter ~collect ~defs ~code ~run many
           - live ~interpreter ~collect ~defs ~code ~run few)
          * 8
          / (many - few)
        in
        engine, if bytes_per_run < 16 then "nothing" else "some")
  in
  let cases =
    [ ( "polymorphic local"
      , ""
      , ".< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) (id 2) >."
      , "Stag.Code.run code" )
    ; ( "building code"
      , ""
      , ".< fun (x @ portable) -> Stag.Code.run .< Int.add x 1 >. >."
      , "Stag.Code.run code 1" )
    ; "plain", "", ".< Int.add 1 2 >.", "Stag.Code.run code"
    ; ( "a toplevel function of a mode not generalized"
      , "let f = let k = Ptr.make 0 in fun (x : int) -> Int.add x k.*"
      , ".< f 1 >."
      , "Stag.Code.run code" )
    ; ( "a toplevel cell of a function"
      , "let cell = Ptr.make (fun (x : int) -> x)"
      , ".< (cell.*) 1 >."
      , "Stag.Code.run code" )
    ; ( "a toplevel function given a function"
      , "let g = let k = Ptr.make 0 in fun (h : int -> int) -> h k.*"
      , ".< g (fun y -> Int.add y 1) >."
      , "Stag.Code.run code" )
    ; ( "a captured local"
      , "let make (f @ portable) = .< fun (x : int) -> f x >."
      , "make (fun x -> Int.add x 1)"
      , "(Stag.Code.run code) 1" )
    ]
  in
  print_s
    [%sexp
      (List.map cases ~f:(fun (name, defs, code, run) ->
         name, kept ~defs ~code ~run)
       : (string * (string * string) list) list)];
  [%expect
    {|
    (("polymorphic local" ((treewalk nothing) (runtime_eval nothing)))
     ("building code" ((treewalk nothing) (runtime_eval nothing)))
     (plain ((treewalk nothing) (runtime_eval nothing)))
     ("a toplevel function of a mode not generalized"
      ((treewalk nothing) (runtime_eval nothing)))
     ("a toplevel cell of a function"
      ((treewalk nothing) (runtime_eval nothing)))
     ("a toplevel function given a function"
      ((treewalk nothing) (runtime_eval nothing)))
     ("a captured local" ((treewalk nothing) (runtime_eval nothing))))
    |}]
;;

let%expect_test "what a run makes outlives it, its run freed only after" =
  (* [churn] runs code with functions many times, so runs are collected and
     freed meanwhile. *)
  both
    {|
let churn (n : int) =
  let loop n =
    match n with
    | 0 -> 0
    | _ ->
      let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) (id 2) >. in
      loop (Int.sub n 1)
  in
  loop n
exception Carried of (int -> int)
let closure = Stag.Code.run .< let k = Ptr.make 1 in fun (x : int) -> Int.add x k.* >.
let partial = (Stag.Code.run .< let k = Ptr.make 2 in fun (a : int) (b : int) -> Int.add (Int.add a b) k.* >.) 10
let raised =
  match Stag.Code.run .< let k = Ptr.make 3 in Int.add 0 (raise (Carried (fun (x : int) -> Int.add x k.*))) >. with
  | exception Carried f -> f
  | n -> fun (x : int) -> n
let code = Stag.Code.run .< fun (x @ portable) -> .< let id y = y in Int.add (id x) 4 >. >.
let built = code 100
let tail_called =
  let go (u : unit) =
    (Stag.Code.run
       .< let last (x : int) = Int.add x 1 in
          let helper (x : int) = let _ = churn 300 in last x in
          fun (u : unit) -> helper 41 >.) ()
  in
  go ()
let main =
  let _ = churn 300 in
  print_int (closure 100);
  print_string " ";
  print_int (partial 20);
  print_string " ";
  print_int (raised 100);
  print_string " ";
  print_int (Stag.Code.run built);
  print_string " ";
  print_int tail_called
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val churn : int -> int
      exception Carried of (int -> int)
      val closure : int -> int
      val partial : int -> int
      val raised : int -> int
      val code : int @ portable -> <int>{}
      val built : <int>{}
      val tail_called : int
      val main : unit
    end
    --- output ---
    101 32 103 104 42
    == runtime_eval
    module A : sig
      val churn : int -> int
      exception Carried of (int -> int)
      val closure : int -> int
      val partial : int -> int
      val raised : int -> int
      val code : int @ portable -> <int>{}
      val built : <int>{}
      val tail_called : int
      val main : unit
    end
    --- output ---
    101 32 103 104 42
    |}]
;;

let%expect_test "code built by run code uses the run's polymorphic locals, \
                 later"
  =
  (* The inner code specialises [id] and [h] afresh when it runs, after the run
     that made them has ended and, with [churn], after many other runs were
     freed. *)
  both
    {|
let churn (n : int) =
  let loop n =
    match n with
    | 0 -> 0
    | _ ->
      let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) (id 2) >. in
      loop (Int.sub n 1)
  in
  loop n
let c = .< let id x = x in .< Int.add (id 1) (String.length (id "ab")) >. >.
let d = .< let k = 5 in let h (x : int) = Int.add x k in .< h 1 >. >.
let now = Int.add (Stag.Code.run (Stag.Code.run c)) (Stag.Code.run (Stag.Code.run d))
let inner_c = Stag.Code.run c
let inner_d = Stag.Code.run d
let main =
  let _ = churn 300 in
  print_int now;
  print_string " ";
  print_int (Stag.Code.run inner_c);
  print_string " ";
  print_int (Stag.Code.run inner_d);
  print_string " ";
  print_int (Stag.Code.run inner_c)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val churn : int -> int
      val c : <<int>{..'a}>{..'b}
      val d : <<int>{..'a}>{..'b}
      val now : int
      val inner_c : <int>{}
      val inner_d : <int>{}
      val main : unit
    end
    --- output ---
    9 3 6 3
    == runtime_eval
    module A : sig
      val churn : int -> int
      val c : <<int>{..'a}>{..'b}
      val d : <<int>{..'a}>{..'b}
      val now : int
      val inner_c : <int>{}
      val inner_d : <int>{}
      val main : unit
    end
    --- output ---
    9 3 6 3
    |}]
;;

let%expect_test "code built by run code keeps its binders, however deep" =
  (* Each level's code refers to polymorphic locals of the runs that built it,
     which refer to others (in Runtime_eval, [twice] referring to the capture
     [pair] was once looked up in the global persistent table, gone once the run
     that added it was freed); and a closure a run returns keeps code that uses
     them. All run after the runs that made them ended and many others were
     freed. *)
  both
    {|
let churn (n : int) =
  let loop n =
    match n with
    | 0 -> 0
    | _ ->
      let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) (id 2) >. in
      loop (Int.sub n 1)
  in
  loop n
let c3 =
  .< let id x = x in
     let pair y = (id y, id y) in
     .< let twice z = pair z in
        .< match twice (id "abc") with | (a, _) -> Int.add (String.length a) (match pair 4 with | (n, _) -> n) >. >. >.
let mk = Stag.Code.run .< let id x = x in let k = 10 in fun (u : unit) -> .< Int.add (id k) (String.length (id "z")) >. >.
let level2 = Stag.Code.run c3
let level1 = Stag.Code.run level2
let main =
  let _ = churn 300 in
  print_int (Stag.Code.run level1);
  print_string " ";
  print_int (Stag.Code.run (Stag.Code.run (Stag.Code.run c3)));
  print_string " ";
  let _ = churn 300 in
  print_int (Stag.Code.run (mk ()));
  print_string " ";
  print_int (Stag.Code.run .< Int.add .~(mk ()) .~(Stag.Code.run level2) >.)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val churn : int -> int
      val c3 : <<<int>{..'a}>{..'b}>{..'c}
      val mk : unit -> <int>{}
      val level2 : <<int>{}>{}
      val level1 : <int>{}
      val main : unit
    end
    --- output ---
    7 7 11 18
    == runtime_eval
    module A : sig
      val churn : int -> int
      val c3 : <<<int>{..'a}>{..'b}>{..'c}
      val mk : unit -> <int>{}
      val level2 : <<int>{}>{}
      val level1 : <int>{}
      val main : unit
    end
    --- output ---
    7 7 11 18
    |}]
;;

let%expect_test "portable toplevels in Stag.Code.run match static check" =
  check
    {|
let snd p = match p with (_, y) -> y
let one = Int.add 1 0
let main =
  print_int
    (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.)
|};
  check
    {|
let b = Box.make 1
let main = print_int (Stag.Code.run .< (b : box[int] @ static) >.).*
|};
  check
    {|
let s @ portable external = "a"
let main = print_endline (Stag.Code.run .< (s : string @ gc) >.)
|};
  both
    {|
let snd p = match p with (_, y) -> y
let one = 1
let b = Box.make 2
let s @ portable external = "ext"
let main =
  print_int
    (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.);
  print_string " ";
  print_int (Stag.Code.run .< (b : box[int] @ portable gc) >.).*;
  print_string " ";
  print_int (Stag.Code.run (Stag.Code.run .< let x = b in .< x >. >.)).*;
  print_string " ";
  print_endline (Stag.Code.run .< (s : string @ portable external) >.)
|};
  [%expect
    {|
    File "a.stag", line 6, characters 19-87:
    6 |     (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.)
                           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This expression has type bool but an expression was expected of type int
    File "a.stag", line 6, characters 83-84:
    6 |     (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.)
                                                                                           ^
    Error: This expression has type int but an expression was expected of type bool
    File "a.stag", line 3, characters 55-61:
    3 | let main = print_int (Stag.Code.run .< (b : box[int] @ static) >.).*
                                                               ^^^^^^
    Error: This is gc, because Box.make allocates it at run time, then the function returns it (at a.stag:2:8-18), then A.b is used (at a.stag:3:39-62), but must be at most static, because it is annotated static (at a.stag:3:55-61)
    File "a.stag", line 3, characters 57-59:
    3 | let main = print_endline (Stag.Code.run .< (s : string @ gc) >.)
                                                                 ^^
    Error: This is external, because it is annotated external (at a.stag:2:8-25), then A.s is used (at a.stag:3:43-60), but must be at most gc, because it is annotated gc (at a.stag:3:57-59)
    == treewalk
    module A : sig
      val snd : 'a * 'b -> 'b
      val one : int
      val b : box[int]
      val s : string
      val main : unit
    end
    --- output ---
    3 2 2 ext

    == runtime_eval
    module A : sig
      val snd : 'a * 'b -> 'b
      val one : int
      val b : box[int]
      val s : string
      val main : unit
    end
    --- output ---
    3 2 2 ext
    |}]
;;

let%expect_test "captured non-const locals are lifted in Stag.Code.run" =
  both
    {|
let snd p = match p with (_, y) -> y
let from_param (x : int) =
  Stag.Code.run .< let p = (x, fun y -> y) in let _ = (snd p) true in (snd p) 3 >.
let from_box (b : box[int] @ portable) =
  Stag.Code.run .< (b : box[int] @ static) >.
let from_closure (x : int) =
  let g y = (x, y) in
  Stag.Code.run .< let p = (g, fun z -> z) in let _ = (snd p) true in (snd p) 3 >.
let from_read_only (p : Unsafe.Raw_ptr.t @ read_only) =
  let _ : Unsafe.Raw_ptr.t @ read_only =
    Stag.Code.run .< (p : Unsafe.Raw_ptr.t @ const static read_only) >.
  in
  Stag.Code.run .< let pair = (p, fun y -> y) in let _ = (snd pair) true in (snd pair) 4 >.
let main =
  let one = Int.add 1 0 in
  print_int
    (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.);
  print_string " ";
  print_int (from_param 10);
  print_string " ";
  print_int (from_box (Box.make 20)).*;
  print_string " ";
  print_int (from_closure 30);
  print_string " ";
  let ro @ read_only = Unsafe.Raw_ptr.of_int 5 in
  print_int (from_read_only ro)
|};
  check
    {|
let bad (p : Unsafe.Raw_ptr.t @ read_only) =
  Stag.Code.run .< (p : Unsafe.Raw_ptr.t @ writable) >.
|};
  check
    {|
let bad (p : Unsafe.Raw_ptr.t @ read_only) : Unsafe.Raw_ptr.t @ writable =
  Stag.Code.run .< p >.
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val snd : 'a * 'b -> 'b
      val from_param : int -> int
      val from_box : box[int] @ portable -> box[int]
      val from_closure : int -> int
      val from_read_only : Unsafe.Raw_ptr.t @ read_only -> int
      val main : unit
    end
    --- output ---
    3 3 20 3 4
    == runtime_eval
    module A : sig
      val snd : 'a * 'b -> 'b
      val from_param : int -> int
      val from_box : box[int] @ portable -> box[int]
      val from_closure : int -> int
      val from_read_only : Unsafe.Raw_ptr.t @ read_only -> int
      val main : unit
    end
    --- output ---
    3 3 20 3 4
    File "a.stag", line 3, characters 43-51:
    3 |   Stag.Code.run .< (p : Unsafe.Raw_ptr.t @ writable) >.
                                                   ^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:2:32-41), then p is passed to the function (at a.stag:3:2-55), then p is lifted into the code (at a.stag:3:19-52), but must be at most writable, because it is annotated writable (at a.stag:3:43-51)
    File "a.stag", line 3, characters 2-23:
    3 |   Stag.Code.run .< p >.
          ^^^^^^^^^^^^^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:2:32-41), then p is passed to the function (at a.stag:3:2-23), then p is lifted into the code (at a.stag:3:19-20), then Stag.Code.run gives it, then the function returns it, by a tail call (at a.stag:3:2-23), but must be at most writable, because it is annotated writable (at a.stag:2:64-72)
    |}]
;;

let%expect_test "compile-time splice with inner fixed modes and re-captured \
                 embedded locals in Stag.Code.run"
  =
  both
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) =
  .< let b = Box.make 1 in let r = f b in Int.add r 0 >.
let run_it (_ : unit) = .~(mk f_global)
let main =
  let _ = run_it () in
  let _ = stack_ (Box.make 999) in
  print_int escape.*.*
|};
  (* Polymorphic capture with outer fixed locality in [Stag.Code.run]: the boxes
     passed to [g] must be heap-allocated, not stack-allocated. *)
  both
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let snd p = match p with (_, y) -> y
let mk (f : (box[int] @ 'm -> int) @ portable) =
  let g x b = (x, f b) in
  .<
    let a = g 1 (Box.make 2) in
    let c = g true (Box.make 3) in
    Int.add (snd a) (snd c)
  >.
let run_it (_ : unit) = Stag.Code.run (mk f_global)
let main =
  let _ = run_it () in
  let _ = stack_ (Box.make 999) in
  print_int escape.*.*
|};
  (* Re-captured compile-time embedded local evaluated with [Stag.Code.run]:
     both [modes.fixed] and [read_only] binding mode are preserved across
     Treewalk and Runtime_eval. *)
  both
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) =
  .< .< let b = Box.make 1 in let r = f b in Int.add r 0 >. >.
let c = .~(mk f_global)
let run_it (_ : unit) = Stag.Code.run c
let main =
  let _ = run_it () in
  let _ = stack_ (Box.make 999) in
  print_int escape.*.*
|};
  both
    {|
let mk (p : Unsafe.Raw_ptr.t @ 'm) = .< .< p >. >.
let c = .~(let p @ read_only = Unsafe.Raw_ptr.of_int 5 in mk p)
let main =
  let _ : Unsafe.Raw_ptr.t @ read_only = Stag.Code.run c in
  print_endline "ok"
|};
  both
    {|
let mk (p : Unsafe.Raw_ptr.t @ 'm) = .< .< p >. >.
let c = .~(let p @ read_only = Unsafe.Raw_ptr.of_int 5 in mk p)
let main =
  let _ = Stag.Code.run .< let x = .~c in (x : Unsafe.Raw_ptr.t @ writable) >. in
  ()
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val mk : (box[int] -> int) @ portable -> <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    1
    == runtime_eval
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val mk : (box[int] -> int) @ portable -> <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    1
    == treewalk
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val snd : 'a * 'b -> 'b
      val mk : (box[int] -> int) @ portable -> <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    3
    == runtime_eval
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val snd : 'a * 'b -> 'b
      val mk : (box[int] -> int) @ portable -> <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    3
    == treewalk
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val mk : (box[int] -> int) @ portable -> <<int>{..'a}>{..'b}
      val c : <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    1
    == runtime_eval
    module A : sig
      val escape : ptr[box[int]]
      val f_global : box[int] -> int
      val mk : (box[int] -> int) @ portable -> <<int>{..'a}>{..'b}
      val c : <int>{..'a}
      val run_it : unit -> int
      val main : unit
    end
    --- output ---
    1
    == treewalk
    module A : sig
      val mk : Unsafe.Raw_ptr.t -> <<Unsafe.Raw_ptr.t>{..'a}>{..'b}
      val c : <Unsafe.Raw_ptr.t @ read_only>{..'a}
      val main : unit
    end
    --- output ---
    ok

    == runtime_eval
    module A : sig
      val mk : Unsafe.Raw_ptr.t -> <<Unsafe.Raw_ptr.t>{..'a}>{..'b}
      val c : <Unsafe.Raw_ptr.t @ read_only>{..'a}
      val main : unit
    end
    --- output ---
    ok

    == treewalk
    File "a.stag", line 5, characters 66-74:
    5 |   let _ = Stag.Code.run .< let x = .~c in (x : Unsafe.Raw_ptr.t @ writable) >. in
                                                                          ^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:19-28), then p is used (at a.stag:3:61-62), then it is passed to a function (at a.stag:3:58-62), then p is passed to the function (at a.stag:2:37-50), then p is lifted into the code (at a.stag:2:43-44), then it is the value of the spliced code (at a.stag:5:35-38), then x is used (at a.stag:5:42-75), but must be at most writable, because it is annotated writable (at a.stag:5:66-74)

    == runtime_eval
    File "a.stag", line 5, characters 66-74:
    5 |   let _ = Stag.Code.run .< let x = .~c in (x : Unsafe.Raw_ptr.t @ writable) >. in
                                                                          ^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:3:19-28), then p is used (at a.stag:3:61-62), then it is passed to a function (at a.stag:3:58-62), then p is passed to the function (at a.stag:2:37-50), then p is lifted into the code (at a.stag:2:43-44), then it is the value of the spliced code (at a.stag:5:35-38), then x is used (at a.stag:5:42-75), but must be at most writable, because it is annotated writable (at a.stag:5:66-74)
    |}]
;;

let%expect_test "nested quotes and Stag.Code.run with read_only locals and \
                 portable toplevels"
  =
  both
    {|
let from_read_only (p : Unsafe.Raw_ptr.t @ read_only) =
  Stag.Code.run
    (Stag.Code.run .< .< (p : Unsafe.Raw_ptr.t @ const static read_only) >. >.)
let poly_read_only (p : Unsafe.Raw_ptr.t @ 'm) =
  Stag.Code.run (Stag.Code.run .< .< p >. >.)
let one = Int.add 1 0
let ro @ read_only = Unsafe.Raw_ptr.of_int 7
let q_ro : <<Unsafe.Raw_ptr.t @ read_only>{..'a}>{..'b} @ writable =
  .< .< ro >. >.
let main =
  let p @ read_only = Unsafe.Raw_ptr.of_int 5 in
  let _ : Unsafe.Raw_ptr.t @ read_only = from_read_only p in
  let _ : Unsafe.Raw_ptr.t @ read_only = poly_read_only p in
  let f = Stag.Code.run .< fun (_ : unit) -> one >. in
  let _ : Unsafe.Raw_ptr.t @ read_only = Stag.Code.run (Stag.Code.run q_ro) in
  print_int (f ())
|};
  check
    {|
let bad (p : Unsafe.Raw_ptr.t @ read_only) =
  Stag.Code.run (Stag.Code.run .< .< (p : Unsafe.Raw_ptr.t @ writable) >. >.)
|};
  check
    {|
let bad (p : Unsafe.Raw_ptr.t @ read_only) : Unsafe.Raw_ptr.t @ writable =
  Stag.Code.run (Stag.Code.run .< .< p >. >.)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val from_read_only : Unsafe.Raw_ptr.t @ read_only -> Unsafe.Raw_ptr.t @ read_only
      val poly_read_only : Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t
      val one : int
      val ro : Unsafe.Raw_ptr.t
      val q_ro : <<Unsafe.Raw_ptr.t @ read_only>{..'a}>{..'b}
      val main : unit
    end
    --- output ---
    1
    == runtime_eval
    module A : sig
      val from_read_only : Unsafe.Raw_ptr.t @ read_only -> Unsafe.Raw_ptr.t @ read_only
      val poly_read_only : Unsafe.Raw_ptr.t -> Unsafe.Raw_ptr.t
      val one : int
      val ro : Unsafe.Raw_ptr.t
      val q_ro : <<Unsafe.Raw_ptr.t @ read_only>{..'a}>{..'b}
      val main : unit
    end
    --- output ---
    1
    File "a.stag", line 3, characters 61-69:
    3 |   Stag.Code.run (Stag.Code.run .< .< (p : Unsafe.Raw_ptr.t @ writable) >. >.)
                                                                     ^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:2:32-41), then p is passed to the function (at a.stag:3:2-77), then p is lifted into the code (at a.stag:3:37-70), but must be at most writable, because it is annotated writable (at a.stag:3:61-69)
    File "a.stag", line 3, characters 2-45:
    3 |   Stag.Code.run (Stag.Code.run .< .< p >. >.)
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is read_only, because it is annotated read_only (at a.stag:2:32-41), then p is passed to the function (at a.stag:3:2-45), then p is lifted into the code (at a.stag:3:37-38), then Stag.Code.run gives it, then the function returns it, by a tail call (at a.stag:3:2-45), but must be at most writable, because it is annotated writable (at a.stag:2:64-72)
    |}]
;;

let%expect_test "nested Stag.Code.run preserves fixed inner modes on \
                 re-captured values"
  =
  both
    {|
let mk (f : (box[int] @ 'm -> int) @ portable) = .< .< f >. >.
let f_local (b : box[int] @ local) = b.*
let main =
  let q = Stag.Code.run (mk f_local) in
  let f = Stag.Code.run q in
  print_int (f (stack_ (Box.make 42)))
|};
  both
    {|
let mk_ro (f : (Unsafe.Raw_ptr.t @ 'm -> int) @ portable) = .< .< f >. >.
let f_ro (_ : Unsafe.Raw_ptr.t @ read_only) = 7
let main =
  let q = Stag.Code.run (mk_ro f_ro) in
  let f = Stag.Code.run q in
  let p @ read_only = Unsafe.Raw_ptr.of_int 1 in
  print_int (f p)
|};
  both
    {|
let mk_ho_ro (h : ((unit -> Unsafe.Raw_ptr.t @ 'm) -> int) @ portable) =
  .< .< h >. >.
let ro @ read_only = Unsafe.Raw_ptr.of_int 7
let f_ro (_ : unit) : Unsafe.Raw_ptr.t @ read_only = ro
let h_ro (g : unit -> Unsafe.Raw_ptr.t @ read_only) =
  let _ : Unsafe.Raw_ptr.t @ read_only = g () in
  11
let main =
  print_int
    (Stag.Code.run
       .< let q = Stag.Code.run (mk_ho_ro h_ro) in
          let h = Stag.Code.run q in
          h f_ro >.)
|};
  both
    {|
let mk_ho_loc (h : ((unit -> box[int] @ 'm) -> int) @ portable) =
  .< .< h >. >.
let f_loc (_ : unit) = exclave_ (stack_ (Box.make 99))
let h_loc (g : unit -> box[int] @ local) = (g ()).*
let main =
  print_int
    (Stag.Code.run
       .< let q = Stag.Code.run (mk_ho_loc h_loc) in
          let h = Stag.Code.run q in
          h f_loc >.)
|};
  both
    {|
let mk_ro (f : (unit -> Unsafe.Raw_ptr.t @ 'm) @ portable) = .< .< f >. >.
let ro @ read_only = Unsafe.Raw_ptr.of_int 7
let f_ro (_ : unit) : Unsafe.Raw_ptr.t @ read_only = ro
let main =
  let q = Stag.Code.run (mk_ro f_ro) in
  let f : unit -> Unsafe.Raw_ptr.t @ read_only = Stag.Code.run q in
  let _ : Unsafe.Raw_ptr.t @ read_only = f () in
  print_endline "ok"
|};
  both
    {|
let mk_loc (f : (unit -> box[int] @ 'm) @ portable) = .< .< f >. >.
let f_loc (_ : unit) = exclave_ (stack_ (Box.make 99))
let main =
  let q = Stag.Code.run (mk_loc f_loc) in
  let f : unit -> box[int] @ local = Stag.Code.run q in
  print_int (f ()).*
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mk : (box[int] -> int) @ portable -> <<box[int] -> int>{..'a}>{..'b}
      val f_local : box[int] @ local -> int
      val main : unit
    end
    --- output ---
    42
    == runtime_eval
    module A : sig
      val mk : (box[int] -> int) @ portable -> <<box[int] -> int>{..'a}>{..'b}
      val f_local : box[int] @ local -> int
      val main : unit
    end
    --- output ---
    42
    == treewalk
    module A : sig
      val mk_ro : (Unsafe.Raw_ptr.t -> int) @ portable -> <<Unsafe.Raw_ptr.t -> int>{..'a}>{..'b}
      val f_ro : Unsafe.Raw_ptr.t @ read_only -> int
      val main : unit
    end
    --- output ---
    7
    == runtime_eval
    module A : sig
      val mk_ro : (Unsafe.Raw_ptr.t -> int) @ portable -> <<Unsafe.Raw_ptr.t -> int>{..'a}>{..'b}
      val f_ro : Unsafe.Raw_ptr.t @ read_only -> int
      val main : unit
    end
    --- output ---
    7
    == treewalk
    module A : sig
      val mk_ho_ro : ((unit -> Unsafe.Raw_ptr.t) -> int) @ portable -> <<(unit -> Unsafe.Raw_ptr.t) -> int>{..'a}>{..'b}
      val ro : Unsafe.Raw_ptr.t
      val f_ro : unit -> Unsafe.Raw_ptr.t @ read_only
      val h_ro : (unit -> Unsafe.Raw_ptr.t @ read_only) -> int
      val main : unit
    end
    --- output ---
    11
    == runtime_eval
    module A : sig
      val mk_ho_ro : ((unit -> Unsafe.Raw_ptr.t) -> int) @ portable -> <<(unit -> Unsafe.Raw_ptr.t) -> int>{..'a}>{..'b}
      val ro : Unsafe.Raw_ptr.t
      val f_ro : unit -> Unsafe.Raw_ptr.t @ read_only
      val h_ro : (unit -> Unsafe.Raw_ptr.t @ read_only) -> int
      val main : unit
    end
    --- output ---
    11
    == treewalk
    module A : sig
      val mk_ho_loc : ((unit -> box[int]) -> int) @ portable -> <<(unit -> box[int]) -> int>{..'a}>{..'b}
      val f_loc : unit -> box[int] @ local
      val h_loc : (unit -> box[int] @ local) -> int
      val main : unit
    end
    --- output ---
    99
    == runtime_eval
    module A : sig
      val mk_ho_loc : ((unit -> box[int]) -> int) @ portable -> <<(unit -> box[int]) -> int>{..'a}>{..'b}
      val f_loc : unit -> box[int] @ local
      val h_loc : (unit -> box[int] @ local) -> int
      val main : unit
    end
    --- output ---
    99
    == treewalk
    module A : sig
      val mk_ro : (unit -> Unsafe.Raw_ptr.t) @ portable -> <<unit -> Unsafe.Raw_ptr.t>{..'a}>{..'b}
      val ro : Unsafe.Raw_ptr.t
      val f_ro : unit -> Unsafe.Raw_ptr.t @ read_only
      val main : unit
    end
    --- output ---
    ok

    == runtime_eval
    module A : sig
      val mk_ro : (unit -> Unsafe.Raw_ptr.t) @ portable -> <<unit -> Unsafe.Raw_ptr.t>{..'a}>{..'b}
      val ro : Unsafe.Raw_ptr.t
      val f_ro : unit -> Unsafe.Raw_ptr.t @ read_only
      val main : unit
    end
    --- output ---
    ok

    == treewalk
    module A : sig
      val mk_loc : (unit -> box[int]) @ portable -> <<unit -> box[int]>{..'a}>{..'b}
      val f_loc : unit -> box[int] @ local
      val main : unit
    end
    --- output ---
    99
    == runtime_eval
    module A : sig
      val mk_loc : (unit -> box[int]) @ portable -> <<unit -> box[int]>{..'a}>{..'b}
      val f_loc : unit -> box[int] @ local
      val main : unit
    end
    --- output ---
    99
    |}]
;;

let%expect_test "Stag.Code.run with constructor-only cyclic types and \
                 equivalent unrollings"
  =
  both
    {|
let depth (l : (list['a] as 'a)) =
  match l with
  | [] -> 0
  | Cons * (x, _) -> Int.add 1 (depth x)

let poly_depth (l : (list['a] as 'a)) =
  let id x = x in
  depth (id l)

let embed (x : (list['a] as 'a) @ portable) =
  .< Int.add (depth x) (poly_depth [x]) >.

let main =
  let e : (list['a] as 'a) = [] in
  let l1 : (list['a] as 'a) = [e] in
  let l2 : (list['a] as 'a) = [l1; e] in
  print_int (Stag.Code.run (embed e));
  print_string " ";
  print_int (Stag.Code.run (embed l2));
  print_string " ";
  print_int (Stag.Code.run .< let f x = let _ = [x; [x]] in 1 in f [] >.);
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val depth : list[(list['a] as 'a)] -> int
      val poly_depth : list[(list['a] as 'a)] -> int
      val embed : list[(list['a] as 'a)] @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1 5 1

    == runtime_eval
    module A : sig
      val depth : list[(list['a] as 'a)] -> int
      val poly_depth : list[(list['a] as 'a)] -> int
      val embed : list[(list['a] as 'a)] @ portable -> <int>{..'b}
      val main : unit
    end
    --- output ---
    1 5 1
    |}]
;;
