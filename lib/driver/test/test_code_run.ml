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
