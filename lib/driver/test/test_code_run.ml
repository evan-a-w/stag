open! Import

let check = File_check.check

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
    Error: This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at a.stag:3:10-42), then it is passed to a function (at a.stag:3:8-42), but must be at most portable, because it is annotated portable (at a.stag:2:11-19)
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
  let run source =
    List.iter
      [ "treewalk", Treewalk.interpreter
      ; "runtime_eval", Stag_runtime_eval.interpreter
      ]
      ~f:(fun (name, interpreter) ->
        print_endline ("== " ^ name);
        check ~interpreter ~run:true source;
        print_endline "")
  in
  run
    {|
let p = Ptr.make 0
let ro : ptr[int] @ read_only = p
let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
|};
  run
    {|
let ext : string @ nonportable external = "hello"
let main = let g : string @ gc = Stag.Code.run .< ext >. in print_endline g
|};
  run
    {|
let main =
  let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
  print_int b.*
|};
  run
    {|
let main =
  let a : ptr[int] @ global = Stag.Code.run .< let mut x = 42 in &x >. in
  print_int a.*
|};
  run
    {|
let p = Ptr.make 1
let main =
  (Stag.Code.run .< p >.).* <- 42;
  let b = Stag.Code.run .< Box.make 2 >. in
  print_int (Int.add p.* b.*)
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val p : ptr[int]
      val ro : ptr[int]
      val main : unit
    end
    File "a.stag", line 4, characters 11-35:
    4 | let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
                   ^^^^^^^^^^^^^^^^^^^^^^^^
    Error: Stag.Code.run: a.stag:4:29-31: This is read_only, because it is annotated read_only (at a.stag:3:20-29), then A.ro is used (at a.stag:4:29-31), but must be at most writable, because Stag.Code.run returns it, at its type's default mode (at a.stag:4:29-31)
    --- output ---

    == runtime_eval
    module A : sig
      val p : ptr[int]
      val ro : ptr[int]
      val main : unit
    end
    Error: a.stag:4:29-31: This is read_only, because it is annotated read_only (at a.stag:3:20-29), then A.ro is used (at a.stag:4:29-31), but must be at most writable, because Stag.Code.run returns it, at its type's default mode (at a.stag:4:29-31)
    --- output ---

    == treewalk
    module A : sig
      val ext : string
      val main : unit
    end
    File "a.stag", line 3, characters 33-56:
    3 | let main = let g : string @ gc = Stag.Code.run .< ext >. in print_endline g
                                         ^^^^^^^^^^^^^^^^^^^^^^^
    Error: Stag.Code.run: a.stag:3:50-53: This is external, because it is annotated external (at a.stag:2:19-39), then A.ext is used (at a.stag:3:50-53), but must be at most gc, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:50-53)
    --- output ---

    == runtime_eval
    module A : sig
      val ext : string
      val main : unit
    end
    Error: a.stag:3:50-53: This is external, because it is annotated external (at a.stag:2:19-39), then A.ext is used (at a.stag:3:50-53), but must be at most gc, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:50-53)
    --- output ---

    == treewalk
    module A : sig
      val main : unit
    end
    File "a.stag", line 3, characters 30-70:
    3 |   let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
                                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: Stag.Code.run: a.stag:3:47-67: This is local, because it is allocated by [stack_] (at a.stag:3:47-67), then it is part of the value (at a.stag:3:47-67), but must be at most global, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:47-67)
    --- output ---

    == runtime_eval
    module A : sig
      val main : unit
    end
    Error: a.stag:3:47-67: This is local, because it is allocated by [stack_] (at a.stag:3:47-67), then it is part of the value (at a.stag:3:47-67), but must be at most global, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:47-67)
    --- output ---

    == treewalk
    module A : sig
      val main : unit
    end
    File "a.stag", line 3, characters 30-70:
    3 |   let a : ptr[int] @ global = Stag.Code.run .< let mut x = 42 in &x >. in
                                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: Stag.Code.run: a.stag:3:47-67: This is local, because it is the address of x, which may be in its region (at a.stag:3:65-67), then it is the address of x (at a.stag:3:65-67), but must be at most global, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:47-67)
    --- output ---

    == runtime_eval
    module A : sig
      val main : unit
    end
    Error: a.stag:3:47-67: This is local, because it is the address of x, which may be in its region (at a.stag:3:65-67), then it is the address of x (at a.stag:3:65-67), but must be at most global, because Stag.Code.run returns it, at its type's default mode (at a.stag:3:47-67)
    --- output ---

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
