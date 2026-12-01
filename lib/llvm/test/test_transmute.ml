open! Import
open Test_helpers

let lower_source source =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      Core_ir.Lower.of_lower
        (Runtime_eval.lower rt)
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels:(Driver.eval_order driver)
        ~extra_exprs:[]
        ())
;;

(* Runs [source] under Runtime_eval and compiled with both runtimes, which must
   agree, and prints the output. *)
let run source =
  let interpreted, error = run_runtime_eval_source source in
  Option.iter error ~f:(fun error ->
    raise_s [%message "Runtime_eval failed" (error : Error.t)]);
  let program = Or_error.ok_exn (lower_source source) in
  let c_runtime = compile_and_run_program program in
  let stag_runtime =
    compile_and_run_program ~rt_archive:Stag_runtime_archive.content program
  in
  List.iter [ c_runtime; stag_runtime ] ~f:(fun native ->
    if not
         (Run_result.equal
            native
            { exit_code = 0; stdout = interpreted; stderr = "" })
    then
      raise_s
        [%message
          "Runtime_eval vs native mismatch"
            (interpreted : string)
            (native : Run_result.t)]);
  print_string interpreted
;;

(* Prints the errors of [source] under each pipeline. *)
let reject source =
  let _, interpreted = run_runtime_eval_source source in
  let _, treewalk = run_treewalk_source source in
  let compiled =
    match lower_source source with
    | Ok _ -> None
    | Error error -> Some error
  in
  print_s
    [%message
      (interpreted : Error.t option)
        (compiled : Error.t option)
        (treewalk : Error.t option)]
;;

let%expect_test "scalars of the same layout" =
  run
    {|
type color = Red | Green | Blue
type wrapped = { value : int }

let constant : wrapped = Unsafe.transmute 3

let _ =
  print_int constant.value;
  print_string " ";
  print_int (Char.code (Unsafe.transmute true : char));
  print_string " ";
  print_int (Char.code (Unsafe.transmute Blue : char));
  print_string " ";
  print_int (Unsafe.transmute { value = 42 } : int);
  print_string " ";
  let w : wrapped = Unsafe.transmute 7 in
  print_int w.value;
  print_string " ";
  match (Unsafe.transmute '\001' : color) with
  | Red -> print_endline "Red"
  | Green -> print_endline "Green"
  | Blue -> print_endline "Blue"
|};
  [%expect {| 3 1 2 42 7 Green |}]
;;

let%expect_test "fields are where the layout puts them" =
  (* Default structs are sorted by alignment, so the [int] of each pair is first
     in memory. *)
  run
    {|
let _ =
  match (Unsafe.transmute ('x', 5) : int * char) with
  | (n, c) ->
  print_int n;
  print_string " ";
  print_int (Char.code c);
  print_endline ""
|};
  [%expect {| 5 120 |}]
;;

let%expect_test "pointers of the same layout" =
  run
    {|
type pair = { a : int; b : int }

let _ =
  let b : box[pair] = Unsafe.transmute (Box.make (1, 2)) in
  print_int b.*.a;
  print_string " ";
  print_int b.*.b;
  print_string " ";
  let p = Ptr.make 3 in
  let q : ptr[int] = Unsafe.transmute p in
  q.* <- 4;
  print_int p.*;
  print_string " ";
  let s : box[int] = Unsafe.transmute (Some (Box.make 5)) in
  print_int s.*;
  print_string " ";
  match (Unsafe.transmute (Box.make 6) : option[box[int]]) with
  | Some b -> print_int b.*; print_endline ""
  | None -> print_endline "None"
|};
  [%expect {| 1 2 4 5 6 |}]
;;

let%expect_test "checked per instance of a polymorphic function" =
  run
    {|
type cell = { contents : int }

let cast (x : 'a) : 'b = Unsafe.transmute x
let apply f x = f x

let _ =
  print_int (Char.code (cast false : char));
  print_string " ";
  print_int (cast { contents = 9 } : int);
  print_string " ";
  print_int (Char.code (apply Unsafe.transmute true : char));
  print_endline ""
|};
  [%expect {| 0 9 1 |}]
;;

let%expect_test "different sizes" =
  reject {|
let _ = print_int (Char.code (Unsafe.transmute 1 : char))
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ char)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0))
        (loc test.stag:2:30-48))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ char)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0))
        (loc test.stag:2:30-48))))
     (treewalk
      (("Unsafe.transmute is not supported by Treewalk, whose values have no layout"
        @ test.stag:2:30-48))))
    |}]
;;

let%expect_test "a pointer and an int of the same size" =
  reject {|
let _ = let b : box[int] = Unsafe.transmute 1 in print_int b.*
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ box[int])
        ((scalar_bytes 0) (scalar_align 1) (ptr_words 1))
        (loc test.stag:2:27-45))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ box[int])
        ((scalar_bytes 0) (scalar_align 1) (ptr_words 1))
        (loc test.stag:2:27-45))))
     (treewalk
      (("Unsafe.transmute is not supported by Treewalk, whose values have no layout"
        @ test.stag:2:27-45))))
    |}];
  reject {|
let _ = print_int (Unsafe.transmute (Box.make 1) : int)
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from box[int])
        ((scalar_bytes 0) (scalar_align 1) (ptr_words 1)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:2:19-48))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from box[int])
        ((scalar_bytes 0) (scalar_align 1) (ptr_words 1)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:2:19-48))))
     (treewalk
      (("Unsafe.transmute is not supported by Treewalk, whose values have no layout"
        @ test.stag:2:19-48))))
    |}]
;;

let%expect_test "different alignments" =
  reject
    {|
type bytes8 = { a : char; b : char; c : char; d : char; e : char; f : char; g : char; h : char }

let _ = let b : bytes8 = Unsafe.transmute 1 in print_int (Char.code b.a)
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ bytes8)
        ((scalar_bytes 8) (scalar_align 1) (ptr_words 0))
        (loc test.stag:4:25-43))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0)) (to_ bytes8)
        ((scalar_bytes 8) (scalar_align 1) (ptr_words 0))
        (loc test.stag:4:25-43))))
     (treewalk
      (("Unsafe.transmute is not supported by Treewalk, whose values have no layout"
        @ test.stag:4:25-43))))
    |}]
;;

let%expect_test "at the transmute in a polymorphic function, for a bad instance"
  =
  reject
    {|
let cast (x : 'a) : 'b = Unsafe.transmute x

let _ =
  print_int (Char.code (cast true : char));
  print_int (cast true : int)
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from bool)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:2:25-43))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from bool)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:2:25-43))))
     (treewalk
      (("Unsafe.transmute is not supported by Treewalk, whose values have no layout"
        @ test.stag:2:25-43))))
    |}]
;;

let%expect_test "even where it is never run" =
  reject
    {|
let never (b : bool) =
  match b with
  | true -> print_int (Unsafe.transmute 'a' : int)
  | false -> ()

let _ = never false; print_endline "ran"
|};
  [%expect
    {|
    ((interpreted
      (("Unsafe.transmute between types of different layouts" (from char)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:4:23-43))))
     (compiled
      (("Unsafe.transmute between types of different layouts" (from char)
        ((scalar_bytes 1) (scalar_align 1) (ptr_words 0)) (to_ int)
        ((scalar_bytes 8) (scalar_align 8) (ptr_words 0))
        (loc test.stag:4:23-43))))
     (treewalk ()))
    |}]
;;

let%expect_test "in quotes" =
  run
    {|
let q = .< (Unsafe.transmute true : char) >.
let v = .~q
include .~([Stag.Toplevel.let_ "erased" [] (Stag.Code.erase q)])

let _ =
  print_int (Char.code v);
  print_string " ";
  print_int (Char.code erased);
  print_endline ""
|};
  [%expect {| 1 1 |}]
;;
