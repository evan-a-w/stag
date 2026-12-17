open! Import
open Test_helpers

(* Shadow frames of compiled code, which pushes and pops them inline, calling
   the runtime to cross the 64 KiB chunks they live in. Each program runs at -O0
   and -O2 on the C and the Stag runtime, with [Llvm.Gc_debug] on: a collection
   at every allocation, and junk in the frame words the GC doesn't trace and in
   freed blocks. *)
let run source =
  let prog = lower_source_exn source in
  let env = [ Llvm.Gc_debug.env_var, "1" ] in
  let results =
    List.concat_map [ Llvm.Opt_level.O0; O2 ] ~f:(fun opt_level ->
      [ (opt_level, "C runtime"), compile_and_run_program ~opt_level ~env prog
      ; ( (opt_level, "Stag runtime")
        , compile_and_run_program
            ~opt_level
            ~env
            ~rt_archive:Stag_runtime_archive.content
            prog )
      ])
  in
  match results with
  | [] -> assert false
  | (_, first) :: _ ->
    List.iter results ~f:(fun (config, res) ->
      if not (Run_result.equal res first)
      then
        raise_s
          [%message
            "results differ"
              (config : Llvm.Opt_level.t * string)
              (res : Run_result.t)
              (first : Run_result.t)]);
    print_s [%sexp (first : Run_result.t)]
;;

let%expect_test "deep recursion across chunks keeps every frame's roots" =
  run
    {|
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

(* [s] and [t] are rooted in the frame across the recursive call, through
   thousands of frames spanning several chunks. *)
let deep n =
  match Int.equal n 0 with
  | true -> 0
  | false ->
    let s = Int.to_string n in
    let t = String.append "x" s in
    let bad = deep (Int.sub n 1) in
    match String.equal s (Int.to_string n) with
    | true ->
      (match String.equal t (String.append "x" (Int.to_string n)) with
       | true -> bad
       | false -> Int.add bad 1)
    | false -> Int.add bad 1

let _ =
  let before = shadow_depth () in
  print_int (deep 2500);
  print_endline "";
  print_int (deep 300);
  print_endline "";
  print_int (Int.sub (shadow_depth ()) before);
  print_endline ""
|};
  [%expect
    {|
    ((exit_code 0) (stdout  "0\
                           \n0\
                           \n0\
                           \n") (stderr ""))
    |}]
;;

let%expect_test "raising unwinds frames across chunks to the handler's" =
  run
    {|
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

let dive n =
  match Int.equal n 0 with
  | true -> raise (Failure "bottom")
  | false ->
    let s = Int.to_string n in
    let r = dive (Int.sub n 1) in
    Int.add r (String.length s)

let sum n =
  match Int.equal n 0 with
  | true -> 0
  | false ->
    let s = Int.to_string n in
    Int.add (sum (Int.sub n 1)) (String.length s)

let round i =
  let outer = String.append "outer" (Int.to_string i) in
  let before = shadow_depth () in
  let caught =
    match dive 3000 with
    | n -> n
    | exception Failure m -> String.length m
  in
  let after = shadow_depth () in
  print_string outer;
  print_string " ";
  print_int caught;
  print_string " ";
  print_int (Int.sub after before);
  print_string " ";
  print_int (sum 3000);
  print_endline ""

let _ =
  round 1;
  round 2
|};
  [%expect
    {|
    ((exit_code 0) (stdout  "outer1 6 0 10893\
                           \nouter2 6 0 10893\
                           \n")
     (stderr ""))
    |}]
;;

let%expect_test "calls oscillating at every depth across a chunk boundary" =
  run
    {|
(* Allocates, so it pushes a frame, which at some depth is the first of a
   chunk, popped and pushed again by each call. *)
let leaf x =
  let s = Int.to_string x in
  String.length s

(* [s] is live across the call, so each level pushes a frame. *)
let at_depth d s =
  match Int.equal d 0 with
  | true -> Int.add (leaf 3) (Int.add (leaf 4) (leaf 5))
  | false ->
    let r = at_depth (Int.sub d 1) s in
    Int.add r (String.length s)

let go d acc =
  match Int.equal d 3000 with
  | true -> acc
  | false -> go (Int.add d 1) (Int.add acc (at_depth d "ab"))

let _ =
  print_int (go 0 0);
  print_endline ""
|};
  [%expect {| ((exit_code 0) (stdout "9006000\n") (stderr "")) |}]
;;
