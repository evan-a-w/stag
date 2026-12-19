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

let%expect_test "a frame bigger than a chunk" =
  (* [big]'s frame holds three 4096-pointer tuples (by value), about 192 KiB:
     each push gets a chunk of its own. *)
  run
    {|
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

type s4 = string * string * string * string
type s16 = s4 * s4 * s4 * s4
type s64 = s16 * s16 * s16 * s16
type s256 = s64 * s64 * s64 * s64
type s1024 = s256 * s256 * s256 * s256
type s4096 = s1024 * s1024 * s1024 * s1024

let mk4 (x : string) : s4 = (x, x, x, x)
let mk16 (x : string) : s16 = (mk4 x, mk4 x, mk4 x, mk4 x)
let mk64 (x : string) : s64 = (mk16 x, mk16 x, mk16 x, mk16 x)
let mk256 (x : string) : s256 = (mk64 x, mk64 x, mk64 x, mk64 x)
let mk1024 (x : string) : s1024 = (mk256 x, mk256 x, mk256 x, mk256 x)
let mk4096 (x : string) : s4096 = (mk1024 x, mk1024 x, mk1024 x, mk1024 x)

let first (x : s4096) : string =
  match x with
  | ((((((a, _, _, _), _, _, _), _, _, _), _, _, _), _, _, _), _, _, _) -> a

let last (x : s4096) : string =
  match x with
  | (_, _, _, (_, _, _, (_, _, _, (_, _, _, (_, _, _, (_, _, _, a)))))) -> a

let wrong (s : string) (expected : string) : int =
  match String.equal s expected with
  | true -> 0
  | false -> 1

(* The tuples are rooted in the frame across allocations and the recursive
   call. *)
let big (n : int) : int =
  match Int.equal n 0 with
  | true -> 0
  | false ->
    let x = mk4096 (Int.to_string n) in
    let y = mk4096 (String.append "y" (Int.to_string n)) in
    let z = mk4096 (String.append "z" (Int.to_string n)) in
    let bad = big (Int.sub n 1) in
    Int.add bad
      (Int.add (wrong (first x) (Int.to_string n))
         (Int.add (wrong (last y) (String.append "y" (Int.to_string n)))
            (wrong (last z) (String.append "z" (Int.to_string n)))))

let _ =
  let before = shadow_depth () in
  print_int (big 5);
  print_endline "";
  print_int (big 3);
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

let%expect_test "a cached chunk too small for a frame is replaced, keeping the \
                 chunks after it"
  =
  (* [deep] leaves a chain of cached 64 KiB chunks. [big]'s frame needs more
     than the first: it is replaced by a bigger one linked to the rest, which
     [deep] then reuses from [big] and leaves back to the new chunk. *)
  run
    {|
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

type s4 = string * string * string * string
type s16 = s4 * s4 * s4 * s4
type s64 = s16 * s16 * s16 * s16
type s256 = s64 * s64 * s64 * s64
type s1024 = s256 * s256 * s256 * s256
type s4096 = s1024 * s1024 * s1024 * s1024

let mk4 (x : string) : s4 = (x, x, x, x)
let mk16 (x : string) : s16 = (mk4 x, mk4 x, mk4 x, mk4 x)
let mk64 (x : string) : s64 = (mk16 x, mk16 x, mk16 x, mk16 x)
let mk256 (x : string) : s256 = (mk64 x, mk64 x, mk64 x, mk64 x)
let mk1024 (x : string) : s1024 = (mk256 x, mk256 x, mk256 x, mk256 x)
let mk4096 (x : string) : s4096 = (mk1024 x, mk1024 x, mk1024 x, mk1024 x)

let last (x : s4096) : string =
  match x with
  | (_, _, _, (_, _, _, (_, _, _, (_, _, _, (_, _, _, (_, _, _, a)))))) -> a

let wrong (s : string) (expected : string) : int =
  match String.equal s expected with
  | true -> 0
  | false -> 1

let deep n =
  match Int.equal n 0 with
  | true -> 0
  | false ->
    let s = Int.to_string n in
    let bad = deep (Int.sub n 1) in
    Int.add bad (wrong s (Int.to_string n))

let big (n : int) : int =
  let x = mk4096 (Int.to_string n) in
  let y = mk4096 (String.append "y" (Int.to_string n)) in
  let z = mk4096 (String.append "z" (Int.to_string n)) in
  let bad = deep 5000 in
  Int.add bad
    (Int.add (wrong (last x) (Int.to_string n))
       (Int.add (wrong (last y) (String.append "y" (Int.to_string n)))
          (wrong (last z) (String.append "z" (Int.to_string n)))))

let _ =
  let before = shadow_depth () in
  print_int (deep 5000);
  print_endline "";
  print_int (big 7);
  print_endline "";
  print_int (deep 5000);
  print_endline "";
  print_int (big 8);
  print_endline "";
  print_int (Int.sub (shadow_depth ()) before);
  print_endline ""
|};
  [%expect {|
    ((exit_code 0) (stdout  "0\
                           \n0\
                           \n0\
                           \n0\
                           \n0\
                           \n") (stderr ""))
    |}]
;;
