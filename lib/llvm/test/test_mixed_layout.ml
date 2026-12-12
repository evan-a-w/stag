open! Import
open Test_helpers

let jit_lib = "../../jit/runner/stag_jit_runner.so"

let lower_with_optional_jit ~runtime_codegen source =
  if not runtime_codegen
  then lower_source_exn source
  else (
    let source_file = { Source_file.path = "test.stag"; contents = source } in
    let prog_src =
      Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
    in
    let rt_driver =
      match
        Driver.check_files ~interpreter:Runtime_eval.interpreter [ source_file ]
      with
      | Ok d -> d
      | Error errors ->
        raise_s [%message "Check_files error" (errors : Driver.Error.t list)]
    in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
    let prog =
      Exn.protect
        ~finally:(fun () -> Runtime_eval.destroy rt)
        ~f:(fun () ->
          let toplevels = Driver.eval_order rt_driver in
          let extra_exprs =
            Stag_jit.Program_source.extra_exprs prog_src rt_driver
          in
          Core_ir.Lower.of_lower
            (Runtime_eval.lower rt)
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels
            ~extra_exprs
            ~runtime_codegen:
              { Core_ir.Runtime_codegen.program =
                  Stag_jit.Program_source.to_string prog_src
              ; lib = Filename_unix.realpath jit_lib
              }
            ()
          |> Or_error.ok_exn)
    in
    Or_error.ok_exn (Core_ir.Verify.check_program prog);
    prog)
;;

(** Runs [source] across Treewalk, Runtime_eval, Core IR verification, Native
    LLVM (C runtime at O0 and O2), and Native LLVM (--runtime=stag at O0 and
    O2), checking exact stdout agreement across all backends. Returns the
    verified Core IR program so callers can assert descriptor invariants. *)
let diff_source ?(runtime_codegen = false) ?(check_o2 = true) source =
  let tw_out, tw_err = run_treewalk_source source in
  (match tw_err with
   | None -> ()
   | Some err -> raise_s [%message "Treewalk failed" (err : Error.t)]);
  let re_out, re_err = run_runtime_eval_source source in
  (match re_err with
   | None -> ()
   | Some err -> raise_s [%message "Runtime_eval failed" (err : Error.t)]);
  if not (String.equal tw_out re_out)
  then
    raise_s
      [%message
        "Treewalk vs Runtime_eval stdout mismatch"
          (tw_out : string)
          (re_out : string)];
  let prog = lower_with_optional_jit ~runtime_codegen source in
  let opt_levels =
    if check_o2 then [ Llvm.Opt_level.O0; O2 ] else [ Llvm.Opt_level.O0 ]
  in
  List.iter opt_levels ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level ~runtime_codegen prog in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Native (C runtime) failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~runtime_codegen
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "C runtime vs Stag runtime mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    if not (String.equal tw_out c_res.stdout)
    then
      raise_s
        [%message
          "Treewalk vs Native stdout mismatch"
            (opt_level : Llvm.Opt_level.t)
            (tw_out : string)
            ~native:(c_res.stdout : string)]);
  print_string tw_out;
  prog
;;

let%expect_test "zero-stride array addresses share a header until copied" =
  let module Value = Treewalk.Value in
  let module Buf = Value.Array_buf in
  let rt = Stag_runtime_types.create Stag_runtime_types.Resolver.empty in
  let layout =
    Stag_runtime_types.layout rt Type.unit |> Result.ok |> Option.value_exn
  in
  let buf =
    Buf.create ~layout ~dummy:Value.Unit [ Value.Unit; Value.Unit ]
    |> Option.value_exn
  in
  let addr buf i =
    let data, index = Buf.address buf i in
    Value.Element { data; index }
  in
  let old = addr buf 0 in
  let show buf i = print_s [%sexp (Value.same_cell old (addr buf i) : bool)] in
  show buf 1;
  Option.value_exn (Buf.push buf Value.Unit ~dummy:Value.Unit);
  show buf 2;
  show (Buf.copy buf ~dummy:Value.Unit) 0;
  [%expect {|
    true
    true
    false
    |}]
;;

let%expect_test "array capacity: physical and logical limits, growth and old \
                 addresses"
  =
  let _ =
    diff_source
      {|
let check f =
  match f () with
  | _ -> print_endline "ok"
  | exception Invalid_argument msg -> print_endline msg

let show_length a = print_int (Array.length a); print_endline ""
let make n x = Array.make n x

let main =
  let max_len = 4611686018427387903 in
  let last = 4611686018427387902 in
  check (fun (_ : unit) -> Array.make 36028797018963968 1);
  check (fun (_ : unit) -> make 9007199254740992 42);
  check (fun (_ : unit) -> make 4503599627370496 (42, "mixed"));
  check (fun (_ : unit) -> Array.make 4611686018427387904 ());
  let a = make max_len () in
  a.[last] <- ();
  check (fun (_ : unit) -> a.[last]);
  check (fun (_ : unit) -> a.[max_len]);
  check (fun (_ : unit) -> Array.push a ());
  show_length a;
  let b = Array.copy a in
  let _ = Array.pop b in
  Array.push b ();
  show_length b;
  let c = Array.make 2305843009213693951 ((), ()) in
  Array.push c ((), ());
  show_length c;
  let d = Array.make 2305843009213693952 () in
  check (fun (_ : unit) -> Array.push d ());
  show_length d;
  let a = Array.make 4097 1 in
  let p = &a.[4096] in
  p.* <- 3;
  let b = Array.copy a in
  a.[4096] <- 5;
  Array.push a 7;
  p.* <- 9;
  print_int a.[0]; print_string " ";
  print_int a.[4096]; print_string " ";
  print_int a.[4097]; print_string " ";
  print_int b.[4096]; print_string " ";
  print_int p.*;
  print_endline "";
  let small = Array.make 1024 0 in
  let old = &small.[1023] in
  old.* <- 1;
  Array.push small 2;
  old.* <- 3;
  let tail = &small.[1024] in
  let _ = Array.pop small in
  print_int small.[1023]; print_string " ";
  print_int tail.*; print_string " ";
  print_int old.*; print_string " ";
  Array.push small 4;
  print_int tail.*; print_string " ";
  let first = &small.[0] in
  first.* <- 5;
  let snapshot = Array.copy small in
  Array.clear small;
  let empty = Array.copy small in
  print_int first.*; print_string " ";
  Array.push small 6;
  print_int first.*; print_string " ";
  print_int snapshot.[0]; print_string " ";
  print_int snapshot.[1024]; print_string " ";
  print_int (Array.length empty);
  print_endline ""
|}
  in
  [%expect
    {|
    Array.make
    Array.make
    Array.make
    Array.make
    ok
    index out of bounds
    Array.push: capacity overflow
    4611686018427387903
    4611686018427387903
    2305843009213693952
    Array.push: capacity overflow
    2305843009213693952
    1 5 7 3 9
    1 2 3 4 5 6 5 4 0
    |}]
;;

(** Runs a native-only program (e.g. calling [stag_gc_collect]) across Core IR
    verification, C runtime (O0 and O2), and Stag runtime (O0 and O2). *)
let run_native_both ?(runtime_codegen = false) ?check_lifecycle source =
  let prog = lower_with_optional_jit ~runtime_codegen source in
  let first_out = ref None in
  List.iter [ Llvm.Opt_level.O0; O2 ] ~f:(fun opt_level ->
    let run ?rt_archive () =
      let compile ?env () =
        compile_and_run_program
          ~opt_level
          ~runtime_codegen
          ?env
          ?rt_archive
          prog
      in
      match check_lifecycle with
      | None -> compile ()
      | Some check ->
        with_temp_dir ~f:(fun dir ->
          let module Lifecycle = Stag_jit.Session.Lifecycle in
          let path = Filename.concat dir "lifecycle.sexp" in
          let res = compile ~env:[ Lifecycle.env_var, path ] () in
          if res.exit_code = 0
          then
            In_channel.read_lines path
            |> List.map ~f:(fun line ->
              Lifecycle.t_of_sexp (Sexp.of_string line))
            |> check;
          res)
    in
    let c_res = run () in
    if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
    then
      raise_s
        [%message
          "Native (C runtime) failed"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)];
    let stag_res = run ~rt_archive:Stag_runtime_archive.content () in
    if not (Run_result.equal c_res stag_res)
    then
      raise_s
        [%message
          "C runtime vs Stag runtime mismatch"
            (opt_level : Llvm.Opt_level.t)
            (c_res : Run_result.t)
            (stag_res : Run_result.t)];
    match !first_out with
    | None -> first_out := Some c_res.stdout
    | Some prev ->
      if not (String.equal prev c_res.stdout)
      then
        raise_s
          [%message
            "O0 vs O2 mismatch" (prev : string) ~o2:(c_res.stdout : string)]);
  print_string (Option.value_exn !first_out);
  prog
;;

let bool_helpers =
  {|
let print_bool (b : bool) =
  match b with
  | true -> print_string "true"
  | false -> print_string "false"

let band (a : bool) (b : bool) : bool =
  match a with
  | true -> b
  | false -> false
|}
;;

(* Helper generating a 56-field mixed record (56 * 8 = 448 bytes > 50 words),
   alternating [int] and [string] fields so its pointer bitmap requires an
   out-of-line [Desc_fixed] descriptor. *)
let big_mixed_decls () =
  let n = 56 in
  let fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0 then sprintf "f%02d : int" i else sprintf "f%02d : string" i)
    |> String.concat ~sep:"; "
  in
  let make_fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0
      then sprintf "f%02d = Int.add seed %d" i i
      else
        sprintf
          "f%02d = String.append prefix (Int.to_string (Int.add seed %d))"
          i
          i)
    |> String.concat ~sep:"; "
  in
  let check_expr =
    List.fold_right
      (List.init n ~f:(fun i ->
         if i % 2 = 0
         then sprintf "Int.equal r.f%02d (Int.add seed %d)" i i
         else
           sprintf
             "String.equal r.f%02d (String.append prefix (Int.to_string \
              (Int.add seed %d)))"
             i
             i))
      ~init:"true"
      ~f:(fun cond rest -> sprintf "band (%s) (%s)" cond rest)
  in
  let make_portable_fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0
      then sprintf "f%02d = Int.add seed %d" i i
      else sprintf "f%02d = \"p%02d\"" i i)
    |> String.concat ~sep:"; "
  in
  let check_portable_expr =
    List.fold_right
      (List.init n ~f:(fun i ->
         if i % 2 = 0
         then sprintf "Int.equal r.f%02d (Int.add seed %d)" i i
         else sprintf "String.equal r.f%02d \"p%02d\"" i i))
      ~init:"true"
      ~f:(fun cond rest -> sprintf "band (%s) (%s)" cond rest)
  in
  bool_helpers
  ^ sprintf
      {|
type big_mixed = { %s }

let make_big (prefix : string) (seed : int) : big_mixed =
  { %s }

let check_big (prefix : string) (seed : int) (r : big_mixed) : bool =
  %s

let make_big_portable (seed : int) : big_mixed @ portable =
  { %s }

let check_big_portable (seed : int) (r : big_mixed) : bool =
  %s
|}
      fields
      make_fields
      check_expr
      make_portable_fields
      check_portable_expr
;;

(* 1. Interior pointers & offsets on mixed records/tuples (heap & local) *)
let%expect_test "mixed layout: interior pointers and offsets on heap and local \
                 records and tuples"
  =
  let _ : Core_ir.Program.t =
    diff_source
      {|
type mixed = { a : int; b : string; c : int }

let off_a : offset[mixed, int] = (.a)
let off_b : offset[mixed, string] = (.b)
let off_c : offset[mixed, int] = (.c)

let churn (n : int) =
  let go (i : int) (acc : int) : int =
    match Int.lt i n with
    | true ->
      let s = String.append "x" (Int.to_string i) in
      go (Int.add i 1) (Int.add acc (String.length s))
    | false -> acc
  in
  go 0 0

let check_local (_ : unit) =
  let mut r = { a = 10; b = String.append "hel" "lo"; c = 20 } in
  let pr = &r in
  let pa = &r.a in
  let pb = &r.b in
  let pc = &r.c in
  pa.* <- Int.add pa.* 1;
  pb.* <- String.append pb.* "!";
  pc.* <- Int.add pc.* 2;
  let _ = churn 200 in
  print_int pr.*.a; print_string ":";
  print_string pr.*.b; print_string ":";
  print_int pr.*.c; print_string " ";
  r.@off_a <- 100;
  r.@off_b <- String.append "wor" "ld";
  r.@off_c <- 200;
  print_int r.@off_a; print_string ":";
  print_string r.@off_b; print_string ":";
  print_int r.@off_c; print_string " ";
  let mut poly = { `a = 5; `b = String.append "po" "ly"; `c = 6 } in
  let pp = &poly in
  let ppb = &poly.`b in
  ppb.* <- String.append ppb.* "!";
  poly.@(.`c) <- 66;
  let _ = churn 200 in
  print_int pp.*.`a; print_string ":";
  print_string pp.*.`b; print_string ":";
  print_int pp.*.`c; print_string " ";
  let mut t = (7, String.append "tu" "p", 9) in
  let pt = &t in
  pt.* <- (70, String.append "tup" "!", 90);
  let _ = churn 200 in
  (match pt.* with
   | (x, y, z) ->
     print_int x; print_string ":";
     print_string y; print_string ":";
     print_int z);
  print_endline ""

let check_heap (_ : unit) =
  let b = Box.make { a = 1; b = String.append "bo" "x"; c = 3 } in
  let ba = &b.*.a in
  let bb = &b.*.b in
  let bc = &b.*.c in
  let _ = churn 200 in
  print_int ba.*; print_string ":";
  print_string bb.*; print_string ":";
  print_int bc.*; print_string " ";
  print_int (Box.at b off_a).*; print_string ":";
  print_string (Box.at b off_b).*; print_string ":";
  print_int (Box.at b off_c).*; print_string " ";
  print_int b.*.@off_a; print_string ":";
  print_string b.*.@off_b; print_string ":";
  print_int b.*.@off_c; print_string " ";
  let p = Ptr.make { a = 4; b = String.append "pt" "r"; c = 6 } in
  p.*.@off_a <- 40;
  p.*.@off_b <- String.append "up" "d";
  p.*.@off_c <- 60;
  let pb = Ptr.at p off_b in
  let pc = Ptr.at p off_c in
  let _ = churn 200 in
  pb.* <- String.append pb.* "!";
  pc.* <- Int.add pc.* 5;
  print_int p.*.a; print_string ":";
  print_string p.*.b; print_string ":";
  print_int p.*.c; print_string " ";
  let tb = Box.make (11, String.append "t" "b", 13) in
  let _ = churn 200 in
  (match tb.* with
   | (x, y, z) ->
     print_int x; print_string ":";
     print_string y; print_string ":";
     print_int z);
  print_endline ""

let check_region (_ : unit) =
  region_
    let b = stack_ Box.make { a = 8; b = String.append "re" "g"; c = 9 } in
    let pb = &b.*.b in
    let pc = &b.*.c in
    let _ = churn 100 in
    print_int b.*.@off_a; print_string ":";
    print_string pb.*; print_string ":";
    print_int pc.*; print_endline ""

let main =
  check_local ();
  check_heap ();
  check_region ()
|}
  in
  [%expect
    {|
    11:hello!:22 100:world:200 5:poly!:66 70:tup!:90
    1:box:3 1:box:3 1:box:3 40:upd!:65 11:tb:13
    8:reg:9
    |}]
;;

(* 2. array[int * string] operations under GC stress (differential + explicit
   GC) *)
let%expect_test "mixed layout: array[int * string] operations and GC stress" =
  let prog =
    diff_source
      (bool_helpers
       ^ {|
let check_arr (a : array[int * string] @ local) =
  let go (a : array[int * string] @ local) (i : int) (sum : int) (ok : bool) : bool * int =
    match Int.lt i (Array.length a) with
    | true ->
      (match a.[i] with
       | (n, s) ->
         let ok' = band ok (String.equal s (String.append "s" (Int.to_string n))) in
         go a (Int.add i 1) (Int.add sum n) ok')
    | false -> (ok, sum)
  in
  (go a 0 0 true) [@nontail]

let print_pair_res (p : bool * int) =
  match p with
  | (ok, sum) ->
    print_bool ok; print_string ":"; print_int sum; print_string " "

let main =
  let lit = [| (1, String.append "s" "1"); (2, String.append "s" "2") |] in
  print_pair_res (check_arr lit);
  let a = Array.make 4 (9, String.append "s" "9") in
  a.[1] <- (10, String.append "s" "10");
  print_pair_res (check_arr a);
  let b = Array.copy a in
  let push_loop (i : int) : unit =
    match Int.lt i 40 with
    | true ->
      Array.push a (i, String.append "s" (Int.to_string i));
      push_loop (Int.add i 1)
    | false -> ()
  in
  push_loop 0;
  print_pair_res (check_arr a);
  print_pair_res (check_arr b);
  let popped =
    match Array.pop a with
    | Some (n, s) -> String.append (Int.to_string n) (String.append ":" s)
    | None -> "none"
  in
  print_string popped; print_string " ";
  print_int (Array.length a); print_string " ";
  Array.clear a;
  print_int (Array.length a); print_string " ";
  Array.push a (77, String.append "s" "77");
  print_pair_res (check_arr a);
  region_
    let s = stack_ [| (1, String.append "s" "1"); (2, String.append "s" "2") |] in
    Array.push s (3, String.append "s" "3");
    Array.push s (4, String.append "s" "4");
    Array.push s (5, String.append "s" "5");
    (match check_arr s with
     | (oks, sums) ->
       print_bool oks; print_string ":"; print_int sums; print_endline "")
|}
      )
  in
  let has_array_desc =
    Map.exists prog.statics ~f:(fun (s : Core_ir.Static_data.t) ->
      match s.kind with
      | Array_desc _ -> true
      | _ -> false)
  in
  print_s [%message (has_array_desc : bool)];
  let _ : Core_ir.Program.t =
    run_native_both
      (bool_helpers
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

let check_from2 (a : array[int * string]) : bool =
  let go (k : int) (ok : bool) : bool =
    match Int.lt k (Array.length a) with
    | true ->
      (match a.[k] with
       | (n, s) ->
         let ok' =
           band ok
             (band (Int.equal n (Int.sub k 2))
                (String.equal s (String.append "v" (Int.to_string n))))
         in
         go (Int.add k 1) ok')
    | false -> ok
  in
  go 2 true

let main =
  let a = Array.make 2 (0, String.append "v" "0") in
  let push_loop (i : int) : unit =
    match Int.lt i 80 with
    | true ->
      Array.push a (i, String.append "v" (Int.to_string i));
      (match Int.equal (Int.rem i 7) 0 with
       | true -> gc_collect ()
       | false -> ());
      push_loop (Int.add i 1)
    | false -> ()
  in
  push_loop 0;
  let c = Array.copy a in
  gc_collect ();
  let pop_loop (j : int) : unit =
    match Int.lt j 20 with
    | true ->
      let _ = Array.pop a in
      (match Int.equal (Int.rem j 5) 0 with
       | true -> gc_collect ()
       | false -> ());
      pop_loop (Int.add j 1)
    | false -> ()
  in
  pop_loop 0;
  let ok_a = check_from2 a in
  Array.clear a;
  gc_collect ();
  let ok_c = band (Int.equal (Array.length c) 82) (check_from2 c) in
  print_bool ok_a; print_string " "; print_bool ok_c; print_endline ""
|}
      )
  in
  [%expect
    {|
    true:3 true:37 true:817 true:37 39:s39 43 0 true:77 true:15
    (has_array_desc true)
    true true
    |}]
;;

(* 3. Large mixed structs (> 50 words = 448 bytes): Desc_fixed heap blocks,
   shadow frames, globals, and static data under GC stress *)
let%expect_test "mixed layout: >50-word Desc_fixed heap, frame, global, and \
                 static data under GC stress"
  =
  let big_decls = big_mixed_decls () in
  let diff_prog =
    diff_source
      (big_decls
       ^ {|
let static_big : box[big_mixed] =
  .~(let b @ portable = Box.make (make_big_portable 100) in .< b >.)

let global_big : big_mixed = make_big "glob_" 200

let use_large_frame (seed : int) : bool =
  let mut local_r = make_big "frm_" seed in
  let p55 = &local_r.f55 in
  let p54 = &local_r.f54 in
  let box_r = Box.make (make_big "box_" (Int.add seed 1)) in
  let ptr_r = Ptr.make (make_big "ptr_" (Int.add seed 2)) in
  band (check_big "frm_" seed local_r)
    (band (check_big "box_" (Int.add seed 1) box_r.*)
       (band (check_big "ptr_" (Int.add seed 2) ptr_r.*)
          (band
             (String.equal p55.* (String.append "frm_" (Int.to_string (Int.add seed 55))))
             (Int.equal p54.* (Int.add seed 54)))))

let main =
  print_bool (check_big_portable 100 static_big.*); print_string " ";
  print_bool (check_big "glob_" 200 global_big); print_string " ";
  print_bool (use_large_frame 300); print_endline ""
|}
      )
  in
  let has_type_desc =
    Map.exists diff_prog.statics ~f:(fun (s : Core_ir.Static_data.t) ->
      match s.kind with
      | Type_desc { size_words; _ } -> size_words > 50
      | _ -> false)
  in
  let has_desc_fixed_static =
    Map.exists diff_prog.statics ~f:(fun (s : Core_ir.Static_data.t) ->
      match s.kind with
      | Scanned { header_desc = Some _; _ } -> true
      | _ -> false)
  in
  let has_large_frame =
    Map.exists diff_prog.functions ~f:(fun (fn : Core_ir.Fn.t) ->
      match fn.frame with
      | Some { bytes; ptr_bitmap } ->
        bytes > 400 && not (Stag_runtime.Bitmap.is_empty ptr_bitmap)
      | None -> false)
  in
  let has_large_global =
    Map.exists diff_prog.globals ~f:(fun (g : Core_ir.Global.t) ->
      g.bytes > 400 && not (Stag_runtime.Bitmap.is_empty g.ptr_bitmap))
  in
  print_s
    [%message
      (has_type_desc : bool)
        (has_desc_fixed_static : bool)
        (has_large_frame : bool)
        (has_large_global : bool)];
  let _ : Core_ir.Program.t =
    run_native_both
      (big_decls
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

let static_big : box[big_mixed] =
  .~(let b @ portable = Box.make (make_big_portable 100) in .< b >.)

let global_big : big_mixed = make_big "glob_" 200

let stress (seed : int) : bool =
  let mut local_r = make_big "frm_" seed in
  let box_r = Box.make (make_big "box_" (Int.add seed 1)) in
  let ptr_r = Ptr.make (make_big "ptr_" (Int.add seed 2)) in
  let arr_r = [| make_big "arr0_" seed; make_big "arr1_" (Int.add seed 3) |] in
  gc_collect ();
  let junk (i : int) : unit =
    match Int.lt i 20 with
    | true ->
      let _ = make_big "junk_" i in
      (match Int.equal (Int.rem i 5) 0 with
       | true -> gc_collect ()
       | false -> ());
      junk (Int.add i 1)
    | false -> ()
  in
  junk 0;
  gc_collect ();
  band (check_big_portable 100 static_big.*)
    (band (check_big "glob_" 200 global_big)
       (band (check_big "frm_" seed local_r)
          (band (check_big "box_" (Int.add seed 1) box_r.*)
             (band (check_big "ptr_" (Int.add seed 2) ptr_r.*)
                (band (check_big "arr0_" seed arr_r.[0])
                   (check_big "arr1_" (Int.add seed 3) arr_r.[1]))))))

let main =
  print_bool (stress 500); print_endline ""
|}
      )
  in
  [%expect
    {|
    true true true
    ((has_type_desc true) (has_desc_fixed_static true) (has_large_frame true)
     (has_large_global true))
    true
    |}]
;;

(* 4. Mixed-layout values in Stag.Code.run (JIT), Stag.Code.erase, and
   compile-time Persistent_lift *)
let%expect_test "mixed layout: Stag.Code.run (JIT), Stag.Code.erase, and \
                 Persistent_lift"
  =
  let big_decls = big_mixed_decls () in
  let _ : Core_ir.Program.t =
    diff_source
      ~runtime_codegen:true
      (big_decls
       ^ {|
type mixed = { a : int; b : string; c : int }

(* Compile-time persistent lift of mixed record, nested mixed box, and large
   Desc_fixed mixed box *)
let lifted_mixed : mixed =
  .~(let r @ portable = { a = 11; b = "lift"; c = 22 } in .< r >.)

let lifted_small_box : box[mixed] =
  .~(let b @ portable = Box.make { a = 33; b = "sbox"; c = 44 } in .< b >.)

let lifted_big_box : box[big_mixed] =
  .~(let b @ portable = Box.make (make_big_portable 400) in .< b >.)

(* Compile-time Stag.Code.erase on mixed record access and literal *)
let erased_small (r : mixed) : string =
  .~(Stag.Code.erase .< String.append r.b (Int.to_string (Int.add r.a r.c)) >.)

let erased_lit : mixed =
  .~(Stag.Code.erase .< { a = 5; b = "elit"; c = 6 } >.)

let main =
  (* Check compile-time persistent lifts *)
  print_int lifted_mixed.a; print_string ":";
  print_string lifted_mixed.b; print_string ":";
  print_int lifted_mixed.c; print_string " ";
  print_int lifted_small_box.*.a; print_string ":";
  print_string lifted_small_box.*.b; print_string ":";
  print_int lifted_small_box.*.c; print_string " ";
  print_bool (check_big_portable 400 lifted_big_box.*); print_endline "";

  (* Check compile-time Stag.Code.erase *)
  print_string (erased_small { a = 10; b = "es"; c = 20 }); print_string " ";
  print_int erased_lit.a; print_string ":";
  print_string erased_lit.b; print_string ":";
  print_int erased_lit.c; print_endline "";

  (* Runtime Stag.Code.run: capture small mixed, return small mixed *)
  let cap_small @ portable = { a = 7; b = "jit"; c = 8 } in
  let res_small : mixed =
    Stag.Code.run
      .< { a = Int.add cap_small.a 1
         ; b = String.append cap_small.b "!"
         ; c = Int.add cap_small.c 2
         } >.
  in
  print_int res_small.a; print_string ":";
  print_string res_small.b; print_string ":";
  print_int res_small.c; print_string " ";

  (* Runtime Stag.Code.run: capture & return >50-word Desc_fixed mixed struct *)
  let cap_big @ portable = make_big_portable 600 in
  let res_big : big_mixed =
    Stag.Code.run
      .< let _ = check_big_portable 600 cap_big in
         make_big "jret_" (Int.add cap_big.f00 10) >.
  in
  print_bool (check_big "jret_" 610 res_big); print_string " ";

  (* Runtime Stag.Code.run: return Desc_array array[int * string] *)
  let jit_arr : array[int * string] =
    Stag.Code.run
      .< let a = [| (1, String.append "j" "1") |] in
         Array.push a (2, String.append "j" "2");
         Array.push a (3, String.append "j" "3");
         a >.
  in
  (match jit_arr.[2] with
   | (jn, js) ->
     print_int (Array.length jit_arr); print_string ":";
     print_int jn; print_string ":"; print_string js);
  print_string " ";

  (* Runtime Stag.Code.erase on mixed record literal and offset access *)
  (match Stag.Code.erase .< { a = 7; b = "er"; c = 8 } >. with
   | Stag.Expr.Record
       [ (_, Stag.Expr.Lit (Stag.Lit.Int ea))
       ; (_, Stag.Expr.Lit (Stag.Lit.String eb))
       ; (_, Stag.Expr.Lit (Stag.Lit.Int ec))
       ] ->
     print_int ea; print_string ":";
     print_string eb; print_string ":";
     print_int ec
   | _ -> print_string "bad-erase-rec");
  print_string " ";
  (match Stag.Code.erase .< fun (p : ptr[mixed]) -> p.*.@(.b) >. with
   | Stag.Expr.Fun *(_, Stag.Expr.Deref *(Stag.Expr.Addr *(Stag.Expr.At_offset _))) ->
     print_string "ok-off"
   | _ -> print_string "bad-erase-off");
  print_endline ""
|}
      )
  in
  [%expect
    {|
    11:lift:22 33:sbox:44 true
    es30 5:elit:6
    8:jit!:10 true 3:3:j3 7:er:8 ok-off
    |}]
;;

(* 5. Mixed-layout unions (tagged and niche-filled) under GC stress *)
let%expect_test "mixed layout: tagged and niche-filled mixed unions under GC \
                 stress"
  =
  let _ : Core_ir.Program.t =
    diff_source
      {|
type triple = { x : int; y : string; z : int }

type tagged_mixed =
  | A of (int * string)
  | B of (string * int)
  | C of triple
  | Empty

let show_tagged (v : tagged_mixed) : string =
  match v with
  | A (n, s) -> String.append "A:" (String.append (Int.to_string n) (String.append "," s))
  | B (s, n) -> String.append "B:" (String.append s (String.append "," (Int.to_string n)))
  | C r ->
    String.append "C:"
      (String.append (Int.to_string r.x)
         (String.append "," (String.append r.y (String.append "," (Int.to_string r.z)))))
  | Empty -> "Empty"

let show_opt (o : option[int * string]) : string =
  match o with
  | None -> "None"
  | Some (n, s) ->
    String.append "Some(" (String.append (Int.to_string n) (String.append "," (String.append s ")")))

let main =
  let p = Ptr.make (A (1, String.append "al" "pha")) in
  print_string (show_tagged p.*); print_string " ";
  p.* <- B (String.append "be" "ta", 2);
  print_string (show_tagged p.*); print_string " ";
  p.* <- C { x = 3; y = String.append "gam" "ma"; z = 4 };
  print_string (show_tagged p.*); print_string " ";
  p.* <- Empty;
  print_string (show_tagged p.*); print_endline "";

  let o = Ptr.make (Some (42, String.append "ni" "che")) in
  print_string (show_opt o.*); print_string " ";
  o.* <- None;
  print_string (show_opt o.*); print_string " ";
  o.* <- Some (99, String.append "ag" "ain");
  print_string (show_opt o.*); print_endline ""
|}
  in
  let _ : Core_ir.Program.t =
    run_native_both
      (bool_helpers
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

type triple = { x : int; y : string; z : int }

type tagged_mixed =
  | A of (int * string)
  | B of (string * int)
  | C of triple
  | Empty

type mixed_rec = { a : int; b : string; c : int }

let main =
  (* Exercise Write_plan.ptr_offsets zeroing stale pointer words across
     variant transitions followed immediately by GC *)
  let p = Ptr.make (A (1, String.append "a" "1")) in
  let o1 = Ptr.make (Some (10, String.append "o" "1")) in
  let o2 = Ptr.make (Some { a = 1; b = String.append "r" "1"; c = 2 }) in
  let arr = Array.make 4 (A (0, String.append "init" "0")) in
  let loop (i : int) (ok : bool) : bool =
    match Int.lt i 40 with
    | true ->
      let s = String.append "iter_" (Int.to_string i) in
      let kind = Int.rem i 4 in
      (match kind with
       | 0 -> p.* <- A (i, s); arr.[0] <- A (i, s)
       | 1 -> p.* <- B (s, i); arr.[1] <- B (s, i)
       | 2 ->
         p.* <- C { x = i; y = s; z = Int.add i 1 };
         arr.[2] <- C { x = i; y = s; z = Int.add i 1 }
       | _ -> p.* <- Empty; arr.[3] <- Empty);
      (match Int.equal (Int.rem i 2) 0 with
       | true ->
         o1.* <- Some (i, s);
         o2.* <- Some { a = i; b = s; c = Int.add i 10 }
       | false ->
         o1.* <- None;
         o2.* <- None);
      gc_collect ();
      let p_ok =
        match p.* with
        | A (n, st) -> band (Int.equal kind 0) (band (Int.equal n i) (String.equal st s))
        | B (st, n) -> band (Int.equal kind 1) (band (Int.equal n i) (String.equal st s))
        | C r ->
          band (Int.equal kind 2)
            (band (Int.equal r.x i)
               (band (String.equal r.y s) (Int.equal r.z (Int.add i 1))))
        | Empty -> Int.equal kind 3
      in
      let o_ok =
        match (o1.*, o2.*) with
        | (Some (n1, s1), Some r) ->
          band (Int.equal (Int.rem i 2) 0)
            (band (Int.equal n1 i)
               (band (String.equal s1 s)
                  (band (Int.equal r.a i)
                     (band (String.equal r.b s) (Int.equal r.c (Int.add i 10))))))
        | (None, None) -> Int.equal (Int.rem i 2) 1
        | _ -> false
      in
      loop (Int.add i 1) (band ok (band p_ok o_ok))
    | false -> ok
  in
  print_bool (loop 0 true); print_endline ""
|}
      )
  in
  [%expect
    {|
    A:1,alpha B:beta,2 C:3,gamma,4 Empty
    Some(42,niche) None Some(99,again)
    true
    |}]
;;

(* 6. Only the producer loads a single module. Churn repeatedly loads distinct
   modules at a second site. Both sites precede the final two collections. *)
let check_producer_unloaded events =
  let open Stag_jit.Session.Lifecycle in
  let fail () =
    raise_s [%message "Unexpected JIT module lifecycle" (events : t list)]
  in
  let sites =
    List.filter_map events ~f:(function
      | Loaded { site; module_id } -> Some (site, module_id)
      | Finalized _ | Unloaded _ -> None)
    |> Int.Map.of_alist_multi
    |> Map.data
  in
  let producer =
    match sites with
    | [ [ id ]; _ :: _ :: _ ] | [ _ :: _ :: _; [ id ] ] -> id
    | _ -> fail ()
  in
  match
    List.filter events ~f:(function
      | Loaded { module_id; _ } | Finalized module_id | Unloaded module_id ->
      module_id = producer)
  with
  | [ Loaded _; Finalized _; Unloaded _ ] -> ()
  | _ -> fail ()
;;

let%expect_test "mixed layout: JIT run_object unload preserves Desc_fixed and \
                 Desc_array descriptors"
  =
  let big_decls = big_mixed_decls () in
  let _ : Core_ir.Program.t =
    run_native_both
      ~runtime_codegen:true
      ~check_lifecycle:check_producer_unloaded
      (big_decls
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

let build (n : int) =
  match n with
  | 0 -> .< 0 >.
  | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.

let churn (i : int) : unit =
  match Int.le i 0 with
  | true -> ()
  | false ->
    let _ = Stag.Code.run .< Int.add 100 .~(build i) >. in
    gc_collect ();
    churn (Int.sub i 1)

let main =
  let kept =
    Stag.Code.run
      .< let local_pair : (big_mixed * list['a]) = (make_big "rglob_" 900, []) in
         let ok_local =
           match (local_pair : (big_mixed * list[int])) with
           | (r, _) -> check_big "rglob_" 900 r
         in
         let p = Ptr.make (make_big "kept_big_" 700) in
         let a_big = [| make_big "kept_ab0_" 800; make_big "kept_ab1_" 810 |] in
         let a_pair = [| (1, String.append "k" "1"); (2, String.append "k" "2") |] in
         (ok_local, p, a_big, a_pair) >.
  in
  churn 24;
  gc_collect ();
  gc_collect ();
  match kept with
  | (ok_local, p, a_big, a_pair) ->
    let ok_p = check_big "kept_big_" 700 p.* in
    let ok_ab =
      band (check_big "kept_ab0_" 800 a_big.[0]) (check_big "kept_ab1_" 810 a_big.[1])
    in
    let ok_ap =
      match a_pair.[1] with
      | (n, s) -> band (Int.equal n 2) (String.equal s "k2")
    in
    print_bool ok_local; print_string " ";
    print_bool ok_p; print_string " ";
    print_bool ok_ab; print_string " ";
    print_bool ok_ap; print_endline ""
|}
      )
  in
  [%expect {| true true true true |}]
;;

(* A polymorphic let inside a quote is specialised inline, not necessarily
   emitted as a global. Exercise the actual run-object entry and fini with a
   definite mixed global. A C local is not a Stag root, so we can observe the
   lifetime of its sole referent without exposing the GC's root table. *)
let mixed_root_fixture (host : Core_ir.Program.t) =
  let open Core_ir in
  (* The executable exports its globals too. Keep the run object's symbols
     distinct so that the loader cannot interpose a definition from the host. *)
  let fresh map to_int of_int =
    let next =
      ref
        (match Map.max_elt map with
         | None -> 0
         | Some (id, _) -> to_int id + 1)
    in
    fun () ->
      let id = of_int !next in
      incr next;
      id
  in
  let global = fresh host.globals Global_id.to_int Global_id.of_int in
  let entry = fresh host.functions Fn_id.to_int Fn_id.of_int () in
  let b = Builder.create ~id:entry ~name:"noop" ~ret:None in
  let (_ : Vreg.t) = Builder.add_param b (Ptr Raw) in
  let (_ : Vreg.t) = Builder.add_param b (Ptr Raw) in
  let bb, _ = Builder.new_block b () in
  Builder.switch_to b bb;
  Builder.terminate b (Return None);
  let owner : Global.t =
    { id = global ()
    ; name = "owner"
    ; bytes = 8
    ; align = 8
    ; ptr_bitmap = Stag_runtime.Bitmap.empty
    ; mutable_ = true
    ; init = Zero
    }
  in
  let slot = 64 in
  let mixed =
    { owner with
      id = global ()
    ; name = "mixed"
    ; bytes = 8 * (slot + 1)
    ; ptr_bitmap = Stag_runtime.Bitmap.single slot
    }
  in
  let program =
    Program.of_arrays
      ~statics:[||]
      ~globals:[| owner; mixed |]
      ~exn_names:[||]
      ~externs:[||]
      ~functions:[| Builder.finalize b ~entry:bb |]
      ~init_fns:[]
      ~entry_fn:None
  in
  Or_error.ok_exn (Verify.check_program program);
  let m : Lower.Jit.Module.t =
    { id = 0
    ; program_object = None
    ; run_object =
        { fns = Map.key_set program.functions
        ; statics = Map.key_set program.statics
        ; globals = Map.key_set program.globals
        ; first_exn = 0
        ; exn_names = [||]
        ; program
        }
    ; entry
    ; owner_cell = owner.id
    ; poly_captures = []
    ; seal_delta = ""
    }
  in
  m, mixed.id, slot
;;

let%expect_test "split JIT statics: resolve declarations, not their \
                 initialisers"
  =
  let open Core_ir in
  let object_program statics =
    Program.of_arrays
      ~statics
      ~globals:[||]
      ~exn_names:[||]
      ~externs:[||]
      ~functions:[||]
      ~init_fns:[]
      ~entry_fn:None
  in
  let m, _, _ = mixed_root_fixture (object_program [||]) in
  let ptr_bitmap = Stag_runtime.Bitmap.single 0 in
  let imported : Static_data.t =
    { id = Static_id.of_int 0
    ; kind =
        Scanned
          { words =
              [| Static_addr (Static_id.of_int 9); Fn_addr (Fn_id.of_int 121) |]
          ; ptr_bitmap
          ; header_desc = None
          }
    }
  in
  let desc : Static_data.t =
    { id = Static_id.of_int 1
    ; kind = Type_desc { size_words = 51; ptr_bitmap }
    }
  in
  let words = Array.create ~len:51 (Static_data.Word.Int64 0L) in
  words.(0) <- Static_addr imported.id;
  let defined : Static_data.t =
    { id = Static_id.of_int 2
    ; kind = Scanned { words; ptr_bitmap; header_desc = Some desc.id }
    }
  in
  let check name statics =
    let program = object_program statics in
    let obj : Lower.Jit.Object.t =
      { fns = Fn_id.Set.empty
      ; statics = Static_id.Set.singleton defined.id
      ; globals = Global_id.Set.empty
      ; first_exn = 0
      ; exn_names = [||]
      ; program
      }
    in
    let linking =
      Llvm.Linking.Jit_program_object { m with program_object = Some obj }
    in
    printf
      "%s: emitted=%b\n"
      name
      (Result.is_ok (Llvm.Emit.emit_text ~linking program))
  in
  check "direct declarations present" [| imported; desc; defined |];
  let external_kind name kind =
    check name [| { imported with kind }; desc; defined |]
  in
  let external_scanned name words ptr_bitmap header_desc =
    external_kind name (Scanned { words; ptr_bitmap; header_desc })
  in
  let large = Array.create ~len:51 (Static_data.Word.Int64 0L) in
  large.(0) <- Null;
  external_scanned
    "omitted external descriptor dependency"
    large
    ptr_bitmap
    (Some (Static_id.of_int 42));
  external_scanned "external missing descriptor slot" large ptr_bitmap None;
  external_scanned
    "external bad bitmap"
    [| Null |]
    (Stag_runtime.Bitmap.single 1)
    None;
  external_scanned "external bad pointer word" [| Int64 0L |] ptr_bitmap None;
  let extra name kind =
    check
      name
      [| imported
       ; desc
       ; defined
       ; { Static_data.id = Static_id.of_int 3; kind }
      |]
  in
  extra "external negative buffer" (Zero_buf (-1));
  extra
    "external oversized fixed"
    (Type_desc { size_words = 1 lsl 32; ptr_bitmap });
  extra
    "external invalid stride"
    (Array_desc { elem_bytes = 7; elem_bitmap = ptr_bitmap });
  check "missing direct declaration" [| desc; defined |];
  check "missing descriptor" [| imported; defined |];
  check
    "wrong external descriptor"
    [| imported
     ; { desc with kind = Type_desc { size_words = 52; ptr_bitmap } }
     ; defined
    |];
  [%expect
    {|
    direct declarations present: emitted=true
    omitted external descriptor dependency: emitted=true
    external missing descriptor slot: emitted=false
    external bad bitmap: emitted=false
    external bad pointer word: emitted=false
    external negative buffer: emitted=false
    external oversized fixed: emitted=false
    external invalid stride: emitted=false
    missing direct declaration: emitted=false
    missing descriptor: emitted=false
    wrong external descriptor: emitted=false
    |}]
;;

let%expect_test "mixed layout: JIT fini removes the large mixed global root" =
  let host =
    lower_source_exn
      {|
external probe : unit -> unit = "probe"
let main = probe ()
|}
  in
  let m, mixed, slot = mixed_root_fixture host in
  let probe =
    sprintf
      {|
#include "stag_rt.h"
#include <dlfcn.h>
#include <stdio.h>
#include <stdlib.h>

static void check(int ok, const char *what) {
  if (!ok) { fprintf(stderr, "probe failed: %%s\n", what); exit(1); }
}

void probe(void) {
  const char *path = getenv("STAG_TEST_MODULE");
  check(path != NULL, "missing module path");
  void *module = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (!module) { fprintf(stderr, "dlopen: %%s\n", dlerror()); exit(1); }
  void (*entry)(void *, void *) = dlsym(module, "%s");
  void (*fini)(void) = dlsym(module, "%s");
  void **root = dlsym(module, "%s");
  check(entry && fini && root, "missing run-object symbol");
  entry(NULL, NULL);
  entry(NULL, NULL); /* register once, not twice */
  void *p = stag_string_alloc("root", 4);
  check(p != NULL, "allocation");
  void **word = root + %d;
  *word = p;
  stag_gc_collect();
  printf("registered=%%d ", stag_heap_block_start(p) == p);
  fini();
  check(*word == p, "fini cleared the pointer instead of unregistering");
  stag_gc_collect();
  printf("released=%%d ", stag_heap_block_start(p) == NULL);
  if (dlclose(module)) { fprintf(stderr, "dlclose: %%s\n", dlerror()); exit(1); }
  stag_gc_collect();
  puts("collected after unload");
}
|}
      (Llvm.Linking.entry_symbol m)
      (Llvm.Linking.run_fini_symbol m)
      (Llvm.Linking.global_symbol mixed)
      slot
  in
  with_temp_dir ~f:(fun dir ->
    let shim = Filename.concat dir "probe.c" in
    let output = Filename.concat dir "run.so" in
    Out_channel.write_all shim ~data:probe;
    Or_error.ok_exn (Llvm.Compile.compile_jit_object m ~object_:`Run ~output);
    let run rt_archive =
      let res =
        compile_and_run_program
          ~runtime_codegen:true
          ~rt_archive
          ~extra_objects:
            [ "-I"; Filename_unix.realpath "../../../c_runtime"; shim ]
          ~env:[ "STAG_TEST_MODULE", output ]
          host
      in
      if res.exit_code <> 0 || not (String.is_empty res.stderr)
      then raise_s [%message "JIT global probe failed" (res : Run_result.t)];
      print_string res.stdout
    in
    run (Llvm.Compile.embedded_rt_archive ());
    run Stag_runtime_archive.content);
  [%expect
    {|
    registered=1 released=1 collected after unload
    registered=1 released=1 collected after unload
    |}]
;;

(* 7. Clear_region_ptrs (clear_words) preserves sub-word scalars (bool/char)
   placed immediately before a region_ allocating local pointers. *)
let%expect_test "mixed layout: Clear_region_ptrs preserves sub-word scalars \
                 across region exit"
  =
  let source =
    bool_helpers
    ^ {|
let check_clear (flag : bool) (ch : char) : (bool * char * int) =
  let b1 = flag in
  let c1 = ch in
  let len =
    region_ (
      let x = stack_ (Box.make (String.append "h" "i")) in
      let y = stack_ (Box.make (10, String.append "o" "k")) in
      Int.add (String.length x.*)
        (match y.* with | (n, s) -> Int.add n (String.length s))
    )
  in
  (b1, c1, len)

let main =
  (match check_clear true 'Z' with
   | (b, c, n) ->
     print_bool b; print_string ":";
     print_char c; print_string ":";
     print_int n; print_string " ");
  (match check_clear false 'a' with
   | (b, c, n) ->
     print_bool b; print_string ":";
     print_char c; print_string ":";
     print_int n; print_endline "")
|}
  in
  let _ : Core_ir.Program.t = diff_source source in
  let _ : Core_ir.Program.t =
    run_native_both
      (bool_helpers
       ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"

let check_clear_gc (flag : bool) (ch : char) : (bool * char * int) =
  let b1 = flag in
  let c1 = ch in
  let len =
    region_ (
      let x = stack_ (Box.make (String.append "h" "i")) in
      String.length x.*
    )
  in
  gc_collect ();
  (b1, c1, len)

let main =
  match check_clear_gc true 'Q' with
  | (b, c, n) ->
    print_bool b; print_string ":";
    print_char c; print_string ":";
    print_int n; print_endline ""
|}
      )
  in
  [%expect {|
    true:Z:14 false:a:14
    true:Q:2
    |}]
;;
