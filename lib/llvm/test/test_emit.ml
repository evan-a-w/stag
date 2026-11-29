open! Import
open Test_helpers

let run_both_opts source =
  let prog = lower_source_exn source in
  Or_error.ok_exn (check_zero_clang_warnings ~opt_level:O0 prog);
  Or_error.ok_exn (check_zero_clang_warnings ~opt_level:O2 prog);
  let r0 = compile_and_run_program ~opt_level:O0 prog in
  let r2 = compile_and_run_program ~opt_level:O2 prog in
  if not (Run_result.equal r0 r2)
  then
    raise_s
      [%message
        "-O0 and -O2 output mismatch" (r0 : Run_result.t) (r2 : Run_result.t)];
  r2
;;

let%expect_test "fib, tail loop (1M iters), closures, ADTs, arrays, regions" =
  let res =
    run_both_opts
      {|
let fib n =
  match Int.lt n 2 with
  | true -> n
  | false -> Int.add (fib (Int.sub n 1)) (fib (Int.sub n 2))

let sum_loop n acc =
  match Int.le n 0 with
  | true -> acc
  | false -> sum_loop (Int.sub n 1) (Int.add acc n)

let make_adder k = fun x -> Int.add k x

type tree = Leaf of int | Node of box[tree * tree]

let tree_sum t =
  match t with
  | Leaf n -> n
  | Node b ->
    match b.* with
    | (l, r) -> Int.add (tree_sum l) (tree_sum r)

let build_tree depth n =
  match Int.le depth 0 with
  | true -> Leaf n
  | false ->
    let d = Int.sub depth 1 in
    Node (Box.make (build_tree d n, build_tree d (Int.add n 1)))

let region_work n =
  region_ (
    let b = stack_ (Box.make n) in
    let c = stack_ (Box.make (Int.mul b.* 2)) in
    Int.add b.* c.*
  )

let exclave_pair n =
  exclave_ (stack_ (Box.make (Int.add n 1)))

let test_exclave n =
  region_ (
    let p = exclave_pair n in
    p.*
  )

let _ =
  print_int (fib 20); print_endline "";
  print_int (sum_loop 1000000 0); print_endline "";
  let add5 = make_adder 5 in
  print_int (add5 37); print_endline "";
  print_int (tree_sum (build_tree 4 1)); print_endline "";
  let arr = [| 10; 20; 30; 40 |] in
  arr.[2] <- 99;
  print_int (Int.add arr.[0] arr.[2]); print_endline "";
  print_int (region_work 14); print_endline "";
  print_int (test_exclave 41); print_endline ""
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res
     ((exit_code 0) (stdout  "6765\
                            \n500000500000\
                            \n42\
                            \n48\
                            \n109\
                            \n42\
                            \n42\
                            \n")
      (stderr "")))
    |}]
;;

let%expect_test "setjmp/longjmp volatile soundness: let mut across try at -O0 \
                 and -O2"
  =
  let res =
    run_both_opts
      {|
let test_scalar (_ : unit) =
  let mut x = 0 in
  match (x <- 42; raise (Failure "boom")) with
  | _ -> x
  | exception Failure _ -> x

let test_nested (_ : unit) =
  let mut a = 1 in
  let mut b = "init" in
  let res =
    match
      a <- 10;
      b <- "outer";
      match
        a <- 20;
        b <- "inner";
        raise (Invalid_argument "inner")
      with
      | _ -> 0
      | exception Failure _ -> 1
    with
    | n -> n
    | exception Invalid_argument msg ->
      print_string b; print_string ":"; print_string msg; print_string ":";
      a
  in
  res

let test_loop_mut (_ : unit) =
  let mut acc = 0 in
  let go i =
    match Int.ge i 10 with
    | true -> ()
    | false ->
      acc <- Int.add acc i;
      match Int.equal i 5 with
      | true -> raise (Failure "stop")
      | false -> go (Int.add i 1)
  in
  match go 0 with
  | () -> acc
  | exception Failure _ -> acc

let _ =
  print_int (test_scalar ()); print_endline "";
  print_int (test_nested ()); print_endline "";
  print_int (test_loop_mut ()); print_endline ""
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res ((exit_code 0) (stdout  "42\
                                \ninner:inner:20\
                                \n15\
                                \n") (stderr "")))
    |}]
;;

let%expect_test "C external calls (abs, strlen, toupper) and range checks" =
  let res =
    run_both_opts
      {|
external c_abs : C.int -> C.int = "abs"
external c_strlen : string -> C.size_t = "strlen"
external c_toupper : C.int -> C.int = "toupper"

let _ =
  print_int (c_abs (Int.neg 12345)); print_endline "";
  print_int (c_strlen "hello world"); print_endline "";
  print_char (Char.of_code (c_toupper (Char.code 'a'))); print_endline "";
  (match c_strlen "a\000b" with
   | _ -> print_endline "unexpected"
   | exception Failure msg -> print_endline msg);
  (match c_abs 9999999999999 with
   | _ -> print_endline "unexpected"
   | exception Failure msg -> print_endline msg)
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res
     ((exit_code 0)
      (stdout
        "12345\
       \n11\
       \nA\
       \nThe external strlen: argument 1 contains a NUL byte\
       \nThe external abs: argument 1 is out of range of C.int\
       \n")
      (stderr "")))
    |}]
;;

let%expect_test "GC stress test: heavy allocation of lists, strings, closures, \
                 arrays, regions"
  =
  let res =
    compile_and_run_source
      ~opt_level:O2
      {|
let make_list n acc =
  match Int.le n 0 with
  | true -> acc
  | false -> make_list (Int.sub n 1) (Cons (Box.make (n, acc)))

let sum_list xs acc =
  match xs with
  | Nil -> acc
  | Cons b ->
    match b.* with
    | (x, rest) -> sum_list rest (Int.add acc x)

let stress_gc rounds acc =
  match Int.le rounds 0 with
  | true -> acc
  | false ->
    let xs = make_list 500 Nil in
    let s = sum_list xs 0 in
    let str = String.append "r=" (Int.to_string s) in
    let arr = Array.make 64 str in
    let reg_v =
      region_ (
        let b = stack_ (Box.make (String.length arr.[32])) in
        let f = fun k -> Int.add b.* k in
        f 1
      )
    in
    stress_gc (Int.sub rounds 1) (Int.add acc (Int.add s reg_v))

let _ =
  print_int (stress_gc 200 0); print_endline ""
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect {| (res ((exit_code 0) (stdout "25051800\n") (stderr ""))) |}]
;;

let%expect_test "aggressive GC stress (stag_gc_set_config 0 0) across \
                 closures, arrays, regions, and try"
  =
  let res =
    run_both_opts
      {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"

let make_list n acc =
  match Int.le n 0 with
  | true -> acc
  | false -> make_list (Int.sub n 1) (Cons (Box.make (n, acc)))

let sum_list xs acc =
  match xs with
  | Nil -> acc
  | Cons b ->
    match b.* with
    | (x, rest) -> sum_list rest (Int.add acc x)

let add3 a b c = Int.add (Int.add a b) c

let work rounds acc =
  match Int.le rounds 0 with
  | true -> acc
  | false ->
    let xs = make_list 12 Nil in
    let partial = add3 (sum_list xs 0) in
    let partial2 = partial rounds in
    let arr = Array.make 4 (String.append "k=" (Int.to_string rounds)) in
    let mut caught = 0 in
    let exn_v =
      match
        caught <- String.length arr.[2];
        gc_collect ();
        raise (Failure arr.[1])
      with
      | _ -> 0
      | exception Failure msg -> Int.add caught (String.length msg)
    in
    let reg_v =
      region_ (
        let b = stack_ (Box.make (partial2 exn_v)) in
        let f = fun k -> Int.add b.* k in
        gc_collect ();
        f 1
      )
    in
    work (Int.sub rounds 1) (Int.add acc reg_v)

let _ =
  gc_set_config 0 0;
  print_int (work 15 0); print_endline ""
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect {| (res ((exit_code 0) (stdout "1407\n") (stderr ""))) |}]
;;

let%expect_test "tail calls through capturing closures keep O(1) stack and \
                 shadow depth"
  =
  let res =
    compile_and_run_source
      ~opt_level:O2
      {|
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

let test_unary n =
  let step = 1 in
  let mut base_depth = Int.neg 1 in
  let mut max_delta = 0 in
  let go k =
    let d = shadow_depth () in
    (match Int.lt base_depth 0 with
     | true -> base_depth <- d
     | false ->
       let delta = Int.sub d base_depth in
       match Int.gt delta max_delta with
       | true -> max_delta <- delta
       | false -> ());
    match Int.le k 0 with
    | true -> max_delta
    | false -> go (Int.sub k step)
  in
  go n

let test_binary n =
  let step = 1 in
  let mut base_depth = Int.neg 1 in
  let mut max_delta = 0 in
  let go k acc =
    let d = shadow_depth () in
    (match Int.lt base_depth 0 with
     | true -> base_depth <- d
     | false ->
       let delta = Int.sub d base_depth in
       match Int.gt delta max_delta with
       | true -> max_delta <- delta
       | false -> ());
    match Int.le k 0 with
    | true -> (acc, max_delta)
    | false -> go (Int.sub k step) (Int.add acc step)
  in
  go n 0

let _ =
  print_int (test_unary 200000); print_endline "";
  match test_binary 200000 with
  | (sum, delta) ->
    print_int sum; print_string " "; print_int delta; print_endline ""
|}
  in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res ((exit_code 0) (stdout  "0\
                                \n200000 0\
                                \n") (stderr "")))
    |}]
;;

let%expect_test "compile_to_object produces a non-empty object file" =
  let prog = lower_source_exn "let f x = Int.add x 1" in
  let size =
    with_temp_dir ~f:(fun dir ->
      let obj = Filename.concat dir "mod.o" in
      Or_error.ok_exn
        (Llvm.Compile.compile_to_object ~opt_level:O2 prog ~output:obj);
      String.length (In_channel.read_all obj))
  in
  let non_empty = size > 0 in
  print_s [%message (non_empty : bool)];
  [%expect {| (non_empty true) |}]
;;

let%expect_test "direct Core_ir phi edge splitting for duplicate Branch and \
                 Switch targets"
  =
  let open Core_ir in
  let b_helper =
    Builder.create ~id:(Fn_id.of_int 0) ~name:"dup_edges" ~ret:(Some I64)
  in
  let p_mode = Builder.add_param b_helper I64 in
  let bb0, _ = Builder.new_block b_helper () in
  let bb_join, join_params = Builder.new_block b_helper ~params:[ I64 ] () in
  let bb_br, _ = Builder.new_block b_helper () in
  let bb_br_join, br_params = Builder.new_block b_helper ~params:[ I64 ] () in
  Builder.switch_to b_helper bb0;
  let c10 = Builder.const_i64 b_helper 10L in
  let c20 = Builder.const_i64 b_helper 20L in
  let c30 = Builder.const_i64 b_helper 30L in
  Builder.terminate
    b_helper
    (Switch
       { scrutinee = p_mode
       ; cases = [ 0L, bb_join, [ c10 ]; 1L, bb_join, [ c20 ] ]
       ; default = bb_join
       ; default_args = [ c30 ]
       });
  Builder.switch_to b_helper bb_join;
  Builder.terminate b_helper (Jump { target = bb_br; args = [] });
  Builder.switch_to b_helper bb_br;
  let v_sw = List.hd_exn join_params in
  let is_ten = Builder.icmp b_helper Eq v_sw c10 in
  let c1 = Builder.const_i64 b_helper 1L in
  let c2 = Builder.const_i64 b_helper 2L in
  Builder.terminate
    b_helper
    (Branch
       { cond = is_ten
       ; then_ = bb_br_join
       ; then_args = [ c1 ]
       ; else_ = bb_br_join
       ; else_args = [ c2 ]
       });
  Builder.switch_to b_helper bb_br_join;
  let v_br = List.hd_exn br_params in
  let total = Builder.binop b_helper I64 Add v_sw v_br in
  Builder.terminate b_helper (Return (Some total));
  let fn0 = Builder.finalize b_helper ~entry:bb0 in
  let b_main = Builder.create ~id:(Fn_id.of_int 1) ~name:"entry" ~ret:None in
  let m0, _ = Builder.new_block b_main () in
  Builder.switch_to b_main m0;
  List.iter [ 0L; 1L; 9L ] ~f:(fun arg ->
    let r =
      Builder.emit_val
        b_main
        I64
        (Direct_call
           { callee = Fn_id.of_int 0; args = [ Builder.const_i64 b_main arg ] })
    in
    Builder.emit_void b_main (Runtime_call { fn = Print_int; args = [ r ] });
    Builder.emit_void b_main (Runtime_call { fn = Print_newline; args = [] }));
  Builder.terminate b_main (Return None);
  let fn1 = Builder.finalize b_main ~entry:m0 in
  let program : Program.t =
    { statics = [||]
    ; globals = [||]
    ; exn_names = [||]
    ; externs = [||]
    ; functions = [| fn0; fn1 |]
    ; init_fns = []
    ; entry_fn = Fn_id.of_int 1
    }
  in
  Or_error.ok_exn (Verify.check_program program);
  Or_error.ok_exn (check_zero_clang_warnings ~opt_level:O2 program);
  let res = compile_and_run_program ~opt_level:O2 program in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res ((exit_code 0) (stdout  "11\
                                \n22\
                                \n32\
                                \n") (stderr "")))
    |}]
;;

let%expect_test "narrow C extern/runtime return values omit signext/zeroext \
                 while narrow params keep them"
  =
  let prog =
    lower_source_exn
      {|
external f_i8 : C.int8 -> C.int8 = "test_narrow_i8"
external f_u8 : C.uint8 -> C.uint8 = "test_narrow_u8"
external f_i16 : C.int16 -> C.int16 = "test_narrow_i16"
external f_u16 : C.uint16 -> C.uint16 = "test_narrow_u16"
external f_bool : bool -> bool = "test_narrow_bool"
external f_char : char -> char = "test_narrow_char"

let _ =
  let _ = f_i8 1 in
  let _ = f_u8 2 in
  let _ = f_i16 3 in
  let _ = f_u16 4 in
  let _ = f_bool true in
  let _ = f_char 'a' in
  let _ = String.equal "a" "b" in
  print_char 'x'
|}
  in
  Or_error.ok_exn (check_zero_clang_warnings ~opt_level:O2 prog);
  let ir = Or_error.ok_exn (Llvm.Compile.emit_llvm_ir prog) in
  let strip_ssa_names line =
    String.split line ~on:' '
    |> List.map ~f:(fun tok ->
      if String.is_prefix tok ~prefix:"%"
      then (
        let suffix =
          if String.is_suffix tok ~suffix:","
          then ","
          else if String.is_suffix tok ~suffix:")"
          then ")"
          else ""
        in
        "%v" ^ suffix)
      else tok)
    |> String.concat ~sep:" "
  in
  String.split_lines ir
  |> List.filter ~f:(fun line ->
    String.is_substring line ~substring:"@test_narrow_"
    || String.is_substring line ~substring:"@stag_string_equal"
    || String.is_substring line ~substring:"@stag_print_char")
  |> List.iter ~f:(fun line -> print_endline (strip_ssa_names line));
  [%expect
    {|
    declare i8 @test_narrow_i8(i8 signext)
    declare i8 @test_narrow_u8(i8 zeroext)
    declare i16 @test_narrow_i16(i16 signext)
    declare i16 @test_narrow_u16(i16 zeroext)
    declare i8 @test_narrow_bool(i8 zeroext)
    declare i8 @test_narrow_char(i8 signext)
    declare i8 @stag_string_equal(ptr, ptr)
    declare void @stag_print_char(i8 zeroext)
      %v = call i8 @stag_string_equal(ptr %v, ptr %v)
      call void @stag_print_char(i8 zeroext %v)
      %v = call i8 @test_narrow_i8(i8 signext %v)
      %v = call i8 @test_narrow_u8(i8 zeroext %v)
      %v = call i16 @test_narrow_i16(i16 signext %v)
      %v = call i16 @test_narrow_u16(i16 zeroext %v)
      %v = call i8 @test_narrow_bool(i8 zeroext %v)
      %v = call i8 @test_narrow_char(i8 signext %v)
    |}]
;;

let%expect_test "extern symbol collisions with reserved compiler/runtime \
                 symbols fail cleanly"
  =
  let check_reserved sym =
    let prog =
      lower_source_exn
        (sprintf
           {|
external bad : unit -> int = %S
let _ = print_int (bad ())
|}
           sym)
    in
    match Llvm.Compile.emit_llvm_ir prog with
    | Ok _ -> printf "%s: UNEXPECTED OK\n" sym
    | Error err -> printf "%s: %s\n" sym (Error.to_string_hum err)
  in
  List.iter
    [ "main"
    ; "_setjmp"
    ; "stag_raise"
    ; "stag_exit"
    ; "stag_fn_0_entry"
    ; "stag_s_0"
    ; "stag_g_0_scalar"
    ; "stag_exn_names"
    ; "stag_static_bytes"
    ; "llvm.memmove.p0.p0.i64"
    ]
    ~f:check_reserved;
  let allowed =
    lower_source_exn
      {|
external gc_collect : unit -> unit = "stag_gc_collect"
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"
let _ =
  gc_collect ();
  print_int (shadow_depth ());
  print_endline ""
|}
  in
  let res = compile_and_run_program ~opt_level:O2 allowed in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    main: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol main))
    _setjmp: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol _setjmp))
    stag_raise: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_raise))
    stag_exit: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_exit))
    stag_fn_0_entry: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_fn_0_entry))
    stag_s_0: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_s_0))
    stag_g_0_scalar: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_g_0_scalar))
    stag_exn_names: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_exn_names))
    stag_static_bytes: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_static_bytes))
    llvm.memmove.p0.p0.i64: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol llvm.memmove.p0.p0.i64))
    (res ((exit_code 0) (stdout "2\n") (stderr "")))
    |}]
;;
