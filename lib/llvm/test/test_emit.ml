open! Import
open Test_helpers

let%expect_test "descriptor bounds checked independently by verification and \
                 emission"
  =
  let open Core_ir in
  let b = Builder.create ~id:(Fn_id.of_int 0) ~name:"entry" ~ret:None in
  let entry, _ = Builder.new_block b () in
  Builder.switch_to b entry;
  Builder.terminate b (Return None);
  let fn = Builder.finalize b ~entry in
  let ptr_bitmap = Stag_runtime.Bitmap.single 0 in
  let check label ?frame statics =
    let program =
      Program.of_arrays
        ~statics
        ~globals:[||]
        ~exn_names:[||]
        ~externs:[||]
        ~functions:[| { fn with frame } |]
        ~init_fns:[]
        ~entry_fn:(Some fn.id)
    in
    printf
      "%s: verified=%b emitted=%b\n"
      label
      (Result.is_ok (Verify.check_program program))
      (Result.is_ok (Llvm.Compile.emit_llvm_ir program))
  in
  let limit = 1 lsl 32 in
  let static label kind =
    check label [| { Static_data.id = Static_id.of_int 0; kind } |]
  in
  let fixed label size_words =
    static label (Type_desc { size_words; ptr_bitmap })
  in
  let array label elem_bytes =
    static label (Array_desc { elem_bytes; elem_bitmap = ptr_bitmap })
  in
  let frame label size_words =
    check label ~frame:{ bytes = size_words * 8; ptr_bitmap } [||]
  in
  fixed "max fixed" (limit - 1);
  fixed "oversized fixed" limit;
  array "max aligned stride" (limit - 8);
  array "oversized stride" limit;
  array "would truncate to 16" (limit + 16);
  let empty label elem_bytes =
    static
      label
      (Array_desc { elem_bytes; elem_bitmap = Stag_runtime.Bitmap.empty })
  in
  empty "empty bitmap, zero stride" 0;
  empty "empty bitmap, unaligned stride" 3;
  empty "empty bitmap, aligned stride" 8;
  frame "max frame" (limit - 1);
  frame "oversized frame" limit;
  let desc_id = Static_id.of_int 0 in
  let scanned ?(length = 51) header_desc : Static_data.t =
    let words =
      Array.init length ~f:(fun i ->
        if i = 0 then Static_data.Word.Null else Int64 0L)
    in
    { id = Static_id.of_int 1
    ; kind = Scanned { words; ptr_bitmap; header_desc }
    }
  in
  let desc size_words ptr_bitmap : Static_data.t =
    { id = desc_id; kind = Type_desc { size_words; ptr_bitmap } }
  in
  let valid = desc 51 ptr_bitmap in
  let referenced = scanned (Some desc_id) in
  check "matching descriptor" [| valid; referenced |];
  check "missing descriptor" [| valid; scanned None |];
  check "unknown descriptor" [| valid; scanned (Some (Static_id.of_int 2)) |];
  check
    "unexpected inline descriptor"
    [| desc 50 ptr_bitmap; scanned ~length:50 (Some desc_id) |];
  check
    "wrong descriptor kind"
    [| { Static_data.id = desc_id; kind = Bytes "not a descriptor" }
     ; referenced
    |];
  check "wrong descriptor size" [| desc 52 ptr_bitmap; referenced |];
  check
    "wrong descriptor bitmap"
    [| desc 51 (Stag_runtime.Bitmap.single 1); referenced |];
  [%expect
    {|
    max fixed: verified=true emitted=true
    oversized fixed: verified=false emitted=false
    max aligned stride: verified=true emitted=true
    oversized stride: verified=false emitted=false
    would truncate to 16: verified=false emitted=false
    empty bitmap, zero stride: verified=false emitted=false
    empty bitmap, unaligned stride: verified=false emitted=false
    empty bitmap, aligned stride: verified=true emitted=true
    max frame: verified=true emitted=true
    oversized frame: verified=false emitted=false
    matching descriptor: verified=true emitted=true
    missing descriptor: verified=false emitted=false
    unknown descriptor: verified=false emitted=false
    unexpected inline descriptor: verified=false emitted=false
    wrong descriptor kind: verified=false emitted=false
    wrong descriptor size: verified=false emitted=false
    wrong descriptor bitmap: verified=false emitted=false
    |}]
;;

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
    Program.of_arrays
      ~statics:[||]
      ~globals:[||]
      ~exn_names:[||]
      ~externs:[||]
      ~functions:[| fn0; fn1 |]
      ~init_fns:[]
      ~entry_fn:(Some (Fn_id.of_int 1))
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
      %v = call i8 @test_narrow_i8(i8 signext %v)
      %v = call i8 @test_narrow_u8(i8 zeroext %v)
      %v = call i16 @test_narrow_i16(i16 signext %v)
      %v = call i16 @test_narrow_u16(i16 zeroext %v)
      %v = call i8 @test_narrow_bool(i8 zeroext %v)
      %v = call i8 @test_narrow_char(i8 signext %v)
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
    ; "stag_g_0"
    ; "stag_exn_names"
    ; "stag_static_blocks"
    ; "stag_string_len"
    ; "stag_empty_block"
    ; "stag_empty_bytes"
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
    stag_g_0: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_g_0))
    stag_exn_names: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_exn_names))
    stag_static_blocks: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_static_blocks))
    stag_string_len: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_string_len))
    stag_empty_block: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_empty_block))
    stag_empty_bytes: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_empty_bytes))
    llvm.memmove.p0.p0.i64: ("Stag_llvm.Emit: external symbol collides with a reserved compiler/runtime symbol"
     (symbol llvm.memmove.p0.p0.i64))
    (res ((exit_code 0) (stdout "1\n") (stderr "")))
    |}]
;;

let lower_freestanding source =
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
      let open Or_error.Let_syntax in
      let%bind prog =
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~freestanding:true
          ~toplevels:(Driver.eval_order driver)
          ()
      in
      let%map () = Core_ir.Verify.check_freestanding prog in
      prog)
;;

let%expect_test "freestanding module with [@@export], Unsafe.Raw_ptr, and \
                 C.ptr links directly with C without libstag_rt.a"
  =
  let stag_source =
    {|
external c_malloc : C.size_t -> C.ptr = "malloc"
external c_free : C.ptr -> unit = "free"

type header_cfg = { magic : int; enabled : bool }

let g_cfg = { magic = 305419896; enabled = true }
let g_buf = Unsafe.Raw_ptr.static_buf 64
let mut g_counter = 10
let mut g_cached_ptr = Unsafe.Raw_ptr.null

let align_up n align =
  let mask = Int.sub align 1 in
  Int.band (Int.add n mask) (Int.bnot mask)

let stag_bump_counter (delta : int) : int =
  g_counter <- Int.add g_counter delta;
  g_counter
[@@export "stag_custom_bump"]

let narrow_mix (a : C.int32) (b : C.uint8) (c : C.int16) : C.int16 =
  Int.add (Int.add a b) c
[@@export "narrow_mix"]

let narrow_to_i64 (b : C.uint8) (c : C.int16) : int = Int.add b c
[@@export "narrow_to_i64"]

let check_bool_and_size (flag : bool) (sz : C.size_t) : C.size_t =
  match flag with
  | true -> align_up sz 16
  | false -> Unsafe.Int.udiv sz 2
[@@export "check_bool_and_size"]

let get_magic (_ : unit) : C.int32 =
  match g_cfg.enabled with
  | true -> g_cfg.magic
  | false -> 0
[@@export "get_magic"]

let alloc_and_fill (n : C.size_t) (seed : C.uint8) : C.ptr =
  let p = c_malloc n in
  match Unsafe.Raw_ptr.is_null p with
  | true -> Unsafe.Raw_ptr.null
  | false ->
    Unsafe.Raw_ptr.memzero p n;
    Unsafe.Raw_ptr.store_u8 p 0 seed;
    Unsafe.Raw_ptr.store_u16 p 2 4660;
    Unsafe.Raw_ptr.store_u32 p 4 305419896;
    Unsafe.Raw_ptr.store_i64 p 8 (Int.neg 9876543210);
    Unsafe.Raw_ptr.store_ptr p 16 g_buf;
    g_cached_ptr <- p;
    p
[@@export "alloc_and_fill"]

let verify_and_copy (p : C.ptr) : int =
  let u8 = Unsafe.Raw_ptr.load_u8 p 0 in
  let u16 = Unsafe.Raw_ptr.load_u16 p 2 in
  let u32 = Unsafe.Raw_ptr.load_u32 p 4 in
  let i64 = Unsafe.Raw_ptr.load_i64 p 8 in
  let back = Unsafe.Raw_ptr.load_ptr p 16 in
  let same_buf = Unsafe.Raw_ptr.equal back g_buf in
  let p_plus = Unsafe.Raw_ptr.add p 24 in
  let p_back = Unsafe.Raw_ptr.add p_plus (Int.neg 8) in
  let dist = Unsafe.Raw_ptr.sub p_plus p in
  let ord =
    match Unsafe.Raw_ptr.lt p p_plus with
    | true -> Unsafe.Raw_ptr.le p_back p_plus
    | false -> false
  in
  (* Overlapping memcpy inside g_buf *)
  Unsafe.Raw_ptr.store_u8 g_buf 0 11;
  Unsafe.Raw_ptr.store_u8 g_buf 1 22;
  Unsafe.Raw_ptr.store_u8 g_buf 2 33;
  Unsafe.Raw_ptr.store_u8 g_buf 3 44;
  Unsafe.Raw_ptr.memcpy (Unsafe.Raw_ptr.add g_buf 2) g_buf 4;
  let ov0 = Unsafe.Raw_ptr.load_u8 g_buf 2 in
  let ov3 = Unsafe.Raw_ptr.load_u8 g_buf 5 in
  let same_cached = Unsafe.Raw_ptr.equal g_cached_ptr p in
  let roundtrip =
    Int.equal (Unsafe.Raw_ptr.to_int (Unsafe.Raw_ptr.of_int 4096)) 4096
  in
  let all_ok =
    match same_buf with
    | false -> false
    | true ->
      (match ord with
       | false -> false
       | true ->
         (match same_cached with
          | false -> false
          | true -> roundtrip))
  in
  match all_ok with
  | false -> Int.neg 1
  | true ->
    Int.add
      (Int.add (Int.add u8 u16) (Int.add u32 dist))
      (Int.add (Int.add i64 ov0) ov3)
[@@export "verify_and_copy"]

let free_buf (p : C.ptr) : unit =
  c_free p;
  g_cached_ptr <- Unsafe.Raw_ptr.null
[@@export "free_buf"]
|}
  in
  let prog = lower_freestanding stag_source |> Or_error.ok_exn in
  let ir =
    Llvm.Compile.emit_llvm_ir ~freestanding:true prog |> Or_error.ok_exn
  in
  let ir_lines = String.split_lines ir in
  let forbidden_decls =
    List.filter ir_lines ~f:(fun line ->
      (String.is_prefix line ~prefix:"declare "
       && String.is_substring line ~substring:"@stag_")
      || String.is_substring line ~substring:"@main("
      || String.is_substring line ~substring:"_apply_")
  in
  let narrow_mix_def =
    List.find_exn ir_lines ~f:(fun line ->
      String.is_prefix line ~prefix:"define "
      && String.is_substring line ~substring:"@narrow_mix(")
  in
  let narrow_mix_body =
    let rec take_until_close = function
      | [] -> []
      | line :: rest ->
        if String.equal line "}"
        then [ line ]
        else line :: take_until_close rest
    in
    List.drop_while ir_lines ~f:(fun line ->
      not
        (String.is_prefix line ~prefix:"define "
         && String.is_substring line ~substring:"@narrow_mix("))
    |> take_until_close
  in
  let narrow_mix_has_zext_i8 =
    List.exists narrow_mix_body ~f:(fun line ->
      String.is_substring line ~substring:"zext i8 ")
  in
  let narrow_mix_has_sext_i16 =
    List.exists narrow_mix_body ~f:(fun line ->
      String.is_substring line ~substring:"sext i16 ")
  in
  let c_harness =
    {|
#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>
#include <stdio.h>

extern int64_t stag_custom_bump(int64_t delta);
extern int16_t narrow_mix(int32_t a, uint8_t b, int16_t c);
extern int64_t narrow_to_i64(uint8_t b, int16_t c);
extern size_t check_bool_and_size(bool flag, size_t sz);
extern int32_t get_magic(void);
extern void *alloc_and_fill(size_t n, uint8_t seed);
extern int64_t verify_and_copy(void *p);
extern void free_buf(void *p);

__attribute__((noinline))
static int16_t call_narrow_mix_dirty(uint32_t a, uint32_t b_dirty, uint32_t c_dirty) {
  int16_t (*volatile raw_fn)(uint32_t, uint32_t, uint32_t) =
      (int16_t (*)(uint32_t, uint32_t, uint32_t))(void (*)(void))&narrow_mix;
  return raw_fn(a, b_dirty, c_dirty);
}

__attribute__((noinline))
static int64_t call_narrow_to_i64_dirty(uint32_t b_dirty, uint32_t c_dirty) {
  int64_t (*volatile raw_fn)(uint32_t, uint32_t) =
      (int64_t (*)(uint32_t, uint32_t))(void (*)(void))&narrow_to_i64;
  return raw_fn(b_dirty, c_dirty);
}

int main(void) {
  int64_t b1 = stag_custom_bump(5);
  int64_t b2 = stag_custom_bump(7);
  int16_t nm = narrow_mix(-1000, 250, -50);
  int16_t nm_dirty = call_narrow_mix_dirty((uint32_t)-1000, 0x123456C8u, 0x5678FFF6u);
  int64_t n64_dirty = call_narrow_to_i64_dirty(0x123456C8u, 0x5678FFF6u);
  size_t s1 = check_bool_and_size(true, 19);
  size_t s2 = check_bool_and_size(false, 19);
  int32_t mg = get_magic();
  void *p = alloc_and_fill(64, 200);
  int64_t vc = verify_and_copy(p);
  free_buf(p);
  printf("bump=%lld,%lld narrow=%d dirty=%d,%lld sizes=%zu,%zu magic=%d vc=%lld\n",
         (long long)b1, (long long)b2, (int)nm, (int)nm_dirty, (long long)n64_dirty,
         s1, s2, (int)mg, (long long)vc);
  return 0;
}
|}
  in
  let run_res =
    with_temp_dir ~f:(fun dir ->
      let obj_path = Filename.concat dir "mod.o" in
      let c_path = Filename.concat dir "harness.c" in
      let exe_path = Filename.concat dir "test_bin" in
      Or_error.ok_exn
        (Llvm.Compile.compile_to_object
           ~opt_level:O2
           ~freestanding:true
           prog
           ~output:obj_path);
      Out_channel.write_all c_path ~data:c_harness;
      let link =
        run_process
          ~dir
          ~prog:"clang"
          ~args:[ "-O2"; c_path; obj_path; "-o"; exe_path ]
      in
      if link.exit_code <> 0
      then raise_s [%message "clang link failed" (link : Run_result.t)];
      run_process ~dir ~prog:exe_path ~args:[])
  in
  print_s
    [%message
      (forbidden_decls : string list)
        (narrow_mix_def : string)
        (narrow_mix_has_zext_i8 : bool)
        (narrow_mix_has_sext_i16 : bool)
        (run_res : Run_result.t)];
  [%expect
    {|
    ((forbidden_decls ())
     (narrow_mix_def
      "define signext i16 @narrow_mix(i32 %a0_0, i8 %a1_1, i16 %a2_2) {")
     (narrow_mix_has_zext_i8 true) (narrow_mix_has_sext_i16 true)
     (run_res
      ((exit_code 0)
       (stdout
        "bump=15,22 narrow=-800 dirty=-810,190 sizes=32,9 magic=305419896 vc=-9571118375\n")
       (stderr ""))))
    |}]
;;

let%expect_test "negative: [@@export] validation errors" =
  let check_typecheck_err label source =
    let program =
      match Parser.program ~file:"test.stag" source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok _ -> printf "%s: UNEXPECTED OK\n" label
    | Error failed ->
      let msgs =
        List.map failed.errors ~f:Stag_typecheck.Typecheck_error.message
      in
      printf "%s: %s\n" label (String.concat ~sep:"; " msgs)
  in
  check_typecheck_err "poly" {|let id x = x [@@export "bad_poly"]|};
  check_typecheck_err
    "non_c_abi"
    {|let f (xs : list[int]) : int = 0 [@@export "bad_list"]|};
  check_typecheck_err "let_mut" {|let mut x = 0 [@@export "bad_mut"]|};
  check_typecheck_err "value" {|let x = 42 [@@export "bad_val"]|};
  check_typecheck_err
    "external"
    {|external c_abs : C.int -> C.int = "abs" [@@export "bad_ext"]|};
  check_typecheck_err "type" {|type t = int [@@export "bad_type"]|};
  check_typecheck_err
    "duplicate"
    {|
let f (x : int) : int = x [@@export "dup_sym"]
let g (x : int) : int = x [@@export "dup_sym"]
|};
  check_typecheck_err
    "stag_string"
    {|let f (s : string) : int = 0 [@@export "bad_str"]|};
  check_typecheck_err
    "extern_then_export"
    {|
external my_sym : int -> int = "my_sym"
let f (x : int) : int = my_sym x [@@export "my_sym"]
|};
  check_typecheck_err
    "export_then_extern"
    {|
let f (x : int) : int = x [@@export "my_sym"]
external my_sym : int -> int = "my_sym"
|};
  [%expect
    {|
    poly: Invalid [@@export "bad_poly"]: exported functions cannot be polymorphic
    non_c_abi: Invalid [@@export "bad_list"]: parameter type list[int] is not C-ABI compatible
    let_mut: Invalid [@@export "bad_mut"]: only toplevel function bindings (`let f x = ...`) can be exported
    value: Invalid [@@export "bad_val"]: only toplevel function bindings (`let f x = ...`) can be exported
    external: Invalid [@@export "bad_ext"]: only toplevel function bindings (`let f x = ...`) can be exported
    type: Invalid [@@export "bad_type"]: only toplevel function bindings (`let f x = ...`) can be exported
    duplicate: Duplicate [@@export "dup_sym"]: already exported at test.stag:2:36-45
    stag_string: Invalid [@@export "bad_str"]: exported functions cannot take Stag string parameters; use C.ptr
    extern_then_export: Symbol "my_sym" collides between [@@export] and [external] (other declaration at test.stag:2:31-39)
    export_then_extern: Symbol "my_sym" collides between [@@export] and [external] (other declaration at test.stag:2:36-44)
    |}]
;;

let%expect_test "freestanding code can't push shadow frames" =
  (* Freestanding code implements the shadow stack (the Stag runtime), so a
     function holding a GC pointer across a call can't be emitted as one, though
     the same program is fine linked with a runtime. *)
  let prog =
    lower_source_exn
      {|
let keep (n : int) : int =
  let s = Int.to_string n in
  let t = Int.to_string (Int.add n 1) in
  Int.add (String.length s) (String.length t)

let _ = print_int (keep 9)
|}
  in
  List.iter [ false; true ] ~f:(fun freestanding ->
    match Llvm.Compile.emit_llvm_ir ~freestanding prog with
    | Ok _ -> printf "freestanding=%b: OK\n" freestanding
    | Error err ->
      printf "freestanding=%b: %s\n" freestanding (Error.to_string_hum err));
  [%expect
    {|
    freestanding=false: OK
    freestanding=true: ("Stag_llvm.Emit: freestanding functions would push shadow frames"
     (fns ((0 keep) (2 keep))))
    |}]
;;

let%expect_test "export collisions with reserved runtime symbols in normal vs \
                 freestanding mode"
  =
  let check_mode ~freestanding sym =
    let source = sprintf {|let f (x : int) : int = x [@@export %S]|} sym in
    let prog =
      if freestanding
      then lower_freestanding source |> Or_error.ok_exn
      else lower_source_exn source
    in
    match Llvm.Compile.emit_llvm_ir ~freestanding prog with
    | Ok _ -> printf "%s (freestanding=%b): OK\n" sym freestanding
    | Error err ->
      printf
        "%s (freestanding=%b): %s\n"
        sym
        freestanding
        (Error.to_string_hum err)
  in
  check_mode ~freestanding:false "stag_rt_init";
  check_mode ~freestanding:true "stag_rt_init";
  check_mode ~freestanding:false "stag_string_len";
  check_mode ~freestanding:true "stag_string_len";
  check_mode ~freestanding:false "main";
  check_mode ~freestanding:true "main";
  check_mode ~freestanding:false "stag_fn_0";
  check_mode ~freestanding:true "stag_fn_0";
  [%expect
    {|
    stag_rt_init (freestanding=false): ("Stag_llvm.Emit: exported symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_rt_init))
    stag_rt_init (freestanding=true): OK
    stag_string_len (freestanding=false): ("Stag_llvm.Emit: exported symbol collides with a reserved compiler/runtime symbol"
     (symbol stag_string_len))
    stag_string_len (freestanding=true): OK
    main (freestanding=false): ("Stag_llvm.Emit: exported symbol collides with a reserved compiler/runtime symbol"
     (symbol main))
    main (freestanding=true): OK
    stag_fn_0 (freestanding=false): ("Stag_llvm.Emit: exported symbol uses a reserved compiler prefix"
     (symbol stag_fn_0))
    stag_fn_0 (freestanding=true): ("Stag_llvm.Emit: exported symbol uses a reserved compiler prefix"
     (symbol stag_fn_0))
    |}]
;;

let%expect_test "negative: conflicting external declarations for same C symbol" =
  let check label source =
    let prog = lower_source_exn source in
    match Llvm.Compile.emit_llvm_ir prog with
    | Ok _ -> printf "%s: OK\n" label
    | Error err -> printf "%s: %s\n" label (Error.to_string_hum err)
  in
  check
    "different_return_ty"
    {|
external foo_i : int -> int = "my_c_foo"
external foo_u : int -> unit = "my_c_foo"
let _ =
  print_int (foo_i 1);
  foo_u 2
|};
  check
    "different_param_attr"
    {|
external bar_s : C.int8 -> int = "my_c_bar"
external bar_u : C.uint8 -> int = "my_c_bar"
let _ =
  print_int (Int.add (bar_s 1) (bar_u 2))
|};
  check
    "compatible_duplicate"
    {|
external baz1 : int -> int = "my_c_baz"
external baz2 : C.int64 -> C.int64 = "my_c_baz"
let _ =
  print_int (Int.add (baz1 1) (baz2 2))
|};
  [%expect
    {|
    different_return_ty: ("Stag_llvm.Emit: conflicting external declarations for the same symbol"
     (symbol my_c_foo) (prev_sig ((params ((I64 ()))) (ret (I64 ()))))
     (new_sig ((params ((I64 ()))) (ret (Void ())))))
    different_param_attr: ("Stag_llvm.Emit: conflicting external declarations for the same symbol"
     (symbol my_c_bar) (prev_sig ((params ((I8 (Signext)))) (ret (I64 ()))))
     (new_sig ((params ((I8 (Zeroext)))) (ret (I64 ())))))
    compatible_duplicate: OK
    |}]
;;

let%expect_test "negative: freestanding rejections" =
  let check_fs_err label source =
    match lower_freestanding source with
    | Ok _ -> printf "%s: UNEXPECTED OK\n" label
    | Error err ->
      let first_line =
        Error.to_string_hum err |> String.split_lines |> List.hd_exn
      in
      printf "%s: %s\n" label first_line
  in
  check_fs_err
    "gc_alloc_closure"
    {|
let apply_fn g y = g y
let f (x : int) : int = apply_fn (fun y -> Int.add x y) 1 [@@export "f"]
|};
  check_fs_err
    "gc_box"
    {|
let f (x : int) : int = (Box.make x).* [@@export "f"]
|};
  check_fs_err
    "raise_exn"
    {|
let f (x : int) : int =
  match Int.equal x 0 with
  | true -> raise Division_by_zero
  | false -> x
[@@export "f"]
|};
  check_fs_err
    "non_const_global"
    {|
let compute x = Int.add x 1
let g = compute 41
let f (x : int) : int = Int.add x g [@@export "f"]
|};
  [%expect
    {|
    gc_alloc_closure: ("Freestanding verification failed: function uses shadow stack" (fn f)
    gc_box: ("Freestanding verification failed: function uses shadow stack" (fn f)
    raise_exn: ("Freestanding verification failed: exception names table not allowed"
    non_const_global: ("Freestanding compilation failed: reachable toplevel global requires runtime initialization"
    |}]
;;

let%expect_test "Caller_region partial-application closure allocates zero GC \
                 heap words in a loop"
  =
  let prog =
    lower_source_exn
      {|
external alloc_counters : C.ptr -> unit = "stag_alloc_counters"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

let counters_buf = Unsafe.Raw_ptr.static_buf 24

let heap_words (_ : unit) : int =
  alloc_counters counters_buf;
  Unsafe.Raw_ptr.load_i64 counters_buf 0

let stack_words (_ : unit) : int =
  alloc_counters counters_buf;
  Unsafe.Raw_ptr.load_i64 counters_buf 8

let add (x : int @ local) (y : int) : int = Int.add x y

let apply1
    (f : int @ local -> (int -> int) @ local)
    (x : int @ local)
  : (int -> int) @ local
  =
  exclave_ (f x)

let step (x : int) (y : int) : int =
  let f = apply1 add x in
  let r = f y in
  r

let loop (i : int) (acc : int) : int =
  match Int.le i 0 with
  | true -> acc
  | false -> loop (Int.sub i 1) (Int.add acc (step i 1))

let _ =
  let h0 = heap_words () in
  let s0 = stack_words () in
  let sum = loop 5000 0 in
  let h1 = heap_words () in
  let s1 = stack_words () in
  let inv_ok = Unsafe.Raw_ptr.is_null (gc_check_invariants ()) in
  print_int sum;
  print_string " heap_delta=";
  print_int (Int.sub h1 h0);
  print_string " stack_delta_gt0=";
  print_int (match Int.gt (Int.sub s1 s0) 0 with | true -> 1 | false -> 0);
  print_string " inv_ok=";
  print_int (match inv_ok with | true -> 1 | false -> 0);
  print_endline ""
|}
  in
  let res = compile_and_run_program ~opt_level:O2 prog in
  print_s [%message (res : Run_result.t)];
  [%expect
    {|
    (res
     ((exit_code 0) (stdout "12507500 heap_delta=0 stack_delta_gt0=1 inv_ok=1\n")
      (stderr "")))
    |}]
;;

let%expect_test "shadow frames: pushed inline, only pointer words zeroed; none \
                 where the GC can't run"
  =
  let open Core_ir in
  let module Bitmap = Stag_runtime.Bitmap in
  let make_fn ~id ~name ~collects =
    let b = Builder.create ~id:(Fn_id.of_int id) ~name ~ret:None in
    let off =
      Builder.alloc_frame_region
        b
        ~bytes:48
        ~ptr_bitmap:
          (Bitmap.union
             (Bitmap.of_word_range
                ~first_word:1
                ~last_word:2
                ~exclude:Bitmap.empty)
             (Bitmap.single 4))
    in
    let entry, _ = Builder.new_block b () in
    Builder.switch_to b entry;
    let v =
      if collects
      then (
        let header = Builder.const_i64 b 0x100L in
        Builder.emit_val b (Ptr Gc) (Gc_alloc { header }))
      else Builder.null_ptr b Gc
    in
    Builder.store_frame_ptr b (off + 8) v;
    (* A frame without roots still clears its pointers into exited regions. *)
    if not collects then Builder.emit_void b Clear_all_dead_region_ptrs;
    Builder.terminate b (Return None);
    Builder.finalize b ~entry
  in
  let collects = make_fn ~id:0 ~name:"collects" ~collects:true in
  let leaf = make_fn ~id:1 ~name:"leaf" ~collects:false in
  let program =
    Program.of_arrays
      ~statics:[||]
      ~globals:[||]
      ~exn_names:[||]
      ~externs:[||]
      ~functions:[| collects; leaf |]
      ~init_fns:[]
      ~entry_fn:(Some collects.id)
  in
  print_s [%sexp (collects.frame : Fn.Frame_desc.t option)];
  let ir =
    Llvm.Compile.emit_llvm_ir ~gc_debug:false program |> Or_error.ok_exn
  in
  let print_fn fn =
    print_endline (Map.find_exn (ir_definitions ir) (Llvm.Emit.fn_symbol fn))
  in
  print_fn collects;
  print_fn leaf;
  print_endline "With Gc_debug, the other words are filled with junk:";
  let ir =
    Llvm.Compile.emit_llvm_ir ~gc_debug:true program |> Or_error.ok_exn
  in
  print_endline (Map.find_exn (ir_definitions ir) (Llvm.Emit.fn_symbol leaf));
  [%expect
    {|
    (((bytes 48) (ptr_bitmap (1 2 4))))
    define internal tailcc void @stag_fn_0_collects() {
    prologue_0:
      %ss_0 = load ptr, ptr @stag_shadow_current
      %ss_top_p_1 = getelementptr i8, ptr %ss_0, i64 0
      %ss_top_2 = load ptr, ptr %ss_top_p_1
      %ss_limit_p_3 = getelementptr i8, ptr %ss_0, i64 8
      %ss_limit_4 = load ptr, ptr %ss_limit_p_3
      %top_i_5 = ptrtoint ptr %ss_top_2 to i64
      %limit_i_6 = ptrtoint ptr %ss_limit_4 to i64
      %ss_avail_7 = sub i64 %limit_i_6, %top_i_5
      %ss_fits_8 = icmp uge i64 %ss_avail_7, 64
      br i1 %ss_fits_8, label %push_fast_1, label %push_slow_2
    push_fast_1:
      %ss_new_top_9 = getelementptr i8, ptr %ss_top_2, i64 64
      store ptr %ss_new_top_9, ptr %ss_top_p_1
      br label %pushed_3
    push_slow_2:
      %chunk_frame_10 = call ptr @stag_shadow_enter_chunk(i64 64)
      br label %pushed_3
    pushed_3:
      %frame_11 = phi ptr [ %ss_top_2, %push_fast_1 ], [ %chunk_frame_10, %push_slow_2 ]
      %ss_frame_p_12 = getelementptr i8, ptr %ss_0, i64 16
      %prev_13 = load ptr, ptr %ss_frame_p_12
      %prev_p_14 = getelementptr i8, ptr %frame_11, i64 0
      store ptr %prev_13, ptr %prev_p_14
      %desc_p_15 = getelementptr i8, ptr %frame_11, i64 8
      store i64 362000, ptr %desc_p_15
      store ptr %frame_11, ptr %ss_frame_p_12
      %frame_base_16 = getelementptr i8, ptr %frame_11, i64 16
      %words_17 = getelementptr i8, ptr %frame_base_16, i64 8
      call void @llvm.memset.p0.i64(ptr %words_17, i8 0, i64 16, i1 false)
      %words_18 = getelementptr i8, ptr %frame_base_16, i64 32
      call void @llvm.memset.p0.i64(ptr %words_18, i8 0, i64 8, i1 false)
      br label %bb0_4
    bb0_4:
      %gca_19 = call ptr @stag_gc_alloc(i64 256)
      %v1_20 = addrspacecast ptr %gca_19 to ptr addrspace(1)
      %sp_21 = getelementptr i8, ptr %frame_base_16, i64 8
      store ptr addrspace(1) %v1_20, ptr %sp_21
      %ss_22 = load ptr, ptr @stag_shadow_current
      %prev_p_23 = getelementptr i8, ptr %frame_11, i64 0
      %prev_24 = load ptr, ptr %prev_p_23
      %ss_frame_p_25 = getelementptr i8, ptr %ss_22, i64 16
      store ptr %prev_24, ptr %ss_frame_p_25
      %ss_chunk_start_p_26 = getelementptr i8, ptr %ss_22, i64 24
      %ss_chunk_start_27 = load ptr, ptr %ss_chunk_start_p_26
      %first_in_chunk_28 = icmp eq ptr %frame_11, %ss_chunk_start_27
      br i1 %first_in_chunk_28, label %pop_slow_6, label %pop_fast_5
    pop_fast_5:
      %ss_top_p_29 = getelementptr i8, ptr %ss_22, i64 0
      store ptr %frame_11, ptr %ss_top_p_29
      br label %popped_7
    pop_slow_6:
      call void @stag_shadow_leave_chunk()
      br label %popped_7
    popped_7:
      ret void
    }
    define internal tailcc void @stag_fn_1_leaf() {
    prologue_0:
      %frame_base_0 = alloca [48 x i8], align 8
      %words_1 = getelementptr i8, ptr %frame_base_0, i64 8
      call void @llvm.memset.p0.i64(ptr %words_1, i8 0, i64 16, i1 false)
      %words_2 = getelementptr i8, ptr %frame_base_0, i64 32
      call void @llvm.memset.p0.i64(ptr %words_2, i8 0, i64 8, i1 false)
      br label %bb0_1
    bb0_1:
      %sp_3 = getelementptr i8, ptr %frame_base_0, i64 8
      store ptr addrspace(1) null, ptr %sp_3
      call void @stag_clear_dead_region_ptrs_frame(ptr %frame_base_0, i64 362000)
      ret void
    }
    With Gc_debug, the other words are filled with junk:
    define internal tailcc void @stag_fn_1_leaf() {
    prologue_0:
      %frame_base_0 = alloca [48 x i8], align 8
      %words_1 = getelementptr i8, ptr %frame_base_0, i64 0
      call void @llvm.memset.p0.i64(ptr %words_1, i8 -91, i64 8, i1 false)
      %words_2 = getelementptr i8, ptr %frame_base_0, i64 8
      call void @llvm.memset.p0.i64(ptr %words_2, i8 0, i64 16, i1 false)
      %words_3 = getelementptr i8, ptr %frame_base_0, i64 24
      call void @llvm.memset.p0.i64(ptr %words_3, i8 -91, i64 8, i1 false)
      %words_4 = getelementptr i8, ptr %frame_base_0, i64 32
      call void @llvm.memset.p0.i64(ptr %words_4, i8 0, i64 8, i1 false)
      %words_5 = getelementptr i8, ptr %frame_base_0, i64 40
      call void @llvm.memset.p0.i64(ptr %words_5, i8 -91, i64 8, i1 false)
      br label %bb0_1
    bb0_1:
      %sp_6 = getelementptr i8, ptr %frame_base_0, i64 8
      store ptr addrspace(1) null, ptr %sp_6
      call void @stag_clear_dead_region_ptrs_frame(ptr %frame_base_0, i64 362000)
      ret void
    }
    |}]
;;
