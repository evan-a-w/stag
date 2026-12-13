open! Import
open Test_helpers

let with_persisted source ~f =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let rt_driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  Or_error.ok_exn (Driver.eval rt_driver);
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      let checked = Driver.checked rt_driver in
      let lower = Runtime_eval.lower rt in
      let all_toplevels = Driver.eval_order rt_driver in
      let is_persisted (ident : Typed.Toplevel_ident.t) =
        match Typed.Toplevel_ident.name ident with
        | { module_ = { root = Program; segments = [] }; name } ->
          String.is_prefix name ~prefix:"p_"
        | _ -> false
      in
      let p_idents, _non_p_idents =
        List.partition_tf all_toplevels ~f:is_persisted
      in
      let stamps = Stamp_counter.create ~first:1_000_000 () in
      let persist_map =
        List.fold
          p_idents
          ~init:Typed.Toplevel_ident.Map.empty
          ~f:(fun acc ident ->
            let toplevel = Typed.Toplevel_ident.to_ident ident in
            let fresh =
              Typed.Ident.refresh
                stamps
                toplevel
                ~info:(ok_exn (Typed.Ident.info toplevel))
            in
            Map.set acc ~key:ident ~data:fresh)
      in
      let rooted_vals =
        List.map p_idents ~f:(fun ident ->
          let fresh = Map.find_exn persist_map ident in
          let v =
            Or_error.ok_exn
              (Runtime_eval.find
                 rt
                 ~ident:(Typed.Toplevel_ident.to_ident ident))
          in
          let snap = Runtime_eval.Value.snapshot v in
          Runtime_eval.Lower.add_persistent
            lower
            ~ident:fresh
            ~entry:
              (Value
                 { snap
                 ; capture_ty = snap.ty
                 ; capture_modes = Stag_eval.Captures.Modes.compile_time
                 });
          v)
      in
      let rec rewrite_expr (e : Typed.Expr.t) : Typed.Expr.t =
        let e =
          match e.desc with
          | Var (Bound (Toplevel ident), views)
          | Var (Persistent (Toplevel ident), views)
          | Var (By_symbol ident, views) ->
            (match Map.find persist_map ident with
             | Some fresh ->
               { e with desc = Var (Persistent (Local fresh), views) }
             | None -> e)
          | _ -> e
        in
        Typed.Expr.map_children e ~f:(fun _ child -> rewrite_expr child)
      in
      let extra_exprs =
        List.mapi checked.program.expect_tests ~f:(fun i t ->
          sprintf "expect_%d" i, rewrite_expr t.body)
      in
      let result =
        f ~rt ~lower ~raw_expect_tests:checked.program.expect_tests ~extra_exprs
      in
      ignore (Sys.opaque_identity rooted_vals : Runtime_eval.Value.t list);
      result)
;;

let object_has_persistent_node (obj : Core_ir.Lower.Jit.Object.t) =
  Set.exists obj.fns ~f:(fun fid ->
    match Map.find obj.program.functions fid with
    | Some fn -> String.is_prefix fn.name ~prefix:"ensure_persistent_node_"
    | None -> false)
  || Set.exists obj.globals ~f:(fun gid ->
    match Map.find obj.program.globals gid with
    | Some g -> String.is_prefix g.name ~prefix:"persistent_node_"
    | None -> false)
;;

let c_string_opt = function
  | None -> "NULL"
  | Some s -> sprintf "\"%s\"" (String.escaped s)
;;

(* Lowers [expect_0] as the host program via [Jit.create] and each subsequent
   expect test via [Jit.add], compiles every permanent [program_object] and
   unloadable [run_object] to native shared libraries, and executes the host
   program against both the C runtime and the Stag runtime. *)
let run_persisted_jit_steps ?(free_after_step = []) source =
  let free_set = Int.Set.of_list free_after_step in
  with_persisted source ~f:(fun ~rt ~lower ~raw_expect_tests:_ ~extra_exprs ->
    let host_exprs, step_exprs =
      match extra_exprs with
      | host :: steps -> [ host ], steps
      | [] -> failwith "expected at least a host expect test"
    in
    let jit =
      Core_ir.Lower.Jit.create
        lower
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels:[]
        ~extra_exprs:host_exprs
        { program = ""; lib = "" }
      |> Or_error.ok_exn
    in
    with_temp_dir ~f:(fun dir ->
      let step_entries =
        List.mapi step_exprs ~f:(fun i (_name, expr) ->
          let run, () =
            Core_ir.Lower.Jit.add
              jit
              expr
              ~num_refs:0
              ~load:(fun _ -> Ok ())
              ~static_bufs:(Core_ir.Lower.Jit.Static_bufs.create ())
            |> Or_error.ok_exn
          in
          let m = Core_ir.Lower.Jit.Run.module_ run in
          if object_has_persistent_node m.run_object
          then
            raise_s
              [%message
                "Persistent node leaked into run_object" (i : int) (m.id : int)];
          let has_new_nodes =
            Option.value_map
              m.program_object
              ~default:false
              ~f:object_has_persistent_node
          in
          let prog_so, prog_init =
            match m.program_object with
            | None -> None, None
            | Some _ ->
              let path = Filename.concat dir (sprintf "prog_%d.so" i) in
              Or_error.ok_exn
                (Llvm.Compile.compile_jit_object
                   m
                   ~object_:`Program
                   ~output:path);
              Some path, Some (Llvm.Linking.program_init_symbol m)
          in
          let run_so = Filename.concat dir (sprintf "run_%d.so" i) in
          Or_error.ok_exn
            (Llvm.Compile.compile_jit_object m ~object_:`Run ~output:run_so);
          let run_entry = Llvm.Linking.entry_symbol m in
          let run_fini = Llvm.Linking.run_fini_symbol m in
          if Set.mem free_set i then Core_ir.Lower.Jit.free jit run;
          has_new_nodes, (prog_so, prog_init, run_so, run_entry, run_fini))
      in
      let step_has_new_nodes, step_specs = List.unzip step_entries in
      let num_steps = List.length step_specs in
      let entries_c =
        List.map step_specs ~f:(fun (prog_so, prog_init, run_so, entry, fini) ->
          sprintf
            "  { %s, %s, %s, %s, %s },"
            (c_string_opt prog_so)
            (c_string_opt prog_init)
            (c_string_opt (Some run_so))
            (c_string_opt (Some entry))
            (c_string_opt (Some fini)))
        |> String.concat ~sep:"\n"
      in
      let shim_c = Filename.concat dir "jit_driver.c" in
      let shim_o = Filename.concat dir "jit_driver.o" in
      Out_channel.write_all
        shim_c
        ~data:
          (sprintf
             {|
#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
  const char *prog_so;
  const char *prog_init;
  const char *run_so;
  const char *run_entry;
  const char *run_fini;
} jit_step_t;

static const jit_step_t steps[] = {
%s
  { NULL, NULL, NULL, NULL, NULL }
};

static const int num_steps = %d;
static int prog_loaded[%d];

void test_jit_step(int64_t idx) {
  if (idx < 0 || idx >= num_steps) {
    fprintf(stderr, "test_jit_step: invalid index %%lld\n", (long long)idx);
    exit(1);
  }
  const jit_step_t *s = &steps[idx];
  if (s->prog_so != NULL && !prog_loaded[idx]) {
    void *ph = dlopen(s->prog_so, RTLD_NOW | RTLD_GLOBAL);
    if (!ph) {
      fprintf(stderr, "dlopen prog_so failed: %%s\n", dlerror());
      exit(1);
    }
    void (*init_fn)(void);
    *(void **)(&init_fn) = dlsym(ph, s->prog_init);
    if (!init_fn) {
      fprintf(stderr, "dlsym prog_init failed: %%s\n", dlerror());
      exit(1);
    }
    init_fn();
    prog_loaded[idx] = 1;
  }
  void *rh = dlopen(s->run_so, RTLD_NOW | RTLD_LOCAL);
  if (!rh) {
    fprintf(stderr, "dlopen run_so failed: %%s\n", dlerror());
    exit(1);
  }
  void (*entry_fn)(void *, void *);
  *(void **)(&entry_fn) = dlsym(rh, s->run_entry);
  if (!entry_fn) {
    fprintf(stderr, "dlsym run_entry failed: %%s\n", dlerror());
    exit(1);
  }
  entry_fn(NULL, NULL);
  void (*fini_fn)(void);
  *(void **)(&fini_fn) = dlsym(rh, s->run_fini);
  if (!fini_fn) {
    fprintf(stderr, "dlsym run_fini failed: %%s\n", dlerror());
    exit(1);
  }
  fini_fn();
  dlclose(rh);
}
|}
             entries_c
             num_steps
             (Int.max 1 num_steps));
      let cc_res =
        run_process
          ~dir
          ~prog:"clang"
          ~args:[ "-O2"; "-c"; shim_c; "-o"; shim_o ]
      in
      if cc_res.exit_code <> 0
      then
        raise_s
          [%message "Failed to compile jit_driver.c" (cc_res : Run_result.t)];
      let host_prog = Core_ir.Lower.Jit.program jit in
      let c_res =
        compile_and_run_program
          ~runtime_codegen:true
          ~extra_objects:[ shim_o ]
          host_prog
      in
      let stag_res =
        compile_and_run_program
          ~runtime_codegen:true
          ~rt_archive:Stag_runtime_archive.content
          ~extra_objects:[ shim_o ]
          host_prog
      in
      if c_res.exit_code <> 0 || not (String.is_empty c_res.stderr)
      then raise_s [%message "C runtime failed" (c_res : Run_result.t)];
      if not (Run_result.equal c_res stag_res)
      then
        raise_s
          [%message
            "C runtime vs Stag runtime mismatch"
              (c_res : Run_result.t)
              (stag_res : Run_result.t)];
      print_s [%message (step_has_new_nodes : bool list)];
      print_string c_res.stdout))
;;

let%expect_test "extension nodes: record interior aliases share one persisted \
                 block across JIT adds"
  =
  run_persisted_jit_steps
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type r = { a : string; b : string; n : int }
let p_q = Ptr.make { a = "alpha"; b = "beta"; n = 10 }
let p_a = &p_q.*.a
let p_b = &p_q.*.b
let p_n = &p_q.*.n

let%expect_test "host" =
  print_string p_a.*; print_string ":";
  p_a.* <- String.append "ALPHA" "!";
  p_n.* <- 42;
  jit_step 0;
  gc_collect ();
  jit_step 1;
  print_string p_a.*; print_string ":";
  print_int p_n.*; print_string ":";
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  print_string p_b.*; print_string ":";
  p_b.* <- String.append "BETA" "!"

let%expect_test "step_1" =
  print_string p_q.*.a; print_string ":";
  print_string p_q.*.b; print_string ":";
  print_int p_q.*.n; print_string ":";
  p_q.*.a <- String.append "FINAL" "!"
|};
  [%expect
    {|
    (step_has_new_nodes (true false))
    alpha:beta:ALPHA!:BETA!:42:FINAL!:42:gc_ok
    |}]
;;

let%expect_test "extension nodes: direct self-cycle through newly discovered \
                 pointer word"
  =
  run_persisted_jit_steps
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type node = { label : string; next : option[ptr[node]] }
let p_n = Ptr.make { label = "self"; next = None }
let _ = p_n.* <- { label = "self"; next = Some p_n }
let p_label = &p_n.*.label
let p_next = &p_n.*.next

let%expect_test "host" =
  print_string p_label.*; print_string ":";
  p_label.* <- String.append "SELF" "1";
  jit_step 0;
  gc_collect ();
  print_string p_label.*; print_string ":";
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  match p_next.* with
  | Some n1 ->
    print_string n1.*.label; print_string ":";
    (match n1.*.next with
     | Some n2 ->
       print_string n2.*.label; print_string ":";
       n2.*.label <- String.append "SELF" "2"
     | None -> print_string "none2:")
  | None -> print_string "none1:"
|};
  [%expect
    {|
    (step_has_new_nodes (true))
    self:SELF1:SELF1:SELF2:gc_ok
    |}]
;;

let%expect_test "extension nodes: mutual cycle extending two already-persisted \
                 blocks in one JIT add"
  =
  run_persisted_jit_steps
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type node = { label : string; next : option[ptr[node]] }
let p_n1 = Ptr.make { label = "n1"; next = None }
let p_n2 = Ptr.make { label = "n2"; next = Some p_n1 }
let _ = p_n1.* <- { label = "n1"; next = Some p_n2 }
let p_l1 = &p_n1.*.label
let p_l2 = &p_n2.*.label
let p_next1 = &p_n1.*.next

let%expect_test "host" =
  print_string p_l1.*; print_string ":";
  print_string p_l2.*; print_string ":";
  p_l1.* <- String.append "N1" "!";
  p_l2.* <- String.append "N2" "!";
  jit_step 0;
  gc_collect ();
  print_string p_l1.*; print_string ":";
  print_string p_l2.*; print_string ":";
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  match p_next1.* with
  | Some n2 ->
    print_string n2.*.label; print_string ":";
    (match n2.*.next with
     | Some n1 ->
       print_string n1.*.label; print_string ":";
       n2.*.label <- String.append "N2" "_EXT";
       n1.*.label <- String.append "N1" "_EXT"
     | None -> print_string "none1:")
  | None -> print_string "none2:"
|};
  [%expect
    {|
    (step_has_new_nodes (true))
    n1:n2:N2!:N1!:N1_EXT:N2_EXT:gc_ok
    |}]
;;

let%expect_test "extension nodes: multiple successive generations surviving \
                 Jit.free and reuse"
  =
  run_persisted_jit_steps
    ~free_after_step:[ 0; 1 ]
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type quad = { f0 : string; f1 : string; f2 : string; f3 : string }
let p_q = Ptr.make { f0 = "zero"; f1 = "one"; f2 = "two"; f3 = "three" }
let p_0 = &p_q.*.f0
let p_1 = &p_q.*.f1
let p_2 = &p_q.*.f2
let p_3 = &p_q.*.f3

let%expect_test "host" =
  print_string p_0.*; print_string ":";
  p_0.* <- String.append "ZE" "RO";
  jit_step 0;
  gc_collect ();
  jit_step 1;
  gc_collect ();
  jit_step 2;
  gc_collect ();
  jit_step 3;
  print_string p_0.*; print_string ":";
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  print_string p_1.*; print_string ":";
  p_1.* <- String.append "O" "NE"

let%expect_test "step_1" =
  print_string p_2.*; print_string ":";
  p_2.* <- String.append "T" "WO"

let%expect_test "step_2" =
  print_string p_3.*; print_string ":";
  p_3.* <- String.append "TH" "REE"

let%expect_test "step_3" =
  print_string p_q.*.f0; print_string ":";
  print_string p_q.*.f1; print_string ":";
  print_string p_q.*.f2; print_string ":";
  print_string p_q.*.f3; print_string ":";
  p_q.*.f0 <- String.append "DO" "NE"
|};
  [%expect
    {|
    (step_has_new_nodes (true true true false))
    zero:one:two:three:ZERO:ONE:TWO:THREE:DONE:gc_ok
    |}]
;;

let%expect_test "extension nodes: nested interior aliases, tuples, array \
                 buffer, and None leaf"
  =
  run_persisted_jit_steps
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type inner = { s1 : string; s2 : string }
type outer =
  { left : inner
  ; right : inner
  ; pair : int * string
  ; items : array[string]
  ; opt_none : option[string]
  ; opt_some : option[string]
  }

let p_o =
  Ptr.make
    { left = { s1 = "l1"; s2 = "l2" }
    ; right = { s1 = "r1"; s2 = "r2" }
    ; pair = (7, "ps")
    ; items = [| "a0" |]
    ; opt_none = None
    ; opt_some = Some "os"
    }

let p_l1 = &p_o.*.left.s1
let p_opt_none = &p_o.*.opt_none
let p_r2 = &p_o.*.right.s2
let p_pair = &p_o.*.pair
let p_items = &p_o.*.items
let p_opt_some = &p_o.*.opt_some

let%expect_test "host" =
  print_string p_l1.*; print_string ":";
  p_l1.* <- String.append "L1" "!";
  jit_step 0;
  jit_step 1;
  gc_collect ();
  jit_step 2;
  gc_collect ();
  jit_step 3;
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  match p_opt_none.* with
  | None -> print_string "none:"
  | Some s -> print_string s; print_string ":"

let%expect_test "step_1" =
  print_string p_r2.*; print_string ":";
  (match p_pair.* with
   | (n, s) -> print_int n; print_string ":"; print_string s; print_string ":");
  p_r2.* <- String.append "R2" "!"

let%expect_test "step_2" =
  let arr = p_items.* in
  print_string arr.[0]; print_string ":";
  (match p_opt_some.* with
   | Some s -> print_string s; print_string ":"
   | None -> print_string "none:");
  Array.push arr (String.append "a" "1")

let%expect_test "step_3" =
  print_string p_o.*.left.s1; print_string ":";
  print_string p_o.*.left.s2; print_string ":";
  print_string p_o.*.right.s1; print_string ":";
  print_string p_o.*.right.s2; print_string ":";
  let arr = p_o.*.items in
  print_int (Array.length arr); print_string ":";
  print_string arr.[1]; print_string ":"
|};
  [%expect
    {|
    (step_has_new_nodes (false true true true))
    l1:none:r2:7:ps:a0:os:L1!:l2:r1:R2!:2:a1:gc_ok
    |}]
;;

let%expect_test "extension nodes: Desc_fixed (>50 words) block and local \
                 generative Exn_tag closure"
  =
  let n = 56 in
  let fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0 then sprintf "f%02d : int" i else sprintf "f%02d : string" i)
    |> String.concat ~sep:"; "
  in
  let init_fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0
      then sprintf "f%02d = %d" i i
      else sprintf "f%02d = \"v%02d\"" i i)
    |> String.concat ~sep:"; "
  in
  let source =
    sprintf
      {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type big = { %s }
type with_fn = { head : string; run : int -> string }

let make_exn_fn (prefix : string) : int -> string =
  let module Local = struct
    exception Local_boom of string
  end in
  fun (n : int) ->
    match raise (Local.Local_boom (String.append prefix (Int.to_string n))) with
    | () -> ""
    | exception Local.Local_boom s -> s

let p_big = Ptr.make { %s }
let p_f01 = &p_big.*.f01
let p_f55 = &p_big.*.f55

let p_fn_rec = Ptr.make { head = "hd"; run = make_exn_fn "exn_" }
let p_head = &p_fn_rec.*.head
let p_run = &p_fn_rec.*.run

let%%expect_test "host" =
  print_string p_f01.*; print_string ":";
  p_f01.* <- String.append "V01" "!";
  print_string p_head.*; print_string ":";
  p_head.* <- String.append "HD" "!";
  jit_step 0;
  gc_collect ();
  jit_step 1;
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%%expect_test "step_0" =
  print_string p_f55.*; print_string ":";
  p_f55.* <- String.append "V55" "!";
  print_string (p_run.* 9); print_string ":"

let%%expect_test "step_1" =
  print_string p_big.*.f01; print_string ":";
  print_string p_big.*.f55; print_string ":";
  print_int p_big.*.f54; print_string ":";
  print_string p_fn_rec.*.head; print_string ":";
  print_string (p_fn_rec.*.run 10); print_string ":"
|}
      fields
      init_fields
  in
  run_persisted_jit_steps source;
  [%expect
    {|
    (step_has_new_nodes (true true))
    v01:hd:v55:exn_9:V01!:V55!:54:HD!:exn_10:gc_ok
    |}]
;;

let%expect_test "extension nodes: JIT extension executing before host base \
                 node still aliases"
  =
  run_persisted_jit_steps
    {|
external jit_step : int -> unit = "test_jit_step"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

type r = { a : string; b : string }
let p_q = Ptr.make { a = "alpha"; b = "beta" }
let p_a = &p_q.*.a
let p_b = &p_q.*.b

let%expect_test "host" =
  jit_step 0;
  gc_collect ();
  print_string p_a.*; print_string ":";
  p_a.* <- String.append "ALPHA" "!";
  jit_step 1;
  (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
   | true -> print_endline "gc_ok"
   | false -> print_endline "gc_bad")

let%expect_test "step_0" =
  print_string p_b.*; print_string ":";
  p_b.* <- String.append "BETA" "!"

let%expect_test "step_1" =
  print_string p_q.*.a; print_string ":";
  print_string p_q.*.b; print_string ":"
|};
  [%expect
    {|
    (step_has_new_nodes (true false))
    beta:alpha:ALPHA!:BETA!:gc_ok
    |}]
;;

let%expect_test "extension nodes: compile-time mutation of newly discovered \
                 word is rejected"
  =
  let source =
    {|
type r = { a : string; b : string }
let p_q = Ptr.make { a = "a"; b = "b" }
let p_a = &p_q.*.a
let p_b = &p_q.*.b

let%expect_test "host" = print_string p_a.*

let%expect_test "mutate" = p_q.*.b <- String.append "mut" "ated"

let%expect_test "step_0" = print_string p_b.*
|}
  in
  with_persisted source ~f:(fun ~rt ~lower ~raw_expect_tests ~extra_exprs ->
    let host_expr = List.nth_exn extra_exprs 0 in
    let mutate_test = List.nth_exn raw_expect_tests 1 in
    let _, step_expr = List.nth_exn extra_exprs 2 in
    let jit =
      Core_ir.Lower.Jit.create
        lower
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels:[]
        ~extra_exprs:[ host_expr ]
        { program = ""; lib = "" }
      |> Or_error.ok_exn
    in
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Runtime_eval.to_interpreter rt)
         mutate_test
         ~on_expect:(fun _ -> ()));
    let res =
      Core_ir.Lower.Jit.add
        jit
        step_expr
        ~num_refs:0
        ~load:(fun _ -> Ok ())
        ~static_bufs:(Core_ir.Lower.Jit.Static_bufs.create ())
      |> Or_error.map ~f:ignore
    in
    print_s [%sexp (res : unit Or_error.t)]);
  [%expect
    {|
    (Error
     ("Persistent_lift: persisted block was mutated at compile time after its first lift"
      (what "pointer word") (byte_off 8)))
    |}]
;;
