open! Import
open Test_helpers

let jit_lib = "../../jit/runner/stag_jit_runner.so"

let diff_source ?(runtime_codegen = false) ?(test_o2 = true) source =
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
  let prog =
    if not runtime_codegen
    then lower_source_exn source
    else (
      let source_file = { Source_file.path = "test.stag"; contents = source } in
      let prog_src =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      let rt_driver =
        match
          Driver.check_files
            ~interpreter:Runtime_eval.interpreter
            [ source_file ]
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
  in
  let opt_levels =
    if test_o2 then [ Llvm.Opt_level.O0; Llvm.Opt_level.O2 ] else [ O0 ]
  in
  List.iter opt_levels ~f:(fun opt_level ->
    let c_res = compile_and_run_program ~opt_level ~runtime_codegen prog in
    let stag_res =
      compile_and_run_program
        ~opt_level
        ~runtime_codegen
        ~rt_archive:Stag_runtime_archive.content
        prog
    in
    List.iter
      [ "C runtime", c_res; "Stag runtime", stag_res ]
      ~f:(fun (rt_name, res) ->
        if not
             (Run_result.equal
                res
                { exit_code = 0; stdout = tw_out; stderr = "" })
        then
          raise_s
            [%message
              "Differential mismatch"
                (rt_name : string)
                (opt_level : Llvm.Opt_level.t)
                (tw_out : string)
                (res : Run_result.t)]));
  print_string tw_out
;;

let%expect_test "Stag.Layout.size_of differential parity across all 4 backends" =
  diff_source
    {|
type small_rec = { b1 : bool; b2 : bool }
type padded_rec = { x : int; flag : bool }
type nested_rec = { p : padded_rec; tag : char; ptr_field : box[int] }
type mixed_var =
  | Empty
  | Just_int of int
  | Pair of int * string

let size_of_val (x : 'a) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let size_of_param (t : Stag.Type.t['a]) : int =
  Stag.Layout.size_of t

let size_of_first_class (t : Stag.Type.t['a]) : int =
  let f = Stag.Layout.size_of in
  f t

let show_sz (label : string) (n : int) =
  print_string label;
  print_string "=";
  print_int n;
  print_endline ""

let _ =
  show_sz "unit" (Stag.Layout.size_of (type unit));
  show_sz "never" (Stag.Layout.size_of (type never));
  show_sz "bool" (Stag.Layout.size_of (type bool));
  show_sz "char" (Stag.Layout.size_of (type char));
  show_sz "int" (Stag.Layout.size_of (type int));
  show_sz "int*bool" (Stag.Layout.size_of (type (int * bool)));
  show_sz "small_rec" (Stag.Layout.size_of (type small_rec));
  show_sz "padded_rec" (Stag.Layout.size_of (type padded_rec));
  show_sz "nested_rec" (Stag.Layout.size_of (type nested_rec));
  show_sz "mixed_var" (Stag.Layout.size_of (type mixed_var));
  show_sz "step[int,never]" (Stag.Layout.size_of (type step[int, never]));
  show_sz "step[bool,never]" (Stag.Layout.size_of (type step[bool, never]));
  show_sz "step[int,unit]" (Stag.Layout.size_of (type step[int, unit]));
  show_sz "option[bool]" (Stag.Layout.size_of (type option[bool]));
  show_sz "option[box[int]]" (Stag.Layout.size_of (type option[box[int]]));
  show_sz "option[never]" (Stag.Layout.size_of (type option[never]));
  show_sz "box[int]" (Stag.Layout.size_of (type box[int]));
  show_sz "ptr[int]" (Stag.Layout.size_of (type ptr[int]));
  show_sz "array[int]" (Stag.Layout.size_of (type array[int]));
  show_sz "list[int]" (Stag.Layout.size_of (type list[int]));
  show_sz "generic_val" (size_of_val (1, true));
  show_sz "generic_param" (size_of_param (type nested_rec));
  show_sz "first_class" (size_of_first_class (type padded_rec));
  show_sz "side_effect" (Stag.Layout.size_of (print_string "eval;"; type int));
  let s : step[int, never] = Yield 42 in
  let v = match s with | Yield y -> y in
  show_sz "step_single_val" v;
  let sb : step[bool, never] = Yield true in
  let vb = match sb with | Yield b -> (match b with | true -> 1 | false -> 0) in
  show_sz "step_bool_val" vb;
  let sbox : step[int, box[never]] = Yield 77 in
  let vbox = match sbox with | Yield y -> y in
  show_sz "step_box_never_val" vbox
|};
  [%expect
    {|
    unit=0
    never=0
    bool=1
    char=1
    int=8
    int*bool=16
    small_rec=2
    padded_rec=16
    nested_rec=32
    mixed_var=16
    step[int,never]=8
    step[bool,never]=1
    step[int,unit]=16
    option[bool]=1
    option[box[int]]=8
    option[never]=0
    box[int]=8
    ptr[int]=8
    array[int]=8
    list[int]=8
    generic_val=16
    generic_param=32
    first_class=16
    eval;side_effect=8
    step_single_val=42
    step_bool_val=1
    step_box_never_val=77
    |}]
;;

let%expect_test "Stag.Layout.size_of inside compile-time splice and \
                 Stag.Code.run"
  =
  diff_source
    ~runtime_codegen:true
    {|
type frame = { state : int; flag : bool; payload : box[int] }

let compile_time_sz : int = .~(Stag.Expr.int (Stag.Layout.size_of (type frame)))

let run_sz _ : int =
  Stag.Code.run .< Stag.Layout.size_of (type frame) >.

let run_step_never _ : int =
  Stag.Code.run .<
    let s : step[int, never] = Yield 99 in
    match s with
    | Yield y -> Int.add y (Stag.Layout.size_of (type step[int, never]))
  >.

let _ =
  print_int compile_time_sz;
  print_string " ";
  print_int (run_sz ());
  print_string " ";
  print_int (run_step_never ());
  print_endline ""
|};
  [%expect {| 24 24 107 |}]
;;

let%expect_test "mock Coroutine + Fuse_co + Runner_ops + Dyn_co differential \
                 native parity"
  =
  diff_source
    {|
module type Coroutine = sig
  type t
  type arg
  type yield
  type ret
  val resume : ptr[t] @ local -> arg -> step[yield, ret]
end

let resume {C : Coroutine} (c : ptr[C.t] @ local) (a : C.arg) : step[C.yield, C.ret] =
  C.resume c a

type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

implicit module Fuse_co
  {A : Coroutine}
  {B : Coroutine with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse[A.t, B.t]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse[A.t, B.t]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    let st = c.* in
    match st.in_second with
    | false ->
      let mut a = st.a in
      (match A.resume (&a) x with
       | Yield y ->
         c.* <- { a = a; b = st.b; in_second = false };
         Yield y
       | Return _ ->
         let mut b = st.b in
         let res2 = B.resume (&b) x in
         c.* <- { a = a; b = b; in_second = true };
         res2)
    | true ->
      let mut b = st.b in
      let res = B.resume (&b) x in
      c.* <- { a = st.a; b = b; in_second = true };
      res
end

type counter = { n : int; limit : int }

implicit module Counter_co
  : Coroutine
    with type t = counter
    with type arg = int
    with type yield = int
    with type ret = int = struct
  type t = counter
  type arg = int
  type yield = int
  type ret = int

  let resume (c : ptr[t] @ local) (step_by : int) : step[int, int] =
    let st = c.* in
    match Int.equal st.n st.limit with
    | true -> Return st.n
    | false ->
      let cur = st.n in
      c.* <- { n = Int.add cur step_by; limit = st.limit };
      Yield cur
end

module type Runner_ops = sig
  type k : unsized
  val frame_bytes : int
  val step_co : ptr[k] @ local -> int -> step[int, int]
end

module type Dyn_co = sig
  type k : unsized
  val ops : (module Runner_ops with type k = k)
  val mut state : k
end

let pack_dyn {C : Coroutine with type arg = int with type yield = int with type ret = int}
  (init : C.t) : (module Dyn_co) =
  let ops : (module Runner_ops with type k = C.t) =
    (module struct
      type k = C.t
      let frame_bytes = Stag.Layout.size_of (type k)
      let step_co (p : ptr[k] @ local) (a : int) : step[int, int] = C.resume p a
    end : Runner_ops with type k = C.t)
  in
  (module struct
    type k = C.t
    let nonrec ops = ops
    let mut state = init
  end : Dyn_co)

let run_dyn (d : (module Dyn_co)) : int * int =
  let module D = (val d) in
  let module Ops = (val D.ops) in
  let loop acc =
    match Ops.step_co (&D.state) 1 with
    | Yield y -> loop (Int.add acc y)
    | Return r -> (Int.add acc r, Ops.frame_bytes)
  in
  loop 0

let _ =
  let d1 = pack_dyn { n = 0; limit = 3 } in
  let d2 =
    pack_dyn
      { a = { n = 0; limit = 2 }
      ; b = { n = 10; limit = 12 }
      ; in_second = false
      }
  in
  match run_dyn d1, run_dyn d2 with
  | (s1, b1), (s2, b2) ->
    print_int s1; print_string ":"; print_int b1; print_string " ";
    print_int s2; print_string ":"; print_int b2; print_endline "";
    (* Exceptions are usable *)
    let caught =
      match raise Coroutine_done with
      | _ -> 0
      | exception Coroutine_done -> 1
      | exception Coroutine_running -> 2
    in
    let caught2 =
      match raise Coroutine_running with
      | _ -> 0
      | exception Coroutine_done -> 1
      | exception Coroutine_running -> 2
    in
    print_int caught; print_string " "; print_int caught2; print_endline ""
|};
  [%expect {|
    6:16 34:40
    1 2
    |}]
;;

let%expect_test "Stag.Layout.size_of folds into Unsafe.Raw_ptr.static_buf and \
                 rejects unconstrained types"
  =
  let prog =
    lower_source_exn
      {|
type hdr = { tag : int; flag : bool }
let buf = Unsafe.Raw_ptr.static_buf (Stag.Layout.size_of (type hdr))
let _ =
  Unsafe.Raw_ptr.store_i64 buf 0 12345;
  print_int (Unsafe.Raw_ptr.load_i64 buf 0);
  print_string " ";
  print_int (Stag.Layout.size_of (type hdr));
  print_endline ""
|}
  in
  let res = compile_and_run_program prog in
  print_string res.stdout;
  let reject source =
    let _, interpreted = run_runtime_eval_source source in
    let _, treewalk = run_treewalk_source source in
    let core_ir =
      Or_error.try_with ~backtrace:false (fun () ->
        ignore (lower_source_exn source : Core_ir.Program.t))
      |> Result.error
    in
    print_s
      [%message
        (interpreted : Error.t option)
          (treewalk : Error.t option)
          (core_ir : Error.t option)]
  in
  reject {|let _ = print_int (Stag.Layout.size_of (type 'a))|};
  reject
    {|
let size_of_phantom (f : 'a -> 'a) : int =
  Stag.Layout.size_of (type 'a)
let _ = print_int (size_of_phantom (fun x -> x))
|};
  reject
    {|
let size_of_open_row (r : {`x : int; ..'r}) : int =
  Stag.Layout.size_of (type {`x : int; ..'r})
let _ = print_int (size_of_open_row {`x = 1})
|};
  reject
    {|
let size_of_phantom_row (f : {`x : int; ..'r} -> int) : int =
  Stag.Layout.size_of (type {`x : int; ..'r} : Stag.Type.t[{`x : int; ..'r}])
let _ = print_int (size_of_phantom_row (fun r -> r.`x))
|};
  reject
    {|
type phantom['a] = int
let size_of_phantom_alias (x : phantom['a]) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ = print_int (size_of_phantom_alias 42)
|};
  reject
    {|
type phantom['a] = int
let size_of_phantom_alias (x : phantom['a]) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ = print_int ((size_of_phantom_alias : int -> int) 42)
|};
  reject
    {|
type phantom['a] = int
let size_of_phantom_alias (x : phantom['a]) : int =
  Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let _ =
  let ok_unit = size_of_phantom_alias (42 : phantom[unit]) in
  print_int ok_unit;
  print_int ((size_of_phantom_alias : int -> int) 42)
|};
  reject
    {|
type pair_phantom['a, 'c] = 'a
let bad (x : pair_phantom['a, 'c]) : int =
  Stag.Layout.size_of (type 'c : Stag.Type.t['c])
let caller (x : 'x) : int =
  (bad : 'x -> int) x
let _ = print_int (caller ())
|};
  [%expect
    {|
    12345 16
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:1:18-49)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:3:2-31)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "{`x : int; ..'_a}"))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ({`x : int; ..'_a})"
        @ test.stag:3:2-45)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "{`x : int; ..'_a}")))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "{`x : int; ..'_a}"))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ({`x : int; ..'_a})"
        @ test.stag:3:2-77)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it"
        (ty "{`x : int; ..'_a}")))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:4:2-49)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:4:2-49)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:4:2-49)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    ((interpreted
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a))))
     (treewalk
      (("Stag.Layout.size_of's type is unconstrained: annotate it ('_a)" @
        test.stag:4:2-49)))
     (core_ir
      (("Stag.Layout.size_of's type is unconstrained: annotate it" (ty '_a)))))
    |}]
;;
