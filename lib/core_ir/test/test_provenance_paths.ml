open! Import
open Test_provenance

let program ?(globals = [||]) functions =
  Core_ir.Program.of_arrays
    ~statics:[||]
    ~globals
    ~exn_names:[||]
    ~externs:[||]
    ~functions
    ~init_fns:[]
    ~entry_fn:None
;;

let report program =
  match Core_ir.Verify.check_program program with
  | Ok () -> print_endline "accepted"
  | Error error ->
    (match Error.sexp_of_t error with
     | List
         (Atom
            ( "Core_ir.Verify: callee may retain a local address"
            | "Core_ir.Verify: local address may escape via write to untracked \
               memory" )
         :: _) -> print_endline "local address may be retained"
     | List (Atom "Core_ir.Verify: local address escapes function" :: _) ->
       print_endline "local address escapes function"
     | _ -> Error.raise error)
;;

let frame b = B.frame_slot_addr b (B.alloc_frame_ptr b)

let%expect_test "a local alternative does not hide a global phi destination" =
  let global : Core_ir.Global.t =
    { id = Core_ir.Global_id.of_int 0
    ; name = "saved"
    ; bytes = 8
    ; align = 8
    ; ptr_bitmap = Bitmap.empty
    ; mutable_ = true
    ; init = Zero
    }
  in
  let save =
    build 1 "save" None (fun b ->
      let value = B.add_param b (Ptr Raw) in
      let cond = B.add_param b I8 in
      let external_ = B.emit_val b (Ptr Raw) (Global_addr global.id) in
      let local = slot b 8 in
      let join, params = B.new_block b ~params:[ Ptr Raw ] () in
      B.terminate
        b
        (Branch
           { cond
           ; then_ = join
           ; then_args = [ external_ ]
           ; else_ = join
           ; else_args = [ local ]
           });
      B.switch_to b join;
      B.store b ~ptr:(List.hd_exn params) ~offset:0 ~value (Ptr Raw);
      B.terminate b (Return None))
  in
  let caller =
    build 0 "caller" None (fun b ->
      let cond = B.add_param b I8 in
      B.emit_void b (Direct_call { callee = save.id; args = [ frame b; cond ] });
      B.terminate b (Return None))
  in
  report (program ~globals:[| global |] [| caller; save |]);
  [%expect {| local address may be retained |}]
;;

let call b callee args = B.emit_val b I64 (Direct_call { callee; args })

let aggregate b ~bytes ~taint =
  let ptr = slot b bytes in
  B.memzero_const b ~dst:ptr ~bytes;
  B.store b ~ptr ~offset:taint ~value:(bits b (frame b)) I64;
  ptr
;;

let%expect_test "two reads through a wrapper leave a gap in one aggregate" =
  let read =
    build 2 "read" (Some I64) (fun b ->
      let ptr = B.add_param b (Ptr Raw) in
      return b (B.load b ~ptr ~offset:0 I64))
  in
  let wrapper =
    build 1 "wrapper" (Some I64) (fun b ->
      let ptr = B.add_param b (Ptr Raw) in
      let first = call b read.id [ ptr ] in
      let last = call b read.id [ B.ptr_add_const b Raw ptr 16 ] in
      return b (B.binop b I64 Add first last))
  in
  List.iter [ 0; 8; 16 ] ~f:(fun taint ->
    let caller =
      build 0 "caller" (Some I64) (fun b ->
        return b (call b wrapper.id [ aggregate b ~bytes:24 ~taint ]))
    in
    printf "offset %d: " taint;
    report (program [| caller; wrapper; read |]));
  [%expect
    {|
    offset 0: local address escapes function
    offset 8: accepted
    offset 16: local address escapes function
  |}]
;;

let%expect_test "recursive input offsets widen without losing a distant read" =
  let nth =
    build 1 "nth" (Some I64) (fun b ->
      let ptr = B.add_param b (Ptr Raw) in
      let n = B.add_param b I64 in
      let cond = B.icmp b Eq n (B.const_int b 0) in
      let then_, _ = B.new_block b () in
      let else_, _ = B.new_block b () in
      B.terminate
        b
        (Branch { cond; then_; then_args = []; else_; else_args = [] });
      B.switch_to b then_;
      return b (B.load b ~ptr ~offset:0 I64);
      B.switch_to b else_;
      let next = B.ptr_add_const b Raw ptr 8 in
      let rest = B.binop b I64 Sub n (B.const_int b 1) in
      return b (call b (Core_ir.Fn_id.of_int 1) [ next; rest ]))
  in
  let caller =
    build 0 "caller" (Some I64) (fun b ->
      let n = 1 lsl 16 in
      let ptr = aggregate b ~bytes:((n + 1) * 8) ~taint:(n * 8) in
      return b (call b nth.id [ ptr; B.const_int b n ]))
  in
  report (program [| caller; nth |]);
  [%expect {| local address escapes function |}]
;;

let%expect_test "a captured row borrows exactly three words of the shared frame"
  =
  let open Test_lowered_transfers in
  let lowered =
    lower_and_verify (row ^ {|let capture_row (r : row @ portable) = .< r >.
|})
  in
  let fn = Map.data lowered.functions |> List.find_exn ~f:has_capture_table in
  let table =
    Array.find_map fn.blocks ~f:(fun block ->
      Array.find_map block.instrs ~f:(fun ins ->
        match ins.op with
        | Runtime_call
            { fn = Quote_build_captured; args = [ _; _; _; _; _; _; table; _ ] }
          -> Some table
        | _ -> None))
    |> Option.value_exn
  in
  let frame = Option.value_exn fn.frame in
  List.iter [ 16; 24 ] ~f:(fun offset ->
    (* Keep the lowered template and table intact. Spill the source address into
       the last word of the row or the word immediately after it. *)
    let blocks =
      Array.map fn.blocks ~f:(fun block ->
        let instrs =
          Array.concat_map block.instrs ~f:(fun ins ->
            match ins.op with
            | Store { ptr; offset = 0; value; ty = Ptr Raw }
              when Core_ir.Vreg.equal ptr table && from_frame fn value ->
              [| { ins with
                   op = Store { ptr = value; offset; value; ty = Ptr Raw }
                 }
               ; ins
              |]
            | _ -> [| ins |])
        in
        { block with instrs })
    in
    let data =
      { fn with blocks; frame = Some { frame with bytes = frame.bytes + 8 } }
    in
    printf "offset %d: " offset;
    report
      { lowered with functions = Map.set lowered.functions ~key:fn.id ~data });
  [%expect
    {|
    offset 16: local address may be retained
    offset 24: accepted
  |}]
;;
