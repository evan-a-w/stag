open! Import
module B = Core_ir.Builder

let build id name ret body =
  let b = B.create ~id:(Core_ir.Fn_id.of_int id) ~name ~ret in
  let entry, _ = B.new_block b () in
  B.switch_to b entry;
  body b;
  B.finalize b ~entry
;;

let check label functions =
  let program =
    Core_ir.Program.of_arrays
      ~statics:[||]
      ~globals:[||]
      ~exn_names:[||]
      ~externs:[||]
      ~functions
      ~init_fns:[]
      ~entry_fn:None
  in
  match Core_ir.Verify.check_program program with
  | Ok () -> printf "%s: accepted\n" label
  | Error _ -> printf "%s: rejected\n" label
;;

let slot b bytes =
  let id = B.alloc_scalar_slot b ~bytes ~align:8 in
  B.emit_val b (Ptr Raw) (Scalar_slot_addr id)
;;

(* Keep the same signature and frame in the two versions of each program. *)
let source b ~local =
  let arg = B.add_param b (Ptr Raw) in
  let frame = B.frame_slot_addr b (B.alloc_frame_ptr b) in
  if local then frame else arg
;;

let bits b ptr = B.emit_val b I64 (Ptr_to_int ptr)
let return b value = B.terminate b (Return (Some value))

let check_sources f =
  check "argument" (f ~local:false);
  check "frame" (f ~local:true)
;;

let%expect_test "runtime borrows, comparisons and output buffers" =
  check_sources (fun ~local ->
    [| build 0 "compare" (Some I64) (fun b ->
         let word = bits b (source b ~local) in
         let args = [ word; B.const_int b 0 ] in
         return b (B.emit_val b I64 (Runtime_call { fn = Int_compare; args })))
    |]);
  check_sources (fun ~local ->
    [| build 0 "runtime_out" (Some I64) (fun b ->
         let word = bits b (source b ~local) in
         let address = slot b 8
         and dst = slot b 8 in
         B.store b ~ptr:address ~offset:0 ~value:word I64;
         let handle =
           B.emit_val b (Ptr Gc) (Addr_space_cast { value = address; to_ = Gc })
         in
         let args = [ handle; B.null_ptr b Raw; dst ] in
         let (_ : Core_ir.Vreg.t) =
           B.emit_val b (Ptr Gc) (Runtime_call { fn = Code_erase_run; args })
         in
         return b (B.load b ~ptr:dst ~offset:0 I64))
    |]);
  check_sources (fun ~local ->
    [| build 0 "quote" (Some (Ptr Gc)) (fun b ->
         let src = slot b 8
         and vector = slot b 8 in
         B.store b ~ptr:src ~offset:0 ~value:(bits b (source b ~local)) I64;
         B.store b ~ptr:vector ~offset:0 ~value:src (Ptr Raw);
         let zero = B.const_int b 0 in
         let args =
           [ B.null_ptr b Gc
           ; zero
           ; B.null_ptr b Gc
           ; B.null_ptr b Raw
           ; zero
           ; zero
           ; vector
           ; B.const_int b 1
           ]
         in
         return
           b
           (B.emit_val
              b
              (Ptr Gc)
              (Runtime_call { fn = Quote_build_captured; args })))
    |]);
  [%expect
    {|
    argument: accepted
    frame: rejected
    argument: accepted
    frame: rejected
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "output aliases reach a fixed point regardless of parameter \
                 order"
  =
  (* The first output depends on the third output through the second parameter.
     Replaying outputs once by index misses the dependency. *)
  let forward =
    build 1 "alias" None (fun b ->
      let dst = B.add_param b (Ptr Raw) in
      let input = B.add_param b (Ptr Raw) in
      let output = B.add_param b (Ptr Raw) in
      let word = B.add_param b I64 in
      B.store b ~ptr:output ~offset:0 ~value:word I64;
      let reloaded = B.load b ~ptr:input ~offset:0 I64 in
      B.store b ~ptr:dst ~offset:0 ~value:reloaded I64;
      B.terminate b (Return None))
  in
  let exercise ~alias ~local =
    let caller =
      build 0 "caller" (Some I64) (fun b ->
        let dst = slot b 8 in
        let output = slot b 16 in
        let input = B.ptr_add_const b Raw output (if alias then 0 else 8) in
        B.store b ~ptr:input ~offset:0 ~value:(B.const_int b 42) I64;
        let args = [ dst; input; output; bits b (source b ~local) ] in
        B.emit_void b (Direct_call { callee = forward.id; args });
        return b (B.load b ~ptr:dst ~offset:0 I64))
    in
    [| caller; forward |]
  in
  check_sources (exercise ~alias:true);
  check "disjoint fields" (exercise ~alias:false ~local:true);
  [%expect
    {|
    argument: accepted
    frame: rejected
    disjoint fields: accepted
    |}]
;;

let%expect_test "callee returns borrowed memory after writing through another \
                 formal"
  =
  let forward =
    build 1 "alias" (Some I64) (fun b ->
      let output = B.add_param b (Ptr Raw) in
      let input = B.add_param b (Ptr Raw) in
      let word = B.add_param b I64 in
      B.store b ~ptr:output ~offset:0 ~value:word I64;
      return b (B.load b ~ptr:input ~offset:0 I64))
  in
  check_sources (fun ~local ->
    let caller =
      build 0 "caller" (Some I64) (fun b ->
        let p = slot b 8 in
        let args = [ p; p; bits b (source b ~local) ] in
        return b (B.emit_val b I64 (Direct_call { callee = forward.id; args })))
    in
    [| caller; forward |]);
  [%expect {|
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "ordinary calls preserve the provenance of returned values" =
  let identity =
    build 2 "identity" (Some (Ptr Raw)) (fun b ->
      return b (B.add_param b (Ptr Raw)))
  in
  let call b (fn : Core_ir.Fn.t) ptr =
    B.emit_val b (Ptr Raw) (Direct_call { callee = fn.id; args = [ ptr ] })
  in
  let forward =
    build 1 "forward" (Some (Ptr Raw)) (fun b ->
      return b (call b identity (B.add_param b (Ptr Raw))))
  in
  check_sources (fun ~local ->
    let caller =
      build 0 "caller" (Some (Ptr Raw)) (fun b ->
        return b (call b forward (source b ~local)))
    in
    [| caller; forward; identity |]);
  check_sources (fun ~local ->
    let caller =
      build 0 "division" (Some I64) (fun b ->
        let word = bits b (source b ~local) in
        let args = [ word; B.const_int b 1 ] in
        return b (B.emit_val b I64 (Runtime_call { fn = Int_div; args })))
    in
    [| caller |]);
  [%expect
    {|
    argument: accepted
    frame: rejected
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "pointee contents cross calls independently of the address" =
  let write =
    build 1 "write" None (fun b ->
      let ptr = B.add_param b (Ptr Raw) in
      let value = B.add_param b I64 in
      B.store b ~ptr ~offset:0 ~value I64;
      B.terminate b (Return None))
  in
  let read =
    build 2 "read" (Some I64) (fun b ->
      let ptr = B.add_param b (Ptr Raw) in
      return b (B.load b ~ptr ~offset:0 I64))
  in
  let program ~via_write ~local =
    let caller =
      build 0 "caller" (Some I64) (fun b ->
        let value = bits b (source b ~local) in
        let ptr = slot b 8 in
        if via_write
        then (
          B.emit_void
            b
            (Direct_call { callee = write.id; args = [ ptr; value ] });
          return b (B.load b ~ptr ~offset:0 I64))
        else (
          B.store b ~ptr ~offset:0 ~value I64;
          return
            b
            (B.emit_val
               b
               I64
               (Direct_call { callee = read.id; args = [ ptr ] }))))
    in
    [| caller; write; read |]
  in
  check_sources (program ~via_write:true);
  check_sources (program ~via_write:false);
  [%expect
    {|
    argument: accepted
    frame: rejected
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "comparison data can reconstruct all 64 address bits" =
  check_sources (fun ~local ->
    let fn =
      build 0 "reconstruct" (Some I64) (fun b ->
        let word = bits b (source b ~local) in
        let zero = B.const_int b 0 in
        let one = B.const_int b 1 in
        let result = ref zero in
        for i = 0 to 63 do
          let shift = B.const_int b i in
          let mask = B.binop b I64 Shl one shift in
          let masked = B.binop b I64 And word mask in
          let bit = B.icmp b Ne masked zero in
          let wide = B.emit_val b I64 (Zext { value = bit; to_ = I64 }) in
          let part = B.binop b I64 Shl wide shift in
          result := B.binop b I64 Or !result part
        done;
        return b !result)
    in
    [| fn |]);
  let branch =
    build 0 "control_only" (Some I64) (fun b ->
      let cond = B.icmp b Ne (source b ~local:true) (B.null_ptr b Raw) in
      let then_, _ = B.new_block b () in
      let else_, _ = B.new_block b () in
      B.terminate
        b
        (Branch { cond; then_; then_args = []; else_; else_args = [] });
      B.switch_to b then_;
      return b (B.const_int b 12);
      B.switch_to b else_;
      return b (B.const_int b 34))
  in
  check "branch only" [| branch |];
  [%expect
    {|
    argument: accepted
    frame: rejected
    branch only: accepted
    |}]
;;

let%expect_test "a handler observes writes between setjmp and raise" =
  check_sources (fun ~local ->
    let fn =
      build 0 "caught" (Some I64) (fun b ->
        let exn = B.add_param b (Ptr Gc) in
        let word = bits b (source b ~local) in
        let ptr = slot b 8 in
        B.store b ~ptr ~offset:0 ~value:(B.const_int b 0) I64;
        let handler = B.alloc_exn_slot b in
        B.emit_void b (Exn_push handler);
        let sj = B.emit_val b I32 (Exn_setjmp handler) in
        let cond = B.icmp b Eq sj (B.const_i32 b 0l) in
        let then_, _ = B.new_block b () in
        let else_, _ = B.new_block b () in
        B.terminate
          b
          (Branch { cond; then_; then_args = []; else_; else_args = [] });
        B.switch_to b then_;
        B.store b ~ptr ~offset:0 ~value:word I64;
        B.terminate b (Raise exn);
        B.switch_to b else_;
        let (_ : Core_ir.Vreg.t) =
          B.emit_val
            b
            (Ptr Gc)
            (Runtime_call { fn = Take_pending_exn; args = [] })
        in
        return b (B.load b ~ptr ~offset:0 I64))
    in
    [| fn |]);
  [%expect {|
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "loop-carried copies widen without dropping distant spills" =
  (* Propagating eight bytes per fixed-point round takes 131072 rounds. The IR
     has constant size; neither buffer is actually allocated by this test. *)
  let bytes = 1 lsl 20 in
  check_sources (fun ~local ->
    let fn =
      build 0 "copy_loop" (Some I64) (fun b ->
        let n = B.add_param b I64 in
        let word = bits b (source b ~local) in
        let a = slot b bytes in
        let tmp = slot b bytes in
        B.memzero_const b ~dst:a ~bytes;
        B.store b ~ptr:a ~offset:0 ~value:word I64;
        let shifted = B.ptr_add_const b Raw a 8 in
        let loop, params = B.new_block b ~params:[ I64 ] () in
        let finish, _ = B.new_block b () in
        B.terminate b (Jump { target = loop; args = [ n ] });
        B.switch_to b loop;
        B.memcpy_const b ~dst:tmp ~src:a ~bytes:(bytes - 8);
        B.memcpy_const b ~dst:shifted ~src:tmp ~bytes:(bytes - 8);
        let next = B.binop b I64 Sub (List.hd_exn params) (B.const_int b 1) in
        let cond = B.icmp b Ne next (B.const_int b 0) in
        B.terminate
          b
          (Branch
             { cond
             ; then_ = loop
             ; then_args = [ next ]
             ; else_ = finish
             ; else_args = []
             });
        B.switch_to b finish;
        return b (B.load b ~ptr:a ~offset:(bytes - 8) I64))
    in
    [| fn |]);
  [%expect {|
    argument: accepted
    frame: rejected
    |}]
;;

let%expect_test "local spills must fit the destination allocation" =
  let at ~displacement ~offset =
    build 0 "spill" None (fun b ->
      let value = bits b (source b ~local:true) in
      let ptr = B.ptr_add_const b Raw (slot b 8) displacement in
      B.store b ~ptr ~offset ~value I64;
      B.terminate b (Return None))
  in
  check "exact fit" [| at ~displacement:0 ~offset:0 |];
  check "one byte past" [| at ~displacement:0 ~offset:1 |];
  check "one word past" [| at ~displacement:8 ~offset:0 |];
  check "before" [| at ~displacement:(-8) ~offset:0 |];
  [%expect
    {|
    exact fit: accepted
    one byte past: rejected
    one word past: rejected
    before: rejected
    |}]
;;

let%expect_test "block parameters preserve unique and disjoint locations" =
  let program ~overwrite ~copy_spill =
    build 0 "alias" (Some I64) (fun b ->
      let value = bits b (source b ~local:true) in
      let a = slot b 8 in
      let other = slot b 8 in
      let dst = slot b 8 in
      B.store b ~ptr:other ~offset:0 ~value:(B.const_int b 42) I64;
      let target, params =
        B.new_block b ~params:[ Ptr Raw; Ptr Raw; Ptr Raw ] ()
      in
      B.terminate b (Jump { target; args = [ a; other; dst ] });
      B.switch_to b target;
      let alias = List.nth_exn params 0 in
      B.store b ~ptr:alias ~offset:0 ~value I64;
      if overwrite then B.store b ~ptr:a ~offset:0 ~value:(B.const_int b 0) I64;
      let src = if copy_spill then alias else List.nth_exn params 1 in
      B.memcpy_const b ~dst:(List.nth_exn params 2) ~src ~bytes:8;
      return b (B.load b ~ptr:dst ~offset:0 I64))
  in
  check "disjoint" [| program ~overwrite:false ~copy_spill:false |];
  check "overwritten" [| program ~overwrite:true ~copy_spill:true |];
  check "live" [| program ~overwrite:false ~copy_spill:true |];
  [%expect
    {|
    disjoint: accepted
    overwritten: accepted
    live: rejected
    |}]
;;
