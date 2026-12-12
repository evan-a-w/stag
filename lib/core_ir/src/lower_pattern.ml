open! Import
open Or_error.Let_syntax
open Lower_ctx

let lower_pattern
  (ctx : Fn_ctx.t)
  ~load_global_ptr
  ~load_global_i64
  ~src
  ~on_fail
  (pat : Compiled.Pattern.t)
  : unit Or_error.t
  =
  let rec lower_pattern
    (ctx : Fn_ctx.t)
    ~src
    ~on_fail
    (pat : Compiled.Pattern.t)
    : unit Or_error.t
    =
    let b = ctx.b in
    if Builder.is_terminated b
    then Ok ()
    else (
      match pat with
      | Any -> Ok ()
      | Never ->
        Builder.terminate b (Jump { target = on_fail; args = [] });
        Ok ()
      | Error loc ->
        let cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
        let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
        Builder.emit_void
          b
          (Runtime_call { fn = Reached_error; args = [ ptr ] });
        Builder.terminate b Unreachable;
        Ok ()
      | Bind slot ->
        Builder.copy_layout b slot.layout ~src ~dst:(Fn_ctx.slot_addr ctx slot);
        Ok ()
      | Bind_variant_narrow { slot; src_discriminant; cases } ->
        let%bind tag_opt = Fn_ctx.read_discriminant ctx src_discriminant ~src in
        (match tag_opt with
         | None -> Ok ()
         | Some tag ->
           let join_bb_ref = ref None in
           let switch_bb = Builder.current_block b in
           let dst = Fn_ctx.slot_addr ctx slot in
           let%map switch_cases =
             Array.foldi cases ~init:(Ok []) ~f:(fun _ acc remap ->
               let%bind acc in
               let case_bb, _ = Builder.new_block b () in
               Builder.switch_to b case_bb;
               let%map () =
                 match remap.dst_write_plan with
                 | None ->
                   Builder.terminate b (Jump { target = on_fail; args = [] });
                   Ok ()
                 | Some plan ->
                   Fn_ctx.write_plan_zero_ptrs ctx plan ~dst;
                   let p_src =
                     Builder.ptr_add_const b Raw src remap.src_payload.offset
                   in
                   let p_dst =
                     Builder.ptr_add_const b Raw dst remap.dst_payload.offset
                   in
                   Builder.copy_layout
                     b
                     remap.src_payload.layout
                     ~src:p_src
                     ~dst:p_dst;
                   let%map () = Fn_ctx.write_plan_tag ctx plan ~dst in
                   let join_bb =
                     match !join_bb_ref with
                     | Some bb -> bb
                     | None ->
                       let bb, _ = Builder.new_block b () in
                       join_bb_ref := Some bb;
                       bb
                   in
                   Builder.terminate b (Jump { target = join_bb; args = [] })
               in
               (Int64.of_int remap.src_case, case_bb, []) :: acc)
             >>| List.rev
           in
           Builder.switch_to b switch_bb;
           Builder.terminate
             b
             (Switch
                { scrutinee = tag
                ; cases = switch_cases
                ; default = on_fail
                ; default_args = []
                });
           Option.iter !join_bb_ref ~f:(Builder.switch_to b))
      | Lit lit ->
        (match lit with
         | Unit -> Ok ()
         | Int expected ->
           let v = Builder.load b ~ptr:src ~offset:0 I64 in
           let c = Builder.const_i64 b expected in
           let cond = Builder.icmp b Eq v c in
           let ok_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond
                ; then_ = ok_bb
                ; then_args = []
                ; else_ = on_fail
                ; else_args = []
                });
           Builder.switch_to b ok_bb;
           Ok ()
         | Bool expected ->
           let v = Builder.load b ~ptr:src ~offset:0 I8 in
           let zero = Builder.const_i8 b 0 in
           let cond = Builder.icmp b (if expected then Ne else Eq) v zero in
           let ok_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond
                ; then_ = ok_bb
                ; then_args = []
                ; else_ = on_fail
                ; else_args = []
                });
           Builder.switch_to b ok_bb;
           Ok ()
         | Char expected ->
           let v = Builder.load b ~ptr:src ~offset:0 I8 in
           let c = Builder.const_i8 b (Char.to_int expected) in
           let cond = Builder.icmp b Eq v c in
           let ok_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond
                ; then_ = ok_bb
                ; then_args = []
                ; else_ = on_fail
                ; else_args = []
                });
           Builder.switch_to b ok_bb;
           Ok ()
         | String expected ->
           let s_ptr = Builder.load b ~ptr:src ~offset:0 (Ptr Gc) in
           let sid = Prog_ctx.intern_bytes ctx.prog expected in
           let exp_ptr = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           let eq =
             Builder.emit_val
               b
               I8
               (Runtime_call { fn = String_equal; args = [ s_ptr; exp_ptr ] })
           in
           let cond = Builder.icmp b Ne eq (Builder.const_i8 b 0) in
           let ok_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond
                ; then_ = ok_bb
                ; then_args = []
                ; else_ = on_fail
                ; else_args = []
                });
           Builder.switch_to b ok_bb;
           Ok ())
      | Tuple items | Record items -> lower_places ctx ~src ~on_fail items
      | Poly_record_rest { fields; rest_slot; rest_copy } ->
        let%map () = lower_places ctx ~src ~on_fail fields in
        if not (Builder.is_terminated b)
        then (
          let rest_dst = Fn_ctx.slot_addr ctx rest_slot in
          Array.iter rest_copy ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src:(Builder.ptr_add_const b Raw src src_place.offset)
              ~dst:(Builder.ptr_add_const b Raw rest_dst dst_place.offset)))
      | Deref { content_layout = _; inner } ->
        let blk = Builder.load b ~ptr:src ~offset:0 (Ptr Gc) in
        let blk_raw = Builder.as_raw b blk in
        lower_pattern ctx ~src:blk_raw ~on_fail inner
      | Construct { discriminant; case; args } ->
        let%bind tag_opt = Fn_ctx.read_discriminant ctx discriminant ~src in
        (match tag_opt with
         | None -> Ok ()
         | Some tag ->
           let cond = Builder.icmp b Eq tag (Builder.const_int b case) in
           let ok_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond
                ; then_ = ok_bb
                ; then_args = []
                ; else_ = on_fail
                ; else_args = []
                });
           Builder.switch_to b ok_bb;
           lower_places ctx ~src ~on_fail args)
      | Construct_exn { name; payload_layout = _; args } ->
        let blk = Builder.load b ~ptr:src ~offset:0 (Ptr Gc) in
        let id =
          Builder.emit_val b I64 (Runtime_call { fn = Exn_id; args = [ blk ] })
        in
        let expected_id = Prog_ctx.intern_exn ctx.prog name in
        let cond = Builder.icmp b Eq id (Builder.const_int b expected_id) in
        let ok_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond
             ; then_ = ok_bb
             ; then_args = []
             ; else_ = on_fail
             ; else_args = []
             });
        Builder.switch_to b ok_bb;
        let payload = Builder.ptr_add_const b Raw (Builder.as_raw b blk) 8 in
        lower_places ctx ~src:payload ~on_fail args
      | Dynamic_exception { tag; payload_layout = _; args } ->
        let%bind expected_id =
          match tag with
          | Local (Local slot) ->
            Ok (Builder.load b ~ptr:(Fn_ctx.slot_addr ctx slot) ~offset:0 I64)
          | Local (Outer_capture cap_place) ->
            let env = Fn_ctx.env_addr ctx in
            Ok
              (Builder.load
                 b
                 ~ptr:(Builder.ptr_add_const b Raw env cap_place.offset)
                 ~offset:0
                 I64)
          | Local (Global { id; loc }) -> load_global_i64 id ~loc
          | Package_slot { pkg; place } ->
            let%map pkg_blk =
              match pkg with
              | Local slot ->
                Ok
                  (Builder.load
                     b
                     ~ptr:(Fn_ctx.slot_addr ctx slot)
                     ~offset:0
                     (Ptr Gc))
              | Outer_capture cap_place ->
                let env = Fn_ctx.env_addr ctx in
                Ok
                  (Builder.load
                     b
                     ~ptr:(Builder.ptr_add_const b Raw env cap_place.offset)
                     ~offset:0
                     (Ptr Gc))
              | Global { id; loc } -> load_global_ptr id ~loc
            in
            let pkg_raw = Builder.as_raw b pkg_blk in
            Builder.load b ~ptr:pkg_raw ~offset:place.offset I64
        in
        let blk = Builder.load b ~ptr:src ~offset:0 (Ptr Gc) in
        let actual_id =
          Builder.emit_val b I64 (Runtime_call { fn = Exn_id; args = [ blk ] })
        in
        let cond = Builder.icmp b Eq actual_id expected_id in
        let ok_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond
             ; then_ = ok_bb
             ; then_args = []
             ; else_ = on_fail
             ; else_args = []
             });
        Builder.switch_to b ok_bb;
        let payload = Builder.ptr_add_const b Raw (Builder.as_raw b blk) 8 in
        lower_places ctx ~src:payload ~on_fail args
      | Array { elem_layout; items; open_ } ->
        let hdr = Builder.load b ~ptr:src ~offset:0 (Ptr Gc) in
        let hdr_raw = Builder.as_raw b hdr in
        let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
        let n = Array.length items in
        let cond =
          Builder.icmp b (if open_ then Sge else Eq) len (Builder.const_int b n)
        in
        let ok_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond
             ; then_ = ok_bb
             ; then_args = []
             ; else_ = on_fail
             ; else_args = []
             });
        Builder.switch_to b ok_bb;
        if n = 0
        then Ok ()
        else (
          let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
          let buf_raw = Builder.as_raw b buf in
          let is_mixed =
            Layout.has_ptrs elem_layout && not (Layout.is_ptr_only elem_layout)
          in
          let elem_base =
            if is_mixed then Builder.ptr_add_const b Raw buf_raw 8 else buf_raw
          in
          let stride = Layout.bytes elem_layout in
          Array.foldi items ~init:(Ok ()) ~f:(fun i acc item_pat ->
            let%bind () = acc in
            if Builder.is_terminated b
            then Ok ()
            else (
              let elem =
                if stride = 0
                then Builder.null_ptr b Raw
                else Builder.ptr_add_const b Raw elem_base (i * stride)
              in
              lower_pattern ctx ~src:elem ~on_fail item_pat)))
      | Or (left, right) ->
        let try_right_bb, _ = Builder.new_block b () in
        let matched_bb_ref = ref None in
        let jump_matched () =
          if not (Builder.is_terminated b)
          then (
            let bb =
              match !matched_bb_ref with
              | Some bb -> bb
              | None ->
                let bb, _ = Builder.new_block b () in
                matched_bb_ref := Some bb;
                bb
            in
            Builder.terminate b (Jump { target = bb; args = [] }))
        in
        let%bind () = lower_pattern ctx ~src ~on_fail:try_right_bb left in
        jump_matched ();
        Builder.switch_to b try_right_bb;
        let%map () = lower_pattern ctx ~src ~on_fail right in
        jump_matched ();
        Option.iter !matched_bb_ref ~f:(Builder.switch_to b))
  and lower_places ctx ~src ~on_fail items =
    let b = ctx.b in
    Array.fold items ~init:(Ok ()) ~f:(fun acc (place, sub) ->
      let%bind () = acc in
      if Builder.is_terminated b
      then Ok ()
      else (
        let sub_src = Builder.ptr_add_const b Raw src place.offset in
        lower_pattern ctx ~src:sub_src ~on_fail sub))
  in
  lower_pattern ctx ~src ~on_fail pat
;;
