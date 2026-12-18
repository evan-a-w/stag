open! Import
open Or_error.Let_syntax
open Lower_ctx

let is_layout_empty layout = Layout.bytes layout = 0

let test_payload_field eval_lower = function
  | Some [||] -> 'e'
  | Some [| ty |] ->
    (match
       Type_layout_util.expand_ty (Eval_lower.runtime_types eval_lower) ty
     with
     | Type.TCon (name, []) ->
       (match Builtin_type.find_kind name with
        | Some Int -> 'i'
        | Some String -> 's'
        | _ -> '-')
     | _ -> '-')
  | _ -> '-'
;;

module Const_scalar_eval = struct
  module Reloc = struct
    type t =
      | Existing of Static_data.Word.t
      | Alloc_zero_buf of
          { site : Compiled.Static_buf_site.t
          ; bytes : int
          }
  end

  module Cached = struct
    type t =
      { bytes : Bytes.t
      ; relocs : Static_data.Word.t Int.Table.t
      }
  end

  let write_u8 buf off n = Bytes.set buf off (Char.of_int_exn (n land 0xff))

  let write_u16_le buf off n =
    write_u8 buf off n;
    write_u8 buf (off + 1) (n lsr 8)
  ;;

  let write_u32_le buf off n =
    write_u8 buf off n;
    write_u8 buf (off + 1) (n lsr 8);
    write_u8 buf (off + 2) (n lsr 16);
    write_u8 buf (off + 3) (n lsr 24)
  ;;

  let write_i64_le buf off (n : int64) =
    for i = 0 to 7 do
      let byte =
        Int64.shift_right_logical n (i * 8)
        |> Int64.bit_and 0xffL
        |> Int64.to_int_exn
      in
      write_u8 buf (off + i) byte
    done
  ;;

  let read_i64_le buf off : int64 =
    let acc = ref 0L in
    for i = 7 downto 0 do
      let byte = Char.to_int (Bytes.get buf (off + i)) |> Int64.of_int in
      acc := Int64.bit_or (Int64.shift_left !acc 8) byte
    done;
    !acc
  ;;

  let rec eval_i64_expr ~eval_lower ~visiting (e : Compiled.Expr.t)
    : int64 option
    =
    let go = eval_i64_expr ~eval_lower ~visiting in
    match e with
    | Lit (Int n) -> Some n
    | Exclave inner -> go inner
    | Global { id; _ } ->
      if Hash_set.mem visiting id
      then None
      else (
        let g = Eval_lower.global eval_lower id in
        match g.kind with
        | Value { init; mutable_ = false; _ }
          when not (Layout.has_ptrs g.layout) ->
          Hash_set.add visiting id;
          let res = go init in
          Hash_set.remove visiting id;
          res
        | _ -> None)
    | Prim_op { op; args; _ } ->
      (match op, args with
       | Int_neg, [| a |] -> Option.map (go a) ~f:Int64.neg
       | Int_bnot, [| a |] -> Option.map (go a) ~f:Int64.bit_not
       | Int_add, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.( + )
       | Int_sub, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.( - )
       | Int_mul, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.( * )
       | Int_band, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.bit_and
       | Int_bor, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.bit_or
       | Int_bxor, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.bit_xor
       | Int_compare, [| a; b |] ->
         Option.map2 (go a) (go b) ~f:(fun a b ->
           let c = Int64.compare a b in
           if c < 0 then -1L else if c > 0 then 1L else 0L)
       | Char_code, [| Lit (Char c) |] -> Some (Int64.of_int (Char.to_int c))
       | _ -> None)
    | Intrinsic_call { intrinsic; args; _ } ->
      (match intrinsic, args with
       | Assume_global, [| a |]
       | Raw_ptr_of_int, [| a |]
       | Raw_ptr_to_int, [| a |] -> go a
       | Int_lsl, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b >= 0L && b < 64L)
             then Some (Int64.shift_left a (Int64.to_int_trunc b))
             else None))
       | Int_lsr, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b >= 0L && b < 64L)
             then Some (Int64.shift_right_logical a (Int64.to_int_trunc b))
             else None))
       | Int_asr, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b >= 0L && b < 64L)
             then Some (Int64.shift_right a (Int64.to_int_trunc b))
             else None))
       | Int_udiv, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b <> 0L)
             then Some (Stdlib.Int64.unsigned_div a b)
             else None))
       | Int_urem, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b <> 0L)
             then Some (Stdlib.Int64.unsigned_rem a b)
             else None))
       | Int_sdiv, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b <> 0L) && not Int64.(a = min_value && b = -1L)
             then Some (Int64.( / ) a b)
             else None))
       | Int_srem, [| a; b |] ->
         Option.bind (go a) ~f:(fun a ->
           Option.bind (go b) ~f:(fun b ->
             if Int64.(b <> 0L) && not Int64.(a = min_value && b = -1L)
             then Some (Int64.rem a b)
             else None))
       | (Raw_ptr_add | Offset_compose), [| a; b |] ->
         Option.map2 (go a) (go b) ~f:Int64.( + )
       | Raw_ptr_sub, [| a; b |] -> Option.map2 (go a) (go b) ~f:Int64.( - )
       | _ -> None)
    | _ -> None
  ;;

  let eval_const_int ~eval_lower e =
    let visiting = Compiled.Global_id.Hash_set.create () in
    Option.bind (eval_i64_expr ~eval_lower ~visiting e) ~f:Int64.to_int
  ;;

  let rec eval_bool_expr ~eval_lower ~visiting (e : Compiled.Expr.t)
    : bool option
    =
    let go_i = eval_i64_expr ~eval_lower ~visiting in
    let go_b = eval_bool_expr ~eval_lower ~visiting in
    match e with
    | Lit (Bool b) -> Some b
    | Exclave inner -> go_b inner
    | Global { id; _ } ->
      if Hash_set.mem visiting id
      then None
      else (
        let g = Eval_lower.global eval_lower id in
        match g.kind with
        | Value { init; mutable_ = false; _ }
          when not (Layout.has_ptrs g.layout) ->
          Hash_set.add visiting id;
          let res = go_b init in
          Hash_set.remove visiting id;
          res
        | _ -> None)
    | Prim_op { op; args; _ } ->
      let ucmp a b =
        Int64.compare
          (Int64.bit_xor a Int64.min_value)
          (Int64.bit_xor b Int64.min_value)
      in
      (match op, args with
       | Bool_not, [| a |] -> Option.map (go_b a) ~f:not
       | Bool_equal, [| a; b |] -> Option.map2 (go_b a) (go_b b) ~f:Bool.equal
       | Int_equal, [| a; b |] -> Option.map2 (go_i a) (go_i b) ~f:Int64.equal
       | Int_lt, [| a; b |] -> Option.map2 (go_i a) (go_i b) ~f:Int64.( < )
       | Int_le, [| a; b |] -> Option.map2 (go_i a) (go_i b) ~f:Int64.( <= )
       | Int_gt, [| a; b |] -> Option.map2 (go_i a) (go_i b) ~f:Int64.( > )
       | Int_ge, [| a; b |] -> Option.map2 (go_i a) (go_i b) ~f:Int64.( >= )
       | Int_ult, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b < 0)
       | Int_ule, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b <= 0)
       | Int_ugt, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b > 0)
       | Int_uge, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b >= 0)
       | Char_equal, [| Lit (Char a); Lit (Char b) |] -> Some (Char.equal a b)
       | _ -> None)
    | Intrinsic_call { intrinsic; args; _ } ->
      let ucmp a b =
        Int64.compare
          (Int64.bit_xor a Int64.min_value)
          (Int64.bit_xor b Int64.min_value)
      in
      (match intrinsic, args with
       | Assume_global, [| a |] -> go_b a
       | Raw_ptr_is_null, [| a |] ->
         Option.map (go_i a) ~f:(fun v -> Int64.equal v 0L)
       | Raw_ptr_equal, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:Int64.equal
       | Raw_ptr_lt, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b < 0)
       | Raw_ptr_le, [| a; b |] ->
         Option.map2 (go_i a) (go_i b) ~f:(fun a b -> ucmp a b <= 0)
       | _ -> None)
    | _ -> None
  ;;

  let rec eval_into
    ~(prog : Prog_ctx.t)
    ~(cache : Cached.t option Compiled.Global_id.Table.t)
    ~(visiting : Compiled.Global_id.Hash_set.t)
    ~buf
    ~relocs
    ~offset
    ~layout
    (e : Compiled.Expr.t)
    : bool
    =
    if Layout.has_ptrs layout
    then false
    else (
      let eval_lower = prog.eval_lower in
      match e with
      | Lit Unit -> true
      | Lit (Int n) ->
        write_i64_le buf offset n;
        true
      | Lit (Bool b) ->
        write_u8 buf offset (if b then 1 else 0);
        true
      | Lit (Char c) ->
        write_u8 buf offset (Char.to_int c);
        true
      | Exclave inner ->
        eval_into ~prog ~cache ~visiting ~buf ~relocs ~offset ~layout inner
      | Intrinsic_call { intrinsic = Assume_global; args = [| inner |]; _ } ->
        eval_into ~prog ~cache ~visiting ~buf ~relocs ~offset ~layout inner
      | Intrinsic_call
          { intrinsic = Raw_ptr_static_buf
          ; args = [| size_e |]
          ; intrinsic_info = Some (Static_buf site)
          ; _
          } ->
        if offset % 8 <> 0
        then false
        else (
          match eval_i64_expr ~eval_lower ~visiting size_e with
          | Some n when Int64.(n >= 0L) ->
            (match Int64.to_int n with
             | Some len ->
               Hashtbl.set
                 relocs
                 ~key:(offset / 8)
                 ~data:(Reloc.Alloc_zero_buf { site; bytes = len });
               true
             | None -> false)
          | _ -> false)
      | Global { id; _ } ->
        (match eval_immutable_global ~prog ~cache ~visiting id with
         | None -> false
         | Some { Cached.bytes = g_bytes; relocs = g_relocs } ->
           let sz = Layout.bytes layout in
           if sz > 0
           then (
             Bytes.blit ~src:g_bytes ~src_pos:0 ~dst:buf ~dst_pos:offset ~len:sz;
             if (not (Hashtbl.is_empty g_relocs)) && offset % 8 <> 0
             then false
             else (
               Hashtbl.iteri g_relocs ~f:(fun ~key:w_idx ~data:word ->
                 Hashtbl.set
                   relocs
                   ~key:((offset / 8) + w_idx)
                   ~data:(Reloc.Existing word));
               true))
           else true)
      | Tuple items | Record items ->
        Array.for_all items ~f:(fun ((place : Layout.Place.t), sub) ->
          eval_into
            ~prog
            ~cache
            ~visiting
            ~buf
            ~relocs
            ~offset:(offset + place.offset)
            ~layout:place.layout
            sub)
      | Construct { case = _; write_plan; args } ->
        let disc_ok =
          match write_plan with
          | None -> true
          | Some { discriminant = None; _ } -> true
          | Some { discriminant = Some (Ptr _, _); _ } -> false
          | Some
              { discriminant = Some (Scalar { offset = disc_off; scalar }, v)
              ; _
              } ->
            let off = offset + disc_off in
            (match scalar with
             | I8 ->
               write_u8 buf off v;
               true
             | I16 ->
               write_u16_le buf off v;
               true
             | I32 ->
               write_u32_le buf off v;
               true
             | I64 ->
               write_i64_le buf off (Int64.of_int v);
               true
             | Code | F32 | F64 -> false)
        in
        disc_ok
        && Array.for_all args ~f:(fun ((place : Layout.Place.t), _slot, sub) ->
          eval_into
            ~prog
            ~cache
            ~visiting
            ~buf
            ~relocs
            ~offset:(offset + place.offset)
            ~layout:place.layout
            sub)
      | Prim_op _ | Intrinsic_call _ ->
        (match Layout.bytes layout with
         | 8 ->
           (match eval_i64_expr ~eval_lower ~visiting e with
            | Some v ->
              write_i64_le buf offset v;
              true
            | None -> false)
         | 1 ->
           (match eval_bool_expr ~eval_lower ~visiting e with
            | Some b ->
              write_u8 buf offset (if b then 1 else 0);
              true
            | None -> false)
         | _ -> false)
      | _ -> false)

  and eval_and_commit ~prog ~cache ~visiting ~layout ~init =
    if Layout.has_ptrs layout
    then None
    else (
      let sz = Layout.bytes layout in
      let buf = Bytes.make (round_up_word sz) '\000' in
      let relocs = Int.Table.create () in
      if eval_into ~prog ~cache ~visiting ~buf ~relocs ~offset:0 ~layout init
      then (
        let committed = Int.Table.create () in
        let entries =
          Hashtbl.to_alist relocs
          |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
        in
        List.iter entries ~f:(fun (w_idx, (reloc : Reloc.t)) ->
          let word =
            match reloc with
            | Existing w -> w
            | Alloc_zero_buf { site; bytes } ->
              let sid = Prog_ctx.static_buf prog ~site ~bytes in
              Static_data.Word.Static_addr sid
          in
          Hashtbl.set committed ~key:w_idx ~data:word);
        Some { Cached.bytes = buf; relocs = committed })
      else None)

  and eval_immutable_global ~prog ~cache ~visiting gid =
    match Hashtbl.find cache gid with
    | Some res -> res
    | None ->
      if Hash_set.mem visiting gid
      then None
      else (
        let g = Eval_lower.global prog.eval_lower gid in
        match g.kind with
        | Value { init; mutable_ = false; _ } ->
          Hash_set.add visiting gid;
          let res =
            eval_and_commit ~prog ~cache ~visiting ~layout:g.layout ~init
          in
          Hash_set.remove visiting gid;
          Hashtbl.set cache ~key:gid ~data:res;
          res
        | _ -> None)
  ;;

  let init_of_cached ~bytes:total_bytes ({ bytes; relocs } : Cached.t)
    : Global.Init.t
    =
    if total_bytes = 0
    then Zero
    else if Hashtbl.is_empty relocs
    then (
      let all_zero = ref true in
      for i = 0 to total_bytes - 1 do
        if Char.(Bytes.get bytes i <> '\000') then all_zero := false
      done;
      if !all_zero
      then Zero
      else Bytes (Bytes.To_string.sub bytes ~pos:0 ~len:total_bytes))
    else (
      let n_words = (total_bytes + 7) / 8 in
      let words =
        Array.init n_words ~f:(fun i ->
          match Hashtbl.find relocs i with
          | Some w -> w
          | None -> Static_data.Word.Int64 (read_i64_le bytes (i * 8)))
      in
      Words words)
  ;;

  let try_eval_global ~prog ~cache (g : Compiled.Global.t) ~init ~mutable_ =
    let visiting = Compiled.Global_id.Hash_set.create () in
    let cached =
      if mutable_
      then eval_and_commit ~prog ~cache ~visiting ~layout:g.layout ~init
      else eval_immutable_global ~prog ~cache ~visiting g.id
    in
    Option.map cached ~f:(init_of_cached ~bytes:(Layout.bytes g.layout))
  ;;
end

let opaque_layout b (layout : Layout.t) ~dst =
  if Layout.bytes layout > 0 then Builder.emit_void b (Opaque dst)
;;

let partial_payload_layout ~env_layout (arg_layouts : Layout.t array) =
  let fb = Frame_layout.Builder.create ~with_owner:false () in
  let env_slot = Frame_layout.Builder.alloc fb env_layout in
  let arg_slots =
    Array.map arg_layouts ~f:(fun layout ->
      Frame_layout.Builder.alloc fb layout)
  in
  let frame = Frame_layout.Builder.finalize fb in
  env_slot, arg_slots, frame
;;

let lower_intrinsic_saturated
  (ctx : Fn_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(loc : string)
  ~(intrinsic : Intrinsic.t)
  ~(args : Lower_prim.Arg_loc.t array)
  ~(intrinsic_info : Compiled.Intrinsic_info.t option)
  ~(placement : Compiled.Placement.t)
  ~dst
  : unit Or_error.t
  =
  let b = ctx.b in
  let require_array_info () =
    match intrinsic_info with
    | Some (Compiled.Intrinsic_info.Array info) -> Ok info
    | Some (Run _ | Erase _ | Static_buf _ | Cell _ | Size_of _) | None ->
      Or_error.error_s
        [%message
          "Core_ir.Lower: missing array info for intrinsic"
            (intrinsic : Intrinsic.t)]
  in
  match intrinsic with
  | Type_expr ->
    let tv = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
    let tv_raw = Builder.as_raw b tv in
    let ty_expr_layout = Static_lift.type_expr_layout static_lift in
    Builder.copy_layout b ty_expr_layout ~src:tv_raw ~dst;
    Ok ()
  | Layout_size_of ->
    (match intrinsic_info with
     | Some (Compiled.Intrinsic_info.Size_of bytes) ->
       let v = Builder.const_int b bytes in
       Builder.store b ~ptr:dst ~offset:0 ~value:v I64;
       Ok ()
     | Some (Array _ | Run _ | Erase _ | Static_buf _ | Cell _) | None ->
       Or_error.error_s
         [%message
           "Core_ir.Lower: missing Size_of info for intrinsic"
             (intrinsic : Intrinsic.t)])
  | Type_ref_name | Constructor_ref_name | Field_ref_name | Value_ref_name ->
    let ref_blk = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
    let ref_raw = Builder.as_raw b ref_blk in
    let str = Builder.load b ~ptr:ref_raw ~offset:0 (Ptr Gc) in
    Builder.store b ~ptr:dst ~offset:0 ~value:str (Ptr Gc);
    Ok ()
  | Type_ref_path ->
    let ref_blk = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
    let ref_raw = Builder.as_raw b ref_blk in
    let path_box = Builder.load b ~ptr:ref_raw ~offset:8 (Ptr Gc) in
    let is_null = Builder.icmp b Eq path_box (Builder.null_ptr b Gc) in
    let err_bb, _ = Builder.new_block b () in
    let ok_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = is_null
         ; then_ = err_bb
         ; then_args = []
         ; else_ = ok_bb
         ; else_args = []
         });
    Builder.switch_to b err_bb;
    let loc_cstr = Prog_ctx.intern_cstr ctx.prog loc in
    let msg_cstr =
      Prog_ctx.intern_cstr
        ctx.prog
        "Stag.Type_ref.path: local or package type has no global path"
    in
    let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
    let msg_ptr = Builder.emit_val b (Ptr Raw) (Static_addr msg_cstr) in
    Builder.emit_void
      b
      (Runtime_call { fn = Runtime_error; args = [ loc_ptr; msg_ptr ] });
    Builder.terminate b Unreachable;
    Builder.switch_to b ok_bb;
    let box_raw = Builder.as_raw b path_box in
    let path_layout = Static_lift.type_ref_path_layout static_lift in
    Builder.copy_layout b path_layout ~src:box_raw ~dst;
    Ok ()
  | Type_decl ->
    let loc_cstr = Prog_ctx.intern_cstr ctx.prog loc in
    let msg_cstr =
      Prog_ctx.intern_cstr
        ctx.prog
        "Stag.Type.decl is only available at compile time"
    in
    let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
    let msg_ptr = Builder.emit_val b (Ptr Raw) (Static_addr msg_cstr) in
    Builder.emit_void
      b
      (Runtime_call { fn = Runtime_error; args = [ loc_ptr; msg_ptr ] });
    Builder.terminate b Unreachable;
    Ok ()
  | Run ->
    (match ctx.prog.runtime_codegen, intrinsic_info with
     | None, _ ->
       Or_error.error_string
         (sprintf
            "%sStag.Code.run can't be compiled without run-time code \
             generation (the (runtime_codegen) stanza field, or stag compile \
             -runtime-codegen)"
            (if String.is_empty loc then "" else loc ^ ": "))
     | ( Some _
       , (None | Some (Array _ | Erase _ | Static_buf _ | Cell _ | Size_of _)) )
       ->
       Or_error.error_s
         [%message "Core_ir.Lower: Stag.Code.run without its result type"]
     | Some { program; lib }, Some (Run { result_ty }) ->
       (* The code's typed AST is serialized and compiled to a function writing
          its result to [dst]. *)
       let ast_off = Builder.alloc_frame_ptr b in
       let ast_slot = Builder.frame_slot_addr b ast_off in
       let code_ptr = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
       let raw_static sid = Builder.emit_val b (Ptr Raw) (Static_addr sid) in
       let loc_ptr = raw_static (Prog_ctx.intern_cstr ctx.prog loc) in
       let caps =
         Builder.emit_val
           b
           (Ptr Gc)
           (Runtime_call
              { fn = Code_erase_run; args = [ code_ptr; loc_ptr; ast_slot ] })
       in
       let caps_off = Builder.alloc_frame_ptr b in
       Builder.store_frame_ptr b caps_off caps;
       let site = Prog_ctx.intern_run_site ctx.prog result_ty in
       (* The runtime calls the compiled entry itself, so no C function pointer
          flows into Stag code (whose indirect calls are [tailcc]). *)
       Builder.emit_void
         b
         (Runtime_call
            { fn = Jit_run
            ; args =
                [ raw_static (Prog_ctx.intern_cstr ctx.prog program)
                ; raw_static (Prog_ctx.intern_cstr ctx.prog lib)
                ; Builder.const_int b site
                ; Builder.load_frame_ptr b ast_off
                ; Builder.load_frame_ptr b caps_off
                ; dst
                ]
            });
       Ok ())
  | Erase ->
    let%map layout_desc_sid, layout_desc_len, layout_static_ptrs_sid =
      Static_lift.emit_erase_layout_desc static_lift
    in
    let inner_ty, caller_vp =
      match intrinsic_info with
      | Some (Compiled.Intrinsic_info.Erase { inner_ty; caller_viewpoint }) ->
        inner_ty, caller_viewpoint
      | Some (Array _ | Run _ | Static_buf _ | Cell _ | Size_of _) | None ->
        None, None
    in
    let seal_table_sid, caller_vp_id =
      Prog_ctx.reserve_seal_table ctx.prog caller_vp
    in
    let root_ty_id = Prog_ctx.intern_sealed_ty ctx.prog inner_ty in
    let seal_table_ptr =
      Builder.emit_val b (Ptr Gc) (Static_addr seal_table_sid)
    in
    let code_ptr = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
    let desc_ptr = Builder.emit_val b (Ptr Gc) (Static_addr layout_desc_sid) in
    let desc_len_v = Builder.const_int b layout_desc_len in
    let lsp_ptr =
      Builder.emit_val b (Ptr Gc) (Static_addr layout_static_ptrs_sid)
    in
    let loc_cstr = Prog_ctx.intern_cstr ctx.prog loc in
    let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
    Builder.emit_void
      b
      (Runtime_call
         { fn = Code_erase
         ; args =
             [ code_ptr
             ; desc_ptr
             ; desc_len_v
             ; lsp_ptr
             ; loc_ptr
             ; dst
             ; seal_table_ptr
             ; Builder.const_int b caller_vp_id
             ; Builder.const_int b root_ty_id
             ]
         })
  | Raise ->
    let exn = Builder.load b ~ptr:args.(0).addr ~offset:0 (Ptr Gc) in
    Builder.terminate b (Raise exn);
    Ok ()
  | Exit ->
    let code = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    Builder.emit_void b (Runtime_call { fn = Exit; args = [ code ] });
    Builder.terminate b Unreachable;
    Ok ()
  | Ptr_make | Box_make ->
    let a = args.(0) in
    let blk = Fn_ctx.alloc_layout_block ctx ~placement a.layout in
    Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
    let blk_raw = Builder.as_raw b blk in
    Builder.copy_layout b a.layout ~src:a.addr ~dst:blk_raw;
    Ok ()
  | Assume_global | Transmute ->
    let a = args.(0) in
    Builder.copy_layout b a.layout ~src:a.addr ~dst;
    Ok ()
  | Opaque_identity ->
    let a = args.(0) in
    Builder.copy_layout b a.layout ~src:a.addr ~dst;
    opaque_layout b a.layout ~dst;
    Ok ()
  | Array_length ->
    Lower_array.lower_length ctx ~arr:args.(0).addr ~dst;
    Ok ()
  | Array_capacity ->
    Lower_array.lower_capacity ctx ~arr:args.(0).addr ~dst;
    Ok ()
  | Array_get ->
    let%map info = require_array_info () in
    Lower_array.lower_get
      ctx
      ~elem_layout:info.elem_layout
      ~arr:args.(0).addr
      ~idx:args.(1).addr
      ~dst
  | Array_set ->
    let%map info = require_array_info () in
    Lower_array.lower_set
      ctx
      ~elem_layout:info.elem_layout
      ~arr:args.(0).addr
      ~idx:args.(1).addr
      ~value:args.(2).addr
  | Array_make ->
    let%map info = require_array_info () in
    Lower_array.lower_make
      ctx
      ~placement
      ~elem_layout:info.elem_layout
      ~len:args.(0).addr
      ~value:args.(1).addr
      ~dst
  | Array_push ->
    let%map info = require_array_info () in
    Lower_array.lower_push
      ctx
      ~elem_layout:info.elem_layout
      ~arr:args.(0).addr
      ~value:args.(1).addr
  | Array_pop ->
    let%bind info = require_array_info () in
    let%bind pop_plan =
      match info.pop_plan with
      | Some p -> Ok p
      | None ->
        Or_error.error_s [%message "Core_ir.Lower: Array_pop missing pop_plan"]
    in
    Lower_array.lower_pop
      ctx
      ~elem_layout:info.elem_layout
      ~pop_plan
      ~arr:args.(0).addr
      ~dst
  | Array_clear ->
    let%map info = require_array_info () in
    Lower_array.lower_clear ctx ~elem_layout:info.elem_layout ~arr:args.(0).addr
  | Array_copy ->
    let%map info = require_array_info () in
    Lower_array.lower_copy
      ctx
      ~placement
      ~elem_layout:info.elem_layout
      ~arr:args.(0).addr
      ~dst
  | Int_lsl | Int_lsr | Int_asr | Int_udiv | Int_urem | Int_sdiv | Int_srem ->
    let op : Instr.Binop.t =
      match intrinsic with
      | Int_lsl -> Shl
      | Int_lsr -> Lshr
      | Int_asr -> Ashr
      | Int_udiv -> Udiv
      | Int_urem -> Urem
      | Int_sdiv -> Sdiv
      | Int_srem -> Srem
      | _ -> assert false
    in
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.binop b I64 op a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I64;
    Ok ()
  | Raw_ptr_of_int | Raw_ptr_to_int ->
    let v = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    Builder.store b ~ptr:dst ~offset:0 ~value:v I64;
    Ok ()
  | Raw_ptr_is_null ->
    let v = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let r = Builder.icmp b Eq v (Builder.const_i64 b 0L) in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I8;
    Ok ()
  | Raw_ptr_equal ->
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.icmp b Eq a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I8;
    Ok ()
  | Raw_ptr_lt ->
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.icmp b Ult a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I8;
    Ok ()
  | Raw_ptr_le ->
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.icmp b Ule a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I8;
    Ok ()
  | Raw_ptr_add ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let added = Builder.ptr_add b Raw base_p off in
    let r = Builder.emit_val b I64 (Ptr_to_int added) in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I64;
    Ok ()
  | Raw_ptr_sub ->
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.binop b I64 Sub a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I64;
    Ok ()
  | Offset_compose ->
    let a = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let c = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let r = Builder.binop b I64 Add a c in
    Builder.store b ~ptr:dst ~offset:0 ~value:r I64;
    Ok ()
  | Raw_ptr_load_u8 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v8 = Builder.load b ~ptr:addr ~offset:0 I8 in
    let v64 = Builder.emit_val b I64 (Zext { value = v8; to_ = I64 }) in
    Builder.store b ~ptr:dst ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_store_u8 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let v64 = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v8 = Builder.emit_val b I8 (Trunc { value = v64; to_ = I8 }) in
    Builder.store b ~ptr:addr ~offset:0 ~value:v8 I8;
    Ok ()
  | Raw_ptr_load_u16 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v16 = Builder.load b ~ptr:addr ~offset:0 I16 in
    let v64 = Builder.emit_val b I64 (Zext { value = v16; to_ = I64 }) in
    Builder.store b ~ptr:dst ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_store_u16 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let v64 = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v16 = Builder.emit_val b I16 (Trunc { value = v64; to_ = I16 }) in
    Builder.store b ~ptr:addr ~offset:0 ~value:v16 I16;
    Ok ()
  | Raw_ptr_load_u32 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v32 = Builder.load b ~ptr:addr ~offset:0 I32 in
    let v64 = Builder.emit_val b I64 (Zext { value = v32; to_ = I64 }) in
    Builder.store b ~ptr:dst ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_store_u32 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let v64 = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v32 = Builder.emit_val b I32 (Trunc { value = v64; to_ = I32 }) in
    Builder.store b ~ptr:addr ~offset:0 ~value:v32 I32;
    Ok ()
  | Raw_ptr_load_i64 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let v64 = Builder.load b ~ptr:addr ~offset:0 I64 in
    Builder.store b ~ptr:dst ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_store_i64 ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let v64 = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    Builder.store b ~ptr:addr ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_load_ptr ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let p = Builder.load b ~ptr:addr ~offset:0 (Ptr Raw) in
    let v64 = Builder.emit_val b I64 (Ptr_to_int p) in
    Builder.store b ~ptr:dst ~offset:0 ~value:v64 I64;
    Ok ()
  | Raw_ptr_store_ptr ->
    let base_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let off = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let val_i = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let base_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = base_i; addr_space = Raw })
    in
    let addr = Builder.ptr_add b Raw base_p off in
    let val_p =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = val_i; addr_space = Raw })
    in
    Builder.store b ~ptr:addr ~offset:0 ~value:val_p (Ptr Raw);
    Ok ()
  | Raw_ptr_memcpy ->
    let dst_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let src_i = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let n = Builder.load b ~ptr:args.(2).addr ~offset:0 I64 in
    let dst =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = dst_i; addr_space = Raw })
    in
    let src =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = src_i; addr_space = Raw })
    in
    Builder.emit_void b (Memcpy { dst; src; bytes = n });
    Ok ()
  | Raw_ptr_memzero ->
    let dst_i = Builder.load b ~ptr:args.(0).addr ~offset:0 I64 in
    let n = Builder.load b ~ptr:args.(1).addr ~offset:0 I64 in
    let dst =
      Builder.emit_val
        b
        (Ptr Raw)
        (Int_to_ptr { value = dst_i; addr_space = Raw })
    in
    Builder.emit_void b (Memzero { dst; bytes = n });
    Ok ()
  | Raw_ptr_static_buf ->
    Or_error.error_string
      "Unsafe.Raw_ptr.static_buf must be called directly with a compile-time \
       constant non-negative integer size"
  | Coroutine_resume ->
    Or_error.error_string
      "Intrinsic.coroutine_resume must be applied to a frame and its argument"
;;

let add_calling_conv_params b layout =
  match Calling_conv.classify layout with
  | Unit -> `Unit
  | Scalar ty -> `Scalar (Builder.add_param b ty, ty)
  | Ptr -> `Ptr (Builder.add_param b (Ptr Gc))
  | Indirect -> `Indirect (Builder.add_param b (Ptr Raw))
;;

let materialize_arg_to_loc b layout param =
  match param with
  | `Unit -> { Lower_prim.Arg_loc.layout; addr = Builder.null_ptr b Raw }
  | `Scalar (v, ty) ->
    let slot = Builder.alloc_scalar_slot b ~bytes:8 ~align:8 in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:v ty;
    { Lower_prim.Arg_loc.layout; addr }
  | `Ptr v ->
    let off = Builder.alloc_frame_ptr b in
    Builder.store_frame_ptr b off v;
    let addr = Builder.frame_slot_addr b off in
    { Lower_prim.Arg_loc.layout; addr }
  | `Indirect addr -> { Lower_prim.Arg_loc.layout; addr }
;;

let make_simple_fn_ctx ~prog ~b ~ret_layout ~ret_out ~alloc_ret_dst : Fn_ctx.t =
  let ret_dst_base : Slot_base.t =
    if not alloc_ret_dst
    then None_
    else (
      match Calling_conv.classify ret_layout with
      | Unit | Indirect -> None_
      | Scalar _ -> Scalar (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
      | Ptr -> Frame (Builder.alloc_frame_ptr b))
  in
  { Fn_ctx.prog
  ; b
  ; current_eval_fn = None
  ; loop_header = None
  ; frame_base = None_
  ; frame_has_ptrs = false
  ; env_base = None_
  ; env_layout = Eval_slot.unit_layout
  ; param_slots = [||]
  ; fn_region_slot = None
  ; inner_regions = ref []
  ; machine_blocks = ref [||]
  ; ret_layout
  ; ret_out
  ; ret_dst_base
  ; opaque_constants = false
  ; owner_cell = None
  }
;;

(* The owner of the run object whose cell is [cell] ([Lower.Jit]). *)
let load_owner b cell =
  let addr = Builder.emit_val b (Ptr Raw) (Global_addr cell) in
  Builder.load b ~ptr:addr ~offset:0 (Ptr Gc)
;;

(* Holds the owner of the run object for as long as the frame runs: first thing,
   before anything can allocate. *)
let hold_owner b cell =
  let off = Builder.alloc_frame_ptr b in
  Builder.store_frame_ptr b off (load_owner b cell)
;;

let owner_words (info : Fn_info.t) =
  if Option.is_some info.owner_cell then 1 else 0
;;

(* Stores the owner of [info]'s run object, if any, in the word after the
   payload of a callable block of [size_words] words without it. *)
let store_owner b (info : Fn_info.t) ~blk_raw ~size_words =
  Option.iter info.owner_cell ~f:(fun cell ->
    Builder.store
      b
      ~ptr:blk_raw
      ~offset:(size_words * 8)
      ~value:(load_owner b cell)
      (Ptr Gc))
;;

let callable_block_header prog b ~payload_words ~payload_bitmap ~owner_words =
  let shifted = Bitmap.shift payload_bitmap ~words:1 in
  let ptr_bitmap =
    if owner_words > 0
    then Bitmap.union shifted (Bitmap.single (1 + payload_words))
    else shifted
  in
  emit_fixed_header
    prog
    b
    ~bytes:((1 + payload_words + owner_words) * 8)
    ~ptr_bitmap
;;

let alloc_checked_for_ds_ptrs
  ?(on_region_fallback = fun () -> ())
  (b : Builder.t)
  ~(placement : Compiled.Placement.t)
  ~hdr
  ~(ptr_bitmaps : (Vreg.t * Bitmap.t) list)
  : Vreg.t
  =
  let checks =
    List.concat_map ptr_bitmaps ~f:(fun (base, bm) ->
      Bitmap.to_word_indices bm |> List.map ~f:(fun w -> base, w * 8))
  in
  match placement with
  | Region | Caller_region ->
    Builder.emit_val b (Ptr Gc) (Region_alloc { header = hdr })
  | Heap ->
    if List.is_empty checks
    then Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr })
    else (
      let region_bb, _ = Builder.new_block b () in
      let heap_bb, _ = Builder.new_block b () in
      let done_bb, done_params = Builder.new_block b ~params:[ Ptr Gc ] () in
      let result = List.hd_exn done_params in
      let zero = Builder.const_i8 b 0 in
      let rec emit_checks = function
        | [] -> Builder.terminate b (Jump { target = heap_bb; args = [] })
        | (base, off) :: rest ->
          let p = Builder.load b ~ptr:base ~offset:off (Ptr Gc) in
          let in_ds =
            Builder.emit_val
              b
              I8
              (Runtime_call { fn = Data_stack_contains; args = [ p ] })
          in
          let is_ds = Builder.icmp b Ne in_ds zero in
          let next_bb =
            if List.is_empty rest
            then heap_bb
            else (
              let bb, _ = Builder.new_block b () in
              bb)
          in
          Builder.terminate
            b
            (Branch
               { cond = is_ds
               ; then_ = region_bb
               ; then_args = []
               ; else_ = next_bb
               ; else_args = []
               });
          if not (List.is_empty rest)
          then (
            Builder.switch_to b next_bb;
            emit_checks rest)
      in
      emit_checks checks;
      Builder.switch_to b region_bb;
      on_region_fallback ();
      let reg_blk =
        Builder.emit_val b (Ptr Gc) (Region_alloc { header = hdr })
      in
      Builder.terminate b (Jump { target = done_bb; args = [ reg_blk ] });
      Builder.switch_to b heap_bb;
      let gc_blk = Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr }) in
      Builder.terminate b (Jump { target = done_bb; args = [ gc_blk ] });
      Builder.switch_to b done_bb;
      result)
;;

let build_callable_apply_chain
  (prog : Prog_ctx.t)
  ~name_prefix
  ~(param_layouts : Layout.t array)
  ~(result_layout : Layout.t)
  ~emit_saturated
  : (Fn_id.t array * Static_id.t) Or_error.t
  =
  let arity = Array.length param_layouts in
  let apply_ids = Array.init arity ~f:(fun _ -> Prog_ctx.reserve_fn_id prog) in
  let static_closure =
    Prog_ctx.add_static_scanned
      prog
      ~words:[| Static_data.Word.Fn_addr apply_ids.(0) |]
      ~ptr_bitmap:Bitmap.empty
  in
  let%map () =
    Array.foldi apply_ids ~init:(Ok ()) ~f:(fun k acc fid ->
      let%bind () = acc in
      let is_last = k = arity - 1 in
      let step_ret_layout =
        if is_last then result_layout else Eval_slot.ptr_layout
      in
      let ret = Calling_conv.ret_ty step_ret_layout in
      let b =
        Builder.create ~id:fid ~name:(sprintf "%s_apply_%d" name_prefix k) ~ret
      in
      let env_param = Builder.add_param b (Ptr Gc) in
      let arg_param = add_calling_conv_params b param_layouts.(k) in
      let ret_out =
        match Calling_conv.classify step_ret_layout with
        | Indirect -> Some (Builder.add_param b (Ptr Raw))
        | Unit | Scalar _ | Ptr -> None
      in
      let entry, _ = Builder.new_block b () in
      Builder.switch_to b entry;
      let env_off = Builder.alloc_frame_ptr b in
      Builder.store_frame_ptr b env_off env_param;
      let arg_loc = materialize_arg_to_loc b param_layouts.(k) arg_param in
      if not is_last
      then (
        let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
        let _, prev_slots, prev_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout prev_layouts
        in
        let next_layouts = Array.sub param_layouts ~pos:0 ~len:(k + 1) in
        let _, next_slots, next_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout next_layouts
        in
        let next_words = Frame_layout.size_words next_frame in
        let hdr =
          callable_block_header
            prog
            b
            ~payload_words:next_words
            ~payload_bitmap:next_frame.ptr_bitmap
            ~owner_words:0
        in
        let ptr_bitmaps =
          let prev_bms =
            if k > 0 && not (Bitmap.is_empty prev_frame.ptr_bitmap)
            then (
              let prev_env = Builder.load_frame_ptr b env_off in
              let prev_raw = Builder.as_raw b prev_env in
              let src_base = Builder.ptr_add_const b Raw prev_raw 8 in
              [ src_base, prev_frame.ptr_bitmap ])
            else []
          in
          let arg_bms =
            if Layout.has_ptrs arg_loc.layout
            then [ arg_loc.addr, Layout.ptr_bitmap arg_loc.layout ]
            else []
          in
          prev_bms @ arg_bms
        in
        let blk =
          alloc_checked_for_ds_ptrs b ~placement:Heap ~hdr ~ptr_bitmaps
        in
        let blk_raw = Builder.as_raw b blk in
        let next_fn_ptr =
          Builder.emit_val b (Ptr Raw) (Fn_addr apply_ids.(k + 1))
        in
        Builder.store b ~ptr:blk_raw ~offset:0 ~value:next_fn_ptr (Ptr Raw);
        let dst_base = Builder.ptr_add_const b Raw blk_raw 8 in
        if k > 0
        then (
          let prev_env = Builder.load_frame_ptr b env_off in
          let prev_raw = Builder.as_raw b prev_env in
          let src_base = Builder.ptr_add_const b Raw prev_raw 8 in
          for i = 0 to k - 1 do
            let ps = prev_slots.(i) in
            let ns = next_slots.(i) in
            Builder.copy_layout
              b
              ps.layout
              ~src:(Builder.ptr_add_const b Raw src_base ps.offset)
              ~dst:(Builder.ptr_add_const b Raw dst_base ns.offset)
          done);
        let last_slot = next_slots.(k) in
        Builder.copy_layout
          b
          arg_loc.layout
          ~src:arg_loc.addr
          ~dst:(Builder.ptr_add_const b Raw dst_base last_slot.offset);
        Builder.terminate b (Return (Some blk));
        Prog_ctx.define_fn prog (Builder.finalize b ~entry);
        Ok ())
      else (
        let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
        let _, prev_slots, _prev_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout prev_layouts
        in
        let prev_env = Builder.load_frame_ptr b env_off in
        let prev_raw = Builder.as_raw b prev_env in
        let prev_base = Builder.ptr_add_const b Raw prev_raw 8 in
        let all_args =
          Array.init arity ~f:(fun i ->
            if i < k
            then (
              let ps = prev_slots.(i) in
              let dst =
                if Layout.bytes ps.layout = 0
                then Builder.null_ptr b Raw
                else if Layout.has_ptrs ps.layout
                then (
                  let off = Builder.alloc_frame_layout b ps.layout in
                  Builder.frame_slot_addr b off)
                else (
                  let slot =
                    Builder.alloc_scalar_slot
                      b
                      ~bytes:(round_up_word (Layout.bytes ps.layout))
                      ~align:(Int.max 8 (Layout.align ps.layout))
                  in
                  Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot))
              in
              Builder.copy_layout
                b
                ps.layout
                ~src:(Builder.ptr_add_const b Raw prev_base ps.offset)
                ~dst;
              { Lower_prim.Arg_loc.layout = ps.layout; addr = dst })
            else arg_loc)
        in
        let fn_ctx =
          make_simple_fn_ctx
            ~prog
            ~b
            ~ret_layout:result_layout
            ~ret_out
            ~alloc_ret_dst:true
        in
        let dst = Fn_ctx.ret_dst fn_ctx in
        let%map () = emit_saturated fn_ctx ~args:all_args ~dst in
        if not (Builder.is_terminated b)
        then Fn_ctx.emit_return_from_dst fn_ctx ~dst;
        Prog_ctx.define_fn prog (Builder.finalize b ~entry)))
  in
  apply_ids, static_closure
;;

let get_prim_apply_chain (prog : Prog_ctx.t) prim =
  let key = Prim.kind prim in
  match Hashtbl.find prog.prim_apply_memo key with
  | Some v -> Ok v
  | None ->
    let param_layouts = Lower_prim.prim_param_layouts prim in
    let result_layout = Lower_prim.prim_result_layout prim in
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "prim_%s" (Prim.name prim))
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst ->
          Lower_prim.lower_prim ctx prim ~args ~dst;
          Ok ())
    in
    Hashtbl.set prog.prim_apply_memo ~key ~data:res;
    res
;;

(* [loc] is where the intrinsic is referred to, if known: only those whose
   lowering reports it get a chain per [loc]. *)
let get_intrinsic_apply_chain
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~loc
  ~(intrinsic : Intrinsic.t)
  ~intrinsic_info
  ~param_layouts
  ~result_layout
  ~placement
  =
  let loc =
    match intrinsic with
    | Run | Type_decl | Erase ->
      Option.value_map loc ~default:"" ~f:Loc.to_string
    | _ -> ""
  in
  let key =
    { Intrinsic_apply_key.intrinsic
    ; loc
    ; intrinsic_info
    ; param_layouts = Array.to_list param_layouts
    ; result_layout
    ; placement
    }
  in
  match Hashtbl.find prog.intrinsic_apply_memo key with
  | Some v -> Ok v
  | None ->
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "intrinsic_%s" (Intrinsic.public_name intrinsic))
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst ->
          lower_intrinsic_saturated
            ctx
            ~static_lift
            ~loc
            ~intrinsic
            ~args
            ~intrinsic_info
            ~placement
            ~dst)
    in
    Hashtbl.set prog.intrinsic_apply_memo ~key ~data:res;
    res
;;

let get_extern_apply_chain (prog : Prog_ctx.t) ~symbol ~signature =
  let key = { Extern_key.symbol; signature } in
  match Hashtbl.find prog.extern_apply_memo key with
  | Some v -> Ok v
  | None ->
    let param_layouts = Lower_prim.extern_param_layouts signature in
    let result_layout = Lower_prim.extern_result_layout signature in
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "extern_%s" symbol)
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst ->
          Lower_prim.lower_extern_call ctx ~symbol ~signature ~args ~dst;
          Ok ())
    in
    Hashtbl.set prog.extern_apply_memo ~key ~data:res;
    res
;;

let alloc_partial_block_from_slots
  (ctx : Fn_ctx.t)
  ~apply_fn_id
  ~placement
  ~(arg_slots : Eval_slot.t array)
  ~dst
  =
  let b = ctx.b in
  let arg_layouts =
    Array.map arg_slots ~f:(fun (s : Eval_slot.t) -> s.layout)
  in
  let _, dst_slots, payload_frame =
    partial_payload_layout ~env_layout:Eval_slot.unit_layout arg_layouts
  in
  let payload_words = Frame_layout.size_words payload_frame in
  let hdr =
    callable_block_header
      ctx.prog
      b
      ~payload_words
      ~payload_bitmap:payload_frame.ptr_bitmap
      ~owner_words:0
  in
  let blk = Fn_ctx.alloc_with_header ctx ~placement hdr in
  Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
  let blk_raw = Builder.as_raw b blk in
  let fn_ptr = Builder.emit_val b (Ptr Raw) (Fn_addr apply_fn_id) in
  Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
  let dst_base = Builder.ptr_add_const b Raw blk_raw 8 in
  Array.iteri arg_slots ~f:(fun i src_slot ->
    let ds = dst_slots.(i) in
    Builder.copy_layout
      b
      src_slot.layout
      ~src:(Fn_ctx.slot_addr ctx src_slot)
      ~dst:(Builder.ptr_add_const b Raw dst_base ds.offset))
;;

let ensure_global_initialized (ctx : Fn_ctx.t) ~state_g ~init_fn ~force_fn ~loc =
  let b = ctx.b in
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_addr state_g) in
  let state = Builder.load b ~ptr:state_addr ~offset:0 I8 in
  let is_ready =
    Builder.icmp b Eq state (Builder.const_i8 b Global_init_state.evaluated)
  in
  let slow_bb, _ = Builder.new_block b () in
  let ready_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = is_ready
       ; then_ = ready_bb
       ; then_args = []
       ; else_ = slow_bb
       ; else_args = []
       });
  Builder.switch_to b slow_bb;
  (match force_fn with
   | Some callee ->
     let loc_str = if Loc.equal loc Loc.none then "" else Loc.to_string loc in
     let loc_ptr =
       Builder.emit_val
         b
         (Ptr Raw)
         (Static_addr (Prog_ctx.intern_cstr ctx.prog loc_str))
     in
     Builder.emit_void
       b
       (Direct_call { callee; args = [ Builder.const_i8 b 1; loc_ptr ] })
   | None -> Builder.emit_void b (Direct_call { callee = init_fn; args = [] }));
  Builder.terminate b (Jump { target = ready_bb; args = [] });
  Builder.switch_to b ready_bb
;;

let materialize_self_closure (ctx : Fn_ctx.t) ~placement ~dst =
  let b = ctx.b in
  let eval_fn_id = Option.value_exn ctx.current_eval_fn in
  let info = Hashtbl.find_exn ctx.prog.eval_fn_map eval_fn_id in
  match info.static_closure with
  | Some sid ->
    let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
    Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc)
  | None ->
    let env_words = round_up_word (Layout.bytes ctx.env_layout) / 8 in
    let env_bm = Layout.ptr_bitmap ctx.env_layout in
    let hdr =
      callable_block_header
        ctx.prog
        b
        ~payload_words:env_words
        ~payload_bitmap:env_bm
        ~owner_words:(owner_words info)
    in
    let ptr_bitmaps =
      if Layout.has_ptrs ctx.env_layout
      then [ Fn_ctx.env_addr ctx, env_bm ]
      else []
    in
    let blk =
      alloc_checked_for_ds_ptrs
        b
        ~placement
        ~hdr
        ~ptr_bitmaps
        ~on_region_fallback:(fun () -> Fn_ctx.detach_regions ctx)
    in
    Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
    let blk_raw = Builder.as_raw b blk in
    store_owner b info ~blk_raw ~size_words:(1 + env_words);
    let fn_ptr = Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(0)) in
    Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
    let dst_env = Builder.ptr_add_const b Raw blk_raw 8 in
    Builder.copy_layout b ctx.env_layout ~src:(Fn_ctx.env_addr ctx) ~dst:dst_env
;;

let lower_expr
  (ctx : Fn_ctx.t)
  ~(static_lift : Static_lift.t)
  (expr : Compiled.Expr.t)
  ~tail
  ~dst_layout
  ~dst
  : unit Or_error.t
  =
  let rec lower_expr
    (ctx : Fn_ctx.t)
    (expr : Compiled.Expr.t)
    ~tail
    ~dst_layout
    ~dst
    : unit Or_error.t
    =
    let b = ctx.b in
    if Builder.is_terminated b
    then Ok ()
    else (
      let if_live f = if Builder.is_terminated b then Ok () else f () in
      let lower_into_slot sub (slot : Eval_slot.t) =
        if_live (fun () ->
          lower_expr
            ctx
            sub
            ~tail:false
            ~dst_layout:slot.layout
            ~dst:(Fn_ctx.slot_addr ctx slot))
      in
      let lower_args args slots =
        Array.foldi args ~init:(Ok ()) ~f:(fun i acc arg ->
          let%bind () = acc in
          lower_into_slot arg slots.(i))
      in
      match expr with
      | Lit lit ->
        (match lit with
         | Unit -> ()
         | Int n ->
           Builder.store b ~ptr:dst ~offset:0 ~value:(Builder.const_i64 b n) I64
         | Bool bv ->
           Builder.store
             b
             ~ptr:dst
             ~offset:0
             ~value:(Builder.const_i8 b (if bv then 1 else 0))
             I8
         | Char c ->
           Builder.store
             b
             ~ptr:dst
             ~offset:0
             ~value:(Builder.const_i8 b (Char.to_int c))
             I8
         | String s ->
           let sid = Prog_ctx.intern_bytes ctx.prog s in
           let ptr = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst ~offset:0 ~value:ptr (Ptr Gc));
        if ctx.opaque_constants
        then (
          match lit with
          | Unit -> ()
          | Int _ | Bool _ | Char _ | String _ ->
            Builder.emit_void b (Opaque dst));
        Ok ()
      | Local slot ->
        Builder.copy_layout b slot.layout ~src:(Fn_ctx.slot_addr ctx slot) ~dst;
        Ok ()
      | Capture place ->
        let src =
          Builder.ptr_add_const b Raw (Fn_ctx.env_addr ctx) place.offset
        in
        Builder.copy_layout b place.layout ~src ~dst;
        Ok ()
      | Self_closure ->
        materialize_self_closure ctx ~placement:Heap ~dst;
        Ok ()
      | Global { id; loc } ->
        (match Hashtbl.find_exn ctx.prog.eval_global_map id with
         | Static_fn (Some sid) ->
           let ptr = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst ~offset:0 ~value:ptr (Ptr Gc);
           Ok ()
         | Static_fn None ->
           Or_error.error_s
             [%message
               "Core_ir.Lower: function closure was elided in freestanding mode"
                 (id : Compiled.Global_id.t)]
         | Const_scalar { data_g; layout } ->
           let src =
             if Layout.bytes layout = 0
             then Builder.null_ptr b Raw
             else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
           in
           Builder.copy_layout b layout ~src ~dst;
           if ctx.opaque_constants then opaque_layout b layout ~dst;
           Ok ()
         | Value { data_g; state_g; init_fn; force_fn; layout } ->
           ensure_global_initialized ctx ~state_g ~init_fn ~force_fn ~loc;
           let src =
             if Layout.bytes layout = 0
             then Builder.null_ptr b Raw
             else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
           in
           Builder.copy_layout b layout ~src ~dst;
           if ctx.opaque_constants then opaque_layout b layout ~dst;
           Ok ()
         | Boxed_mut { data_g; state_g; init_fn; force_fn; content_layout } ->
           ensure_global_initialized
             ctx
             ~state_g
             ~init_fn
             ~force_fn:(Some force_fn)
             ~loc;
           let cell_slot = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
           let blk = Builder.load b ~ptr:cell_slot ~offset:0 (Ptr Gc) in
           let blk_raw = Builder.as_raw b blk in
           Builder.copy_layout b content_layout ~src:blk_raw ~dst;
           if ctx.opaque_constants then opaque_layout b content_layout ~dst;
           Ok ())
      | Free_var { name; loc } ->
        let loc_cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
        let msg_cstr =
          Prog_ctx.intern_cstr
            ctx.prog
            ("Free variable of code evaluated: " ^ name)
        in
        let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
        let msg_ptr = Builder.emit_val b (Ptr Raw) (Static_addr msg_cstr) in
        Builder.emit_void
          b
          (Runtime_call { fn = Runtime_error; args = [ loc_ptr; msg_ptr ] });
        Builder.terminate b Unreachable;
        Ok ()
      | Make_closure { fn; placement; env_layout; captures } ->
        let info = Hashtbl.find_exn ctx.prog.eval_fn_map fn in
        (match info.static_closure with
         | Some sid when Array.is_empty captures ->
           let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc);
           Ok ()
         | _ ->
           let env_words = round_up_word (Layout.bytes env_layout) / 8 in
           let env_bm = Layout.ptr_bitmap env_layout in
           let hdr =
             callable_block_header
               ctx.prog
               b
               ~payload_words:env_words
               ~payload_bitmap:env_bm
               ~owner_words:(owner_words info)
           in
           let ptr_bitmaps =
             if Layout.has_ptrs env_layout
             then
               Array.fold captures ~init:[] ~f:(fun acc cap ->
                 match cap.src with
                 | Local slot ->
                   let bm = Layout.ptr_bitmap cap.dst.layout in
                   if Bitmap.is_empty bm
                   then acc
                   else (Fn_ctx.slot_addr ctx slot, bm) :: acc
                 | Outer_capture place ->
                   let bm = Layout.ptr_bitmap cap.dst.layout in
                   if Bitmap.is_empty bm
                   then acc
                   else
                     ( Builder.ptr_add_const
                         b
                         Raw
                         (Fn_ctx.env_addr ctx)
                         place.offset
                     , bm )
                     :: acc
                 | Self_closure ->
                   if Layout.has_ptrs ctx.env_layout
                   then
                     (Fn_ctx.env_addr ctx, Layout.ptr_bitmap ctx.env_layout)
                     :: acc
                   else acc)
             else []
           in
           let blk =
             alloc_checked_for_ds_ptrs
               ~on_region_fallback:(fun () -> Fn_ctx.detach_regions ctx)
               b
               ~placement
               ~hdr
               ~ptr_bitmaps
           in
           Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
           let blk_raw = Builder.as_raw b blk in
           store_owner b info ~blk_raw ~size_words:(1 + env_words);
           let fn_ptr =
             Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(0))
           in
           Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
           let dst_env = ref (Builder.ptr_add_const b Raw blk_raw 8) in
           let has_self_capture =
             Array.exists captures ~f:(fun cap ->
               match cap.src with
               | Self_closure -> true
               | Local _ | Outer_capture _ -> false)
           in
           if has_self_capture && Layout.has_ptrs env_layout
           then
             Builder.zero_ptr_offsets
               b
               ~dst:!dst_env
               (Bitmap.to_word_indices env_bm |> List.map ~f:(fun w -> w * 8));
           Array.iter captures ~f:(fun cap ->
             let dst_c = Builder.ptr_add_const b Raw !dst_env cap.dst.offset in
             match cap.src with
             | Local slot ->
               Builder.copy_layout
                 b
                 cap.dst.layout
                 ~src:(Fn_ctx.slot_addr ctx slot)
                 ~dst:dst_c
             | Outer_capture place ->
               Builder.copy_layout
                 b
                 cap.dst.layout
                 ~src:
                   (Builder.ptr_add_const
                      b
                      Raw
                      (Fn_ctx.env_addr ctx)
                      place.offset)
                 ~dst:dst_c
             | Self_closure ->
               let tmp_off = Builder.alloc_frame_ptr b in
               let tmp_addr = Builder.frame_slot_addr b tmp_off in
               materialize_self_closure ctx ~placement ~dst:tmp_addr;
               let self_ptr = Builder.load_frame_ptr b tmp_off in
               Builder.store_frame_ptr b tmp_off (Builder.null_ptr b Gc);
               let blk2 = Builder.load b ~ptr:dst ~offset:0 (Ptr Gc) in
               let blk2_raw = Builder.as_raw b blk2 in
               dst_env := Builder.ptr_add_const b Raw blk2_raw 8;
               Builder.store
                 b
                 ~ptr:!dst_env
                 ~offset:cap.dst.offset
                 ~value:self_ptr
                 (Ptr Gc));
           Ok ())
      | Call_direct { fn; args; arg_slots; tail = call_tail; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let callee = Eval_lower.fn ctx.prog.eval_lower fn in
          let info = Hashtbl.find_exn ctx.prog.eval_fn_map fn in
          let is_tail = tail && call_tail in
          let is_self_tail =
            is_tail
            && Option.equal Compiled.Fn_id.equal ctx.current_eval_fn (Some fn)
            && Option.is_some ctx.loop_header
            && List.is_empty !(ctx.inner_regions)
          in
          if is_self_tail
          then (
            Array.iteri arg_slots ~f:(fun i src_slot ->
              let dst_slot = ctx.param_slots.(i) in
              Builder.copy_layout
                b
                dst_slot.layout
                ~src:(Fn_ctx.slot_addr ctx src_slot)
                ~dst:(Fn_ctx.slot_addr ctx dst_slot));
            if Option.is_some ctx.fn_region_slot
            then (
              Fn_ctx.exit_fn_region ctx;
              Fn_ctx.clear_dead_region_ptrs ctx);
            Builder.terminate
              b
              (Jump { target = Option.value_exn ctx.loop_header; args = [] });
            Ok ())
          else (
            let has_indirect_arg =
              Array.exists callee.params ~f:(fun (s : Eval_slot.t) ->
                Calling_conv.is_indirect s.layout)
            in
            let exit_before_call =
              is_tail && List.is_empty !(ctx.inner_regions)
            in
            let can_tail_call = exit_before_call && not has_indirect_arg in
            let call_args =
              (Array.to_list arg_slots
               |> List.concat_map ~f:(fun slot ->
                 Fn_ctx.emit_arg_values
                   ctx
                   slot.layout
                   ~src:(Fn_ctx.slot_addr ctx slot)))
              @
              match Calling_conv.classify callee.result_layout with
              | Indirect -> [ dst ]
              | Unit | Scalar _ | Ptr -> []
            in
            if exit_before_call
            then (
              Fn_ctx.exit_fn_region ctx;
              if Option.is_some ctx.fn_region_slot && not can_tail_call
              then Fn_ctx.clear_dead_region_ptrs ctx);
            if can_tail_call
            then (
              Builder.terminate
                b
                (Tail_call { callee = Direct info.direct_id; args = call_args });
              Ok ())
            else (
              let res =
                match Calling_conv.ret_ty callee.result_layout with
                | None ->
                  Builder.emit_void
                    b
                    (Direct_call { callee = info.direct_id; args = call_args });
                  None
                | Some ty ->
                  Some
                    (Builder.emit_val
                       b
                       ty
                       (Direct_call
                          { callee = info.direct_id; args = call_args }))
              in
              Fn_ctx.store_call_result ctx callee.result_layout ~result:res ~dst;
              Ok ())))
      | Call_indirect { fn; fn_slot; arg; arg_slot; tail = call_tail; loc = _ }
        ->
        let%bind () = lower_into_slot fn fn_slot in
        let%bind () = lower_into_slot arg arg_slot in
        if_live (fun () ->
          let closure_ptr =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx fn_slot)
              ~offset:0
              (Ptr Gc)
          in
          let fn_ptr =
            Builder.load
              b
              ~ptr:(Builder.as_raw b closure_ptr)
              ~offset:0
              (Ptr Raw)
          in
          let arg_vals =
            Fn_ctx.emit_arg_values
              ctx
              arg_slot.layout
              ~src:(Fn_ctx.slot_addr ctx arg_slot)
          in
          let ret_out_vals =
            match Calling_conv.classify dst_layout with
            | Indirect -> [ dst ]
            | Unit | Scalar _ | Ptr -> []
          in
          let all_args = (closure_ptr :: arg_vals) @ ret_out_vals in
          let ret_ty = Calling_conv.ret_ty dst_layout in
          let exit_before_call =
            tail && call_tail && List.is_empty !(ctx.inner_regions)
          in
          let can_tail_call =
            exit_before_call && not (Calling_conv.is_indirect arg_slot.layout)
          in
          if exit_before_call
          then (
            Fn_ctx.exit_fn_region ctx;
            if Option.is_some ctx.fn_region_slot && not can_tail_call
            then Fn_ctx.clear_dead_region_ptrs ctx);
          if can_tail_call
          then (
            Builder.terminate
              b
              (Tail_call
                 { callee = Indirect { fn_ptr; ret_ty }; args = all_args });
            Ok ())
          else (
            let res =
              match ret_ty with
              | None ->
                Builder.emit_void
                  b
                  (Indirect_call { fn_ptr; args = all_args; ret_ty = None });
                None
              | Some ty ->
                Some
                  (Builder.emit_val
                     b
                     ty
                     (Indirect_call { fn_ptr; args = all_args; ret_ty }))
            in
            Fn_ctx.store_call_result ctx dst_layout ~result:res ~dst;
            Ok ()))
      | Prim_op { op; args; arg_slots; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; addr = Fn_ctx.slot_addr ctx slot
              })
          in
          Lower_prim.lower_prim_op ctx op ~args:arg_locs ~dst;
          Ok ())
      | Prim_call { prim; args; arg_slots; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; addr = Fn_ctx.slot_addr ctx slot
              })
          in
          Lower_prim.lower_prim ctx prim ~args:arg_locs ~dst;
          Ok ())
      | Prim_val { prim; placement = _ } ->
        let%map _apply_ids, static_id = get_prim_apply_chain ctx.prog prim in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
        Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc)
      | Prim_partial { prim; args; arg_slots; placement; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let%map apply_ids, _static_id = get_prim_apply_chain ctx.prog prim in
          let k = Array.length arg_slots in
          alloc_partial_block_from_slots
            ctx
            ~apply_fn_id:apply_ids.(k)
            ~placement
            ~arg_slots
            ~dst)
      | Ptr_make
          { value; value_slot; content_layout; content_ty = _; placement }
      | Box_make
          { value; value_slot; content_layout; content_ty = _; placement } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          let blk = Fn_ctx.alloc_layout_block ctx ~placement content_layout in
          Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Builder.copy_layout
            b
            content_layout
            ~src:(Fn_ctx.slot_addr ctx value_slot)
            ~dst:blk_raw;
          Ok ())
      | Intrinsic_call
          { intrinsic = Raw_ptr_static_buf
          ; args = [| size_expr |]
          ; intrinsic_info = Some (Static_buf site)
          ; loc
          ; _
          } ->
        (match
           Const_scalar_eval.eval_const_int
             ~eval_lower:ctx.prog.eval_lower
             size_expr
         with
         | Some bytes when bytes >= 0 ->
           let sid = Prog_ctx.static_buf ctx.prog ~site ~bytes in
           let p = Builder.emit_val b (Ptr Raw) (Static_addr sid) in
           let v = Builder.emit_val b I64 (Ptr_to_int p) in
           Builder.store b ~ptr:dst ~offset:0 ~value:v I64;
           Ok ()
         | Some n ->
           Or_error.error_s
             [%message
               "Unsafe.Raw_ptr.static_buf requires a non-negative byte count"
                 ~loc:(Loc.to_string loc : string)
                 (n : int)]
         | None ->
           Or_error.error_s
             [%message
               "Unsafe.Raw_ptr.static_buf requires a compile-time constant \
                integer byte count"
                 ~loc:(Loc.to_string loc : string)])
      | Intrinsic_call
          { intrinsic; args; arg_slots; intrinsic_info; placement; loc } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; addr = Fn_ctx.slot_addr ctx slot
              })
          in
          lower_intrinsic_saturated
            ctx
            ~static_lift
            ~loc:(Loc.to_string loc)
            ~intrinsic
            ~args:arg_locs
            ~intrinsic_info
            ~placement
            ~dst)
      | Intrinsic_val
          { intrinsic
          ; intrinsic_info
          ; param_layouts
          ; result_layout
          ; placement = _
          ; loc
          } ->
        let%map _apply_ids, static_id =
          get_intrinsic_apply_chain
            ctx.prog
            ~static_lift
            ~loc:(Some loc)
            ~intrinsic
            ~intrinsic_info
            ~param_layouts
            ~result_layout
            ~placement:Heap
        in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
        Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc)
      | Intrinsic_partial
          { intrinsic
          ; args
          ; arg_slots
          ; intrinsic_info
          ; param_layouts
          ; result_layout
          ; placement
          ; loc
          } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let%map apply_ids, _static_id =
            get_intrinsic_apply_chain
              ctx.prog
              ~static_lift
              ~loc:(Some loc)
              ~intrinsic
              ~intrinsic_info
              ~param_layouts
              ~result_layout
              ~placement:Heap
          in
          let k = Array.length arg_slots in
          alloc_partial_block_from_slots
            ctx
            ~apply_fn_id:apply_ids.(k)
            ~placement
            ~arg_slots
            ~dst)
      | External_call { symbol; kind; args; arg_slots; loc = _ } ->
        (match kind with
         | Js _ ->
           Or_error.error_s
             [%message
               "Cannot compile JS external to native code" (symbol : string)]
         | C { signature; at_compile_time = _ } ->
           let%bind () = lower_args args arg_slots in
           if_live (fun () ->
             let arg_locs =
               Array.map arg_slots ~f:(fun slot ->
                 { Lower_prim.Arg_loc.layout = slot.layout
                 ; addr = Fn_ctx.slot_addr ctx slot
                 })
             in
             Lower_prim.lower_extern_call
               ctx
               ~symbol
               ~signature
               ~args:arg_locs
               ~dst;
             Ok ()))
      | External_val { symbol; kind; loc = _ } ->
        (match kind with
         | Js _ ->
           Or_error.error_s
             [%message
               "Cannot compile JS external to native code" (symbol : string)]
         | C { signature; at_compile_time = _ } ->
           let%map _apply_ids, static_id =
             get_extern_apply_chain ctx.prog ~symbol ~signature
           in
           let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
           Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc))
      | Tuple items | Record items ->
        Array.fold items ~init:(Ok ()) ~f:(fun acc (place, sub) ->
          let%bind () = acc in
          if_live (fun () ->
            lower_expr
              ctx
              sub
              ~tail:false
              ~dst_layout:place.layout
              ~dst:(Builder.ptr_add_const b Raw dst place.offset)))
      | Array { elem_layout; items; item_slots; placement; loc = _ } ->
        let%bind () = lower_args items item_slots in
        if_live (fun () ->
          Lower_array.lower_literal ctx ~elem_layout ~item_slots ~placement ~dst;
          Ok ())
      | Array_index { arr; arr_slot; idx; idx_slot; elem_layout; loc = _ } ->
        let%bind () = lower_into_slot arr arr_slot in
        let%bind () = lower_into_slot idx idx_slot in
        if_live (fun () ->
          Lower_array.lower_get
            ctx
            ~elem_layout
            ~arr:(Fn_ctx.slot_addr ctx arr_slot)
            ~idx:(Fn_ctx.slot_addr ctx idx_slot)
            ~dst;
          Ok ())
      | Element_addr { arr; arr_slot; idx; idx_slot; elem_layout; loc = _ } ->
        let%bind () = lower_into_slot arr arr_slot in
        let%bind () = lower_into_slot idx idx_slot in
        if_live (fun () ->
          Lower_array.lower_element_addr
            ctx
            ~elem_layout
            ~arr:(Fn_ctx.slot_addr ctx arr_slot)
            ~idx:(Fn_ctx.slot_addr ctx idx_slot)
            ~dst;
          Ok ())
      | Interior { base; base_slot; offset } ->
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx base_slot)
              ~offset:0
              (Ptr Gc)
          in
          Builder.store
            b
            ~ptr:dst
            ~offset:0
            ~value:(Builder.ptr_add_const b Gc blk offset)
            (Ptr Gc);
          Ok ())
      | Interior_at { base; base_slot; offset; offset_slot } ->
        let%bind () = lower_into_slot base base_slot in
        let%bind () = lower_into_slot offset offset_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx base_slot)
              ~offset:0
              (Ptr Gc)
          in
          let off =
            Builder.load b ~ptr:(Fn_ctx.slot_addr ctx offset_slot) ~offset:0 I64
          in
          Builder.store
            b
            ~ptr:dst
            ~offset:0
            ~value:(Builder.ptr_add b Gc blk off)
            (Ptr Gc);
          Ok ())
      | Array_index_set
          { arr
          ; arr_slot
          ; idx
          ; idx_slot
          ; value
          ; value_slot
          ; elem_layout
          ; loc = _
          } ->
        let%bind () = lower_into_slot arr arr_slot in
        let%bind () = lower_into_slot idx idx_slot in
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          Lower_array.lower_set
            ctx
            ~elem_layout
            ~arr:(Fn_ctx.slot_addr ctx arr_slot)
            ~idx:(Fn_ctx.slot_addr ctx idx_slot)
            ~value:(Fn_ctx.slot_addr ctx value_slot);
          Ok ())
      | Record_update { base; base_slot; copy_fields; updates } ->
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_addr = Fn_ctx.slot_addr ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src:(Builder.ptr_add_const b Raw base_addr src_place.offset)
              ~dst:(Builder.ptr_add_const b Raw dst dst_place.offset));
          Array.fold updates ~init:(Ok ()) ~f:(fun acc (dst_place, sub) ->
            let%bind () = acc in
            if_live (fun () ->
              lower_expr
                ctx
                sub
                ~tail:false
                ~dst_layout:dst_place.layout
                ~dst:(Builder.ptr_add_const b Raw dst dst_place.offset))))
      | Poly_extend { added; base; base_slot; copy_fields } ->
        let%bind () =
          Array.fold added ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_addr = Fn_ctx.slot_addr ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src:(Builder.ptr_add_const b Raw base_addr src_place.offset)
              ~dst:(Builder.ptr_add_const b Raw dst dst_place.offset));
          Array.iter added ~f:(fun (dst_place, slot, _) ->
            Builder.copy_layout
              b
              dst_place.layout
              ~src:(Fn_ctx.slot_addr ctx slot)
              ~dst:(Builder.ptr_add_const b Raw dst dst_place.offset));
          Ok ())
      | Poly_restrict { base; base_slot; copy_fields } ->
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_addr = Fn_ctx.slot_addr ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src:(Builder.ptr_add_const b Raw base_addr src_place.offset)
              ~dst:(Builder.ptr_add_const b Raw dst dst_place.offset));
          Ok ())
      | Field { expr = inner; expr_slot; place } ->
        let%bind () = lower_into_slot inner expr_slot in
        if_live (fun () ->
          Builder.copy_layout
            b
            place.layout
            ~src:
              (Builder.ptr_add_const
                 b
                 Raw
                 (Fn_ctx.slot_addr ctx expr_slot)
                 place.offset)
            ~dst;
          Ok ())
      | Construct { case = _; write_plan; args } ->
        let%bind () =
          Array.fold args ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          match write_plan with
          | None -> Ok ()
          | Some plan ->
            Fn_ctx.write_plan_zero_ptrs ctx plan ~dst;
            Array.iter args ~f:(fun (place, slot, _) ->
              Builder.copy_layout
                b
                place.layout
                ~src:(Fn_ctx.slot_addr ctx slot)
                ~dst:(Builder.ptr_add_const b Raw dst place.offset));
            Fn_ctx.write_plan_tag ctx plan ~dst)
      | Construct_exn { name; payload_layout; args; arg_tys } ->
        let%bind () =
          Array.fold args ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          let exn_id = Prog_ctx.intern_exn ~arg_tys ctx.prog name in
          let payload_words = round_up_word (Layout.bytes payload_layout) / 8 in
          let hdr =
            emit_fixed_header
              ctx.prog
              b
              ~bytes:((1 + payload_words) * 8)
              ~ptr_bitmap:
                (Bitmap.shift (Layout.ptr_bitmap payload_layout) ~words:1)
          in
          let blk = Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr }) in
          Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Builder.store
            b
            ~ptr:blk_raw
            ~offset:0
            ~value:(Builder.const_int b exn_id)
            I64;
          let payload_dst = Builder.ptr_add_const b Raw blk_raw 8 in
          Array.iter args ~f:(fun (place, slot, _) ->
            Builder.copy_layout
              b
              place.layout
              ~src:(Fn_ctx.slot_addr ctx slot)
              ~dst:(Builder.ptr_add_const b Raw payload_dst place.offset));
          Ok ())
      | Deref { ptr; ptr_slot; content_layout } ->
        let%bind () = lower_into_slot ptr ptr_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx ptr_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          Builder.copy_layout b content_layout ~src:blk_raw ~dst;
          Ok ())
      | Store { ptr; ptr_slot; place; value; value_slot } ->
        let%bind () = lower_into_slot ptr ptr_slot in
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx ptr_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let target = Builder.ptr_add_const b Raw blk_raw place.offset in
          Builder.copy_layout
            b
            place.layout
            ~src:(Fn_ctx.slot_addr ctx value_slot)
            ~dst:target;
          Ok ())
      | Let { slot; body; in_ } | Let_mut { slot; body; in_ } ->
        let%bind () = lower_into_slot body slot in
        lower_expr ctx in_ ~tail ~dst_layout ~dst
      | Empty_cell { content_layout; content_ty = _ } ->
        let blk =
          Fn_ctx.alloc_layout_block ctx ~placement:Heap content_layout
        in
        Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
        Ok ()
      | Let_mut_cell
          { slot
          ; value_slot
          ; content_layout
          ; content_ty = _
          ; placement
          ; body
          ; in_
          } ->
        let%bind () = lower_into_slot body value_slot in
        if_live (fun () ->
          let blk = Fn_ctx.alloc_layout_block ctx ~placement content_layout in
          Builder.store
            b
            ~ptr:(Fn_ctx.slot_addr ctx slot)
            ~offset:0
            ~value:blk
            (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Builder.copy_layout
            b
            content_layout
            ~src:(Fn_ctx.slot_addr ctx value_slot)
            ~dst:blk_raw;
          lower_expr ctx in_ ~tail ~dst_layout ~dst)
      | Assign_local { slot; value; value_slot } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          Builder.copy_layout
            b
            slot.layout
            ~src:(Fn_ctx.slot_addr ctx value_slot)
            ~dst:(Fn_ctx.slot_addr ctx slot);
          Ok ())
      | Assign_global { global; value; value_slot; loc } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          match Hashtbl.find_exn ctx.prog.eval_global_map global with
          | Static_fn _ ->
            Or_error.error_s
              [%message "Core_ir.Lower: cannot assign function global"]
          | Const_scalar { data_g; layout } ->
            let g_addr =
              if Layout.bytes layout = 0
              then Builder.null_ptr b Raw
              else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
            in
            Builder.copy_layout
              b
              layout
              ~src:(Fn_ctx.slot_addr ctx value_slot)
              ~dst:g_addr;
            Ok ()
          | Value { data_g; state_g; init_fn; force_fn; layout } ->
            ensure_global_initialized ctx ~state_g ~init_fn ~force_fn ~loc;
            let g_addr =
              if Layout.bytes layout = 0
              then Builder.null_ptr b Raw
              else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
            in
            Builder.copy_layout
              b
              layout
              ~src:(Fn_ctx.slot_addr ctx value_slot)
              ~dst:g_addr;
            Ok ()
          | Boxed_mut { data_g; state_g; init_fn; force_fn; content_layout } ->
            ensure_global_initialized
              ctx
              ~state_g
              ~init_fn
              ~force_fn:(Some force_fn)
              ~loc;
            let cell_slot = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
            let blk = Builder.load b ~ptr:cell_slot ~offset:0 (Ptr Gc) in
            let blk_raw = Builder.as_raw b blk in
            Builder.copy_layout
              b
              content_layout
              ~src:(Fn_ctx.slot_addr ctx value_slot)
              ~dst:blk_raw;
            Ok ())
      | Seq { first; first_slot; second } ->
        let%bind () = lower_into_slot first first_slot in
        lower_expr ctx second ~tail ~dst_layout ~dst
      | Region { body; clear_words = first_word, count } ->
        let mark_slot = Builder.alloc_scalar_slot b ~bytes:8 ~align:8 in
        let mark = Builder.emit_val b I64 Region_enter in
        let mark_addr =
          Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
        in
        Builder.store b ~ptr:mark_addr ~offset:0 ~value:mark I64;
        let saved_regions = !(ctx.inner_regions) in
        ctx.inner_regions := mark_slot :: saved_regions;
        let%map () = lower_expr ctx body ~tail:false ~dst_layout ~dst in
        ctx.inner_regions := saved_regions;
        if not (Builder.is_terminated b)
        then (
          let cur_mark_addr =
            Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
          in
          let cur_mark = Builder.load b ~ptr:cur_mark_addr ~offset:0 I64 in
          let zero = Builder.const_i64 b 0L in
          let active = Builder.icmp b Ne cur_mark zero in
          let exit_bb, _ = Builder.new_block b () in
          let done_bb, _ = Builder.new_block b () in
          Builder.terminate
            b
            (Branch
               { cond = active
               ; then_ = exit_bb
               ; then_args = []
               ; else_ = done_bb
               ; else_args = []
               });
          Builder.switch_to b exit_bb;
          Builder.emit_void b (Region_exit cur_mark);
          Builder.store b ~ptr:cur_mark_addr ~offset:0 ~value:zero I64;
          Builder.terminate b (Jump { target = done_bb; args = [] });
          Builder.switch_to b done_bb;
          if count > 0 && ctx.frame_has_ptrs
          then (
            let base_word =
              match ctx.frame_base with
              | Frame off ->
                assert (off % 8 = 0);
                off / 8
              | Scalar _ | None_ -> assert false
            in
            Builder.emit_void
              b
              (Clear_region_ptrs { first_word = base_word + first_word; count })))
      | Machine { entry; blocks } ->
        let targets =
          Array.map blocks ~f:(fun _ -> fst (Builder.new_block b ()))
        in
        let join, _ = Builder.new_block b () in
        let enclosing = !(ctx.machine_blocks) in
        ctx.machine_blocks := targets;
        let lower_part part =
          let%map () = lower_expr ctx part ~tail:false ~dst_layout ~dst in
          if not (Builder.is_terminated b)
          then Builder.terminate b (Jump { target = join; args = [] })
        in
        let%map () =
          let%bind () = lower_part entry in
          Array.foldi blocks ~init:(Ok ()) ~f:(fun i acc block ->
            let%bind () = acc in
            Builder.switch_to b targets.(i);
            lower_part block)
        in
        ctx.machine_blocks := enclosing;
        Builder.switch_to b join
      | Goto block ->
        Builder.terminate
          b
          (Jump { target = !(ctx.machine_blocks).(block); args = [] });
        Ok ()
      | Exclave inner ->
        (match !(ctx.inner_regions) with
         | mark_slot :: rest ->
           ctx.inner_regions := rest;
           let mark_addr =
             Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
           in
           let mark = Builder.load b ~ptr:mark_addr ~offset:0 I64 in
           let zero = Builder.const_i64 b 0L in
           let active = Builder.icmp b Ne mark zero in
           let exit_bb, _ = Builder.new_block b () in
           let done_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond = active
                ; then_ = exit_bb
                ; then_args = []
                ; else_ = done_bb
                ; else_args = []
                });
           Builder.switch_to b exit_bb;
           Builder.emit_void b (Region_exit mark);
           Builder.store b ~ptr:mark_addr ~offset:0 ~value:zero I64;
           Fn_ctx.clear_dead_region_ptrs ctx;
           Builder.terminate b (Jump { target = done_bb; args = [] });
           Builder.switch_to b done_bb
         | [] ->
           Fn_ctx.exit_fn_region ctx;
           if Option.is_some ctx.fn_region_slot
           then Fn_ctx.clear_dead_region_ptrs ctx);
        lower_expr ctx inner ~tail ~dst_layout ~dst
      | Match
          { scrutinee
          ; scrutinee_slot
          ; scrutinee_ty = _
          ; cases
          ; exception_cases
          ; loc
          } ->
        let lower_cases ~src ~cases ~on_no_match ~join_bb_ref =
          let saved_regions = !(ctx.inner_regions) in
          let%bind () =
            Array.foldi
              cases
              ~init:(Ok ())
              ~f:(fun _ acc (case : Compiled.Match_case.t) ->
                let%bind () = acc in
                let next_case_bb, _ = Builder.new_block b () in
                let load_global_ptr gid ~loc =
                  match Hashtbl.find_exn ctx.prog.eval_global_map gid with
                  | Value { data_g; state_g; init_fn; force_fn; layout = _ } ->
                    ensure_global_initialized
                      ctx
                      ~state_g
                      ~init_fn
                      ~force_fn
                      ~loc;
                    let gp =
                      Builder.emit_val b (Ptr Raw) (Global_addr data_g)
                    in
                    Ok (Builder.load b ~ptr:gp ~offset:0 (Ptr Gc))
                  | Static_fn _ | Const_scalar _ | Boxed_mut _ ->
                    Or_error.error_s
                      [%message
                        "Core_ir.Lower: Dynamic_exception global is not a \
                         package value"
                          (gid : Compiled.Global_id.t)]
                in
                let load_global_i64 gid ~loc =
                  match Hashtbl.find_exn ctx.prog.eval_global_map gid with
                  | Const_scalar { data_g; layout = _ } ->
                    let gs =
                      Builder.emit_val b (Ptr Raw) (Global_addr data_g)
                    in
                    Ok (Builder.load b ~ptr:gs ~offset:0 I64)
                  | Value { data_g; state_g; init_fn; force_fn; layout = _ } ->
                    ensure_global_initialized
                      ctx
                      ~state_g
                      ~init_fn
                      ~force_fn
                      ~loc;
                    let gs =
                      Builder.emit_val b (Ptr Raw) (Global_addr data_g)
                    in
                    Ok (Builder.load b ~ptr:gs ~offset:0 I64)
                  | Static_fn _ | Boxed_mut _ ->
                    Or_error.error_s
                      [%message
                        "Core_ir.Lower: Dynamic_exception global is not an exn \
                         tag scalar"
                          (gid : Compiled.Global_id.t)]
                in
                let%bind () =
                  Lower_pattern.lower_pattern
                    ctx
                    ~load_global_ptr
                    ~load_global_i64
                    ~src
                    ~on_fail:next_case_bb
                    case.pattern
                in
                let%map () =
                  if Builder.is_terminated b
                  then Ok ()
                  else (
                    ctx.inner_regions := saved_regions;
                    let%map () =
                      lower_expr ctx case.body ~tail ~dst_layout ~dst
                    in
                    if not (Builder.is_terminated b)
                    then (
                      let join_bb =
                        match !join_bb_ref with
                        | Some bb -> bb
                        | None ->
                          let bb, _ = Builder.new_block b () in
                          join_bb_ref := Some bb;
                          bb
                      in
                      Builder.terminate b (Jump { target = join_bb; args = [] })))
                in
                Builder.switch_to b next_case_bb)
          in
          ctx.inner_regions := saved_regions;
          on_no_match ();
          Ok ()
        in
        let join_bb_ref = ref None in
        let match_failure () =
          if ctx.prog.freestanding
          then Builder.terminate b Unreachable
          else (
            let cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
            let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
            Builder.emit_void
              b
              (Runtime_call { fn = Match_failure; args = [ ptr ] });
            Builder.terminate b Unreachable)
        in
        if Array.is_empty exception_cases
        then (
          let%bind () = lower_into_slot scrutinee scrutinee_slot in
          if_live (fun () ->
            let%map () =
              lower_cases
                ~src:(Fn_ctx.slot_addr ctx scrutinee_slot)
                ~cases
                ~on_no_match:match_failure
                ~join_bb_ref
            in
            Option.iter !join_bb_ref ~f:(Builder.switch_to b)))
        else (
          let exn_slot = Builder.alloc_exn_slot b in
          let caught_off = Builder.alloc_frame_ptr b in
          Builder.emit_void b (Exn_push exn_slot);
          let sj = Builder.emit_val b I32 (Exn_setjmp exn_slot) in
          let is_normal = Builder.icmp b Eq sj (Builder.const_i32 b 0l) in
          let try_bb, _ = Builder.new_block b () in
          let catch_bb, _ = Builder.new_block b () in
          Builder.terminate
            b
            (Branch
               { cond = is_normal
               ; then_ = try_bb
               ; then_args = []
               ; else_ = catch_bb
               ; else_args = []
               });
          Builder.switch_to b try_bb;
          let%bind () = lower_into_slot scrutinee scrutinee_slot in
          if not (Builder.is_terminated b)
          then Builder.emit_void b (Exn_pop exn_slot);
          let%bind () =
            if Builder.is_terminated b
            then Ok ()
            else
              lower_cases
                ~src:(Fn_ctx.slot_addr ctx scrutinee_slot)
                ~cases
                ~on_no_match:match_failure
                ~join_bb_ref
          in
          Builder.switch_to b catch_bb;
          let exn_ptr =
            Builder.emit_val
              b
              (Ptr Gc)
              (Runtime_call { fn = Take_pending_exn; args = [] })
          in
          Builder.store_frame_ptr b caught_off exn_ptr;
          let caught_addr = Builder.frame_slot_addr b caught_off in
          let reraise () =
            let p = Builder.load_frame_ptr b caught_off in
            Builder.terminate b (Raise p)
          in
          let%map () =
            lower_cases
              ~src:caught_addr
              ~cases:exception_cases
              ~on_no_match:reraise
              ~join_bb_ref
          in
          Option.iter !join_bb_ref ~f:(Builder.switch_to b))
      | Quote
          { body; viewpoint; types; splices; captures; placement = _; level } ->
        let k = Array.length splices in
        let%bind () =
          Array.fold splices ~init:(Ok ()) ~f:(fun acc (sub, slot, _) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        (* With run-time code generation, the values and polymorphic locals the
           code captures are built into it, for [Stag.Code.run] to pass to the
           code it compiles. *)
        let%bind caps =
          match ctx.prog.runtime_codegen with
          | None -> Ok []
          | Some _ ->
            let lowered = Queue.create () in
            let unsupported (cap : Compiled.Quote_capture.t) what =
              Or_error.error_string
                (sprintf
                   "%s: code capturing %s %s can't be compiled with run-time \
                    code generation"
                   (Loc.to_string body.loc)
                   what
                   (Typed.Ident.to_string cap.ident))
            in
            let lower_plain ~ident ~direct (expr : Compiled.Expr.t) ty layout =
              let capture_ty, (capture_modes : Stag_eval.Captures.Modes.t) =
                ty
              in
              let src =
                let total_bytes = Layout.bytes layout in
                if total_bytes = 0
                then Builder.null_ptr b Raw
                else if Layout.has_ptrs layout
                then (
                  let off = Builder.alloc_frame_layout b layout in
                  Builder.frame_slot_addr b off)
                else (
                  let slot =
                    Builder.alloc_scalar_slot
                      b
                      ~bytes:(round_up_word total_bytes)
                      ~align:(Int.max 8 (Layout.align layout))
                  in
                  Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot))
              in
              let%map () =
                lower_expr ctx expr ~tail:false ~dst_layout:layout ~dst:src
              in
              let idx = Queue.length lowered in
              let wire_cap
                : ( Typed.Ident.t
                    , Type.ty * Mode.Const.t Int.Map.t )
                    Code_wire.Capture.t
                =
                { ident
                ; direct
                ; kind =
                    Plain
                      { ty = capture_ty, capture_modes.fixed
                      ; binding = capture_modes.binding
                      ; box =
                          { bytes = Layout.bytes layout
                          ; ptr_bitmap =
                              Bitmap.to_words (Layout.ptr_bitmap layout)
                          }
                      }
                }
              in
              Queue.enqueue lowered (wire_cap, src);
              idx
            in
            let seen_kinds
              : (Compiled.Quote_capture.Kind.t * int) list Int.Table.t
              =
              Int.Table.create ()
            in
            let kind_hash (kind : Compiled.Quote_capture.Kind.t) =
              match kind with
              | Value { src = Local s; _ } -> s.offset * 31
              | Value { src = Outer_capture p; _ } -> p.offset * 37
              | Value { src = Self_closure; _ } -> 1
              | Fn { fn_id; _ } -> Compiled.Fn_id.to_int fn_id
              | Persistent_value { global; _ } ->
                Compiled.Global_id.to_int global
              | Generic_fn { self; _ } -> Typed.Ident.hash self
              | Generic_value { body; _ } -> Hashtbl.hash body.loc
            in
            let find_seen (kind : Compiled.Quote_capture.Kind.t) =
              Option.bind
                (Hashtbl.find seen_kinds (kind_hash kind))
                ~f:(fun bucket -> List.Assoc.find bucket kind ~equal:phys_equal)
            in
            let record_seen (kind : Compiled.Quote_capture.Kind.t) idx =
              Hashtbl.update seen_kinds (kind_hash kind) ~f:(fun bucket ->
                (kind, idx) :: Option.value bucket ~default:[])
            in
            let rec flatten ~direct (cap : Compiled.Quote_capture.t)
              : int Or_error.t
              =
              match find_seen cap.kind with
              | Some idx ->
                let existing_cap, src = Queue.get lowered idx in
                if (not direct)
                   || (not existing_cap.direct)
                   || Typed.Ident.equal existing_cap.ident cap.ident
                then (
                  if direct && not existing_cap.direct
                  then
                    Queue.set
                      lowered
                      idx
                      ( { existing_cap with ident = cap.ident; direct = true }
                      , src );
                  Ok idx)
                else flatten_fresh ~direct cap
              | None ->
                let%map idx = flatten_fresh ~direct cap in
                record_seen cap.kind idx;
                idx
            and flatten_fresh ~direct (cap : Compiled.Quote_capture.t)
              : int Or_error.t
              =
              match cap.kind with
              | Value
                  { src = Local slot
                  ; is_cell = false
                  ; ty = _
                  ; capture_ty
                  ; capture_modes
                  } ->
                lower_plain
                  ~ident:cap.ident
                  ~direct
                  (Compiled.Expr.Local slot)
                  (capture_ty, capture_modes)
                  slot.layout
              | Value
                  { src = Outer_capture place
                  ; is_cell = false
                  ; ty = _
                  ; capture_ty
                  ; capture_modes
                  } ->
                lower_plain
                  ~ident:cap.ident
                  ~direct
                  (Capture place)
                  (capture_ty, capture_modes)
                  place.layout
              | Value
                  { src = Self_closure
                  ; is_cell = false
                  ; ty = _
                  ; capture_ty
                  ; capture_modes
                  } ->
                lower_plain
                  ~ident:cap.ident
                  ~direct
                  Self_closure
                  (capture_ty, capture_modes)
                  Eval_slot.ptr_layout
              | Fn { fn_id; ty = _; capture_ty; capture_modes } ->
                lower_plain
                  ~ident:cap.ident
                  ~direct
                  (Make_closure
                     { fn = fn_id
                     ; placement = Heap
                     ; env_layout = Eval_slot.unit_layout
                     ; captures = [||]
                     })
                  (capture_ty, capture_modes)
                  Eval_slot.ptr_layout
              | Value { is_cell = true; _ } ->
                unsupported cap "the mutable variable"
              | Persistent_value
                  { global; capture_ty; capture_modes; persistent_ident = _ } ->
                lower_plain
                  ~ident:cap.ident
                  ~direct
                  (Global { id = global; loc = body.loc })
                  (capture_ty, capture_modes)
                  (Eval_lower.global ctx.prog.eval_lower global).layout
              | Generic_fn
                  { self
                  ; params
                  ; body = fn_body
                  ; partials
                  ; made
                  ; scheme
                  ; mode
                  ; owner
                  ; viewpoint
                  ; captures = sub_caps
                  ; parent_subst
                  ; parent_default_poly
                  } ->
                flatten_poly
                  ~ident:cap.ident
                  ~direct
                  ~kind:
                    (Poly_capture.Kind.Fn
                       { self; params; body = fn_body; partials; made })
                  ~scheme
                  ~mode
                  ~owner
                  ~viewpoint
                  ~parent_subst
                  ~parent_default_poly
                  ~sub_caps
              | Generic_value
                  { body = val_body
                  ; scheme
                  ; mode
                  ; owner
                  ; viewpoint
                  ; captures = sub_caps
                  ; parent_subst
                  ; parent_default_poly
                  } ->
                flatten_poly
                  ~ident:cap.ident
                  ~direct
                  ~kind:(Poly_capture.Kind.Value { body = val_body })
                  ~scheme
                  ~mode
                  ~owner
                  ~viewpoint
                  ~parent_subst
                  ~parent_default_poly
                  ~sub_caps
            and flatten_poly
              ~ident
              ~direct
              ~(kind : Poly_capture.Kind.t)
              ~scheme
              ~mode
              ~owner
              ~viewpoint
              ~parent_subst
              ~parent_default_poly
              ~sub_caps
              =
              let sub_list = Array.to_list sub_caps in
              let%map sub_indices =
                List.map sub_list ~f:(flatten ~direct:false) |> Or_error.all
              in
              let sub_idents =
                List.map sub_list ~f:(fun (sub : Compiled.Quote_capture.t) ->
                  sub.ident)
              in
              let poly_id =
                Prog_ctx.add_poly_capture
                  ctx.prog
                  ~run_owned:(Option.is_some ctx.owner_cell)
                  { kind
                  ; scheme
                  ; mode
                  ; owner
                  ; viewpoint
                  ; parent_subst
                  ; parent_default_poly
                  ; sub_idents
                  }
              in
              let src =
                match ctx.owner_cell with
                | None -> Builder.null_ptr b Raw
                | Some cell ->
                  let off = Builder.alloc_frame_ptr b in
                  Builder.store_frame_ptr b off (load_owner b cell);
                  Builder.frame_slot_addr b off
              in
              let idx = Queue.length lowered in
              let wire_cap
                : ( Typed.Ident.t
                    , Type.ty * Mode.Const.t Int.Map.t )
                    Code_wire.Capture.t
                =
                { ident
                ; direct
                ; kind = Poly { poly_id; sub_captures = sub_indices }
                }
              in
              Queue.enqueue lowered (wire_cap, src);
              idx
            in
            let%map (_ : int list) =
              Array.to_list captures
              |> List.map ~f:(flatten ~direct:true)
              |> Or_error.all
            in
            Queue.to_list lowered
        in
        if_live (fun () ->
          let caps =
            if Option.is_some ctx.prog.runtime_codegen then caps else []
          in
          let%map ({ bytes = tmpl_sid
                   ; length = tmpl_len
                   ; static_ptrs = static_ptrs_opt
                   }
                    : Static_lift.Template.t)
            =
            Static_lift.emit_quote_template
              static_lift
              ~for_quote:true
              ~viewpoint
              ~types
              ~splice_tys:(Array.map splices ~f:(fun (_, _, ty) -> ty))
              ~captures:(List.map caps ~f:(fun (wire_cap, _) -> wire_cap))
              body
          in
          let tmpl_ptr = Builder.emit_val b (Ptr Gc) (Static_addr tmpl_sid) in
          let tmpl_len_v = Builder.const_int b tmpl_len in
          let static_ptrs_v =
            match static_ptrs_opt with
            | None -> Builder.null_ptr b Gc
            | Some sid -> Builder.emit_val b (Ptr Gc) (Static_addr sid)
          in
          let splices_ptr =
            if k = 0
            then Builder.null_ptr b Raw
            else (
              let arr_slot =
                Builder.alloc_scalar_slot b ~bytes:(k * 8) ~align:8
              in
              let arr_ptr =
                Builder.emit_val b (Ptr Raw) (Scalar_slot_addr arr_slot)
              in
              for i = 0 to k - 1 do
                let _, slot, _ = splices.(i) in
                let h =
                  Builder.load
                    b
                    ~ptr:(Fn_ctx.slot_addr ctx slot)
                    ~offset:0
                    (Ptr Gc)
                in
                let h_raw = Builder.as_raw b h in
                Builder.store
                  b
                  ~ptr:arr_ptr
                  ~offset:(i * 8)
                  ~value:h_raw
                  (Ptr Raw)
              done;
              arr_ptr)
          in
          let args =
            [ tmpl_ptr
            ; tmpl_len_v
            ; static_ptrs_v
            ; splices_ptr
            ; Builder.const_int b k
            ; Builder.const_int b level
            ]
          in
          let handle =
            match caps with
            | [] ->
              Builder.emit_val
                b
                (Ptr Gc)
                (Runtime_call { fn = Quote_build; args })
            | caps ->
              let n = List.length caps in
              let srcs_slot =
                Builder.alloc_scalar_slot b ~bytes:(n * 8) ~align:8
              in
              let srcs =
                Builder.emit_val b (Ptr Raw) (Scalar_slot_addr srcs_slot)
              in
              List.iteri caps ~f:(fun i (_, src) ->
                Builder.store b ~ptr:srcs ~offset:(i * 8) ~value:src (Ptr Raw));
              Builder.emit_val
                b
                (Ptr Gc)
                (Runtime_call
                   { fn = Quote_build_captured
                   ; args = args @ [ srcs; Builder.const_int b n ]
                   })
          in
          Builder.store b ~ptr:dst ~offset:0 ~value:handle (Ptr Gc))
      | Type_val ty_expr ->
        let%map sid = Static_lift.emit_type_val static_lift ty_expr in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
        Builder.store b ~ptr:dst ~offset:0 ~value:p (Ptr Gc)
      | Expect point ->
        (match ctx.prog.expect_points with
         | None -> ()
         | Some points ->
           let index = Queue.length points in
           Queue.enqueue points point;
           let cstr =
             Prog_ctx.intern_cstr ctx.prog (sprintf "expect %d" index)
           in
           let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
           Builder.emit_void
             b
             (Runtime_call { fn = Test_marker; args = [ ptr ] }));
        Ok ()
      | Error loc ->
        let cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
        let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
        Builder.emit_void
          b
          (Runtime_call { fn = Reached_error; args = [ ptr ] });
        Builder.terminate b Unreachable;
        Ok ()
      | Pack { placement; pkg_layout; slots; meta = _ } ->
        let mut_global_data = Array.create ~len:(Array.length slots) None in
        let%bind () =
          Array.foldi slots ~init:(Ok ()) ~f:(fun i acc (_, slot_op) ->
            let%bind () = acc in
            if Builder.is_terminated b
            then Ok ()
            else (
              match slot_op with
              | Val { expr; slot }
              | Unsized_val_inline { expr; slot; _ }
              | Exn_tag_expr { expr; slot } -> lower_into_slot expr slot
              | Mut_local _ | Mut_local_inline _ | Mut_capture _ | Exn_static _
                -> Ok ()
              | Mut_global { global; loc } ->
                (match Hashtbl.find_exn ctx.prog.eval_global_map global with
                 | Boxed_mut { data_g; state_g; init_fn; force_fn; _ } ->
                   ensure_global_initialized
                     ctx
                     ~state_g
                     ~init_fn
                     ~force_fn:(Some force_fn)
                     ~loc;
                   mut_global_data.(i) <- Some data_g;
                   Ok ()
                 | Static_fn _ | Const_scalar _ | Value _ ->
                   Or_error.error_s
                     [%message
                       "Core_ir.Lower: Pack Mut_global target is not boxed_mut"
                         (global : Compiled.Global_id.t)])
              | Unsized_val_pkg_slot { pkg; pkg_slot; _ }
              | Mut_pkg_slot { pkg; pkg_slot; _ }
              | Exn_pkg_slot { pkg; pkg_slot; _ } ->
                lower_into_slot pkg pkg_slot))
        in
        if_live (fun () ->
          let hdr = emit_layout_header ctx.prog b pkg_layout in
          let blk =
            match placement with
            | Heap when Layout.has_ptrs pkg_layout ->
              let ptr_bitmaps =
                Array.foldi slots ~init:[] ~f:(fun i acc (dst_place, slot_op) ->
                  match slot_op with
                  | Val { slot; _ } ->
                    if Layout.has_ptrs dst_place.layout
                    then
                      ( Fn_ctx.slot_addr ctx slot
                      , Layout.ptr_bitmap dst_place.layout )
                      :: acc
                    else acc
                  | Unsized_val_inline { slot; trail_place; _ }
                  | Mut_local_inline { slot; trail_place; _ } ->
                    if Layout.has_ptrs trail_place.layout
                    then
                      ( Fn_ctx.slot_addr ctx slot
                      , Layout.ptr_bitmap trail_place.layout )
                      :: acc
                    else acc
                  | Mut_local cell_slot ->
                    (Fn_ctx.slot_addr ctx cell_slot, Bitmap.single 0) :: acc
                  | Mut_capture cell_place ->
                    let p =
                      Builder.ptr_add_const
                        b
                        Raw
                        (Fn_ctx.env_addr ctx)
                        cell_place.offset
                    in
                    (p, Bitmap.single 0) :: acc
                  | Mut_global _ ->
                    let data_g = Option.value_exn mut_global_data.(i) in
                    let g_p =
                      Builder.emit_val b (Ptr Raw) (Global_addr data_g)
                    in
                    (g_p, Bitmap.single 0) :: acc
                  | Unsized_val_pkg_slot { pkg_slot; place = src_place; _ }
                  | Mut_pkg_slot { pkg_slot; place = src_place; _ } ->
                    let src_pkg =
                      Builder.load
                        b
                        ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
                        ~offset:0
                        (Ptr Gc)
                    in
                    let src_raw = Builder.as_raw b src_pkg in
                    let src_p =
                      Builder.ptr_add_const b Raw src_raw src_place.offset
                    in
                    (src_p, Bitmap.single 0) :: acc
                  | Exn_static _ | Exn_tag_expr _ | Exn_pkg_slot _ -> acc)
                |> List.rev
              in
              alloc_checked_for_ds_ptrs b ~placement ~hdr ~ptr_bitmaps
            | Heap | Region | Caller_region ->
              Fn_ctx.alloc_with_header ctx ~placement hdr
          in
          Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Array.iteri slots ~f:(fun i (dst_place, slot_op) ->
            let slot_dst =
              Builder.ptr_add_const b Raw blk_raw dst_place.offset
            in
            match slot_op with
            | Val { slot; _ } ->
              Builder.copy_layout
                b
                dst_place.layout
                ~src:(Fn_ctx.slot_addr ctx slot)
                ~dst:slot_dst
            | Unsized_val_inline { slot; trail_place; trail_addr_offset; _ }
            | Mut_local_inline { slot; trail_place; trail_addr_offset } ->
              if Layout.bytes trail_place.layout > 0
              then
                Builder.copy_layout
                  b
                  trail_place.layout
                  ~src:(Fn_ctx.slot_addr ctx slot)
                  ~dst:(Builder.ptr_add_const b Raw blk_raw trail_place.offset);
              let inner_ptr =
                if trail_addr_offset = 0
                then blk
                else Builder.ptr_add_const b Gc blk trail_addr_offset
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:inner_ptr (Ptr Gc)
            | Mut_local cell_slot ->
              let cell =
                Builder.load
                  b
                  ~ptr:(Fn_ctx.slot_addr ctx cell_slot)
                  ~offset:0
                  (Ptr Gc)
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:cell (Ptr Gc)
            | Mut_capture cell_place ->
              let cell =
                Builder.load
                  b
                  ~ptr:
                    (Builder.ptr_add_const
                       b
                       Raw
                       (Fn_ctx.env_addr ctx)
                       cell_place.offset)
                  ~offset:0
                  (Ptr Gc)
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:cell (Ptr Gc)
            | Mut_global _ ->
              let data_g = Option.value_exn mut_global_data.(i) in
              let g_p = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
              let cell = Builder.load b ~ptr:g_p ~offset:0 (Ptr Gc) in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:cell (Ptr Gc)
            | Unsized_val_pkg_slot { pkg_slot; place = src_place; _ }
            | Mut_pkg_slot { pkg_slot; place = src_place; _ } ->
              let src_pkg =
                Builder.load
                  b
                  ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
                  ~offset:0
                  (Ptr Gc)
              in
              let src_raw = Builder.as_raw b src_pkg in
              let cell =
                Builder.load b ~ptr:src_raw ~offset:src_place.offset (Ptr Gc)
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:cell (Ptr Gc)
            | Exn_static cn ->
              let exn_id = Prog_ctx.intern_exn ctx.prog cn in
              Builder.store
                b
                ~ptr:slot_dst
                ~offset:0
                ~value:(Builder.const_int b exn_id)
                I64
            | Exn_tag_expr { expr = _; slot } ->
              let exn_id =
                Builder.load b ~ptr:(Fn_ctx.slot_addr ctx slot) ~offset:0 I64
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:exn_id I64
            | Exn_pkg_slot { pkg_slot; place = src_place; _ } ->
              let src_pkg =
                Builder.load
                  b
                  ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
                  ~offset:0
                  (Ptr Gc)
              in
              let src_raw = Builder.as_raw b src_pkg in
              let exn_id =
                Builder.load b ~ptr:src_raw ~offset:src_place.offset I64
              in
              Builder.store b ~ptr:slot_dst ~offset:0 ~value:exn_id I64);
          Ok ())
      | Package_get { pkg; pkg_slot; place } ->
        let%bind () = lower_into_slot pkg pkg_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          Builder.copy_layout
            b
            place.layout
            ~src:(Builder.ptr_add_const b Raw blk_raw place.offset)
            ~dst;
          Ok ())
      | Package_get_mut { pkg; pkg_slot; place; content_layout } ->
        let%bind () = lower_into_slot pkg pkg_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let cell =
            Builder.load b ~ptr:blk_raw ~offset:place.offset (Ptr Gc)
          in
          let cell_raw = Builder.as_raw b cell in
          Builder.copy_layout b content_layout ~src:cell_raw ~dst;
          Ok ())
      | Package_set_mut
          { pkg; pkg_slot; place; content_layout; value; value_slot } ->
        let%bind () = lower_into_slot pkg pkg_slot in
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let cell =
            Builder.load b ~ptr:blk_raw ~offset:place.offset (Ptr Gc)
          in
          let cell_raw = Builder.as_raw b cell in
          Builder.copy_layout
            b
            content_layout
            ~src:(Fn_ctx.slot_addr ctx value_slot)
            ~dst:cell_raw;
          Ok ())
      | Package_addr_inline { pkg; pkg_slot; offset } ->
        let%bind () = lower_into_slot pkg pkg_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
              ~offset:0
              (Ptr Gc)
          in
          let ptr =
            if offset = 0 then blk else Builder.ptr_add_const b Gc blk offset
          in
          Builder.store b ~ptr:dst ~offset:0 ~value:ptr (Ptr Gc);
          Ok ())
      | Package_addr_ptr { pkg; pkg_slot; place } ->
        let%bind () = lower_into_slot pkg pkg_slot in
        if_live (fun () ->
          let blk =
            Builder.load
              b
              ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
              ~offset:0
              (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let cell =
            Builder.load b ~ptr:blk_raw ~offset:place.offset (Ptr Gc)
          in
          Builder.store b ~ptr:dst ~offset:0 ~value:cell (Ptr Gc);
          Ok ())
      | Fresh_exn { name } ->
        let name_cstr =
          Prog_ctx.intern_cstr ctx.prog (Canonical_name.to_string_hum name)
        in
        let name_ptr = Builder.emit_val b (Ptr Raw) (Static_addr name_cstr) in
        let call =
          match ctx.prog.expect_points with
          | None ->
            Instr.Op.Runtime_call { fn = Exn_fresh_id; args = [ name_ptr ] }
          | Some _ ->
            let declaration =
              Builder.const_int b (Prog_ctx.intern_exn ctx.prog name)
            in
            Runtime_call
              { fn = Test_exn_fresh_id; args = [ name_ptr; declaration ] }
        in
        let id = Builder.emit_val b I64 call in
        Builder.store b ~ptr:dst ~offset:0 ~value:id I64;
        Ok ()
      | Dynamic_exn_construct { source; payload_layout; args; arg_tys } ->
        let%bind () =
          match source with
          | Static _ -> Ok ()
          | Tag_expr { expr; slot } -> lower_into_slot expr slot
          | Pkg_slot { pkg; pkg_slot; _ } -> lower_into_slot pkg pkg_slot
        in
        let%bind () =
          Array.fold args ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          let exn_id =
            match source with
            | Static cn ->
              Builder.const_int b (Prog_ctx.intern_exn ~arg_tys ctx.prog cn)
            | Tag_expr { slot; _ } ->
              Builder.load b ~ptr:(Fn_ctx.slot_addr ctx slot) ~offset:0 I64
            | Pkg_slot { pkg_slot; place; _ } ->
              let pkg_blk =
                Builder.load
                  b
                  ~ptr:(Fn_ctx.slot_addr ctx pkg_slot)
                  ~offset:0
                  (Ptr Gc)
              in
              let pkg_raw = Builder.as_raw b pkg_blk in
              Builder.load b ~ptr:pkg_raw ~offset:place.offset I64
          in
          (match source, ctx.prog.expect_points with
           | (Tag_expr _ | Pkg_slot _), Some _ ->
             let field =
               Builder.const_int
                 b
                 (Char.to_int
                    (test_payload_field ctx.prog.eval_lower (Some arg_tys)))
             in
             Builder.emit_void
               b
               (Runtime_call { fn = Test_exn_field; args = [ exn_id; field ] })
           | _ -> ());
          let payload_words = round_up_word (Layout.bytes payload_layout) / 8 in
          let hdr =
            emit_fixed_header
              ctx.prog
              b
              ~bytes:((1 + payload_words) * 8)
              ~ptr_bitmap:
                (Bitmap.shift (Layout.ptr_bitmap payload_layout) ~words:1)
          in
          let blk = Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr }) in
          Builder.store b ~ptr:dst ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Builder.store b ~ptr:blk_raw ~offset:0 ~value:exn_id I64;
          let payload_dst = Builder.ptr_add_const b Raw blk_raw 8 in
          Array.iter args ~f:(fun (arg_place, slot, _) ->
            Builder.copy_layout
              b
              arg_place.layout
              ~src:(Fn_ctx.slot_addr ctx slot)
              ~dst:(Builder.ptr_add_const b Raw payload_dst arg_place.offset));
          Ok ()))
  in
  lower_expr ctx expr ~tail ~dst_layout ~dst
;;

let lower_user_fn
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  (fn : Compiled.Fn.t)
  : unit Or_error.t
  =
  let info = Hashtbl.find_exn prog.eval_fn_map fn.id in
  let ret = Calling_conv.ret_ty fn.result_layout in
  let b = Builder.create ~id:info.direct_id ~name:fn.name ~ret in
  Builder.set_export b fn.export;
  let env_param =
    if info.has_env then Some (Builder.add_param b (Ptr Raw)) else None
  in
  let param_vals =
    Array.map fn.params ~f:(fun slot -> add_calling_conv_params b slot.layout)
  in
  let ret_out =
    match Calling_conv.classify fn.result_layout with
    | Indirect -> Some (Builder.add_param b (Ptr Raw))
    | Unit | Scalar _ | Ptr -> None
  in
  let clean_frame_bm = clear_word0_bit fn.frame.ptr_bitmap in
  let frame_has_ptrs = not (Bitmap.is_empty clean_frame_bm) in
  let frame_base : Slot_base.t =
    if fn.frame.bytes = 0
    then None_
    else if frame_has_ptrs
    then
      Frame
        (Builder.alloc_frame_region
           b
           ~bytes:fn.frame.bytes
           ~ptr_bitmap:clean_frame_bm)
    else Scalar (Builder.alloc_scalar_slot b ~bytes:fn.frame.bytes ~align:8)
  in
  let env_base : Slot_base.t =
    let total_bytes = Layout.bytes fn.env_layout in
    if total_bytes = 0
    then None_
    else if Layout.has_ptrs fn.env_layout
    then Frame (Builder.alloc_frame_layout b fn.env_layout)
    else
      Scalar
        (Builder.alloc_scalar_slot
           b
           ~bytes:(round_up_word total_bytes)
           ~align:(Int.max 8 (Layout.align fn.env_layout)))
  in
  let fn_region_slot =
    if info.needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let ret_dst_base : Slot_base.t =
    match Calling_conv.classify fn.result_layout with
    | Unit | Indirect -> None_
    | Scalar _ -> Scalar (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    | Ptr -> Frame (Builder.alloc_frame_ptr b)
  in
  let entry_bb, _ = Builder.new_block b () in
  let loop_header_bb, _ = Builder.new_block b () in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = Some fn.id
    ; loop_header = Some loop_header_bb
    ; frame_base
    ; frame_has_ptrs
    ; env_base
    ; env_layout = fn.env_layout
    ; param_slots = fn.params
    ; fn_region_slot
    ; inner_regions = ref []
    ; machine_blocks = ref [||]
    ; ret_layout = fn.result_layout
    ; ret_out
    ; ret_dst_base
    ; opaque_constants = false
    ; owner_cell = info.owner_cell
    }
  in
  Builder.switch_to b entry_bb;
  Option.iter info.owner_cell ~f:(hold_owner b);
  Option.iter env_param ~f:(fun in_env ->
    Builder.copy_layout b fn.env_layout ~src:in_env ~dst:(Fn_ctx.env_addr ctx));
  Array.iteri fn.params ~f:(fun i slot ->
    match param_vals.(i) with
    | `Unit -> ()
    | `Scalar (v, ty) ->
      Builder.store b ~ptr:(Fn_ctx.slot_addr ctx slot) ~offset:0 ~value:v ty
    | `Ptr v ->
      Builder.store
        b
        ~ptr:(Fn_ctx.slot_addr ctx slot)
        ~offset:0
        ~value:v
        (Ptr Gc)
    | `Indirect p ->
      Builder.copy_layout b slot.layout ~src:p ~dst:(Fn_ctx.slot_addr ctx slot));
  Builder.terminate b (Jump { target = loop_header_bb; args = [] });
  Builder.switch_to b loop_header_bb;
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  let dst = Fn_ctx.ret_dst ctx in
  let%map () =
    lower_expr
      ctx
      ~static_lift
      fn.body
      ~tail:true
      ~dst_layout:fn.result_layout
      ~dst
  in
  if not (Builder.is_terminated b) then Fn_ctx.emit_return_from_dst ctx ~dst;
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;

let lower_user_fn_apply_wrappers (prog : Prog_ctx.t) (fn : Compiled.Fn.t) =
  let info = Hashtbl.find_exn prog.eval_fn_map fn.id in
  let arity = Array.length fn.params in
  let param_layouts =
    Array.map fn.params ~f:(fun (s : Eval_slot.t) -> s.layout)
  in
  Array.iteri info.apply_ids ~f:(fun k fid ->
    let is_last = k = arity - 1 in
    let step_ret_layout =
      if is_last then fn.result_layout else Eval_slot.ptr_layout
    in
    let ret = Calling_conv.ret_ty step_ret_layout in
    let b =
      Builder.create ~id:fid ~name:(sprintf "%s_apply_%d" fn.name k) ~ret
    in
    let env_param = Builder.add_param b (Ptr Gc) in
    let arg_param = add_calling_conv_params b param_layouts.(k) in
    let ret_out =
      match Calling_conv.classify step_ret_layout with
      | Indirect -> Some (Builder.add_param b (Ptr Raw))
      | Unit | Scalar _ | Ptr -> None
    in
    let entry, _ = Builder.new_block b () in
    Builder.switch_to b entry;
    if is_last
       && k = 0
       && (not info.has_env)
       && not (Calling_conv.is_indirect param_layouts.(0))
    then (
      let arg_vals =
        match arg_param with
        | `Unit -> []
        | `Scalar (v, _) | `Ptr v | `Indirect v -> [ v ]
      in
      let ret_vals = Option.to_list ret_out in
      Builder.terminate
        b
        (Tail_call
           { callee = Direct info.direct_id; args = arg_vals @ ret_vals });
      Prog_ctx.define_fn prog (Builder.finalize b ~entry))
    else (
      Option.iter info.owner_cell ~f:(hold_owner b);
      let env_off = Builder.alloc_frame_ptr b in
      Builder.store_frame_ptr b env_off env_param;
      let arg_loc = materialize_arg_to_loc b param_layouts.(k) arg_param in
      let fn_ctx =
        make_simple_fn_ctx
          ~prog
          ~b
          ~ret_layout:step_ret_layout
          ~ret_out
          ~alloc_ret_dst:false
      in
      let get_prev_env_and_args () =
        let prev_blk = Builder.load_frame_ptr b env_off in
        let prev_raw = Builder.as_raw b prev_blk in
        if k = 0
        then Builder.ptr_add_const b Raw prev_raw 8, [||]
        else (
          let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
          let prev_env_slot, prev_arg_slots, _prev_frame =
            partial_payload_layout ~env_layout:fn.env_layout prev_layouts
          in
          let payload_base = Builder.ptr_add_const b Raw prev_raw 8 in
          let env_addr =
            Builder.ptr_add_const b Raw payload_base prev_env_slot.offset
          in
          let prev_args =
            Array.map prev_arg_slots ~f:(fun ps ->
              { Lower_prim.Arg_loc.layout = ps.layout
              ; addr = Builder.ptr_add_const b Raw payload_base ps.offset
              })
          in
          env_addr, prev_args)
      in
      if not is_last
      then (
        let placement =
          if k < Array.length fn.partials
          then fn.partials.(k)
          else Compiled.Placement.Heap
        in
        let next_layouts = Array.sub param_layouts ~pos:0 ~len:(k + 1) in
        let next_env_slot, next_arg_slots, next_frame =
          partial_payload_layout ~env_layout:fn.env_layout next_layouts
        in
        let next_words = Frame_layout.size_words next_frame in
        let hdr =
          callable_block_header
            prog
            b
            ~payload_words:next_words
            ~payload_bitmap:next_frame.ptr_bitmap
            ~owner_words:(owner_words info)
        in
        let is_region =
          match placement with
          | Region | Caller_region -> true
          | Heap -> false
        in
        let has_any_ptrs =
          Layout.has_ptrs fn.env_layout
          || Array.exists next_layouts ~f:Layout.has_ptrs
        in
        let blk =
          if is_region
          then Fn_ctx.alloc_with_header fn_ctx ~placement:Region hdr
          else if not has_any_ptrs
          then Fn_ctx.alloc_with_header fn_ctx ~placement:Heap hdr
          else (
            let check_env, check_prev_args = get_prev_env_and_args () in
            let ptr_bitmaps =
              ((check_env, Layout.ptr_bitmap fn.env_layout)
               :: (Array.to_list check_prev_args
                   |> List.map ~f:(fun (pa : Lower_prim.Arg_loc.t) ->
                     pa.addr, Layout.ptr_bitmap pa.layout)))
              @ [ arg_loc.addr, Layout.ptr_bitmap arg_loc.layout ]
            in
            alloc_checked_for_ds_ptrs b ~placement:Heap ~hdr ~ptr_bitmaps)
        in
        let blk_raw = Builder.as_raw b blk in
        store_owner b info ~blk_raw ~size_words:(1 + next_words);
        let next_fn_ptr =
          Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(k + 1))
        in
        Builder.store b ~ptr:blk_raw ~offset:0 ~value:next_fn_ptr (Ptr Raw);
        let dst_base = Builder.ptr_add_const b Raw blk_raw 8 in
        let src_env, prev_args = get_prev_env_and_args () in
        Builder.copy_layout
          b
          fn.env_layout
          ~src:src_env
          ~dst:(Builder.ptr_add_const b Raw dst_base next_env_slot.offset);
        Array.iteri prev_args ~f:(fun i pa ->
          let ns = next_arg_slots.(i) in
          Builder.copy_layout
            b
            pa.layout
            ~src:pa.addr
            ~dst:(Builder.ptr_add_const b Raw dst_base ns.offset));
        let last_ns = next_arg_slots.(k) in
        Builder.copy_layout
          b
          arg_loc.layout
          ~src:arg_loc.addr
          ~dst:(Builder.ptr_add_const b Raw dst_base last_ns.offset);
        Builder.terminate b (Return (Some blk));
        Prog_ctx.define_fn prog (Builder.finalize b ~entry))
      else (
        let src_env, prev_args = get_prev_env_and_args () in
        let env_call_args = if info.has_env then [ src_env ] else [] in
        let prev_call_args =
          Array.to_list prev_args
          |> List.concat_map ~f:(fun (pa : Lower_prim.Arg_loc.t) ->
            Fn_ctx.emit_arg_values fn_ctx pa.layout ~src:pa.addr)
        in
        let last_call_args =
          Fn_ctx.emit_arg_values fn_ctx arg_loc.layout ~src:arg_loc.addr
        in
        let ret_vals = Option.to_list ret_out in
        let call_args =
          env_call_args @ prev_call_args @ last_call_args @ ret_vals
        in
        Builder.terminate
          b
          (Tail_call { callee = Direct info.direct_id; args = call_args });
        Prog_ctx.define_fn prog (Builder.finalize b ~entry))))
;;

let runtime_call b fn args = Builder.emit_void b (Runtime_call { fn; args })

let cstr_arg (prog : Prog_ctx.t) b text =
  Builder.emit_val b (Ptr Raw) (Static_addr (Prog_ctx.intern_cstr prog text))
;;

let take_pending_exn b =
  Builder.emit_val
    b
    (Ptr Gc)
    (Runtime_call { fn = Take_pending_exn; args = [] })
;;

(* Pushes [slot] and continues in the block where it was not raised to, after
   calling [on_raise] in the block it was. *)
let with_exn_frame b slot ~on_raise =
  Builder.emit_void b (Exn_push slot);
  let sj = Builder.emit_val b I32 (Exn_setjmp slot) in
  let is_normal = Builder.icmp b Eq sj (Builder.const_i32 b 0l) in
  let normal_bb, _ = Builder.new_block b () in
  let raised_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = is_normal
       ; then_ = normal_bb
       ; then_args = []
       ; else_ = raised_bb
       ; else_args = []
       });
  Builder.switch_to b raised_bb;
  on_raise ();
  Builder.switch_to b normal_bb
;;

let lower_global_init
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(region_summary : Region_summary.t)
  (g : Compiled.Global.t)
  ~boxed_mut
  ~data_g
  ~state_g
  ~init_fn
  ~force_fn
  ~init_expr
  ~init_loc
  ~(frame : Frame_layout.t)
  =
  let b =
    Builder.create
      ~id:force_fn
      ~name:
        (sprintf "force_global_%s_%d" g.name (Compiled.Global_id.to_int g.id))
      ~ret:None
  in
  let from_user = Builder.add_param b I8 in
  let call_loc = Builder.add_param b (Ptr Raw) in
  let frame_has_ptrs = not (Bitmap.is_empty frame.ptr_bitmap) in
  let frame_base : Slot_base.t =
    if frame.bytes = 0
    then None_
    else if frame_has_ptrs
    then
      Frame
        (Builder.alloc_frame_region
           b
           ~bytes:frame.bytes
           ~ptr_bitmap:frame.ptr_bitmap)
    else Scalar (Builder.alloc_scalar_slot b ~bytes:frame.bytes ~align:8)
  in
  let needs_region =
    Region_summary.body_needs_region region_summary init_expr
  in
  let fn_region_slot =
    if needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let exn_slot = Builder.alloc_exn_slot b in
  let entry_bb, _ = Builder.new_block b () in
  let owner_cell =
    match prog.jit_run, Eval_lower.global_owner prog.eval_lower g.id with
    | Some { owner_cell; _ }, Some _ -> Some owner_cell
    | Some _, None | None, _ -> None
  in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = None
    ; loop_header = None
    ; frame_base
    ; frame_has_ptrs
    ; env_base = None_
    ; env_layout = Eval_slot.unit_layout
    ; param_slots = [||]
    ; fn_region_slot
    ; inner_regions = ref []
    ; machine_blocks = ref [||]
    ; ret_layout = Eval_slot.unit_layout
    ; ret_out = None
    ; ret_dst_base = None_
    ; opaque_constants = false
    ; owner_cell
    }
  in
  Builder.switch_to b entry_bb;
  Option.iter owner_cell ~f:(hold_owner b);
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_addr state_g) in
  let state = Builder.load b ~ptr:state_addr ~offset:0 I8 in
  let done_bb, _ = Builder.new_block b () in
  let cycle_bb, _ = Builder.new_block b () in
  let failed_bb, _ = Builder.new_block b () in
  let run_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Switch
       { scrutinee = state
       ; cases =
           [ Int64.of_int Global_init_state.evaluated, done_bb, []
           ; Int64.of_int Global_init_state.evaluating, cycle_bb, []
           ; Int64.of_int Global_init_state.failed, failed_bb, []
           ]
       ; default = run_bb
       ; default_args = []
       });
  Builder.switch_to b cycle_bb;
  let cycle_msg =
    cstr_arg
      prog
      b
      (sprintf
         "%s is used before its value is defined (a value may not depend on \
          itself)"
         g.name)
  in
  runtime_call b Runtime_error [ call_loc; cycle_msg ];
  Builder.terminate b Unreachable;
  Builder.switch_to b failed_bb;
  let init_loc_str =
    if Loc.equal init_loc Loc.none then "" else Loc.to_string init_loc
  in
  let init_loc_ptr = cstr_arg prog b init_loc_str in
  let failed_msg =
    cstr_arg prog b (sprintf "Initialization of %s failed" g.name)
  in
  runtime_call b Runtime_error [ init_loc_ptr; failed_msg ];
  Builder.terminate b Unreachable;
  Builder.switch_to b run_bb;
  Builder.store
    b
    ~ptr:state_addr
    ~offset:0
    ~value:(Builder.const_i8 b Global_init_state.evaluating)
    I8;
  with_exn_frame b exn_slot ~on_raise:(fun () ->
    let ptr_bm =
      if boxed_mut then Bitmap.single 0 else Layout.ptr_bitmap g.layout
    in
    if not (Bitmap.is_empty ptr_bm)
    then (
      let dst_g = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
      Builder.zero_ptr_offsets
        b
        ~dst:dst_g
        (Bitmap.to_word_indices ptr_bm |> List.map ~f:(fun w -> w * 8)));
    let fail_state_addr = Builder.emit_val b (Ptr Raw) (Global_addr state_g) in
    Builder.store
      b
      ~ptr:fail_state_addr
      ~offset:0
      ~value:(Builder.const_i8 b Global_init_state.failed)
      I8;
    let is_user = Builder.icmp b Ne from_user (Builder.const_i8 b 0) in
    let user_fail_bb, _ = Builder.new_block b () in
    let reraise_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = is_user
         ; then_ = user_fail_bb
         ; then_args = []
         ; else_ = reraise_bb
         ; else_args = []
         });
    Builder.switch_to b user_fail_bb;
    Builder.terminate b (Jump { target = failed_bb; args = [] });
    Builder.switch_to b reraise_bb;
    let exn_ptr = take_pending_exn b in
    Builder.terminate b (Raise exn_ptr));
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  let dst =
    if boxed_mut
    then (
      let blk = Fn_ctx.alloc_layout_block ctx ~placement:Heap g.layout in
      let cell_slot = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
      Builder.store b ~ptr:cell_slot ~offset:0 ~value:blk (Ptr Gc);
      Builder.as_raw b blk)
    else if Layout.bytes g.layout = 0
    then Builder.null_ptr b Raw
    else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
  in
  let%map () =
    lower_expr ctx ~static_lift init_expr ~tail:false ~dst_layout:g.layout ~dst
  in
  if not (Builder.is_terminated b)
  then (
    Fn_ctx.exit_fn_region ctx;
    Builder.emit_void b (Exn_pop exn_slot);
    let done_state_addr = Builder.emit_val b (Ptr Raw) (Global_addr state_g) in
    Builder.store
      b
      ~ptr:done_state_addr
      ~offset:0
      ~value:(Builder.const_i8 b Global_init_state.evaluated)
      I8;
    Builder.terminate b (Jump { target = done_bb; args = [] }));
  Builder.switch_to b done_bb;
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb);
  (* Top-level initializer [() -> void] called by [stag_main]. *)
  let wb =
    Builder.create
      ~id:init_fn
      ~name:
        (sprintf "init_global_%s_%d" g.name (Compiled.Global_id.to_int g.id))
      ~ret:None
  in
  let wb_entry, _ = Builder.new_block wb () in
  Builder.switch_to wb wb_entry;
  let empty_loc = cstr_arg prog wb "" in
  Builder.emit_void
    wb
    (Direct_call
       { callee = force_fn; args = [ Builder.const_i8 wb 0; empty_loc ] });
  Builder.terminate wb (Return None);
  Prog_ctx.define_fn prog (Builder.finalize wb ~entry:wb_entry)
;;

let lower_extra_unit
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(region_summary : Region_summary.t)
  ~name
  ?(opaque_constants = false)
  ?owner_cell
  ?(params = [])
  ?(prologue = fun (_ : Fn_ctx.t) (_ : Vreg.t list) -> ())
  ?(epilogue = fun (_ : Fn_ctx.t) ~dst:(_ : Vreg.t) -> ())
  (unit_ : Compiled.Expr_unit.t)
  : Fn_id.t Or_error.t
  =
  let fid = Prog_ctx.reserve_fn_id prog in
  let b = Builder.create ~id:fid ~name ~ret:None in
  let params = List.map params ~f:(Builder.add_param b) in
  let frame_has_ptrs = not (Bitmap.is_empty unit_.frame.ptr_bitmap) in
  let frame_base : Slot_base.t =
    if unit_.frame.bytes = 0
    then None_
    else if frame_has_ptrs
    then
      Frame
        (Builder.alloc_frame_region
           b
           ~bytes:unit_.frame.bytes
           ~ptr_bitmap:unit_.frame.ptr_bitmap)
    else Scalar (Builder.alloc_scalar_slot b ~bytes:unit_.frame.bytes ~align:8)
  in
  let needs_region =
    Region_summary.body_needs_region region_summary unit_.body
  in
  let fn_region_slot =
    if needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let res_base : Slot_base.t =
    let total_bytes = Layout.bytes unit_.result_layout in
    if total_bytes = 0
    then None_
    else if Layout.has_ptrs unit_.result_layout
    then Frame (Builder.alloc_frame_layout b unit_.result_layout)
    else
      Scalar
        (Builder.alloc_scalar_slot
           b
           ~bytes:(round_up_word total_bytes)
           ~align:(Int.max 8 (Layout.align unit_.result_layout)))
  in
  let entry_bb, _ = Builder.new_block b () in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = None
    ; loop_header = None
    ; frame_base
    ; frame_has_ptrs
    ; env_base = None_
    ; env_layout = Eval_slot.unit_layout
    ; param_slots = [||]
    ; fn_region_slot
    ; inner_regions = ref []
    ; machine_blocks = ref [||]
    ; ret_layout = Eval_slot.unit_layout
    ; ret_out = None
    ; ret_dst_base = None_
    ; opaque_constants
    ; owner_cell
    }
  in
  Builder.switch_to b entry_bb;
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  prologue ctx params;
  let dst = Slot_base.emit b res_base in
  let%map () =
    lower_expr
      ctx
      ~static_lift
      unit_.body
      ~tail:false
      ~dst_layout:unit_.result_layout
      ~dst
  in
  if not (Builder.is_terminated b)
  then (
    epilogue ctx ~dst;
    Fn_ctx.exit_fn_region ctx;
    Builder.terminate b (Return None));
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb);
  fid
;;

let collect_reachable_new
  ~visited:(visited_fns, visited_globals)
  ~runtime_codegen
  (eval_lower : Eval_lower.t)
  ~(persistent_lift : Persistent_lift.t)
  ~root_globals
  ~(extra_units : (string * Compiled.Expr_unit.t) list)
  : (Compiled.Fn.t list * Compiled.Global.t list * Compiled.Fn_id.Hash_set.t)
      Or_error.t
  =
  let already_fns = Hash_set.copy visited_fns in
  let already_globals = Hash_set.copy visited_globals in
  let closure_used = Compiled.Fn_id.Hash_set.create () in
  let fn_queue = Queue.create () in
  let global_queue = Queue.create () in
  let mark_fn fid =
    if not (Hash_set.mem visited_fns fid)
    then (
      Hash_set.add visited_fns fid;
      Queue.enqueue fn_queue fid)
  in
  let mark_closure fid =
    mark_fn fid;
    Hash_set.add closure_used fid
  in
  let mark_global gid =
    if not (Hash_set.mem visited_globals gid)
    then (
      Hash_set.add visited_globals gid;
      Queue.enqueue global_queue gid)
  in
  let rec scan_expr ~current_fn (e : Compiled.Expr.t) =
    let go = scan_expr ~current_fn in
    match e with
    | Lit _
    | Local _
    | Capture _
    | Free_var _
    | Prim_val _
    | Intrinsic_val _
    | External_val _
    | Type_val _
    | Expect _
    | Error _
    | Empty_cell _ -> ()
    | Self_closure -> Option.iter current_fn ~f:mark_closure
    | Global { id; _ } ->
      mark_global id;
      (match (Eval_lower.global eval_lower id).kind with
       | Function fid -> mark_closure fid
       | Value _ | Persistent _ -> ())
    | Make_closure { fn; captures; _ } ->
      mark_closure fn;
      Array.iter captures ~f:(fun (cap : Compiled.Capture.t) ->
        match cap.src with
        | Self_closure -> Option.iter current_fn ~f:mark_closure
        | Local _ | Outer_capture _ -> ())
    | Call_direct { fn; args; _ } ->
      mark_fn fn;
      Array.iter args ~f:go
    | Call_indirect { fn; arg; _ } ->
      go fn;
      go arg
    | Prim_op { args; _ }
    | Prim_call { args; _ }
    | Prim_partial { args; _ }
    | Intrinsic_call { args; _ }
    | Intrinsic_partial { args; _ }
    | External_call { args; _ } -> Array.iter args ~f:go
    | Ptr_make { value; _ } | Box_make { value; _ } -> go value
    | Tuple items | Record items -> Array.iter items ~f:(fun (_, sub) -> go sub)
    | Array { items; _ } -> Array.iter items ~f:go
    | Array_index { arr; idx; _ } ->
      go arr;
      go idx
    | Element_addr { arr; idx; _ } ->
      go arr;
      go idx
    | Interior { base; _ } -> go base
    | Interior_at { base; offset; _ } ->
      go base;
      go offset
    | Array_index_set { arr; idx; value; _ } ->
      go arr;
      go idx;
      go value
    | Record_update { base; updates; _ } ->
      go base;
      Array.iter updates ~f:(fun (_, sub) -> go sub)
    | Poly_extend { added; base; _ } ->
      Array.iter added ~f:(fun (_, _, sub) -> go sub);
      go base
    | Poly_restrict { base; _ } | Field { expr = base; _ } -> go base
    | Construct { args; _ } | Construct_exn { args; _ } ->
      Array.iter args ~f:(fun (_, _, sub) -> go sub)
    | Deref { ptr; _ } -> go ptr
    | Store { ptr; value; _ } ->
      go ptr;
      go value
    | Let { body; in_; _ }
    | Let_mut { body; in_; _ }
    | Let_mut_cell { body; in_; _ } ->
      go body;
      go in_
    | Assign_local { value; _ } -> go value
    | Assign_global { global; value; _ } ->
      mark_global global;
      go value
    | Seq { first; second; _ } ->
      go first;
      go second
    | Region { body; _ } | Exclave body -> go body
    | Machine { entry; blocks } ->
      go entry;
      Array.iter blocks ~f:go
    | Goto _ -> ()
    | Match { scrutinee; cases; exception_cases; _ } ->
      go scrutinee;
      let rec scan_pat (p : Compiled.Pattern.t) =
        match p with
        | Dynamic_exception { tag; args; _ } ->
          (match tag with
           | Local (Global { id; _ })
           | Package_slot { pkg = Global { id; _ }; _ } -> mark_global id
           | Local (Local _ | Outer_capture _)
           | Package_slot { pkg = Local _ | Outer_capture _; _ } -> ());
          Array.iter args ~f:(fun (_, sub) -> scan_pat sub)
        | Tuple args
        | Record args
        | Construct { args; _ }
        | Construct_exn { args; _ } ->
          Array.iter args ~f:(fun (_, sub) -> scan_pat sub)
        | Array { items; _ } -> Array.iter items ~f:scan_pat
        | Deref { inner; _ } -> scan_pat inner
        | Poly_record_rest { fields; _ } ->
          Array.iter fields ~f:(fun (_, sub) -> scan_pat sub)
        | Or (l, r) ->
          scan_pat l;
          scan_pat r
        | Any | Never | Bind _ | Bind_variant_narrow _ | Lit _ | Error _ -> ()
      in
      Array.iter cases ~f:(fun (c : Compiled.Match_case.t) ->
        scan_pat c.pattern;
        go c.body);
      Array.iter exception_cases ~f:(fun (c : Compiled.Match_case.t) ->
        scan_pat c.pattern;
        go c.body)
    | Pack { slots; _ } ->
      Array.iter slots ~f:(fun (_, slot_op) ->
        match slot_op with
        | Val { expr; _ }
        | Unsized_val_inline { expr; _ }
        | Exn_tag_expr { expr; _ } -> go expr
        | Mut_global { global; _ } -> mark_global global
        | Unsized_val_pkg_slot { pkg; _ }
        | Mut_pkg_slot { pkg; _ }
        | Exn_pkg_slot { pkg; _ } -> go pkg
        | Mut_local _ | Mut_local_inline _ | Mut_capture _ | Exn_static _ -> ())
    | Package_get { pkg; _ }
    | Package_get_mut { pkg; _ }
    | Package_addr_inline { pkg; _ }
    | Package_addr_ptr { pkg; _ } -> go pkg
    | Package_set_mut { pkg; value; _ } ->
      go pkg;
      go value
    | Fresh_exn _ -> ()
    | Dynamic_exn_construct { source; args; _ } ->
      (match source with
       | Static _ -> ()
       | Tag_expr { expr; _ } -> go expr
       | Pkg_slot { pkg; _ } -> go pkg);
      Array.iter args ~f:(fun (_, _, sub) -> go sub)
    | Quote { splices; captures; _ } ->
      Array.iter splices ~f:(fun (sub, _, _) -> go sub);
      let rec scan_captures caps =
        Array.iter caps ~f:(fun (cap : Compiled.Quote_capture.t) ->
          match cap.kind with
          | Fn { fn_id; _ } -> mark_closure fn_id
          | Value { src = Self_closure; _ } ->
            Option.iter current_fn ~f:mark_closure
          | Persistent_value { global; _ } ->
            if runtime_codegen then mark_global global
          | Value _ -> ()
          | Generic_fn { captures; _ } | Generic_value { captures; _ } ->
            scan_captures captures)
      in
      scan_captures captures
  in
  List.iter root_globals ~f:mark_global;
  List.iter extra_units ~f:(fun (_, (u : Compiled.Expr_unit.t)) ->
    scan_expr ~current_fn:None u.body);
  let rec drain () =
    if Queue.is_empty fn_queue && Queue.is_empty global_queue
    then Ok ()
    else (
      let%bind () =
        let rec drain_globals () =
          match Queue.dequeue global_queue with
          | None -> Ok ()
          | Some gid ->
            let g = Eval_lower.global eval_lower gid in
            let%bind () =
              match g.kind with
              | Function fid ->
                mark_fn fid;
                Ok ()
              | Value { init; _ } ->
                scan_expr ~current_fn:None init;
                Ok ()
              | Persistent ident ->
                Persistent_lift.collect_reachable_fns
                  persistent_lift
                  g
                  ~ident
                  ~mark_fn:mark_closure
            in
            drain_globals ()
        in
        drain_globals ()
      in
      while not (Queue.is_empty fn_queue) do
        let fid = Queue.dequeue_exn fn_queue in
        let fn = Eval_lower.fn eval_lower fid in
        scan_expr ~current_fn:(Some fid) fn.body
      done;
      drain ())
  in
  let%map () = drain () in
  let fns =
    Hash_set.to_list visited_fns
    |> List.filter ~f:(fun fid -> not (Hash_set.mem already_fns fid))
    |> List.sort ~compare:Compiled.Fn_id.compare
    |> List.map ~f:(Eval_lower.fn eval_lower)
  in
  let globals =
    Hash_set.to_list visited_globals
    |> List.filter ~f:(fun gid -> not (Hash_set.mem already_globals gid))
    |> List.sort ~compare:Compiled.Global_id.compare
    |> List.map ~f:(Eval_lower.global eval_lower)
  in
  fns, globals, closure_used
;;

let dedup_idents idents =
  let seen = Typed.Toplevel_ident.Hash_set.create () in
  List.filter idents ~f:(fun ident ->
    if Hash_set.mem seen ident
    then false
    else (
      Hash_set.add seen ident;
      true))
;;

module Harness = struct
  module Exceptions = struct
    type t = (Canonical_name.t * char) Int.Map.t
  end

  module Bench_session = struct
    type t =
      { param : (Typed.Ident.t * Typed.Expr.t) option
      ; body : Typed.Expr.t
      }
  end

  type t =
    | Expect_tests of Typed.Expr.t list
    | Bench_server of Bench_session.t list
end

module Harness_units = struct
  type t =
    | No_harness
    | Tests of Compiled.Expr_unit.t list
    | Benches of (Compiled.Expr_unit.t option * Compiled.Expr_unit.t) list

  let compile eval_lower : Harness.t option -> t Or_error.t = function
    | None -> Ok No_harness
    | Some (Expect_tests tests) ->
      let%map units =
        List.map tests ~f:(Eval_lower.compile_expr eval_lower) |> Or_error.all
      in
      Tests units
    | Some (Bench_server sessions) ->
      let%map units =
        List.map sessions ~f:(fun { param; body } ->
          match param with
          | None ->
            let%map body = Eval_lower.compile_expr eval_lower body in
            None, body
          | Some (ident, arg) ->
            let%bind arg_unit = Eval_lower.compile_expr eval_lower arg in
            let%map body =
              Eval_lower.compile_expr
                eval_lower
                ~bindings:[ ident, arg.ty ]
                body
            in
            Some arg_unit, body)
        |> Or_error.all
      in
      Benches units
  ;;

  let all = function
    | No_harness -> []
    | Tests units -> units
    | Benches units ->
      List.concat_map units ~f:(fun (arg, body) ->
        Option.to_list arg @ [ body ])
  ;;
end

let call_init_fns b init_fns =
  List.iter init_fns ~f:(fun fid ->
    Builder.emit_void b (Direct_call { callee = fid; args = [] }))
;;

(* Runs the tests the host asks for, each between markers, reporting an
   exception it raises, see [c_runtime/stag_harness.c]. *)
let lower_test_main (prog : Prog_ctx.t) ~entry_fn ~init_fns ~test_fns =
  let b = Builder.create ~id:entry_fn ~name:"stag_main" ~ret:None in
  let entry_bb, _ = Builder.new_block b () in
  Builder.switch_to b entry_bb;
  runtime_call b Test_init [];
  call_init_fns b init_fns;
  runtime_call b Test_marker [ cstr_arg prog b "ready" ];
  let exn_slot = Builder.alloc_exn_slot b in
  let loop_bb, _ = Builder.new_block b () in
  let dispatch_bb, _ = Builder.new_block b () in
  let unknown_bb, _ = Builder.new_block b () in
  let exit_bb, _ = Builder.new_block b () in
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b loop_bb;
  let index =
    Builder.emit_val b I64 (Runtime_call { fn = Test_next_index; args = [] })
  in
  Builder.terminate
    b
    (Branch
       { cond = Builder.icmp b Slt index (Builder.const_int b 0)
       ; then_ = exit_bb
       ; then_args = []
       ; else_ = dispatch_bb
       ; else_args = []
       });
  let cases =
    List.mapi test_fns ~f:(fun i fid ->
      let run_bb, _ = Builder.new_block b () in
      Builder.switch_to b run_bb;
      runtime_call b Test_marker [ cstr_arg prog b (sprintf "start %d" i) ];
      with_exn_frame b exn_slot ~on_raise:(fun () ->
        let exn = take_pending_exn b in
        runtime_call
          b
          Test_marker_exn
          [ cstr_arg prog b (sprintf "exn %d" i); exn ];
        Builder.terminate b (Jump { target = loop_bb; args = [] }));
      Builder.emit_void b (Direct_call { callee = fid; args = [] });
      Builder.emit_void b (Exn_pop exn_slot);
      runtime_call b Test_marker [ cstr_arg prog b (sprintf "end %d" i) ];
      Builder.terminate b (Jump { target = loop_bb; args = [] });
      Int64.of_int i, run_bb, [])
  in
  Builder.switch_to b dispatch_bb;
  Builder.terminate
    b
    (Switch
       { scrutinee = index; cases; default = unknown_bb; default_args = [] });
  Builder.switch_to b unknown_bb;
  runtime_call b Test_marker [ cstr_arg prog b "unknown" ];
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b exit_bb;
  runtime_call b Test_marker [ cstr_arg prog b "done" ];
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;

(* Replies [ready], then runs batches of iterations of [call_body] until the
   next command is not [run]. *)
let lower_session_loop b ~call_body =
  runtime_call b Bench_ready [];
  let loop_bb, _ = Builder.new_block b () in
  let run_bb, _ = Builder.new_block b () in
  let iter_bb, iter_params = Builder.new_block b ~params:[ I64 ] () in
  let body_bb, body_params = Builder.new_block b ~params:[ I64 ] () in
  let stop_bb, _ = Builder.new_block b () in
  let exit_bb, _ = Builder.new_block b () in
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b loop_bb;
  let n =
    Builder.emit_val b I64 (Runtime_call { fn = Bench_next_run; args = [] })
  in
  Builder.terminate
    b
    (Branch
       { cond = Builder.icmp b Slt n (Builder.const_int b 0)
       ; then_ = exit_bb
       ; then_args = []
       ; else_ = run_bb
       ; else_args = []
       });
  Builder.switch_to b run_bb;
  runtime_call b Bench_start [];
  Builder.terminate
    b
    (Jump { target = iter_bb; args = [ Builder.const_int b 0 ] });
  Builder.switch_to b iter_bb;
  let i = List.hd_exn iter_params in
  Builder.terminate
    b
    (Branch
       { cond = Builder.icmp b Slt i n
       ; then_ = body_bb
       ; then_args = [ i ]
       ; else_ = stop_bb
       ; else_args = []
       });
  Builder.switch_to b body_bb;
  let i = List.hd_exn body_params in
  call_body ();
  Builder.terminate
    b
    (Jump
       { target = iter_bb
       ; args = [ Builder.binop b I64 Add i (Builder.const_int b 1) ]
       });
  Builder.switch_to b stop_bb;
  runtime_call b Bench_stop [];
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b exit_bb
;;

(* Serves the sessions [session_fns] by index, reporting an exception one
   raises, see [c_runtime/stag_harness.c]. *)
let lower_bench_main (prog : Prog_ctx.t) ~entry_fn ~init_fns ~session_fns =
  let b = Builder.create ~id:entry_fn ~name:"stag_main" ~ret:None in
  let entry_bb, _ = Builder.new_block b () in
  Builder.switch_to b entry_bb;
  call_init_fns b init_fns;
  runtime_call b Bench_ready [];
  let exn_slot = Builder.alloc_exn_slot b in
  let loop_bb, _ = Builder.new_block b () in
  let dispatch_bb, _ = Builder.new_block b () in
  let exit_bb, _ = Builder.new_block b () in
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b loop_bb;
  let k =
    Builder.emit_val b I64 (Runtime_call { fn = Bench_next_session; args = [] })
  in
  Builder.terminate
    b
    (Branch
       { cond = Builder.icmp b Slt k (Builder.const_int b 0)
       ; then_ = exit_bb
       ; then_args = []
       ; else_ = dispatch_bb
       ; else_args = []
       });
  Builder.switch_to b dispatch_bb;
  with_exn_frame b exn_slot ~on_raise:(fun () ->
    runtime_call b Bench_exn [ take_pending_exn b ];
    Builder.terminate b (Jump { target = loop_bb; args = [] }));
  List.iteri session_fns ~f:(fun i fid ->
    let call_bb, _ = Builder.new_block b () in
    let next_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = Builder.icmp b Eq k (Builder.const_int b i)
         ; then_ = call_bb
         ; then_args = []
         ; else_ = next_bb
         ; else_args = []
         });
    Builder.switch_to b call_bb;
    Builder.emit_void b (Direct_call { callee = fid; args = [] });
    Builder.emit_void b (Exn_pop exn_slot);
    Builder.terminate b (Jump { target = loop_bb; args = [] });
    Builder.switch_to b next_bb);
  Builder.emit_void b (Exn_pop exn_slot);
  Builder.terminate b (Jump { target = loop_bb; args = [] });
  Builder.switch_to b exit_bb;
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;

(* A session's function: evaluates the argument, if any, in its frame, then
   serves batches of iterations of the body, which is given the argument. *)
let lower_bench_session
  (prog : Prog_ctx.t)
  ~static_lift
  ~region_summary
  ~index
  (arg, (body : Compiled.Expr_unit.t))
  =
  let lower_unit = lower_extra_unit prog ~static_lift ~region_summary in
  let epilogue (ctx : Fn_ctx.t) ~dst =
    opaque_layout ctx.b body.result_layout ~dst
  in
  match arg with
  | None ->
    let%map body_fid =
      lower_unit
        ~name:(sprintf "bench_body_%d" index)
        ~opaque_constants:true
        ~epilogue
        body
    in
    let fid = Prog_ctx.reserve_fn_id prog in
    let b =
      Builder.create ~id:fid ~name:(sprintf "bench_session_%d" index) ~ret:None
    in
    let entry_bb, _ = Builder.new_block b () in
    Builder.switch_to b entry_bb;
    lower_session_loop b ~call_body:(fun () ->
      Builder.emit_void b (Direct_call { callee = body_fid; args = [] }));
    Builder.terminate b (Return None);
    Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb);
    fid
  | Some (arg : Compiled.Expr_unit.t) ->
    let prologue (ctx : Fn_ctx.t) params =
      match params with
      | [ src ] ->
        Array.iter body.bindings ~f:(fun (_, slot) ->
          let dst = Fn_ctx.slot_addr ctx slot in
          Builder.copy_layout ctx.b slot.layout ~src ~dst;
          opaque_layout ctx.b slot.layout ~dst)
      | _ -> assert false
    in
    let%bind body_fid =
      lower_unit
        ~name:(sprintf "bench_body_%d" index)
        ~opaque_constants:true
        ~params:[ Ptr Raw ]
        ~prologue
        ~epilogue
        body
    in
    lower_unit
      ~name:(sprintf "bench_session_%d" index)
      ~epilogue:(fun ctx ~dst ->
        lower_session_loop ctx.b ~call_body:(fun () ->
          Builder.emit_void
            ctx.b
            (Direct_call { callee = body_fid; args = [ dst ] })))
      arg
;;

(* Lowers the [compiled_fns] and [compiled_globals] newly reachable. *)
let lower_reachable
  (prog : Prog_ctx.t)
  ~static_lift
  ~persistent_lift
  ~(region_summary : Region_summary.t)
  ~freestanding
  ~closure_used
  (compiled_fns : Compiled.Fn.t list)
  (compiled_globals : Compiled.Global.t list)
  =
  (* Pass 1: reserve Core IR Fn_ids, apply wrappers, and static zero-capture
     closures. *)
  List.iter compiled_fns ~f:(fun (fn : Compiled.Fn.t) ->
    let direct_id = Prog_ctx.reserve_fn_id prog in
    let arity = Array.length fn.params in
    let emit_closure = (not freestanding) || Hash_set.mem closure_used fn.id in
    let apply_ids =
      if emit_closure
      then Array.init arity ~f:(fun _ -> Prog_ctx.reserve_fn_id prog)
      else [||]
    in
    let has_env = not (is_layout_empty fn.env_layout) in
    let owner_cell =
      match prog.jit_run, Eval_lower.fn_owner prog.eval_lower fn.id with
      | Some { owner_cell; static_bufs = _ }, Some _ -> Some owner_cell
      | None, _ | Some _, None -> None
    in
    let static_closure =
      if (not emit_closure) || has_env || Option.is_some owner_cell
      then None
      else
        Some
          (Prog_ctx.add_static_scanned
             prog
             ~words:[| Static_data.Word.Fn_addr apply_ids.(0) |]
             ~ptr_bitmap:Bitmap.empty)
    in
    let needs_region = Region_summary.needs_region region_summary fn.id in
    let uses_caller_region =
      Region_summary.uses_caller_region region_summary fn.id
    in
    Hashtbl.set
      prog.eval_fn_map
      ~key:fn.id
      ~data:
        { Fn_info.direct_id
        ; apply_ids
        ; static_closure
        ; has_env
        ; needs_region
        ; uses_caller_region
        ; owner_cell
        });
  (* Reserve Core IR Globals and global init functions. *)
  let const_global_cache = Compiled.Global_id.Table.create () in
  let%bind () =
    List.fold_result
      compiled_globals
      ~init:()
      ~f:(fun () (g : Compiled.Global.t) ->
        match g.kind with
        | Function fn_id ->
          let info = Hashtbl.find_exn prog.eval_fn_map fn_id in
          Hashtbl.set
            prog.eval_global_map
            ~key:g.id
            ~data:(Static_fn info.static_closure);
          Ok ()
        | Value { init = _; mutable_ = true; _ } when not freestanding ->
          let data_g =
            Prog_ctx.add_global
              prog
              ~name:g.name
              ~bytes:8
              ~align:8
              ~ptr_bitmap:(Bitmap.single 0)
              ~mutable_:true
          in
          let state_g =
            Prog_ctx.add_global
              prog
              ~name:(sprintf "%s__init_state" g.name)
              ~bytes:1
              ~align:1
              ~ptr_bitmap:Bitmap.empty
              ~mutable_:true
          in
          let init_fn = Prog_ctx.reserve_fn_id prog in
          let force_fn = Prog_ctx.reserve_fn_id prog in
          Hashtbl.set
            prog.eval_global_map
            ~key:g.id
            ~data:
              (Boxed_mut
                 { data_g
                 ; state_g
                 ; init_fn
                 ; force_fn
                 ; content_layout = g.layout
                 });
          Ok ()
        | Value { init; mutable_; _ } ->
          (match
             Const_scalar_eval.try_eval_global
               ~prog
               ~cache:const_global_cache
               g
               ~init
               ~mutable_
           with
           | Some const_init ->
             let data_g =
               Prog_ctx.add_global_with_init
                 prog
                 ~init:const_init
                 ~name:g.name
                 ~bytes:(Layout.bytes g.layout)
                 ~align:(Layout.align g.layout)
                 ~ptr_bitmap:Bitmap.empty
                 ~mutable_
             in
             Hashtbl.set
               prog.eval_global_map
               ~key:g.id
               ~data:(Const_scalar { data_g; layout = g.layout });
             Ok ()
           | None ->
             if freestanding
             then
               Or_error.error_s
                 [%message
                   "Freestanding compilation failed: reachable toplevel global \
                    requires runtime initialization"
                     ~name:(g.name : string)]
             else (
               let data_g =
                 Prog_ctx.add_global
                   prog
                   ~name:g.name
                   ~bytes:(Layout.bytes g.layout)
                   ~align:(Layout.align g.layout)
                   ~ptr_bitmap:(Layout.ptr_bitmap g.layout)
                   ~mutable_
               in
               let state_g =
                 Prog_ctx.add_global
                   prog
                   ~name:(sprintf "%s__init_state" g.name)
                   ~bytes:1
                   ~align:1
                   ~ptr_bitmap:Bitmap.empty
                   ~mutable_:true
               in
               let init_fn = Prog_ctx.reserve_fn_id prog in
               let force_fn = Prog_ctx.reserve_fn_id prog in
               Hashtbl.set
                 prog.eval_global_map
                 ~key:g.id
                 ~data:
                   (Value
                      { data_g
                      ; state_g
                      ; init_fn
                      ; force_fn = Some force_fn
                      ; layout = g.layout
                      });
               Ok ()))
        | Persistent _ ->
          if freestanding
          then
            Or_error.error_s
              [%message
                "Freestanding compilation failed: reachable persistent global \
                 requires runtime initialization"
                  ~name:(g.name : string)]
          else (
            let data_g =
              Prog_ctx.add_global
                prog
                ~name:g.name
                ~bytes:(Layout.bytes g.layout)
                ~align:(Layout.align g.layout)
                ~ptr_bitmap:(Layout.ptr_bitmap g.layout)
                ~mutable_:false
            in
            let state_g =
              Prog_ctx.add_global
                prog
                ~name:(sprintf "%s__init_state" g.name)
                ~bytes:1
                ~align:1
                ~ptr_bitmap:Bitmap.empty
                ~mutable_:true
            in
            let init_fn = Prog_ctx.reserve_fn_id prog in
            Hashtbl.set
              prog.eval_global_map
              ~key:g.id
              ~data:
                (Value
                   { data_g
                   ; state_g
                   ; init_fn
                   ; force_fn = None
                   ; layout = g.layout
                   });
            Ok ()))
  in
  (* Pass 2: lower all user functions and their apply wrappers. *)
  let%bind () =
    List.fold_result compiled_fns ~init:() ~f:(fun () fn ->
      let%map () = lower_user_fn prog ~static_lift fn in
      lower_user_fn_apply_wrappers prog fn)
  in
  let callable_chains : Persistent_lift.Callable_chains.t =
    { prim = get_prim_apply_chain prog
    ; intrinsic =
        (fun ~intrinsic ~intrinsic_info ~param_layouts ~result_layout ->
          get_intrinsic_apply_chain
            prog
            ~static_lift
            ~loc:None
            ~intrinsic
            ~intrinsic_info
            ~param_layouts
            ~result_layout
            ~placement:Heap)
    ; extern = get_extern_apply_chain prog
    }
  in
  (* Pass 3: lower all global initializers. *)
  let%bind () =
    List.fold_result
      compiled_globals
      ~init:()
      ~f:(fun () (g : Compiled.Global.t) ->
        match g.kind, Hashtbl.find_exn prog.eval_global_map g.id with
        | Function _, Static_fn _ -> Ok ()
        | Value _, Const_scalar _ -> Ok ()
        | ( Value { init; frame; loc; mutable_ = _ }
          , Value
              { data_g; state_g; init_fn; force_fn = Some force_fn; layout = _ }
          ) ->
          lower_global_init
            prog
            ~static_lift
            ~region_summary
            g
            ~boxed_mut:false
            ~data_g
            ~state_g
            ~init_fn
            ~force_fn
            ~init_expr:init
            ~init_loc:loc
            ~frame
        | ( Value { init; frame; loc; mutable_ = _ }
          , Boxed_mut { data_g; state_g; init_fn; force_fn; content_layout = _ }
          ) ->
          lower_global_init
            prog
            ~static_lift
            ~region_summary
            g
            ~boxed_mut:true
            ~data_g
            ~state_g
            ~init_fn
            ~force_fn
            ~init_expr:init
            ~init_loc:loc
            ~frame
        | ( Persistent ident
          , Value { data_g; state_g; init_fn; force_fn = None; layout = _ } ) ->
          Persistent_lift.lower_persistent_global
            persistent_lift
            ~prog
            ~static_lift
            ~callable_chains
            g
            ~ident
            ~data_g
            ~state_g
            ~init_fn
        | _ -> assert false)
  in
  Ok ()
;;

module Lowered = struct
  type t =
    { prog : Prog_ctx.t
    ; static_lift : Static_lift.t
    ; persistent_lift : Persistent_lift.t
    ; visited : Compiled.Fn_id.Hash_set.t * Compiled.Global_id.Hash_set.t
    ; region_summary : Region_summary.t
    (** Of every compiled function lowered and not freed. *)
    }
end

let lower_program
  (eval_lower : Eval_lower.t)
  ~(state : Runtime_state.t option)
  ~freestanding
  ~(toplevels : Typed.Toplevel_ident.t list)
  ~extra_exprs
  ~(harness : Harness.t option)
  ?runtime_codegen
  ?(keep = false)
  ()
  : (Program.t * string Located.t list * Lowered.t) Or_error.t
  =
  Type_desc.catch
  @@ fun () ->
  Timings.record Lower
  @@ fun () ->
  let persistent_lift = Persistent_lift.create ~eval_lower ~state in
  Exn.protect
    ~finally:(fun () ->
      if not keep then Persistent_lift.cleanup persistent_lift)
    ~f:(fun () ->
      let exported = Eval_lower.exported_toplevels eval_lower in
      let root_idents =
        if freestanding
        then if not (List.is_empty exported) then exported else toplevels
        else dedup_idents (toplevels @ exported)
      in
      let%bind toplevel_gids =
        List.fold_result root_idents ~init:[] ~f:(fun acc ident ->
          let%map gid = Eval_lower.specialize_toplevel eval_lower ~ident () in
          gid :: acc)
        >>| List.rev
      in
      let%bind extra_units =
        List.fold_result extra_exprs ~init:[] ~f:(fun acc (name, expr) ->
          let%map u = Eval_lower.compile_expr eval_lower expr in
          (name, u) :: acc)
        >>| List.rev
      in
      let%bind harness_units = Harness_units.compile eval_lower harness in
      let prog =
        Prog_ctx.create
          ~freestanding
          ~expect_points:
            (match harness with
             | Some (Harness.Expect_tests _) -> true
             | None | Some (Bench_server _) -> false)
          ?runtime_codegen
          eval_lower
      in
      let static_lift = Static_lift.create prog in
      let visited =
        Compiled.Fn_id.Hash_set.create (), Compiled.Global_id.Hash_set.create ()
      in
      let%bind compiled_fns, compiled_globals, closure_used =
        collect_reachable_new
          ~visited
          ~runtime_codegen:(Option.is_some prog.runtime_codegen)
          eval_lower
          ~persistent_lift
          ~root_globals:toplevel_gids
          ~extra_units:
            (extra_units
             @ List.map (Harness_units.all harness_units) ~f:(fun u ->
               "harness", u))
      in
      let region_summary = Region_summary.compute compiled_fns in
      let%bind () =
        lower_reachable
          prog
          ~static_lift
          ~persistent_lift
          ~region_summary
          ~freestanding
          ~closure_used
          compiled_fns
          compiled_globals
      in
      (* Pass 4: lower any extra expression units. *)
      let%bind extra_fn_ids =
        List.fold_result extra_units ~init:[] ~f:(fun acc (name, u) ->
          let%map fid =
            lower_extra_unit prog ~static_lift ~region_summary ~name u
          in
          fid :: acc)
        >>| List.rev
      in
      let%map make_main =
        match harness_units with
        | No_harness ->
          Ok
            (fun ~entry_fn ~init_fns ->
              let b = Builder.create ~id:entry_fn ~name:"stag_main" ~ret:None in
              let entry_bb, _ = Builder.new_block b () in
              Builder.switch_to b entry_bb;
              call_init_fns b (init_fns @ extra_fn_ids);
              Builder.terminate b (Return None);
              Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb))
        | Tests units ->
          let%map test_fns =
            List.mapi units ~f:(fun i u ->
              lower_extra_unit
                prog
                ~static_lift
                ~region_summary
                ~name:(sprintf "expect_test_%d" i)
                u)
            |> Or_error.all
          in
          fun ~entry_fn ~init_fns ->
            lower_test_main prog ~entry_fn ~init_fns ~test_fns
        | Benches sessions ->
          let%map session_fns =
            List.mapi sessions ~f:(fun index session ->
              lower_bench_session
                prog
                ~static_lift
                ~region_summary
                ~index
                session)
            |> Or_error.all
          in
          fun ~entry_fn ~init_fns ->
            lower_bench_main prog ~entry_fn ~init_fns ~session_fns
      in
      let program =
        if freestanding
        then Prog_ctx.finalize_program prog ~init_fns:[] ~entry_fn:None
        else (
          let init_fns =
            List.filter_map toplevel_gids ~f:(fun gid ->
              match Hashtbl.find prog.eval_global_map gid with
              | Some (Value { init_fn; _ } | Boxed_mut { init_fn; _ }) ->
                Some init_fn
              | Some (Static_fn _ | Const_scalar _) | None -> None)
          in
          let entry_fn = Prog_ctx.reserve_fn_id prog in
          make_main ~entry_fn ~init_fns;
          Prog_ctx.finalize_program prog ~init_fns ~entry_fn:(Some entry_fn))
      in
      ( program
      , Option.value_map prog.expect_points ~default:[] ~f:Queue.to_list
      , { Lowered.prog; static_lift; persistent_lift; visited; region_summary }
      ))
;;

let of_lower
  eval_lower
  ?state
  ?(freestanding = false)
  ?runtime_codegen
  ~toplevels
  ?(extra_exprs = [])
  ()
  =
  lower_program
    eval_lower
    ~state
    ~freestanding
    ~toplevels
    ~extra_exprs
    ~harness:None
    ?runtime_codegen
    ()
  |> Or_error.map ~f:(fun (program, _, _) -> program)
;;

let with_harness eval_lower ?state ?runtime_codegen ~toplevels harness =
  lower_program
    eval_lower
    ~state
    ~freestanding:false
    ~toplevels
    ~extra_exprs:[]
    ~harness:(Some harness)
    ?runtime_codegen
    ()
  |> Or_error.map ~f:(fun (program, expect_points, lowered) ->
    let exceptions : Harness.Exceptions.t =
      Hashtbl.to_alist lowered.prog.exn_id_map
      |> List.map ~f:(fun (name, (id, args)) ->
        id, (name, test_payload_field eval_lower args))
      |> List.append
           (List.map
              (Hashtbl.data lowered.prog.eval_generative_exn_ids)
              ~f:(fun (id, name, args) ->
                id, (name, test_payload_field eval_lower (Some args))))
      |> Int.Map.of_alist_exn
    in
    program, expect_points, exceptions)
;;

module Jit = struct
  module Static_bufs = Static_bufs

  module Object = struct
    type t =
      { fns : Fn_id.Set.t
      ; statics : Static_id.Set.t
      ; globals : Global_id.Set.t
      ; first_exn : int
      ; exn_names : string array
      ; program : Program.t [@sexp.opaque]
      }
    [@@deriving sexp_of]
  end

  module Poly_capture = Lower_ctx.Poly_capture

  module Module = struct
    type t =
      { id : int
      ; program_object : Object.t option
      ; run_object : Object.t
      ; entry : Fn_id.t
      ; owner_cell : Global_id.t
      ; poly_captures : int list
      ; seal_delta : string
      }
  end

  (* Single source of truth for everything a run added to the session, used both
     to split [run_object] and to clean up on [release]. *)
  module Run_owned = struct
    type t =
      { eval_fns : Compiled.Fn_id.t list
      ; eval_globals : Compiled.Global_id.t list
      ; fns : Fn_id.Set.t
      ; globals : Global_id.Set.t
      ; poly_captures : int list
      }
  end

  module Run = struct
    type t =
      { module_ : Module.t
      ; owner : Run_owner.t
      ; owned : Run_owned.t
      }

    let module_ t = t.module_
  end

  module Status = struct
    type t =
      | Ready
      | Adding
      | Broken
  end

  type t =
    { eval_lower : Eval_lower.t
    ; program : Program.t
    ; lowered : Lowered.t
    ; verifier : Verify.Incremental.t
    ; live_runs : Run.t Int.Table.t
    ; mutable status : Status.t
    ; mutable next_module : int
    }

  let create
    eval_lower
    ~state
    ~toplevels
    ?(extra_exprs = [])
    ?harness
    runtime_codegen
    =
    let%bind program, (_ : string Located.t list), lowered =
      lower_program
        eval_lower
        ~state:(Some state)
        ~freestanding:false
        ~toplevels
        ~extra_exprs
        ~harness
        ~runtime_codegen
        ~keep:true
        ()
    in
    let%map verifier = Verify.Incremental.create program in
    { eval_lower
    ; program
    ; lowered
    ; verifier
    ; live_runs = Int.Table.create ()
    ; status = Ready
    ; next_module = 0
    }
  ;;

  let program t = t.program

  let is_broken t =
    match t.status with
    | Broken -> true
    | Ready | Adding -> false
  ;;

  let run_site_ty t site =
    let sites = t.lowered.prog.run_sites in
    if site >= 0 && site < Queue.length sites
    then Some (Queue.get sites site)
    else None
  ;;

  let decl_refs t = Static_lift.decl_refs t.lowered.static_lift
  let annots t = Static_lift.annots t.lowered.static_lift
  let type_vals t = Static_lift.type_vals t.lowered.static_lift

  let vp_path t id =
    let vps = t.lowered.prog.vp_paths in
    if id >= 0 && id < Queue.length vps then Some (Queue.get vps id) else None
  ;;

  let sealed_ty t id =
    let tys = t.lowered.prog.sealed_tys in
    let index = id - Code_wire.Tags.no_sealed_ty - 1 in
    if index >= 0 && index < Queue.length tys
    then Some (Queue.get tys index)
    else None
  ;;

  let poly_capture t id = Hashtbl.find t.lowered.prog.poly_captures id

  let type_table_entries t =
    let prog = t.lowered.prog in
    Queue.length prog.run_sites
    + Queue.length prog.vp_paths
    + Queue.length prog.sealed_tys
  ;;

  let ids_from first ~until ~of_int =
    List.init (until - first) ~f:(fun i -> of_int (first + i))
  ;;

  (* The run object's own: the functions and globals [run_owner]'s lowering
     made, the entry, the owner cell and run-owned polymorphic captures. *)
  let run_owned
    (prog : Prog_ctx.t)
    ~eval_lower
    ~run_owner
    ~(compiled_fns : Compiled.Fn.t list)
    ~(compiled_globals : Compiled.Global.t list)
    ~entry
    ~owner_cell
    ~poly_captures
    : Run_owned.t
    =
    let owned = function
      | Some owner -> Run_owner.equal owner run_owner
      | None -> false
    in
    let eval_fns, fns =
      List.filter compiled_fns ~f:(fun (fn : Compiled.Fn.t) ->
        owned (Eval_lower.fn_owner eval_lower fn.id))
      |> List.map ~f:(fun (fn : Compiled.Fn.t) ->
        let info = Hashtbl.find_exn prog.eval_fn_map fn.id in
        fn.id, info.direct_id :: Array.to_list info.apply_ids)
      |> List.unzip
    in
    let eval_globals, global_fns_and_globals =
      List.filter compiled_globals ~f:(fun (g : Compiled.Global.t) ->
        owned (Eval_lower.global_owner eval_lower g.id))
      |> List.map ~f:(fun (g : Compiled.Global.t) ->
        let fns, globals =
          match Hashtbl.find_exn prog.eval_global_map g.id with
          | Static_fn _ -> [], []
          | Const_scalar { data_g; layout = _ } -> [], [ data_g ]
          | Value { data_g; state_g; init_fn; force_fn; layout = _ } ->
            init_fn :: Option.to_list force_fn, [ data_g; state_g ]
          | Boxed_mut { data_g; state_g; init_fn; force_fn; content_layout = _ }
            -> [ init_fn; force_fn ], [ data_g; state_g ]
        in
        g.id, (fns, globals))
      |> List.unzip
    in
    let global_fns, globals = List.unzip global_fns_and_globals in
    { Run_owned.eval_fns
    ; eval_globals
    ; fns =
        Fn_id.Set.of_list ((entry :: List.concat fns) @ List.concat global_fns)
    ; globals = Global_id.Set.of_list (owner_cell :: List.concat globals)
    ; poly_captures
    }
  ;;

  (* The same module handed to the loader is the authority on ownership. Derive
     an ephemeral lookup index, rather than keeping a second mutable set of
     private names in sync across [add] and [free]. *)
  let private_names t ~run_fns ~run_globals =
    let fns = Fn_id.Hash_set.create () in
    let globals = Global_id.Hash_set.create () in
    let include_run (obj : Object.t) =
      Set.iter obj.fns ~f:(Hash_set.add fns);
      Set.iter obj.globals ~f:(Hash_set.add globals)
    in
    Hashtbl.iter t.live_runs ~f:(fun run -> include_run run.module_.run_object);
    let private_name ~from : Name.t -> bool =
      let permanent =
        match from with
        | `Program -> true
        | `Run -> false
      in
      function
      | Fn fid -> Hash_set.mem fns fid || (permanent && Set.mem run_fns fid)
      | Global gid ->
        Hash_set.mem globals gid || (permanent && Set.mem run_globals gid)
      | Static _ | Extern _ -> false
    in
    private_name
  ;;

  module For_testing = struct
    let not_linkable = private_names
    let verifier_live_fns t = Verify.Incremental.For_testing.live_fns t.verifier

    let verifier_analyses_performed t =
      Verify.Incremental.For_testing.analyses_performed t.verifier
    ;;
  end

  (* What an object defining [fns], [statics] and [globals] emits: those and
     everything they name, which it declares. Naming something [prog] doesn't
     have (freed, say) is an error. Even live definitions belonging to another
     run object aren't linkable: these are RTLD_LOCAL. *)
  let object_program
    (prog : Prog_ctx.t)
    ~(fns : Fn_id.Set.t)
    ~(statics : Static_id.Set.t)
    ~(globals : Global_id.Set.t)
    ~not_naming
    =
    let functions = ref Fn_id.Map.empty in
    let statics_ = ref Static_id.Map.empty in
    let globals_ = ref Global_id.Map.empty in
    let missing = ref [] in
    let forbidden = ref [] in
    let find map key ~(name : Name.t) ~f =
      match Map.find map key with
      | Some item -> f item
      | None -> missing := name :: !missing
    in
    let add (name : Name.t) =
      match name with
      | Fn fid ->
        find prog.fns fid ~name ~f:(fun fn ->
          functions := Map.set !functions ~key:fid ~data:fn)
      | Static sid ->
        find prog.statics sid ~name ~f:(fun s ->
          statics_ := Map.set !statics_ ~key:sid ~data:s)
      | Global gid ->
        find prog.globals gid ~name ~f:(fun g ->
          globals_ := Map.set !globals_ ~key:gid ~data:g)
      | Extern _ -> ()
    in
    let named (name : Name.t) =
      if not_naming name then forbidden := name :: !forbidden;
      add name
    in
    Set.iter fns ~f:(fun fid ->
      find prog.fns fid ~name:(Fn fid) ~f:(fun fn ->
        functions := Map.set !functions ~key:fid ~data:fn;
        Func.iter_names fn ~f:named));
    Set.iter statics ~f:(fun sid ->
      find prog.statics sid ~name:(Static sid) ~f:(fun s ->
        statics_ := Map.set !statics_ ~key:sid ~data:s;
        Static_data.iter_names s ~f:named));
    Set.iter globals ~f:(fun gid ->
      find prog.globals gid ~name:(Global gid) ~f:(fun g ->
        globals_ := Map.set !globals_ ~key:gid ~data:g;
        Global.iter_names g ~f:named));
    match !missing, !forbidden with
    | [], [] ->
      Ok
        { Program.statics = !statics_
        ; globals = !globals_
        ; exn_names = [||]
        ; externs = Queue.to_array prog.externs
        ; functions = !functions
        ; init_fns = []
        ; entry_fn = None
        }
    | missing, forbidden ->
      Or_error.error_s
        [%message
          "Core_ir.Lower.Jit: an object names what it can't"
            (missing : Name.t list)
            ~of_the_run_object:(forbidden : Name.t list)]
  ;;

  let prepare t (unit_ : Compiled.Expr_unit.t) ~num_refs ~run_owner ~static_bufs
    =
    Type_desc.catch
    @@ fun () ->
    let { Lowered.prog; static_lift; persistent_lift; visited; _ } =
      t.lowered
    in
    let first_fn = prog.next_fn_id in
    let first_static = prog.next_static_id in
    let first_global = prog.next_global_id in
    let first_exn = Queue.length prog.exn_names in
    let prev_vps = Queue.length prog.vp_paths in
    let prev_tys = Queue.length prog.sealed_tys in
    let owner_cell =
      Prog_ctx.add_global
        prog
        ~name:"jit_owner_cell"
        ~bytes:8
        ~align:8
        ~ptr_bitmap:Bitmap.empty
        ~mutable_:true
    in
    let static_bufs = Static_bufs.Lowering.create static_bufs in
    let poly_captures = Queue.create () in
    prog.jit_run <- Some { owner_cell; static_bufs; poly_captures };
    Exn.protect
      ~finally:(fun () -> prog.jit_run <- None)
      ~f:(fun () ->
        let%bind compiled_fns, compiled_globals, closure_used =
          collect_reachable_new
            ~visited
            ~runtime_codegen:(Option.is_some prog.runtime_codegen)
            t.eval_lower
            ~persistent_lift
            ~root_globals:[]
            ~extra_units:[ "jit", unit_ ]
        in
        let region_summary = t.lowered.region_summary in
        Region_summary.extend region_summary compiled_fns;
        let%bind () =
          lower_reachable
            prog
            ~static_lift
            ~persistent_lift
            ~region_summary
            ~freestanding:false
            ~closure_used
            compiled_fns
            compiled_globals
        in
        let dst = ref None in
        let%bind entry =
          lower_extra_unit
            prog
            ~static_lift
            ~region_summary
            ~name:"jit_entry"
            ~owner_cell
            ~params:[ Ptr Raw; Ptr Raw ]
            ~prologue:(fun ctx params ->
              hold_owner ctx.b owner_cell;
              dst := Some params;
              match params with
              | [ _; caps ] ->
                (* [caps] is of [stag_code_erase_run]: [num_refs][refs], then
                   the captures' boxes in table order (the bindings'), each
                   storing the captured value in its mixed layout. *)
                let n = num_refs in
                Array.iteri unit_.bindings ~f:(fun i (_, slot) ->
                  let box =
                    Builder.as_raw
                      ctx.b
                      (Builder.load
                         ctx.b
                         ~ptr:caps
                         ~offset:((1 + n + i) * 8)
                         (Ptr Gc))
                  in
                  Builder.copy_layout
                    ctx.b
                    slot.layout
                    ~src:box
                    ~dst:(Fn_ctx.slot_addr ctx slot))
              | _ -> assert false)
            ~epilogue:(fun ctx ~dst:src ->
              match !dst with
              | Some [ dst; _ ] ->
                Builder.copy_layout ctx.b unit_.result_layout ~src ~dst
              | _ -> assert false)
            unit_
        in
        Static_bufs.Lowering.finish static_bufs;
        let seal_delta = Prog_ctx.encode_seal_delta prog ~prev_vps ~prev_tys in
        (* Keep the host's entry and initialisers. The persistent maps include
           the bodies of *all* live definitions, not just those reachable by
           name: a closure can call a previously loaded function indirectly.
           After splitting, external declarations lack transitive dependencies
           and cannot support whole-program verification. *)
        let live_program =
          Prog_ctx.finalize_program
            prog
            ~init_fns:t.program.init_fns
            ~entry_fn:t.program.entry_fn
        in
        let all_new_fns =
          ids_from first_fn ~until:prog.next_fn_id ~of_int:Fn_id.of_int
          |> Fn_id.Set.of_list
        in
        let all_new_globals =
          ids_from
            first_global
            ~until:prog.next_global_id
            ~of_int:Global_id.of_int
          |> Global_id.Set.of_list
        in
        let statics =
          ids_from
            first_static
            ~until:prog.next_static_id
            ~of_int:Static_id.of_int
          |> Static_id.Set.of_list
        in
        let%bind () =
          Verify.Incremental.add
            t.verifier
            live_program
            ~new_fns:all_new_fns
            ~new_statics:statics
            ~new_globals:all_new_globals
        in
        let owned =
          run_owned
            prog
            ~eval_lower:t.eval_lower
            ~run_owner
            ~compiled_fns
            ~compiled_globals
            ~entry
            ~owner_cell
            ~poly_captures:(Queue.to_list poly_captures)
        in
        let run_fns = owned.fns in
        let run_globals = owned.globals in
        let fns = Set.diff all_new_fns run_fns in
        let globals = Set.diff all_new_globals run_globals in
        let not_naming = private_names t ~run_fns ~run_globals in
        let%bind run_program =
          object_program
            prog
            ~fns:run_fns
            ~statics:Static_id.Set.empty
            ~globals:run_globals
            ~not_naming:(not_naming ~from:`Run)
        in
        let run_object : Object.t =
          { fns = run_fns
          ; statics = Static_id.Set.empty
          ; globals = run_globals
          ; first_exn = Queue.length prog.exn_names
          ; exn_names = [||]
          ; program = run_program
          }
        in
        let%map program =
          object_program
            prog
            ~fns
            ~statics
            ~globals
            ~not_naming:(not_naming ~from:`Program)
        in
        let program_object : Object.t =
          { fns
          ; statics
          ; globals
          ; first_exn
          ; exn_names =
              Array.init
                (Queue.length prog.exn_names - first_exn)
                ~f:(fun i -> Queue.get prog.exn_names (first_exn + i))
          ; program
          }
        in
        let id = t.next_module in
        t.next_module <- id + 1;
        let m =
          { Module.id
          ; program_object =
              Option.some_if
                (not
                   (Set.is_empty program_object.fns
                    && Set.is_empty program_object.statics
                    && Set.is_empty program_object.globals
                    && Array.is_empty program_object.exn_names))
                program_object
          ; run_object
          ; entry
          ; owner_cell
          ; poly_captures = owned.poly_captures
          ; seal_delta
          }
        in
        { Run.module_ = m; owner = run_owner; owned })
  ;;

  let release t ({ owner; owned; _ } : Run.t) =
    ignore (Eval_lower.free_run_owner t.eval_lower owner : Eval_lower.Freed.t);
    let { Lowered.prog
        ; visited = visited_fns, visited_globals
        ; region_summary
        ; _
        }
      =
      t.lowered
    in
    List.iter owned.eval_fns ~f:(fun fid ->
      Hashtbl.remove prog.eval_fn_map fid;
      Region_summary.remove region_summary fid;
      Hash_set.remove visited_fns fid);
    List.iter owned.eval_globals ~f:(fun gid ->
      Hashtbl.remove prog.eval_global_map gid;
      Hash_set.remove visited_globals gid);
    Set.iter owned.fns ~f:(Prog_ctx.remove_fn prog);
    Set.iter owned.globals ~f:(Prog_ctx.remove_global prog);
    List.iter owned.poly_captures ~f:(Prog_ctx.remove_poly_capture prog);
    let live_program =
      Prog_ctx.finalize_program
        prog
        ~init_fns:t.program.init_fns
        ~entry_fn:t.program.entry_fn
    in
    Verify.Incremental.remove t.verifier live_program ~removed_fns:owned.fns
  ;;

  let free t (run : Run.t) =
    (match t.status with
     | Adding ->
       invalid_arg
         "Core_ir.Lower.Jit.free: cannot free while a JIT addition is in \
          progress"
     | Ready | Broken -> ());
    let id = run.module_.id in
    match Hashtbl.find t.live_runs id with
    | Some registered when Run_owner.equal registered.owner run.owner ->
      Hashtbl.remove t.live_runs id;
      (try release t registered with
       | exn ->
         t.status <- Broken;
         raise exn)
    | Some _ | None ->
      invalid_arg "Core_ir.Lower.Jit.free: run not live in this session"
  ;;

  let add
    ?bindings
    ?poly_bindings
    ?level
    ?(check = fun _ -> Ok ())
    t
    expr
    ~num_refs
    ~static_bufs
    ~load
    =
    let%bind () =
      match t.status with
      | Broken -> Or_error.error_string "an earlier JIT addition failed"
      | Adding -> Or_error.error_string "a JIT addition is already in progress"
      | Ready -> Ok ()
    in
    let run_owner = Run_owner.create ~freed:(Queue.create ()) in
    let next_status = ref Status.Broken in
    t.status <- Adding;
    Exn.protect
      ~finally:(fun () -> t.status <- !next_status)
      ~f:(fun () ->
        let pre_prepare =
          Or_error.try_with_join (fun () ->
            let%bind unit_ =
              Eval_lower.compile_expr
                t.eval_lower
                ~run_owner
                ?bindings
                ?poly_bindings
                ?level
                expr
            in
            let%map () = check unit_ in
            unit_)
        in
        match pre_prepare with
        | Error _ as error ->
          ignore
            (Eval_lower.free_run_owner t.eval_lower run_owner
             : Eval_lower.Freed.t);
          next_status := Ready;
          error
        | Ok unit_ ->
          (match
             Or_error.try_with_join (fun () ->
               prepare t unit_ ~num_refs ~run_owner ~static_bufs)
           with
           | Error _ as error ->
             ignore
               (Eval_lower.free_run_owner t.eval_lower run_owner
                : Eval_lower.Freed.t);
             error
           | Ok run ->
             (match Or_error.try_with_join (fun () -> load run.module_) with
              | Error _ as error ->
                release t run;
                error
              | Ok loaded ->
                Hashtbl.add_exn t.live_runs ~key:run.module_.id ~data:run;
                next_status := Ready;
                Ok (run, loaded))))
  ;;
end
