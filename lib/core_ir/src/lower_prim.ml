open! Import
open Lower_ctx

module Arg_loc = struct
  type t =
    { layout : Layout.t
    ; s : Vreg.t
    ; p : Vreg.t
    }
end

let layout_i64 =
  Layout.of_shape (Scalar { scalar = I64; valid = None }) |> Or_error.ok_exn
;;

let layout_i8 =
  Layout.of_shape (Scalar { scalar = I8; valid = None }) |> Or_error.ok_exn
;;

let layout_of_base_type (ty : Prim.Base_type.t) =
  match ty with
  | Int -> layout_i64
  | Bool | Char -> layout_i8
  | Unit -> Eval_slot.unit_layout
  | String | String_list | String_option -> Eval_slot.ptr_layout
;;

let prim_param_layouts prim =
  Prim.arg_types prim |> List.map ~f:layout_of_base_type |> Array.of_list
;;

let prim_result_layout prim = layout_of_base_type (Prim.result_type prim)
let load_i64 b (a : Arg_loc.t) = Builder.load b ~ptr:a.s ~offset:0 I64
let load_i8 b (a : Arg_loc.t) = Builder.load b ~ptr:a.s ~offset:0 I8
let load_ptr b (a : Arg_loc.t) = Builder.load b ~ptr:a.p ~offset:0 (Ptr Gc)

let lower_prim_op
  (ctx : Fn_ctx.t)
  (op : Compiled.Prim_op.t)
  ~args
  ~dst_s
  ~dst_p:_
  =
  let b = ctx.b in
  let store64 v = Builder.store b ~ptr:dst_s ~offset:0 ~value:v I64 in
  let store8 v = Builder.store b ~ptr:dst_s ~offset:0 ~value:v I8 in
  match op with
  | Int_add ->
    store64
      (Builder.binop b I64 Add (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_sub ->
    store64
      (Builder.binop b I64 Sub (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_mul ->
    store64
      (Builder.binop b I64 Mul (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_div ->
    let r =
      Builder.emit_val
        b
        I64
        (Runtime_call
           { fn = Int_div; args = [ load_i64 b args.(0); load_i64 b args.(1) ] })
    in
    store64 r
  | Int_rem ->
    let r =
      Builder.emit_val
        b
        I64
        (Runtime_call
           { fn = Int_rem; args = [ load_i64 b args.(0); load_i64 b args.(1) ] })
    in
    store64 r
  | Int_neg -> store64 (Builder.emit_val b I64 (Neg (load_i64 b args.(0))))
  | Int_equal ->
    store8 (Builder.icmp b Eq (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_compare ->
    let r =
      Builder.emit_val
        b
        I64
        (Runtime_call
           { fn = Int_compare
           ; args = [ load_i64 b args.(0); load_i64 b args.(1) ]
           })
    in
    store64 r
  | Int_lt ->
    store8 (Builder.icmp b Slt (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_le ->
    store8 (Builder.icmp b Sle (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_gt ->
    store8 (Builder.icmp b Sgt (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_ge ->
    store8 (Builder.icmp b Sge (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_band ->
    store64
      (Builder.binop b I64 And (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_bor ->
    store64 (Builder.binop b I64 Or (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_bxor ->
    store64
      (Builder.binop b I64 Xor (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_bnot -> store64 (Builder.emit_val b I64 (Not (load_i64 b args.(0))))
  | Int_ult ->
    store8 (Builder.icmp b Ult (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_ule ->
    store8 (Builder.icmp b Ule (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_ugt ->
    store8 (Builder.icmp b Ugt (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Int_uge ->
    store8 (Builder.icmp b Uge (load_i64 b args.(0)) (load_i64 b args.(1)))
  | Bool_not ->
    store8 (Builder.icmp b Eq (load_i8 b args.(0)) (Builder.const_i8 b 0))
  | Bool_equal | Char_equal ->
    store8 (Builder.icmp b Eq (load_i8 b args.(0)) (load_i8 b args.(1)))
  | Char_code ->
    store64
      (Builder.emit_val b I64 (Zext { value = load_i8 b args.(0); to_ = I64 }))
  | Char_of_code ->
    let r =
      Builder.emit_val
        b
        I8
        (Runtime_call { fn = Char_of_code; args = [ load_i64 b args.(0) ] })
    in
    store8 r
  | String_equal ->
    let r =
      Builder.emit_val
        b
        I8
        (Runtime_call
           { fn = String_equal
           ; args = [ load_ptr b args.(0); load_ptr b args.(1) ]
           })
    in
    store8 r
  | String_compare ->
    let r =
      Builder.emit_val
        b
        I64
        (Runtime_call
           { fn = String_compare
           ; args = [ load_ptr b args.(0); load_ptr b args.(1) ]
           })
    in
    store64 r
  | String_length ->
    let r =
      Builder.emit_val
        b
        I64
        (Runtime_call { fn = String_len; args = [ load_ptr b args.(0) ] })
    in
    store64 r
  | String_get ->
    let r =
      Builder.emit_val
        b
        I8
        (Runtime_call
           { fn = String_get
           ; args = [ load_ptr b args.(0); load_i64 b args.(1) ]
           })
    in
    store8 r
;;

let lower_prim (ctx : Fn_ctx.t) prim ~args ~dst_s ~dst_p =
  let b = ctx.b in
  let call_void fn call_args =
    Builder.emit_void b (Runtime_call { fn; args = call_args })
  in
  let call_ptr fn call_args =
    let r =
      Builder.emit_val b (Ptr Gc) (Runtime_call { fn; args = call_args })
    in
    Builder.store b ~ptr:dst_p ~offset:0 ~value:r (Ptr Gc)
  in
  let call_i64 fn call_args =
    let r = Builder.emit_val b I64 (Runtime_call { fn; args = call_args }) in
    Builder.store b ~ptr:dst_s ~offset:0 ~value:r I64
  in
  let prim_op op = lower_prim_op ctx op ~args ~dst_s ~dst_p in
  match Prim.kind prim with
  | Int_add -> prim_op Int_add
  | Int_sub -> prim_op Int_sub
  | Int_mul -> prim_op Int_mul
  | Int_div -> prim_op Int_div
  | Int_rem -> prim_op Int_rem
  | Int_neg -> prim_op Int_neg
  | Int_equal -> prim_op Int_equal
  | Int_compare -> prim_op Int_compare
  | Int_lt -> prim_op Int_lt
  | Int_le -> prim_op Int_le
  | Int_gt -> prim_op Int_gt
  | Int_ge -> prim_op Int_ge
  | Int_band -> prim_op Int_band
  | Int_bor -> prim_op Int_bor
  | Int_bxor -> prim_op Int_bxor
  | Int_bnot -> prim_op Int_bnot
  | Int_ult -> prim_op Int_ult
  | Int_ule -> prim_op Int_ule
  | Int_ugt -> prim_op Int_ugt
  | Int_uge -> prim_op Int_uge
  | Bool_not -> prim_op Bool_not
  | Bool_equal -> prim_op Bool_equal
  | Char_equal -> prim_op Char_equal
  | Char_code -> prim_op Char_code
  | Char_of_code -> prim_op Char_of_code
  | String_equal -> prim_op String_equal
  | String_compare -> prim_op String_compare
  | String_length -> prim_op String_length
  | String_get -> prim_op String_get
  | Print_string -> call_void Print_string [ load_ptr b args.(0) ]
  | Print_endline -> call_void Print_endline [ load_ptr b args.(0) ]
  | Print_int -> call_void Print_int [ load_i64 b args.(0) ]
  | Print_char -> call_void Print_char [ load_i8 b args.(0) ]
  | Prerr_string -> call_void Prerr_string [ load_ptr b args.(0) ]
  | Prerr_endline -> call_void Prerr_endline [ load_ptr b args.(0) ]
  | Flush -> call_void Flush []
  | Read_line -> call_ptr Read_line []
  | Read_all_stdin -> call_ptr Read_all_stdin []
  | Read_file -> call_ptr Read_file [ load_ptr b args.(0) ]
  | Write_file ->
    call_void Write_file [ load_ptr b args.(0); load_ptr b args.(1) ]
  | Argv -> call_ptr Argv []
  | Int_to_string -> call_ptr String_of_int [ load_i64 b args.(0) ]
  | Int_of_string_exn -> call_i64 Int_of_string [ load_ptr b args.(0) ]
  | String_concat ->
    call_ptr String_concat [ load_ptr b args.(0); load_ptr b args.(1) ]
  | String_append ->
    call_ptr String_append [ load_ptr b args.(0); load_ptr b args.(1) ]
  | String_sub ->
    call_ptr
      String_sub
      [ load_ptr b args.(0); load_i64 b args.(1); load_i64 b args.(2) ]
  | Char_to_string -> call_ptr String_of_char [ load_i8 b args.(0) ]
;;

let extern_param_layouts (signature : C_signature.t) =
  match signature.args with
  | [] -> [| Eval_slot.unit_layout |]
  | args ->
    Array.of_list_map args ~f:(function
      | C_signature.Arg.Int | C_int _ | Raw_ptr -> layout_i64
      | Bool | Char -> layout_i8
      | String -> Eval_slot.ptr_layout)
;;

let extern_result_layout (signature : C_signature.t) =
  match signature.result with
  | Int | C_int _ | Raw_ptr -> layout_i64
  | Bool | Char -> layout_i8
  | Unit -> Eval_slot.unit_layout
;;

let check_signed_range (ctx : Fn_ctx.t) ~temp_mark ~value ~lo ~hi ~msg =
  let b = ctx.b in
  let too_lo = Builder.icmp b Slt value (Builder.const_i64 b lo) in
  let too_hi = Builder.icmp b Sgt value (Builder.const_i64 b hi) in
  let bad = Builder.binop b I8 Or too_lo too_hi in
  let bad_bb, _ = Builder.new_block b () in
  let ok_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = bad
       ; then_ = bad_bb
       ; then_args = []
       ; else_ = ok_bb
       ; else_args = []
       });
  Builder.switch_to b bad_bb;
  Option.iter temp_mark ~f:(fun m -> Builder.emit_void b (Region_exit m));
  Fn_ctx.raise_exn_string ctx ~exn_id:2 ~msg;
  Builder.switch_to b ok_bb
;;

let emit_checked_cstr (ctx : Fn_ctx.t) ~temp_mark ~symbol ~index ~str_gc =
  let b = ctx.b in
  let len =
    Builder.emit_val b I64 (Runtime_call { fn = String_len; args = [ str_gc ] })
  in
  let data =
    Builder.emit_val
      b
      (Ptr Raw)
      (Runtime_call { fn = String_data; args = [ str_gc ] })
  in
  let loop_bb, loop_params = Builder.new_block b ~params:[ I64 ] () in
  let check_bb, _ = Builder.new_block b () in
  let nul_bb, _ = Builder.new_block b () in
  let ok_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Jump { target = loop_bb; args = [ Builder.const_i64 b 0L ] });
  Builder.switch_to b loop_bb;
  let i = List.hd_exn loop_params in
  let more = Builder.icmp b Slt i len in
  Builder.terminate
    b
    (Branch
       { cond = more
       ; then_ = check_bb
       ; then_args = []
       ; else_ = ok_bb
       ; else_args = []
       });
  Builder.switch_to b check_bb;
  let p = Builder.ptr_add b Raw data i in
  let byte = Builder.load b ~ptr:p ~offset:0 I8 in
  let is_nul = Builder.icmp b Eq byte (Builder.const_i8 b 0) in
  let next_i = Builder.binop b I64 Add i (Builder.const_i64 b 1L) in
  Builder.terminate
    b
    (Branch
       { cond = is_nul
       ; then_ = nul_bb
       ; then_args = []
       ; else_ = loop_bb
       ; else_args = [ next_i ]
       });
  Builder.switch_to b nul_bb;
  Option.iter temp_mark ~f:(fun m -> Builder.emit_void b (Region_exit m));
  Fn_ctx.raise_exn_string
    ctx
    ~exn_id:2
    ~msg:
      (sprintf "The external %s: argument %d contains a NUL byte" symbol index);
  Builder.switch_to b ok_bb;
  let len1 = Builder.binop b I64 Add len (Builder.const_i64 b 1L) in
  (* Header.bytes: (length << 8) | (STAG_KIND_BYTES << 2) *)
  let hdr_len = Builder.binop b I64 Shl len1 (Builder.const_i64 b 8L) in
  let hdr = Builder.binop b I64 Or hdr_len (Builder.const_i64 b 4L) in
  let buf_gc = Builder.emit_val b (Ptr Gc) (Region_alloc { header = hdr }) in
  let buf_raw = Builder.as_raw b buf_gc in
  Builder.emit_void b (Memcpy { dst = buf_raw; src = data; bytes = len });
  let end_p = Builder.ptr_add b Raw buf_raw len in
  Builder.store b ~ptr:end_p ~offset:0 ~value:(Builder.const_i8 b 0) I8;
  buf_raw
;;

let lower_extern_call
  (ctx : Fn_ctx.t)
  ~symbol
  ~(signature : C_signature.t)
  ~args
  ~dst_s
  ~dst_p:_
  =
  let b = ctx.b in
  let extern = Prog_ctx.intern_extern ctx.prog ~symbol ~signature in
  let has_string =
    List.exists signature.args ~f:(function
      | C_signature.Arg.String -> true
      | _ -> false)
  in
  let temp_mark =
    if has_string then Some (Builder.emit_val b I64 Region_enter) else None
  in
  let freestanding = ctx.prog.freestanding in
  let c_args =
    List.mapi signature.args ~f:(fun i arg_kind ->
      let idx = i + 1 in
      match arg_kind with
      | C_signature.Arg.Int -> load_i64 b args.(i)
      | Bool ->
        let v = load_i8 b args.(i) in
        Builder.icmp b Ne v (Builder.const_i8 b 0)
      | Char -> load_i8 b args.(i)
      | Raw_ptr ->
        let v = load_i64 b args.(i) in
        Builder.emit_val
          b
          (Ptr Raw)
          (Int_to_ptr { value = v; addr_space = Raw })
      | String ->
        emit_checked_cstr
          ctx
          ~temp_mark
          ~symbol
          ~index:idx
          ~str_gc:(load_ptr b args.(i))
      | C_int kind ->
        let v = load_i64 b args.(i) in
        if freestanding
        then (
          match kind with
          | Int8 | Uint8 ->
            Builder.emit_val b I8 (Trunc { value = v; to_ = I8 })
          | Int16 | Uint16 ->
            Builder.emit_val b I16 (Trunc { value = v; to_ = I16 })
          | Int32 | Int | Uint32 | Uint ->
            Builder.emit_val b I32 (Trunc { value = v; to_ = I32 })
          | Int64 | Long | Uint64 | Ulong | Size_t -> v)
        else (
          let msg =
            sprintf
              "The external %s: argument %d is out of range of C.%s"
              symbol
              idx
              (C_int.name kind)
          in
          match kind with
          | Int8 ->
            check_signed_range ctx ~temp_mark ~value:v ~lo:(-128L) ~hi:127L ~msg;
            Builder.emit_val b I8 (Trunc { value = v; to_ = I8 })
          | Int16 ->
            check_signed_range
              ctx
              ~temp_mark
              ~value:v
              ~lo:(-32768L)
              ~hi:32767L
              ~msg;
            Builder.emit_val b I16 (Trunc { value = v; to_ = I16 })
          | Int32 | Int ->
            check_signed_range
              ctx
              ~temp_mark
              ~value:v
              ~lo:(-2147483648L)
              ~hi:2147483647L
              ~msg;
            Builder.emit_val b I32 (Trunc { value = v; to_ = I32 })
          | Int64 | Long -> v
          | Uint8 ->
            check_signed_range ctx ~temp_mark ~value:v ~lo:0L ~hi:255L ~msg;
            Builder.emit_val b I8 (Trunc { value = v; to_ = I8 })
          | Uint16 ->
            check_signed_range ctx ~temp_mark ~value:v ~lo:0L ~hi:65535L ~msg;
            Builder.emit_val b I16 (Trunc { value = v; to_ = I16 })
          | Uint32 | Uint ->
            check_signed_range
              ctx
              ~temp_mark
              ~value:v
              ~lo:0L
              ~hi:4294967295L
              ~msg;
            Builder.emit_val b I32 (Trunc { value = v; to_ = I32 })
          | Uint64 | Ulong | Size_t ->
            check_signed_range
              ctx
              ~temp_mark
              ~value:v
              ~lo:0L
              ~hi:Int64.max_value
              ~msg;
            v))
  in
  if not freestanding
  then Builder.emit_void b (Runtime_call { fn = Flush; args = [] });
  let ret_opt =
    match Extern_decl.ty_of_result signature.result with
    | None ->
      Builder.emit_void b (Extern_c_call { extern; args = c_args });
      None
    | Some ty ->
      Some (Builder.emit_val b ty (Extern_c_call { extern; args = c_args }))
  in
  Option.iter temp_mark ~f:(fun m -> Builder.emit_void b (Region_exit m));
  match signature.result, ret_opt with
  | Unit, None -> ()
  | Int, Some v -> Builder.store b ~ptr:dst_s ~offset:0 ~value:v I64
  | Raw_ptr, Some v ->
    let i = Builder.emit_val b I64 (Ptr_to_int v) in
    Builder.store b ~ptr:dst_s ~offset:0 ~value:i I64
  | Bool, Some v ->
    let norm = Builder.icmp b Ne v (Builder.const_i8 b 0) in
    Builder.store b ~ptr:dst_s ~offset:0 ~value:norm I8
  | Char, Some v -> Builder.store b ~ptr:dst_s ~offset:0 ~value:v I8
  | C_int kind, Some v ->
    let v64 =
      match kind with
      | Int8 | Int16 | Int32 | Int ->
        Builder.emit_val b I64 (Sext { value = v; to_ = I64 })
      | Uint8 | Uint16 | Uint32 | Uint ->
        Builder.emit_val b I64 (Zext { value = v; to_ = I64 })
      | Int64 | Long -> v
      | Uint64 | Ulong | Size_t ->
        if freestanding
        then v
        else (
          let neg = Builder.icmp b Slt v (Builder.const_i64 b 0L) in
          let bad_bb, _ = Builder.new_block b () in
          let ok_bb, _ = Builder.new_block b () in
          Builder.terminate
            b
            (Branch
               { cond = neg
               ; then_ = bad_bb
               ; then_args = []
               ; else_ = ok_bb
               ; else_args = []
               });
          Builder.switch_to b bad_bb;
          Fn_ctx.raise_exn_string
            ctx
            ~exn_id:2
            ~msg:
              (sprintf
                 "The external %s: returned value out of signed 64-bit int \
                  range"
                 symbol);
          Builder.switch_to b ok_bb;
          v)
    in
    Builder.store b ~ptr:dst_s ~offset:0 ~value:v64 I64
  | _ -> assert false
;;
