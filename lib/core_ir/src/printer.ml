open! Import

let vreg v = sprintf "v%d" (Vreg.to_int v)
let block_id b = sprintf "bb%d" (Block_id.to_int b)
let fn_id f = sprintf "fn%d" (Fn_id.to_int f)
let global_id g = sprintf "g%d" (Global_id.to_int g)
let static_id s = sprintf "s%d" (Static_id.to_int s)
let scalar_slot s = sprintf "ss%d" (Scalar_slot.to_int s)
let exn_slot s = sprintf "ex%d" (Exn_slot.to_int s)
let extern_id e = sprintf "ext%d" (Extern_id.to_int e)

let fn_ref ?program fid =
  match program with
  | Some (p : Program.t) ->
    (match Map.find p.functions fid with
     | Some fn -> sprintf "@%s(%s)" fn.name (fn_id fid)
     | None -> sprintf "@%s" (fn_id fid))
  | None -> sprintf "@%s" (fn_id fid)
;;

let global_ref ?program gid =
  match program with
  | Some (p : Program.t) ->
    (match Map.find p.globals gid with
     | Some g -> sprintf "$%s(%s)" g.name (global_id gid)
     | None -> sprintf "$%s" (global_id gid))
  | None -> sprintf "$%s" (global_id gid)
;;

let extern_ref ?program eid =
  match program with
  | Some (p : Program.t) ->
    let idx = Extern_id.to_int eid in
    if idx >= 0 && idx < Array.length p.externs
    then sprintf "extern.%s(%s)" p.externs.(idx).symbol (extern_id eid)
    else sprintf "extern.%s" (extern_id eid)
  | None -> sprintf "extern.%s" (extern_id eid)
;;

let vreg_list vs = String.concat ~sep:", " (List.map vs ~f:vreg)

let param_list ps =
  String.concat
    ~sep:", "
    (List.map ps ~f:(fun (v, ty) -> sprintf "%s: %s" (vreg v) (Ty.to_string ty)))
;;

let jump_target b args =
  if List.is_empty args
  then block_id b
  else sprintf "%s(%s)" (block_id b) (vreg_list args)
;;

let op_to_string ?program (op : Instr.Op.t) =
  match op with
  | Const_i64 n -> sprintf "const.i64 %Ld" n
  | Const_i32 n -> sprintf "const.i32 %ld" n
  | Const_i16 n -> sprintf "const.i16 %d" n
  | Const_i8 n -> sprintf "const.i8 %d" n
  | Const_f64 f -> sprintf "const.f64 %g" f
  | Null_ptr as_ -> sprintf "null.%s" (Addr_space.to_string as_)
  | Static_addr s -> sprintf "static_addr %s" (static_id s)
  | Fn_addr f -> sprintf "fn_addr %s" (fn_ref ?program f)
  | Global_addr g -> sprintf "global_addr %s" (global_ref ?program g)
  | Scalar_slot_addr s -> sprintf "scalar_slot_addr %s" (scalar_slot s)
  | Frame_addr -> "frame_addr"
  | Exn_slot_addr s -> sprintf "exn_slot_addr %s" (exn_slot s)
  | Binop { op; lhs; rhs } ->
    sprintf "%s %s, %s" (Instr.Binop.to_string op) (vreg lhs) (vreg rhs)
  | Icmp { pred; lhs; rhs } ->
    sprintf "icmp.%s %s, %s" (Instr.Icmp.to_string pred) (vreg lhs) (vreg rhs)
  | Neg v -> sprintf "neg %s" (vreg v)
  | Not v -> sprintf "not %s" (vreg v)
  | Trunc { value; to_ } ->
    sprintf "trunc.%s %s" (Ty.to_string to_) (vreg value)
  | Zext { value; to_ } -> sprintf "zext.%s %s" (Ty.to_string to_) (vreg value)
  | Sext { value; to_ } -> sprintf "sext.%s %s" (Ty.to_string to_) (vreg value)
  | Ptr_to_int v -> sprintf "ptr_to_int %s" (vreg v)
  | Int_to_ptr { value; addr_space } ->
    sprintf "int_to_ptr.%s %s" (Addr_space.to_string addr_space) (vreg value)
  | Addr_space_cast { value; to_ } ->
    sprintf "addrspace_cast.%s %s" (Addr_space.to_string to_) (vreg value)
  | Ptr_add { ptr; offset } -> sprintf "ptr_add %s, %s" (vreg ptr) (vreg offset)
  | Load { ptr; offset; ty } ->
    sprintf "load.%s [%s + %d]" (Ty.to_string ty) (vreg ptr) offset
  | Store { ptr; offset; value; ty } ->
    sprintf
      "store.%s [%s + %d], %s"
      (Ty.to_string ty)
      (vreg ptr)
      offset
      (vreg value)
  | Memcpy { dst; src; bytes } ->
    sprintf "memcpy %s, %s, %s" (vreg dst) (vreg src) (vreg bytes)
  | Memzero { dst; bytes } -> sprintf "memzero %s, %s" (vreg dst) (vreg bytes)
  | Clear_region_ptrs { first_word; count } ->
    sprintf "clear_region_ptrs w%d, %d" first_word count
  | Clear_all_dead_region_ptrs -> "clear_all_dead_region_ptrs"
  | Gc_alloc { header } -> sprintf "gc_alloc %s" (vreg header)
  | Gc_alloc_array { desc; capacity } ->
    sprintf "gc_alloc_array %s, %s" (vreg desc) (vreg capacity)
  | Region_alloc { header } -> sprintf "region_alloc %s" (vreg header)
  | Region_alloc_array { desc; capacity } ->
    sprintf "region_alloc_array %s, %s" (vreg desc) (vreg capacity)
  | Region_enter -> "region_enter"
  | Region_exit mark -> sprintf "region_exit %s" (vreg mark)
  | Direct_call { callee; args } ->
    sprintf "call %s(%s)" (fn_ref ?program callee) (vreg_list args)
  | Indirect_call { fn_ptr; args; ret_ty } ->
    let ret_s = Option.value_map ret_ty ~default:"void" ~f:Ty.to_string in
    sprintf "call_indirect<%s> %s(%s)" ret_s (vreg fn_ptr) (vreg_list args)
  | Runtime_call { fn; args } ->
    sprintf "rt_call %s(%s)" (Runtime_fn.c_name fn) (vreg_list args)
  | Extern_c_call { extern; args } ->
    sprintf "extern_call %s(%s)" (extern_ref ?program extern) (vreg_list args)
  | Exn_push s -> sprintf "exn_push %s" (exn_slot s)
  | Exn_pop s -> sprintf "exn_pop %s" (exn_slot s)
  | Exn_setjmp s -> sprintf "exn_setjmp %s" (exn_slot s)
  | Opaque v -> sprintf "opaque %s" (vreg v)
;;

let term_to_string ?program (term : Terminator.t) =
  match term with
  | Jump { target; args } -> sprintf "jump %s" (jump_target target args)
  | Branch { cond; then_; then_args; else_; else_args } ->
    sprintf
      "br %s, %s, %s"
      (vreg cond)
      (jump_target then_ then_args)
      (jump_target else_ else_args)
  | Switch { scrutinee; cases; default; default_args } ->
    let case_strs =
      List.map cases ~f:(fun (k, target, args) ->
        sprintf "%Ld => %s" k (jump_target target args))
    in
    sprintf
      "switch %s [%s; default => %s]"
      (vreg scrutinee)
      (String.concat ~sep:", " case_strs)
      (jump_target default default_args)
  | Return None -> "ret"
  | Return (Some v) -> sprintf "ret %s" (vreg v)
  | Tail_call { callee; args } ->
    (match callee with
     | Direct fid ->
       sprintf "tail_call %s(%s)" (fn_ref ?program fid) (vreg_list args)
     | Indirect { fn_ptr; ret_ty } ->
       let ret_s = Option.value_map ret_ty ~default:"void" ~f:Ty.to_string in
       sprintf
         "tail_call_indirect<%s> %s(%s)"
         ret_s
         (vreg fn_ptr)
         (vreg_list args))
  | Raise v -> sprintf "raise %s" (vreg v)
  | Unreachable -> "unreachable"
;;

let add_fn ?program buf (fn : Func.t) =
  let ret_s = Option.value_map fn.ret ~default:"void" ~f:Ty.to_string in
  bprintf
    buf
    "fn @%s(%s) (%s) -> %s"
    fn.name
    (fn_id fn.id)
    (param_list fn.params)
    ret_s;
  let attrs =
    List.filter_opt
      [ (if Array.is_empty fn.scalar_slots
         then None
         else
           Some
             (sprintf
                "scalars=[%s]"
                (Array.to_list fn.scalar_slots
                 |> List.mapi ~f:(fun i (d : Func.Scalar_slot_decl.t) ->
                   sprintf "ss%d:%d@%d" i d.bytes d.align)
                 |> String.concat ~sep:", ")))
      ; Option.map fn.frame ~f:(fun (fd : Func.Frame_desc.t) ->
          let ptrs =
            Bitmap.to_word_indices fd.ptr_bitmap
            |> List.map ~f:Int.to_string
            |> String.concat ~sep:","
          in
          sprintf "frame=%dB[%s]" fd.bytes ptrs)
      ; (if fn.exn_slots = 0
         then None
         else Some (sprintf "exns=%d" fn.exn_slots))
      ; Option.map fn.export ~f:(fun (sym, _) -> sprintf "export=%S" sym)
      ]
  in
  if not (List.is_empty attrs)
  then bprintf buf " [%s]" (String.concat ~sep:", " attrs);
  bprintf buf " {\n";
  Array.iter fn.blocks ~f:(fun (bb : Block.t) ->
    if List.is_empty bb.params
    then bprintf buf "  %s:\n" (block_id bb.id)
    else bprintf buf "  %s(%s):\n" (block_id bb.id) (param_list bb.params);
    Array.iter bb.instrs ~f:(fun (ins : Instr.t) ->
      match ins.dst with
      | Some (v, ty) ->
        bprintf
          buf
          "    %s: %s = %s\n"
          (vreg v)
          (Ty.to_string ty)
          (op_to_string ?program ins.op)
      | None -> bprintf buf "    %s\n" (op_to_string ?program ins.op));
    bprintf buf "    %s\n" (term_to_string ?program bb.term));
  bprintf buf "}\n"
;;

let fn_to_string ?program fn =
  let buf = Buffer.create 256 in
  add_fn ?program buf fn;
  Buffer.contents buf
;;

let program_to_string (p : Program.t) =
  let buf = Buffer.create 1024 in
  Map.iter p.statics ~f:(fun (s : Static_data.t) ->
    match s.kind with
    | Bytes bytes -> bprintf buf "static %s = bytes %S\n" (static_id s.id) bytes
    | C_string str -> bprintf buf "static %s = cstr %S\n" (static_id s.id) str
    | Zero_buf len ->
      bprintf buf "static %s = zero_buf %d\n" (static_id s.id) len
    | Type_desc { size_words; ptr_bitmap } ->
      let ptrs =
        Bitmap.to_word_indices ptr_bitmap
        |> List.map ~f:Int.to_string
        |> String.concat ~sep:","
      in
      bprintf
        buf
        "static %s = type_desc words=%d ptrs=[%s]\n"
        (static_id s.id)
        size_words
        ptrs
    | Array_desc { elem_bytes; elem_bitmap } ->
      let ptrs =
        Bitmap.to_word_indices elem_bitmap
        |> List.map ~f:Int.to_string
        |> String.concat ~sep:","
      in
      bprintf
        buf
        "static %s = array_desc elem_bytes=%d ptrs=[%s]\n"
        (static_id s.id)
        elem_bytes
        ptrs
    | Scanned { words; ptr_bitmap; header_desc } ->
      let ws =
        Array.to_list words
        |> List.map ~f:(function
          | Static_data.Word.Int64 n -> sprintf "%Ld" n
          | Fn_addr f -> sprintf "fn_addr(%s)" (fn_ref ~program:p f)
          | Static_addr st -> static_id st
          | Reloc { static_id = st; offset } ->
            sprintf "%s+%d" (static_id st) offset
          | Null -> "null"
          | Tag n -> sprintf "tag(%d)" n)
        |> String.concat ~sep:", "
      in
      let ptrs =
        Bitmap.to_word_indices ptr_bitmap
        |> List.map ~f:Int.to_string
        |> String.concat ~sep:","
      in
      let desc_s =
        Option.value_map header_desc ~default:"" ~f:(fun sid ->
          sprintf " desc=%s" (static_id sid))
      in
      bprintf
        buf
        "static %s = scanned [%s] ptrs=[%s]%s\n"
        (static_id s.id)
        ws
        ptrs
        desc_s);
  Map.iter p.globals ~f:(fun (g : Global.t) ->
    let init_str =
      match g.init with
      | Zero -> ""
      | Bytes bytes -> sprintf " = bytes %S" bytes
      | Words words ->
        let ws =
          Array.to_list words
          |> List.map ~f:(function
            | Static_data.Word.Int64 n -> sprintf "%Ld" n
            | Fn_addr f -> sprintf "fn_addr(%s)" (fn_ref ~program:p f)
            | Static_addr st -> sprintf "static_addr(%s)" (static_id st)
            | Reloc { static_id = st; offset } ->
              sprintf "reloc(%s+%d)" (static_id st) offset
            | Null -> "null"
            | Tag n -> sprintf "tag(%d)" n)
          |> String.concat ~sep:", "
        in
        sprintf " = words [%s]" ws
    in
    let ptrs =
      Bitmap.to_word_indices g.ptr_bitmap
      |> List.map ~f:Int.to_string
      |> String.concat ~sep:","
    in
    bprintf
      buf
      "global %s %s: bytes=%d align=%d ptrs=[%s]%s%s\n"
      (global_id g.id)
      g.name
      g.bytes
      g.align
      ptrs
      (if g.mutable_ then " mut" else "")
      init_str);
  if not (Array.is_empty p.exn_names)
  then
    bprintf
      buf
      "exns = [%s]\n"
      (Array.to_list p.exn_names
       |> List.mapi ~f:(fun i name -> sprintf "%d:%S" i name)
       |> String.concat ~sep:", ");
  Array.iter p.externs ~f:(fun (e : Extern_decl.t) ->
    let args = String.concat ~sep:", " (List.map e.param_tys ~f:Ty.to_string) in
    let ret = Option.value_map e.ret_ty ~default:"void" ~f:Ty.to_string in
    bprintf buf "extern %s %S(%s) -> %s\n" (extern_id e.id) e.symbol args ret);
  if not (List.is_empty p.init_fns)
  then
    bprintf
      buf
      "init = [%s]\n"
      (String.concat ~sep:", " (List.map p.init_fns ~f:(fn_ref ~program:p)));
  Option.iter p.entry_fn ~f:(fun entry_fn ->
    bprintf buf "entry = %s\n\n" (fn_ref ~program:p entry_fn));
  Map.iter p.functions ~f:(fun fn ->
    add_fn ~program:p buf fn;
    Buffer.add_char buf '\n');
  Buffer.contents buf
;;
