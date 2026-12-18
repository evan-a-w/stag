open! Import
open Ir_builder_intf

module Local_type_desc_key = struct
  module T = struct
    type t = int * Bitmap.t [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let sanitize_sym s =
  String.map s ~f:(fun c ->
    if Char.is_alphanum c || Char.(c = '_') then c else '_')
;;

let fn_symbol (fn : Core_ir.Fn.t) =
  sprintf "stag_fn_%d_%s" (Core_ir.Fn_id.to_int fn.id) (sanitize_sym fn.name)
;;

let mangled_static_name = Linking.static_symbol
let mangled_global_name = Linking.global_symbol

let addr_space_int : Core_ir.Addr_space.t -> int = function
  | Raw -> 0
  | Gc -> 1
;;

let c_int_attr : C_int.t -> Param_attr.t option = function
  | Int8 | Int16 -> Some Signext
  | Uint8 | Uint16 -> Some Zeroext
  | Int32 | Int | Uint32 | Uint | Int64 | Long | Uint64 | Ulong | Size_t -> None
;;

(* Narrow C integer/bool/char parameter attributes: keep signext/zeroext on
   parameters (required by aarch64-apple-darwin), while leaving return
   attributes as None on both declare and call sites so LLVM always
   extracts/extends from the low 8/16 bits (required for AAPCS64 soundness on
   aarch64-linux, and sound on x86_64-linux and aarch64-darwin). *)
let extern_arg_attr : C_signature.Arg.t -> Param_attr.t option = function
  | Bool -> Some Zeroext
  | Char -> Some Signext
  | C_int kind -> c_int_attr kind
  | Int | String | Raw_ptr -> None
;;

(* Narrow C integer/bool/char return attributes on exported C-ABI definitions:
   signext/zeroext ensures the callee extends the return value into the return
   register (required by aarch64-apple-darwin C callers and sound everywhere). *)
let export_result_attr : C_signature.Result.t -> Param_attr.t option = function
  | Bool -> Some Zeroext
  | Char -> Some Signext
  | C_int kind -> c_int_attr kind
  | Int | Raw_ptr | Unit -> None
;;

let runtime_param_attr : Core_ir.Ty.t -> Param_attr.t option = function
  | I8 -> Some Zeroext
  | I16 | I32 | I64 | F64 | Ptr _ -> None
;;

module Abi_ty = struct
  type t =
    | Void
    | I8
    | I16
    | I32
    | I64
    | F64
    | Ptr
  [@@deriving equal, sexp_of]

  let of_core_ty : Core_ir.Ty.t -> t = function
    | I8 -> I8
    | I16 -> I16
    | I32 -> I32
    | I64 -> I64
    | F64 -> F64
    | Ptr _ -> Ptr
  ;;

  let of_core_ret_ty : Core_ir.Ty.t option -> t = function
    | None -> Void
    | Some ty -> of_core_ty ty
  ;;
end

module Extern_sig = struct
  type t =
    { params : (Abi_ty.t * Param_attr.t option) list
    ; ret : Abi_ty.t * Param_attr.t option
    }
  [@@deriving equal, sexp_of]
end

module Rt_helper = struct
  type t =
    | Rt_init
    | Rt_shutdown
    | Register_exn_names
    | Register_static_blocks
    | Register_global_roots_desc
    | Unregister_global_roots_desc
    | Shadow_enter_chunk
    | Shadow_leave_chunk
    | Clear_dead_region_ptrs_frame
    | Gc_alloc
    | Gc_alloc_array
    | Region_alloc
    | Region_alloc_array
    | Region_enter
    | Region_exit
    | Exn_push
    | Exn_pop
    | Raise
    | Setjmp
  [@@deriving enumerate]

  let c_name = function
    | Rt_init -> "stag_rt_init"
    | Rt_shutdown -> "stag_rt_shutdown"
    | Register_exn_names -> "stag_register_exn_names"
    | Register_static_blocks -> "stag_register_static_blocks"
    | Register_global_roots_desc -> "stag_register_global_roots_desc"
    | Unregister_global_roots_desc -> "stag_unregister_global_roots_desc"
    | Shadow_enter_chunk -> "stag_shadow_enter_chunk"
    | Shadow_leave_chunk -> "stag_shadow_leave_chunk"
    | Clear_dead_region_ptrs_frame -> "stag_clear_dead_region_ptrs_frame"
    | Gc_alloc -> "stag_gc_alloc"
    | Gc_alloc_array -> "stag_gc_alloc_array"
    | Region_alloc -> "stag_region_alloc"
    | Region_alloc_array -> "stag_region_alloc_array"
    | Region_enter -> "stag_region_enter"
    | Region_exit -> "stag_region_exit"
    | Exn_push -> "stag_exn_push"
    | Exn_pop -> "stag_exn_pop"
    | Raise -> "stag_raise"
    | Setjmp -> "_setjmp"
  ;;

  let sig_ : t -> Extern_sig.t = function
    | Rt_init -> { params = [ I32, None; Ptr, None ]; ret = Void, None }
    | Rt_shutdown | Shadow_leave_chunk -> { params = []; ret = Void, None }
    | Register_exn_names ->
      { params = [ I64, None; Ptr, None; I64, None ]; ret = Void, None }
    | Register_static_blocks
    | Register_global_roots_desc
    | Clear_dead_region_ptrs_frame ->
      { params = [ Ptr, None; I64, None ]; ret = Void, None }
    | Shadow_enter_chunk | Gc_alloc | Region_alloc ->
      { params = [ I64, None ]; ret = Ptr, None }
    | Gc_alloc_array | Region_alloc_array ->
      { params = [ Ptr, None; I64, None ]; ret = Ptr, None }
    | Region_exit -> { params = [ I64, None ]; ret = Void, None }
    | Region_enter -> { params = []; ret = I64, None }
    | Exn_push | Exn_pop | Raise | Unregister_global_roots_desc ->
      { params = [ Ptr, None ]; ret = Void, None }
    | Setjmp -> { params = [ Ptr, None ]; ret = I32, None }
  ;;

  let attrs : t -> Fn_attr.t list = function
    | Raise -> [ Noreturn ]
    | Setjmp -> [ Returns_twice ]
    | Shadow_enter_chunk | Shadow_leave_chunk -> [ Cold ]
    | Rt_init
    | Rt_shutdown
    | Register_exn_names
    | Register_static_blocks
    | Register_global_roots_desc
    | Unregister_global_roots_desc
    | Clear_dead_region_ptrs_frame
    | Gc_alloc
    | Gc_alloc_array
    | Region_alloc
    | Region_alloc_array
    | Region_enter
    | Region_exit
    | Exn_push
    | Exn_pop -> []
  ;;
end

let shadow_current_symbol = "stag_shadow_current"

let fn_can_collect (fn : Core_ir.Fn.t) =
  Array.exists fn.blocks ~f:(fun (blk : Core_ir.Block.t) ->
    Array.exists blk.instrs ~f:(fun (ins : Core_ir.Instr.t) ->
      Core_ir.Instr.Op.can_collect ins.op))
;;

(* Frames of functions that can't collect are allocas: the GC never sees them. *)
let needs_shadow_frame (fn : Core_ir.Fn.t) =
  Option.is_some fn.frame && fn_can_collect fn
;;

(* Freestanding code (the Stag runtime) implements the shadow stack: pushing a
   frame on it could recurse into it. *)
let validate_no_shadow_frames (functions : Core_ir.Fn.t Core_ir.Fn_id.Map.t) =
  match Map.data functions |> List.filter ~f:needs_shadow_frame with
  | [] -> Ok ()
  | fns ->
    Or_error.error_s
      [%message
        "Stag_llvm.Emit: freestanding functions would push shadow frames"
          ~fns:
            (List.map fns ~f:(fun (fn : Core_ir.Fn.t) -> fn.id, fn.name)
             : (Core_ir.Fn_id.t * string) list)]
;;

let emitted_reserved_symbols =
  [ "main"
  ; shadow_current_symbol
  ; "stag_exn_names"
  ; "stag_static_blocks"
  ; "stag_empty_block"
  ; "stag_empty_bytes"
  ]
;;

let reserved_extern_symbols =
  String.Set.of_list
    (emitted_reserved_symbols
     @ List.map Rt_helper.all ~f:Rt_helper.c_name
     @ List.map Core_ir.Runtime_fn.all ~f:Core_ir.Runtime_fn.c_name)
;;

let reserved_extern_prefixes =
  [ "stag_fn_"
  ; "stag_s_"
  ; "stag_g_"
  ; "stag_local_desc_"
  ; "stag_exn_name_"
  ; "stag_jit_entry_"
  ; "stag_jit_program_"
  ; "stag_jit_fini_"
  ; "stag_program_digest"
  ; "llvm."
  ]
;;

let is_reserved_extern_symbol sym =
  Set.mem reserved_extern_symbols sym
  || List.exists reserved_extern_prefixes ~f:(fun prefix ->
    String.is_prefix sym ~prefix)
;;

let validate_externs (externs : Core_ir.Extern_decl.t array) =
  Array.fold_result externs ~init:() ~f:(fun () ext ->
    if is_reserved_extern_symbol ext.symbol
    then
      Or_error.error_s
        [%message
          "Stag_llvm.Emit: external symbol collides with a reserved \
           compiler/runtime symbol"
            ~symbol:ext.symbol]
    else Ok ())
;;

let validate_exports
  ~freestanding
  (externs : Core_ir.Extern_decl.t array)
  (functions : Core_ir.Fn.t Core_ir.Fn_id.Map.t)
  =
  let extern_syms =
    Array.to_list externs
    |> List.map ~f:(fun (e : Core_ir.Extern_decl.t) -> e.symbol)
    |> String.Set.of_list
  in
  let seen = String.Hash_set.create () in
  Map.data functions
  |> List.fold_result ~init:() ~f:(fun () (fn : Core_ir.Fn.t) ->
    match fn.export with
    | None -> Ok ()
    | Some (sym, _) ->
      if Set.mem extern_syms sym
      then
        Or_error.error_s
          [%message
            "Stag_llvm.Emit: exported symbol collides with external symbol"
              ~symbol:sym]
      else if Hash_set.mem seen sym
      then
        Or_error.error_s
          [%message "Stag_llvm.Emit: duplicate exported symbol" ~symbol:sym]
      else if (not freestanding) && Set.mem reserved_extern_symbols sym
      then
        Or_error.error_s
          [%message
            "Stag_llvm.Emit: exported symbol collides with a reserved \
             compiler/runtime symbol"
              ~symbol:sym]
      else if List.exists reserved_extern_prefixes ~f:(fun prefix ->
                String.is_prefix sym ~prefix)
      then
        Or_error.error_s
          [%message
            "Stag_llvm.Emit: exported symbol uses a reserved compiler prefix"
              ~symbol:sym]
      else (
        Hash_set.add seen sym;
        Ok ()))
;;

let map_binop : Core_ir.Instr.Binop.t -> Binop.t = function
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Sdiv -> Sdiv
  | Srem -> Srem
  | Udiv -> Udiv
  | Urem -> Urem
  | And -> And
  | Or -> Or
  | Xor -> Xor
  | Shl -> Shl
  | Lshr -> Lshr
  | Ashr -> Ashr
;;

let map_icmp : Core_ir.Instr.Icmp.t -> Icmp_pred.t = function
  | Eq -> Eq
  | Ne -> Ne
  | Slt -> Slt
  | Sle -> Sle
  | Sgt -> Sgt
  | Sge -> Sge
  | Ult -> Ult
  | Ule -> Ule
  | Ugt -> Ugt
  | Uge -> Uge
;;

let compute_rpo (fn : Core_ir.Fn.t) =
  let n = Array.length fn.blocks in
  let visited = Array.create ~len:n false in
  let postorder = Queue.create () in
  let rec dfs idx =
    if not visited.(idx)
    then (
      visited.(idx) <- true;
      Core_ir.Terminator.iter_targets fn.blocks.(idx).term ~f:(fun target _ ->
        dfs (Core_ir.Block_id.to_int target));
      Queue.enqueue postorder idx)
  in
  dfs (Core_ir.Block_id.to_int fn.entry);
  let rpo = Queue.to_list postorder |> List.rev in
  visited, rpo
;;

module Make (B : Ir_builder_intf.S) = struct
  (** Where a function keeps [fn.frame]. A function in which the GC can't run
      needs no roots, so keeps it in an [alloca], which LLVM can promote to
      registers. *)
  module Frame = struct
    type t =
      | No_frame
      | Local_frame of
          { base : B.value
          ; desc : B.value
          }
      | Shadow_frame of
          { frame : B.value (** Its header, for popping it. *)
          ; base : B.value
          ; desc : B.value
          }
  end

  let frame_base : Frame.t -> B.value = function
    | No_frame -> failwith "Stag_llvm.Emit: frame address without a frame"
    | Local_frame { base; desc = _ }
    | Shadow_frame { frame = _; base; desc = _ } -> base
  ;;

  let llvm_ty b : Core_ir.Ty.t -> B.ty = function
    | I64 -> B.i64 b
    | I32 -> B.i32 b
    | I16 -> B.i16 b
    | I8 -> B.i8 b
    | F64 -> B.f64 b
    | Ptr as_ -> B.ptr b ~addr_space:(addr_space_int as_)
  ;;

  let llvm_ret_ty b : Core_ir.Ty.t option -> B.ty = function
    | None -> B.void b
    | Some ty -> llvm_ty b ty
  ;;

  let llvm_c_ty b : Core_ir.Ty.t -> B.ty = function
    | Ptr _ -> B.ptr b ~addr_space:0
    | other -> llvm_ty b other
  ;;

  let llvm_c_ret_ty b : Core_ir.Ty.t option -> B.ty = function
    | None -> B.void b
    | Some ty -> llvm_c_ty b ty
  ;;

  let emit
    ?(freestanding = false)
    ?(linking = Linking.Program)
    ?(gc_debug = Gc_debug.enabled ())
    (program : Core_ir.Program.t)
    : B.result Or_error.t
    =
    Type_desc.catch
    @@ fun () ->
    let%bind.Or_error jit =
      match linking with
      | Jit_program_object m ->
        (match m.program_object with
         | Some obj -> Ok (Some (m, obj, `Program))
         | None ->
           Or_error.error_string
             "Stag_llvm.Emit: the module has no program object")
      | Jit_run_object m -> Ok (Some (m, m.run_object, `Run))
      | Program | Exported_program -> Ok None
    in
    let extern_unless defines =
      match jit with
      | Some (_, (obj : Core_ir.Lower.Jit.Object.t), _) -> not (defines obj)
      | None -> false
    in
    let fn_is_extern (id : Core_ir.Fn_id.t) =
      extern_unless (fun obj -> Set.mem obj.fns id)
    in
    let static_is_extern (id : Core_ir.Static_id.t) =
      extern_unless (fun obj -> Set.mem obj.statics id)
    in
    let global_is_extern (id : Core_ir.Global_id.t) =
      extern_unless (fun obj -> Set.mem obj.globals id)
    in
    let internal_linkage (default : Linkage.t) ~extern : Linkage.t =
      match linking with
      | Program -> default
      | Exported_program -> External
      | Jit_program_object _ | Jit_run_object _ ->
        if extern then Extern_decl else External
    in
    let%bind.Or_error () = validate_externs program.externs in
    let%bind.Or_error () =
      Core_ir.Verify.check_statics ~is_extern:static_is_extern program
    in
    let%bind.Or_error () =
      validate_exports ~freestanding program.externs program.functions
    in
    let%bind.Or_error () =
      if freestanding
      then validate_no_shadow_frames program.functions
      else Ok ()
    in
    let%bind.Or_error entry_fn_opt =
      if freestanding || Option.is_some jit
      then Ok None
      else (
        match program.entry_fn with
        | Some fid -> Ok (Some fid)
        | None ->
          Or_error.error_string
            "Stag_llvm.Emit: non-freestanding program requires entry_fn")
    in
    let b = B.create () in
    let ty_void = B.void b in
    let ty_i8 = B.i8 b in
    let ty_i16 = B.i16 b in
    let ty_i32 = B.i32 b in
    let ty_i64 = B.i64 b in
    let ty_f64 = B.f64 b in
    let ty_raw = B.ptr b ~addr_space:0 in
    let ty_gc = B.ptr b ~addr_space:1 in
    let llvm_abi_ty : Abi_ty.t -> B.ty = function
      | Void -> ty_void
      | I8 -> ty_i8
      | I16 -> ty_i16
      | I32 -> ty_i32
      | I64 -> ty_i64
      | F64 -> ty_f64
      | Ptr -> ty_raw
    in
    let extern_syms : (B.fn * Extern_sig.t) String.Table.t =
      String.Table.create ()
    in
    let declare_extern_once ~name ~(sig_ : Extern_sig.t) ~attrs =
      match Hashtbl.find extern_syms name with
      | Some (fn, prev_sig) ->
        if Extern_sig.equal prev_sig sig_
        then (
          List.iter attrs ~f:(B.add_fn_attr b fn);
          Ok fn)
        else
          Or_error.error_s
            [%message
              "Stag_llvm.Emit: conflicting external declarations for the same \
               symbol"
                ~symbol:name
                (prev_sig : Extern_sig.t)
                ~new_sig:(sig_ : Extern_sig.t)]
      | None ->
        let params =
          List.map sig_.params ~f:(fun (ty, attr) -> llvm_abi_ty ty, attr)
        in
        let ret =
          let ty, attr = sig_.ret in
          llvm_abi_ty ty, attr
        in
        let fn =
          B.declare_fn
            b
            ~call_conv:C
            ~name
            ~linkage:External
            ~params
            ~ret
            ~attrs
        in
        Hashtbl.set extern_syms ~key:name ~data:(fn, sig_);
        Ok fn
    in
    (* Runtime helper declarations on demand *)
    let rt_helper h =
      declare_extern_once
        ~name:(Rt_helper.c_name h)
        ~sig_:(Rt_helper.sig_ h)
        ~attrs:(Rt_helper.attrs h)
      |> Or_error.ok_exn
    in
    let rt_fn_handle (rfn : Core_ir.Runtime_fn.t) =
      let name = Core_ir.Runtime_fn.c_name rfn in
      let params =
        Core_ir.Runtime_fn.param_tys rfn
        |> List.map ~f:(fun ty -> Abi_ty.of_core_ty ty, runtime_param_attr ty)
      in
      let ret = Abi_ty.of_core_ret_ty (Core_ir.Runtime_fn.ret_ty rfn), None in
      let attrs =
        if Core_ir.Runtime_fn.is_noreturn rfn then [ Fn_attr.Noreturn ] else []
      in
      declare_extern_once ~name ~sig_:{ params; ret } ~attrs |> Or_error.ok_exn
    in
    (* Pass 1: declare all user functions *)
    let user_fns =
      Map.map program.functions ~f:(fun (fn : Core_ir.Fn.t) ->
        let params =
          List.map fn.params ~f:(fun (_, ty) -> llvm_ty b ty, None)
        in
        let ret = llvm_ret_ty b fn.ret, None in
        B.declare_fn
          b
          ~call_conv:Tail
          ~name:(fn_symbol fn)
          ~linkage:(internal_linkage Internal ~extern:(fn_is_extern fn.id))
          ~params
          ~ret
          ~attrs:[])
    in
    (* Declare all C externals *)
    let%bind.Or_error extern_fns =
      Array.to_list program.externs
      |> List.map ~f:(fun (ext : Core_ir.Extern_decl.t) ->
        let params =
          List.map2_exn ext.param_tys ext.signature.args ~f:(fun ty arg ->
            Abi_ty.of_core_ty ty, extern_arg_attr arg)
        in
        let ret = Abi_ty.of_core_ret_ty ext.ret_ty, None in
        declare_extern_once ~name:ext.symbol ~sig_:{ params; ret } ~attrs:[])
      |> Or_error.all
      |> Or_error.map ~f:Array.of_list
    in
    (* Pass 2: declare all static globals *)
    let desc_ty_and_init ({ first_u32; bitmap } : Type_desc.t) =
      let ptrdata_words = Bitmap.ptrdata_words bitmap in
      let bm_words = Bitmap.to_words bitmap in
      let bm_word_count = Array.length bm_words in
      let ty =
        if bm_word_count = 0
        then B.struct_ty b ~packed:false [ ty_i32; ty_i32 ]
        else
          B.struct_ty
            b
            ~packed:false
            [ ty_i32; ty_i32; B.array_ty b ty_i64 bm_word_count ]
      in
      let c0 = B.const_int b ty_i32 (Int64.of_int first_u32) in
      let c1 = B.const_int b ty_i32 (Int64.of_int ptrdata_words) in
      let init =
        if bm_word_count = 0
        then B.const_struct b ~packed:false [ c0; c1 ]
        else (
          let bm_arr =
            B.const_array
              b
              ty_i64
              (Array.to_list bm_words |> List.map ~f:(B.const_int b ty_i64))
          in
          B.const_struct b ~packed:false [ c0; c1; bm_arr ])
      in
      ty, init
    in
    let static_descs =
      Map.filter_map program.statics ~f:(fun (s : Core_ir.Static_data.t) ->
        match s.kind with
        | Type_desc { size_words; ptr_bitmap } ->
          Some
            (desc_ty_and_init
               (Type_desc.Fixed.create_exn ~size_words ~ptr_bitmap))
        | Array_desc { elem_bytes; elem_bitmap } ->
          Some
            (desc_ty_and_init
               (Type_desc.Array.create_aligned_exn ~elem_bytes ~elem_bitmap))
        | C_string _ | Zero_buf _ | Bytes _ | Scanned _ -> None)
    in
    let static_word_ty = function
      | Core_ir.Static_data.Word.Int64 _ | Tag _ -> ty_i64
      | Fn_addr _ | Static_addr _ | Reloc _ | Null -> ty_raw
    in
    let static_globals =
      Map.map program.statics ~f:(fun (s : Core_ir.Static_data.t) ->
        let name = mangled_static_name s.id in
        let linkage =
          internal_linkage Private ~extern:(static_is_extern s.id)
        in
        match s.kind with
        | C_string str ->
          let ty = B.array_ty b ty_i8 (String.length str + 1) in
          B.declare_global b ~name ~linkage ~constant:true ~ty ~align:1
        | Zero_buf len ->
          let ty = B.array_ty b ty_i8 len in
          B.declare_global b ~name ~linkage ~constant:false ~ty ~align:8
        | Type_desc _ | Array_desc _ ->
          let ty, _ = Map.find_exn static_descs s.id in
          B.declare_global b ~name ~linkage ~constant:true ~ty ~align:8
        | Bytes str ->
          let len = String.length str in
          let padded_len = if len = 0 then 8 else (len + 7) / 8 * 8 in
          let ty =
            B.struct_ty
              b
              ~packed:false
              [ ty_i64; B.array_ty b ty_i8 padded_len ]
          in
          B.declare_global b ~name ~linkage ~constant:true ~ty ~align:8
        | Scanned { words; ptr_bitmap = _; header_desc } ->
          let word_tys = Array.to_list words |> List.map ~f:static_word_ty in
          let fields =
            match word_tys with
            | [] -> [ ty_i64; ty_i64 ]
            | _ -> ty_i64 :: word_tys
          in
          let ty = B.struct_ty b ~packed:false fields in
          B.declare_global
            b
            ~name
            ~linkage
            ~constant:(Option.is_none header_desc)
            ~ty
            ~align:8)
    in
    let static_raw_const ?(offset = 0) (sid : Core_ir.Static_id.t) =
      let g_ptr = B.const_global_ptr b (Map.find_exn static_globals sid) in
      match (Map.find_exn program.statics sid).kind with
      | C_string _ | Zero_buf _ | Type_desc _ | Array_desc _ ->
        if offset = 0 then g_ptr else B.const_gep_bytes b g_ptr offset
      | Bytes _ | Scanned _ -> B.const_gep_bytes b g_ptr (8 + offset)
    in
    let static_word_const = function
      | Core_ir.Static_data.Word.Int64 n -> B.const_int b ty_i64 n
      | Fn_addr fid -> B.const_fn_ptr b (Map.find_exn user_fns fid)
      | Static_addr sid -> static_raw_const sid
      | Reloc { static_id; offset } -> static_raw_const ~offset static_id
      | Null -> B.const_null b ty_raw
      | Tag n -> B.const_int b ty_i64 (Int64.of_int n)
    in
    let const_fixed_header_i64 repr ~color =
      Runtime_block.Repr.header_inline repr color
      |> Header.to_int64
      |> Int64_u.to_int64
    in
    let emit_desc_fixed_header_gv ~desc_gv ~color =
      let desc_ptr = B.global_value b desc_gv in
      let desc_i =
        B.build_ptr_to_int
          b
          desc_ptr
          ~from_ty:ty_raw
          ~to_ty:ty_i64
          ~name:"desc_i"
      in
      let shifted =
        B.build_binop
          b
          Shl
          ty_i64
          desc_i
          (B.const_value
             (B.const_int
                b
                ty_i64
                (Int64.of_int Stag_runtime.Abi.header_upper_shift)))
          ~name:"desc_shl"
      in
      let tag = Int64.of_int (Header.low_byte ~kind:Desc_fixed color) in
      B.build_binop
        b
        Or
        ty_i64
        shifted
        (B.const_value (B.const_int b ty_i64 tag))
        ~name:"desc_hdr"
    in
    let emit_desc_fixed_header_val ~desc_sid ~color =
      emit_desc_fixed_header_gv
        ~desc_gv:(Map.find_exn static_globals desc_sid)
        ~color
    in
    let local_type_descs : B.global Local_type_desc_key.Table.t =
      Local_type_desc_key.Table.create ()
    in
    let next_local_desc = ref 0 in
    let intern_local_type_desc ~size_words ~ptr_bitmap =
      Hashtbl.find_or_add
        local_type_descs
        (size_words, ptr_bitmap)
        ~default:(fun () ->
          let id = !next_local_desc in
          incr next_local_desc;
          let desc = Type_desc.Fixed.create_exn ~size_words ~ptr_bitmap in
          let ty, init = desc_ty_and_init desc in
          let gv =
            B.declare_global
              b
              ~name:(sprintf "stag_local_desc_%d" id)
              ~linkage:Private
              ~constant:true
              ~ty
              ~align:8
          in
          B.set_initializer b gv init;
          gv)
    in
    let emit_local_fixed_desc_i64 ~size_words ~ptr_bitmap ~color =
      let repr = Runtime_block.Repr.fixed_words ~size_words ~ptr_bitmap in
      if not (Runtime_block.Repr.needs_desc repr)
      then
        B.const_value
          (B.const_int b ty_i64 (const_fixed_header_i64 repr ~color))
      else (
        let desc_gv = intern_local_type_desc ~size_words ~ptr_bitmap in
        emit_desc_fixed_header_gv ~desc_gv ~color)
    in
    (* Pass 3: initialize the static globals the object defines (what it only
       declares may name what it doesn't) *)
    let static_blocks_ptrs = Queue.create () in
    let desc_fixed_statics = Queue.create () in
    Map.iter program.statics ~f:(fun (s : Core_ir.Static_data.t) ->
      let g = Map.find_exn static_globals s.id in
      if not (static_is_extern s.id)
      then (
        match s.kind with
        | C_string str -> B.set_initializer b g (B.const_bytes b (str ^ "\000"))
        | Zero_buf len ->
          B.set_initializer b g (B.const_zero b (B.array_ty b ty_i8 len))
        | Type_desc _ | Array_desc _ ->
          let _, init = Map.find_exn static_descs s.id in
          B.set_initializer b g init
        | Bytes str ->
          let len = String.length str in
          let padded_len = if len = 0 then 8 else (len + 7) / 8 * 8 in
          let pad = padded_len - len in
          let hdr =
            Header.bytes ~length:len Immortal
            |> Header.to_int64
            |> Int64_u.to_int64
          in
          let bytes_const = B.const_bytes b (str ^ String.make pad '\000') in
          let init =
            B.const_struct
              b
              ~packed:false
              [ B.const_int b ty_i64 hdr; bytes_const ]
          in
          B.set_initializer b g init;
          Queue.enqueue
            static_blocks_ptrs
            (B.const_gep_bytes b (B.const_global_ptr b g) 8)
        | Scanned { words; ptr_bitmap; header_desc } ->
          let size_words = Array.length words in
          let hdr =
            match header_desc with
            | Some desc_sid ->
              Queue.enqueue desc_fixed_statics (g, desc_sid);
              0L
            | None ->
              const_fixed_header_i64
                (Runtime_block.Repr.fixed_words ~size_words ~ptr_bitmap)
                ~color:Immortal
          in
          let payload_consts =
            Array.to_list words |> List.map ~f:static_word_const
          in
          let fields =
            match payload_consts with
            | [] -> [ B.const_int b ty_i64 hdr; B.const_int b ty_i64 0L ]
            | _ -> B.const_int b ty_i64 hdr :: payload_consts
          in
          B.set_initializer b g (B.const_struct b ~packed:false fields);
          Queue.enqueue
            static_blocks_ptrs
            (B.const_gep_bytes b (B.const_global_ptr b g) 8)));
    let patch_desc_fixed_statics () =
      Queue.iter desc_fixed_statics ~f:(fun (gv, desc_sid) ->
        let hdr_v = emit_desc_fixed_header_val ~desc_sid ~color:Immortal in
        B.build_store
          b
          ~volatile:false
          ~addr_space:0
          ty_i64
          ~value:hdr_v
          ~ptr:(B.global_value b gv))
    in
    let global_linkage (g : Core_ir.Global.t) =
      internal_linkage Internal ~extern:(global_is_extern g.id)
    in
    (* Pass 4: declare program globals *)
    let global_vars =
      Map.map program.globals ~f:(fun (g : Core_ir.Global.t) ->
        if g.bytes > 0
        then (
          let align = Int.max 8 g.align in
          let alloc_bytes =
            if Bitmap.is_empty g.ptr_bitmap
            then g.bytes
            else (g.bytes + 7) / 8 * 8
          in
          let name = mangled_global_name g.id in
          let gv =
            match g.init with
            | Zero ->
              let ty = B.array_ty b ty_i8 alloc_bytes in
              let gv =
                B.declare_global
                  b
                  ~name
                  ~linkage:(global_linkage g)
                  ~constant:false
                  ~ty
                  ~align
              in
              B.set_initializer b gv (B.const_zero b ty);
              gv
            | Bytes bytes ->
              let pad = alloc_bytes - String.length bytes in
              let ty = B.array_ty b ty_i8 alloc_bytes in
              let gv =
                B.declare_global
                  b
                  ~name
                  ~linkage:(global_linkage g)
                  ~constant:false
                  ~ty
                  ~align
              in
              let data =
                if pad > 0 then bytes ^ String.make pad '\000' else bytes
              in
              B.set_initializer b gv (B.const_bytes b data);
              gv
            | Words words ->
              let field_tys =
                Array.to_list words |> List.map ~f:static_word_ty
              in
              let ty = B.struct_ty b ~packed:false field_tys in
              let gv =
                B.declare_global
                  b
                  ~name
                  ~linkage:(global_linkage g)
                  ~constant:false
                  ~ty
                  ~align
              in
              (* What an object only declares is initialised where it is
                 defined; its words may name what this object doesn't. *)
              if not (global_is_extern g.id)
              then (
                let field_consts =
                  Array.to_list words |> List.map ~f:static_word_const
                in
                B.set_initializer
                  b
                  gv
                  (B.const_struct b ~packed:false field_consts));
              gv
          in
          Some gv)
        else None)
    in
    (* Pass 5: exception name table and static blocks table *)
    let exn_names_table =
      let first_exn, exn_names =
        match jit with
        | Some (_, obj, _) -> obj.first_exn, obj.exn_names
        | None -> 0, program.exn_names
      in
      let n = Array.length exn_names in
      if freestanding || n <= 0
      then None
      else (
        let name_ptrs =
          List.init n ~f:(fun offset ->
            let i = first_exn + offset in
            let exn_name = exn_names.(offset) in
            let str_ty = B.array_ty b ty_i8 (String.length exn_name + 1) in
            let gv =
              B.declare_global
                b
                ~name:(sprintf "stag_exn_name_%d" i)
                ~linkage:Private
                ~constant:true
                ~ty:str_ty
                ~align:1
            in
            B.set_initializer b gv (B.const_bytes b (exn_name ^ "\000"));
            B.const_global_ptr b gv)
        in
        let table_ty = B.array_ty b ty_raw n in
        let table =
          B.declare_global
            b
            ~name:"stag_exn_names"
            ~linkage:Private
            ~constant:true
            ~ty:table_ty
            ~align:8
        in
        B.set_initializer b table (B.const_array b ty_raw name_ptrs);
        Some (first_exn, table, n))
    in
    let static_blocks_table =
      let ptrs = Queue.to_list static_blocks_ptrs in
      let n = List.length ptrs in
      if freestanding || n = 0
      then None
      else (
        let table_ty = B.array_ty b ty_raw n in
        let table =
          B.declare_global
            b
            ~name:"stag_static_blocks"
            ~linkage:Private
            ~constant:true
            ~ty:table_ty
            ~align:8
        in
        B.set_initializer b table (B.const_array b ty_raw ptrs);
        Some (table, n))
    in
    (match linking with
     | Exported_program ->
       let digest = Linking.program_digest program in
       let gv =
         B.declare_global
           b
           ~name:Linking.digest_symbol
           ~linkage:External
           ~constant:true
           ~ty:(B.array_ty b ty_i8 (String.length digest + 1))
           ~align:1
       in
       B.set_initializer b gv (B.const_bytes b (digest ^ "\000"))
     | Program | Jit_program_object _ | Jit_run_object _ -> ());
    (* Shadow frames are pushed and popped inline, calling the runtime only to
       move between chunks (see docs/perf-calls.md). *)
    let shadow_current =
      lazy
        (B.declare_global
           b
           ~name:shadow_current_symbol
           ~linkage:Extern_decl
           ~constant:false
           ~ty:ty_raw
           ~align:8)
    in
    let shadow_field ss off ~name =
      B.build_gep_bytes_const b ~addr_space:0 ss off ~name
    in
    let load_shadow_stack () =
      B.build_load
        b
        ~volatile:false
        ~addr_space:0
        ty_raw
        (B.global_value b (force shadow_current))
        ~name:"ss"
    in
    let load_raw ptr ~name =
      B.build_load b ~volatile:false ~addr_space:0 ty_raw ptr ~name
    in
    let store_raw ptr value =
      B.build_store b ~volatile:false ~addr_space:0 ty_raw ~value ~ptr
    in
    let i64_const n = B.const_value (B.const_int b ty_i64 (Int64.of_int n)) in
    (* Only the traced words need initialising: the GC reads no others, and
       lowering initialises the rest before reading them. *)
    let init_frame_words ~base ~size_words ~ptr_bitmap =
      let junk = gc_debug in
      let fill ~first ~count ~byte =
        if count > 0
        then
          B.build_memset
            b
            ~volatile:false
            ~dst:(shadow_field base (first * 8) ~name:"words")
            ~byte
            ~bytes:(i64_const (count * 8))
      in
      let next = ref 0 in
      Bitmap.iter_set_runs ptr_bitmap ~f:(fun ~first ~count ->
        if junk
        then fill ~first:!next ~count:(first - !next) ~byte:Gc_debug.junk_byte;
        fill ~first ~count ~byte:0;
        next := first + count);
      if junk
      then
        fill ~first:!next ~count:(size_words - !next) ~byte:Gc_debug.junk_byte
    in
    let emit_shadow_push ~llvm_fn ~bytes ~ptr_bitmap =
      let size_words = (bytes + 7) / 8 in
      let desc =
        emit_local_fixed_desc_i64 ~size_words ~ptr_bitmap ~color:Unmarked
      in
      let frame_bytes =
        Stag_runtime.Abi.shadow_frame_header_bytes + (size_words * 8)
      in
      let ss = load_shadow_stack () in
      let top_p =
        shadow_field ss Stag_runtime.Abi.shadow_stack_off_top ~name:"ss_top_p"
      in
      let top = load_raw top_p ~name:"ss_top" in
      let limit =
        load_raw
          (shadow_field
             ss
             Stag_runtime.Abi.shadow_stack_off_limit
             ~name:"ss_limit_p")
          ~name:"ss_limit"
      in
      let avail =
        B.build_binop
          b
          Sub
          ty_i64
          (B.build_ptr_to_int
             b
             limit
             ~from_ty:ty_raw
             ~to_ty:ty_i64
             ~name:"limit_i")
          (B.build_ptr_to_int b top ~from_ty:ty_raw ~to_ty:ty_i64 ~name:"top_i")
          ~name:"ss_avail"
      in
      let fits =
        B.build_icmp b Uge ty_i64 avail (i64_const frame_bytes) ~name:"ss_fits"
      in
      let fast = B.append_block b llvm_fn ~name:"push_fast" in
      let slow = B.append_block b llvm_fn ~name:"push_slow" in
      let pushed = B.append_block b llvm_fn ~name:"pushed" in
      B.build_cond_br b ~cond:fits ~then_:fast ~else_:slow;
      B.position_at_end b fast;
      store_raw
        top_p
        (B.build_gep_bytes_const
           b
           ~addr_space:0
           top
           frame_bytes
           ~name:"ss_new_top");
      B.build_br b pushed;
      B.position_at_end b slow;
      let chunk_frame =
        B.build_call
          b
          ~must_tail:false
          ~callee:(rt_helper Shadow_enter_chunk)
          ~args:[ ty_i64, None, i64_const frame_bytes ]
          ~ret:(ty_raw, None)
          ~attrs:[]
          ~name:"chunk_frame"
        |> Option.value_exn
      in
      B.build_br b pushed;
      B.position_at_end b pushed;
      let phi = B.build_phi b ty_raw ~name:"frame" in
      B.add_incoming b phi [ top, fast; chunk_frame, slow ];
      let frame = B.phi_value phi in
      let ss_frame_p =
        shadow_field
          ss
          Stag_runtime.Abi.shadow_stack_off_frame
          ~name:"ss_frame_p"
      in
      store_raw
        (shadow_field
           frame
           Stag_runtime.Abi.shadow_frame_off_prev
           ~name:"prev_p")
        (load_raw ss_frame_p ~name:"prev");
      B.build_store
        b
        ~volatile:false
        ~addr_space:0
        ty_i64
        ~value:desc
        ~ptr:
          (shadow_field
             frame
             Stag_runtime.Abi.shadow_frame_off_desc
             ~name:"desc_p");
      store_raw ss_frame_p frame;
      let base =
        shadow_field
          frame
          Stag_runtime.Abi.shadow_frame_header_bytes
          ~name:"frame_base"
      in
      init_frame_words ~base ~size_words ~ptr_bitmap;
      Frame.Shadow_frame { frame; base; desc }, pushed
    in
    let emit_shadow_pop_inline ~llvm_fn ~frame =
      let ss = load_shadow_stack () in
      store_raw
        (shadow_field
           ss
           Stag_runtime.Abi.shadow_stack_off_frame
           ~name:"ss_frame_p")
        (load_raw
           (shadow_field
              frame
              Stag_runtime.Abi.shadow_frame_off_prev
              ~name:"prev_p")
           ~name:"prev");
      let chunk_start =
        load_raw
          (shadow_field
             ss
             Stag_runtime.Abi.shadow_stack_off_chunk_start
             ~name:"ss_chunk_start_p")
          ~name:"ss_chunk_start"
      in
      let first_in_chunk =
        B.build_icmp b Eq ty_raw frame chunk_start ~name:"first_in_chunk"
      in
      let fast = B.append_block b llvm_fn ~name:"pop_fast" in
      let slow = B.append_block b llvm_fn ~name:"pop_slow" in
      let popped = B.append_block b llvm_fn ~name:"popped" in
      B.build_cond_br b ~cond:first_in_chunk ~then_:slow ~else_:fast;
      B.position_at_end b fast;
      store_raw
        (shadow_field ss Stag_runtime.Abi.shadow_stack_off_top ~name:"ss_top_p")
        frame;
      B.build_br b popped;
      B.position_at_end b slow;
      ignore
        (B.build_call
           b
           ~must_tail:false
           ~callee:(rt_helper Shadow_leave_chunk)
           ~args:[]
           ~ret:(ty_void, None)
           ~attrs:[]
           ~name:""
         : B.value option);
      B.build_br b popped;
      B.position_at_end b popped
    in
    (* Pass 6: emit user function bodies *)
    let emit_fn (fn : Core_ir.Fn.t) =
      let llvm_fn = Map.find_exn user_fns fn.id in
      let param_names =
        List.map fn.params ~f:(fun (v, _) ->
          sprintf "p%d" (Core_ir.Vreg.to_int v))
      in
      let param_vals = B.define_fn b llvm_fn ~param_names in
      let vreg_val = Core_ir.Vreg.Table.create () in
      let vreg_ty = Core_ir.Vreg.Table.create () in
      List.iter2_exn fn.params param_vals ~f:(fun (v, ty) llvm_v ->
        Hashtbl.set vreg_val ~key:v ~data:llvm_v;
        Hashtbl.set vreg_ty ~key:v ~data:ty);
      let volatile = fn.exn_slots > 0 in
      let prologue = B.append_block b llvm_fn ~name:"prologue" in
      B.position_at_end b prologue;
      let scalar_allocas =
        Array.mapi
          fn.scalar_slots
          ~f:(fun i { Core_ir.Fn.Scalar_slot_decl.bytes; align } ->
            let alloc_bytes = Int.max 1 bytes in
            B.build_alloca
              b
              (B.array_ty b ty_i8 alloc_bytes)
              ~align
              ~name:(sprintf "ss%d" i))
      in
      let exn_allocas =
        Array.init fn.exn_slots ~f:(fun i ->
          B.build_alloca
            b
            (B.array_ty b ty_i8 Core_ir.Exn_slot.bytes)
            ~align:16
            ~name:(sprintf "exn%d" i))
      in
      let frame, prologue_end =
        match fn.frame with
        | None -> Frame.No_frame, prologue
        | Some { bytes; ptr_bitmap } ->
          if not (needs_shadow_frame fn)
          then (
            let size_words = (bytes + 7) / 8 in
            let desc =
              emit_local_fixed_desc_i64 ~size_words ~ptr_bitmap ~color:Unmarked
            in
            let base =
              B.build_alloca
                b
                (B.array_ty b ty_i8 (Int.max 8 (size_words * 8)))
                ~align:8
                ~name:"frame_base"
            in
            init_frame_words ~base ~size_words ~ptr_bitmap;
            Frame.Local_frame { base; desc }, prologue)
          else emit_shadow_push ~llvm_fn ~bytes ~ptr_bitmap
      in
      let reachable, rpo = compute_rpo fn in
      let n_blocks = Array.length fn.blocks in
      let llvm_blocks : B.block option array =
        Array.create ~len:n_blocks None
      in
      let block_phis : B.phi list array = Array.create ~len:n_blocks [] in
      (* Create LLVM blocks and block-param phis for all reachable blocks *)
      List.iter rpo ~f:(fun bb_idx ->
        let bb = fn.blocks.(bb_idx) in
        let lbb = B.append_block b llvm_fn ~name:(sprintf "bb%d" bb_idx) in
        llvm_blocks.(bb_idx) <- Some lbb;
        if not (List.is_empty bb.params)
        then (
          B.position_at_end b lbb;
          let phis =
            List.map bb.params ~f:(fun (v, ty) ->
              let phi =
                B.build_phi
                  b
                  (llvm_ty b ty)
                  ~name:(sprintf "v%d" (Core_ir.Vreg.to_int v))
              in
              Hashtbl.set vreg_val ~key:v ~data:(B.phi_value phi);
              Hashtbl.set vreg_ty ~key:v ~data:ty;
              phi)
          in
          block_phis.(bb_idx) <- phis));
      (* Finish prologue jump to fn.entry *)
      B.position_at_end b prologue_end;
      let entry_lbb =
        Option.value_exn llvm_blocks.(Core_ir.Block_id.to_int fn.entry)
      in
      B.build_br b entry_lbb;
      let get_val v = Hashtbl.find_exn vreg_val v in
      let get_ty v = Hashtbl.find_exn vreg_ty v in
      let get_as v =
        match get_ty v with
        | Ptr as_ -> addr_space_int as_
        | other ->
          raise_s
            [%message
              "Stag_llvm.Emit: expected pointer vreg"
                (v : Core_ir.Vreg.t)
                (other : Core_ir.Ty.t)]
      in
      let cast_gc_to_raw v =
        B.build_addrspace_cast b v ~from_ty:ty_gc ~to_ty:ty_raw ~name:"raw"
      in
      let cast_raw_to_gc v =
        B.build_addrspace_cast b v ~from_ty:ty_raw ~to_ty:ty_gc ~name:"gc"
      in
      let emit_shadow_pop () =
        match frame with
        | No_frame | Local_frame _ -> ()
        | Shadow_frame { frame; base = _; desc = _ } ->
          emit_shadow_pop_inline ~llvm_fn ~frame
      in
      let phi_edges : (B.block * Core_ir.Vreg.t list) Queue.t array =
        Array.init n_blocks ~f:(fun _ -> Queue.create ())
      in
      let emit_instr (ins : Core_ir.Instr.t) =
        let dst_name =
          match ins.dst with
          | Some (v, _) -> sprintf "v%d" (Core_ir.Vreg.to_int v)
          | None -> ""
        in
        let record_dst v_opt =
          match ins.dst, v_opt with
          | Some (v, ty), Some llvm_v ->
            Hashtbl.set vreg_val ~key:v ~data:llvm_v;
            Hashtbl.set vreg_ty ~key:v ~data:ty
          | None, None -> ()
          | _ ->
            raise_s
              [%message
                "Stag_llvm.Emit: dst/value mismatch" (ins : Core_ir.Instr.t)]
        in
        match ins.op with
        | Const_i64 n ->
          record_dst (Some (B.const_value (B.const_int b ty_i64 n)))
        | Const_i32 n ->
          record_dst
            (Some (B.const_value (B.const_int b ty_i32 (Int64.of_int32 n))))
        | Const_i16 n ->
          record_dst
            (Some (B.const_value (B.const_int b ty_i16 (Int64.of_int n))))
        | Const_i8 n ->
          record_dst
            (Some (B.const_value (B.const_int b ty_i8 (Int64.of_int n))))
        | Const_f64 f -> record_dst (Some (B.const_value (B.const_f64 b f)))
        | Null_ptr as_ ->
          record_dst
            (Some
               (B.const_value
                  (B.const_null b (B.ptr b ~addr_space:(addr_space_int as_)))))
        | Static_addr sid ->
          let raw = static_raw_const sid in
          let c =
            match (Map.find_exn program.statics sid).kind with
            | C_string _ | Zero_buf _ | Type_desc _ | Array_desc _ -> raw
            | Bytes _ | Scanned _ ->
              B.const_addrspace_cast b raw ~from_ty:ty_raw ~to_ty:ty_gc
          in
          record_dst (Some (B.const_value c))
        | Fn_addr fid ->
          let f = Map.find_exn user_fns fid in
          record_dst (Some (B.fn_value b f))
        | Global_addr gid ->
          let g = Option.value_exn (Map.find_exn global_vars gid) in
          record_dst (Some (B.global_value b g))
        | Frame_addr -> record_dst (Some (frame_base frame))
        | Scalar_slot_addr slot ->
          record_dst (Some scalar_allocas.(Core_ir.Scalar_slot.to_int slot))
        | Exn_slot_addr slot ->
          record_dst (Some exn_allocas.(Core_ir.Exn_slot.to_int slot))
        | Binop { op; lhs; rhs } ->
          let ty = llvm_ty b (get_ty lhs) in
          let r =
            B.build_binop
              b
              (map_binop op)
              ty
              (get_val lhs)
              (get_val rhs)
              ~name:dst_name
          in
          record_dst (Some r)
        | Icmp { pred; lhs; rhs } ->
          let ty = llvm_ty b (get_ty lhs) in
          let cmp =
            B.build_icmp
              b
              (map_icmp pred)
              ty
              (get_val lhs)
              (get_val rhs)
              ~name:"cmp"
          in
          let r =
            B.build_zext b cmp ~from_ty:(B.i1 b) ~to_ty:ty_i8 ~name:dst_name
          in
          record_dst (Some r)
        | Neg v ->
          let ty = llvm_ty b (get_ty v) in
          let zero = B.const_value (B.const_int b ty 0L) in
          let r = B.build_binop b Sub ty zero (get_val v) ~name:dst_name in
          record_dst (Some r)
        | Not v ->
          let ty = llvm_ty b (get_ty v) in
          let all_ones = B.const_value (B.const_int b ty (-1L)) in
          let r = B.build_binop b Xor ty (get_val v) all_ones ~name:dst_name in
          record_dst (Some r)
        | Trunc { value; to_ } ->
          let r =
            B.build_trunc
              b
              (get_val value)
              ~from_ty:(llvm_ty b (get_ty value))
              ~to_ty:(llvm_ty b to_)
              ~name:dst_name
          in
          record_dst (Some r)
        | Zext { value; to_ } ->
          let r =
            B.build_zext
              b
              (get_val value)
              ~from_ty:(llvm_ty b (get_ty value))
              ~to_ty:(llvm_ty b to_)
              ~name:dst_name
          in
          record_dst (Some r)
        | Sext { value; to_ } ->
          let r =
            B.build_sext
              b
              (get_val value)
              ~from_ty:(llvm_ty b (get_ty value))
              ~to_ty:(llvm_ty b to_)
              ~name:dst_name
          in
          record_dst (Some r)
        | Ptr_to_int v ->
          let r =
            B.build_ptr_to_int
              b
              (get_val v)
              ~from_ty:(llvm_ty b (get_ty v))
              ~to_ty:ty_i64
              ~name:dst_name
          in
          record_dst (Some r)
        | Int_to_ptr { value; addr_space } ->
          let r =
            B.build_int_to_ptr
              b
              (get_val value)
              ~from_ty:ty_i64
              ~to_ty:(B.ptr b ~addr_space:(addr_space_int addr_space))
              ~name:dst_name
          in
          record_dst (Some r)
        | Addr_space_cast { value; to_ } ->
          let r =
            B.build_addrspace_cast
              b
              (get_val value)
              ~from_ty:(llvm_ty b (get_ty value))
              ~to_ty:(B.ptr b ~addr_space:(addr_space_int to_))
              ~name:dst_name
          in
          record_dst (Some r)
        | Ptr_add { ptr; offset } ->
          let r =
            B.build_gep_bytes
              b
              ~addr_space:(get_as ptr)
              (get_val ptr)
              (get_val offset)
              ~name:dst_name
          in
          record_dst (Some r)
        | Load { ptr; offset; ty } ->
          let addr_space = get_as ptr in
          let p =
            if offset = 0
            then get_val ptr
            else
              B.build_gep_bytes_const
                b
                ~addr_space
                (get_val ptr)
                offset
                ~name:"lp"
          in
          let r =
            B.build_load b ~volatile ~addr_space (llvm_ty b ty) p ~name:dst_name
          in
          record_dst (Some r)
        | Store { ptr; offset; value; ty } ->
          let addr_space = get_as ptr in
          let p =
            if offset = 0
            then get_val ptr
            else
              B.build_gep_bytes_const
                b
                ~addr_space
                (get_val ptr)
                offset
                ~name:"sp"
          in
          B.build_store
            b
            ~volatile
            ~addr_space
            (llvm_ty b ty)
            ~value:(get_val value)
            ~ptr:p
        | Memcpy { dst; src; bytes } ->
          B.build_memcpy
            b
            ~volatile
            ~dst:(get_val dst)
            ~src:(get_val src)
            ~bytes:(get_val bytes)
        | Memzero { dst; bytes } ->
          B.build_memset_zero
            b
            ~volatile
            ~dst:(get_val dst)
            ~bytes:(get_val bytes)
        | Clear_region_ptrs { first_word; count } ->
          if count > 0
          then (
            let base = frame_base frame in
            let sp =
              if first_word = 0
              then base
              else
                B.build_gep_bytes_const
                  b
                  ~addr_space:0
                  base
                  (first_word * 8)
                  ~name:"clr_p"
            in
            let bytes =
              B.const_value (B.const_int b ty_i64 (Int64.of_int (count * 8)))
            in
            B.build_memset_zero b ~volatile ~dst:sp ~bytes)
        | Clear_all_dead_region_ptrs ->
          (match frame with
           | No_frame -> ()
           | Local_frame { base; desc = desc_v }
           | Shadow_frame { frame = _; base; desc = desc_v } ->
             ignore
               (B.build_call
                  b
                  ~must_tail:false
                  ~callee:(rt_helper Clear_dead_region_ptrs_frame)
                  ~args:[ ty_raw, None, base; ty_i64, None, desc_v ]
                  ~ret:(ty_void, None)
                  ~attrs:[]
                  ~name:""
                : B.value option))
        | Gc_alloc { header } ->
          let raw =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Gc_alloc)
              ~args:[ ty_i64, None, get_val header ]
              ~ret:(ty_raw, None)
              ~attrs:[]
              ~name:"gca"
            |> Option.value_exn
          in
          let gc =
            B.build_addrspace_cast
              b
              raw
              ~from_ty:ty_raw
              ~to_ty:ty_gc
              ~name:dst_name
          in
          record_dst (Some gc)
        | Gc_alloc_array { desc; capacity } ->
          let raw =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Gc_alloc_array)
              ~args:
                [ ty_raw, None, get_val desc; ty_i64, None, get_val capacity ]
              ~ret:(ty_raw, None)
              ~attrs:[]
              ~name:"gca_arr"
            |> Option.value_exn
          in
          let gc =
            B.build_addrspace_cast
              b
              raw
              ~from_ty:ty_raw
              ~to_ty:ty_gc
              ~name:dst_name
          in
          record_dst (Some gc)
        | Region_alloc { header } ->
          let raw =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Region_alloc)
              ~args:[ ty_i64, None, get_val header ]
              ~ret:(ty_raw, None)
              ~attrs:[]
              ~name:"rga"
            |> Option.value_exn
          in
          let gc =
            B.build_addrspace_cast
              b
              raw
              ~from_ty:ty_raw
              ~to_ty:ty_gc
              ~name:dst_name
          in
          record_dst (Some gc)
        | Region_alloc_array { desc; capacity } ->
          let raw =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Region_alloc_array)
              ~args:
                [ ty_raw, None, get_val desc; ty_i64, None, get_val capacity ]
              ~ret:(ty_raw, None)
              ~attrs:[]
              ~name:"rga_arr"
            |> Option.value_exn
          in
          let gc =
            B.build_addrspace_cast
              b
              raw
              ~from_ty:ty_raw
              ~to_ty:ty_gc
              ~name:dst_name
          in
          record_dst (Some gc)
        | Region_enter ->
          let r =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Region_enter)
              ~args:[]
              ~ret:(ty_i64, None)
              ~attrs:[]
              ~name:dst_name
          in
          record_dst r
        | Region_exit mark ->
          ignore
            (B.build_call
               b
               ~must_tail:false
               ~callee:(rt_helper Region_exit)
               ~args:[ ty_i64, None, get_val mark ]
               ~ret:(ty_void, None)
               ~attrs:[]
               ~name:""
             : B.value option)
        | Direct_call { callee; args } ->
          let callee_ir = Map.find_exn program.functions callee in
          let callee_llvm = Map.find_exn user_fns callee in
          let call_args =
            List.map2_exn callee_ir.params args ~f:(fun (_, ty) arg ->
              llvm_ty b ty, None, get_val arg)
          in
          let r =
            B.build_call
              b
              ~must_tail:false
              ~callee:callee_llvm
              ~args:call_args
              ~ret:(llvm_ret_ty b callee_ir.ret, None)
              ~attrs:[]
              ~name:dst_name
          in
          record_dst r
        | Indirect_call { fn_ptr; args; ret_ty } ->
          let call_args =
            List.map args ~f:(fun arg -> llvm_ty b (get_ty arg), get_val arg)
          in
          let r =
            B.build_indirect_call
              b
              ~must_tail:false
              ~call_conv:Tail
              ~fn_ptr:(get_val fn_ptr)
              ~args:call_args
              ~ret:(llvm_ret_ty b ret_ty)
              ~name:dst_name
          in
          record_dst r
        | Runtime_call { fn = rfn; args } ->
          let callee = rt_fn_handle rfn in
          let param_tys = Core_ir.Runtime_fn.param_tys rfn in
          let call_args =
            List.map2_exn param_tys args ~f:(fun ty arg ->
              let v = get_val arg in
              let v =
                match ty with
                | Ptr Gc -> cast_gc_to_raw v
                | _ -> v
              in
              llvm_c_ty b ty, runtime_param_attr ty, v)
          in
          let ir_ret = Core_ir.Runtime_fn.ret_ty rfn in
          let ret =
            match ir_ret with
            | None -> ty_void, None
            | Some ty -> llvm_c_ty b ty, None
          in
          let attrs =
            if Core_ir.Runtime_fn.is_noreturn rfn
            then [ Fn_attr.Noreturn ]
            else []
          in
          let r =
            B.build_call
              b
              ~must_tail:false
              ~callee
              ~args:call_args
              ~ret
              ~attrs
              ~name:dst_name
          in
          let r =
            match ir_ret, r with
            | Some (Ptr Gc), Some raw -> Some (cast_raw_to_gc raw)
            | _ -> r
          in
          record_dst r
        | Extern_c_call { extern; args } ->
          let ext_idx = Core_ir.Extern_id.to_int extern in
          let ext = program.externs.(ext_idx) in
          let callee = extern_fns.(ext_idx) in
          let call_args =
            List.map3_exn
              ext.param_tys
              ext.signature.args
              args
              ~f:(fun ty arg_sig arg ->
                let v = get_val arg in
                let v =
                  match ty with
                  | Ptr Gc -> cast_gc_to_raw v
                  | _ -> v
                in
                llvm_c_ty b ty, extern_arg_attr arg_sig, v)
          in
          let ret = llvm_c_ret_ty b ext.ret_ty, None in
          let r =
            B.build_call
              b
              ~must_tail:false
              ~callee
              ~args:call_args
              ~ret
              ~attrs:[]
              ~name:dst_name
          in
          record_dst r
        | Exn_push slot ->
          ignore
            (B.build_call
               b
               ~must_tail:false
               ~callee:(rt_helper Exn_push)
               ~args:
                 [ ty_raw, None, exn_allocas.(Core_ir.Exn_slot.to_int slot) ]
               ~ret:(ty_void, None)
               ~attrs:[]
               ~name:""
             : B.value option)
        | Exn_pop slot ->
          ignore
            (B.build_call
               b
               ~must_tail:false
               ~callee:(rt_helper Exn_pop)
               ~args:
                 [ ty_raw, None, exn_allocas.(Core_ir.Exn_slot.to_int slot) ]
               ~ret:(ty_void, None)
               ~attrs:[]
               ~name:""
             : B.value option)
        | Opaque v -> B.build_opaque b (llvm_ty b (get_ty v)) (get_val v)
        | Exn_setjmp slot ->
          let r =
            B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Setjmp)
              ~args:[ ty_raw, None, exn_allocas.(Core_ir.Exn_slot.to_int slot) ]
              ~ret:(ty_i32, None)
              ~attrs:[ Returns_twice ]
              ~name:dst_name
          in
          record_dst r
      in
      (* Emit instructions and terminators for all reachable blocks in RPO *)
      let edge_counter = ref 0 in
      let make_trampoline target_idx args =
        let id = !edge_counter in
        incr edge_counter;
        let tramp = B.append_block b llvm_fn ~name:(sprintf "edge_%d" id) in
        B.position_at_end b tramp;
        B.build_br b (Option.value_exn llvm_blocks.(target_idx));
        Queue.enqueue phi_edges.(target_idx) (tramp, args);
        tramp
      in
      List.iter rpo ~f:(fun bb_idx ->
        let bb = fn.blocks.(bb_idx) in
        let lbb = Option.value_exn llvm_blocks.(bb_idx) in
        B.position_at_end b lbb;
        Array.iter bb.instrs ~f:emit_instr;
        match bb.term with
        | Jump { target; args } ->
          let t_idx = Core_ir.Block_id.to_int target in
          Queue.enqueue phi_edges.(t_idx) (lbb, args);
          B.build_br b (Option.value_exn llvm_blocks.(t_idx))
        | Branch { cond; then_; then_args; else_; else_args } ->
          let cond_i1 =
            B.build_icmp
              b
              Ne
              ty_i8
              (get_val cond)
              (B.const_value (B.const_int b ty_i8 0L))
              ~name:"br_c"
          in
          let then_idx = Core_ir.Block_id.to_int then_ in
          let else_idx = Core_ir.Block_id.to_int else_ in
          let needs_split =
            then_idx = else_idx
            && not (List.is_empty fn.blocks.(then_idx).params)
          in
          let then_lbb, else_lbb =
            if needs_split
            then (
              let t1 = make_trampoline then_idx then_args in
              let t2 = make_trampoline else_idx else_args in
              B.position_at_end b lbb;
              t1, t2)
            else (
              Queue.enqueue phi_edges.(then_idx) (lbb, then_args);
              Queue.enqueue phi_edges.(else_idx) (lbb, else_args);
              ( Option.value_exn llvm_blocks.(then_idx)
              , Option.value_exn llvm_blocks.(else_idx) ))
          in
          B.build_cond_br b ~cond:cond_i1 ~then_:then_lbb ~else_:else_lbb
        | Switch { scrutinee; cases; default; default_args } ->
          let target_counts = Int.Table.create () in
          let bump tid =
            let idx = Core_ir.Block_id.to_int tid in
            Hashtbl.incr target_counts idx
          in
          bump default;
          List.iter cases ~f:(fun (_, tid, _) -> bump tid);
          let resolve_edge tid args =
            let idx = Core_ir.Block_id.to_int tid in
            let dup = Hashtbl.find_exn target_counts idx > 1 in
            if dup && not (List.is_empty fn.blocks.(idx).params)
            then make_trampoline idx args
            else (
              Queue.enqueue phi_edges.(idx) (lbb, args);
              Option.value_exn llvm_blocks.(idx))
          in
          let default_lbb = resolve_edge default default_args in
          let llvm_cases =
            List.map cases ~f:(fun (k, tid, args) -> k, resolve_edge tid args)
          in
          B.position_at_end b lbb;
          B.build_switch
            b
            ~ty:(llvm_ty b (get_ty scrutinee))
            (get_val scrutinee)
            ~default:default_lbb
            ~cases:llvm_cases
        | Return v_opt ->
          emit_shadow_pop ();
          (match v_opt, fn.ret with
           | None, None -> B.build_ret b None
           | Some v, Some ty -> B.build_ret b (Some (llvm_ty b ty, get_val v))
           | _ ->
             raise_s
               [%message
                 "Stag_llvm.Emit: Return/fn.ret mismatch" (fn.name : string)])
        | Tail_call { callee; args } ->
          emit_shadow_pop ();
          let ret_v =
            match callee with
            | Direct fid ->
              let callee_ir = Map.find_exn program.functions fid in
              let callee_llvm = Map.find_exn user_fns fid in
              let call_args =
                List.map2_exn callee_ir.params args ~f:(fun (_, ty) arg ->
                  llvm_ty b ty, None, get_val arg)
              in
              B.build_call
                b
                ~must_tail:true
                ~callee:callee_llvm
                ~args:call_args
                ~ret:(llvm_ret_ty b callee_ir.ret, None)
                ~attrs:[]
                ~name:"tc"
            | Indirect { fn_ptr; ret_ty } ->
              let call_args =
                List.map args ~f:(fun arg ->
                  llvm_ty b (get_ty arg), get_val arg)
              in
              B.build_indirect_call
                b
                ~must_tail:true
                ~call_conv:Tail
                ~fn_ptr:(get_val fn_ptr)
                ~args:call_args
                ~ret:(llvm_ret_ty b ret_ty)
                ~name:"tc"
          in
          (match ret_v, fn.ret with
           | None, None -> B.build_ret b None
           | Some v, Some ty -> B.build_ret b (Some (llvm_ty b ty, v))
           | _ ->
             raise_s
               [%message
                 "Stag_llvm.Emit: Tail_call/fn.ret mismatch" (fn.name : string)])
        | Raise v ->
          let raw = cast_gc_to_raw (get_val v) in
          ignore
            (B.build_call
               b
               ~must_tail:false
               ~callee:(rt_helper Raise)
               ~args:[ ty_raw, None, raw ]
               ~ret:(ty_void, None)
               ~attrs:[ Noreturn ]
               ~name:""
             : B.value option);
          B.build_unreachable b
        | Unreachable -> B.build_unreachable b);
      (* Populate phi incoming edges for all reachable blocks *)
      for bb_idx = 0 to n_blocks - 1 do
        if reachable.(bb_idx) && not (List.is_empty block_phis.(bb_idx))
        then (
          let phis = block_phis.(bb_idx) in
          let edges = Queue.to_list phi_edges.(bb_idx) in
          List.iteri phis ~f:(fun param_idx phi ->
            let incoming =
              List.map edges ~f:(fun (pred_lbb, args) ->
                let arg_vreg = List.nth_exn args param_idx in
                get_val arg_vreg, pred_lbb)
            in
            B.add_incoming b phi incoming))
      done
    in
    Map.iter program.functions ~f:(fun fn ->
      if not (fn_is_extern fn.id) then emit_fn fn);
    (* Pass 6b: emit C-ABI export wrappers *)
    Map.iter program.functions ~f:(fun (fn : Core_ir.Fn.t) ->
      match fn.export with
      | None -> ()
      | Some _ when fn_is_extern fn.id -> ()
      | Some (sym, sig_) ->
        (* Leave narrow parameter attributes as None on exported definitions:
           SysV x86_64 and AAPCS64 (aarch64-linux) C callers do not guarantee
           extended upper bits in incoming argument registers, so the wrapper
           body explicitly extends from i8/i16/i32. Keep export_result_attr on
           the return type so the callee extends narrow return values (required
           by aarch64-apple-darwin C callers and sound everywhere). *)
        let c_params =
          List.map sig_.args ~f:(fun arg ->
            llvm_c_ty b (Core_ir.Extern_decl.ty_of_arg arg), None)
        in
        let c_ret_ty =
          llvm_c_ret_ty b (Core_ir.Extern_decl.ty_of_result sig_.result)
        in
        let export_fn =
          B.declare_fn
            b
            ~call_conv:C
            ~name:sym
            ~linkage:External
            ~params:c_params
            ~ret:(c_ret_ty, export_result_attr sig_.result)
            ~attrs:[]
        in
        let param_names = List.mapi sig_.args ~f:(fun i _ -> sprintf "a%d" i) in
        let c_param_vals = B.define_fn b export_fn ~param_names in
        let entry_bb = B.append_block b export_fn ~name:"entry" in
        B.position_at_end b entry_bb;
        let call_args =
          List.map2_exn sig_.args c_param_vals ~f:(fun arg_kind c_val ->
            match arg_kind with
            | C_signature.Arg.Int -> ty_i64, None, c_val
            | Bool ->
              let nz =
                B.build_icmp
                  b
                  Ne
                  ty_i8
                  c_val
                  (B.const_value (B.const_int b ty_i8 0L))
                  ~name:"b_nz"
              in
              let b8 =
                B.build_zext b nz ~from_ty:(B.i1 b) ~to_ty:ty_i8 ~name:"b_i8"
              in
              ty_i8, None, b8
            | Char -> ty_i8, None, c_val
            | Raw_ptr ->
              let i =
                B.build_ptr_to_int
                  b
                  c_val
                  ~from_ty:ty_raw
                  ~to_ty:ty_i64
                  ~name:"p2i"
              in
              ty_i64, None, i
            | C_int kind ->
              let v64 =
                match kind with
                | Int8 ->
                  B.build_sext b c_val ~from_ty:ty_i8 ~to_ty:ty_i64 ~name:"sext"
                | Int16 ->
                  B.build_sext
                    b
                    c_val
                    ~from_ty:ty_i16
                    ~to_ty:ty_i64
                    ~name:"sext"
                | Int32 | Int ->
                  B.build_sext
                    b
                    c_val
                    ~from_ty:ty_i32
                    ~to_ty:ty_i64
                    ~name:"sext"
                | Uint8 ->
                  B.build_zext b c_val ~from_ty:ty_i8 ~to_ty:ty_i64 ~name:"zext"
                | Uint16 ->
                  B.build_zext
                    b
                    c_val
                    ~from_ty:ty_i16
                    ~to_ty:ty_i64
                    ~name:"zext"
                | Uint32 | Uint ->
                  B.build_zext
                    b
                    c_val
                    ~from_ty:ty_i32
                    ~to_ty:ty_i64
                    ~name:"zext"
                | Int64 | Long | Uint64 | Ulong | Size_t -> c_val
              in
              ty_i64, None, v64
            | String ->
              raise_s
                [%message
                  "Stag_llvm.Emit: exported function cannot take Stag string"
                    (sym : string)])
        in
        let internal_callee = Map.find_exn user_fns fn.id in
        let ret_v =
          B.build_call
            b
            ~must_tail:false
            ~callee:internal_callee
            ~args:call_args
            ~ret:(llvm_ret_ty b fn.ret, None)
            ~attrs:[]
            ~name:"res"
        in
        (match sig_.result, ret_v with
         | Unit, None -> B.build_ret b None
         | Int, Some v -> B.build_ret b (Some (ty_i64, v))
         | Bool, Some v -> B.build_ret b (Some (ty_i8, v))
         | Char, Some v -> B.build_ret b (Some (ty_i8, v))
         | Raw_ptr, Some v ->
           let p =
             B.build_int_to_ptr b v ~from_ty:ty_i64 ~to_ty:ty_raw ~name:"i2p"
           in
           B.build_ret b (Some (ty_raw, p))
         | C_int kind, Some v ->
           let ty, out =
             match kind with
             | Int8 | Uint8 ->
               ( ty_i8
               , B.build_trunc b v ~from_ty:ty_i64 ~to_ty:ty_i8 ~name:"trunc" )
             | Int16 | Uint16 ->
               ( ty_i16
               , B.build_trunc b v ~from_ty:ty_i64 ~to_ty:ty_i16 ~name:"trunc" )
             | Int32 | Int | Uint32 | Uint ->
               ( ty_i32
               , B.build_trunc b v ~from_ty:ty_i64 ~to_ty:ty_i32 ~name:"trunc" )
             | Int64 | Long | Uint64 | Ulong | Size_t -> ty_i64, v
           in
           B.build_ret b (Some (ty, out))
         | _ ->
           raise_s
             [%message
               "Stag_llvm.Emit: export return type mismatch" (sym : string)]));
    (* Pass 7: emit C main(int argc, char **argv) when not freestanding *)
    (match entry_fn_opt with
     | None -> ()
     | Some entry_fn ->
       let main_fn =
         B.declare_fn
           b
           ~call_conv:C
           ~name:"main"
           ~linkage:External
           ~params:[ ty_i32, None; ty_raw, None ]
           ~ret:(ty_i32, None)
           ~attrs:[]
       in
       let main_params =
         B.define_fn b main_fn ~param_names:[ "argc"; "argv" ]
       in
       let argc, argv =
         match main_params with
         | [ a; b_ ] -> a, b_
         | _ -> assert false
       in
       let main_bb = B.append_block b main_fn ~name:"entry" in
       B.position_at_end b main_bb;
       ignore
         (B.build_call
            b
            ~must_tail:false
            ~callee:(rt_helper Rt_init)
            ~args:[ ty_i32, None, argc; ty_raw, None, argv ]
            ~ret:(ty_void, None)
            ~attrs:[]
            ~name:""
          : B.value option);
       Option.iter exn_names_table ~f:(fun (first_exn, table, count) ->
         ignore
           (B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Register_exn_names)
              ~args:
                [ ( ty_i64
                  , None
                  , B.const_value
                      (B.const_int b ty_i64 (Int64.of_int first_exn)) )
                ; ty_raw, None, B.global_value b table
                ; ( ty_i64
                  , None
                  , B.const_value (B.const_int b ty_i64 (Int64.of_int count)) )
                ]
              ~ret:(ty_void, None)
              ~attrs:[]
              ~name:""
            : B.value option));
       patch_desc_fixed_statics ();
       Option.iter static_blocks_table ~f:(fun (table, count) ->
         ignore
           (B.build_call
              b
              ~must_tail:false
              ~callee:(rt_helper Register_static_blocks)
              ~args:
                [ ty_raw, None, B.global_value b table
                ; ( ty_i64
                  , None
                  , B.const_value (B.const_int b ty_i64 (Int64.of_int count)) )
                ]
              ~ret:(ty_void, None)
              ~attrs:[]
              ~name:""
            : B.value option));
       Map.iter program.globals ~f:(fun (g : Core_ir.Global.t) ->
         if not (Bitmap.is_empty g.ptr_bitmap)
         then (
           let gv = Option.value_exn (Map.find_exn global_vars g.id) in
           let size_words = (g.bytes + 7) / 8 in
           let desc_v =
             emit_local_fixed_desc_i64
               ~size_words
               ~ptr_bitmap:g.ptr_bitmap
               ~color:Unmarked
           in
           ignore
             (B.build_call
                b
                ~must_tail:false
                ~callee:(rt_helper Register_global_roots_desc)
                ~args:
                  [ ty_raw, None, B.global_value b gv; ty_i64, None, desc_v ]
                ~ret:(ty_void, None)
                ~attrs:[]
                ~name:""
              : B.value option)));
       let entry_llvm = Map.find_exn user_fns entry_fn in
       ignore
         (B.build_call
            b
            ~must_tail:false
            ~callee:entry_llvm
            ~args:[]
            ~ret:(ty_void, None)
            ~attrs:[]
            ~name:""
          : B.value option);
       ignore
         (B.build_call
            b
            ~must_tail:false
            ~callee:(rt_fn_handle Flush_stdout)
            ~args:[]
            ~ret:(ty_void, None)
            ~attrs:[]
            ~name:""
          : B.value option);
       ignore
         (B.build_call
            b
            ~must_tail:false
            ~callee:(rt_helper Rt_shutdown)
            ~args:[]
            ~ret:(ty_void, None)
            ~attrs:[]
            ~name:""
          : B.value option);
       B.build_ret b (Some (ty_i32, B.const_value (B.const_int b ty_i32 0L))));
    Option.iter jit ~f:(fun (m, _, object_kind) ->
      let call callee args =
        ignore
          (B.build_call
             b
             ~must_tail:false
             ~callee
             ~args
             ~ret:(ty_void, None)
             ~attrs:[]
             ~name:""
           : B.value option)
      in
      let i64 n =
        ty_i64, None, B.const_value (B.const_int b ty_i64 (Int64.of_int n))
      in
      let defined_ptr_globals =
        Map.data program.globals
        |> List.filter_map ~f:(fun (g : Core_ir.Global.t) ->
          if (not (Bitmap.is_empty g.ptr_bitmap)) && not (global_is_extern g.id)
          then Some (Option.value_exn (Map.find_exn global_vars g.id), g)
          else None)
      in
      let define_void_fn ~name ~params =
        let fn =
          B.declare_fn
            b
            ~call_conv:C
            ~name
            ~linkage:External
            ~params:(List.map params ~f:(fun _ -> ty_raw, None))
            ~ret:(ty_void, None)
            ~attrs:[]
        in
        fn, B.define_fn b fn ~param_names:params
      in
      (* Registers on the first call only: [after_register] then runs on every
         call. *)
      let with_registration fn ~name ~register ~after_register =
        let registered =
          B.declare_global
            b
            ~name:(name ^ "_registered")
            ~linkage:Internal
            ~constant:false
            ~ty:ty_i64
            ~align:8
        in
        B.set_initializer b registered (B.const_int b ty_i64 0L);
        let entry_block = B.append_block b fn ~name:"entry" in
        let register_block = B.append_block b fn ~name:"register" in
        let run_block = B.append_block b fn ~name:"run" in
        B.position_at_end b entry_block;
        let flag = B.global_value b registered in
        let first_run =
          B.build_icmp
            b
            Eq
            ty_i64
            (B.build_load
               b
               ~volatile:false
               ~addr_space:0
               ty_i64
               flag
               ~name:"reg")
            (B.const_value (B.const_int b ty_i64 0L))
            ~name:"first"
        in
        B.build_cond_br b ~cond:first_run ~then_:register_block ~else_:run_block;
        B.position_at_end b register_block;
        B.build_store
          b
          ~volatile:false
          ~addr_space:0
          ty_i64
          ~value:(B.const_value (B.const_int b ty_i64 1L))
          ~ptr:flag;
        register ();
        B.build_br b run_block;
        B.position_at_end b run_block;
        after_register ();
        B.build_ret b None
      in
      let register_global_roots () =
        List.iter defined_ptr_globals ~f:(fun (gv, g) ->
          let size_words = (g.bytes + 7) / 8 in
          let desc_v =
            emit_local_fixed_desc_i64
              ~size_words
              ~ptr_bitmap:g.ptr_bitmap
              ~color:Unmarked
          in
          call
            (rt_helper Register_global_roots_desc)
            [ ty_raw, None, B.global_value b gv; ty_i64, None, desc_v ])
      in
      match object_kind with
      | `Program ->
        let name = Linking.program_init_symbol m in
        let fn, (_ : B.value list) = define_void_fn ~name ~params:[] in
        with_registration
          fn
          ~name
          ~register:(fun () ->
            Option.iter exn_names_table ~f:(fun (first_exn, table, count) ->
              call
                (rt_helper Register_exn_names)
                [ i64 first_exn
                ; ty_raw, None, B.global_value b table
                ; i64 count
                ]);
            patch_desc_fixed_statics ();
            Option.iter static_blocks_table ~f:(fun (table, count) ->
              call
                (rt_helper Register_static_blocks)
                [ ty_raw, None, B.global_value b table; i64 count ]);
            register_global_roots ())
          ~after_register:(fun () -> ())
      | `Run ->
        let name = Linking.entry_symbol m in
        let entry_fn, dst =
          define_void_fn ~name ~params:[ "dst"; "captures" ]
        in
        with_registration
          entry_fn
          ~name
          ~register:register_global_roots
          ~after_register:(fun () ->
            call
              (Map.find_exn user_fns m.entry)
              (List.map dst ~f:(fun v -> ty_raw, None, v)));
        let fini_fn, (_ : B.value list) =
          define_void_fn ~name:(Linking.run_fini_symbol m) ~params:[]
        in
        B.position_at_end b (B.append_block b fini_fn ~name:"entry");
        List.iter defined_ptr_globals ~f:(fun (gv, _) ->
          call
            (rt_helper Unregister_global_roots_desc)
            [ ty_raw, None, B.global_value b gv ]);
        B.build_ret b None);
    Ok (B.finish b)
  ;;
end

module Text_emitter = Make (Text_builder)

let emit_text ?freestanding ?linking ?gc_debug program =
  Timings.record Llvm (fun () ->
    Text_emitter.emit ?freestanding ?linking ?gc_debug program)
;;
