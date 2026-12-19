open! Import
open Or_error.Let_syntax
module Addr = Memory.Addr

module Arg = struct
  type t =
    { layout : Layout.t
    ; addr : Memory.Addr.t
    }
end

let runtime_error ~loc message =
  Error (Runtime_error.to_error (Runtime_error.create ~loc message))
;;

let reached_error ~loc =
  Error (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error })
;;

let expect_decl_ref ~state ~intrinsic arg_addr =
  let addr = Memory.load_addr arg_addr in
  match
    Runtime_state.get_handle state Runtime_objects.Decl_ref_val.handle_kind addr
  with
  | Some ref_ -> ref_
  | None ->
    raise_s
      [%message
        "Intrinsic_eval: expected decl ref handle" (intrinsic : Intrinsic.t)]
;;

let alloc_box_or_ptr
  ~state
  ~resolve_box_placement
  ~intrinsic_info
  ~arg_layout
  ~arg_addr
  ~dst
  =
  let rt = Runtime_state.rt state in
  let has_ds_ptr =
    Layout_mem.layout_has_data_stack rt arg_layout ~addr:arg_addr
  in
  let placement = resolve_box_placement ~has_ds_ptr in
  let blk = Runtime_state.alloc_block state ~placement arg_layout in
  (match intrinsic_info with
   | Some (Compiled.Intrinsic_info.Cell ty) ->
     Runtime_state.register_cell state blk ty
   | Some (Array _ | Run _ | Erase _ | Static_buf _ | Size_of _) | None -> ());
  Memory.store_addr dst blk;
  Layout_mem.copy arg_layout ~src:arg_addr ~dst:blk
;;

let require_array_info ~intrinsic
  : Compiled.Intrinsic_info.t option -> Compiled.Array_info.t
  = function
  | Some (Array info) -> info
  | Some (Run _ | Erase _ | Static_buf _ | Cell _ | Size_of _) | None ->
    raise_s
      [%message "Intrinsic_eval: missing array info" (intrinsic : Intrinsic.t)]
;;

let eval
  ~state
  ~runtime_types
  ~is_compile_time
  ~reflect
  ~viewpoint_seal
  ~run_code
  ~raise_stag_exn
  ~raise_prim_exn
  ~resolve_box_placement
  ~array_placement
  ~intrinsic_info
  ~loc
  (intrinsic : Intrinsic.t)
  ~args
  ~dst
  : unit Or_error.t
  =
  match intrinsic with
  | Type_expr ->
    let addr = Memory.load_addr args.(0).Arg.addr in
    (match
       Runtime_state.get_handle state Runtime_objects.Type_val.handle_kind addr
     with
     | Some ty_expr ->
       Syntax_lift.write_type_expr ~state ~runtime_types ~dst ty_expr;
       Ok ()
     | None ->
       raise_s
         [%message
           "Intrinsic_eval: expected type handle" (intrinsic : Intrinsic.t)])
  | Layout_size_of ->
    (match intrinsic_info with
     | Some (Compiled.Intrinsic_info.Size_of bytes) ->
       Memory.store_64 dst (Int64_u.of_int bytes);
       Ok ()
     | Some (Array _ | Run _ | Erase _ | Static_buf _ | Cell _) | None ->
       raise_s
         [%message
           "Intrinsic_eval: missing Size_of info" (intrinsic : Intrinsic.t)])
  | Type_ref_name | Constructor_ref_name | Field_ref_name | Value_ref_name ->
    let ref_ = expect_decl_ref ~state ~intrinsic args.(0).Arg.addr in
    let str_addr =
      Runtime_state.alloc_string state (Decl_ref.short_name ref_)
    in
    Memory.store_addr dst str_addr;
    Ok ()
  | Type_ref_path ->
    let ref_ = expect_decl_ref ~state ~intrinsic args.(0).Arg.addr in
    (match
       match reflect with
       | Some (reflect : Reflector.t) -> reflect.type_path ref_
       | None -> Decl_ref.root_path_opt ref_
     with
     | Some path ->
       Syntax_lift.write_type_ref_path ~state ~runtime_types ~dst path;
       Ok ()
     | None ->
       runtime_error
         ~loc
         "Stag.Type_ref.path: local or package type has no global path")
  | Raise ->
    let exn_addr = Memory.load_addr args.(0).Arg.addr in
    raise_stag_exn ~loc exn_addr;
    Ok ()
  | Exit ->
    let code = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    if is_compile_time
    then runtime_error ~loc "exit can't be called at compile time"
    else if Int64.(code < 0L || code > 255L)
    then
      runtime_error
        ~loc
        (sprintf "exit %Ld: the exit code must be in 0..255" code)
    else
      Error
        (Runtime_error.to_error
           { Runtime_error.loc; kind = Exited (Int64.to_int_trunc code) })
  | Ptr_make | Box_make ->
    let { Arg.layout = arg_layout; addr = arg_addr } = args.(0) in
    alloc_box_or_ptr
      ~state
      ~resolve_box_placement
      ~intrinsic_info
      ~arg_layout
      ~arg_addr
      ~dst;
    Ok ()
  | Assume_global | Transmute | Opaque_identity ->
    let { Arg.layout = arg_layout; addr = arg_addr } = args.(0) in
    Layout_mem.copy arg_layout ~src:arg_addr ~dst;
    Ok ()
  | Array_length ->
    let hdr = Memory.load_addr args.(0).Arg.addr in
    Memory.store_64 dst (Int64_u.of_int (Array_mem.length hdr));
    Ok ()
  | Array_capacity ->
    let hdr = Memory.load_addr args.(0).Arg.addr in
    Memory.store_64 dst (Int64_u.of_int (Array_mem.capacity hdr));
    Ok ()
  | Array_get ->
    let arr = args.(0).Arg.addr in
    let idx = Memory.load_64 args.(1).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    if Array_mem.get ~elem_layout:info.elem_layout ~arr ~idx ~dst
    then Ok ()
    else (
      raise_prim_exn (Prim.Exception.Invalid_argument "index out of bounds");
      Ok ())
  | Array_set ->
    let arr = args.(0).Arg.addr in
    let idx = Memory.load_64 args.(1).Arg.addr in
    let value = args.(2).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    if Array_mem.set ~elem_layout:info.elem_layout ~arr ~idx ~value
    then Ok ()
    else (
      raise_prim_exn (Prim.Exception.Invalid_argument "index out of bounds");
      Ok ())
  | Array_make ->
    let len = Memory.load_64 args.(0).Arg.addr in
    let value = args.(1).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    (match
       Array_mem.make
         state
         ~placement:array_placement
         ~elem_layout:info.elem_layout
         ~len
         ~value
         ~dst
     with
     | Ok () -> Ok ()
     | Error `Invalid_length ->
       raise_prim_exn (Prim.Exception.Invalid_argument "Array.make");
       Ok ())
  | Array_push ->
    let arr = args.(0).Arg.addr in
    let value = args.(1).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    (match Array_mem.push state ~elem_layout:info.elem_layout ~arr ~value with
     | Ok () -> Ok ()
     | Error `Overflow ->
       raise_prim_exn
         (Prim.Exception.Invalid_argument "Array.push: capacity overflow");
       Ok ())
  | Array_pop ->
    let arr = args.(0).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    let pop_plan =
      match info.pop_plan with
      | Some plan -> plan
      | None -> raise_s [%message "Intrinsic_eval: Array_pop missing pop_plan"]
    in
    Array_mem.pop ~elem_layout:info.elem_layout ~pop_plan ~arr ~dst;
    Ok ()
  | Array_clear ->
    let arr = args.(0).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    Array_mem.clear ~elem_layout:info.elem_layout ~arr;
    Ok ()
  | Array_copy ->
    let arr = args.(0).Arg.addr in
    let info = require_array_info ~intrinsic intrinsic_info in
    Array_mem.copy
      state
      ~placement:array_placement
      ~elem_layout:info.elem_layout
      ~arr
      ~dst;
    Ok ()
  | Int_lsl ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.(b < 0L || b >= 64L)
    then runtime_error ~loc "Unsafe.Int.lsl: shift amount out of range 0..63"
    else (
      Memory.store_64
        dst
        (Int64_u.of_int64 (Int64.shift_left a (Int64.to_int_trunc b)));
      Ok ())
  | Int_lsr ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.(b < 0L || b >= 64L)
    then runtime_error ~loc "Unsafe.Int.lsr: shift amount out of range 0..63"
    else (
      Memory.store_64
        dst
        (Int64_u.of_int64 (Int64.shift_right_logical a (Int64.to_int_trunc b)));
      Ok ())
  | Int_asr ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.(b < 0L || b >= 64L)
    then runtime_error ~loc "Unsafe.Int.asr: shift amount out of range 0..63"
    else (
      Memory.store_64
        dst
        (Int64_u.of_int64 (Int64.shift_right a (Int64.to_int_trunc b)));
      Ok ())
  | Int_udiv ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.equal b 0L
    then runtime_error ~loc "Unsafe.Int.udiv: division by zero"
    else (
      Memory.store_64 dst (Int64_u.of_int64 (Stdlib.Int64.unsigned_div a b));
      Ok ())
  | Int_urem ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.equal b 0L
    then runtime_error ~loc "Unsafe.Int.urem: division by zero"
    else (
      Memory.store_64 dst (Int64_u.of_int64 (Stdlib.Int64.unsigned_rem a b));
      Ok ())
  | Int_sdiv ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.equal b 0L
    then runtime_error ~loc "Unsafe.Int.sdiv: division by zero"
    else if Int64.(a = min_value && b = -1L)
    then runtime_error ~loc "Unsafe.Int.sdiv: signed division overflow"
    else (
      Memory.store_64 dst (Int64_u.of_int64 (Int64.( / ) a b));
      Ok ())
  | Int_srem ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    if Int64.equal b 0L
    then runtime_error ~loc "Unsafe.Int.srem: division by zero"
    else if Int64.(a = min_value && b = -1L)
    then runtime_error ~loc "Unsafe.Int.srem: signed remainder overflow"
    else (
      Memory.store_64 dst (Int64_u.of_int64 (Int64.rem a b));
      Ok ())
  | Raw_ptr_of_int | Raw_ptr_to_int ->
    Memory.store_64 dst (Memory.load_64 args.(0).Arg.addr);
    Ok ()
  | Raw_ptr_is_null ->
    let p = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    Memory.store_8 dst (Int8_u.of_int (if Int64.equal p 0L then 1 else 0));
    Ok ()
  | Raw_ptr_equal ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    Memory.store_8 dst (Int8_u.of_int (if Int64.equal a b then 1 else 0));
    Ok ()
  | Raw_ptr_lt ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    let r =
      Int64.compare
        (Int64.bit_xor a Int64.min_value)
        (Int64.bit_xor b Int64.min_value)
      < 0
    in
    Memory.store_8 dst (Int8_u.of_int (if r then 1 else 0));
    Ok ()
  | Raw_ptr_le ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    let r =
      Int64.compare
        (Int64.bit_xor a Int64.min_value)
        (Int64.bit_xor b Int64.min_value)
      <= 0
    in
    Memory.store_8 dst (Int8_u.of_int (if r then 1 else 0));
    Ok ()
  | Raw_ptr_add | Offset_compose ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let off = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    Memory.store_64 dst (Int64_u.of_int64 (Int64.( + ) a off));
    Ok ()
  | Raw_ptr_sub ->
    let a = Int64_u.to_int64 (Memory.load_64 args.(0).Arg.addr) in
    let b = Int64_u.to_int64 (Memory.load_64 args.(1).Arg.addr) in
    Memory.store_64 dst (Int64_u.of_int64 (Int64.( - ) a b));
    Ok ()
  | Raw_ptr_load_u8
  | Raw_ptr_store_u8
  | Raw_ptr_load_u16
  | Raw_ptr_store_u16
  | Raw_ptr_load_u32
  | Raw_ptr_store_u32
  | Raw_ptr_load_i64
  | Raw_ptr_store_i64
  | Raw_ptr_load_ptr
  | Raw_ptr_store_ptr
  | Raw_ptr_memcpy
  | Raw_ptr_memzero
  | Raw_ptr_static_buf ->
    runtime_error
      ~loc
      (sprintf
         "%s is only supported in native compilation"
         (Intrinsic.public_name intrinsic))
  | Erase ->
    let addr = Memory.load_addr args.(0).Arg.addr in
    (match
       Runtime_state.get_handle state Runtime_objects.Code.handle_kind addr
     with
     | None ->
       raise_s
         [%message
           "Intrinsic_eval: expected code handle" (intrinsic : Intrinsic.t)]
     | Some { expr; persistent = _; level = _; viewpoint } ->
       let sealed_ty, caller_vp =
         match intrinsic_info with
         | Some (Erase { inner_ty; caller_viewpoint }) ->
           inner_ty, caller_viewpoint
         | Some (Array _ | Run _ | Static_buf _ | Cell _ | Size_of _) | None ->
           None, None
       in
       (match
          Erase.code
            ?seal:viewpoint_seal
            ~code_vp:viewpoint
            ~caller_vp
            ~sealed_ty
            expr
        with
        | Ok syntax_expr ->
          Syntax_lift.write_expr ~state ~runtime_types ~dst syntax_expr;
          Ok ()
        | Error Reached_error -> reached_error ~loc
        | Error (Inexpressible error) ->
          runtime_error
            ~loc
            (sprintf
               "%s: %s"
               (Intrinsic.public_name intrinsic)
               (Error.to_string_hum error))))
  | Run ->
    let addr = Memory.load_addr args.(0).Arg.addr in
    (match
       ( Runtime_state.get_handle state Runtime_objects.Code.handle_kind addr
       , intrinsic_info )
     with
     | Some code, Some (Run { result_ty }) -> run_code code ~result_ty ~dst
     | _ ->
       raise_s
         [%message
           "Intrinsic_eval: expected code handle and run info"
             (intrinsic : Intrinsic.t)])
  | Type_decl ->
    let ref_ = expect_decl_ref ~state ~intrinsic args.(0).Arg.addr in
    (match ref_ with
     | Decl { kind = Type; name } ->
       (match reflect with
        | Some (reflect : Reflector.t) ->
          let%map { Reflected_decl.Reflection.decl; decl_type } =
            reflect.decl name
          in
          Syntax_lift.write_reflected_decl
            ~state
            ~runtime_types
            ~decl_type
            ~dst
            decl
        | None ->
          runtime_error
            ~loc
            (sprintf
               "%s is only available at compile time"
               (Intrinsic.public_name intrinsic)))
     | Decl { kind = Constructor | Field | Value; _ } | Module _ ->
       raise_s
         [%message
           "Intrinsic_eval: Type_decl applied to non-type ref"
             (ref_ : Decl_ref.t)])
  | Coroutine_resume ->
    Or_error.error_string
      "Intrinsic.coroutine_resume must be applied to a frame and its argument"
;;
