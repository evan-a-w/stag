open! Import
open Or_error.Let_syntax
module Addr = Memory.Addr

let runtime_error ~loc message =
  Error (Runtime_error.to_error (Runtime_error.create ~loc message))
;;

let reached_error ~loc =
  Error (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error })
;;

let expect_decl_ref ~state ~intrinsic arg_p =
  let addr = Memory.load_addr arg_p in
  match
    Runtime_state.get_handle state Runtime_objects.Decl_ref_val.handle_kind addr
  with
  | Some ref_ -> ref_
  | None ->
    raise_s
      [%message
        "Intrinsic_eval: expected decl ref handle" (intrinsic : Intrinsic.t)]
;;

let ptrs_have_data_stack data_stack ptr_base ~count =
  let mutable found = false in
  let mutable i = 0 in
  while i < count && not found do
    let w = Memory.load_addr (Addr.add ptr_base (i * 8)) in
    if (not (Addr.is_non_pointer w)) && Data_stack.contains data_stack w
    then found <- true;
    i <- i + 1
  done;
  found
;;

let alloc_box_or_ptr
  ~state
  ~resolve_box_placement
  ~arg_layout
  ~arg_s
  ~arg_p
  ~dst_p
  =
  let data_stack = Runtime_state.data_stack state in
  let has_ds_ptr =
    ptrs_have_data_stack data_stack arg_p ~count:(Layout.ptr_words arg_layout)
  in
  let placement = resolve_box_placement ~has_ds_ptr in
  let blk = Runtime_state.alloc_block state ~placement arg_layout in
  Memory.store_addr dst_p blk;
  Layout_mem.copy_to_block arg_layout ~src_s:arg_s ~src_p:arg_p ~dst:blk
;;

let eval
  ~state
  ~runtime_types
  ~is_compile_time
  ~reflect
  ~raise_stag_exn
  ~resolve_box_placement
  ~loc
  (intrinsic : Intrinsic.t)
  ~arg_layout
  ~arg_s
  ~arg_p
  ~dst_s
  ~dst_p
  : unit Or_error.t
  =
  match intrinsic with
  | Type_expr ->
    let addr = Memory.load_addr arg_p in
    (match
       Runtime_state.get_handle state Runtime_objects.Type_val.handle_kind addr
     with
     | Some ty_expr ->
       Syntax_lift.write_type_expr ~state ~runtime_types ~dst_s ~dst_p ty_expr;
       Ok ()
     | None ->
       raise_s
         [%message
           "Intrinsic_eval: expected type handle" (intrinsic : Intrinsic.t)])
  | Type_ref_name | Constructor_ref_name | Field_ref_name | Value_ref_name ->
    let ref_ = expect_decl_ref ~state ~intrinsic arg_p in
    let str_addr =
      Runtime_state.alloc_string state (Decl_ref.short_name ref_)
    in
    Memory.store_addr dst_p str_addr;
    Ok ()
  | Type_ref_path ->
    let ref_ = expect_decl_ref ~state ~intrinsic arg_p in
    Syntax_lift.write_type_ref_path
      ~state
      ~runtime_types
      ~dst_s
      ~dst_p
      (Decl_ref.root_path ref_);
    Ok ()
  | Raise ->
    let exn_addr = Memory.load_addr arg_p in
    raise_stag_exn ~loc exn_addr;
    Ok ()
  | Exit ->
    let code = Int64_u.to_int (Memory.load_64 arg_s) in
    if is_compile_time
    then runtime_error ~loc "exit can't be called at compile time"
    else if code < 0 || code > 255
    then
      runtime_error
        ~loc
        (sprintf "exit %d: the exit code must be in 0..255" code)
    else
      Error (Runtime_error.to_error { Runtime_error.loc; kind = Exited code })
  | Ptr_make | Box_make ->
    alloc_box_or_ptr
      ~state
      ~resolve_box_placement
      ~arg_layout
      ~arg_s
      ~arg_p
      ~dst_p;
    Ok ()
  | Assume_global ->
    Layout_mem.copy arg_layout ~src_s:arg_s ~src_p:arg_p ~dst_s ~dst_p;
    Ok ()
  | Erase ->
    let addr = Memory.load_addr arg_p in
    (match
       Runtime_state.get_handle state Runtime_objects.Code.handle_kind addr
     with
     | None ->
       raise_s
         [%message
           "Intrinsic_eval: expected code handle" (intrinsic : Intrinsic.t)]
     | Some { expr; persistent = _ } ->
       (match Erase.expr expr with
        | Ok syntax_expr ->
          Syntax_lift.write_expr ~state ~runtime_types ~dst_s ~dst_p syntax_expr;
          Ok ()
        | Error Reached_error -> reached_error ~loc
        | Error (Inexpressible error) ->
          runtime_error
            ~loc
            (sprintf
               "%s: %s"
               (Intrinsic.public_name intrinsic)
               (Error.to_string_hum error))))
  | Type_decl ->
    let ref_ = expect_decl_ref ~state ~intrinsic arg_p in
    (match ref_.kind with
     | Type ->
       (match reflect with
        | Some reflect ->
          let%map { Reflected_decl.Reflection.decl; decl_type } =
            reflect ref_.name
          in
          Syntax_lift.write_reflected_decl
            ~state
            ~runtime_types
            ~decl_type
            ~dst_s
            ~dst_p
            decl
        | None ->
          runtime_error
            ~loc
            (sprintf
               "%s is only available at compile time"
               (Intrinsic.public_name intrinsic)))
     | Constructor | Field | Value ->
       raise_s
         [%message
           "Intrinsic_eval: Type_decl applied to non-type ref"
             (ref_ : Decl_ref.t)])
;;
