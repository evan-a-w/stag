open! Import

type t =
  | Type_expr
  | Layout_size_of
  | Type_ref_name
  | Type_ref_path
  | Constructor_ref_name
  | Field_ref_name
  | Type_decl
  | Value_ref_name
  | Erase
  | Run
  | Raise
  | Exit
  | Ptr_make
  | Box_make
  | Assume_global
  | Assume_owned
  | Transmute
  | Opaque_identity
  | Array_length
  | Array_get
  | Array_set
  | Array_make
  | Array_push
  | Array_pop
  | Array_clear
  | Array_copy
  | Int_lsl
  | Int_lsr
  | Int_asr
  | Int_udiv
  | Int_urem
  | Int_sdiv
  | Int_srem
  | Raw_ptr_of_int
  | Raw_ptr_to_int
  | Raw_ptr_is_null
  | Raw_ptr_equal
  | Raw_ptr_lt
  | Raw_ptr_le
  | Raw_ptr_add
  | Raw_ptr_sub
  | Offset_compose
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
  | Raw_ptr_static_buf
  | Coroutine_resume
[@@deriving sexp, equal, compare, hash, enumerate]

let arity = function
  | Type_expr
  | Layout_size_of
  | Type_ref_name
  | Type_ref_path
  | Constructor_ref_name
  | Field_ref_name
  | Type_decl
  | Value_ref_name
  | Erase
  | Run
  | Raise
  | Exit
  | Ptr_make
  | Box_make
  | Assume_global
  | Assume_owned
  | Transmute
  | Opaque_identity
  | Array_length
  | Array_pop
  | Array_clear
  | Array_copy
  | Raw_ptr_of_int
  | Raw_ptr_to_int
  | Raw_ptr_is_null
  | Raw_ptr_static_buf -> 1
  | Array_get
  | Array_make
  | Array_push
  | Int_lsl
  | Int_lsr
  | Int_asr
  | Int_udiv
  | Int_urem
  | Int_sdiv
  | Int_srem
  | Raw_ptr_equal
  | Raw_ptr_lt
  | Raw_ptr_le
  | Raw_ptr_add
  | Offset_compose
  | Raw_ptr_sub
  | Raw_ptr_load_u8
  | Raw_ptr_load_u16
  | Raw_ptr_load_u32
  | Raw_ptr_load_i64
  | Raw_ptr_load_ptr
  | Raw_ptr_memzero
  | Coroutine_resume -> 2
  | Array_set
  | Raw_ptr_store_u8
  | Raw_ptr_store_u16
  | Raw_ptr_store_u32
  | Raw_ptr_store_i64
  | Raw_ptr_store_ptr
  | Raw_ptr_memcpy -> 3
;;

let name = function
  | Type_expr -> "type_expr"
  | Layout_size_of -> "layout_size_of"
  | Type_ref_name -> "type_ref_name"
  | Type_ref_path -> "type_ref_path"
  | Constructor_ref_name -> "constructor_ref_name"
  | Field_ref_name -> "field_ref_name"
  | Type_decl -> "type_decl"
  | Value_ref_name -> "value_ref_name"
  | Erase -> "erase"
  | Run -> "run"
  | Raise -> "raise"
  | Exit -> "exit"
  | Ptr_make -> "ptr_make"
  | Box_make -> "box_make"
  | Assume_global -> "assume_global"
  | Assume_owned -> "assume_owned"
  | Transmute -> "transmute"
  | Opaque_identity -> "opaque_identity"
  | Array_length -> "array_length"
  | Array_get -> "array_get"
  | Array_set -> "array_set"
  | Array_make -> "array_make"
  | Array_push -> "array_push"
  | Array_pop -> "array_pop"
  | Array_clear -> "array_clear"
  | Array_copy -> "array_copy"
  | Int_lsl -> "int_lsl"
  | Int_lsr -> "int_lsr"
  | Int_asr -> "int_asr"
  | Int_udiv -> "int_udiv"
  | Int_urem -> "int_urem"
  | Int_sdiv -> "int_sdiv"
  | Int_srem -> "int_srem"
  | Raw_ptr_of_int -> "raw_ptr_of_int"
  | Raw_ptr_to_int -> "raw_ptr_to_int"
  | Raw_ptr_is_null -> "raw_ptr_is_null"
  | Raw_ptr_equal -> "raw_ptr_equal"
  | Raw_ptr_lt -> "raw_ptr_lt"
  | Raw_ptr_le -> "raw_ptr_le"
  | Raw_ptr_add -> "raw_ptr_add"
  | Raw_ptr_sub -> "raw_ptr_sub"
  | Offset_compose -> "offset_compose"
  | Raw_ptr_load_u8 -> "raw_ptr_load_u8"
  | Raw_ptr_store_u8 -> "raw_ptr_store_u8"
  | Raw_ptr_load_u16 -> "raw_ptr_load_u16"
  | Raw_ptr_store_u16 -> "raw_ptr_store_u16"
  | Raw_ptr_load_u32 -> "raw_ptr_load_u32"
  | Raw_ptr_store_u32 -> "raw_ptr_store_u32"
  | Raw_ptr_load_i64 -> "raw_ptr_load_i64"
  | Raw_ptr_store_i64 -> "raw_ptr_store_i64"
  | Raw_ptr_load_ptr -> "raw_ptr_load_ptr"
  | Raw_ptr_store_ptr -> "raw_ptr_store_ptr"
  | Raw_ptr_memcpy -> "raw_ptr_memcpy"
  | Raw_ptr_memzero -> "raw_ptr_memzero"
  | Raw_ptr_static_buf -> "raw_ptr_static_buf"
  | Coroutine_resume -> "coroutine_resume"
;;

let public_info =
  let erasable modules name = true, (modules, name) in
  let internal modules name = false, (modules, name) in
  function
  | Type_expr -> internal [ "Stag"; "Type" ] "expr"
  | Layout_size_of -> erasable [ "Stag"; "Layout" ] "size_of"
  | Type_ref_name -> internal [ "Stag"; "Type_ref" ] "name"
  | Type_ref_path -> internal [ "Stag"; "Type_ref" ] "path"
  | Constructor_ref_name -> internal [ "Stag"; "Constructor_ref" ] "name"
  | Field_ref_name -> internal [ "Stag"; "Field_ref" ] "name"
  | Type_decl -> internal [ "Stag"; "Type" ] "decl"
  | Value_ref_name -> internal [ "Stag"; "Value_ref" ] "name"
  | Erase -> internal [ "Stag"; "Code" ] "erase"
  | Run -> internal [ "Stag"; "Code" ] "run"
  | Raise -> internal [] "raise"
  | Exit -> internal [] "exit"
  | Ptr_make -> erasable [ "Ptr" ] "make"
  | Box_make -> erasable [ "Box" ] "make"
  | Assume_global -> erasable [ "Unsafe" ] "assume_global"
  | Assume_owned -> erasable [ "Unsafe" ] "assume_owned"
  | Transmute -> erasable [ "Unsafe" ] "transmute"
  | Opaque_identity -> erasable [ "Sys" ] "opaque_identity"
  | Array_length -> erasable [ "Array" ] "length"
  | Array_get -> erasable [ "Array" ] "get"
  | Array_set -> erasable [ "Array" ] "set"
  | Array_make -> erasable [ "Array" ] "make"
  | Array_push -> erasable [ "Array" ] "push"
  | Array_pop -> erasable [ "Array" ] "pop"
  | Array_clear -> erasable [ "Array" ] "clear"
  | Array_copy -> erasable [ "Array" ] "copy"
  | Int_lsl -> erasable [ "Unsafe"; "Int" ] "lsl"
  | Int_lsr -> erasable [ "Unsafe"; "Int" ] "lsr"
  | Int_asr -> erasable [ "Unsafe"; "Int" ] "asr"
  | Int_udiv -> erasable [ "Unsafe"; "Int" ] "udiv"
  | Int_urem -> erasable [ "Unsafe"; "Int" ] "urem"
  | Int_sdiv -> erasable [ "Unsafe"; "Int" ] "sdiv"
  | Int_srem -> erasable [ "Unsafe"; "Int" ] "srem"
  | Raw_ptr_of_int -> erasable [ "Unsafe"; "Raw_ptr" ] "of_int"
  | Raw_ptr_to_int -> erasable [ "Unsafe"; "Raw_ptr" ] "to_int"
  | Raw_ptr_is_null -> erasable [ "Unsafe"; "Raw_ptr" ] "is_null"
  | Raw_ptr_equal -> erasable [ "Unsafe"; "Raw_ptr" ] "equal"
  | Raw_ptr_lt -> erasable [ "Unsafe"; "Raw_ptr" ] "lt"
  | Raw_ptr_le -> erasable [ "Unsafe"; "Raw_ptr" ] "le"
  | Raw_ptr_add -> erasable [ "Unsafe"; "Raw_ptr" ] "add"
  | Raw_ptr_sub -> erasable [ "Unsafe"; "Raw_ptr" ] "sub"
  | Offset_compose -> erasable [ "Offset" ] "compose"
  | Raw_ptr_load_u8 -> erasable [ "Unsafe"; "Raw_ptr" ] "load_u8"
  | Raw_ptr_store_u8 -> erasable [ "Unsafe"; "Raw_ptr" ] "store_u8"
  | Raw_ptr_load_u16 -> erasable [ "Unsafe"; "Raw_ptr" ] "load_u16"
  | Raw_ptr_store_u16 -> erasable [ "Unsafe"; "Raw_ptr" ] "store_u16"
  | Raw_ptr_load_u32 -> erasable [ "Unsafe"; "Raw_ptr" ] "load_u32"
  | Raw_ptr_store_u32 -> erasable [ "Unsafe"; "Raw_ptr" ] "store_u32"
  | Raw_ptr_load_i64 -> erasable [ "Unsafe"; "Raw_ptr" ] "load_i64"
  | Raw_ptr_store_i64 -> erasable [ "Unsafe"; "Raw_ptr" ] "store_i64"
  | Raw_ptr_load_ptr -> erasable [ "Unsafe"; "Raw_ptr" ] "load_ptr"
  | Raw_ptr_store_ptr -> erasable [ "Unsafe"; "Raw_ptr" ] "store_ptr"
  | Raw_ptr_memcpy -> erasable [ "Unsafe"; "Raw_ptr" ] "memcpy"
  | Raw_ptr_memzero -> erasable [ "Unsafe"; "Raw_ptr" ] "memzero"
  | Raw_ptr_static_buf -> erasable [ "Unsafe"; "Raw_ptr" ] "static_buf"
  | Coroutine_resume -> internal [ "Coroutine" ] "resume"
;;

let public_name t =
  let modules, name = snd (public_info t) in
  String.concat ~sep:"." (modules @ [ name ])
;;

let erasable_name t =
  let erasable, (modules, name) = public_info t in
  Option.some_if erasable (Canonical_name.prelude modules name)
;;

let prelude ?(args = []) modules name =
  Type.TCon (Canonical_name.prelude modules name, args)
;;

let prelude_type ?(args = []) ty =
  Type.TCon (Prelude_type.canonical_name ty, args)
;;

let ty t ~var ~row ~mode =
  let name ref_ = Type.arrow (prelude_type ref_) Type.string in
  match t with
  | Type_expr ->
    Type.arrow
      (prelude_type Stag_type ~args:[ ATy (var ()) ])
      (prelude [ "Stag"; "Type_expr" ] "t")
  | Layout_size_of ->
    Type.arrow (prelude_type Stag_type ~args:[ ATy (var ()) ]) Type.int
  | Type_ref_name -> name Type_ref
  | Type_ref_path ->
    Type.arrow
      (prelude_type Type_ref)
      (prelude [ "Stag"; "Type_ref"; "Path" ] "t")
  | Constructor_ref_name -> name Constructor_ref
  | Field_ref_name -> name Field_ref
  | Type_decl ->
    Type.arrow
      (prelude_type Type_ref)
      (prelude_type
         Option
         ~args:[ ATy (prelude [ "Stag"; "Type"; "Decl" ] "t") ])
  | Value_ref_name -> name Value_ref
  | Erase ->
    Type.arrow
      (TCode { inner = var (); context = row (); mode = Var (mode ()) })
      (prelude [ "Stag"; "Expr" ] "t")
  | Run ->
    let inner = var () in
    let code = mode () in
    let result = mode () in
    let why = Mode.Reason.create "Stag.Code.run gives it" in
    Mode.Error.ok_exn (Mode.Var.submode code result why);
    Mode.Error.ok_exn (Mode.Var.at_least result Stage Nonportable why);
    TArrow
      ( TCode
          { inner
          ; context = REmpty
          ; mode =
              Var_at
                { var = code
                ; locality = Global
                ; why =
                    Mode.Reason.create
                      "Stag.Code.run runs the code in a region of its own"
                }
          }
      , inner
      , { Arrow_modes.default with res = Var result } )
  | Raise -> Type.arrow Type.exn (var ())
  | Exit -> Type.arrow Type.int (var ())
  | Ptr_make ->
    let pointee = var () in
    Type.arrow pointee (Type.ptr pointee)
  | Box_make ->
    let contents = var () in
    Type.arrow contents (Type.box contents)
  | Opaque_identity ->
    let ty = var () in
    Type.arrow ty ty
  | Assume_global ->
    let ty = var () in
    TArrow
      ( ty
      , ty
      , { arg = Fixed { Arrow_modes.default_const with locality = Local }
        ; res = Fixed Arrow_modes.default_const
        ; curry = Arrow_modes.default_curry
        } )
  | Assume_owned ->
    let ty = var () in
    TArrow
      ( ty
      , ty
      , { arg = Fixed { Arrow_modes.default_const with ownership = Borrowed }
        ; res = Fixed Arrow_modes.default_const
        ; curry = Arrow_modes.default_curry
        } )
  | Transmute -> Type.arrow (var ()) (var ())
  | Array_length ->
    let elem = var () in
    Type.arrow (Type.array elem) Type.int
  | Array_get ->
    let elem = var () in
    Type.arrow (Type.array elem) (Type.arrow Type.int elem)
  | Array_set ->
    let elem = var () in
    Type.arrow
      (Type.array elem)
      (Type.arrow Type.int (Type.arrow elem Type.unit))
  | Array_make ->
    let elem = var () in
    Type.arrow Type.int (Type.arrow elem (Type.array elem))
  | Array_push ->
    let elem = var () in
    Type.arrow (Type.array elem) (Type.arrow elem Type.unit)
  | Array_pop ->
    let elem = var () in
    Type.arrow (Type.array elem) (prelude_type Option ~args:[ ATy elem ])
  | Array_clear ->
    let elem = var () in
    Type.arrow (Type.array elem) Type.unit
  | Array_copy ->
    let elem = var () in
    Type.arrow (Type.array elem) (Type.array elem)
  | Int_lsl | Int_lsr | Int_asr | Int_udiv | Int_urem | Int_sdiv | Int_srem ->
    Type.arrow Type.int (Type.arrow Type.int Type.int)
  | Raw_ptr_of_int | Raw_ptr_static_buf -> Type.arrow Type.int Type.raw_ptr
  | Coroutine_resume ->
    let arg = var () in
    let yield = var () in
    let ret = var () in
    Type.arrow
      (Type.ptr
         (TCoroutine
            { arg; yield; ret; frame = var (); modes = Coroutine_modes.default }))
      (Type.arrow arg (Type.TCon (Prelude_name.step, [ ATy yield; ATy ret ])))
  | Raw_ptr_to_int -> Type.arrow Type.raw_ptr Type.int
  | Raw_ptr_is_null -> Type.arrow Type.raw_ptr Type.bool
  | Raw_ptr_equal | Raw_ptr_lt | Raw_ptr_le ->
    Type.arrow Type.raw_ptr (Type.arrow Type.raw_ptr Type.bool)
  | Raw_ptr_add -> Type.arrow Type.raw_ptr (Type.arrow Type.int Type.raw_ptr)
  | Raw_ptr_sub -> Type.arrow Type.raw_ptr (Type.arrow Type.raw_ptr Type.int)
  | Offset_compose ->
    let s = var () in
    let a = var () in
    let b = var () in
    Type.arrow
      (Type.offset s a)
      (Type.arrow (Type.offset a b) (Type.offset s b))
  | Raw_ptr_load_u8 | Raw_ptr_load_u16 | Raw_ptr_load_u32 | Raw_ptr_load_i64 ->
    Type.arrow Type.raw_ptr (Type.arrow Type.int Type.int)
  | Raw_ptr_store_u8 | Raw_ptr_store_u16 | Raw_ptr_store_u32 | Raw_ptr_store_i64
    ->
    Type.arrow
      Type.raw_ptr
      (Type.arrow Type.int (Type.arrow Type.int Type.unit))
  | Raw_ptr_load_ptr ->
    Type.arrow Type.raw_ptr (Type.arrow Type.int Type.raw_ptr)
  | Raw_ptr_store_ptr ->
    Type.arrow
      Type.raw_ptr
      (Type.arrow Type.int (Type.arrow Type.raw_ptr Type.unit))
  | Raw_ptr_memcpy ->
    Type.arrow
      Type.raw_ptr
      (Type.arrow Type.raw_ptr (Type.arrow Type.int Type.unit))
  | Raw_ptr_memzero -> Type.arrow Type.raw_ptr (Type.arrow Type.int Type.unit)
;;

let find path =
  match Syntax.Path.names path with
  | Some [ module_; member ]
    when String.equal module_ Stag_types.Prelude_path.intrinsic_module ->
    List.find all ~f:(fun t -> String.equal (name t) member)
  | _ -> None
;;
