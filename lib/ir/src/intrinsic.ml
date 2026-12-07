open! Import

type t =
  | Type_expr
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
[@@deriving sexp, equal, compare, hash, enumerate]

let arity = function
  | Type_expr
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
  | Raw_ptr_memzero -> 2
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
;;

let public_name = function
  | Type_expr -> "Stag.Type.expr"
  | Type_ref_name -> "Stag.Type_ref.name"
  | Type_ref_path -> "Stag.Type_ref.path"
  | Constructor_ref_name -> "Stag.Constructor_ref.name"
  | Field_ref_name -> "Stag.Field_ref.name"
  | Type_decl -> "Stag.Type.decl"
  | Value_ref_name -> "Stag.Value_ref.name"
  | Erase -> "Stag.Code.erase"
  | Run -> "Stag.Code.run"
  | Raise -> "raise"
  | Exit -> "exit"
  | Ptr_make -> "Ptr.make"
  | Box_make -> "Box.make"
  | Assume_global -> "Unsafe.assume_global"
  | Transmute -> "Unsafe.transmute"
  | Opaque_identity -> "Sys.opaque_identity"
  | Array_length -> "Array.length"
  | Array_get -> "Array.get"
  | Array_set -> "Array.set"
  | Array_make -> "Array.make"
  | Array_push -> "Array.push"
  | Array_pop -> "Array.pop"
  | Array_clear -> "Array.clear"
  | Array_copy -> "Array.copy"
  | Int_lsl -> "Unsafe.Int.lsl"
  | Int_lsr -> "Unsafe.Int.lsr"
  | Int_asr -> "Unsafe.Int.asr"
  | Int_udiv -> "Unsafe.Int.udiv"
  | Int_urem -> "Unsafe.Int.urem"
  | Int_sdiv -> "Unsafe.Int.sdiv"
  | Int_srem -> "Unsafe.Int.srem"
  | Raw_ptr_of_int -> "Unsafe.Raw_ptr.of_int"
  | Raw_ptr_to_int -> "Unsafe.Raw_ptr.to_int"
  | Raw_ptr_is_null -> "Unsafe.Raw_ptr.is_null"
  | Raw_ptr_equal -> "Unsafe.Raw_ptr.equal"
  | Raw_ptr_lt -> "Unsafe.Raw_ptr.lt"
  | Raw_ptr_le -> "Unsafe.Raw_ptr.le"
  | Raw_ptr_add -> "Unsafe.Raw_ptr.add"
  | Raw_ptr_sub -> "Unsafe.Raw_ptr.sub"
  | Offset_compose -> "Offset.compose"
  | Raw_ptr_load_u8 -> "Unsafe.Raw_ptr.load_u8"
  | Raw_ptr_store_u8 -> "Unsafe.Raw_ptr.store_u8"
  | Raw_ptr_load_u16 -> "Unsafe.Raw_ptr.load_u16"
  | Raw_ptr_store_u16 -> "Unsafe.Raw_ptr.store_u16"
  | Raw_ptr_load_u32 -> "Unsafe.Raw_ptr.load_u32"
  | Raw_ptr_store_u32 -> "Unsafe.Raw_ptr.store_u32"
  | Raw_ptr_load_i64 -> "Unsafe.Raw_ptr.load_i64"
  | Raw_ptr_store_i64 -> "Unsafe.Raw_ptr.store_i64"
  | Raw_ptr_load_ptr -> "Unsafe.Raw_ptr.load_ptr"
  | Raw_ptr_store_ptr -> "Unsafe.Raw_ptr.store_ptr"
  | Raw_ptr_memcpy -> "Unsafe.Raw_ptr.memcpy"
  | Raw_ptr_memzero -> "Unsafe.Raw_ptr.memzero"
  | Raw_ptr_static_buf -> "Unsafe.Raw_ptr.static_buf"
;;

let prelude ?(args = []) name = Type.TCon (Prelude_path.canonical name, args)
let prelude_type ?(args = []) ty = Type.TCon (Prelude_type.name ty, args)

let ty t ~var ~row ~mode =
  let name ref_ = Type.arrow (prelude_type ref_) Type.string in
  match t with
  | Type_expr ->
    Type.arrow
      (prelude_type Stag_type ~args:[ ATy (var ()) ])
      (prelude "Stag.Type_expr.t")
  | Type_ref_name -> name Type_ref
  | Type_ref_path ->
    Type.arrow (prelude_type Type_ref) (prelude "Stag.Type_ref.Path.t")
  | Constructor_ref_name -> name Constructor_ref
  | Field_ref_name -> name Field_ref
  | Type_decl ->
    Type.arrow
      (prelude_type Type_ref)
      (prelude_type Option ~args:[ ATy (prelude "Stag.Type.Decl.t") ])
  | Value_ref_name -> name Value_ref
  | Erase ->
    Type.arrow
      (TCode { inner = var (); context = row (); mode = Var (mode ()) })
      (prelude "Stag.Expr.t")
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
    Type.arrow (Type.array elem) (prelude "option" ~args:[ ATy elem ])
  | Array_clear ->
    let elem = var () in
    Type.arrow (Type.array elem) Type.unit
  | Array_copy ->
    let elem = var () in
    Type.arrow (Type.array elem) (Type.array elem)
  | Int_lsl | Int_lsr | Int_asr | Int_udiv | Int_urem | Int_sdiv | Int_srem ->
    Type.arrow Type.int (Type.arrow Type.int Type.int)
  | Raw_ptr_of_int | Raw_ptr_static_buf -> Type.arrow Type.int Type.raw_ptr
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
  match (path : Syntax.Path.t :> string list) with
  | [ "Intrinsic"; member ] ->
    List.find all ~f:(fun t -> String.equal (name t) member)
  | _ -> None
;;
