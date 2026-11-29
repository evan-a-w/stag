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
  | Raise
  | Exit
  | Ptr_make
  | Box_make
  | Assume_global
  | Array_length
  | Array_get
  | Array_set
  | Array_make
  | Array_push
  | Array_pop
  | Array_clear
  | Array_copy
[@@deriving sexp_of, equal, enumerate]

let arity = function
  | Type_expr
  | Type_ref_name
  | Type_ref_path
  | Constructor_ref_name
  | Field_ref_name
  | Type_decl
  | Value_ref_name
  | Erase
  | Raise
  | Exit
  | Ptr_make
  | Box_make
  | Assume_global
  | Array_length
  | Array_pop
  | Array_clear
  | Array_copy -> 1
  | Array_get | Array_make | Array_push -> 2
  | Array_set -> 3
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
  | Raise -> "raise"
  | Exit -> "exit"
  | Ptr_make -> "ptr_make"
  | Box_make -> "box_make"
  | Assume_global -> "assume_global"
  | Array_length -> "array_length"
  | Array_get -> "array_get"
  | Array_set -> "array_set"
  | Array_make -> "array_make"
  | Array_push -> "array_push"
  | Array_pop -> "array_pop"
  | Array_clear -> "array_clear"
  | Array_copy -> "array_copy"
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
  | Raise -> "raise"
  | Exit -> "exit"
  | Ptr_make -> "Ptr.make"
  | Box_make -> "Box.make"
  | Assume_global -> "Unsafe.assume_global"
  | Array_length -> "Array.length"
  | Array_get -> "Array.get"
  | Array_set -> "Array.set"
  | Array_make -> "Array.make"
  | Array_push -> "Array.push"
  | Array_pop -> "Array.pop"
  | Array_clear -> "Array.clear"
  | Array_copy -> "Array.copy"
;;

let prelude ?(args = []) name = Type.TCon (Prelude_path.canonical name, args)

let ty t ~var ~row =
  let name ref_ = Type.arrow (prelude ref_) Type.string in
  match t with
  | Type_expr ->
    Type.arrow
      (prelude "Stag.Type.t" ~args:[ ATy (var ()) ])
      (prelude "Stag.Type_expr.t")
  | Type_ref_name -> name "Stag.Type_ref.t"
  | Type_ref_path ->
    Type.arrow (prelude "Stag.Type_ref.t") (prelude "Stag.Type_ref.Path.t")
  | Constructor_ref_name -> name "Stag.Constructor_ref.t"
  | Field_ref_name -> name "Stag.Field_ref.t"
  | Type_decl ->
    Type.arrow
      (prelude "Stag.Type_ref.t")
      (prelude "option" ~args:[ ATy (prelude "Stag.Type.Decl.t") ])
  | Value_ref_name -> name "Stag.Value_ref.t"
  | Erase ->
    Type.arrow
      (TCode { inner = var (); context = row () })
      (prelude "Stag.Expr.t")
  | Raise -> Type.arrow Type.exn (var ())
  | Exit -> Type.arrow Type.int (var ())
  | Ptr_make ->
    let pointee = var () in
    Type.arrow pointee (Type.ptr pointee)
  | Box_make ->
    let contents = var () in
    Type.arrow contents (Type.box contents)
  | Assume_global ->
    let ty = var () in
    TArrow
      ( ty
      , ty
      , { arg = Fixed { Arrow_modes.default_const with locality = Local }
        ; res = Fixed Arrow_modes.default_const
        ; curry = Arrow_modes.default_curry
        } )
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
;;

let find path =
  match (path : Syntax.Path.t :> string list) with
  | [ "Intrinsic"; member ] ->
    List.find all ~f:(fun t -> String.equal (name t) member)
  | _ -> None
;;
