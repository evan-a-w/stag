open! Import

let%expect_test "every erasable intrinsic has a valid prelude public name" =
  let invalid =
    List.filter_map Intrinsic.all ~f:(fun intrinsic ->
      let public = Intrinsic.public_name intrinsic in
      let ok_erasable =
        match Intrinsic.erasable_name intrinsic with
        | None -> true
        | Some name ->
          Module_path.Root.equal name.module_.root Prelude
          && (not (String.is_empty name.name))
          && String.equal (Canonical_name.to_string_hum name) public
      in
      Option.some_if (not ok_erasable) (intrinsic, public))
  in
  print_s [%message (invalid : (Intrinsic.t * string) list)];
  List.iter Intrinsic.all ~f:(fun intrinsic ->
    let status =
      match Intrinsic.erasable_name intrinsic with
      | Some name -> sprintf "erasable %s" (Canonical_name.to_string_hum name)
      | None -> sprintf "internal (%s)" (Intrinsic.public_name intrinsic)
    in
    printf "%s -> %s\n" (Sexp.to_string (Intrinsic.sexp_of_t intrinsic)) status);
  [%expect
    {|
    (invalid ())
    Type_expr -> internal (Stag.Type.expr)
    Layout_size_of -> erasable Stag.Layout.size_of
    Type_ref_name -> internal (Stag.Type_ref.name)
    Type_ref_path -> internal (Stag.Type_ref.path)
    Constructor_ref_name -> internal (Stag.Constructor_ref.name)
    Field_ref_name -> internal (Stag.Field_ref.name)
    Type_decl -> internal (Stag.Type.decl)
    Value_ref_name -> internal (Stag.Value_ref.name)
    Erase -> internal (Stag.Code.erase)
    Run -> internal (Stag.Code.run)
    Raise -> internal (raise)
    Exit -> internal (exit)
    Ptr_make -> erasable Ptr.make
    Box_make -> erasable Box.make
    Assume_global -> erasable Unsafe.assume_global
    Assume_owned -> erasable Unsafe.assume_owned
    Transmute -> erasable Unsafe.transmute
    Opaque_identity -> erasable Sys.opaque_identity
    Array_length -> erasable Array.length
    Array_get -> erasable Array.get
    Array_set -> erasable Array.set
    Array_make -> erasable Array.make
    Array_push -> erasable Array.push
    Array_pop -> erasable Array.pop
    Array_clear -> erasable Array.clear
    Array_copy -> erasable Array.copy
    Int_lsl -> erasable Unsafe.Int.lsl
    Int_lsr -> erasable Unsafe.Int.lsr
    Int_asr -> erasable Unsafe.Int.asr
    Int_udiv -> erasable Unsafe.Int.udiv
    Int_urem -> erasable Unsafe.Int.urem
    Int_sdiv -> erasable Unsafe.Int.sdiv
    Int_srem -> erasable Unsafe.Int.srem
    Raw_ptr_of_int -> erasable Unsafe.Raw_ptr.of_int
    Raw_ptr_to_int -> erasable Unsafe.Raw_ptr.to_int
    Raw_ptr_is_null -> erasable Unsafe.Raw_ptr.is_null
    Raw_ptr_equal -> erasable Unsafe.Raw_ptr.equal
    Raw_ptr_lt -> erasable Unsafe.Raw_ptr.lt
    Raw_ptr_le -> erasable Unsafe.Raw_ptr.le
    Raw_ptr_add -> erasable Unsafe.Raw_ptr.add
    Raw_ptr_sub -> erasable Unsafe.Raw_ptr.sub
    Offset_compose -> erasable Offset.compose
    Raw_ptr_load_u8 -> erasable Unsafe.Raw_ptr.load_u8
    Raw_ptr_store_u8 -> erasable Unsafe.Raw_ptr.store_u8
    Raw_ptr_load_u16 -> erasable Unsafe.Raw_ptr.load_u16
    Raw_ptr_store_u16 -> erasable Unsafe.Raw_ptr.store_u16
    Raw_ptr_load_u32 -> erasable Unsafe.Raw_ptr.load_u32
    Raw_ptr_store_u32 -> erasable Unsafe.Raw_ptr.store_u32
    Raw_ptr_load_i64 -> erasable Unsafe.Raw_ptr.load_i64
    Raw_ptr_store_i64 -> erasable Unsafe.Raw_ptr.store_i64
    Raw_ptr_load_ptr -> erasable Unsafe.Raw_ptr.load_ptr
    Raw_ptr_store_ptr -> erasable Unsafe.Raw_ptr.store_ptr
    Raw_ptr_memcpy -> erasable Unsafe.Raw_ptr.memcpy
    Raw_ptr_memzero -> erasable Unsafe.Raw_ptr.memzero
    Raw_ptr_static_buf -> erasable Unsafe.Raw_ptr.static_buf
    Coroutine_resume -> internal (Coroutine.resume)
    |}]
;;

let%expect_test "compile-time C calls policy parses structured canonical names" =
  let policies =
    [ "all", Compile_time_c_calls.all
    ; "none", Compile_time_c_calls.none
    ; ( "Foo allowed, Bar denied"
      , Compile_time_c_calls.of_libraries
          (String.Map.of_alist_exn
             [ ( "Foo"
               , { Compile_time_c_calls.Library.name = "foo"; allowed = true } )
             ; ( "Bar"
               , { Compile_time_c_calls.Library.name = "bar"; allowed = false }
               )
             ]) )
    ]
  in
  List.iter policies ~f:(fun (name, t) ->
    List.iter
      [ "prelude.labs"
      ; "prelude.Core.Int.labs"
      ; "Foo.labs"
      ; "Foo.Sub.labs"
      ; "Foo.F(Bar).labs"
      ; "Bar.labs"
      ; "Bar.F(Foo).labs"
      ; "Other.labs"
      ; "labs"
      ; "F(Foo).labs"
      ]
      ~f:(fun external_ ->
        let policy =
          Compile_time_c_calls.policy
            t
            ~external_:(Canonical_form.canonical_name external_)
        in
        print_s
          [%message name external_ (policy : Compile_time_c_calls.Policy.t)]));
  [%expect
    {|
    (all prelude.labs (policy Allowed))
    (all prelude.Core.Int.labs (policy Allowed))
    (all Foo.labs (policy Allowed))
    (all Foo.Sub.labs (policy Allowed))
    (all "Foo.F(Bar).labs" (policy Allowed))
    (all Bar.labs (policy Allowed))
    (all "Bar.F(Foo).labs" (policy Allowed))
    (all Other.labs (policy Allowed))
    (all labs (policy Allowed))
    (all "F(Foo).labs" (policy Allowed))
    (none prelude.labs (policy Allowed))
    (none prelude.Core.Int.labs (policy Allowed))
    (none Foo.labs (policy (Denied (external_ Foo.labs) (library ()))))
    (none Foo.Sub.labs (policy (Denied (external_ Foo.Sub.labs) (library ()))))
    (none "Foo.F(Bar).labs"
     (policy (Denied (external_ "Foo.F(Bar).labs") (library ()))))
    (none Bar.labs (policy (Denied (external_ Bar.labs) (library ()))))
    (none "Bar.F(Foo).labs"
     (policy (Denied (external_ "Bar.F(Foo).labs") (library ()))))
    (none Other.labs (policy (Denied (external_ Other.labs) (library ()))))
    (none labs (policy (Denied (external_ labs) (library ()))))
    (none "F(Foo).labs" (policy (Denied (external_ "F(Foo).labs") (library ()))))
    ("Foo allowed, Bar denied" prelude.labs (policy Allowed))
    ("Foo allowed, Bar denied" prelude.Core.Int.labs (policy Allowed))
    ("Foo allowed, Bar denied" Foo.labs (policy Allowed))
    ("Foo allowed, Bar denied" Foo.Sub.labs (policy Allowed))
    ("Foo allowed, Bar denied" "Foo.F(Bar).labs" (policy Allowed))
    ("Foo allowed, Bar denied" Bar.labs
     (policy (Denied (external_ Bar.labs) (library (bar)))))
    ("Foo allowed, Bar denied" "Bar.F(Foo).labs"
     (policy (Denied (external_ "Bar.F(Foo).labs") (library (bar)))))
    ("Foo allowed, Bar denied" Other.labs
     (policy (Denied (external_ Other.labs) (library ()))))
    ("Foo allowed, Bar denied" labs
     (policy (Denied (external_ labs) (library ()))))
    ("Foo allowed, Bar denied" "F(Foo).labs"
     (policy (Denied (external_ "F(Foo).labs") (library ()))))
    |}]
;;
