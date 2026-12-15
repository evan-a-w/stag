open! Import

let%expect_test "Prim.Kind exhaustiveness and round-trip" =
  let count_kinds = List.length Prim.Kind.all in
  let count_prims = List.length Prim.all in
  let kind_bijection =
    List.for_all Prim.Kind.all ~f:(fun kind ->
      let prim = Prim.of_kind kind in
      Prim.Kind.equal (Prim.kind prim) kind)
    && List.equal Prim.Kind.equal Prim.Kind.all (List.map Prim.all ~f:Prim.kind)
  in
  let name_and_canonical_round_trip =
    List.for_all Prim.all ~f:(fun prim ->
      let by_path =
        Prim.find
          (Syntax.Path.of_list_exn (String.split ~on:'.' (Prim.name prim)))
      in
      let by_canon = Prim.of_canonical_name (Prim.canonical_name prim) in
      Option.equal Prim.equal by_path (Some prim)
      && Option.equal Prim.equal by_canon (Some prim))
  in
  let classify_agrees_with_of_prim =
    List.for_all Prim.all ~f:(fun prim ->
      match Compiled.Prim_op.classify prim, Compiled.Prim_op.of_prim prim with
      | Fast op, Some op' -> Compiled.Prim_op.equal op op'
      | Slow _, None -> true
      | Fast _, None | Slow _, Some _ -> false)
  in
  let fast_ops =
    List.filter_map Prim.all ~f:(fun prim ->
      match Compiled.Prim_op.classify prim with
      | Fast op -> Some (Prim.kind prim, op)
      | Slow _ -> None)
  in
  let slow_prims =
    List.filter_map Prim.all ~f:(fun prim ->
      match Compiled.Prim_op.classify prim with
      | Slow _ -> Some (Prim.kind prim, Prim.name prim)
      | Fast _ -> None)
  in
  let modules =
    List.filter
      [ "Int"; "String"; "Char"; "Bool"; "List"; "Print" ]
      ~f:Prim.is_module
  in
  let invalid_canon =
    List.map
      [ Canonical_name.prelude [] "Prim"
      ; Canonical_name.prelude [ "Int" ] "add"
      ; Canonical_name.create
          (Module_path.of_names Program [ "Prim"; "Int" ])
          "add"
      ; Canonical_name.prelude [ "Prim" ] "Unknown"
      ; Canonical_name.prelude [ "Prim"; "Int" ] "unknown"
      ]
      ~f:(fun name -> name, Prim.of_canonical_name name)
  in
  print_s
    [%message
      (count_kinds : int)
        (count_prims : int)
        (kind_bijection : bool)
        (name_and_canonical_round_trip : bool)
        (classify_agrees_with_of_prim : bool)
        ~fast_op_count:(List.length fast_ops : int)
        (slow_prims : (Prim.Kind.t * string) list)
        (modules : string list)
        (invalid_canon : (Canonical_name.t * Prim.t option) list)];
  [%expect
    {|
    ((count_kinds 47) (count_prims 47) (kind_bijection true)
     (name_and_canonical_round_trip true) (classify_agrees_with_of_prim true)
     (fast_op_count 29)
     (slow_prims
      ((Print_string print_string) (Print_endline print_endline)
       (Print_int print_int) (Print_char print_char) (Prerr_string prerr_string)
       (Prerr_endline prerr_endline) (Flush flush) (Read_line read_line)
       (Read_all_stdin read_all_stdin) (Read_file read_file)
       (Write_file write_file) (Argv argv) (Int_to_string Int.to_string)
       (Int_of_string_exn Int.of_string_exn) (String_concat String.concat)
       (String_append String.append) (String_sub String.sub)
       (Char_to_string Char.to_string)))
     (modules (Int String Char Bool))
     (invalid_canon
      ((prelude.Prim ()) (prelude.Int.add ()) (Prim.Int.add ())
       (prelude.Prim.Unknown ()) (prelude.Prim.Int.unknown ()))))
    |}]
;;

let%expect_test "Type_layout_util.qualify_member structural resolution" =
  let cases =
    [ Canonical_name.toplevel "t", "A"
    ; Canonical_name.create (Module_path.of_names Program [ "M" ]) "t", "A"
    ; ( Canonical_name.create
          (Module_path.of_names Program [ "A"; "B"; "C" ])
          "t"
      , "Mk" )
    ; Prelude_type.canonical_name List, "Cons"
    ; Prelude_type.canonical_name Option, "Some"
    ; Prelude_type.canonical_name Stag_type, "expr"
    ; Canonical_name.prelude [ "Stag"; "Type"; "Kind" ] "t", "Variant"
    ]
  in
  let results =
    List.map cases ~f:(fun (type_name, member_name) ->
      ( type_name
      , member_name
      , Type_layout_util.qualify_member ~type_name member_name ))
  in
  print_s
    [%message (results : (Canonical_name.t * string * Canonical_name.t) list)];
  [%expect
    {|
    (results
     ((t A A) (M.t A M.A) (A.B.C.t Mk A.B.C.Mk) (prelude.list Cons prelude.Cons)
      (prelude.option Some prelude.Some)
      (prelude.Stag.Type.t expr prelude.Stag.Type.expr)
      (prelude.Stag.Type.Kind.t Variant prelude.Stag.Type.Kind.Variant)))
    |}]
;;

let%expect_test "Type_layout_util.is_unit_ty" =
  let resolver =
    Runtime_types.Resolver.empty
    |> Runtime_types.Resolver.add_decl
         ~name:(Canonical_name.toplevel "unit_alias")
         ~decl:
           { Signature.Type_decl.name = "unit_alias"
           ; params = []
           ; kind = Alias Type.unit
           }
    |> Runtime_types.Resolver.add_decl
         ~name:(Canonical_name.toplevel "int_alias")
         ~decl:
           { Signature.Type_decl.name = "int_alias"
           ; params = []
           ; kind = Alias Type.int
           }
  in
  let rt = Runtime_types.create resolver in
  let tvar =
    Type.TVar (Stag_types.Fresh.var (Stag_types.Fresh.conservative ()) ~rank:0)
  in
  let cases =
    [ "unit", Type.unit
    ; "int", Type.int
    ; "bool", Type.bool
    ; "string", Type.string
    ; "unit_alias", Type.TCon (Canonical_name.toplevel "unit_alias", [])
    ; "int_alias", Type.TCon (Canonical_name.toplevel "int_alias", [])
    ; "tvar", tvar
    ]
  in
  let results =
    List.map cases ~f:(fun (label, ty) ->
      label, Type_layout_util.is_unit_ty rt ty)
  in
  print_s [%message (results : (string * bool) list)];
  [%expect
    {|
    (results
     ((unit true) (int false) (bool false) (string false) (unit_alias true)
      (int_alias false) (tvar true)))
    |}]
;;

let%expect_test "Ident_kind.parse_decl_path" =
  let cases : (Ident_kind.Decl_path_kind.t * string) list =
    [ Lower, "x"
    ; Lower, ".x"
    ; Lower, "M.x"
    ; Lower, "M.N.x"
    ; Lower, ".M.N.x"
    ; Upper, "C"
    ; Upper, ".C"
    ; Upper, "M.N.C"
    ; Upper, ".M.N.C"
    ; Upper, "Make(Int_s)"
    ; Module, "Make(Int_s)"
    ; Module, ".Make(.Int_s)"
    ; Module, "Outer(Variant).Inner(Atom)"
    ; Module, "F(M#1)"
    ; Module, "F(M#0)"
    ; Module, "F(M#99999999999999999999999)"
    ; Lower, "_"
    ; Lower, ".a.b"
    ; Lower, "M..y"
    ; Lower, " .x"
    ; Lower, "M. x"
    ; Lower, "x "
    ; Lower, "M.(* c *)x"
    ; Lower, "M.let"
    ; Lower, ""
    ; Lower, "."
    ; Lower, "M."
    ; Lower, "NotLower"
    ; Upper, "not_upper"
    ]
  in
  let results =
    List.map cases ~f:(fun (kind, text) ->
      kind, text, Ident_kind.parse_decl_path kind text)
  in
  print_s
    [%message
      (results
       : (Ident_kind.Decl_path_kind.t * string * Syntax.Decl_path.t option) list)];
  [%expect
    {|
    (results
     ((Lower x (x)) (Lower .x (.x)) (Lower M.x (M.x)) (Lower M.N.x (M.N.x))
      (Lower .M.N.x (.M.N.x)) (Upper C (C)) (Upper .C (.C)) (Upper M.N.C (M.N.C))
      (Upper .M.N.C (.M.N.C)) (Upper "Make(Int_s)" ())
      (Module "Make(Int_s)" ("Make(Int_s)"))
      (Module ".Make(.Int_s)" (".Make(.Int_s)"))
      (Module "Outer(Variant).Inner(Atom)" ("Outer(Variant).Inner(Atom)"))
      (Module "F(M#1)" ("F(M#1)")) (Module "F(M#0)" ())
      (Module "F(M#99999999999999999999999)" ()) (Lower _ ()) (Lower .a.b ())
      (Lower M..y ()) (Lower " .x" ()) (Lower "M. x" ()) (Lower "x " ())
      (Lower "M.(* c *)x" ()) (Lower M.let ()) (Lower "" ()) (Lower . ())
      (Lower M. ()) (Lower NotLower ()) (Upper not_upper ())))
    |}]
;;
