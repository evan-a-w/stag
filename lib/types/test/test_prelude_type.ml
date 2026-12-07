open! Import

let%expect_test "Prelude_type round-trip and ref classification" =
  let entries =
    List.map Prelude_type.all ~f:(fun t ->
      let canonical = Prelude_type.canonical_name t in
      let name = Prelude_type.name t in
      let found = Prelude_type.find name in
      let is_ref = Prelude_type.is_ref t in
      let is_ref_name = Prelude_type.is_ref_name name in
      [%message
        ""
          (t : Prelude_type.t)
          (name : string)
          ~canonical_eq:
            (String.equal (Canonical_name.to_string canonical) name : bool)
          ~round_trip:(Option.equal Prelude_type.equal found (Some t) : bool)
          (is_ref : bool)
          ~is_ref_agree:(Bool.equal is_ref is_ref_name : bool)])
  in
  let stag_type_agree =
    String.equal (Prelude_type.name Stag_type) Type.stag_type_name
  in
  let unknown = Prelude_type.find "prelude.Unknown.t" in
  print_s
    [%message
      (entries : Sexp.t list)
        (stag_type_agree : bool)
        (unknown : Prelude_type.t option)];
  [%expect
    {|
    ((entries
      (((t Stag_type) (name prelude.Stag.Type.t) (canonical_eq true)
        (round_trip true) (is_ref false) (is_ref_agree true))
       ((t Type_ref) (name prelude.Stag.Type_ref.t) (canonical_eq true)
        (round_trip true) (is_ref true) (is_ref_agree true))
       ((t Constructor_ref) (name prelude.Stag.Constructor_ref.t)
        (canonical_eq true) (round_trip true) (is_ref true) (is_ref_agree true))
       ((t Field_ref) (name prelude.Stag.Field_ref.t) (canonical_eq true)
        (round_trip true) (is_ref true) (is_ref_agree true))
       ((t Value_ref) (name prelude.Stag.Value_ref.t) (canonical_eq true)
        (round_trip true) (is_ref true) (is_ref_agree true))
       ((t Sealed_expr) (name prelude.Stag.Sealed_expr.t) (canonical_eq true)
        (round_trip true) (is_ref false) (is_ref_agree true))
       ((t List) (name prelude.list) (canonical_eq true) (round_trip true)
        (is_ref false) (is_ref_agree true))
       ((t Option) (name prelude.option) (canonical_eq true) (round_trip true)
        (is_ref false) (is_ref_agree true))))
     (stag_type_agree true) (unknown ()))
    |}]
;;

let%expect_test "Prelude_type.Constructor round-trip" =
  let entries =
    List.map Prelude_type.Constructor.all ~f:(fun ctor ->
      let name = Prelude_type.Constructor.name ctor in
      let found = Prelude_type.Constructor.find name in
      [%message
        ""
          (ctor : Prelude_type.Constructor.t)
          (name : string)
          ~round_trip:
            (Option.equal Prelude_type.Constructor.equal found (Some ctor)
             : bool)])
  in
  let unknown = Prelude_type.Constructor.find "prelude.Other" in
  print_s
    [%message
      (entries : Sexp.t list) (unknown : Prelude_type.Constructor.t option)];
  [%expect
    {|
    ((entries
      (((ctor Nil) (name prelude.Nil) (round_trip true))
       ((ctor Cons) (name prelude.Cons) (round_trip true))
       ((ctor None_) (name prelude.None) (round_trip true))
       ((ctor Some_) (name prelude.Some) (round_trip true))))
     (unknown ()))
    |}]
;;

let%expect_test "Builtin_type.find_kind round-trip" =
  let results =
    List.map Builtin_type.all ~f:(fun b ->
      let found = Builtin_type.find_kind b.name in
      b.name, Option.equal Builtin_type.Kind.equal found (Some b.kind))
  in
  print_s [%message (results : (string * bool) list)];
  [%expect
    {|
    (results
     ((int true) (bool true) (char true) (unit true) (string true) (exn true)
      (<error> true) (ptr true) (array true) (prelude.box true)
      (prelude.offset true) (prelude.Unsafe.Raw_ptr.t true)))
    |}]
;;
