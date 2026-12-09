open! Import
open Type
module Type_key = Stag_types.Type_key
module Entry_modes = Stag_types.Entry_modes

let global = Mode.Const.min
let local = { Mode.Const.min with locality = Local }
let side const = Arrow_modes.Side.Fixed const

let arrow ?(arg = global) ?(res = global) a b =
  TArrow (a, b, { arg = side arg; res = side res; curry = side global })
;;

let generic id = TVar (Var.create id Generic)

let code_with entries =
  let context =
    List.fold_right entries ~init:REmpty ~f:(fun (label, mode, ty) rest ->
      RExtend
        ( label
        , Present
        , Absent
        , Some (Entry_modes.create ~read:(side mode) ~write:(side mode))
        , ty
        , rest ))
  in
  TCode { inner = Type.int; context; mode = side global }
;;

let show_equal name a b =
  let a = Type_key.Moded.of_ty a in
  let b = Type_key.Moded.of_ty b in
  print_s
    [%message
      name
        ~equal:(Type_key.Moded.equal a b : bool)
        ~closed:
          ((Type_key.Moded.is_closed a, Type_key.Moded.is_closed b)
           : bool * bool)]
;;

let%expect_test "keys distinguish modes and are alpha-equivalent" =
  show_equal
    "renamed generic variables"
    (arrow (generic 1) (generic 1))
    (arrow (generic 2) (generic 2));
  show_equal
    "different sharing"
    (arrow (generic 1) (generic 1))
    (arrow (generic 2) (generic 3));
  show_equal
    "arrow argument modes"
    (arrow ~arg:local Type.int Type.int)
    (arrow Type.int Type.int);
  show_equal
    "arrow result modes"
    (arrow ~res:local Type.int Type.int)
    (arrow Type.int Type.int);
  show_equal
    "context entry modes"
    (code_with [ "x", local, Type.int ])
    (code_with [ "x", global, Type.int ]);
  show_equal
    "context in another order"
    (code_with [ "x", local, Type.int; "y", global, Type.string ])
    (code_with [ "y", global, Type.string; "x", local, Type.int ]);
  show_equal
    "context modes swapped between entries"
    (code_with [ "x", local, Type.int; "y", global, Type.int ])
    (code_with [ "y", local, Type.int; "x", global, Type.int ]);
  [%expect
    {|
    ("renamed generic variables" (equal true) (closed (true true)))
    ("different sharing" (equal false) (closed (true true)))
    ("arrow argument modes" (equal false) (closed (true true)))
    ("arrow result modes" (equal false) (closed (true true)))
    ("context entry modes" (equal false) (closed (true true)))
    ("context in another order" (equal true) (closed (true true)))
    ("context modes swapped between entries" (equal false) (closed (true true)))
    |}]
;;

let%expect_test "an abbreviation's expansion's modes count" =
  let name = Canonical_name.create (Module_path.of_names Program [ "M" ]) "f" in
  let abbrev id target =
    TVar (Var.abbreviation id { name; args = [] } ~target)
  in
  show_equal
    "same expansion"
    (abbrev 1 (arrow Type.int Type.int))
    (abbrev 2 (arrow Type.int Type.int));
  show_equal
    "expansions at other modes"
    (abbrev 1 (arrow ~arg:local Type.int Type.int))
    (abbrev 2 (arrow Type.int Type.int));
  [%expect
    {|
    ("same expansion" (equal true) (closed (true true)))
    ("expansions at other modes" (equal false) (closed (true true)))
    |}]
;;

let%expect_test "only types without mode or unbound variables are closed" =
  let ids = Mode.Id_source.create () in
  let var = Mode.Var.create ids ~rank:1 in
  let with_var =
    TArrow
      ( Type.int
      , Type.int
      , { arg = Var var; res = side global; curry = side global } )
  in
  let fixed = arrow ~arg:local Type.int Type.int in
  let show name key =
    print_s [%message name ~closed:(Type_key.Moded.is_closed key : bool)]
  in
  show "mode variable" (Type_key.Moded.of_ty with_var);
  show
    "unbound type variable"
    (Type_key.Moded.of_ty (TVar (Var.create 1 (Unbound 1))));
  let fixed_key =
    Type_key.Moded.of_ty with_var ~fix:(fun v ->
      Option.some_if (Mode.Var.id v = Mode.Var.id var) local)
  in
  show "mode variable fixed" fixed_key;
  print_s
    [%message
      "fixed as written"
        ~equal:
          (Type_key.Moded.equal fixed_key (Type_key.Moded.of_ty fixed) : bool)];
  [%expect
    {|
    ("mode variable" (closed false))
    ("unbound type variable" (closed false))
    ("mode variable fixed" (closed true))
    ("fixed as written" (equal true))
    |}]
;;

(* A generic variable's constraints are part of what its type means, so they are
   part of its key. *)

let generic_row ?(in_record = false) id ~bounds =
  let var = Var.create id Generic in
  Var.set_bounds var bounds;
  if in_record then Var.mark_in_record var;
  var
;;

let generic_presence id ~bounds =
  let var = Var.create id Generic in
  Var.set_bounds var bounds;
  var
;;

let record_of id row = TRecord { id; row }

let bound ?(shadowed = String.Set.empty) ?(locks = []) ?viewpoint row =
  { row; shadowed; locks; loc = Loc.none; viewpoint }
;;

let field ?(presence = Present) label ty rest =
  RExtend (label, presence, Absent, None, ty, rest)
;;

let%expect_test "keys distinguish generic variables' constraints" =
  let open_record ?in_record ~bounds () =
    record_of 1 (field "x" Type.int (RVar (generic_row ?in_record 10 ~bounds)))
  in
  let upper = field "x" Type.int (field "y" Type.int REmpty) in
  show_equal
    "same row bound"
    (open_record ~bounds:[ bound upper ] ())
    (open_record ~bounds:[ bound upper ] ());
  show_equal
    "row bound or none"
    (open_record ~bounds:[ bound upper ] ())
    (open_record ~bounds:[] ());
  show_equal
    "row bounds with other entries"
    (open_record ~bounds:[ bound upper ] ())
    (open_record ~bounds:[ bound (field "x" Type.int REmpty) ] ());
  show_equal
    "row bounds with other shadowed labels"
    (open_record
       ~bounds:[ bound ~shadowed:(String.Set.singleton "y") upper ]
       ())
    (open_record ~bounds:[ bound upper ] ());
  show_equal
    "row bounds across other locks"
    (open_record ~bounds:[ bound ~locks:[ Region ] upper ] ())
    (open_record ~bounds:[ bound upper ] ());
  show_equal
    "row bounds at other viewpoints"
    (open_record
       ~bounds:[ bound ~viewpoint:(Module_path.of_names Program [ "M" ]) upper ]
       ())
    (open_record ~bounds:[ bound upper ] ());
  show_equal
    "row bounds at other locations"
    (open_record
       ~bounds:
         [ { (bound upper) with
             loc =
               Loc.create
                 ~file:"a.stag"
                 ~start:#{ Loc.Pos.line = 1; col = 0; offset = 0 }
                 ~stop:#{ Loc.Pos.line = 1; col = 1; offset = 1 }
           }
         ]
       ())
    (open_record ~bounds:[ bound upper ] ());
  show_equal
    "in a record or not"
    (open_record ~in_record:true ~bounds:[] ())
    (open_record ~bounds:[] ());
  let with_presence bounds =
    record_of
      1
      (field ~presence:(PVar (generic_presence 20 ~bounds)) "x" Type.int REmpty)
  in
  show_equal
    "presence at most present"
    (with_presence [ At_most Present ])
    (with_presence []);
  show_equal
    "presence at most present or absent"
    (with_presence [ At_most Present ])
    (with_presence [ At_most Absent ]);
  show_equal
    "presence at least or at most"
    (with_presence [ At_least Present ])
    (with_presence [ At_most Present ]);
  show_equal
    "presence equating other types if present"
    (with_presence [ If_present (Type.int, Type.int) ])
    (with_presence [ If_present (Type.int, Type.string) ]);
  let assign ty =
    If_assigned
      { name = "x"
      ; ty
      ; outer = side global
      ; inner = side global
      ; locks = []
      ; loc = Loc.none
      ; viewpoint = None
      }
  in
  show_equal
    "presence with other assignment constraints"
    (with_presence [ assign Type.int ])
    (with_presence [ assign Type.string ]);
  [%expect
    {|
    ("same row bound" (equal true) (closed (true true)))
    ("row bound or none" (equal false) (closed (true true)))
    ("row bounds with other entries" (equal false) (closed (true true)))
    ("row bounds with other shadowed labels" (equal false) (closed (true true)))
    ("row bounds across other locks" (equal false) (closed (true true)))
    ("row bounds at other viewpoints" (equal false) (closed (true true)))
    ("row bounds at other locations" (equal true) (closed (true true)))
    ("in a record or not" (equal false) (closed (true true)))
    ("presence at most present" (equal false) (closed (true true)))
    ("presence at most present or absent" (equal false) (closed (true true)))
    ("presence at least or at most" (equal false) (closed (true true)))
    ("presence equating other types if present" (equal false)
     (closed (true true)))
    ("presence with other assignment constraints" (equal false)
     (closed (true true)))
    |}]
;;

let%expect_test "keys distinguish kept constraints, which make keys not closed" =
  let with_kept kept =
    let var = Var.create 10 Generic in
    Var.set_kept var kept;
    record_of 1 (field "x" Type.int (RVar var))
  in
  let lower = Var.create 30 (Unbound 1) in
  show_equal
    "kept row bound"
    (with_kept [ Row_bound { id = 0; lower; bound = bound REmpty } ])
    (with_kept []);
  [%expect {| ("kept row bound" (equal false) (closed (false true))) |}]
;;

let%expect_test "records are keyed by their structure, not their ids" =
  show_equal
    "same record at other ids"
    (record_of 1 (field "x" Type.int REmpty))
    (record_of 2 (field "x" Type.int REmpty));
  [%expect {| ("same record at other ids" (equal true) (closed (true true))) |}]
;;

let%expect_test "mode variables in constraints, which fixing leaves, make keys \
                 not closed"
  =
  let ids = Mode.Id_source.create () in
  let mode_var = Mode.Var.create ids ~rank:1 in
  let open_record bounds =
    record_of 1 (field "x" Type.int (RVar (generic_row 10 ~bounds)))
  in
  let key =
    Type_key.Moded.of_ty
      (open_record [ bound ~locks:[ Closure mode_var ] REmpty ])
      ~fix:(fun _ -> Some global)
  in
  print_s
    [%message "closure lock" ~closed:(Type_key.Moded.is_closed key : bool)];
  [%expect {| ("closure lock" (closed false)) |}]
;;

let%expect_test "a generic variable in the bounds of one outside the type \
                 makes its key not closed"
  =
  let in_type = generic_presence 20 ~bounds:[] in
  let with_field_bounded_by bounding =
    let var = generic_presence 21 ~bounds:[] in
    Var.set_in_bounds_of var [ Presence_var bounding ];
    record_of
      1
      (field
         ~presence:(PVar var)
         "x"
         Type.int
         (field ~presence:(PVar in_type) "y" Type.int REmpty))
  in
  let show name ty =
    print_s
      [%message
        name ~closed:(Type_key.Moded.is_closed (Type_key.Moded.of_ty ty) : bool)]
  in
  show "bounded by a variable of the type" (with_field_bounded_by in_type);
  show
    "bounded by a generic variable outside it"
    (with_field_bounded_by (generic_presence 30 ~bounds:[]));
  show
    "bounded by an unbound variable outside it"
    (with_field_bounded_by (Var.create 31 (Unbound 1)));
  show
    "bounded by a variable since bound"
    (with_field_bounded_by (Var.create 32 (Link Present)));
  show
    "bounded by a variable since linked to one outside it"
    (with_field_bounded_by
       (Var.create 33 (Link (PVar (generic_presence 34 ~bounds:[])))));
  show
    "bounded by a variable since linked to one of the type"
    (with_field_bounded_by (Var.create 35 (Link (PVar in_type))));
  [%expect
    {|
    ("bounded by a variable of the type" (closed true))
    ("bounded by a generic variable outside it" (closed false))
    ("bounded by an unbound variable outside it" (closed false))
    ("bounded by a variable since bound" (closed true))
    ("bounded by a variable since linked to one outside it" (closed false))
    ("bounded by a variable since linked to one of the type" (closed true))
    |}]
;;

let%expect_test "a row variable bounding one of the type, since linked to a \
                 row, is outside it if the row's tail is"
  =
  let in_type = generic_row 40 ~bounds:[] in
  let with_field_bounded_by_row_ending_in tail =
    let bounding = Var.create 41 (Link (field "z" Type.int tail)) in
    let var = generic_presence 42 ~bounds:[] in
    Var.set_in_bounds_of var [ Row_var bounding ];
    record_of 1 (field ~presence:(PVar var) "x" Type.int (RVar in_type))
  in
  let show name tail =
    print_s
      [%message
        name
          ~closed:
            (Type_key.Moded.is_closed
               (Type_key.Moded.of_ty (with_field_bounded_by_row_ending_in tail))
             : bool)]
  in
  show "ending in the type's row variable" (RVar in_type);
  show "ending in a variable outside it" (RVar (generic_row 43 ~bounds:[]));
  show "ending in no variable" REmpty;
  [%expect
    {|
    ("ending in the type's row variable" (closed true))
    ("ending in a variable outside it" (closed false))
    ("ending in no variable" (closed true))
    |}]
;;
