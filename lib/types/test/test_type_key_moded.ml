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
