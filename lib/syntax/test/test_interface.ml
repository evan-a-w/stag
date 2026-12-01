open! Import

let parse source =
  match Parser.interface ~file:"t.stagi" source with
  | Ok interface ->
    List.iter interface ~f:(function
      | Item item ->
        print_s
          [%sexp (Interface.declared_name item : Item_namespace.Name.t option)]
      | Generated { name; items; loc } ->
        print_s
          [%message
            "generated"
              ~name:(Option.map name ~f:(fun name -> name.txt) : string option)
              ~items:
                (List.filter_map items ~f:Interface.declared_name
                 : Item_namespace.Name.t list)
              (Loc.to_string loc)])
  | Error error -> print_endline (Parser.Error.to_string error)
;;

let%expect_test "interfaces" =
  parse
    {|type t
val mut x : int
exception E of t
module M : sig val y : int end
module N = M
module type S = sig end
[%%generated
  val a : int
  type u
]
[%%generated M2
  module M2 : sig end
]
[%%generated]
|};
  [%expect
    {|
    ((Type t))
    ((Value x))
    ((Exception E))
    ((Module M))
    ((Module N))
    ((Module_type S))
    (generated (name ()) (items ((Value a) (Type u))) t.stagi:7:0-10:1)
    (generated (name (M2)) (items ((Module M2))) t.stagi:11:0-13:1)
    (generated (name ()) (items ()) t.stagi:14:0-13)
    |}];
  parse "[%%generated\n  val a : int\n";
  [%expect
    {| t.stagi:3:0-0: expected `]` to close this `[%%generated` (opened at 1:0), found end of file |}];
  parse "let x = 1";
  [%expect {| t.stagi:1:0-3: expected a signature item, found `let` |}];
  print_endline
    (Interface.print_generated
       ~name:(Some "M")
       ~lines:[ "module M : sig"; ""; "end" ]);
  [%expect {|
    [%%generated M
      module M : sig

      end
    ]
    |}]
;;
