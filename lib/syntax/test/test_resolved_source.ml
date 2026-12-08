open! Import
module Canonical_name = Stag_types.Canonical_name
module Module_path = Stag_types.Module_path

let show ?(root_modules = []) module_ name =
  let name = Canonical_name.create module_ name in
  print_s
    [%message
      ""
        ~_:(name : Canonical_name.t)
        ~public:(Canonical_name.public name : Canonical_name.t)
        ~source:
          (Syntax.Decl_path.resolved_source
             ~root_modules:(String.Set.of_list root_modules)
             name
           : string)]
;;

let%expect_test "a resolved declaration's source, from the root scope" =
  let prelude = Module_path.of_names Prelude in
  let program = Module_path.of_names Program in
  show (program [ "M" ]) "x";
  show (program []) "x";
  show (prelude [ "Core"; "List" ]) "map";
  show (prelude []) "int";
  (* Prims are named without their [Prim] module. *)
  show (prelude [ "Prim"; "String" ]) "length";
  show (program [ "Prim"; "String" ]) "length";
  (* Named by nothing when the program's root modules shadow the prelude's. *)
  show ~root_modules:[ "Core" ] (prelude [ "Core"; "List" ]) "map";
  show ~root_modules:[ "String" ] (prelude [ "Prim"; "String" ]) "length";
  show (prelude [ "Intrinsic" ]) "f";
  (* An instance is shadowed by its functor's name. *)
  let instance =
    Module_path.prelude
      [ Apply (Name "Make", [ prelude [ "Core"; "Int" ] ]); Name "Inner" ]
  in
  show instance "t";
  show ~root_modules:[ "Make" ] instance "t";
  (* Or by a functor argument's, or a module no source names. *)
  show ~root_modules:[ "Core" ] instance "t";
  show (Module_path.prelude [ Struct_arg ("M", 0) ]) "t";
  [%expect
    {|
    (M.x (public M.x) (source .M.x))
    (x (public x) (source .x))
    (prelude.Core.List.map (public prelude.Core.List.map)
     (source .Core.List.map))
    (prelude.int (public prelude.int) (source .int))
    (prelude.Prim.String.length (public prelude.String.length)
     (source .String.length))
    (Prim.String.length (public Prim.String.length) (source .Prim.String.length))
    (prelude.Core.List.map (public prelude.Core.List.map)
     (source <prelude.Core.List.map>))
    (prelude.Prim.String.length (public prelude.String.length)
     (source <prelude.String.length>))
    (prelude.Intrinsic.f (public prelude.Intrinsic.f)
     (source <prelude.Intrinsic.f>))
    ("prelude.Make(prelude.Core.Int).Inner.t"
     (public "prelude.Make(prelude.Core.Int).Inner.t")
     (source ".Make(.Core.Int).Inner.t"))
    ("prelude.Make(prelude.Core.Int).Inner.t"
     (public "prelude.Make(prelude.Core.Int).Inner.t")
     (source "<prelude.Make(prelude.Core.Int).Inner.t>"))
    ("prelude.Make(prelude.Core.Int).Inner.t"
     (public "prelude.Make(prelude.Core.Int).Inner.t")
     (source "<prelude.Make(prelude.Core.Int).Inner.t>"))
    (prelude.M#1.t (public prelude.M#1.t) (source <prelude.M#1.t>))
    |}]
;;
