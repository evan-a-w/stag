open! Import
open Syntax

let%expect_test "With_module preserves target.views on Resolved targets" =
  let scope =
    Module_scope.create_root
      ~types:[]
      ~declare:(fun _ _ ~generated_by:_ -> ())
      ~force:(fun _ -> Ok [])
      ~report:ignore
      ()
  in
  let loc = Loc.none in
  let located txt = Located.create ~loc txt in
  let target_mod = Module_path.of_names Program [ "M" ] in
  let view_path = Module_path.of_names Program [ "V" ] in
  let view : Decl_name.View.t = { path = view_path; target = target_mod } in
  let target_decl : Decl_name.t =
    { name = Canonical_name.create (Module_path.of_names Program []) "M"
    ; views = [ view ]
    }
  in
  let sig_a =
    located
      (Module_type.Sig
         [ located
             (Module_type.Item.Module
                ( located "A"
                , located
                    (Module_type.Sig
                       [ located
                           (Module_type.Item.Type
                              { name = located "t"
                              ; params = []
                              ; kind = Abstract
                              ; nonrec_ = false
                              })
                       ]) ))
         ])
  in
  let mty =
    located
      (Module_type.With
         ( sig_a
         , With_module (located "A", located (Decl_path.Resolved target_decl))
         ))
  in
  let errors = ref [] in
  let elaborated =
    Module_scope.elaborate_signature
      scope
      mty
      ~self:(Module_path.of_names Program [ "Out" ])
      ~report:(fun err -> errors := err :: !errors)
  in
  let rec print_aliases (mty : Module_type.t) =
    match mty.txt with
    | Sig items ->
      List.iter items ~f:(fun item ->
        match item.txt with
        | Type
            { name
            ; kind = Alias { txt = Con ({ txt = Resolved decl; _ }, _); _ }
            ; _
            } -> print_s [%message (name.txt : string) (decl : Decl_name.t)]
        | Module (_, sub) -> print_aliases sub
        | _ -> ())
    | Functor (_, res) -> print_aliases res
    | With (inner, _) -> print_aliases inner
    | Path _ -> ()
  in
  print_s [%message "" ~errors:(List.length !errors : int)];
  print_aliases elaborated.mty;
  [%expect {|
    (errors 0)
    ((name.txt t) (decl (M.t V)))
    |}]
;;
