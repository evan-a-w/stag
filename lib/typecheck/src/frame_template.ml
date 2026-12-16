open! Import

let create
  (program : Program_env.t)
  ~owner
  ~loc
  (witness : Frame_witness.t)
  (ability : Frame_ability.t)
  =
  match ability with
  | Opaque -> None
  | (Free | Copy) when Module_scope.in_functor_body owner ->
    (* Each instance of the functor has its own, of its own code, by matching
       its seal ([Program_env.match_frame_seal]). *)
    None
  | Free | Copy ->
    let id = Program_env.fresh_synth_id program in
    let owner_path = Module_scope.path owner in
    let frame_name = Canonical_name.create owner_path (sprintf "$frame%d" id) in
    Type_env.declare_compiled_type
      program.type_env
      owner
      ~loc
      { name = frame_name.name
      ; params = List.map witness.params ~f:(fun var -> Type.ATy (TVar var))
      ; kind = Alias witness.definition
      };
    let located x = Located.create ~loc x in
    let var i = sprintf "a%d" i in
    let resolved name =
      Syntax.Decl_path.Resolved (Syntax.Decl_name.of_canonical name)
    in
    let frame_ty : Syntax.Type_expr.t =
      located
        (Syntax.Type_expr.Con
           ( located (resolved frame_name)
           , List.mapi witness.params ~f:(fun i _ ->
               Syntax.Type_expr.Ty
                 (located
                    (Syntax.Type_expr.Var (var i) : Syntax.Type_expr.desc))) ))
    in
    let template (kind : [ `Free | `Copy ]) =
      let sig_name, fn_name, mode =
        match kind with
        | `Free ->
          ( Prelude_name.free
          , Prelude_name.free_value
          , Some (located (Syntax.Mode_expr.Atoms [ Local ])) )
        | `Copy -> Prelude_name.copy, Prelude_name.copy_value, None
      in
      let implicit_params =
        List.mapi witness.params ~f:(fun i _ ->
          ( located (sprintf "A%d" i)
          , located
              (Syntax.Module_type.With
                 ( located (Syntax.Module_type.Path (resolved sig_name))
                 , With_type
                     ( []
                     , { name = located "t"
                       ; params = []
                       ; kind =
                           Alias
                             (located
                                (Syntax.Type_expr.Var (var i)
                                 : Syntax.Type_expr.desc))
                       ; nonrec_ = false
                       } ) )) ))
      in
      let x = located "x" in
      let name =
        Canonical_name.create
          owner_path
          (sprintf
             "%s_%s"
             frame_name.name
             (match kind with
              | `Free -> "free"
              | `Copy -> "copy"))
      in
      let tl =
        Toplevel_binding.create
          ~implicit_params
          ~of_module_code:false
          ~ident:(Program_env.fresh_toplevel_ident program name)
          ~module_:owner
          ~kind:
            (Function
               (Nonempty_list.singleton
                  ( Syntax.Binder.Name x
                  , { Syntax.Annot.ty = Some frame_ty; mode } )))
          ~annot:None
          ~mode:None
          ~declared:false
          ~loc
          ~name_loc:loc
          ~expr:
            (located
               (Syntax.Expr.App
                  ( located
                      (Syntax.Expr.Var (resolved fn_name, Syntax.Annot.none))
                  , located
                      (Syntax.Expr.Var
                         ( Syntax.Decl_path.Path [ Name x.txt ]
                         , Syntax.Annot.none )) )))
          ~export:None
          ~generated:None
          ()
      in
      Program_env.add_toplevel program tl;
      name
    in
    Some
      { Frames.Sealed.Instances.free = template `Free
      ; copy =
          (match ability with
           | Copy -> Some (template `Copy)
           | Free | Opaque -> None)
      }
;;
