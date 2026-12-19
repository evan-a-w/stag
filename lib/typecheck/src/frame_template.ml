open! Import

(* What its implementation's frame is, declared on the first use of the name:
   once its seal is matched. A failed seal's is an error, which is already
   reported. *)
let declare_frame_type (program : Program_env.t) ~owner ~loc frame ~name ~arity =
  let found =
    match Program_env.match_frame_seal program ~viewpoint:owner frame with
    | `Ready -> Frames.find_sealed program.frames frame
    | `Not_ready ->
      (* Its body is checked once the component using it is finished, when the
         seal can be matched. *)
      ignore
        (Program_env.report
           program
           (Typecheck_error.create
              ~loc
              (Internal_error
                 (Error.create_s
                    [%message
                      "a sealed frame's instance checked before its seal can \
                       be matched"
                        (frame : Frame_id.t)])))
         : Error_sink.Reported.t);
      None
  in
  let params, definition =
    match found with
    | Some { witness; owner = _ } -> witness.params, witness.definition
    | None ->
      ( List.init arity ~f:(fun (_ : int) ->
          Type.Var.create (Fresh.id (Type_env.fresh program.type_env)) Generic)
      , Type.error )
  in
  Type_env.declare_compiled_type
    program.type_env
    owner
    ~loc
    { name
    ; params = List.map params ~f:(fun var -> Type.ATy (TVar var))
    ; kind = Alias definition
    }
;;

let create (program : Program_env.t) ~owner ~loc (frame : Frame_id.t) ~arity =
  match frame with
  | Literal _ | Sealed { ability = Opaque; _ } -> None
  | Sealed { ability = Free | Copy; _ } when Module_scope.in_functor_body owner
    ->
    (* Each instance of the functor has its own, of its own code, by matching
       its seal ([Program_env.match_frame_seal]). *)
    None
  | Sealed { ability = (Free | Copy) as ability; _ } ->
    (match Hashtbl.find program.frame_instances frame with
     | Some instances -> Some instances
     | None ->
       let id = Program_env.fresh_synth_id program in
       let owner_path = Module_scope.path owner in
       let frame_name =
         Canonical_name.create owner_path (sprintf "$frame%d" id)
       in
       Type_env.declare_later program.type_env frame_name (fun () ->
         declare_frame_type
           program
           ~owner
           ~loc
           frame
           ~name:frame_name.name
           ~arity);
       let located x = Located.create ~loc x in
       let var i = sprintf "a%d" i in
       let resolved name =
         Syntax.Decl_path.Resolved (Syntax.Decl_name.of_canonical name)
       in
       let frame_ty : Syntax.Type_expr.t =
         located
           (Syntax.Type_expr.Con
              ( located (resolved frame_name)
              , List.init arity ~f:(fun i ->
                  Syntax.Type_expr.Ty
                    (located
                       (Syntax.Type_expr.Var (var i) : Syntax.Type_expr.desc)))
              ))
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
           List.init arity ~f:(fun i ->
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
       let instances =
         { Frames.Sealed.Instances.free = template `Free
         ; copy =
             (match ability with
              | Copy -> Some (template `Copy)
              | Free | Opaque -> None)
         }
       in
       Hashtbl.set program.frame_instances ~key:frame ~data:instances;
       Some instances)
;;

let create_interface
  (program : Program_env.t)
  ~owner
  ~fn_ty
  (frame : Frame_id.t)
  ~arity
  =
  match frame with
  | Literal _ | Sealed { ability = Opaque; _ } -> None
  | Sealed { ability = (Free | Copy) as ability; _ } ->
    (match Hashtbl.find program.frame_instances frame with
     | Some instances -> Some instances
     | None ->
       let id = Program_env.fresh_synth_id program in
       let params =
         List.init arity ~f:(fun (_ : int) ->
           Type.TVar
             (Type.Var.create
                (Fresh.id (Type_env.fresh program.type_env))
                Generic))
       in
       let frame_ty = Type.TFrame { id = frame; args = params } in
       let declare kind =
         let scheme = fn_ty kind frame_ty in
         let name =
           sprintf
             "$frame%d_%s"
             id
             (match kind with
              | `Free -> "free"
              | `Copy -> "copy")
         in
         let { Value_modality.stage; provenance; access } =
           Value_modality.default
         in
         let loc = Module_scope.loc owner in
         Program_env.declare_compiled_val
           program
           owner
           ~in_prelude:false
           { name
           ; mut_ = false
           ; scheme
           ; stage
           ; provenance
           ; access
           ; loc
           ; name_loc = loc
           ; mode_loc = loc
           };
         Module_scope.canonical_name owner name
       in
       let instances =
         { Frames.Sealed.Instances.free = declare `Free
         ; copy =
             (match ability with
              | Copy -> Some (declare `Copy)
              | Free | Opaque -> None)
         }
       in
       Hashtbl.set program.frame_instances ~key:frame ~data:instances;
       Some instances)
;;
