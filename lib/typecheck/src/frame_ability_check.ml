open! Import

let holds fresh (program : Program_env.t) ~viewpoint ~rank ~loc frame kind =
  let frame = Scheme.instantiate fresh ~rank frame in
  let sig_name, named_sigs =
    match kind with
    | `Copy ->
      ( Prelude_name.copy
      , Canonical_name.Set.of_list [ Prelude_name.copy; Prelude_name.free ] )
    | `Free -> Prelude_name.free, Canonical_name.Set.singleton Prelude_name.free
  in
  let ctx : Implicit_resolve.Context.t =
    { fresh
    ; program
    ; viewpoint
    ; local_implicits = []
    ; find_local_module_by_path = (fun _ -> None)
    ; rank
    ; fallback =
        Implicit_synth.create_fallback
          ~assumed:
            (Int.Map.of_alist_exn
               (List.mapi (Type.ty_vars frame) ~f:(fun index var ->
                  var.id, index)))
          ()
    }
  in
  Implicit_resolve.resolve
    ctx
    { param_name = "frame"
    ; sig_name = Some sig_name
    ; named_sigs
    ; targets = [ "t", frame ]
    ; loc
    }
  |> Result.map ~f:ignore
;;

let ability fresh program ~viewpoint frame : Frame_ability.t =
  let holds kind =
    Result.is_ok
      (holds fresh program ~viewpoint ~rank:1 ~loc:Loc.none frame kind)
  in
  if holds `Copy then Copy else if holds `Free then Free else Opaque
;;
