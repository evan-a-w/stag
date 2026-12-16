open! Import

(* The functor's path an instance's path is the instance of: [F] of [P.F(M)]. *)
let functor_path (instance : Module_path.t) =
  match Module_path.split_last instance with
  | Some (parent, Apply (functor_, _)) ->
    Some (Module_path.child parent functor_)
  | Some (_, (Name _ | Struct_arg _)) | None -> None
;;

let record fresh (program : Program_env.t) =
  let recorded = ref false in
  let sealed = Frames.sealed program.frames in
  Hashtbl.iteri
    program.functor_instances
    ~f:(fun ~key:instance ~data:viewpoint ->
      Option.iter (functor_path instance) ~f:(fun functor_ ->
        let substitution = [ functor_, instance ] in
        List.iter sealed ~f:(fun (id, { witness; owner; instances = _ }) ->
          match id with
          | Literal _ -> ()
          | Sealed ({ value; _ } as sealed) ->
            if Module_path.is_prefix value.module_ ~prefix:functor_
            then (
              let id : Frame_id.t =
                Sealed
                  { sealed with
                    value =
                      Canonical_name.create
                        (Module_path.substitute value.module_ substitution)
                        value.name
                  }
              in
              if Option.is_none (Frames.find_sealed program.frames id)
              then (
                recorded := true;
                let witness =
                  { witness with
                    definition =
                      Compiled_sig.substitute_paths_ty
                        fresh
                        substitution
                        witness.definition
                  }
                in
                let owner = Module_path.substitute owner substitution in
                Frames.record_sealed
                  program.frames
                  id
                  { witness
                  ; owner
                  ; instances =
                      Option.bind
                        (Module_scope.at_path viewpoint owner)
                        ~f:(fun owner ->
                          Frame_template.create
                            program
                            ~owner
                            ~loc:(Module_scope.loc owner)
                            witness
                            sealed.ability)
                  })))));
  !recorded
;;
