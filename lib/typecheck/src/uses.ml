open! Import

let instance (toplevel : Toplevel_binding.t) ~scheme ~instantiate ~on_use =
  let ty = instantiate scheme in
  (match toplevel.state with
   | Done { awaiting = Some awaiting; _ } ->
     List.iter awaiting.uses ~f:(fun (use : Quoted_use.t) ->
       on_use use ~ty:(instantiate use.ty))
   | Done { awaiting = None; _ } | Unchecked | In_progress _ -> ());
  ty
;;

let of_code (program : Program_env.t) (scc : Scc_frame.t) =
  Local_uses.create
    ~rank:(Scc_frame.use_rank scc)
    ~dispatch:(fun (use : Quoted_use.t) ->
      match scc.kind with
      | Toplevel -> Scc_frame.add_quoting scc use
      | Code _ ->
        Toplevel_binding.add_pending_use
          (Program_env.toplevel_of_ident program use.awaited)
          use)
;;

let code_checked t (scope : Scope.t) =
  List.iter
    (Local_uses.take_generalized scope.uses)
    ~f:(fun ({ Local_uses.Generalized.scheme; templates } as generalized) ->
      (match scope.scc.kind with
       | Toplevel -> Scc_frame.add_reopened scope.scc generalized
       | Code _ -> ());
      match
        Scheme.reopen
          t
          ~rank:(Scc_frame.use_rank scope.scc)
          (scheme
           :: List.map
                (Nonempty_list.to_list templates)
                ~f:(fun (use : Quoted_use.t) -> use.ty))
      with
      | Ok () -> ()
      | Error error ->
        (* Each instance is wrong as its template is. *)
        let reported =
          Program_env.report_use
            scope.program
            (Nonempty_list.hd templates)
            error
        in
        Nonempty_list.iter templates ~f:(fun use ->
          Quoted_use.fail use reported))
;;

let quoted_use t (scope : Scope.t) (toplevel : Toplevel_binding.t) ~loc =
  let ty = Scope.join_ty t scope in
  Local_uses.add
    scope.uses
    (Quoted_use.create
       ~awaited:toplevel.ident
       ~ty
       ~loc
       ~reporter:(Scope.reporter scope));
  ty
;;

let instantiate_entry t (scope : Scope.t) (entry : Env.Entry.t) ~loc =
  let instantiate = Scope.instantiate ~at:loc t scope in
  match entry.binder with
  | Local ident ->
    let ty = instantiate entry.scheme in
    List.iter (Local_uses.templates scope.uses ident) ~f:(fun use ->
      Local_uses.add
        scope.uses
        (Quoted_use.local_instance
           use
           ~ty:(instantiate use.ty)
           ~loc
           ~reporter:(Scope.reporter scope)));
    ty
  | Toplevel ident ->
    if entry.sealed
    then instantiate entry.scheme
    else
      instance
        (Program_env.toplevel_of_ident scope.program ident)
        ~scheme:entry.scheme
        ~instantiate
        ~on_use:(fun use ~ty ->
          Local_uses.add
            scope.uses
            (Quoted_use.instance
               use
               ~toplevel:ident.name
               ~ty
               ~loc
               ~via:[]
               ~reporter:(Scope.reporter scope)))
;;

let use_entry
  ?(by_symbol = false)
  ?embedding
  (scope : Scope.t)
  ~at
  (entry : Env.Entry.t)
  ~name
  ~loc
  =
  Mode_rules.use
    ?embedding
    (Scope.modes scope)
    at
    entry
    ~locks:scope.locks
    ~by_symbol
    ~toplevel:
      (match entry.binder with
       | Toplevel _ -> true
       | Local _ -> false)
    ~name
    ~loc
;;

let field_modality (scope : Scope.t) field ~record =
  Type_env.field_modality
    scope.program.type_env
    (Typed.Field_ref.name field)
    ~record
;;

let use_free (scope : Scope.t) ~at ~why ~loc =
  Mode_rules.use_free (Scope.modes scope) at ~locks:scope.locks ~loc ~why
;;

let use_free_entry (scope : Scope.t) ~at ~entry_mode ~ty ~name ~loc =
  Mode_rules.use_free_entry
    (Scope.modes scope)
    at
    ~entry_mode
    ~ty
    ~locks:scope.locks
    ~name
    ~loc
;;

let generalizes (scope : Scope.t) mode ~is_function ~loc =
  is_function
  || (* Raising parameters only raises the stage, so a mode already above
        [const] needn't be searched, through all the lets it comes from. *)
  (Mode.Stage.le (Mode.Var.lower mode).stage Const
   && Mode.Stage.le (Scope.known_stage scope ~bounds:Live mode) Const
   && Mode_rules.const (Scope.modes scope) mode ~loc ~why:"it is generalized")
;;

(* Whether a local of an earlier level may be embedded, if that isn't known yet:
   it is decided once it is, whatever the order those are found in, by the
   bounds of the parameters when it is embedded. Only then is it required to be
   [portable], as embedding it requires: were it not embeddable, that would only
   add errors. *)
let embedding (scope : Scope.t) (entry : Env.Entry.t) ~name ~loc =
  if not scope.check_modes
  then None
  else (
    match entry.binder with
    | Local _
      when entry.level < scope.level
           && not (Program_env.is_mutable scope.program entry.binder) ->
      let known_stage = Scope.known_stage scope ~bounds:Snapshot in
      let embeddable finality =
        Scope.embeddable
          scope
          entry.scheme
          (entry.mode :> Mode.Var.t)
          ~known_stage
          ~finality
      in
      (match embeddable Provisional with
       | `Yes | `No -> None
       | `Wait ->
         Some
           (fun require ->
             Var_layout.wait
               (Type_env.layouts scope.program.type_env)
               (fun finality ->
                  match embeddable finality with
                  | `Yes ->
                    require ();
                    true
                  | `Wait -> false
                  | `No ->
                    ignore
                      (Scope.report
                         scope
                         (Typecheck_error.create
                            ~loc
                            (Not_embeddable { name; why = Unknown }))
                       : Error_sink.Reported.t);
                    true)))
    | Local _ | Toplevel _ -> None)
;;

let resolution_type ?shown t (scope : Scope.t) ~at ~name:label ~loc
  : Resolution.t -> _
  =
  let name = Option.value shown ~default:(Value_name.to_string label) in
  function
  | Local entry ->
    let embedding = embedding scope entry ~name ~loc in
    use_entry ?embedding scope ~at entry ~name ~loc;
    Ok (instantiate_entry t scope entry ~loc, Typed.Var_ref.Bound entry.binder)
  | Outside_quote { usable = Some entry; _ } ->
    let embedding = embedding scope entry ~name ~loc in
    use_entry ?embedding scope ~at entry ~name ~loc;
    Ok (instantiate_entry t scope entry ~loc, Persistent entry.binder)
  | By_symbol entry ->
    use_entry scope ~at entry ~name ~loc ~by_symbol:true;
    let ident =
      match entry.binder with
      | Toplevel ident -> ident
      | Local _ -> raise_s [%message "By_symbol on a local binder" name]
    in
    Ok (instantiate_entry t scope entry ~loc, Typed.Var_ref.By_symbol ident)
  | Outside_quote { quote; usable = None; unusable } ->
    (* Only a local bound in another quote of this level: a toplevel is referred
       to by symbol. *)
    let%map.Result ty, (entry_modes : Entry_modes.t) =
      Unify.present_entry
        t
        ~row:quote.context
        ~name:label
        ~rank:quote.outside.rank
      |> Typecheck_error.lift ~loc
    in
    let entry_mode =
      Arrow_modes.Side.to_var
        (Fresh.modes t)
        ~rank:quote.outside.rank
        entry_modes.read
    in
    use_free_entry scope ~at ~entry_mode ~ty ~name ~loc;
    Option.iter unusable ~f:(fun entry ->
      Unusable_in_quotes.record
        ~entry:ty
        ~name:label
        { loc; var_level = entry.level; used_at = scope.level });
    ty, Typed.Var_ref.Free label
  | Unusable kind -> Typecheck_error.error ~loc kind
;;
