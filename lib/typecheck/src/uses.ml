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
      | Toplevel _ -> Scc_frame.add_quoting scc use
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
       | Toplevel _ -> Scc_frame.add_reopened scope.scc generalized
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
               ~toplevel:(Typed.Toplevel_ident.name ident)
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
let embedding
  ?(spliced = false)
  (scope : Scope.t)
  (entry : Env.Entry.t)
  ~name
  ~loc
  =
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
                            (Not_embeddable { name; why = Unknown; spliced }))
                       : Error_sink.Reported.t);
                    true)))
    | Local _ | Toplevel _ -> None)
;;

let resolution_type t (scope : Scope.t) ~at ~name ~loc : Resolution.t -> _
  = function
  | Local entry ->
    let entry =
      Option.value_map entry.evidence ~default:entry ~f:(fun fresh ->
        fresh
          ~demand:(Fresh.id t)
          ~rank:scope.rank
          ~retain:(Local_uses.evidence scope.uses))
    in
    let embedding = embedding scope entry ~name ~loc in
    use_entry ?embedding scope ~at entry ~name ~loc;
    Ok (instantiate_entry t scope entry ~loc, Typed.Var_ref.Bound entry.binder)
  | Embedded entry ->
    let entry =
      Option.value_map entry.evidence ~default:entry ~f:(fun fresh ->
        fresh
          ~demand:(Fresh.id t)
          ~rank:scope.rank
          ~retain:(Local_uses.evidence scope.uses))
    in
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
  | Free { quote; name = label; unusable } ->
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

let crosses_stage_lock (scope : Scope.t) (entry : Env.Entry.t) =
  List.exists (Env.Entry.crossed entry ~locks:scope.locks) ~f:(fun lock ->
    match lock.kind with
    | Quote _ | Splice -> true
    | Closure _ | Exclave | Region -> false)
;;

let address_local_entry
  ?sealed_held
  ?access
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~root_loc
  ~name
  (entry : Env.Entry.t)
  ~address
  ~not_addressable
  =
  match entry with
  | { binder = Toplevel _; _ } ->
    not_addressable "a toplevel's address can't be taken"
  | { defining = true; _ } ->
    not_addressable "a variable's address can't be taken in its own definition"
  | { binder = Local _ as binder; held; _ } ->
    if crosses_stage_lock scope entry
    then not_addressable "the variable is bound at another stage"
    else (
      let ty = instantiate_entry t scope entry ~loc in
      let var =
        { Typed.Expr.loc = root_loc
        ; desc = Var (Bound binder, [])
        ; ty
        ; made = Typed.Expr.Made.none
        }
      in
      match held with
      | Some entry_held ->
        let held_arg : Mode_arg.t =
          match sealed_held with
          | Some const -> Fixed const
          | None -> Var (entry_held :> Mode.Var.t)
        in
        let (addr : Typed.Expr.t) = address var ~held:(Some held_arg) in
        Mode_rules.address
          ?access
          (Scope.modes scope)
          at
          entry
          ~locks:scope.locks
          ~ty:addr.ty
          ~held_ty:ty
          ~name
          ~loc;
        addr
      | None ->
        Mode_rules.address_immutable
          ?sealed:sealed_held
          (Scope.modes scope)
          at
          entry
          ~locks:scope.locks
          ~held_ty:ty
          ~name
          ~loc
          (fun held_arg ->
             let addr = address var ~held:(Some held_arg) in
             addr, addr.ty))
;;
