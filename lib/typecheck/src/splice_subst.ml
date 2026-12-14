open! Import

let lift = Typecheck_error.lift
let error = Typecheck_error.error

(* Resolves the entries of the context of code spliced outside quotes, which
   runs now, so must be known: the rest of it is empty. *)
let rec substitute_outside_quotes
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  ~at
  ~context
  ~loc
  ~providers
  =
  let%bind.Result captures, (_ : String.Set.t), tail =
    substitute_entries
      ~seen_toplevel_entry
      t
      scope
      ~at
      ~row:context
      ~seen:String.Set.empty
      ~loc
      ~providers
  in
  let%map.Result () =
    match tail with
    | None -> Ok ()
    | Some tail -> Unify.unify_row t ~row1:tail ~row2:REmpty |> lift ~loc
  in
  List.rev captures

(* Resolves the code's entries known here, giving the binder each that may be
   captured is captured by and, if the rest of its context isn't known, what
   settles it once the definition the splice is in is inferred (see
   [pending_splice]). [providers]: the static resolutions recorded when the code
   was first checked, of code checked again: they resolve its entries here, as
   they do when it runs, its entries of no binder passing through. The rest is
   sealed for the names the first check's seal kept free ([Provider.Sealed]),
   judged as when they are known here ([recorded_resolution]); the others pass
   through, as when known here: so what an entry resolves to doesn't depend on
   whether it reaches the splice before or after it is checked again. *)
and substitute_in_quote
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  quote
  ~at
  ~context
  ~loc
  ~providers
  =
  let%bind.Result captures, seen, tail =
    substitute_entries
      ~seen_toplevel_entry
      t
      scope
      ~at
      ~row:context
      ~seen:String.Set.empty
      ~loc
      ~providers
  in
  let captures = List.rev captures in
  match tail, providers with
  | None, _ -> Ok (captures, None)
  | Some tail, None ->
    let%map.Result tail_captures, settle =
      pending_splice ~seen_toplevel_entry t scope ~at quote ~tail ~seen ~loc
    in
    captures @ tail_captures, Some settle
  | Some tail, Some providers ->
    let bound =
      Map.filteri providers ~f:(fun ~key ~data ->
        (not (Set.mem seen key))
        &&
        match (data : Source.Expr.Subs.Provider.t) with
        | Local _ | Toplevel _ -> true
        | Outside_quote | Sealed -> false)
    in
    let rest = Scope.fresh_row t scope in
    let%bind.Result () =
      Unify.unify_row
        t
        ~row1:tail
        ~row2:
          (Map.fold_right bound ~init:rest ~f:(fun ~key:name ~data:_ rest ->
             Type.RExtend
               ( name
               , Scope.fresh_presence t scope
               , Scope.fresh_presence t scope
               , None
               , Scope.fresh_ty t scope
               , rest )))
      |> lift ~loc
    in
    let%bind.Result bound_captures, seen, (_ : Type.row option) =
      substitute_entries
        ~seen_toplevel_entry
        t
        scope
        ~at
        ~row:tail
        ~seen
        ~loc
        ~providers:(Some providers)
    in
    let error = late_entry_error scope ~loc in
    Splice_seal.seal
      scope.program.late_splice_entries
      rest
      (Splice_seal.Site.create
         ~error:(fun name ->
           match
             (Map.find providers name : Source.Expr.Subs.Provider.t option)
           with
           | Some Sealed -> error name
           | Some (Local _ | Toplevel _ | Outside_quote) | None -> None)
         ~report:(report_late scope));
    let%map.Result passed = pass_through t scope quote ~tail:rest ~seen ~loc in
    ( captures
      @ List.rev bound_captures
      @ List.map passed ~f:(fun name -> name, Provided.of_provider Sealed)
    , None )

(* Resolves the entries of [row] not [seen], giving the binder each that may be
   captured is captured by, the names of [row] and [seen], and [row]'s tail, if
   it has one. *)
and substitute_entries
  ~seen_toplevel_entry
  t
  scope
  ~at
  ~row
  ~seen
  ~loc
  ~providers
  =
  let rec go row ~seen ~captures =
    match Type.canonical_row row with
    | REmpty -> Ok (captures, seen, None)
    | RVar _ as tail -> Ok (captures, seen, Some tail)
    | RExtend (name, presence, assigned, mode, ty, rest) ->
      let%bind.Result captured =
        match Type.canonical_presence presence with
        | _ when Set.mem seen name -> Ok None
        | Absent -> Ok None
        | Present | PVar _ ->
          substitute_entry
            ~seen_toplevel_entry
            t
            scope
            ~at
            ~name
            ~presence
            ~assigned
            ~mode
            ~ty
            ~loc
            ~providers
      in
      let captures =
        Option.fold captured ~init:captures ~f:(fun captures provided ->
          (name, provided) :: captures)
      in
      go rest ~seen:(Set.add seen name) ~captures
  in
  go row ~seen ~captures:[]

(* The splice, in [scope], of code whose context's [tail] isn't known there: the
   locals of the quote's stage here, which may capture its entries, are given
   explicit entries now ([capture_tail]). The rest is settled once the
   definition the splice is in is inferred, before it is generalized, from what
   is known then: the entries known are resolved as names written at the splice,
   and the rest passes through to the quote's context ([pass_through]), sealed
   ([Splice_seal]): an entry that reaches it later, from outside the definition,
   is an error if a local or toplevel here would bind it. So whether an entry is
   bound here depends neither on the order the definition is inferred in nor on
   anything outside it, but for the entries of a generalized rest, which are its
   instances', and pass through, as its type promises. [seen]: the entries
   resolved at the splice. Settling gives the captures of the entries it
   resolves. *)
and pending_splice
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  ~at
  (quote : Scope.quote)
  ~tail
  ~seen
  ~loc
  =
  let%map.Result tail_captures, rest, seen =
    capture_tail t scope ~at ~tail ~seen ~loc
  in
  let scope = { scope with locals = Env.snapshot scope.locals } in
  let settle () =
    (let%bind.Result captured, seen, rest =
       substitute_entries
         ~seen_toplevel_entry
         t
         scope
         ~at
         ~row:rest
         ~seen
         ~loc
         ~providers:None
     in
     match rest with
     | None -> Ok captured
     | Some rest ->
       let%map.Result passed =
         pass_through t scope quote ~tail:rest ~seen ~loc
       in
       Splice_seal.seal
         scope.program.late_splice_entries
         rest
         (Splice_seal.Site.create
            ~error:(late_entry_error scope ~loc)
            ~report:(report_late scope));
       List.map passed ~f:(fun name -> name, Provided.of_provider Sealed)
       @ captured)
    |> Result.map_error ~f:(Scope.report scope)
  in
  tail_captures, settle

(* The error of spliced code's entry [name] reaching the splice at [loc] of
   [scope] once it is settled: [Captured_late] if [name] written there would be
   bound, other than by a local of the quote's stage, which [capture_tail] gives
   an entry; as written there if an include after the splice generates it. Asked
   once every include is expanded ([Splice_seal.Late.within]), of the locals at
   the splice now. *)
and late_entry_error (scope : Scope.t) ~loc =
  let scope = { scope with locals = Env.snapshot scope.locals } in
  fun name ->
    let captured () = Some (Typecheck_error.create ~loc (Captured_late name)) in
    match Env.lookup scope.locals name ~level:scope.level with
    | Bound entry ->
      (match entry.binder with
       | Toplevel _ -> captured ()
       | Local _ -> if entry.level <> scope.level then captured () else None)
    | Forgotten -> None
    | Unbound ->
      let path : Syntax.Decl_path.t = Path (Syntax.Path.name name) in
      (match Module_scope.find_value scope.module_ path ~loc with
       | Ok (Toplevel _) | Error _ -> captured ()
       | Ok (Prim _ | Intrinsic _ | Unbound) ->
         if Module_scope.generated_after_value scope.module_ name
         then Some (Module_scope.unbound_value scope.module_ path ~loc)
         else None)

and report_late (scope : Scope.t) =
  let muted = scope.program.muted in
  fun error ->
    Program_env.with_muted scope.program muted ~f:(fun () ->
      ignore (Scope.report scope error : Error_sink.Reported.t))

and constrain_assigned
  t
  (scope : Scope.t)
  ~held
  ~crossed
  ~ty
  ~name
  ~assigned
  ~loc
  write_mode
  =
  match Type.canonical_presence assigned with
  | Present ->
    Mode_rules.assign_mode
      (Scope.modes scope)
      ~held
      ~crossed
      ~ty
      ~name
      ~loc
      write_mode
  | PVar _ ->
    (match
       Unify.constrain_if_assigned
         t
         ~assigned
         { name
         ; ty
         ; outer = Arrow_modes.Side.Var (held :> Mode.Var.t)
         ; inner = Arrow_modes.Side.Var write_mode
         ; locks = Mode_rules.lock_chain crossed
         ; loc
         ; viewpoint =
             Some (Type_env.viewpoint_path scope.program.type_env scope.module_)
         }
     with
     | Ok () -> ()
     | Error error ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.create ~loc (Unification_error error))
          : Error_sink.Reported.t))
  | Absent -> ()

(* Spliced code's entry [name], in code checked again, resolved as when the code
   was first checked ([providers]), as it is when it runs: by the binder
   recorded then, if any, else a free variable of the quote, passing as
   recorded. *)
and recorded_resolution
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  (quote : Scope.quote)
  ~providers
  ~name
  ~presence
  ~loc
  =
  let free = Resolution.Free { quote; name; unusable = None } in
  let passes (resolution : Resolution.t) =
    resolution, Typed.Provider.Outside_quote
  in
  match (Map.find providers name : Source.Expr.Subs.Provider.t option) with
  | Some (Local ident) ->
    Ok
      (passes
         (match Env.find_binder scope.locals (Local ident) ~name with
          | Some entry -> recorded_entry scope ~name entry
          | None -> free))
  | Some (Toplevel canonical) ->
    let seals =
      match
        Module_scope.find_value
          scope.module_
          (Path (Syntax.Path.name name))
          ~loc
      with
      | Ok (Toplevel { name = found; seals; views = _ })
        when Canonical_name.equal found canonical -> seals
      | Ok _ | Error _ -> []
    in
    spliced_toplevel
      ~seen_toplevel_entry
      t
      scope
      (Program_env.toplevel scope.program canonical)
      ~seals
      ~name
      ~presence
      ~loc
    |> Result.map ~f:passes
  | Some Sealed ->
    (* It reaches the splice, which kept it free as it wasn't in the code's
       context when the splice was settled: an error if bound here, as it was
       then. *)
    let error = late_entry_error scope ~loc in
    Splice_seal.Late.add
      scope.program.late_splice_entries
      presence
      ~check:(fun () -> Option.iter (error name) ~f:(report_late scope));
    Ok (free, Typed.Provider.Sealed)
  | Some Outside_quote | None -> Ok (passes free)

(* The recorded binder [entry] of spliced code's entry [name]. *)
and recorded_entry (scope : Scope.t) ~name (entry : Env.Entry.t) =
  if scope.check_modes
  then Resolution.of_entry scope ~name:(Local name) (Some entry)
  else Resolution.of_static scope Local ~name:(Local name) entry

(* Spliced code's entry [name], no local's here, resolved as the name written
   here: by the toplevel the module's scope names it by, if any. Code that may
   not use it can't if that toplevel can't be used here, as when written (eg.
   one being checked, from compile-time code). Code spliced outside quotes is
   checked and runs now, so if it may use [name], it doesn't: providing it
   anyway could add a dependency on its toplevel, and would depend on whether
   that is checked yet. *)
and spliced_toplevel_resolution
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  ~name
  ~presence
  ~loc
  =
  let none () = Ok (Resolution.of_entry scope ~name:(Local name) None) in
  match
    Module_scope.find_value scope.module_ (Path (Syntax.Path.name name)) ~loc
  with
  | Ok (Toplevel _)
    when Option.is_none scope.quote
         &&
         match Type.canonical_presence presence with
         | Present -> false
         | Absent | PVar _ -> true -> none ()
  | Ok (Toplevel { name = canonical; seals; views = _ }) ->
    spliced_toplevel
      ~seen_toplevel_entry
      t
      scope
      (Program_env.toplevel scope.program canonical)
      ~seals
      ~name
      ~presence
      ~loc
  | Ok Unbound when Option.is_some scope.quote ->
    (* Passed through; but if an include after the splice generates [name], it
       is unbound here as the name written here would be, judged once the
       includes are expanded, whenever they are. *)
    Splice_seal.Late.add
      scope.program.late_splice_entries
      presence
      ~check:(fun () ->
        if Module_scope.generated_after_value scope.module_ name
        then
          report_late
            scope
            (Module_scope.unbound_value
               scope.module_
               (Path (Syntax.Path.name name))
               ~loc));
    none ()
  | Ok (Prim _ | Intrinsic _ | Unbound) -> none ()
  | Error (error : Typecheck_error.t) ->
    (* As for a name written here, eg. one only a splice it is in generates. *)
    (match Type.canonical_presence presence with
     | Present -> Error error
     | Absent | PVar _ -> Ok (Resolution.Unusable error.kind))

and spliced_toplevel
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  toplevel
  ~seals
  ~name
  ~presence
  ~loc
  =
  match seen_toplevel_entry t scope toplevel ~seals ~loc with
  | Ok entry -> Ok (Resolution.of_entry scope ~name:(Local name) (Some entry))
  | Error (error : Typecheck_error.t) ->
    (match Type.canonical_presence presence with
     | Present -> Error error
     | Absent | PVar _ -> Ok (Resolution.Unusable error.kind))

(* [entry] provides spliced code's entry [name], read at [read_mode] and written
   at [write_mode]: [embedded], as a written name would embed it. *)
and provide_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~by_symbol
  ~embedded
  (entry : Env.Entry.t)
  ~presence
  ~assigned
  ~ty
  ~read_mode
  ~write_mode
  ~loc
  =
  let embedding = Uses.embedding ~spliced:true scope entry ~name ~loc in
  Uses.use_entry
    ?embedding
    scope
    ~by_symbol
    ~at:(Mode_rules.Splice.entry read_mode)
    entry
    ~name
    ~loc;
  let%bind.Result () =
    provides_assigned
      t
      ~name
      ~assigned
      ~mutable_:(binder_is_mutable ~views:[] scope entry.binder)
      ~loc
  in
  let instance = Uses.instantiate_entry t scope entry ~loc in
  let%map.Result () =
    Unify.unify_if_present t ~presence ~ty1:ty ~ty2:instance |> lift ~loc
  in
  (match entry.held with
   | Some _ -> Mode_rules.Splice.uses_mutable (Scope.modes scope) at ~name ~loc
   | None -> ());
  Option.iter entry.held ~f:(fun held ->
    constrain_assigned
      t
      scope
      ~held
      ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
      ~ty
      ~name
      ~assigned
      ~loc
      write_mode);
  match embedded, entry.binder with
  | true, Local _ ->
    (* Of an earlier stage: bound in the quote to the value it embeds. *)
    let ident = Program_env.fresh_ident scope.program name in
    Program_env.add_info scope.program ident ~ty:instance ~level:scope.level;
    { Provided.provider = Local (Local ident)
    ; binding =
        Some
          ( ident
          , { Typed.Expr.desc = Var (Persistent entry.binder, [])
            ; ty = instance
            ; loc
            ; made = Typed.Expr.Made.none
            } )
    }
  | true, Toplevel _ | false, _ -> Provided.of_provider (Local entry.binder)

(* Resolves spliced code's entry [name] as the name written here would be: the
   closest local, then the module's scope; in code checked again, as recorded
   ([providers]). *)
and substitute_entry
  ~seen_toplevel_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~presence
  ~assigned
  ~mode
  ~ty
  ~loc
  ~providers
  =
  let%bind.Result resolution, passes_as =
    match providers, scope.quote with
    | Some providers, Some quote ->
      recorded_resolution
        ~seen_toplevel_entry
        t
        scope
        quote
        ~providers
        ~name
        ~presence
        ~loc
    | (Some _ | None), _ ->
      Result.map
        ~f:(fun resolution -> resolution, Typed.Provider.Outside_quote)
        (match Env.lookup scope.locals name ~level:scope.level, scope.quote with
         | Bound entry, _ ->
           Ok (Resolution.of_entry scope ~name:(Local name) (Some entry))
         | Forgotten, None -> Ok (Resolution.Unusable (Forgotten name))
         | Forgotten, Some _ ->
           Ok (Resolution.of_entry scope ~name:(Local name) None)
         | Unbound, _ ->
           spliced_toplevel_resolution
             ~seen_toplevel_entry
             t
             scope
             ~name
             ~presence
             ~loc)
  in
  resolved_entry
    t
    scope
    ~at
    ~name
    ~presence
    ~assigned
    ~mode
    ~ty
    ~loc
    ~passes_as
    resolution

(* Spliced code's entry [name], resolved as [resolution]: the binder that
   provides it, if any; [passes_as] if it stays free. *)
and resolved_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~presence
  ~assigned
  ~mode
  ~ty
  ~loc
  ~passes_as
  (resolution : Resolution.t)
  =
  let provide ?(embedded = false) ~by_symbol entry =
    (* Whether the code uses it may not be known yet: assume it does. *)
    let read_mode, write_mode =
      match mode with
      | Some ({ read; write } : Entry_modes.t) ->
        ( Arrow_modes.Side.to_var (Fresh.modes t) ~rank:scope.rank read
        , Arrow_modes.Side.to_var (Fresh.modes t) ~rank:scope.rank write )
      | None ->
        ( Mode_rules.arrow_mode (Scope.modes scope)
        , Mode_rules.arrow_mode (Scope.modes scope) )
    in
    provide_entry
      t
      scope
      ~at
      ~name
      ~by_symbol
      ~embedded
      entry
      ~presence
      ~assigned
      ~ty
      ~read_mode
      ~write_mode
      ~loc
    |> Result.map ~f:Option.some
  in
  match resolution with
  | Unusable kind ->
    (* Code that may use [name] can't, so doesn't. *)
    let kind : Typecheck_error.Kind.t =
      match kind, scope.quote with
      | Not_in_scope _, None ->
        (match Unusable_in_quotes.find ~entry:ty ~name with
         | Some unusable -> Free_in_spliced_code { name; unusable }
         | None -> kind)
      | Not_embeddable not_embeddable, _ ->
        Not_embeddable { not_embeddable with spliced = true }
      | _ -> kind
    in
    let%map.Result () =
      Unify.make_absent t presence ~error:(Typecheck_error.create ~loc kind)
    in
    None
  | Local entry -> provide ~by_symbol:false entry
  | Embedded entry -> provide ~embedded:true ~by_symbol:false entry
  | By_symbol entry -> provide ~by_symbol:true entry
  | Free { quote; _ } ->
    (match Type.canonical_presence presence with
     | Absent -> ()
     | Present | PVar _ ->
       Uses.use_free
         scope
         ~at
         ~why:(sprintf "%s is a free variable of the quote" name)
         ~loc);
    let%map.Result () =
      Unify.constrain_row
        ~locks:(Mode_rules.row_locks scope.locks)
        ~loc
        t
        ~row:(RExtend (name, presence, assigned, mode, ty, REmpty))
        ~bound:quote.context
        ~shadowed:String.Set.empty
      |> lift ~loc
    in
    Some (Provided.of_provider passes_as)

(* The rest of the code's context, [tail], is not known at the splice: as code
   spliced here may yet be given a context naming them, the locals of the
   quote's stage here that may capture its entries are given explicit entries,
   absent if they can't be used. Returns their static resolutions, the rest of
   the context after them, and the names of [seen] and theirs. *)
and capture_tail t (scope : Scope.t) ~at ~tail ~seen ~loc =
  let capture ~name ~by_symbol (entry : Env.Entry.t) =
    (* Whether the code uses it is not known: assume it does. *)
    let read_mode = Mode_rules.arrow_mode (Scope.modes scope) in
    let write_mode = Mode_rules.arrow_mode (Scope.modes scope) in
    let embedding = Uses.embedding ~spliced:true scope entry ~name ~loc in
    Uses.use_entry
      ?embedding
      scope
      ~by_symbol
      ~at:(Mode_rules.Splice.entry read_mode)
      entry
      ~name
      ~loc;
    let ty = Uses.instantiate_entry t scope entry ~loc in
    let assigned = may_be_assigned ~views:[] t scope entry.binder in
    Option.iter entry.held ~f:(fun held ->
      constrain_assigned
        t
        scope
        ~held
        ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
        ~ty
        ~name
        ~assigned
        ~loc
        write_mode);
    Some
      ( name
      , Scope.fresh_presence t scope
      , assigned
      , Some
          (Entry_modes.create
             ~read:(Arrow_modes.Side.Var read_mode)
             ~write:(Arrow_modes.Side.Var write_mode))
      , ty
      , Some (Typed.Provider.Local entry.binder) )
  in
  let captured =
    Env.visible scope.locals ~level:scope.level
    |> List.filter_map ~f:(fun (name, (entry : Env.Entry.t)) ->
      if Set.mem seen name || entry.level < scope.level
      then None
      else (
        match Resolution.of_entry scope ~name:(Local name) (Some entry) with
        | Local entry -> capture ~name ~by_symbol:false entry
        | By_symbol entry -> capture ~name ~by_symbol:true entry
        | Unusable _ ->
          Some (name, Absent, Absent, None, Scope.fresh_ty t scope, None)
        | Embedded _ | Free _ -> None))
  in
  Uses.use_free
    scope
    ~at
    ~why:"the spliced code may use free variables of the quote"
    ~loc;
  let rest = Scope.fresh_row t scope in
  let%map.Result () =
    Unify.unify_row
      t
      ~row1:tail
      ~row2:
        (List.fold_right
           captured
           ~init:rest
           ~f:(fun (name, presence, assigned, mode, ty, _) rest ->
             Type.RExtend (name, presence, assigned, mode, ty, rest)))
    |> lift ~loc
  in
  ( List.filter_map captured ~f:(fun (name, _, _, _, _, provider) ->
      Option.map provider ~f:(fun provider ->
        name, Provided.of_provider provider))
  , rest
  , List.fold captured ~init:seen ~f:(fun seen (name, _, _, _, _, _) ->
      Set.add seen name) )

(* The rest of the code's context, [tail], once the group owning it is inferred:
   its entries must be free variables of the quote. Returns the names of the
   locals here that don't bind them, as of earlier stages or quotes. *)
and pass_through t (scope : Scope.t) (quote : Scope.quote) ~tail ~seen ~loc =
  let%map.Result () =
    Unify.constrain_row
      ~locks:(Mode_rules.row_locks scope.locks)
      ~loc
      t
      ~row:tail
      ~bound:quote.context
      ~shadowed:seen
    |> lift ~loc
  in
  Env.visible scope.locals ~level:scope.level
  |> List.filter_map ~f:(fun (name, (entry : Env.Entry.t)) ->
    Option.some_if
      ((not (Set.mem seen name))
       && (entry.level < scope.level
           ||
           match Resolution.of_entry scope ~name:(Local name) (Some entry) with
           | Embedded _ | Free _ -> true
           | Local _ | By_symbol _ | Unusable _ -> false))
      name)

(* Of a variable the caller names, through [views]. *)
and binder_is_mutable ~views (scope : Scope.t) (binder : Typed.Binder.t) =
  Program_env.is_mutable scope.program binder
  &&
  match binder with
  | Local _ -> true
  | Toplevel ident ->
    not
      (sealed_immutable
         scope
         ~path:
           (Syntax.Decl_path.Resolved
              { name = Typed.Toplevel_ident.name ident; views })
         ~loc:Loc.none)

(* Whether a seal [scope] sees the toplevel [path] names through declares it
   [val], not [val mut], or hides it. *)
and sealed_immutable ~(path : Syntax.Decl_path.t) (scope : Scope.t) ~loc =
  let seals =
    match path with
    | (Path _ | Root _ | Resolved_module _) as path ->
      (match Module_scope.find_value scope.module_ path ~loc with
       | Ok (Toplevel { seals; _ }) -> Some seals
       | Ok (Prim _ | Intrinsic _ | Unbound) | Error _ -> None)
    | Resolved decl ->
      if Option.exists
           (Program_env.find_toplevel scope.program decl.name)
           ~f:Toplevel_binding.is_specialization
      then Some []
      else
        Module_scope.resolved_seen
          scope.module_
          decl
          Value
          ~loc
          ~unbound:(fun path -> Not_in_scope path)
        |> Result.ok
        |> Option.map ~f:snd
  in
  match seals with
  | None -> true
  | Some seals ->
    List.exists
      (List.filter_map seals ~f:Module_scope.sig_val)
      ~f:(fun sig_val -> not sig_val.mut_)

(* The assignedness of an entry provided by [binder]: code may assign it only if
   it is mutable. *)
and may_be_assigned ~views t scope binder : Type.presence =
  if binder_is_mutable ~views scope binder
  then Scope.fresh_presence t scope
  else Absent

and provides_assigned t ~name ~assigned ~mutable_ ~loc =
  if mutable_
  then Ok ()
  else
    Unify.make_absent
      t
      assigned
      ~error:(Typecheck_error.create ~loc (Spliced_code_assigns_immutable name))
;;
