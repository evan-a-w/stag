open! Import

let tuple_components (expected : Type.ty option) n =
  match Option.map expected ~f:Type.canonical_ty with
  | Some (TTuple tys) when List.length tys = n -> List.map tys ~f:Option.some
  | Some _ | None -> List.init n ~f:(fun _ -> None)
;;

let row_entry (expected : Type.ty option) kind ~label =
  let rec find (row : Type.row) =
    match Type.canonical_row row with
    | RExtend (label', _, _, _, ty, rest) ->
      if String.equal label label' then Some ty else find rest
    | REmpty | RVar _ -> None
  in
  match Option.map expected ~f:Type.canonical_ty, kind with
  | Some (TRecord { row; _ }), `Record | Some (TVariant { row; _ }), `Variant ->
    find row
  | _ -> None
;;

let either_known ty fallback =
  match Type.canonical_ty ty with
  | TVar _ -> fallback
  | _ -> Some ty
;;

(* The right alternative of an or-pattern binds the variables its [left] does,
   to the same idents: each it binds is [matched], at the type and location it
   binds it at there. *)
module Alternative = struct
  type t =
    { left : Pattern_var.t String.Map.t
    ; matched : (Type.ty * Loc.t) String.Table.t
    }

  let create left =
    { left =
        String.Map.of_alist_reduce
          (List.map left ~f:(fun (var : Pattern_var.t) ->
             Typed.Ident.to_string var.ident, var))
          ~f:(fun first _ -> first)
    ; matched = String.Table.create ()
    }
  ;;

  let bind t (scope : Scope.t) name ~ty ~loc ~fresh =
    match Map.find t.left name with
    | None ->
      ignore
        (Scope.report
           scope
           (Typecheck_error.create ~loc (Or_pattern_variable_missing name))
         : Error_sink.Reported.t);
      fresh ()
    | Some (left : Pattern_var.t) ->
      Hashtbl.set t.matched ~key:name ~data:(ty, loc);
      left.ident
  ;;

  (* Once the right alternative is checked: each variable is bound by both
     sides, and, unless [types] is false (the sides' types already differ), of
     the same type on both. *)
  let finish t fresh_ty (scope : Scope.t) ~types =
    Map.iteri t.left ~f:(fun ~key:name ~data:(left : Pattern_var.t) ->
      match Hashtbl.find t.matched name with
      | None ->
        ignore
          (Scope.report
             scope
             (Typecheck_error.create
                ~loc:left.loc
                (Or_pattern_variable_missing name))
           : Error_sink.Reported.t)
      | Some _ when not types -> ()
      | Some (ty, loc) ->
        Unify.unify_ty fresh_ty ~ty1:left.ty ~ty2:ty
        |> Result.iter_error ~f:(fun error ->
          ignore
            (Scope.report
               scope
               (Typecheck_error.create
                  ~loc
                  (Or_pattern_variable_type { name; error }))
             : Error_sink.Reported.t)))
  ;;
end

let require_sized_pattern t (scope : Scope.t) (typed : Typed.Pattern.t) =
  if not scope.check_modes
  then typed
  else (
    (* Structural induction: pattern scrutinees are already sized; [Deref]
       unwraps a [box]/[ptr] into a newly-exposed pointee type, [Array] requires
       its element type to be sized, and exception patterns unpack
       existentially-wrapped payloads from [exn]. *)
    let check_tys =
      match typed.desc with
      | Deref inner -> [ inner.ty, typed.loc ]
      | Array _ -> [ typed.ty, typed.loc ]
      | Construct (ctor, args) when Typed.Constructor_ref.is_exception ctor ->
        List.map args ~f:(fun (arg : Typed.Pattern.t) -> arg.ty, arg.loc)
      | Dynamic_exception { arg_tys; args; _ } ->
        (match List.zip arg_tys args with
         | Ok pairs ->
           List.map pairs ~f:(fun (ty, (arg : Typed.Pattern.t)) -> ty, arg.loc)
         | Unequal_lengths -> List.map arg_tys ~f:(fun ty -> ty, typed.loc))
      | Any
      | Var _
      | Lit _
      | Tuple _
      | Construct _
      | Record _
      | Poly_variant _
      | Poly_record _
      | Or _
      | Error _ -> []
    in
    let first_error =
      List.find_map check_tys ~f:(fun (ty, loc) ->
        match Package_sig.require_sized_result t scope.program.type_env ty with
        | Ok () -> None
        | Error error -> Some (error, loc))
    in
    match first_error with
    | None -> typed
    | Some (error, loc) ->
      ignore
        (Scope.report scope (Typecheck_error.unification_error ~loc error)
         : Error_sink.Reported.t);
      { typed with desc = Error [ typed ]; ty = Type.error })
;;

(* As [Typecheck.expr_type], decoded code at the types it recorded. *)
let rec pattern_type' ?expected ~alternative t (scope : Scope.t) ~at ~pattern =
  let typed, vars =
    pattern_type_of_view' ?expected ~alternative t scope ~at ~pattern
  in
  let typed = require_sized_pattern t scope typed in
  match Source.Pattern.recorded pattern ~rank:scope.rank with
  | None -> typed, vars
  | Some recorded ->
    (match
       Type_env.with_viewpoint scope.program.type_env scope.module_ (fun () ->
         Unify.unify_ty t ~ty1:typed.ty ~ty2:recorded)
     with
     | Ok () -> typed, vars
     | Error error ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.unification_error ~loc:typed.loc error)
          : Error_sink.Reported.t);
       { typed with desc = Error [ typed ]; ty = Type.error }, vars)

and pattern_type_of_view'
  ?expected
  ~(alternative : Alternative.t option)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~(pattern : Source.Pattern.t)
  : Typed.Pattern.t * Pattern_var.t list
  =
  let pattern_type = pattern_type' ~alternative ~at in
  let loc = Source.Pattern.loc pattern in
  let node desc ty = { Typed.Pattern.desc; ty; loc } in
  let bind binder ty =
    let loc = Source.Binder.loc binder ~enclosing:loc in
    let fresh () =
      Program_env.bind scope.program binder ty ~level:scope.level
    in
    let ident =
      match alternative with
      | None -> fresh ()
      | Some alternative ->
        Alternative.bind
          alternative
          scope
          (Source.Binder.name binder)
          ~ty
          ~loc
          ~fresh
    in
    ident, Pattern_var.bound ident ty ~loc
  in
  (* Each pattern of type [ty], known to be of [expected] (by default [ty]), of
     the part of the block at [steps]. *)
  let sub_patterns ?expected patterns ~steps =
    let expected =
      Option.value
        expected
        ~default:(List.map patterns ~f:(fun (_, ty) -> Some ty))
    in
    let typed =
      List.map3_exn
        patterns
        expected
        steps
        ~f:(fun (pattern, ty) expected step ->
          let pattern, bindings = pattern_type t scope ~pattern ?expected in
          ( (if Scope.unifies t scope ~ty1:ty ~ty2:pattern.ty ~loc:pattern.loc
             then pattern
             else Typed.Pattern.error [ pattern ] ~loc:pattern.loc)
          , Pattern_var.under step bindings ))
    in
    List.map typed ~f:fst, List.concat_map typed ~f:snd
  in
  (* What did not check binds its variables still, so that their uses are not
     errors too. *)
  let fail error patterns =
    ignore (Scope.report scope error : Error_sink.Reported.t);
    let patterns, bindings =
      sub_patterns
        (List.map patterns ~f:(fun pattern -> pattern, Scope.fresh_ty t scope))
        ~steps:
          (List.map patterns ~f:(fun _ ->
             Mode_shape.Path.Step.Through Modality.id))
    in
    Typed.Pattern.error patterns ~loc, bindings
  in
  match Source.Pattern.view pattern with
  | Any -> node Any (Scope.fresh_ty t scope), []
  | Var binder ->
    let ty = Scope.fresh_ty t scope in
    let ident, var = bind binder ty in
    node (Var ident) ty, [ var ]
  | Lit lit -> node (Lit lit) (Syntax.Lit.ty lit), []
  | Deref inner ->
    (match Option.bind expected ~f:Type.of_box with
     | Some contents ->
       let inner, bindings =
         pattern_type t scope ~pattern:inner ~expected:contents
       in
       ( node (Deref inner) (Type.box inner.ty)
       , Pattern_var.under (Through Modality.id) bindings )
     | None ->
       let held, expected =
         match Option.bind expected ~f:Type.of_ptr with
         | Some (pointee, held) -> held, Some pointee
         | None -> Mode_rules.fresh_held (Scope.modes scope), None
       in
       let inner, bindings = pattern_type t scope ~pattern:inner ?expected in
       ( node (Deref inner) (Type.ptr ~held inner.ty)
       , Pattern_var.under (Through (Modality.of_cell held)) bindings ))
  | Tuple patterns ->
    let types = List.map patterns ~f:(fun _ -> Scope.fresh_ty t scope) in
    let patterns, bindings =
      sub_patterns
        (List.zip_exn patterns types)
        ~expected:(tuple_components expected (List.length patterns))
        ~steps:
          (List.mapi patterns ~f:(fun index _ ->
             Mode_shape.Path.Step.Part (Index index, Modality.id)))
    in
    node (Tuple patterns) (Type.TTuple types), bindings
  | Array { items; open_ } ->
    let elem_ty =
      match Option.bind expected ~f:Type.of_array with
      | Some elem -> elem
      | None -> Scope.fresh_ty t scope
    in
    let items, bindings =
      sub_patterns
        (List.map items ~f:(fun item -> item, elem_ty))
        ~expected:(List.map items ~f:(fun _ -> Some elem_ty))
        ~steps:
          (List.map items ~f:(fun _ ->
             Mode_shape.Path.Step.Through (Modality.of_cell Mode_arg.gc)))
    in
    node (Array { items; open_ }) (Type.array elem_ty), bindings
  | Construct (constructor, args) ->
    (match Members.find_dynamic_exception scope constructor with
     | Some exn_binding ->
       let resolve_exn_entry (entry : Env.Entry.t) ~name =
         match Resolution.of_entry scope ~name:(Local name) (Some entry) with
         | Local entry ->
           let embedding = Uses.embedding scope entry ~name ~loc in
           let ctx = Scope.modes scope in
           let (), _ =
             Mode_rules.evaluate
               ctx
               at
               ~loc
               ~why:(sprintf "exception %s is matched" name)
               (fun sub_at ->
                  Mode_rules.use
                    ?embedding
                    ctx
                    sub_at
                    entry
                    ~locks:scope.locks
                    ~by_symbol:false
                    ~toplevel:false
                    ~name
                    ~loc)
           in
           Ok (Typed.Var_ref.Bound entry.binder)
         | Embedded entry ->
           let embedding = Uses.embedding scope entry ~name ~loc in
           let ctx = Scope.modes scope in
           let (), _ =
             Mode_rules.evaluate
               ctx
               at
               ~loc
               ~why:(sprintf "exception %s is matched" name)
               (fun sub_at ->
                  Mode_rules.use
                    ?embedding
                    ctx
                    sub_at
                    entry
                    ~locks:scope.locks
                    ~by_symbol:false
                    ~toplevel:false
                    ~name
                    ~loc)
           in
           Ok (Typed.Var_ref.Persistent entry.binder)
         | By_symbol entry ->
           (match entry.binder with
            | Toplevel ident -> Ok (Typed.Var_ref.By_symbol ident)
            | Local _ -> Ok (Typed.Var_ref.Bound entry.binder))
         | Unusable kind -> Error (Typecheck_error.create ~loc kind)
         | Free { unusable = Some _; _ } ->
           Error
             (Typecheck_error.create
                ~loc
                (Not_embeddable { name; why = Unknown; spliced = false }))
         | Free { unusable = None; _ } ->
           Error
             (Typecheck_error.create
                ~loc
                (Not_in_scope (Syntax.Decl_path.Path [ Name name ])))
       in
       let tag_res, ctor =
         match exn_binding with
         | Local { tag_entry; ctor } ->
           ( resolve_exn_entry tag_entry ~name:ctor.name
             |> Result.map ~f:(fun vr -> Typed.Exn_tag_ref.Local vr)
           , ctor )
         | Package_slot { pkg_entry; pkg_slots; index; ctor } ->
           ( resolve_exn_entry pkg_entry ~name:ctor.name
             |> Result.map ~f:(fun pkg ->
               Typed.Exn_tag_ref.Package_slot
                 { pkg; index; slot_kinds = pkg_slots })
           , ctor )
         | Static _ -> assert false
       in
       (match tag_res with
        | Error err -> fail err args
        | Ok tag ->
          let arity = List.length ctor.args in
          let arg_pats =
            match arity, args with
            | 1, _ :: _ :: _ -> [ Source.Pattern.tuple args ]
            | _ -> args
          in
          if List.length arg_pats <> arity
          then
            fail
              (Typecheck_error.create
                 ~loc
                 (Constructor_arity_mismatch
                    { constructor =
                        Canonical_name.create (Module_path.program []) ctor.name
                    ; expected = arity
                    ; got = List.length arg_pats
                    }))
              args
          else (
            let args, bindings =
              sub_patterns
                (List.zip_exn arg_pats ctor.args)
                ~steps:
                  (List.mapi ctor.modalities ~f:(fun arg_idx modality ->
                     Mode_shape.Path.Step.Part
                       ( Arg
                           ( Canonical_name.create
                               (Module_path.program [])
                               ctor.name
                           , arg_idx )
                       , Type_env.modality modality ~of_:Type.exn )))
            in
            ( node
                (Dynamic_exception
                   { tag
                   ; arg_tys = ctor.args
                   ; modalities = ctor.modalities
                   ; args
                   })
                Type.exn
            , bindings )))
     | None ->
       (match
          Members.constructor_types
            t
            scope
            constructor
            ~args
            ~tuple:Source.Pattern.tuple
            ~expected
            ~loc
        with
        | Error error -> fail error args
        | Ok (constructor, args, result) ->
          let args, bindings =
            sub_patterns
              (List.map args ~f:(fun (arg, ty, _) -> arg, ty))
              ~steps:
                (List.mapi args ~f:(fun index (_, _, modality) ->
                   Mode_shape.Path.Step.Part
                     (Arg (constructor.name, index), modality)))
          in
          node (Construct (constructor, args)) result, bindings))
  | Dynamic_exception { tag; arg_tys; modalities; args } ->
    let check_tag_var_ref (vr : Typed.Var_ref.t) =
      match vr with
      | Bound (Local ident as binder) | Persistent (Local ident as binder) ->
        let name = Typed.Ident.to_string ident in
        (match Env.find_binder scope.locals binder ~name with
         | Some entry ->
           let resolution =
             if not scope.check_modes
             then
               Resolution.of_static
                 scope
                 (Option.value_exn (Typed.Var_ref.static_resolution vr))
                 ~name:ident.name
                 entry
             else Resolution.of_entry scope ~name:ident.name (Some entry)
           in
           let ctx = Scope.modes scope in
           (match resolution with
            | Local entry ->
              let embedding = Uses.embedding scope entry ~name ~loc in
              let (), _ =
                Mode_rules.evaluate
                  ctx
                  at
                  ~loc
                  ~why:(sprintf "exception %s is matched" name)
                  (fun sub_at ->
                     Mode_rules.use
                       ?embedding
                       ctx
                       sub_at
                       entry
                       ~locks:scope.locks
                       ~by_symbol:false
                       ~toplevel:false
                       ~name
                       ~loc)
              in
              Ok (Typed.Var_ref.Bound entry.binder)
            | Embedded entry ->
              let embedding = Uses.embedding scope entry ~name ~loc in
              let (), _ =
                Mode_rules.evaluate
                  ctx
                  at
                  ~loc
                  ~why:(sprintf "exception %s is matched" name)
                  (fun sub_at ->
                     Mode_rules.use
                       ?embedding
                       ctx
                       sub_at
                       entry
                       ~locks:scope.locks
                       ~by_symbol:false
                       ~toplevel:false
                       ~name
                       ~loc)
              in
              Ok (Typed.Var_ref.Persistent entry.binder)
            | By_symbol entry ->
              (match entry.binder with
               | Toplevel tid -> Ok (Typed.Var_ref.By_symbol tid)
               | Local _ -> Ok (Typed.Var_ref.Bound entry.binder))
            | Unusable kind -> Error (Typecheck_error.create ~loc kind)
            | Free { unusable = Some _; _ } ->
              Error
                (Typecheck_error.create
                   ~loc
                   (Not_embeddable { name; why = Unknown; spliced = true }))
            | Free { unusable = None; _ } ->
              Error
                (Typecheck_error.create
                   ~loc
                   (Not_in_scope (Syntax.Decl_path.Path [ Name name ]))))
         | None -> Ok vr)
      | Bound (Toplevel _)
      | Persistent (Toplevel _)
      | By_symbol _ | Free _ | Prim _ | Intrinsic _ -> Ok vr
    in
    let tag_res : (Typed.Exn_tag_ref.t, Typecheck_error.t) Result.t =
      match tag with
      | Local vr ->
        Result.map (check_tag_var_ref vr) ~f:(fun vr ->
          Typed.Exn_tag_ref.Local vr)
      | Package_slot { pkg; index; slot_kinds } ->
        Result.map (check_tag_var_ref pkg) ~f:(fun pkg ->
          Typed.Exn_tag_ref.Package_slot { pkg; index; slot_kinds })
    in
    (match tag_res with
     | Error err -> fail err args
     | Ok tag ->
       let pairs =
         match List.zip args arg_tys with
         | Ok pairs -> pairs
         | Unequal_lengths ->
           List.map args ~f:(fun p -> p, Scope.fresh_ty t scope)
       in
       let steps =
         List.mapi pairs ~f:(fun arg_idx _ ->
           let modality =
             List.nth modalities arg_idx
             |> Option.value ~default:Member_modality.Id
           in
           Mode_shape.Path.Step.Part
             ( Arg
                 (Canonical_name.create (Module_path.program []) "exn", arg_idx)
             , Type_env.modality modality ~of_:Type.exn ))
       in
       let args, bindings = sub_patterns pairs ~steps in
       ( node (Dynamic_exception { tag; arg_tys; modalities; args }) Type.exn
       , bindings ))
  | Record fields ->
    (match
       Members.record_fields t scope fields ~all_required:false ~expected ~loc
     with
     | Error error -> fail error (List.map fields ~f:snd)
     | Ok (record, (_ : Typed.Record_type.t), fields, (_ : bool)) ->
       let steps =
         List.map fields ~f:(fun ((field : Typed.Field_ref.t), _) ->
           let name = Typed.Field_ref.name field in
           Mode_shape.Path.Step.Part
             ( Field name
             , Type_env.field_modality scope.program.type_env name ~record ))
       in
       let patterns, bindings = sub_patterns (List.map fields ~f:snd) ~steps in
       ( node (Record (List.zip_exn (List.map fields ~f:fst) patterns)) record
       , bindings ))
  | Poly_variant (tag, arg) ->
    let arg, bindings =
      match arg with
      | None -> None, []
      | Some pattern ->
        let pattern, bindings =
          pattern_type
            t
            scope
            ~pattern
            ?expected:(row_entry expected `Variant ~label:tag)
        in
        Some pattern, Pattern_var.under (Part (Tag tag, Modality.id)) bindings
    in
    let arg_ty =
      Option.value_map arg ~default:Type.unit ~f:(fun pattern -> pattern.ty)
    in
    ( node (Poly_variant (tag, arg)) (Poly_row.variant t scope ~tag ~arg:arg_ty)
    , bindings )
  | Poly_record { fields; rest } ->
    Poly_row.report_duplicate_labels scope fields;
    let fields =
      List.map fields ~f:(fun (label, pattern) ->
        ( label.txt
        , pattern_type
            t
            scope
            ~pattern
            ?expected:(row_entry expected `Record ~label:label.txt) ))
    in
    let bindings =
      List.concat_map fields ~f:(fun (label, (_, bindings)) ->
        Pattern_var.under (Part (Label label, Modality.id)) bindings)
    in
    let fields =
      List.map fields ~f:(fun (label, (pattern, _)) -> label, pattern)
    in
    let tail, rest, rest_bindings =
      match rest with
      | Closed -> Type.REmpty, Typed.Pattern.Rest.Closed, []
      | Open -> Scope.fresh_row t scope, Open, []
      | Bind binder ->
        let tail = Scope.fresh_row t scope in
        let ident, var = bind binder (Fresh.record t tail) in
        tail, Bind ident, [ var ]
    in
    let row =
      Poly_row.present
        (List.map fields ~f:(fun (label, (pattern : Typed.Pattern.t)) ->
           label, pattern.ty))
        ~tail
    in
    ( node (Poly_record { fields; rest }) (Fresh.record t row)
    , bindings @ rest_bindings )
  | Exception pattern ->
    fail (Typecheck_error.create ~loc Misplaced_exception_pattern) [ pattern ]
  | Or (left, right) ->
    let left, left_vars = pattern_type t scope ~pattern:left ?expected in
    let right_alternative = Alternative.create left_vars in
    let right, right_vars =
      pattern_type'
        ~alternative:(Some right_alternative)
        t
        scope
        ~at
        ~pattern:right
        ?expected
    in
    (* The sides' types first, so that a variable's type is compared within
       them: [{`x = n; ..r} | {`y = n; ..r}] is an error about [r]. *)
    let same_type =
      Scope.unifies t scope ~ty1:left.ty ~ty2:right.ty ~loc:right.loc
    in
    Alternative.finish right_alternative t scope ~types:same_type;
    let right =
      if same_type then right else Typed.Pattern.error [ right ] ~loc:right.loc
    in
    ( node (Or (left, right)) left.ty
    , Pattern_var.alternatives left_vars right_vars )
;;

let pattern_type ?expected t scope ~at ~pattern =
  pattern_type' ?expected ~alternative:None t scope ~at ~pattern
;;
