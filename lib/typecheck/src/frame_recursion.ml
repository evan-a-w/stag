open! Import

module Instance = struct
  type t =
    { name : string
    ; argument : Module_path.t
    ; type_ : Frames.Instance_type.t -> Type.ty option
    }
end

module Pending = struct
  type t =
    { plan : Suspension_plan.t
    ; loc : Loc.t
    ; ty : Type.ty
    ; args : Type.ty list
    ; extension : Type.ty
    ; mutable extension_tail : Type.ty
    ; code_tys : Type.ty list
    ; binder_modes : Mode.Var.t list
    ; own_generic_modes : Int.Set.t
    ; instances : Instance.t list
    }

  let code_modes t = Scheme.modes t.code_tys @ t.binder_modes

  (* The types of [body]'s expressions and of the binders it binds or refers to
     ([arg]'s among them), and the modes those are bound at: all its code is
     lowered at. A pattern's type is its scrutinee's, or within it. Its own
     [let]s have generalised their modes already. *)
  let create
    plan
    ~loc
    ~ty
    ~args
    ~extension
    ~instances
    ~(arg : Typed.Pattern.t)
    ~body
    =
    let rec tys acc (e : Typed.Expr.t) =
      List.fold (Typed.Expr.sub_exprs e) ~init:(e.ty :: acc) ~f:tys
    in
    let binders = Typed.Expr.locals body in
    List.iter (Typed.Pattern.idents arg) ~f:(Hash_set.add binders);
    let infos =
      List.filter_map (Hash_set.to_list binders) ~f:Typed.Ident.find_info
    in
    let t =
      { plan
      ; loc
      ; ty
      ; args
      ; extension
      ; extension_tail = extension
      ; code_tys =
          (arg.ty :: tys [] body)
          @ List.map infos ~f:(fun (info : Typed.Ident_info.t) -> info.ty)
      ; binder_modes =
          List.filter_map infos ~f:(fun (info : Typed.Ident_info.t) ->
            info.mode)
      ; own_generic_modes = Int.Set.empty
      ; instances
      }
    in
    { t with
      own_generic_modes =
        List.filter (code_modes t) ~f:Mode.Var.is_generic
        |> List.map ~f:Mode.Var.id
        |> Int.Set.of_list
    }
  ;;

  let coroutine_id t = Suspension_plan.coroutine_id t.plan
end

let held_idents plan =
  Suspension_plan.captures plan
  @ List.concat_map (Suspension_plan.suspensions plan) ~f:(fun s -> s.live)
;;

let ty_of ident =
  Option.map (Typed.Ident.find_info ident) ~f:(fun info -> info.ty)
;;

let held_tys plan = List.filter_map (held_idents plan) ~f:ty_of

(* The abstract types of the implicit parameters of the code around the literal
   that what its frame holds by value has, which its instances give it as they
   give its variables. *)
let self_types fresh plan =
  let found = Queue.create () in
  List.iter (held_idents plan) ~f:(fun ident ->
    if not
         (Suspension_plan.is_instance plan ident
          || Suspension_plan.is_polymorphic ident)
    then
      Option.iter (ty_of ident) ~f:(fun ty ->
        ignore
          (Type.rewrite_cons
             ty
             ~id:(fun () -> Fresh.id fresh)
             ~needs_rewrite:(fun (name : Canonical_name.t) ->
               Module_path.is_self name.module_)
             ~rewrite_con:(fun ~expanding:_ name args ->
               Queue.enqueue found (name, not (List.is_empty args));
               `Unchanged)
           : Type.ty)));
  Queue.to_list found
  |> List.dedup_and_sort ~compare:[%compare: Canonical_name.t * bool]
;;

let var_ids reached =
  List.filter_map reached ~f:(function
    | Scheme.Reached.Ty var -> Some var.Type.id
    | Row var -> Some var.Type.id
    | Presence _ -> None)
  |> Int.Set.of_list
;;

let presence_ids reached =
  List.filter_map reached ~f:(function
    | Scheme.Reached.Presence var -> Some var.Type.id
    | Ty _ | Row _ -> None)
  |> Int.Set.of_list
;;

(* After the extensions of [pending] have their variables of rank above [rank]:
   whether its code has others, which its instances then run at the types of
   where they are made, not given by their frames' arguments. *)
let mark_site_dependent ~frames (pending : Pending.t) ~rank =
  let id = Pending.coroutine_id pending in
  if Frames.resumes_by_type frames id
  then (
    let mentioned = Scheme.free_vars (pending.extension :: pending.args) in
    let tys = var_ids mentioned in
    let presences = presence_ids mentioned in
    if List.exists
         (Scheme.reached_vars ~rank:(rank + 1) pending.code_tys)
         ~f:(function
           | Scheme.Reached.Ty var -> not (Set.mem tys var.Type.id)
           | Row var -> not (Set.mem tys var.Type.id)
           | Presence var -> not (Set.mem presences var.Type.id))
    then Frames.mark_resumed_through_frame frames id)
;;

(* The variables of what the frame holds that are its own: of a rank above
   [rank], and not of its arguments, its extension so far included. *)
let own_vars fresh (pending : Pending.t) ~rank =
  let mentioned =
    var_ids (Scheme.free_vars (pending.extension :: pending.args))
  in
  Scheme.reached_vars ~rank:(rank + 1) (held_tys pending.plan)
  |> List.filter_map ~f:(function
    | Scheme.Reached.Ty var when not (Set.mem mentioned var.Type.id) ->
      Some (Type.TVar var)
    | Row var when not (Set.mem mentioned var.Type.id) ->
      Some (Fresh.record fresh (RVar var))
    | Ty _ | Row _ | Presence _ -> None)
;;

let bind_tail fresh (pending : Pending.t) ty =
  match Unify.unify_ty fresh ~ty1:pending.extension_tail ~ty2:ty with
  | Ok () -> ()
  | Error error ->
    raise_s
      [%message
        "Frame_recursion: a frame's extension is not a variable"
          (error : Unification_error.t)]
;;

(* The tail is left of [rank], so that the [let] does not generalise it: those
   around it may add to it. *)
let extend fresh ~frames pending ~rank =
  List.iter pending ~f:(fun (pending : Pending.t) ->
    (match own_vars fresh pending ~rank with
     | [] -> Unify.lower_ty ~rank pending.extension_tail
     | vars ->
       let tail = Type.TVar (Fresh.var fresh ~rank) in
       bind_tail fresh pending (TTuple (vars @ [ tail ]));
       pending.extension_tail <- tail);
    mark_site_dependent ~frames pending ~rank)
;;

let rec strip_prefix segments ~prefix =
  match segments, prefix with
  | rest, [] -> Some rest
  | segment :: rest, p :: prefix when Module_path.Segment.equal segment p ->
    strip_prefix rest ~prefix
  | _ -> None
;;

(* The types of the implicit arguments of the code around the literal that its
   frame holds and its arguments do not give, last in its extension: those of
   its generic check's own abstract types it holds by value, which every
   specialisation's check gives too (the arguments' types in place of the
   abstract ones), so that the frame types of all agree. *)
let instance_types fresh ~frames (pending : Pending.t) =
  let id = Pending.coroutine_id pending in
  let generic =
    List.exists pending.instances ~f:(fun (instance : Instance.t) ->
      Module_path.is_self instance.argument)
  in
  let refs =
    if generic
    then (
      let refs =
        List.filter_map
          (self_types fresh pending.plan)
          ~f:(fun (name, applied) ->
            Option.bind (Option.some_if (not applied) ()) ~f:(fun () ->
              List.find_mapi
                pending.instances
                ~f:(fun param (instance : Instance.t) ->
                  Option.map
                    (strip_prefix
                       name.module_.segments
                       ~prefix:instance.argument.segments)
                    ~f:(fun segments ->
                      { Frames.Instance_type.param; segments; name = name.name })
                  |> Option.bind ~f:(fun ref ->
                    Option.some_if
                      (Module_path.Root.equal
                         name.module_.root
                         instance.argument.root)
                      ref))))
      in
      if not
           (Frames.instance_types frames id
            |> Option.exists ~f:(function
              | Frames.Instance_types.Constructors_held -> true
              | Held _ -> false))
      then Frames.record_instance_types frames id (Held refs);
      refs)
    else (
      match Frames.instance_types frames id with
      | Some (Held refs) -> refs
      | Some Constructors_held | None -> [])
  in
  List.filter_map refs ~f:(fun (ref : Frames.Instance_type.t) ->
    let%bind.Option instance = List.nth pending.instances ref.param in
    instance.type_ ref)
;;

let close fresh ~frames (pending : Pending.t) =
  bind_tail
    fresh
    pending
    (TTuple
       (own_vars fresh pending ~rank:0 @ instance_types fresh ~frames pending));
  Frames.close_literal frames (Pending.coroutine_id pending) ~id:(fun () ->
    Fresh.id fresh);
  mark_site_dependent ~frames pending ~rank:0
;;

let is_indirection name =
  Canonical_name.equal name Prelude_name.box
  ||
  match Builtin_type.find_kind name with
  | Some (Ptr | Array | Box | Offset | Raw_ptr) -> true
  | Some _ | None -> false
;;

(* Whether a value of [ty] holds the frame of [id] by value: directly, or within
   what another frame it holds by value holds. [within] are the frames being
   looked into: one held again within itself is infinite too, but is reported at
   its own literal. *)
let holds_frame type_env fresh ~frames ~id ty =
  let rec go ~within ~seen (ty : Type.ty) =
    let ty = Type.canonical_ty ty in
    if List.mem seen ty ~equal:phys_equal
    then false
    else (
      let seen = ty :: seen in
      let go = go ~within ~seen in
      match ty with
      | TFrame { id = Literal literal; args } ->
        if Coroutine_id.equal literal id
        then true
        else if List.mem within literal ~equal:Coroutine_id.equal
        then false
        else (
          match Frames.find_literal frames literal with
          | None -> List.exists args ~f:go
          | Some info ->
            (match Coroutine_frame_info.held_at info fresh ~args with
             | Some held ->
               List.exists held ~f:(fun (_, ty) ->
                 go_in ~within:(literal :: within) ty)
             | None -> false))
      | TFrame { id = Sealed _; args } ->
        (match Frames.resolve frames ~id:(fun () -> Fresh.id fresh) ty with
         | TFrame { id = Sealed _; _ } -> List.exists args ~f:go
         | resolved -> go resolved)
      | TCoroutine { frame; _ } -> go frame
      | TTuple tys -> List.exists tys ~f:go
      | TCon (name, _) when is_indirection name -> false
      | TCon (name, args) ->
        let by_value =
          match Type_env.sized_params type_env name with
          | Some sized -> fun index -> Set.mem sized index
          | None -> fun _ -> true
        in
        List.existsi args ~f:(fun index (arg : Type.arg) ->
          by_value index
          &&
          match arg with
          | ATy ty -> go ty
          | _ -> false)
      | TRecord { row; _ } | TVariant { row; _ } -> row_holds ~within ~seen row
      | TArrow _ | TCode _ | TVar _ | TPackage _ | TImplicit _ -> false)
  and go_in ~within ty = go ~within ~seen:[] ty
  and row_holds ~within ~seen (row : Type.row) =
    match Type.canonical_row row with
    | RExtend (_, _, _, _, ty, rest) ->
      go ~within ~seen ty || row_holds ~within ~seen rest
    | REmpty | RVar _ -> false
  in
  go_in ~within:[ id ] ty
;;

let check type_env fresh ~frames ({ plan; _ } : Pending.t) ~report =
  let id = Suspension_plan.coroutine_id plan in
  let reported = Typed.Ident.Hash_set.create () in
  List.iter (Suspension_plan.suspensions plan) ~f:(fun suspension ->
    List.iter suspension.live ~f:(fun ident ->
      match Typed.Ident.find_info ident with
      | Some info
        when (not (Hash_set.mem reported ident))
             && holds_frame type_env fresh ~frames ~id info.ty ->
        Hash_set.add reported ident;
        report
          (Typecheck_error.create
             ~loc:suspension.loc
             (Recursive_frame
                { name = Typed.Ident.to_string ident; ty = info.ty }))
      | Some _ | None -> ()))
;;

(* The type constructors with parameters of the implicit parameters of the code
   around [pending] that its generic check's frame holds values of: a frame
   variable can't stand for one, so the frame is no one layout. *)
let held_instance_constructors fresh (pending : Pending.t) =
  if not
       (List.exists pending.instances ~f:(fun (instance : Instance.t) ->
          Module_path.is_self instance.argument))
  then []
  else
    List.filter_map (self_types fresh pending.plan) ~f:(fun (name, applied) ->
      if not applied
      then None
      else
        List.find_map pending.instances ~f:(fun (instance : Instance.t) ->
          let%bind.Option segments =
            strip_prefix
              name.module_.segments
              ~prefix:instance.argument.segments
          in
          Option.some_if
            (Module_path.Root.equal name.module_.root instance.argument.root)
            { Typecheck_error.Instance_type_name.param = instance.name
            ; segments = List.map segments ~f:Module_path.Segment.name
            ; name = name.name
            }))
;;

let finish type_env fresh ~frames pending ~report =
  List.iter pending ~f:(fun (pending : Pending.t) ->
    match held_instance_constructors fresh pending with
    | [] -> ()
    | types ->
      Frames.record_instance_types
        frames
        (Pending.coroutine_id pending)
        Constructors_held;
      report
        (Typecheck_error.create
           ~loc:pending.loc
           (Coroutine_holds_instance_type_constructor { types })));
  List.iter pending ~f:(close fresh ~frames);
  List.iter pending ~f:(check type_env fresh ~frames ~report)
;;

let generalized ~frames pending =
  List.iter pending ~f:(fun (pending : Pending.t) ->
    let id = Pending.coroutine_id pending in
    if Frames.resumes_by_type frames id
    then (
      let named =
        Scheme.modes [ pending.ty ]
        |> List.map ~f:Mode.Var.id
        |> Int.Set.of_list
      in
      if List.exists (Pending.code_modes pending) ~f:(fun var ->
           let id = Mode.Var.id var in
           Mode.Var.is_generic var
           && (not (Set.mem pending.own_generic_modes id))
           && not (Set.mem named id))
      then Frames.mark_resumed_through_frame frames id))
;;
