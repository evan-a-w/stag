open! Import

let seal_val fresh type_env ~viewpoint ~value ~wildcards ty =
  let variances =
    Param_variance.of_frames
      ~con:(Type_env.variances ~viewpoint type_env)
      (List.map wildcards ~f:(fun (wildcard : Frame_wildcard.t) -> wildcard.var))
      ty
  in
  let wildcards = List.zip_exn wildcards variances in
  let sealed =
    List.filter_mapi wildcards ~f:(fun index -> function
      | wildcard, (Variance.Covariant | Invariant) -> Some (index, wildcard)
      | _, (Contravariant | Bivariant) -> None)
  in
  if not (List.is_empty sealed)
  then (
    let sealed_ids =
      Int.Set.of_list
        (List.map sealed ~f:(fun (_, (wildcard : Frame_wildcard.t)) ->
           wildcard.var.id))
    in
    let args =
      List.filter_map (Type.ty_vars ty) ~f:(fun var ->
        Option.some_if (not (Set.mem sealed_ids var.id)) (Type.TVar var))
    in
    List.iter sealed ~f:(fun (index, { var; ability; loc = _ }) ->
      let frame = Type.TFrame { id = Sealed { value; index; ability }; args } in
      match Unify.unify_ty fresh ~ty1:(TVar var) ~ty2:frame with
      | Ok () -> ()
      | Error error ->
        raise_s
          [%message
            "Frame_seal: a fresh frame variable is any frame"
              (error : Unification_error.t)]));
  List.filter_map wildcards ~f:(fun ((wildcard : Frame_wildcard.t), variance) ->
    match wildcard.ability, variance with
    | Opaque, _ | (Free | Copy), (Covariant | Invariant) -> None
    | (Free | Copy), (Contravariant | Bivariant) ->
      Some (Typecheck_error.create ~loc:wildcard.loc Frame_ability_unsealed))
;;

module Abstract_types = struct
  type t =
    { witnesses : Frame_witness.t option Canonical_name.Table.t
    ; reported : Canonical_name.Hash_set.t
    }

  let create () =
    { witnesses = Canonical_name.Table.create ()
    ; reported = Canonical_name.Hash_set.create ()
    }
  ;;

  let add t name = Hashtbl.set t.witnesses ~key:name ~data:None

  let infer t name witness =
    Hashtbl.set t.witnesses ~key:name ~data:(Some witness)
  ;;

  let reported t name = Hash_set.add t.reported name

  let undetermined t =
    Hashtbl.filter_mapi t.witnesses ~f:(fun ~key ~data ->
      match data with
      | None when not (Hash_set.mem t.reported key) -> Some ()
      | None | Some _ -> None)
    |> Hashtbl.keys
  ;;
end

module Opened = struct
  module Frame = struct
    type t =
      { id : Frame_id.t
      ; index : int
      ; args : Type.ty list
      ; var : Type.ty
      }
  end

  module Abstract = struct
    type t =
      { name : Canonical_name.t
      ; args : Type.ty list
      ; var : Type.ty
      }
  end

  type t =
    { ty : Type.ty
    ; frames : Frame.t list
    ; abstracts : Abstract.t list (** In order of occurrence. *)
    }

  let ty t = t.ty

  let frames_at t ~got =
    let found = Queue.create () in
    Type_match.walk
      ~expand:(fun _ _ -> None)
      { Type_match.Handlers.noop with
        ty_var =
          (fun var other ->
            match other with
            | Some other ->
              List.iter t.frames ~f:(fun (frame : Frame.t) ->
                match Type.canonical_ty frame.var with
                | TVar var' when Type.Id.equal var.id var'.id ->
                  Queue.enqueue found (var.id, other)
                | _ -> ())
            | None -> ())
      }
      (ATy t.ty)
      ~other:(Some (ATy got));
    Queue.to_list found
  ;;

  let literal_of ty =
    match Type.canonical_ty ty with
    | TFrame { id = Literal id; _ } -> Some id
    | _ -> None
  ;;

  let literals_at_sealed t ~got =
    List.filter_map (frames_at t ~got) ~f:(fun (_, other) ->
      Option.map (literal_of other) ~f:(fun id -> id, other))
    |> List.dedup_and_sort ~compare:(fun (a, _) (b, _) ->
      Coroutine_id.compare a b)
  ;;

  let ty_with_literals fresh t ~got literals =
    let ty_map =
      List.fold
        (frames_at t ~got)
        ~init:Int.Map.empty
        ~f:(fun map (id, other) ->
          match literal_of other with
          | Some literal
            when List.mem literals literal ~equal:Coroutine_id.equal ->
            (* Not [other] itself, nor a variable: it names [got]'s own implicit
               parameters' types, which [t]'s are not. *)
            Map.set map ~key:id ~data:Type.error
          | Some _ | None -> map)
    in
    Type_match.Matched.apply
      { Type_match.Matched.empty with ty_map }
      ~fresh_id:(fun () -> Fresh.id fresh)
      t.ty
  ;;
end

let ty_args (args : Type.arg list) =
  Option.all
    (List.map args ~f:(function
      | ATy ty -> Some ty
      | ARow _ | AMode _ -> None))
;;

let open_abstract_types fresh ~rank ~abstract_types ty =
  let abstracts = Queue.create () in
  let ty =
    Type.rewrite_cons
      ty
      ~id:(fun () -> Fresh.id fresh)
      ~needs_rewrite:(Hashtbl.mem abstract_types.Abstract_types.witnesses)
      ~rewrite_con:(fun ~expanding:_ name args ->
        match Hashtbl.find abstract_types.witnesses name, ty_args args with
        | Some (Some witness), Some args ->
          `Replace
            (Frame_witness.instantiate
               witness
               ~id:(fun () -> Fresh.id fresh)
               args)
        | Some None, Some args ->
          let var = Type.TVar (Fresh.var fresh ~rank) in
          Queue.enqueue abstracts { Opened.Abstract.name; args; var };
          `Replace var
        | None, _ | Some _, None -> `Unchanged)
  in
  ty, Queue.to_list abstracts
;;

let open_ fresh ~rank ~value ~abstract_types ty =
  let ty, abstracts = open_abstract_types fresh ~rank ~abstract_types ty in
  let frames = Frame_id.Table.create () in
  let needs_rewrite : Frame_id.t -> bool = function
    | Sealed { value = value'; _ } -> Canonical_name.equal value value'
    | Literal _ -> false
  in
  let ty =
    Type.rewrite_frames
      ty
      ~id:(fun () -> Fresh.id fresh)
      ~needs_rewrite
      ~rewrite_frame:(fun id args ->
        (* Every occurrence of one sealed frame of a [val] has the same
           arguments: the [val]'s type variables. *)
        let frame : Opened.Frame.t =
          Hashtbl.find_or_add frames id ~default:(fun () ->
            let index =
              match id with
              | Sealed { index; _ } -> index
              | Literal _ -> raise_s [%message "Frame_seal.open_: a literal"]
            in
            { Opened.Frame.id
            ; index
            ; args
            ; var = Type.TVar (Fresh.var fresh ~rank)
            })
        in
        frame.var)
  in
  { Opened.ty
  ; frames =
      Hashtbl.data frames
      |> List.sort ~compare:(fun (a : Opened.Frame.t) b ->
        Int.compare a.index b.index)
  ; abstracts
  }
;;

(* [definition] over [params] (distinct unbound variables): [None] if it reaches
   any other variable. *)
let witness fresh ~params definition =
  let ids =
    Int.Set.of_list (List.map params ~f:(fun (v : _ Type.Var.t) -> v.id))
  in
  let closed =
    Type.iter_ty
      { ty =
          (fun ~guarded:_ var -> if Set.mem ids var.id then Ok () else Error ())
      ; row = (fun ~guarded:_ _ -> Error ())
      ; presence = (fun ~guarded:_ _ -> Error ())
      ; mode = (fun _ -> Ok ())
      }
      definition
  in
  match closed with
  | Error () -> None
  | Ok () ->
    let params' =
      List.map params ~f:(fun (_ : _ Type.Var.t) ->
        Type.Var.create (Fresh.id fresh) Generic)
    in
    Some
      { Frame_witness.params = params'
      ; definition =
          Frame_witness.instantiate
            { params; definition }
            ~id:(fun () -> Fresh.id fresh)
            (List.map params' ~f:(fun var -> Type.TVar var))
      }
;;

let distinct_vars args =
  let vars =
    List.filter_map args ~f:(fun arg ->
      match Type.canonical_ty arg with
      | TVar ({ state = Unbound _; _ } as var) -> Some var
      | _ -> None)
  in
  Option.some_if
    (List.length vars = List.length args
     && not
          (List.contains_dup vars ~compare:(fun (a : _ Type.Var.t) b ->
             Int.compare a.id b.id)))
    vars
;;

(* The implementation gives the sealed frame itself, as a module seen through
   its own signature does. *)
let is_itself (frame : Opened.Frame.t) ~params =
  match Type.canonical_ty frame.var with
  | TFrame { id; args } ->
    Frame_id.equal id frame.id
    &&
      (match
         List.for_all2 args params ~f:(fun arg (param : _ Type.Var.t) ->
           match Type.canonical_ty arg with
           | TVar var -> var.id = param.id
           | _ -> false)
       with
      | Ok same -> same
      | Unequal_lengths -> false)
  | _ -> false
;;

module Found = struct
  type t =
    { frames : (Frame_id.t * Frame_witness.t) list
    ; abstract_types : (Canonical_name.t * Frame_witness.t) list
    }
end

module Not_found = struct
  type t =
    | Frame of int
    | Abstract_type of Canonical_name.t
end

let frame_witnesses fresh (opened : Opened.t) =
  List.fold_result opened.frames ~init:[] ~f:(fun acc frame ->
    match distinct_vars frame.args with
    | None -> Error (Not_found.Frame frame.index)
    | Some params when is_itself frame ~params -> Ok acc
    | Some params ->
      (match witness fresh ~params (Type.canonical_ty frame.var) with
       | None -> Error (Not_found.Frame frame.index)
       | Some witness -> Ok ((frame.id, witness) :: acc)))
  |> Result.map ~f:List.rev
;;

(* The first occurrence of each abstract type defines it; every other must be
   that definition at its arguments. *)
let abstract_type_witnesses fresh (opened : Opened.t) =
  List.fold_result
    opened.abstracts
    ~init:Canonical_name.Map.empty
    ~f:(fun found ({ name; args; var } : Opened.Abstract.t) ->
      let not_found = Not_found.Abstract_type name in
      match Map.find found name with
      | Some witness ->
        Unify.unify_ty
          fresh
          ~ty1:var
          ~ty2:
            (Frame_witness.instantiate
               witness
               ~id:(fun () -> Fresh.id fresh)
               args)
        |> Result.map ~f:(fun () -> found)
        |> Result.map_error ~f:(fun (_ : Unification_error.t) -> not_found)
      | None ->
        let%bind.Result params =
          Result.of_option (distinct_vars args) ~error:not_found
        in
        let%map.Result witness =
          Result.of_option
            (witness fresh ~params (Type.canonical_ty var))
            ~error:not_found
        in
        Map.set found ~key:name ~data:witness)
  |> Result.map ~f:Map.to_alist
;;

let witnesses fresh opened =
  let%bind.Result frames = frame_witnesses fresh opened in
  let%map.Result abstract_types = abstract_type_witnesses fresh opened in
  { Found.frames; abstract_types }
;;
