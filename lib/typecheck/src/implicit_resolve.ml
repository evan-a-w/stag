open! Import

let max_depth = 64

module Local_implicit = struct
  type source =
    | Param of
        { name : string
        ; self : int
        ; lm : Local_module.t
        }
    | Local_struct of
        { name : string
        ; lm : Local_module.t
        }
    | Static_alias of
        { name : string
        ; path : Module_path.t
        }

  type t =
    { name : string
    ; source : source
    ; sig_ : Compiled_sig.t
    ; named_sigs : Canonical_name.Set.t
    ; direct_sigs : Canonical_name.Set.t
    ; type_params : (string * Type.arg) list
    ; implicit_params : Compiled_sig.Param.t list
    ; loc : Loc.t
    }
end

module Synth_kind = struct
  type t =
    | Free
    | Copy
  [@@deriving compare, equal, hash, sexp_of]
end

module Synthesized = struct
  type t =
    { sig_name : Canonical_name.t
    ; kind : Synth_kind.t
    ; target_ty : Type.ty
    ; plan : plan
    }

  and plan =
    | Trivial
    | Box_free of
        { elem_ty : Type.ty
        ; elem_resolved : resolved
        }
    | Box_copy of
        { elem_ty : Type.ty
        ; elem_resolved : resolved
        }
    | Tuple of { elems : (Type.ty * resolved option) list }
    | Record of
        { struct_id : int
        ; fields : (string * Type.ty * resolved option) list
        }
    | Variant of
        { struct_id : int
        ; tags : (string * Type.ty * resolved option) list
        }
    | Open_row of
        { is_variant : bool
        ; tail_var : (Type.row, Type.bound) Type.Var.t
        }
    | Recursive_self of int
    | Coroutine_frame of
        { layout : Frame_decl.Layout.t
        ; held : (Type.ty * resolved option) list
        } (** A coroutine frame, by what it holds. *)
    | Sealed_frame of
        { frame : Frame_id.t
        ; args : (Type.ty * resolved option) list
        }
    (** A frame its signature seals [[_ : Copy]] (or [Free]): by the instance
        its implementation's frame has, given those of what it is over ([args]),
        built once the program's seals are all matched
        ([Program_env.frame_instance]). *)
    | Frame_arg of int
    (** In the instance of a sealed frame's implementation, that of what it is
        over, numbered from 0: [subst_frame_args] replaces it. *)

  and resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : resolved list
        }
    | Local of
        { name : string
        ; lm : (Local_module.t[@sexp.opaque])
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of t
  [@@deriving sexp_of]
end

module Resolved = struct
  type t = Synthesized.resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : t list
        }
    | Local of
        { name : string
        ; lm : Local_module.t
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of Synthesized.t

  module Key = struct
    module T = struct
      type plan_key =
        | Trivial
        | Box_free of t
        | Box_copy of t
        | Tuple of t option list
        | Record of (string * t option) list
        | Variant of (string * t option) list
        | Open_row of bool
        | Recursive_self of int
        | Coroutine_frame of t option list
        | Sealed_frame of Frame_id.t * t option list
        | Frame_arg of int

      and t =
        | Static of Module_path.t
        | Apply_implicit of Module_path.t * t list
        | Local of Module_path.t
        | Synthesized of Synth_kind.t * Type_key.t * plan_key
      [@@deriving compare, equal, hash, sexp_of]
    end

    include T
    include Hashable.Make_plain (T)
  end

  let synth_sub_resolved (plan : Synthesized.plan) : t list =
    match plan with
    | Trivial | Open_row _ | Recursive_self _ | Frame_arg _ -> []
    | Box_free { elem_resolved; _ } | Box_copy { elem_resolved; _ } ->
      [ elem_resolved ]
    | Tuple { elems }
    | Coroutine_frame { held = elems; _ }
    | Sealed_frame { args = elems; _ } -> List.filter_map elems ~f:snd
    | Record { fields; _ } -> List.filter_map fields ~f:(fun (_, _, r) -> r)
    | Variant { tags; _ } -> List.filter_map tags ~f:(fun (_, _, r) -> r)
  ;;

  let rec key = function
    | Static path -> Key.Static path
    | Apply_implicit { functor_path; args } ->
      Key.Apply_implicit (functor_path, List.map args ~f:key)
    | Local { lm; _ } -> Key.Local lm.path
    | Synthesized { kind; target_ty; plan; _ } ->
      Key.Synthesized (kind, Type_key.of_ty target_ty, plan_key plan)

  and plan_key (plan : Synthesized.plan) : Key.plan_key =
    let keyed_entries entries =
      List.map entries ~f:(fun (label, _, r_opt) ->
        label, Option.map r_opt ~f:key)
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    in
    match plan with
    | Trivial -> Trivial
    | Box_free { elem_resolved; _ } -> Box_free (key elem_resolved)
    | Box_copy { elem_resolved; _ } -> Box_copy (key elem_resolved)
    | Tuple { elems } ->
      Tuple (List.map elems ~f:(fun (_, r_opt) -> Option.map r_opt ~f:key))
    | Record { fields; _ } -> Record (keyed_entries fields)
    | Variant { tags; _ } -> Variant (keyed_entries tags)
    | Open_row { is_variant; _ } -> Open_row is_variant
    | Coroutine_frame { held; _ } ->
      Coroutine_frame
        (List.map held ~f:(fun (_, r_opt) -> Option.map r_opt ~f:key))
    | Sealed_frame { frame; args } ->
      Sealed_frame
        (frame, List.map args ~f:(fun (_, r_opt) -> Option.map r_opt ~f:key))
    | Frame_arg i -> Frame_arg i
    | Recursive_self id -> Recursive_self id
  ;;

  let rec subst_frame_args t ~args =
    let opt = Option.map ~f:(subst_frame_args ~args) in
    match t with
    | Static _ | Local _ -> t
    | Apply_implicit { functor_path; args = applied } ->
      Apply_implicit
        { functor_path; args = List.map applied ~f:(subst_frame_args ~args) }
    | Synthesized ({ plan; _ } as synth) ->
      let entries = List.map ~f:(fun (label, ty, r) -> label, ty, opt r) in
      let pairs = List.map ~f:(fun (ty, r) -> ty, opt r) in
      (match plan with
       | Frame_arg i ->
         (match List.nth_exn args i with
          | Some r -> r
          | None -> Synthesized { synth with plan = Trivial })
       | Trivial | Open_row _ | Recursive_self _ -> t
       | Box_free { elem_ty; elem_resolved } ->
         Synthesized
           { synth with
             plan =
               Box_free
                 { elem_ty
                 ; elem_resolved = subst_frame_args elem_resolved ~args
                 }
           }
       | Box_copy { elem_ty; elem_resolved } ->
         Synthesized
           { synth with
             plan =
               Box_copy
                 { elem_ty
                 ; elem_resolved = subst_frame_args elem_resolved ~args
                 }
           }
       | Tuple { elems } ->
         Synthesized { synth with plan = Tuple { elems = pairs elems } }
       | Record { struct_id; fields } ->
         Synthesized
           { synth with plan = Record { struct_id; fields = entries fields } }
       | Variant { struct_id; tags } ->
         Synthesized
           { synth with plan = Variant { struct_id; tags = entries tags } }
       | Coroutine_frame { layout; held } ->
         Synthesized
           { synth with plan = Coroutine_frame { layout; held = pairs held } }
       | Sealed_frame { frame; args = over } ->
         Synthesized
           { synth with plan = Sealed_frame { frame; args = pairs over } })
  ;;

  let rec contains_local = function
    | Static _ -> false
    | Local _ -> true
    | Apply_implicit { args; _ } -> List.exists args ~f:contains_local
    | Synthesized { plan; _ } ->
      List.exists (synth_sub_resolved plan) ~f:contains_local
  ;;

  let rec contains_open_row = function
    | Static _ | Local _ -> false
    | Apply_implicit { args; _ } -> List.exists args ~f:contains_open_row
    | Synthesized { plan = Open_row _; _ } -> true
    | Synthesized { plan; _ } ->
      List.exists (synth_sub_resolved plan) ~f:contains_open_row
  ;;

  let rec to_string_hum = function
    | Static path -> Module_path.to_string_hum ~kind:`Module path
    | Local { name; _ } -> name
    | Synthesized { sig_name; target_ty; _ } ->
      sprintf
        "<synthesized %s for %s>"
        (Canonical_name.to_string_hum sig_name)
        (Type.to_string_hum target_ty)
    | Apply_implicit { functor_path; args } ->
      let head = Module_path.to_string_hum ~kind:`Module functor_path in
      let args =
        List.map args ~f:(fun a -> "(" ^ to_string_hum a ^ ")") |> String.concat
      in
      head ^ args
  ;;
end

module Evidence = Implicit_evidence

type solution = Resolved.t * Evidence.t

module Obligation = struct
  type t =
    { param_name : string
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; targets : (string * Type.ty) list
    ; loc : Loc.t
    }
end

module Active_goal = struct
  type t =
    { sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; targets : (string * Type_key.t) list
    }
  [@@deriving equal]

  let of_obligation (ob : Obligation.t) : t =
    { sig_name = ob.sig_name
    ; named_sigs = ob.named_sigs
    ; targets =
        List.map ob.targets ~f:(fun (name, ty) -> name, Type_key.of_ty ty)
        |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    }
  ;;
end

module Fallback = struct
  module Sub = struct
    type t =
      { label : string option
      ; where : string
      ; ob : Obligation.t
      }
  end

  type outcome =
    [ `Synthesized of Synthesized.t * Evidence.shape * Evidence.t list
    | `Refused of string
    | `Not_applicable
    ]

  type t =
    depth:int
    -> resolve:
         (depth:int
          -> shape:Evidence.shape
          -> Sub.t list
          -> ( solution list
               , [ `Failed of string * Typecheck_error.t | `Invalid ] )
               Result.t)
    -> Fresh.t
    -> Program_env.t
    -> viewpoint:Module_scope.t
    -> Obligation.t
    -> outcome

  let none ~depth:_ ~resolve:_ _ _ ~viewpoint:_ _ = `Not_applicable
end

module Context = struct
  type t =
    { fresh : Fresh.t
    ; program : Program_env.t
    ; viewpoint : Module_scope.t
    ; local_implicits : Local_implicit.t list list
    ; find_local_module_by_path : Module_path.t -> Local_module.t option
    ; rank : Type.Rank.t
    ; fallback : Fallback.t
    }
end

let display_sig_name (ob : Obligation.t) =
  match ob.sig_name with
  | Some cn -> Canonical_name.to_string_hum cn
  | None ->
    (match Set.min_elt ob.named_sigs with
     | Some cn -> Canonical_name.to_string_hum cn
     | None -> ob.param_name)
;;

let display_targets (targets : (string * Type.ty) list) =
  let printer = Type.Printer.create () in
  match targets with
  | [] -> ""
  | [ (_, ty) ] -> Type.Printer.ty printer ty
  | _ ->
    List.map targets ~f:(fun (name, ty) ->
      sprintf "%s = %s" name (Type.Printer.ty printer ty))
    |> String.concat ~sep:", "
;;

let is_bare_unbound_var (ty : Type.ty) =
  match Type.canonical_ty ty with
  | TVar { state = Unbound _; _ } -> true
  | _ -> false
;;

let is_error_ty (ty : Type.ty) =
  match Type.canonical_ty ty with
  | TCon (cn, _) -> Canonical_name.equal cn (Builtin_type.name Error)
  | _ -> false
;;

module Protected_vars = struct
  type t =
    { tys : (Type.ty, Nothing.t) Type.Var.t list
    ; rows : (Type.row, Type.bound) Type.Var.t list
    ; presences : (Type.presence, Type.presence_bound) Type.Var.t list
    ; modes : Mode.Var.t list
    }

  let collect (tys : Type.ty list) : t =
    let ty = Int.Table.create () in
    let row = Int.Table.create () in
    let presence = Int.Table.create () in
    let modes = Int.Table.create () in
    let add table ~guarded:_ (v : (_, _) Type.Var.t) =
      (match v.state with
       | Unbound _ -> Hashtbl.set table ~key:v.id ~data:v
       | _ -> ());
      Ok ()
    in
    let mode v =
      if Option.is_some (Mode.Var.rank v)
      then Hashtbl.set modes ~key:(Mode.Var.id v) ~data:v;
      Ok ()
    in
    let iter : string Type.Iter.t =
      { ty = add ty; row = add row; presence = add presence; mode }
    in
    Type.iter_ty iter (TTuple tys) |> Result.ok_or_failwith;
    { tys = Hashtbl.data ty
    ; rows = Hashtbl.data row
    ; presences = Hashtbl.data presence
    ; modes = Hashtbl.data modes
    }
  ;;

  (* Verifies that every protected goal variable is STILL canonical-Unbound and
     that no two distinct protected goal variables were unified together. *)
  let preserved (t : t) : bool =
    let check_distinct_tys () =
      let seen = Int.Hash_set.create () in
      List.for_all t.tys ~f:(fun v ->
        match Type.canonical_ty (TVar v) with
        | TVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    let check_distinct_rows () =
      let seen = Int.Hash_set.create () in
      List.for_all t.rows ~f:(fun v ->
        match Type.canonical_row (RVar v) with
        | RVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    let check_distinct_presences () =
      let seen = Int.Hash_set.create () in
      List.for_all t.presences ~f:(fun v ->
        match Type.canonical_presence (PVar v) with
        | PVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    check_distinct_tys ()
    && check_distinct_rows ()
    && check_distinct_presences ()
  ;;
end

let min_unbound_rank (targets : (string * Type.ty) list) : Type.Rank.t option =
  let pv = Protected_vars.collect (List.map targets ~f:snd) in
  let min_rank acc rank =
    match acc with
    | None -> Some rank
    | Some prev -> Some (Int.min prev rank)
  in
  let acc =
    List.fold pv.tys ~init:None ~f:(fun acc v ->
      min_rank acc (Type.Var.rank_exn v))
  in
  let acc =
    List.fold pv.rows ~init:acc ~f:(fun acc v ->
      min_rank acc (Type.Var.rank_exn v))
  in
  let acc =
    List.fold pv.presences ~init:acc ~f:(fun acc v ->
      min_rank acc (Type.Var.rank_exn v))
  in
  List.fold pv.modes ~init:acc ~f:(fun acc v ->
    Option.fold (Mode.Var.rank v) ~init:acc ~f:min_rank)
;;

let sig_target_types ~mod_path (sig_ : Compiled_sig.t) : (string * Type.ty) list
  =
  match sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ } ->
        (match kind with
         | Alias rhs -> Some (name, rhs)
         | Abstract | Abstract_unsized | Variant _ | Record _ ->
           Some (name, Type.TCon (Canonical_name.create mod_path name, [])))
      | _ -> None)
;;

(* Extracts companion module paths from a target type: follows transparent
   abbreviations (recording each abbreviation's defining module) and the final
   canonical [TCon]'s defining module (plus capitalized prelude companion
   modules for builtin/prelude-root types such as [array] -> [prelude.Array]). *)
let prelude_result_cn = Canonical_name.prelude [] "result"

let builtin_prelude_companion (cn : Canonical_name.t) : Module_path.t option =
  match Builtin_type.find_kind cn with
  | Some Array -> Some (Module_path.prelude [ Name "Array" ])
  | Some Box -> Some (Module_path.prelude [ Name "Box" ])
  | Some Ptr -> Some (Module_path.prelude [ Name "Ptr" ])
  | Some Int -> Some (Module_path.prelude [ Name "Int" ])
  | Some Bool -> Some (Module_path.prelude [ Name "Bool" ])
  | Some Char -> Some (Module_path.prelude [ Name "Char" ])
  | Some String -> Some (Module_path.prelude [ Name "String" ])
  | Some Unit -> Some (Module_path.prelude [ Name "Unit" ])
  | Some (Exn | Exn_tag | Error | Offset | Raw_ptr) -> None
  | None ->
    if Canonical_name.equal cn Prelude_name.list
    then Some (Module_path.prelude [ Name "List" ])
    else if Canonical_name.equal cn Prelude_name.option
    then Some (Module_path.prelude [ Name "Option" ])
    else if Canonical_name.equal cn prelude_result_cn
    then Some (Module_path.prelude [ Name "Result" ])
    else None
;;

let companion_modules_of_ty (ty : Type.ty) : Module_path.t list =
  let seen_links = Int.Hash_set.create () in
  let acc = ref [] in
  let add path =
    if not (List.mem !acc path ~equal:Module_path.equal)
    then acc := path :: !acc
  in
  let rec walk (ty : Type.ty) =
    match ty with
    | TVar { id; state = Link target; abbreviation; _ } ->
      Option.iter abbreviation ~f:(fun ({ name = cn; _ } : Type.abbreviation) ->
        add cn.Canonical_name.module_);
      if Hash_set.strict_add seen_links id |> Hash_set.Ok_or_duplicate.is_ok
      then walk target
    | TCon (cn, _) ->
      add cn.module_;
      Option.iter (builtin_prelude_companion cn) ~f:add
    | TVar _
    | TArrow _
    | TTuple _
    | TCode _
    | TRecord _
    | TVariant _
    | TPackage _
    | TImplicit _
    | TCoroutine _
    | TFrame _ -> ()
  in
  walk ty;
  List.rev !acc
;;

module Candidate = struct
  type kind =
    | Static_entry of Implicit_entry.t
    | Local_entry of Local_implicit.t * Evidence.source

  let source = function
    | Static_entry e -> Evidence.Static e.path
    | Local_entry (_, source) -> source
  ;;

  let binder ~level slot (l : Local_implicit.t) =
    let alias =
      match l.source with
      | Static_alias { path; _ } -> Some path
      | Param _ | Local_struct _ -> None
    in
    Local_entry (l, Binder { level; slot; loc = l.loc; alias })
  ;;

  let companion
    ~(owner : [ `Target of string * int | `Sig of int * string ])
    (lm : Local_module.t)
    (e : Implicit_entry.t)
    =
    match Local_module.find_submodule lm [ e.name ] with
    | None -> Static_entry e
    | Some sub_lm ->
      let source : Evidence.source =
        match owner with
        | `Target (target, alias_depth) ->
          Target_companion { target; alias_depth; member = e.name }
        | `Sig (sig_index, sig_name) ->
          Sig_companion { sig_index; sig_name; member = e.name }
      in
      Local_entry
        ( { name = e.name
          ; source = Local_struct { name = e.name; lm = sub_lm }
          ; sig_ = e.sig_
          ; named_sigs = e.named_sigs
          ; direct_sigs = e.direct_sigs
          ; type_params = e.type_params
          ; implicit_params = e.implicit_params
          ; loc = e.loc
          }
        , source )
  ;;

  let display_name = function
    | Static_entry e -> Module_path.to_string_hum ~kind:`Module e.path
    | Local_entry (l, _) -> l.name
  ;;

  let named_sigs = function
    | Static_entry e -> e.named_sigs
    | Local_entry (l, _) -> l.named_sigs
  ;;

  let direct_sigs = function
    | Static_entry e -> e.direct_sigs
    | Local_entry (l, _) -> l.direct_sigs
  ;;

  let type_params = function
    | Static_entry e -> e.type_params
    | Local_entry (l, _) -> l.type_params
  ;;

  let implicit_params = function
    | Static_entry e -> e.implicit_params
    | Local_entry (l, _) -> l.implicit_params
  ;;

  let sig_ = function
    | Static_entry e -> e.sig_
    | Local_entry (l, _) -> l.sig_
  ;;

  let mod_path = function
    | Static_entry e -> e.path
    | Local_entry (l, _) ->
      (match l.source with
       | Param { self; _ } -> Module_path.self self []
       | Local_struct { lm; _ } -> lm.path
       | Static_alias { path; _ } -> path)
  ;;

  let make_resolved kind sub_args : Resolved.t =
    match kind, sub_args with
    | Static_entry e, [] -> Static e.path
    | Static_entry e, _ :: _ ->
      Apply_implicit { functor_path = e.path; args = sub_args }
    | Local_entry ({ source = Static_alias { path; _ }; _ }, _), [] ->
      Static path
    | Local_entry ({ source = Static_alias { path; _ }; _ }, _), _ :: _ ->
      Apply_implicit { functor_path = path; args = sub_args }
    | ( Local_entry
          ( { name; source = Param { lm; _ } | Local_struct { lm; _ }; sig_; _ }
          , _ )
      , [] ) -> Local { name; lm; sig_ }
    | Local_entry ({ name; _ }, _), _ :: _ ->
      raise_s
        [%message
          "Implicit_resolve: local struct cannot have implicit parameters"
            (name : string)]
  ;;
end

let matches_obligation_sig (ob : Obligation.t) (cand : Candidate.kind) =
  let cand_sigs = Candidate.named_sigs cand in
  match ob.sig_name with
  | Some cn -> Set.mem cand_sigs cn
  | None ->
    if not (Set.is_empty ob.named_sigs)
    then Set.is_subset ob.named_sigs ~of_:cand_sigs
    else (
      match cand with
      | Local_entry _ -> true
      | Static_entry _ -> false)
;;

let matches_obligation_direct (ob : Obligation.t) (cand : Candidate.kind) =
  let cand_direct = Candidate.direct_sigs cand in
  match ob.sig_name with
  | Some cn -> Set.mem cand_direct cn
  | None ->
    if not (Set.is_empty ob.named_sigs)
    then Set.is_subset ob.named_sigs ~of_:cand_direct
    else false
;;

type match_outcome =
  | Matched of solution
  | Head_mismatch
  | Head_matched_sub_failed of string
  | Output_mismatch of string
  (** Its inputs are the goal's, so it is the instance, but a target it
      determines is not: no other instance may be chosen instead. *)

let format_sub_failure ~cand_name (err : Typecheck_error.t) =
  match err.kind with
  | No_implicit_found { sig_name; target_types; trace = []; _ } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf "via %s, missing %s%s" cand_name sig_name t
  | No_implicit_found { trace = first :: _; _ } ->
    sprintf "via %s, %s" cand_name first
  | Ambiguous_implicit { sig_name; target_types; candidates } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "via %s, ambiguous %s%s (%s)"
      cand_name
      sig_name
      t
      (String.concat ~sep:", " candidates)
  | Implicit_resolution_depth_exceeded { sig_name; target_types; limit } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "via %s, depth limit (%d) exceeded for %s%s"
      cand_name
      limit
      sig_name
      t
  | Already_reported _ -> sprintf "via %s, type error" cand_name
  | _ -> sprintf "via %s, %s" cand_name (Typecheck_error.message err)
;;

let instantiate_types
  fresh
  ~type_env
  ~rank
  tparams
  (iparams : Compiled_sig.Param.t list)
  sig_
  =
  if List.is_empty tparams
  then iparams, sig_
  else (
    let params = List.map tparams ~f:snd in
    let fresh_args =
      Local_module.fresh_type_args
        fresh
        ~type_env
        ~modes:(Fresh.modes fresh)
        ~rank
        params
    in
    let subst_ty ty =
      Compiled_sig.substitute_params fresh ~params ~args:fresh_args ty
    in
    ( List.map iparams ~f:(fun p ->
        { p with sig_ = Compiled_sig.map_types subst_ty p.sig_ })
    , Compiled_sig.map_types subst_ty sig_ ))
;;

let instantiate_candidate (ctx : Context.t) ~loc (cand : Candidate.kind)
  : Compiled_sig.t * Obligation.t list
  =
  let fresh = ctx.fresh in
  let rank = ctx.rank in
  let iparams, sig_ =
    instantiate_types
      fresh
      ~type_env:ctx.program.type_env
      ~rank
      (Candidate.type_params cand)
      (Candidate.implicit_params cand)
      (Candidate.sig_ cand)
  in
  let rec inst_iparams
    (remaining : Compiled_sig.Param.t list)
    (cur_sig : Compiled_sig.t)
    acc_obs
    =
    match remaining with
    | [] -> cur_sig, List.rev acc_obs
    | param :: rest ->
      let param_path = Module_path.self param.self [] in
      let cn_to_var = Canonical_name.Table.create () in
      let targets =
        match param.sig_ with
        | Functor _ -> []
        | Sig { items; _ } ->
          List.filter_map items ~f:(function
            | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ }
              ->
              let cn = Canonical_name.create param_path name in
              (match kind with
               | Abstract | Abstract_unsized ->
                 let var = Fresh.var fresh ~rank in
                 (match kind with
                  | Abstract -> Package_sig.attach_sized_ty var
                  | _ -> ());
                 let v = Type.TVar var in
                 Hashtbl.set cn_to_var ~key:cn ~data:v;
                 Some (name, v)
               | Alias rhs ->
                 Hashtbl.set cn_to_var ~key:cn ~data:rhs;
                 Some (name, rhs)
               | Variant _ | Record _ -> None)
            | _ -> None)
      in
      let replace_ty ty =
        if Hashtbl.is_empty cn_to_var
        then ty
        else
          Compiled_sig.rewrite_ty_cons
            fresh
            ~needs_rewrite:(Hashtbl.mem cn_to_var)
            ~rewrite_con:(fun cn args ->
              match Hashtbl.find cn_to_var cn, args with
              | Some repl, [] -> `Replace repl
              | _ -> `Unchanged)
            ty
      in
      let rest =
        List.map rest ~f:(fun p ->
          { p with sig_ = Compiled_sig.map_types replace_ty p.sig_ })
      in
      let cur_sig = Compiled_sig.map_types replace_ty cur_sig in
      let sub_sig_name =
        match Compiled_sig.sig_origin param.sig_ with
        | Some (Named { name; _ }) -> Some name
        | Some (Include_bundle ((name, _) :: _)) -> Some name
        | Some (Include_bundle []) | None ->
          Set.min_elt (Compiled_sig.named_sigs param.sig_)
      in
      let sub_ob : Obligation.t =
        { param_name = param.name
        ; sig_name = sub_sig_name
        ; named_sigs = Compiled_sig.named_sigs param.sig_
        ; targets
        ; loc
        }
      in
      inst_iparams rest cur_sig (sub_ob :: acc_obs)
  in
  inst_iparams iparams sig_ []
;;

module Mode_node_key = struct
  module T = struct
    type t =
      { var_id : int
      ; axis : int
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  let of_node (node : Mode.Var.Node.t) =
    { var_id = Mode.Var.Node.var_id node
    ; axis = Mode.Axis.Any.index (Mode.Var.Node.axis node)
    }
  ;;
end

module Target_var = struct
  module T = struct
    type t =
      | Ty of int
      | Row of int
      | Presence of int
      | Mode of int
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  (* Of every kind and state: a candidate's are generic. *)
  let of_ty ty =
    let vars = Queue.create () in
    let add key ~guarded:_ (v : (_, _) Type.Var.t) =
      Queue.enqueue vars (key v.id);
      Ok ()
    in
    let iter : Nothing.t Type.Iter.t =
      { ty = add (fun id -> Ty id)
      ; row = add (fun id -> Row id)
      ; presence = add (fun id -> Presence id)
      ; mode =
          (fun v ->
            Queue.enqueue vars (Mode (Mode.Var.id v));
            Ok ())
      }
    in
    (match Type.iter_ty iter ty with
     | Ok () -> ()
     | Error _ -> .);
    Set.of_list (Queue.to_list vars)
  ;;
end

(* The first is an input; each later one whose variables of every kind are those
   of the targets before it is an output. *)
let determined_targets cand =
  let targets =
    sig_target_types ~mod_path:(Candidate.mod_path cand) (Candidate.sig_ cand)
  in
  List.foldi
    targets
    ~init:(Target_var.Set.empty, String.Set.empty)
    ~f:(fun i (earlier, determined) (name, ty) ->
      let vars = Target_var.of_ty ty in
      ( Set.union earlier vars
      , if i > 0 && Set.is_subset vars ~of_:earlier
        then Set.add determined name
        else determined ))
  |> snd
;;

let match_candidate
  ~solve
  (ctx : Context.t)
  (ob : Obligation.t)
  (cand : Candidate.kind)
  : match_outcome
  =
  if not (matches_obligation_sig ob cand)
  then Head_mismatch
  else (
    let pre_inst_cand_tys =
      sig_target_types ~mod_path:(Candidate.mod_path cand) (Candidate.sig_ cand)
      |> List.map ~f:snd
    in
    let inst_sig, sub_obligations =
      instantiate_candidate ctx ~loc:ob.loc cand
    in
    let cand_targets =
      sig_target_types ~mod_path:(Candidate.mod_path cand) inst_sig
    in
    let all_bare_vars =
      (not (List.is_empty ob.targets))
      && List.for_all ob.targets ~f:(fun (_, g) -> is_bare_unbound_var g)
    in
    (* A target the candidate determines from the targets before it in its
       signature (its type's variables are theirs, as [ret] of [t] in [Fn_mut])
       is an output: matching it improves the goal's variables, as a functional
       dependency would, rather than requiring them to stay. *)
    let determined = determined_targets cand in
    let protected_goal_tys =
      if all_bare_vars
      then List.map ob.targets ~f:snd
      else
        List.filter_map ob.targets ~f:(fun (name, g) ->
          if is_bare_unbound_var g || Set.mem determined name
          then None
          else Some g)
    in
    let protected =
      Protected_vars.collect (protected_goal_tys @ pre_inst_cand_tys)
    in
    (* Candidate outer-scope mode variables must not be constrained by a call
       site, whereas goal inference mode variables (e.g. Core.Lru.t[..., 'm0],
       Core.Map.t[..., 'm0], ptr[t @@ 'm0]) may be constrained by a uniquely
       matching candidate, just like passing a value to a monomorphic function.
       Speculative probes still roll back all mode constraints under
       [Unify.atomically]. *)
    let cand_modes =
      match (Protected_vars.collect pre_inst_cand_tys).modes with
      | [] -> None
      | modes ->
        let rank =
          List.fold modes ~init:ctx.rank ~f:(fun rank v ->
            Option.fold (Mode.Var.rank v) ~init:rank ~f:Int.min)
        in
        let cand_ids = List.map modes ~f:Mode.Var.id |> Int.Set.of_list in
        let other_goal_modes =
          (Protected_vars.collect (List.map ob.targets ~f:snd)).modes
          |> List.filter ~f:(fun v -> not (Set.mem cand_ids (Mode.Var.id v)))
        in
        let var_nodes v =
          [ Mode.Var.node v Stage
          ; Mode.Var.node v Provenance
          ; Mode.Var.node v Locality
          ; Mode.Var.node v Access
          ]
        in
        let cand_nodes = List.concat_map modes ~f:var_nodes in
        let goal_nodes = List.concat_map other_goal_modes ~f:var_nodes in
        let connected_before =
          Mode.Var.Node.connected ~targets:cand_nodes goal_nodes ~node:Fn.id
          |> List.map ~f:Mode_node_key.of_node
          |> Mode_node_key.Set.of_list
        in
        Some
          ( Mode.Var.Generality.take modes ~rank
          , cand_nodes
          , goal_nodes
          , connected_before )
    in
    let preserved () =
      Protected_vars.preserved protected
      && Option.for_all
           cand_modes
           ~f:(fun (modes, cand_nodes, goal_nodes, connected_before) ->
             Result.is_ok (Mode.Var.Generality.check modes)
             && List.for_all
                  (Mode.Var.Node.connected
                     ~targets:cand_nodes
                     goal_nodes
                     ~node:Fn.id)
                  ~f:(fun node ->
                    Set.mem connected_before (Mode_node_key.of_node node)))
    in
    let unify_heads targets =
      List.fold_result targets ~init:() ~f:(fun () (tname, goal_ty) ->
        match List.Assoc.find cand_targets tname ~equal:String.equal with
        | None -> Error ()
        | Some cand_ty ->
          (match Unify.unify_ty ctx.fresh ~ty1:cand_ty ~ty2:goal_ty with
           | Ok () -> Ok ()
           | Error _ -> Error ()))
    in
    let outputs, inputs =
      List.partition_tf ob.targets ~f:(fun (name, _) -> Set.mem determined name)
    in
    let selects =
      (not (List.is_empty outputs))
      && (not (List.is_empty inputs))
      && List.for_all inputs ~f:(fun (_, g) -> not (is_bare_unbound_var g))
    in
    let output_mismatch () =
      let cand_name = Candidate.display_name cand in
      Output_mismatch
        (sprintf
           "%s is the instance, which determines %s"
           cand_name
           (List.filter_map outputs ~f:(fun (name, _) ->
              List.Assoc.find cand_targets name ~equal:String.equal
              |> Option.map ~f:(fun ty -> name, ty))
            |> display_targets))
    in
    match unify_heads inputs with
    | Error () -> Head_mismatch
    | Ok () when selects && not (preserved ()) -> Head_mismatch
    | Ok () ->
      (match unify_heads outputs with
       | Error () when selects -> output_mismatch ()
       | Error () -> Head_mismatch
       | Ok () ->
         if not (preserved ())
         then Head_mismatch
         else (
           match solve sub_obligations with
           | Error `Cycle -> Head_mismatch
           | Error (`Sub_failed msg) -> Head_matched_sub_failed msg
           (* A bare output of a child can be a protected input of this head. *)
           | Ok _
             when (not (List.is_empty sub_obligations)) && not (preserved ()) ->
             Head_mismatch
           | Ok solutions ->
             let args, proofs = List.unzip solutions in
             Matched
               ( Candidate.make_resolved cand args
               , Evidence.Candidate (Candidate.source cand, proofs) ))))
;;

let obligation_sigs (ob : Obligation.t) =
  match ob.sig_name with
  | Some cn -> [ cn ]
  | None -> Set.to_list ob.named_sigs
;;

let companion_entries (ob : Obligation.t) =
  let targets =
    List.concat_map ob.targets ~f:(fun (target, ty) ->
      List.mapi (companion_modules_of_ty ty) ~f:(fun alias_depth mod_path ->
        `Target (target, alias_depth), mod_path))
  in
  let sigs =
    List.mapi (obligation_sigs ob) ~f:(fun sig_index (cn : Canonical_name.t) ->
      `Sig (sig_index, cn.name), cn.module_)
  in
  targets @ sigs
;;

let lookup_source
  (ctx : Context.t)
  (ob : Obligation.t)
  ~instance
  ~applied
  source
  =
  let viewpoint = ctx.viewpoint in
  let path p =
    if not instance
    then p
    else if applied
    then Module_scope.resubstitute_functor_path viewpoint p
    else Module_scope.resubstitute_path viewpoint p
  in
  match (source : Evidence.source) with
  | Static p ->
    let%map.Option entry =
      Implicit_env.find_entry ctx.fresh ctx.program ~viewpoint (path p)
    in
    Candidate.Static_entry entry
  | Binder { level; slot; loc; alias } ->
    let%bind.Option entries = List.nth ctx.local_implicits level in
    let%bind.Option entry = List.nth entries slot in
    let cand = Candidate.binder ~level slot entry in
    Option.some_if
      (Evidence.equal_source
         (Candidate.source cand)
         (Binder { level; slot; loc; alias = Option.map alias ~f:path }))
      cand
  | Target_companion { target; alias_depth; member } ->
    let%bind.Option ty =
      List.Assoc.find ob.targets target ~equal:String.equal
    in
    let%bind.Option p = List.nth (companion_modules_of_ty ty) alias_depth in
    let%bind.Option lm = ctx.find_local_module_by_path p in
    let%bind.Option im =
      List.find lm.implicit_modules ~f:(fun im -> String.equal im.name member)
    in
    let e = Implicit_entry.of_compiled_item ~parent:lm.path im in
    let cand =
      Candidate.companion ~owner:(`Target (target, alias_depth)) lm e
    in
    Option.some_if (Evidence.equal_source (Candidate.source cand) source) cand
  | Sig_companion { sig_index; sig_name; member } ->
    let%bind.Option cn = List.nth (obligation_sigs ob) sig_index in
    if not (String.equal cn.name sig_name)
    then None
    else (
      let%bind.Option lm = ctx.find_local_module_by_path cn.module_ in
      let%bind.Option im =
        List.find lm.implicit_modules ~f:(fun im -> String.equal im.name member)
      in
      let e = Implicit_entry.of_compiled_item ~parent:lm.path im in
      let cand = Candidate.companion ~owner:(`Sig (sig_index, cn.name)) lm e in
      Option.some_if (Evidence.equal_source (Candidate.source cand) source) cand)
;;

(* Recheck only the chosen derivation. No unification variables, transient
   module objects or generated synthesis identities escape a speculative pass.
   Under [~specialize:true], non-parameter-dependent [Static] and companion
   sub-proofs are still replayed directly for functor coherence, while [Binder]
   sub-trees and newly closed open-row tail labels are re-matched or searched. *)
let rec replay_at ~specialize ~instance ~depth (ctx : Context.t) ob proof
  : (solution, [ `Invalid | `Error of Typecheck_error.t ]) Result.t
  =
  let replay_children ~depth subs children =
    let rec loop acc subs children =
      match subs, children with
      | [], [] -> Ok (List.rev acc)
      | sub :: subs, child :: children ->
        let%bind.Result arg =
          replay_at ~specialize ~instance ~depth ctx sub child
        in
        loop (arg :: acc) subs children
      | _ -> Error `Invalid
    in
    loop [] subs children
  in
  let replay_candidate cand args =
    let sub_error = ref None in
    let solve subs =
      match replay_children ~depth:(depth + 1) subs args with
      | Ok solutions -> Ok solutions
      | Error `Invalid -> Error (`Sub_failed "inconsistent candidate evidence")
      | Error (`Error err) ->
        sub_error := Some err;
        Error (`Sub_failed "sub-obligation failed")
    in
    match match_candidate ~solve ctx ob cand with
    | Matched (value, new_proof) -> Ok (value, new_proof)
    | Head_mismatch | Head_matched_sub_failed _ | Output_mismatch _ ->
      (match !sub_error with
       | Some err -> Error (`Error err)
       | None -> Error `Invalid)
  in
  if depth > max_depth
  then Error `Invalid
  else (
    match (proof : Evidence.t) with
    | Candidate (Binder { level; slot; loc; alias = _ }, args) when specialize
      ->
      let same_binder =
        let%bind.Option entries = List.nth ctx.local_implicits level in
        let%bind.Option entry = List.nth entries slot in
        let cand = Candidate.binder ~level slot entry in
        match Candidate.source cand with
        | Binder { level = l; slot = s; loc = loc'; _ }
          when Int.equal l level && Int.equal s slot && Loc.equal loc loc' ->
          Some cand
        | _ -> None
      in
      let matched =
        Option.bind same_binder ~f:(fun cand ->
          match
            Unify.atomically (fun () ->
              match replay_candidate cand args with
              | Ok sol -> Ok sol
              | Error err -> Error err)
          with
          | Ok sol -> Some (Ok sol)
          | Error (`Error err) -> Some (Error (`Error err))
          | Error `Invalid -> None)
      in
      (match matched with
       | Some res -> res
       | None ->
         resolve_at ~depth ~active:[] ctx ob
         |> Result.map_error ~f:(fun err -> `Error err))
    | Candidate (source, args) ->
      (match
         lookup_source
           ctx
           ob
           ~instance
           ~applied:(not (List.is_empty args))
           source
       with
       | None -> Error `Invalid
       | Some cand -> replay_candidate cand args)
    | Synthesis (sig_name, shape, children) ->
      let sub_error = ref None in
      let resolve ~depth ~shape:actual (subs : Fallback.Sub.t list) =
        let open_row_labels =
          if not specialize
          then None
          else (
            match (shape : Evidence.shape), (actual : Evidence.shape) with
            | Record (body_labels, true), Record (_, _)
            | Variant (body_labels, true), Variant (_, _) ->
              (match List.zip body_labels children with
               | Ok pairs ->
                 (match String.Map.of_alist pairs with
                  | `Ok map -> Some map
                  | `Duplicate_key _ -> None)
               | Unequal_lengths -> None)
            | _ -> None)
        in
        match open_row_labels with
        | Some body_map ->
          List.fold_result subs ~init:[] ~f:(fun acc (sub : Fallback.Sub.t) ->
            let res =
              match Option.bind sub.label ~f:(Map.find body_map) with
              | Some child_proof ->
                replay_at ~specialize ~instance ~depth ctx sub.ob child_proof
              | None ->
                resolve_at ~depth ~active:[] ctx sub.ob
                |> Result.map_error ~f:(fun err -> `Error err)
            in
            match res with
            | Ok sol -> Ok (sol :: acc)
            | Error `Invalid -> Error `Invalid
            | Error (`Error err) ->
              sub_error := Some err;
              Error (`Failed (sub.where, err)))
          |> Result.map ~f:List.rev
        | None ->
          let rec loop acc subs children =
            match subs, children with
            | [], [] -> Ok (List.rev acc)
            | (sub : Fallback.Sub.t) :: subs, child :: children ->
              (match
                 replay_at ~specialize ~instance ~depth ctx sub.ob child
               with
               | Ok arg -> loop (arg :: acc) subs children
               | Error `Invalid -> Error `Invalid
               | Error (`Error err) ->
                 sub_error := Some err;
                 Error (`Failed (sub.where, err)))
            | _ -> Error `Invalid
          in
          loop [] subs children
      in
      (match
         ctx.fallback
           ~depth
           ~resolve
           ctx.fresh
           ctx.program
           ~viewpoint:ctx.viewpoint
           ob
       with
       | `Synthesized (s, actual, args) ->
         let is_specialized_open_row =
           specialize
           &&
           match (shape : Evidence.shape), (actual : Evidence.shape) with
           | Record (_, true), Record (_, _) | Variant (_, true), Variant (_, _)
             -> true
           | _ -> false
         in
         if Canonical_name.equal sig_name s.sig_name
            && (is_specialized_open_row
                || (Evidence.equal_shape shape actual
                    && List.length children = List.length args))
         then
           Ok
             ( Resolved.Synthesized s
             , Evidence.Synthesis (s.sig_name, actual, args) )
         else Error `Invalid
       | `Refused _ ->
         (match !sub_error with
          | Some err -> Error (`Error err)
          | None -> Error `Invalid)
       | `Not_applicable -> Error `Invalid))

and replay_atomic ~instance ~depth ctx ob proof =
  Unify.atomically (fun () ->
    replay_at ~specialize:false ~instance ~depth ctx ob proof)
  |> Result.ok

and search_candidate ~depth ~active ctx ob cand =
  let solve subs =
    let cand_name = Candidate.display_name cand in
    List.fold_result subs ~init:[] ~f:(fun acc sub ->
      let sub_goal = Active_goal.of_obligation sub in
      if List.mem active sub_goal ~equal:Active_goal.equal
      then Error `Cycle
      else (
        match resolve_at ~depth:(depth + 1) ~active ctx sub with
        | Ok solution -> Ok (solution :: acc)
        | Error err -> Error (`Sub_failed (format_sub_failure ~cand_name err))))
    |> Result.map ~f:List.rev
  in
  match_candidate ~solve ctx ob cand

and output_mismatch_error (ob : Obligation.t) msg =
  Typecheck_error.create
    ~loc:ob.loc
    (No_implicit_found
       { sig_name = display_sig_name ob
       ; target_types = display_targets ob.targets
       ; unconstrained_var = false
       ; trace = [ msg ]
       })

and try_level
  ~(depth : int)
  ~(active : Active_goal.t list)
  (ctx : Context.t)
  (ob : Obligation.t)
  (candidates : Candidate.kind list)
  : [ `Found of solution
    | `No_match of string list
    | `Output_mismatch of string
    | `Error of Typecheck_error.t
    ]
  =
  match candidates with
  | [] -> `No_match []
  | [ cand ] ->
    (match
       Unify.atomically (fun () ->
         match search_candidate ~depth ~active ctx ob cand with
         | Matched s -> Ok s
         | Head_mismatch -> Error (`No_match [])
         | Head_matched_sub_failed msg -> Error (`No_match [ msg ])
         | Output_mismatch msg -> Error (`Output_mismatch msg))
     with
     | Ok solution -> `Found solution
     | Error (`No_match ts) -> `No_match ts
     | Error (`Output_mismatch msg) -> `Output_mismatch msg)
  | _ ->
    let matches = ref [] in
    let sub_failures = ref [] in
    let output_mismatches = ref [] in
    List.iter candidates ~f:(fun cand ->
      let probe () =
        match search_candidate ~depth ~active ctx ob cand with
        | Matched (_, proof) -> Error (`Match proof)
        | Head_mismatch -> Error `Mismatch
        | Head_matched_sub_failed msg -> Error (`Failure msg)
        | Output_mismatch msg -> Error (`Output_mismatch msg)
      in
      match Unify.atomically probe with
      | Ok _ -> assert false
      | Error (`Match proof) -> matches := (cand, proof) :: !matches
      | Error `Mismatch -> ()
      | Error (`Failure msg) -> sub_failures := msg :: !sub_failures
      | Error (`Output_mismatch msg) ->
        output_mismatches := msg :: !output_mismatches);
    let winners =
      match List.rev !matches with
      | _ :: _ :: _ as all ->
        let direct =
          List.filter all ~f:(fun (cand, _) ->
            matches_obligation_direct ob cand)
        in
        if List.is_empty direct then all else direct
      | other -> other
    in
    (match winners, !output_mismatches with
     | [], msg :: _ -> `Output_mismatch msg
     | winners, _ ->
       (match winners with
        | [] -> `No_match (List.rev !sub_failures)
        | [ (_, proof) ] ->
          (* Commit the unique winning candidate's unifications. *)
          (match replay_atomic ~instance:false ~depth ctx ob proof with
           | Some resolved -> `Found resolved
           | None -> `No_match (List.rev !sub_failures))
        | _ :: _ :: _ as winners ->
          `Error
            (Typecheck_error.create
               ~loc:ob.loc
               (Ambiguous_implicit
                  { sig_name = display_sig_name ob
                  ; target_types = display_targets ob.targets
                  ; candidates =
                      List.map winners ~f:(fun (cand, _) ->
                        Candidate.display_name cand)
                  }))))

and resolve_at
  ~(depth : int)
  ~(active : Active_goal.t list)
  (ctx : Context.t)
  (ob : Obligation.t)
  : (solution, Typecheck_error.t) Result.t
  =
  if List.exists ob.targets ~f:(fun (_, ty) -> is_error_ty ty)
  then
    Error
      (Typecheck_error.already_reported (Error_sink.Reported.assume Error_type))
  else if depth > max_depth
  then
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_resolution_depth_exceeded
            { sig_name = display_sig_name ob
            ; target_types = display_targets ob.targets
            ; limit = max_depth
            }))
  else (
    (* An instance is chosen by its target's structure, which a join's is to be
       (as [let mut]'s cell or a constructor's argument, of a value of a
       variable's type): made equal now, as generalizing would. *)
    ignore
      (Scheme.fix_joins ctx.fresh (List.map ob.targets ~f:snd)
       : Unification_error.t list);
    let active = Active_goal.of_obligation ob :: active in
    let traces = ref [] in
    let add_traces ts = traces := !traces @ ts in
    (* An ordinary instance that is the goal's but for a target it determines:
       no fallback may be chosen instead. *)
    let output_mismatch = ref None in
    let no_match_or_selected = function
      | `No_match ts -> add_traces ts
      | `Output_mismatch msg ->
        if Option.is_none !output_mismatch then output_mismatch := Some msg
    in
    (* Level 1: enclosing [{X : S}] params and let implicit modules (innermost
       scope first). *)
    let rec try_local_scopes level = function
      | [] -> None
      | scope_entries :: outer ->
        let cands = List.mapi scope_entries ~f:(Candidate.binder ~level) in
        (match try_level ~depth ~active ctx ob cands with
         | `Found r -> Some (Ok r)
         | `Error err -> Some (Error err)
         | (`No_match _ | `Output_mismatch _) as no_match ->
           no_match_or_selected no_match;
           try_local_scopes (level + 1) outer)
    in
    match try_local_scopes 0 ctx.local_implicits with
    | Some result -> result
    | None ->
      (* Level 2: lexical module implicits (current module -> enclosing ->
         prelude, innermost first). *)
      let sig_name = ob.sig_name in
      let lexical_levels =
        match sig_name with
        | Some _ ->
          Implicit_env.lexical_implicits
            ?sig_name
            ctx.fresh
            ctx.program
            ctx.viewpoint
        | None when not (Set.is_empty ob.named_sigs) ->
          Implicit_env.lexical_implicits ctx.fresh ctx.program ctx.viewpoint
        | None -> []
      in
      let rec try_lexical = function
        | [] -> None
        | entries :: outer ->
          let cands = List.map entries ~f:(fun e -> Candidate.Static_entry e) in
          (match try_level ~depth ~active ctx ob cands with
           | `Found r -> Some (Ok r)
           | `Error err -> Some (Error err)
           | (`No_match _ | `Output_mismatch _) as no_match ->
             no_match_or_selected no_match;
             try_lexical outer)
      in
      let lexical_levels, fallback_levels =
        List.unzip
          (List.map
             lexical_levels
             ~f:
               (List.partition_tf ~f:(fun (e : Implicit_entry.t) ->
                  not e.fallback)))
      in
      (match try_lexical lexical_levels with
       | Some result -> result
       | None ->
         (* Level 3: companion implicits on nominal head types' defining modules
            and the target signature's defining module, deduplicated by
            canonical path. *)
         let companion_cands =
           let seen = Module_path.Hash_set.create () in
           let seen_mods = Module_path.Hash_set.create () in
           let acc = ref [] in
           let add_entry (e : Implicit_entry.t) ~candidate =
             if Hash_set.strict_add seen e.path
                |> Hash_set.Ok_or_duplicate.is_ok
             then acc := (e.fallback, candidate e) :: !acc
           in
           let search_companion_module owner mod_path =
             if Hash_set.strict_add seen_mods mod_path
                |> Hash_set.Ok_or_duplicate.is_ok
             then
               if Module_path.is_self mod_path || Module_path.is_local mod_path
               then
                 Option.iter
                   (ctx.find_local_module_by_path mod_path)
                   ~f:(fun lm ->
                     List.iter lm.implicit_modules ~f:(fun im ->
                       let e =
                         Implicit_entry.of_compiled_item ~parent:lm.path im
                       in
                       match sig_name with
                       | Some cn when not (Implicit_entry.matches_sig e cn) ->
                         ()
                       | _ ->
                         add_entry e ~candidate:(Candidate.companion ~owner lm)))
               else (
                 let entries =
                   Implicit_env.companion_implicits
                     ?sig_name
                     ctx.fresh
                     ctx.program
                     ~viewpoint:ctx.viewpoint
                     mod_path
                 in
                 List.iter
                   entries
                   ~f:(add_entry ~candidate:(fun e -> Candidate.Static_entry e)))
           in
           List.iter (companion_entries ob) ~f:(fun (owner, mod_path) ->
             search_companion_module owner mod_path);
           List.rev !acc
         in
         let ordinary, defaults =
           List.partition_map companion_cands ~f:(fun (fallback, candidate) ->
             if fallback then Second candidate else First candidate)
         in
         let resolve_with_defaults () =
           match try_level ~depth ~active ctx ob ordinary with
           | (`Found _ | `Error _) as result -> result
           | (`No_match _ | `Output_mismatch _) as no_match ->
             no_match_or_selected no_match;
             (match !output_mismatch with
              | Some msg -> `Error (output_mismatch_error ob msg)
              | None ->
                (match try_lexical fallback_levels with
                 | Some (Ok evidence) -> `Found evidence
                 | Some (Error err) -> `Error err
                 | None ->
                   (match try_level ~depth ~active ctx ob defaults with
                    | `Output_mismatch msg ->
                      `Error (output_mismatch_error ob msg)
                    | (`Found _ | `Error _ | `No_match _) as result -> result)))
         in
         (match resolve_with_defaults () with
          | `Found r -> Ok r
          | `Error err -> Error err
          | `No_match ts ->
            add_traces ts;
            (* Level 4: compiler-synthesised [Free]/[Copy] fallback hook. *)
            (match
               ctx.fallback
                 ~depth
                 ~resolve:(fun ~depth ~shape:_ subs ->
                   List.fold_result
                     subs
                     ~init:[]
                     ~f:(fun acc (sub : Fallback.Sub.t) ->
                       (* [Implicit_synth] has already stepped structurally into
                          a child type and tracks structural recursion via
                          [Recursive_self], so reset candidate-level [active]
                          goals here so container implicits (e.g. [List_free] on
                          [type rose = Rose of list[rose]]) can reach back into
                          [Implicit_synth] without hitting a false cycle. *)
                       match resolve_at ~depth ~active:[] ctx sub.ob with
                       | Ok s -> Ok (s :: acc)
                       | Error e -> Error (`Failed (sub.where, e)))
                   |> Result.map ~f:List.rev)
                 ctx.fresh
                 ctx.program
                 ~viewpoint:ctx.viewpoint
                 ob
             with
             | `Synthesized (synth, shape, children) ->
               Ok
                 ( Resolved.Synthesized synth
                 , Evidence.Synthesis (synth.sig_name, shape, children) )
             | `Refused msg ->
               add_traces [ msg ];
               Error
                 (Typecheck_error.create
                    ~loc:ob.loc
                    (No_implicit_found
                       { sig_name = display_sig_name ob
                       ; target_types = display_targets ob.targets
                       ; unconstrained_var = false
                       ; trace =
                           List.stable_dedup !traces ~compare:String.compare
                       }))
             | `Not_applicable ->
               let unconstrained_var =
                 (not (List.is_empty ob.targets))
                 && List.for_all ob.targets ~f:(fun (_, g) ->
                   is_bare_unbound_var g)
                 && List.is_empty !traces
               in
               Error
                 (Typecheck_error.create
                    ~loc:ob.loc
                    (No_implicit_found
                       { sig_name = display_sig_name ob
                       ; target_types = display_targets ob.targets
                       ; unconstrained_var
                       ; trace =
                           List.stable_dedup !traces ~compare:String.compare
                       }))))))
;;

let replay ctx ob proof =
  Option.map (replay_atomic ~instance:true ~depth:0 ctx ob proof) ~f:fst
;;

let replay_specialized ctx ob proof =
  match
    Unify.atomically (fun () ->
      replay_at ~specialize:true ~instance:true ~depth:0 ctx ob proof)
  with
  | Ok (resolved, _) -> Ok resolved
  | Error (`Error err) -> Error err
  | Error `Invalid ->
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_arg_mismatch
            { param = ob.param_name
            ; arg = "functor body implicit"
            ; reason =
                "recorded resolution does not match the instance obligation"
            }))
;;

let resolve_with_evidence ctx ob =
  Unify.atomically (fun () -> resolve_at ~depth:0 ~active:[] ctx ob)
;;

let resolve ?(depth = 0) ctx ob =
  Unify.atomically (fun () -> resolve_at ~depth ~active:[] ctx ob)
  |> Result.map ~f:fst
;;

let resolve_explicit_implicit_entry
  ?(depth = 0)
  (ctx : Context.t)
  ~(entry : Implicit_entry.t)
  (ob : Obligation.t)
  : (solution, Typecheck_error.t) Result.t
  =
  let cand = Candidate.Static_entry entry in
  Unify.atomically
  @@ fun () ->
  match
    search_candidate ~depth ~active:[ Active_goal.of_obligation ob ] ctx ob cand
  with
  | Matched solution -> Ok solution
  | Head_matched_sub_failed msg | Output_mismatch msg ->
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (No_implicit_found
            { sig_name = display_sig_name ob
            ; target_types = display_targets ob.targets
            ; unconstrained_var = false
            ; trace = [ msg ]
            }))
  | Head_mismatch ->
    let arg_name = Module_path.to_string_hum ~kind:`Module entry.path in
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_arg_mismatch
            { param = ob.param_name
            ; arg = arg_name
            ; reason =
                sprintf
                  "does not match `%s` for %s"
                  (display_sig_name ob)
                  (display_targets ob.targets)
            }))
;;
