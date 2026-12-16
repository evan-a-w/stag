open! Import
open Syntax

module Env = struct
  type mod_entry =
    { path : Module_path.t
    ; sig_ : Compiled_sig.t option Lazy.t
    ; real : Module_scope.t option
    ; local : Type_env.Local_lookup.Module.t option
    ; views : Decl_name.View.t list
    }

  let sig_ (entry : mod_entry) = force entry.sig_

  type self_binding =
    { types : Canonical_name.t String.Map.t
    ; modules : mod_entry String.Map.t
    }

  type t =
    { types : Canonical_name.t String.Map.t
    ; modules : mod_entry String.Map.t
    ; late_modules : mod_entry String.Map.t
    ; failed_modules : Error_sink.Reported.t String.Map.t
    ; module_types :
        (Canonical_name.t * Loc.t * Compiled_sig.t Lazy.t) String.Map.t
    ; legacy_remaps : (Module_path.t * Module_path.t) list
    ; written_paths : Decl_path.t Canonical_name.Table.t
    ; self_module : string option
    ; self_modules : self_binding String.Map.t
    ; self_functors : Module_path.t String.Map.t
    ; local_lookup : Type_env.Local_lookup.t
    }

  let empty ?(local_lookup = Type_env.Local_lookup.empty) () =
    { types = String.Map.empty
    ; modules = String.Map.empty
    ; late_modules = String.Map.empty
    ; failed_modules = String.Map.empty
    ; module_types = String.Map.empty
    ; legacy_remaps = []
    ; written_paths = Canonical_name.Table.create ()
    ; self_module = None
    ; self_modules = String.Map.empty
    ; self_functors = String.Map.empty
    ; local_lookup
    }
  ;;

  let with_late_modules t late_modules = { t with late_modules }
  let with_self_module t self_module = { t with self_module }

  let add_self_functor t name path =
    { t with self_functors = Map.set t.self_functors ~key:name ~data:path }
  ;;

  let add_self_module t name binding =
    { t with self_modules = Map.set t.self_modules ~key:name ~data:binding }
  ;;

  let add_self_submodule t ~self_name ~sub_name entry =
    match Map.find t.self_modules self_name with
    | None -> t
    | Some b ->
      add_self_module
        t
        self_name
        { b with modules = Map.set b.modules ~key:sub_name ~data:entry }
  ;;

  let add_legacy_remap t ~legacy ~self =
    { t with legacy_remaps = (legacy, self) :: t.legacy_remaps }
  ;;

  let record_written t cn path =
    if Module_path.mentions_self cn.Canonical_name.module_
    then Hashtbl.set t.written_paths ~key:cn ~data:path
  ;;

  let add_type t name cn = { t with types = Map.set t.types ~key:name ~data:cn }

  let add_module t name entry =
    { t with
      modules = Map.set t.modules ~key:name ~data:entry
    ; failed_modules = Map.remove t.failed_modules name
    }
  ;;

  let fail_module t name witness =
    { t with
      modules = Map.remove t.modules name
    ; failed_modules = Map.set t.failed_modules ~key:name ~data:witness
    }
  ;;

  let remove_module t name = { t with modules = Map.remove t.modules name }

  let add_module_type t name sig_ =
    { t with module_types = Map.set t.module_types ~key:name ~data:sig_ }
  ;;
end

let fresh_self (program : Program_env.t) =
  let id = Program_env.fresh_self_id program in
  id, Module_path.self id []
;;

let members_of_type (decl : Type_decl.t) : Namespace.Name.t list =
  (Type, decl.name.txt)
  ::
  (match decl.kind with
   | Variant constructors ->
     List.map constructors ~f:(fun ((name : Name.t), _) ->
       Namespace.Constructor, name.txt)
   | Record fields ->
     List.map fields ~f:(fun ((name : Name.t), _) -> Namespace.Field, name.txt)
   | Alias _ | Abstract | Abstract_unsized | Splice _ | Malformed _ -> [])
;;

(* The members an item of a signature declares, but modules. *)
let written_members (item : Module_type.Item.t) : Namespace.Name.t list =
  match item.txt with
  | Val { name; _ } -> [ Value, name.txt ]
  | Type decl -> members_of_type decl
  | Exception (name, _) -> [ Constructor, name.txt ]
  | Module_type (name, _) -> [ Module_type, name.txt ]
  | Module _
  | Module_alias _
  | Implicit_module _
  | Include _
  | Include_splice _
  | Apply _
  | Include_apply _
  | Default_apply _
  | Apply_rest _ -> []
;;

let names_segments names =
  List.map names ~f:(fun name -> Module_path.Segment.Name name)
;;

let rec register_compiled_types type_env scope = function
  | Compiled_sig.Sig { self; items; _ } ->
    if Module_path.mentions_self self
    then
      List.iter items ~f:(function
        | Compiled_sig.Item.Type { decl; _ } ->
          Type_env.declare_compiled
            type_env
            scope
            (Canonical_name.create self decl.name)
            decl
        | Module { sig_; _ } -> register_compiled_types type_env scope sig_
        | Implicit_module { type_params = []; implicit_params = []; sig_; _ } ->
          register_compiled_types type_env scope sig_
        | Implicit_module _
        | Val _
        | Exception _
        | Module_alias _
        | Module_type _ -> ())
  | Functor _ -> ()
;;

(* The declaration of an implicit module's type parameter, as the type its
   signature and body see it as. *)
let rigid_param_kind : Type_decl.Param.t -> Signature.Type_decl.Kind.t
  = function
  | Unsized_ty _ -> Abstract_unsized
  | Ty _ | Row _ | Mode _ -> Abstract
;;

let rigid_param_sized (program : Program_env.t) cn =
  match Type_env.checked_decl program.type_env cn with
  | Some { kind = Abstract_unsized; _ } -> false
  | Some _ | None -> true
;;

let ensure_implicit_type_params
  (program : Program_env.t)
  (mod_scope : Module_scope.t)
  : Type_env.Implicit_param.t list
  =
  let path = Module_scope.path mod_scope in
  match Type_env.find_implicit_type_params program.type_env path with
  | Some params -> params
  | None ->
    (match Module_scope.implicit_module_info mod_scope with
     | Some { type_params = _ :: _ as type_params; _ } ->
       let mod_display =
         match Module_path.split_last path with
         | Some (_, seg) -> Module_path.Segment.name seg
         | None -> ""
       in
       let tp_path =
         Module_path.local
           ~id:(Program_env.fresh_self_id program)
           ~name:mod_display
           ~rank:0
           []
       in
       let seen = String.Hash_set.create () in
       let params =
         List.filter_map
           type_params
           ~f:(fun (tp : Type_decl.Param.t Located.t) ->
             let pname = Type_decl.Param.name tp.txt in
             if Hash_set.strict_add seen pname
                |> Hash_set.Ok_or_duplicate.is_duplicate
             then None
             else (
               match tp.txt with
               | (Ty pname | Unsized_ty pname) as param ->
                 let rigid_name = "'" ^ pname in
                 let cn = Canonical_name.create tp_path rigid_name in
                 Type_env.declare_compiled
                   program.type_env
                   mod_scope
                   cn
                   { Signature.Type_decl.name = rigid_name
                   ; params = []
                   ; kind = rigid_param_kind param
                   };
                 Some
                   (Type_env.Implicit_param.Ty (pname, cn, Type.TCon (cn, [])))
               | Mode pname ->
                 let mv = Mode.Var.create_generic program.modes in
                 Some (Type_env.Implicit_param.Mode (pname, mv))
               | Row _ ->
                 ignore
                   (Program_env.report
                      program
                      (Module_scope.within
                         mod_scope
                         (Typecheck_error.create
                            ~loc:tp.loc
                            (Implicit_module_unsupported_param
                               { name =
                                   (match Module_path.split_last path with
                                    | Some (_, seg) ->
                                      Module_path.Segment.name seg
                                    | None -> "")
                               ; param = pname
                               })))
                    : Error_sink.Reported.t);
                 None))
       in
       Type_env.set_implicit_type_params program.type_env path params;
       params
     | Some { type_params = []; _ } | None -> [])
;;

let rec descend_real_module ~viewpoint target = function
  | [] -> Some target
  | sub :: rest ->
    let%bind.Option next =
      Module_scope.submodule_in_module ~viewpoint ~target sub
    in
    descend_real_module ~viewpoint next rest
;;

(* What a module of a signature being elaborated is, as [Compiled_module]
   resolves it: a module of the program, or one only a path names (a module of a
   signature without a compiled one). *)
module Env_module = struct
  type t =
    | Real of Module_scope.t
    | Local of Type_env.Local_lookup.Module.t
    | Path of Module_path.t

  let of_entry (entry : Env.mod_entry) : t Compiled_module.t =
    match Env.sig_ entry, entry.real, entry.local with
    | Some sig_, real, local ->
      let describes =
        match real, local with
        | Some real, _ -> Some (Real real)
        | None, Some local -> Some (Local local)
        | None, None -> None
      in
      Sig { path = entry.path; sig_; describes }
    | None, Some real, _ -> Other (Real real)
    | None, None, Some local -> Other (Local local)
    | None, None, None -> Other (Path entry.path)
  ;;

  let to_entry (entry : Env.mod_entry) : t Compiled_module.t -> Env.mod_entry
    = function
    | Sig { path; sig_; describes } ->
      { path
      ; sig_ = Lazy.from_val (Some sig_)
      ; real =
          (match describes with
           | Some (Real real) -> Some real
           | Some (Local _ | Path _) | None -> None)
      ; local =
          (match describes with
           | Some (Local local) -> Some local
           | Some (Real _ | Path _) | None -> None)
      ; views = []
      }
    | Other (Real real) ->
      { path = Module_scope.path real
      ; sig_ = Lazy.from_val None
      ; real = Some real
      ; local = None
      ; views = entry.views
      }
    | Other (Local local) ->
      { path = local.path
      ; sig_ = Lazy.from_val None
      ; real = local.real_scope
      ; local = Some local
      ; views = entry.views
      }
    | Other (Path path) ->
      { path
      ; sig_ = Lazy.from_val None
      ; real = None
      ; local = None
      ; views = entry.views
      }
  ;;

  let entries (env : Env.t) =
    Map.data env.modules
    @ List.concat_map (Map.data env.self_modules) ~f:(fun binding ->
      Map.data binding.modules)
  ;;

  let lookup ~scope (env : Env.t) path =
    match
      List.find (entries env) ~f:(fun (entry : Env.mod_entry) ->
        Module_path.equal entry.path path)
    with
    | Some entry -> Some (of_entry entry)
    | None ->
      (match Module_scope.at_path scope path with
       | Some real -> Some (Compiled_module.Other (Real real))
       | None ->
         (match
            env.local_lookup.find_module (Decl_path.Resolved_module path)
          with
          | Found local ->
            Some
              (match local.real_scope with
               | Some real -> Compiled_module.Other (Real real)
               | None -> Compiled_module.Other (Local local))
          | Shadowed | Not_found -> None))
  ;;

  let member ~viewpoint t name : t Compiled_module.t option =
    match t with
    | Real target ->
      Option.map
        (Module_scope.submodule_in_module ~viewpoint ~target name)
        ~f:(fun real -> Compiled_module.Other (Real real))
    | Local local ->
      Option.map (local.find_submodule name) ~f:(fun sub ->
        match sub.real_scope with
        | Some real -> Compiled_module.Other (Real real)
        | None -> Compiled_module.Other (Local sub))
    | Path path -> Some (Other (Path (Module_path.child path (Name name))))
  ;;

  let error (path : Decl_path.t)
    : Compiled_module.Unresolved.t -> Typecheck_error.Kind.t
    = function
    | Unbound -> Unbound_module path
    | Cycle _ -> Module_alias_cycle (Decl_path.to_string path)
  ;;

  let resolve fresh ~scope ~viewpoint env path =
    Compiled_module.resolve
      fresh
      ~lookup:(lookup ~scope env)
      ~member:(member ~viewpoint)
      path
  ;;

  (* The module [names] name within [entry]. *)
  let descend_module fresh ~scope ~viewpoint env (entry : Env.mod_entry) names =
    Compiled_module.descend
      fresh
      ~lookup:(lookup ~scope env)
      ~member:(member ~viewpoint)
      (of_entry entry)
      (names_segments names)
  ;;

  let descend fresh ~scope ~viewpoint env entry names =
    descend_module fresh ~scope ~viewpoint env entry names
    |> Result.map ~f:(to_entry entry)
  ;;
end

let find_type_in_compiled_sig (sig_ : Compiled_sig.t) ~name =
  match sig_ with
  | Sig { self; items; _ } ->
    List.find_map items ~f:(function
      | Compiled_sig.Item.Type { decl; reflected = _; loc; name_loc = _ }
        when String.equal decl.name name ->
        Some (Canonical_name.create self name, decl, loc)
      | _ -> None)
  | Functor _ -> None
;;

let local_lookup_of_env fresh ~scope ~viewpoint (env : Env.t)
  : Type_env.Local_lookup.t
  =
  let base = env.local_lookup in
  let rec module_handle (entry : Env.mod_entry) : Type_env.Local_lookup.Module.t
    =
    { path = entry.path
    ; real_scope = entry.real
    ; find_submodule =
        (fun sub_name ->
          match
            Env_module.descend fresh ~scope ~viewpoint env entry [ sub_name ]
          with
          | Ok sub -> Some (module_handle sub)
          | Error _ -> None)
    ; find_type =
        (fun ty_name ->
          match Env.sig_ entry, entry.real, entry.local with
          | Some sub_sig, _, _ ->
            Option.map
              (find_type_in_compiled_sig sub_sig ~name:ty_name)
              ~f:(fun (cn, _, _) -> cn)
          | None, Some real_mod, _ ->
            Option.map
              (Module_scope.type_in_module ~viewpoint ~target:real_mod ty_name)
              ~f:fst
          | None, None, Some local -> local.find_type ty_name
          | None, None, None -> None)
    }
  in
  let find_module (path : Decl_path.t)
    : Type_env.Local_lookup.Module.t Type_env.Local_lookup.Result.t
    =
    match path with
    | Path segments ->
      (match Path.names segments with
       | Some (first :: rest) ->
         (match Map.find env.modules first with
          | Some entry ->
            (match
               Env_module.descend fresh ~scope ~viewpoint env entry rest
             with
             | Ok sub -> Found (module_handle sub)
             | Error _ -> Shadowed)
          | None ->
            if Map.mem env.failed_modules first
            then Shadowed
            else base.find_module path)
       | _ -> base.find_module path)
    | Root _ | Resolved _ | Resolved_module _ -> base.find_module path
  in
  let find_type (path : Decl_path.t)
    : Canonical_name.t Type_env.Local_lookup.Result.t
    =
    match path with
    | Path [ Name ty_name ] ->
      (match Map.find env.types ty_name with
       | Some cn -> Found cn
       | None -> base.find_type path)
    | Path segments ->
      (match Path.names segments with
       | Some (first :: (_ :: _ as rest)) ->
         (match Map.find env.modules first with
          | Some entry ->
            let prefix = List.drop_last_exn rest in
            let last = List.last_exn rest in
            (match
               Env_module.descend fresh ~scope ~viewpoint env entry prefix
             with
             | Ok sub ->
               (match (module_handle sub).find_type last with
                | Some cn -> Found cn
                | None -> Shadowed)
             | Error _ -> Shadowed)
          | None ->
            if Map.mem env.failed_modules first
            then Shadowed
            else base.find_type path)
       | _ -> base.find_type path)
    | Root _ | Resolved _ | Resolved_module _ -> base.find_type path
  in
  let find_module_type (path : Decl_path.t)
    : Compiled_sig.t Type_env.Local_lookup.Result.t
    =
    match path with
    | Path [ Name mt_name ] ->
      (match Map.find env.module_types mt_name with
       | Some (_, _, compiled) -> Found (force compiled)
       | None -> base.find_module_type path)
    | Path segments ->
      (match Path.names segments with
       | Some (first :: (_ :: _ as rest)) ->
         (match Map.find env.modules first with
          | Some entry ->
            let prefix = List.drop_last_exn rest in
            let last = List.last_exn rest in
            (match
               Env_module.descend fresh ~scope ~viewpoint env entry prefix
             with
             | Ok sub ->
               (match
                  Option.bind (Env.sig_ sub) ~f:(fun sub_sig ->
                    Compiled_sig.find_module_type sub_sig last)
                with
                | Some compiled -> Found compiled
                | None -> Shadowed)
             | Error _ -> Shadowed)
          | None ->
            if Map.mem env.failed_modules first
            then Shadowed
            else base.find_module_type path)
       | _ -> base.find_module_type path)
    | Root _ | Resolved _ | Resolved_module _ -> base.find_module_type path
  in
  { Type_env.Local_lookup.find_type
  ; find_module_type
  ; find_module
  ; implicit_instance = base.implicit_instance
  }
;;

(* Structural comparison of two compiled type declarations (used when matching a
   signature-declared module against a functor parameter signature or checking
   manifest types in [with module]). *)
let type_decls_compatible
  fresh
  (program : Program_env.t)
  ~viewpoint
  ?a_name
  (a : Signature.Type_decl.t)
  (b : Signature.Type_decl.t)
  =
  if not (Compiled_sig.same_param_kinds a.params b.params)
  then false
  else (
    let pair_ids = Int.Table.create () in
    let mode_ids = Int.Table.create () in
    List.iter2_exn a.params b.params ~f:(fun pa pb ->
      match pa, pb with
      | Type.ATy (TVar va), Type.ATy (TVar vb) ->
        Hashtbl.set pair_ids ~key:va.id ~data:vb.id
      | ARow (RVar va), ARow (RVar vb) ->
        Hashtbl.set pair_ids ~key:va.id ~data:vb.id
      | AMode (Var ma), AMode (Var mb) ->
        Hashtbl.set mode_ids ~key:(Mode.Var.id ma) ~data:(Mode.Var.id mb)
      | _ -> ());
    let generic id1 id2 =
      Int.equal id1 id2
      || Option.equal Int.equal (Hashtbl.find pair_ids id1) (Some id2)
    in
    let same_var m1 m2 =
      Int.equal (Mode.Var.id m1) (Mode.Var.id m2)
      || Option.equal
           Int.equal
           (Hashtbl.find mode_ids (Mode.Var.id m1))
           (Some (Mode.Var.id m2))
    in
    let same_ty t1 t2 = Type.same_ty_structurally ~same_var ~generic t1 t2 in
    match a.kind, b.kind with
    | _, Abstract_unsized -> true
    | Abstract_unsized, (Abstract | Alias _ | Variant _ | Record _) -> false
    | _, Abstract ->
      Type_env.with_viewpoint program.type_env viewpoint (fun () ->
        Package_sig.is_type_decl_sized fresh program.type_env ?name:a_name a)
    | Abstract, (Alias _ | Variant _ | Record _) -> false
    | Alias t1, Alias t2 -> same_ty t1 t2
    | Variant c1, Variant c2 when List.length c1 = List.length c2 ->
      List.for_all2_exn c1 c2 ~f:(fun c1 c2 ->
        String.equal c1.name c2.name
        && List.length c1.args = List.length c2.args
        && List.for_all2_exn c1.args c2.args ~f:same_ty
        && List.equal Member_modality.equal c1.modalities c2.modalities)
    | Record f1, Record f2 when List.length f1 = List.length f2 ->
      List.for_all2_exn f1 f2 ~f:(fun f1 f2 ->
        String.equal f1.name f2.name
        && same_ty f1.ty f2.ty
        && Member_modality.equal f1.modality f2.modality)
    | _ -> false)
;;

let ty_vars (ty : Type.ty) =
  let seen = Int.Hash_set.create () in
  let vars = Queue.create () in
  let (_ : (unit, Nothing.t) Result.t) =
    Type.iter_ty
      { ty =
          (fun ~guarded:_ (var : (Type.ty, Nothing.t) Type.Var.t) ->
            if not (Hash_set.mem seen var.id)
            then (
              Hash_set.add seen var.id;
              Queue.enqueue vars var);
            Ok ())
      ; row = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode = (fun _ -> Ok ())
      }
      ty
  in
  Queue.to_list vars
;;

let sub_compiled_val
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~exact
  ~(got : Type.ty)
  ~(expected : Type.ty)
  =
  let crossing = Type_env.mode_crossing ~viewpoint program.type_env in
  let seen = Type.Link_pairs.Directional.create () in
  let rec spine ~(lower : Type.ty) ~(upper : Type.ty) =
    if Type.Link_pairs.Directional.ty seen lower upper
    then Ok ()
    else (
      match Type.canonical_ty lower, Type.canonical_ty upper with
      | TArrow (larg, lres, lmodes), TArrow (uarg, ures, umodes) ->
        let modes result =
          Result.map_error result ~f:(fun (_ : Mode.Error.t) -> ())
        in
        let%bind.Result () =
          Unify.sub_ty fresh ~lower:uarg ~upper:larg
          |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())
        in
        let%bind.Result () = spine ~lower:lres ~upper:ures in
        let%bind.Result () =
          modes
            (Arrow_modes.sub_side
               ~crossing:(crossing uarg)
               umodes.arg
               lmodes.arg)
        in
        modes
          (Arrow_modes.sub_side ~crossing:(crossing ures) lmodes.res umodes.res)
      | _ ->
        Unify.sub_ty fresh ~lower ~upper
        |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ()))
  in
  if exact
  then
    Unify.unify_ty fresh ~ty1:got ~ty2:expected
    |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())
  else (
    let%bind.Result () = spine ~lower:got ~upper:expected in
    List.fold_result (ty_vars expected) ~init:() ~f:(fun () var ->
      Unify.fix_join fresh var
      |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())))
;;

(* Binds each of an implementation's functor parameters to the [Self] of the
   expected signature's parameter in its position, whose declarations the
   expected signature registered, so both describe the same argument. *)
let param_binders
  ~(impl : Compiled_sig.Param.t list)
  ~(expected : Compiled_sig.Param.t list)
  =
  List.map2_exn impl expected ~f:(fun a p -> a.self, Module_path.self p.self [])
;;

let substitute_selves fresh binders sig_ =
  List.fold binders ~init:sig_ ~f:(fun acc (self, target) ->
    Compiled_sig.substitute_root fresh ~self ~target acc)
;;

(* Checks whether [arg_sig] satisfies [param_sig], returning the first mismatch
   error kind, if any. Used when applying a functor [F(X)] inside a signature
   where [X] is a signature-declared module or functor parameter. *)
let rec match_compiled_sig
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~(resolve_alias : Module_path.t -> Compiled_sig.t option)
  ~(arg_path : Module_path.t)
  ~(arg_sig : Compiled_sig.t)
  ~(param_sig : Compiled_sig.t)
  : Typecheck_error.Kind.t option
  =
  if Option.is_some (Compiled_sig.witness arg_sig)
     || Option.is_some (Compiled_sig.witness param_sig)
  then None
  else (
    let raw_param_sig =
      Compiled_sig.instantiate_top fresh ~target:arg_path param_sig
    in
    let rec resolve_in_sig (sig_ : Compiled_sig.t) prefix =
      match prefix with
      | [] -> Some sig_
      | seg :: rest ->
        (match sig_ with
         | Sig { items; _ } ->
           List.find_map items ~f:(function
             | Compiled_sig.Item.Module { name; sig_ = sub; _ }
               when String.equal name seg -> resolve_in_sig sub rest
             | Compiled_sig.Item.Module_alias { name; target; _ }
               when String.equal name seg ->
               Option.bind (resolve_alias target) ~f:(fun sub ->
                 resolve_in_sig sub rest)
             | _ -> None)
         | Functor _ -> None)
    in
    let resolve_type_in_arg (cn : Canonical_name.t) (args : Type.arg list) =
      let from_arg =
        let%bind.Option suffix =
          Module_path.chop_prefix cn.module_ ~prefix:arg_path
        in
        let%bind.Option prefix =
          List.fold_right suffix ~init:(Some []) ~f:(fun seg acc ->
            match seg, acc with
            | Name s, Some rest -> Some (s :: rest)
            | _ -> None)
        in
        let%bind.Option sub = resolve_in_sig arg_sig prefix in
        let%bind.Option { decl; _ } = Compiled_sig.find_type sub cn.name in
        match decl.kind with
        | Alias body when List.length decl.params = List.length args ->
          let target =
            Compiled_sig.substitute_params fresh ~params:decl.params ~args body
          in
          Some (Fresh.abbreviation fresh { name = cn; args } ~target)
        | _ -> None
      in
      Option.value from_arg ~default:(Type.TCon (cn, args))
    in
    let str_param_sig =
      Compiled_sig.strengthen
        fresh
        ~target:arg_path
        ~submodule_target:(fun ~prefix ->
          Option.map (resolve_in_sig arg_sig prefix) ~f:(fun _ ->
            Module_path.append arg_path (names_segments prefix)))
        ~resolve_type:resolve_type_in_arg
        raw_param_sig
    in
    let rec match_pair
      ~arg_path
      ~(arg_sig : Compiled_sig.t)
      ~(raw_param_sig : Compiled_sig.t)
      ~(str_param_sig : Compiled_sig.t)
      =
      match arg_sig, raw_param_sig, str_param_sig with
      | ( Sig { items = arg_items; _ }
        , Sig { items = raw_param_items; _ }
        , Sig { items = str_param_items; _ } ) ->
        List.find_map
          (List.zip_exn raw_param_items str_param_items)
          ~f:(fun (raw_item, str_item) ->
            match raw_item, str_item with
            | ( Compiled_sig.Item.Type { decl = raw_pdecl; _ }
              , Compiled_sig.Item.Type { decl = str_pdecl; _ } ) ->
              let pdecl =
                match raw_pdecl.kind with
                | Abstract | Abstract_unsized -> raw_pdecl
                | Alias _ | Variant _ | Record _ -> str_pdecl
              in
              (match
                 List.find_map arg_items ~f:(function
                   | Compiled_sig.Item.Type
                       { decl; reflected = _; loc; name_loc = _ }
                     when String.equal decl.name pdecl.name -> Some (decl, loc)
                   | _ -> None)
               with
               | None ->
                 Some
                   (Typecheck_error.Kind.Signature_missing
                      { kind = "type"; name = pdecl.name })
               | Some (adecl, defined_at) ->
                 if type_decls_compatible
                      fresh
                      program
                      ~viewpoint
                      ~a_name:(Canonical_name.create arg_path adecl.name)
                      adecl
                      pdecl
                 then None
                 else
                   Some
                     (Signature_type_mismatch { name = pdecl.name; defined_at }))
            | _, Val pval ->
              (match
                 List.find_map arg_items ~f:(function
                   | Compiled_sig.Item.Val aval
                     when String.equal aval.name pval.name -> Some aval
                   | _ -> None)
               with
               | None ->
                 Some (Signature_missing { kind = "value"; name = pval.name })
               | Some aval ->
                 if pval.mut_ && not aval.mut_
                 then
                   Some
                     (Signature_not_mutable
                        { name = pval.name; defined_at = aval.loc })
                 else (
                   let mode_ok =
                     Mode.Stage.compare aval.stage pval.stage <= 0
                     && Mode.Provenance.compare aval.provenance pval.provenance
                        <= 0
                     && Mode.Access.compare aval.access pval.access <= 0
                   in
                   let ty_ok =
                     let result = ref true in
                     ignore
                       (Mode.Private.Undo.atomically (fun () ->
                          Type_env.with_viewpoint
                            program.type_env
                            viewpoint
                            (fun () ->
                               let rank = 1 in
                               let inst_a =
                                 Scheme.instantiate fresh ~rank aval.scheme
                               in
                               let inst_p =
                                 Scheme.instantiate fresh ~rank pval.scheme
                               in
                               let bounds =
                                 Seal_bounds.take fresh ~rank [ inst_p ]
                               in
                               let modes_general =
                                 Mode.Var.Generality.take
                                   (Scheme.general_modes ~rank [ inst_p ])
                                   ~rank
                               in
                               let layouts_general =
                                 Layout_generality.take [ inst_p ]
                               in
                               if not
                                    (pval.mut_
                                     || (Curry_bounds.relate
                                           ~got:inst_a
                                           ~expected:inst_p
                                         && Result.is_ok
                                              (Mode.Var.Generality.check
                                                 modes_general)))
                               then result := false
                               else (
                                 let types_ok =
                                   Result.is_ok
                                     (sub_compiled_val
                                        fresh
                                        program
                                        ~viewpoint
                                        ~exact:pval.mut_
                                        ~got:inst_a
                                        ~expected:inst_p)
                                   && Seal_bounds.implied
                                        bounds
                                        ~implementation:[ inst_a ]
                                 in
                                 let modes_ok =
                                   types_ok
                                   && Result.is_ok
                                        (Mode.Var.Generality.check
                                           modes_general)
                                 in
                                 if not (modes_ok && layouts_general ())
                                 then result := false));
                          Error ())
                        : (unit, unit) Result.t);
                     !result
                   in
                   if mode_ok && ty_ok
                   then None
                   else
                     Some
                       (Signature_value_mismatch
                          { name = pval.name
                          ; got = Type.to_string_hum aval.scheme
                          ; expected = Type.to_string_hum pval.scheme
                          ; outer_reasons = None
                          ; defined_at = aval.loc
                          })))
            | _, Exception pexc ->
              (match
                 List.find_map arg_items ~f:(function
                   | Compiled_sig.Item.Exception aexc
                     when String.equal aexc.ctor.name pexc.ctor.name ->
                     Some aexc
                   | _ -> None)
               with
               | None ->
                 Some
                   (Signature_missing
                      { kind = "exception"; name = pexc.ctor.name })
               | Some aexc ->
                 let ok =
                   List.length aexc.ctor.args = List.length pexc.ctor.args
                   && List.for_all2_exn
                        aexc.ctor.args
                        pexc.ctor.args
                        ~f:(fun t1 t2 -> Type.same_ty_structurally t1 t2)
                 in
                 if ok
                 then None
                 else
                   Some
                     (Signature_exception_mismatch
                        { name = pexc.ctor.name; defined_at = aexc.loc }))
            | Module { sig_ = raw_psig; _ }, Module { name; sig_ = str_psig; _ }
              ->
              (match
                 List.find_map arg_items ~f:(function
                   | Compiled_sig.Item.Module { name = n; sig_; _ }
                     when String.equal n name -> Some sig_
                   | Compiled_sig.Item.Module_alias { name = n; target; _ }
                     when String.equal n name -> resolve_alias target
                   | _ -> None)
               with
               | None -> Some (Signature_missing { kind = "module"; name })
               | Some asig ->
                 match_pair
                   ~arg_path:(Module_path.child arg_path (Name name))
                   ~arg_sig:asig
                   ~raw_param_sig:raw_psig
                   ~str_param_sig:str_psig)
            | _, Module_type { name; sig_ = _; _ } ->
              let found =
                List.exists arg_items ~f:(function
                  | Compiled_sig.Item.Module_type { name = n; _ } ->
                    String.equal n name
                  | _ -> false)
              in
              if found
              then None
              else Some (Signature_missing { kind = "module type"; name })
            | _, Module_alias { name; target; _ } ->
              let found =
                List.exists arg_items ~f:(function
                  | Compiled_sig.Item.Module_alias a
                    when String.equal a.name name ->
                    Module_path.equal a.target target
                  | Module { name = n; _ } when String.equal n name -> true
                  | _ -> false)
              in
              if found
              then None
              else Some (Signature_missing { kind = "module"; name })
            | _, Type _ | _, Module _ | _, Implicit_module _ -> None)
      | Functor _, Sig _, _ ->
        Some (Invalid_constraint "A functor type is not a signature")
      | Sig _, Functor _, _ -> Some (Invalid_constraint "Expected a functor")
      | ( Functor { params = ap; result = ar; _ }
        , _
        , Functor { params = pp; result = pr; _ } ) ->
        if List.length ap <> List.length pp
        then Some (Invalid_constraint "Functor parameter count mismatch")
        else (
          let binders = param_binders ~impl:ap ~expected:pp in
          let bound = substitute_selves fresh binders in
          Option.first_some
            (List.find_map (List.zip_exn ap pp) ~f:(fun (a, p) ->
               match_compiled_sig
                 fresh
                 program
                 ~viewpoint
                 ~resolve_alias
                 ~arg_path:(Module_path.self p.self [])
                 ~arg_sig:p.sig_
                 ~param_sig:(bound a.sig_)))
            (match pr with
             | Sig { self = result_path; _ } ->
               match_compiled_sig
                 fresh
                 program
                 ~viewpoint
                 ~resolve_alias
                 ~arg_path:result_path
                 ~arg_sig:
                   (Compiled_sig.instantiate_top
                      fresh
                      (bound ar)
                      ~target:result_path)
                 ~param_sig:pr
             | Functor _ ->
               match_compiled_sig
                 fresh
                 program
                 ~viewpoint
                 ~resolve_alias
                 ~arg_path
                 ~arg_sig:(bound ar)
                 ~param_sig:pr))
      | Sig _, Sig _, Functor _ | Functor _, Functor _, Sig _ -> None
    in
    match_pair ~arg_path ~arg_sig ~raw_param_sig ~str_param_sig)
;;

let check_param_collisions
  ~param_names
  (items : Compiled_sig.Item.t list)
  ~report
  =
  if Set.is_empty param_names
  then items
  else
    List.filter items ~f:(fun item ->
      match item with
      | Compiled_sig.Item.Module { name; loc; _ }
      | Module_alias { name; loc; _ }
        when Set.mem param_names name ->
        report
          (Typecheck_error.create
             ~loc
             (Duplicate_signature_item (Module, name)));
        false
      | _ -> true)
;;

let declared_name_of_compiled : Compiled_sig.Item.t -> Item_namespace.Name.t
  = function
  | Type { decl; _ } -> Type, decl.name
  | Val { name; _ } -> Value, name
  | Exception { ctor; _ } -> Exception, ctor.name
  | Module { name; _ } | Module_alias { name; _ } | Implicit_module { name; _ }
    -> Module, name
  | Module_type { name; _ } -> Module_type, name
;;

let map_decl_paths (decl : Type_decl.t) ~f : Type_decl.t =
  let map = Type_expr_paths.map_type_paths ~f in
  let kind : Type_decl.Kind.t =
    match decl.kind with
    | Abstract | Abstract_unsized | Splice _ | Malformed _ -> decl.kind
    | Alias ty -> Alias (map ty)
    | Variant constructors ->
      Variant
        (List.map constructors ~f:(fun (name, tys) -> name, List.map tys ~f:map))
    | Record fields ->
      Record (List.map fields ~f:(fun (name, ty) -> name, map ty))
  in
  { decl with kind }
;;

(* A path that did not resolve, with the witness of the error saying why. *)
exception Unresolved_path of Error_sink.Reported.t

let clean_self_error
  ~(env : Env.t)
  ~self
  ~display_path
  (error : Typecheck_error.t)
  =
  let display_cn (cn : Canonical_name.t) =
    if not (Module_path.mentions_self cn.module_)
    then cn
    else (
      match display_path, Module_path.chop_prefix cn.module_ ~prefix:self with
      | Some dp, Some rest ->
        Canonical_name.create (Module_path.append dp rest) cn.name
      | _ ->
        Canonical_name.create (Module_path.program cn.module_.segments) cn.name)
  in
  let display_module (path : Module_path.t) =
    match display_path with
    | Some dp when Module_path.mentions_self path ->
      Module_path.substitute path [ self, dp ]
    | Some _ | None -> path
  in
  let restore_decl_path (p : Decl_path.t) =
    match p with
    | Resolved { name; _ } when Module_path.mentions_self name.module_ ->
      (match Hashtbl.find env.written_paths name with
       | Some written -> written
       | None -> Decl_path.of_canonical (display_cn name))
    | _ -> p
  in
  let rec clean_kind : Typecheck_error.Kind.t -> Typecheck_error.Kind.t
    = function
    | Hidden_by_signature { error; module_; erroneous } ->
      Hidden_by_signature
        { error = clean_kind error
        ; module_ = display_module module_
        ; erroneous
        }
    | Type_arity_mismatch { type_name; expected; got } ->
      Type_arity_mismatch
        { type_name = restore_decl_path type_name; expected; got }
    | Type_arg_kind_mismatch { type_name; param } ->
      Type_arg_kind_mismatch { type_name = restore_decl_path type_name; param }
    | Unbound_type p -> Unbound_type (restore_decl_path p)
    | Infinite_type_layout cn -> Infinite_type_layout (display_cn cn)
    | Cyclic_type_alias cn -> Cyclic_type_alias (display_cn cn)
    | Non_regular_recursive_alias cn ->
      Non_regular_recursive_alias (display_cn cn)
    | kind -> kind
  in
  { error with kind = clean_kind error.kind }
;;

let expand_aliases_in_compiled_sig
  fresh
  (program : Program_env.t)
  ~viewpoint
  sig_
  =
  Compiled_sig.map_types
    (Type_env.expand_aliases_for_viewpoint fresh program.type_env ~viewpoint)
    sig_
;;

let rec elaborate_mty
  ?(param_names = String.Set.empty)
  ?(macro_depth = 0)
  ?(macro_step = [])
  ?legacy_self
  ?display_path
  ?enclosing
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~self
  ~(env : Env.t)
  ~(report : Typecheck_error.t -> Error_sink.Reported.t)
  (mty : Module_type.t)
  : Compiled_sig.t
  =
  let env =
    match legacy_self with
    | Some legacy -> Env.add_legacy_remap env ~legacy ~self
    | None -> env
  in
  let witness = ref None in
  let note_witness w = if Option.is_none !witness then witness := Some w in
  let report_here error =
    let error = clean_self_error ~env ~self ~display_path error in
    let w = report error in
    note_witness w;
    w
  in
  let report_unit error = ignore (report_here error : Error_sink.Reported.t) in
  match mty.txt with
  | Functor _ ->
    let env =
      match env.self_module with
      | Some fname ->
        Env.add_self_functor (Env.with_self_module env None) fname self
      | None -> env
    in
    let rec collect_params env param_names acc (mty : Module_type.t) =
      match mty.txt with
      | Functor ((name, param_mty), rest) ->
        if Set.mem param_names name.txt
        then
          report_unit
            (Typecheck_error.create
               ~loc:name.loc
               (Duplicate_signature_item (Module, name.txt)));
        let param_id, param_self = fresh_self program in
        let param_legacy =
          Option.map legacy_self ~f:(fun ls ->
            Module_path.child ls (Name name.txt))
        in
        let param_display =
          Option.map display_path ~f:(fun dp ->
            Module_path.child dp (Name name.txt))
        in
        let param_sig =
          elaborate_mty
            ~macro_depth
            ~macro_step
            ?legacy_self:param_legacy
            ?display_path:param_display
            fresh
            program
            ~scope
            ~viewpoint
            ~self:param_self
            ~env:(Env.with_self_module env (Some name.txt))
            ~report:report_here
            param_mty
        in
        Option.iter (Compiled_sig.witness param_sig) ~f:note_witness;
        register_compiled_types program.type_env scope param_sig;
        let env =
          Env.add_module
            env
            name.txt
            { path = param_self
            ; sig_ = Lazy.from_val (Some param_sig)
            ; real = None
            ; local = None
            ; views = []
            }
        in
        let env =
          match param_legacy with
          | Some legacy -> Env.add_legacy_remap env ~legacy ~self:param_self
          | None -> env
        in
        let param =
          { Compiled_sig.Param.name = name.txt
          ; self = param_id
          ; sig_ = param_sig
          ; loc = name.loc
          }
        in
        collect_params env (Set.add param_names name.txt) (param :: acc) rest
      | Sig _ | Path _ | With _ ->
        let _result_id, result_self = fresh_self program in
        let result =
          elaborate_mty
            ~param_names
            ~macro_depth
            ~macro_step
            ?legacy_self
            ?display_path
            fresh
            program
            ~scope
            ~viewpoint
            ~self:result_self
            ~env
            ~report:report_here
            mty
        in
        Option.iter (Compiled_sig.witness result) ~f:note_witness;
        Compiled_sig.Functor
          { params = List.rev acc; result; witness = !witness }
    in
    collect_params env param_names [] mty
  | Path path ->
    let compiled =
      elaborate_path
        fresh
        program
        ~scope
        ~viewpoint
        ~self
        ~env
        ~loc:mty.loc
        ~report:report_here
        path
    in
    Option.iter (Compiled_sig.witness compiled) ~f:note_witness;
    (match compiled with
     | Sig ({ items; _ } as s) when not (Set.is_empty param_names) ->
       let items =
         check_param_collisions ~param_names items ~report:report_unit
       in
       Sig
         { s with
           items
         ; witness = Compiled_sig.first_witness !witness s.witness
         }
     | Functor ({ params; result; _ } as f) when not (Set.is_empty param_names)
       ->
       let param_names =
         List.fold params ~init:param_names ~f:(fun acc p ->
           if Set.mem acc p.name
           then
             report_unit
               (Typecheck_error.create
                  ~loc:p.loc
                  (Duplicate_signature_item (Module, p.name)));
           Set.add acc p.name)
       in
       let result =
         match result with
         | Sig ({ items; _ } as s) ->
           Compiled_sig.Sig
             { s with
               items =
                 check_param_collisions ~param_names items ~report:report_unit
             }
         | Functor _ -> result
       in
       Functor
         { f with
           result
         ; witness = Compiled_sig.first_witness !witness f.witness
         }
     | Sig _ | Functor _ ->
       Compiled_sig.with_witness
         compiled
         (Compiled_sig.first_witness !witness (Compiled_sig.witness compiled)))
  | With (base_mty, constraint_) ->
    let base =
      elaborate_mty
        ~param_names
        ~macro_depth
        ~macro_step
        ?enclosing
        fresh
        program
        ~scope
        ~viewpoint
        ~self
        ~env
        ~report:report_here
        base_mty
    in
    Option.iter (Compiled_sig.witness base) ~f:note_witness;
    register_compiled_types program.type_env scope base;
    let result =
      apply_constraint
        ?enclosing
        fresh
        program
        ~scope
        ~viewpoint
        ~env
        ~loc:mty.loc
        ~report:report_here
        base
        constraint_
    in
    Compiled_sig.with_witness
      result
      (Compiled_sig.first_witness !witness (Compiled_sig.witness result))
  | Sig raw_items ->
    elaborate_sig_items
      ~param_names
      ~macro_depth
      ~macro_step
      ?enclosing
      ?legacy_self
      ?display_path
      fresh
      program
      ~scope
      ~viewpoint
      ~self
      ~env
      ~report:report_here
      raw_items
    |> fun res ->
    Compiled_sig.with_witness
      res
      (Compiled_sig.first_witness !witness (Compiled_sig.witness res))

and elaborate_path
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~self
  ~(env : Env.t)
  ~loc
  ~report
  (path : Decl_path.t)
  : Compiled_sig.t
  =
  let dropped witness =
    Compiled_sig.Sig
      { self
      ; items = []
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = All witness
      ; witness = Some witness
      }
  in
  let instantiate compiled =
    let inst = Compiled_sig.instantiate_top fresh ~target:self compiled in
    inst
  in
  match path with
  | Path [ Name name ] when Map.mem env.module_types name ->
    let canon_name, name_loc, compiled = Map.find_exn env.module_types name in
    Type_env.record_module_type_reference
      program.type_env
      ~module_:scope
      ~declaration:name_loc
      canon_name
      ~loc;
    instantiate (force compiled)
  | path ->
    let in_env =
      match path with
      | Path segments ->
        (match Path.names segments with
         | Some (first :: (_ :: _ as rest)) ->
           (match Map.find env.failed_modules first with
            | Some witness -> `Failed witness
            | None ->
              (match Map.find env.modules first with
               | None -> `Not_in_env
               | Some entry ->
                 let prefix = List.drop_last_exn rest in
                 (match
                    Env_module.descend fresh ~scope ~viewpoint env entry prefix
                  with
                  | Error _ -> `Shadowed
                  | Ok sub ->
                    (match Env.sig_ sub with
                     | None -> `Not_in_env
                     | Some sub_sig ->
                       let last = List.last_exn rest in
                       (match
                          Compiled_sig.find_module_type_with_loc sub_sig last
                        with
                        | None -> `Shadowed
                        | Some (compiled, name_loc) ->
                          let mod_path =
                            Option.value_map
                              sub.real
                              ~default:sub.path
                              ~f:Module_scope.path
                          in
                          Type_env.record_module_type_reference
                            program.type_env
                            ~module_:scope
                            ~declaration:name_loc
                            (Canonical_name.create mod_path last)
                            ~loc;
                          `Found compiled)))))
         | Some ([] | [ _ ]) | None -> `Not_in_env)
      | Root _ | Resolved _ | Resolved_module _ -> `Not_in_env
    in
    (match in_env with
     | `Found compiled -> instantiate compiled
     | `Failed witness -> dropped witness
     | `Shadowed ->
       dropped (report (Typecheck_error.create ~loc (Unbound_module_type path)))
     | `Not_in_env ->
       (match env.local_lookup.find_module_type path with
        | Found compiled -> instantiate compiled
        | Shadowed ->
          dropped
            (report (Typecheck_error.create ~loc (Unbound_module_type path)))
        | Not_found ->
          (match Module_scope.find_module_type scope path ~loc with
           | Error error -> dropped (report error)
           | Ok (canon_name, name_loc, def_mty, def_scope) ->
             (match path with
              | Path _ | Root _ ->
                Type_env.record_module_type_reference
                  program.type_env
                  ~module_:scope
                  ~declaration:name_loc
                  canon_name
                  ~loc
              | Resolved _ | Resolved_module _ -> ());
             Program_env.use_module_type program canon_name;
             let from_seal =
               match Module_scope.view viewpoint canon_name.module_ with
               | Signature seal ->
                 let%bind.Option sealed_sig =
                   seal_compiled ~viewpoint fresh program seal
                 in
                 Compiled_sig.find_module_type sealed_sig canon_name.name
               | Members _ | Hidden -> None
             in
             (match from_seal with
              | Some sealed_mty -> instantiate sealed_mty
              | None ->
                if Program_env.is_compiling_module_type program canon_name
                then (
                  let w =
                    report
                      (Typecheck_error.create
                         ~loc
                         (Module_type_cycle
                            (Canonical_name.to_string canon_name)))
                  in
                  dropped w)
                else (
                  let compiled =
                    match
                      Program_env.find_compiled_module_type program canon_name
                    with
                    | Some cached -> cached
                    | None ->
                      compile_named
                        fresh
                        program
                        ~name:canon_name
                        ~name_loc
                        ~scope:def_scope
                        def_mty
                  in
                  instantiate compiled)))))

and resolve_module_entry
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~(env : Env.t)
  ~(loc : Loc.t)
  ~(report : Typecheck_error.t -> Error_sink.Reported.t)
  (target : Decl_path.t Located.t)
  : (Env.mod_entry, Error_sink.Reported.t) Result.t
  =
  let resolve_in_scope () =
    match env.local_lookup.find_module target.txt with
    | Found local ->
      Ok
        { Env.path = local.path
        ; sig_ = Lazy.from_val None
        ; real = local.real_scope
        ; local = Some local
        ; views = []
        }
    | Shadowed ->
      Error
        (report
           (Typecheck_error.create ~loc:target.loc (Unbound_module target.txt)))
    | Not_found ->
      (match
         Module_scope.find_module_ordered scope target.txt ~loc:target.loc
       with
       | Ok (real_mod, views) ->
         Ok
           { Env.path = Module_scope.path real_mod
           ; sig_ = Lazy.from_val None
           ; real = Some real_mod
           ; local = None
           ; views
           }
       | Error error -> Error (report error))
  in
  let resolve_from_env first more =
    match Map.find env.failed_modules first with
    | Some witness -> Error witness
    | None ->
      let found =
        match more, Map.find env.self_modules first with
        | next :: rest, Some binding when Map.mem binding.modules next ->
          Some (Map.find_exn binding.modules next, rest)
        | _ ->
          Option.map (Map.find env.modules first) ~f:(fun entry -> entry, more)
      in
      (match found with
       | None -> resolve_in_scope ()
       | Some (entry, []) -> Ok entry
       | Some (entry, more) ->
         (match Env_module.descend fresh ~scope ~viewpoint env entry more with
          | Ok entry -> Ok entry
          | Error unresolved ->
            Error
              (report
                 (Typecheck_error.create
                    ~loc:target.loc
                    (Env_module.error target.txt unresolved)))))
  in
  match target.txt with
  | Path segments ->
    (match Path.names segments with
     | Some (first :: more) -> resolve_from_env first more
     | _ ->
       (match
          resolve_functor_app_module
            fresh
            program
            ~scope
            ~viewpoint
            ~env
            ~loc
            ~report
            target.txt
        with
        | `Not_sig_local -> resolve_in_scope ()
        | `Error w -> Error w
        | `Resolved entry -> Ok entry))
  | Resolved_module path ->
    (match Module_scope.at_path scope path with
     | Some real_mod ->
       Ok
         { Env.path
         ; sig_ = Lazy.from_val None
         ; real = Some real_mod
         ; local = None
         ; views = []
         }
     | None ->
       let local =
         match env.local_lookup.find_module target.txt with
         | Found m -> Some m
         | Shadowed | Not_found -> None
       in
       Ok
         { Env.path
         ; sig_ = Lazy.from_val None
         ; real = Option.bind local ~f:(fun m -> m.real_scope)
         ; local
         ; views = []
         })
  | Root _ | Resolved _ -> resolve_in_scope ()

(* Resolves a functor application path [F(X1)(X2)...] where at least one of [F]
   or an argument [Xi] is a signature-local module in [env.modules]. Checks
   every argument against [F]'s parameter signature ONCE at [loc]. *)
and resolve_functor_app_module
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~(env : Env.t)
  ~(loc : Loc.t)
  ~(report : Typecheck_error.t -> Error_sink.Reported.t)
  (path : Decl_path.t)
  : [ `Not_sig_local
    | `Error of Error_sink.Reported.t
    | `Resolved of Env.mod_entry
    ]
  =
  let segments =
    match path with
    | Path segments | Root segments -> Some segments
    | Resolved _ | Resolved_module _ -> None
  in
  match segments with
  | None -> `Not_sig_local
  | Some segments ->
    let has_apply =
      List.exists segments ~f:(function
        | Path.Segment.Apply _ -> true
        | Name _ | Struct_arg _ -> false)
    in
    if not has_apply
    then `Not_sig_local
    else (
      let rec path_mentions_env (p : Decl_path.t) =
        match p with
        | Path (Name first :: _)
          when Map.mem env.modules first || Map.mem env.self_functors first ->
          true
        | Path segs | Root segs ->
          List.exists segs ~f:(function
            | Path.Segment.Apply (f, args) ->
              (match p with
               | Path (Apply _ :: _)
                 when Map.mem env.modules f || Map.mem env.self_functors f ->
                 true
               | _ -> List.exists args ~f:path_mentions_env)
            | Name _ | Struct_arg _ -> false)
        | Resolved _ | Resolved_module _ -> false
      in
      if not (path_mentions_env path)
      then `Not_sig_local
      else (
        let resolve_alias_sig (target : Module_path.t) : Compiled_sig.t option =
          match Env_module.resolve fresh ~scope ~viewpoint env target with
          | Ok (Sig { sig_; _ }) -> Some sig_
          | Ok (Other (Real m)) ->
            Option.map (compile_seal fresh program m) ~f:(fun s ->
              s.instantiated)
          | Ok (Other (Local _ | Path _)) | Error _ -> None
        in
        (* [real] is the module whose signature [result_sig] is, if it has a
           real one: what tells a member its signature hides from one it lacks. *)
        let finish_rest
          ?(real : Module_scope.t option)
          ~(applied_path : Module_path.t)
          ~(result_sig : Compiled_sig.t option)
          rest_segs
          =
          match rest_segs with
          | [] ->
            `Resolved
              { Env.path = applied_path
              ; sig_ = Lazy.from_val result_sig
              ; real
              ; local = None
              ; views = []
              }
          | _ ->
            (match Path.names rest_segs with
             | Some rest_names ->
               (match result_sig with
                | Some sig_ ->
                  let applied : Env.mod_entry =
                    { path = applied_path
                    ; sig_ = Lazy.from_val (Some sig_)
                    ; real
                    ; local = None
                    ; views = []
                    }
                  in
                  (match
                     Env_module.descend
                       fresh
                       ~scope
                       ~viewpoint
                       env
                       applied
                       rest_names
                   with
                   | Ok sub -> `Resolved sub
                   | Error unresolved ->
                     `Error
                       (report
                          (Typecheck_error.create
                             ~loc
                             (Env_module.error path unresolved))))
                | None ->
                  `Resolved
                    { Env.path =
                        Module_path.append
                          applied_path
                          (names_segments rest_names)
                    ; sig_ = Lazy.from_val None
                    ; real = None
                    ; local = None
                    ; views = []
                    })
             | None ->
               (* Chained functor application, e.g.
                  [Outer(Variant).Inner(Atom)]. *)
               let base_name = sprintf "__app_%d" (Fresh.id fresh) in
               let env' =
                 Env.add_module
                   env
                   base_name
                   { path = applied_path
                   ; sig_ = Lazy.from_val result_sig
                   ; real = None
                   ; local = None
                   ; views = []
                   }
               in
               resolve_functor_app_module
                 fresh
                 program
                 ~scope
                 ~viewpoint
                 ~env:env'
                 ~loc
                 ~report
                 (Decl_path.Path (Path.Segment.Name base_name :: rest_segs)))
        in
        let with_names segs =
          match path with
          | Root _ -> Decl_path.Root segs
          | Path _ | Resolved _ | Resolved_module _ -> Decl_path.Path segs
        in
        match
          List.find_mapi segments ~f:(fun i -> function
            | Path.Segment.Apply (f, args) -> Some (i, f, args)
            | Name _ | Struct_arg _ -> None)
        with
        | None -> `Not_sig_local
        | Some (i, functor_name, arg_paths) ->
          let rest_segs = List.drop segments (i + 1) in
          let functor_decl_path =
            with_names
              (List.take segments i @ [ Path.Segment.Name functor_name ])
          in
          let functor_res =
            match functor_decl_path with
            | Path [ Name f ] when Map.mem env.self_functors f ->
              Ok (`Self_functor (Map.find_exn env.self_functors f))
            | Path [ Name f ] when Map.mem env.modules f ->
              let entry = Map.find_exn env.modules f in
              (match Env.sig_ entry, entry.real with
               | Some _, _ -> Ok (`Compiled (entry.path, Env.sig_ entry))
               | None, Some real_mod -> Ok (`Real real_mod)
               | None, None -> Ok (`Compiled (entry.path, None)))
            | _ when path_mentions_env functor_decl_path ->
              (match
                 resolve_module_entry
                   fresh
                   program
                   ~scope
                   ~viewpoint
                   ~env
                   ~loc
                   ~report
                   (Located.create ~loc functor_decl_path)
               with
               | Error w -> Error w
               | Ok entry ->
                 (match Env.sig_ entry, entry.real with
                  | Some _, _ -> Ok (`Compiled (entry.path, Env.sig_ entry))
                  | None, Some real_mod -> Ok (`Real real_mod)
                  | None, None -> Ok (`Compiled (entry.path, None))))
            | _ ->
              (match
                 Module_scope.find_module_ordered
                   ~functor_ok:true
                   scope
                   functor_decl_path
                   ~loc
               with
               | Ok (real_functor, _) -> Ok (`Real real_functor)
               | Error err -> Error (report err))
          in
          (match functor_res with
           | Error w -> `Error w
           | Ok functor_kind ->
             let args_res =
               List.fold_result arg_paths ~init:[] ~f:(fun acc arg_path ->
                 match
                   resolve_module_entry
                     fresh
                     program
                     ~scope
                     ~viewpoint
                     ~env
                     ~loc
                     ~report
                     (Located.create ~loc arg_path)
                 with
                 | Ok entry -> Ok (entry :: acc)
                 | Error w -> Error w)
             in
             (match args_res with
              | Error w -> `Error w
              | Ok rev_args ->
                let args = List.rev rev_args in
                let arg_paths_canonical =
                  List.map args ~f:(fun (e : Env.mod_entry) -> e.path)
                in
                let apply_compiled fpath params result witness =
                  if List.length args <> List.length params
                  then
                    `Error
                      (report
                         (Typecheck_error.create
                            ~loc
                            (Functor_arity
                               { functor_ = functor_name
                               ; expected = List.length params
                               ; got = List.length args
                               })))
                  else (
                    let applied_path =
                      match Module_path.split_last fpath with
                      | Some (parent, last) ->
                        Module_path.child
                          parent
                          (Apply (last, arg_paths_canonical))
                      | None -> fpath
                    in
                    let failed = ref witness in
                    let subst_result =
                      List.fold2_exn
                        params
                        args
                        ~init:result
                        ~f:(fun acc (param : Compiled_sig.Param.t) arg ->
                          (match Env.sig_ arg with
                           | Some arg_sig ->
                             (match
                                match_compiled_sig
                                  fresh
                                  program
                                  ~viewpoint
                                  ~resolve_alias:resolve_alias_sig
                                  ~arg_path:arg.path
                                  ~arg_sig
                                  ~param_sig:param.sig_
                              with
                              | None -> ()
                              | Some err_kind ->
                                let w =
                                  report
                                    (Typecheck_error.create
                                       ~loc
                                       (Functor_argument_mismatch
                                          { functor_ = functor_name
                                          ; param = param.name
                                          ; error = err_kind
                                          }))
                                in
                                if Option.is_none !failed then failed := Some w)
                           | None -> ());
                          Compiled_sig.substitute_root
                            fresh
                            ~self:param.self
                            ~target:arg.path
                            acc)
                    in
                    let subst_result =
                      Compiled_sig.instantiate_top
                        fresh
                        subst_result
                        ~target:applied_path
                    in
                    register_compiled_types program.type_env scope subst_result;
                    match !failed with
                    | Some w -> `Error w
                    | None ->
                      finish_rest
                        ~applied_path
                        ~result_sig:(Some subst_result)
                        rest_segs)
                in
                (match functor_kind with
                 | `Self_functor fpath ->
                   let applied_path =
                     match Module_path.split_last fpath with
                     | Some (parent, last) ->
                       Module_path.child
                         parent
                         (Apply (last, arg_paths_canonical))
                     | None -> fpath
                   in
                   finish_rest ~applied_path ~result_sig:None rest_segs
                 | `Compiled
                     ( fpath
                     , Some (Compiled_sig.Functor { params; result; witness })
                     ) -> apply_compiled fpath params result witness
                 | `Compiled (_, _) ->
                   `Error
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Not_a_functor functor_name)))
                 | `Real real_functor ->
                   let fpath = Module_scope.path real_functor in
                   let sealed_functor =
                     List.rev (Module_scope.scopes_out real_functor)
                     |> List.find_map ~f:(fun anc ->
                       let anc_path = Module_scope.path anc in
                       if Program_env.is_compiling_seal program anc_path
                       then None
                       else (
                         let%bind.Option suffix =
                           Module_path.chop_prefix fpath ~prefix:anc_path
                         in
                         let%bind.Option { instantiated; _ } =
                           compile_seal fresh program anc
                         in
                         match
                           Compiled_sig.descend fresh instantiated suffix
                         with
                         | Some
                             (Compiled_sig.Functor { params; result; witness })
                           -> Some (params, result, witness)
                         | _ -> None))
                   in
                   (match sealed_functor with
                    | Some (params, result, witness) ->
                      apply_compiled fpath params result witness
                    | None ->
                      (match Module_scope.functor_definition real_functor with
                       | None ->
                         `Error
                           (report
                              (Typecheck_error.create
                                 ~loc
                                 (Not_a_functor functor_name)))
                       | Some (def_scope, raw_params, _result_seal) ->
                         if List.length args <> List.length raw_params
                         then
                           `Error
                             (report
                                (Typecheck_error.create
                                   ~loc
                                   (Functor_arity
                                      { functor_ = functor_name
                                      ; expected = List.length raw_params
                                      ; got = List.length args
                                      })))
                         else (
                           let applied_path =
                             match Module_path.split_last fpath with
                             | Some (parent, last) ->
                               Module_path.child
                                 parent
                                 (Apply (last, arg_paths_canonical))
                             | None -> fpath
                           in
                           (* Compile each parameter signature in [def_scope]
                              and check each signature-local argument against
                              it. *)
                           let failed = ref None in
                           let _param_env =
                             List.fold2_exn
                               raw_params
                               args
                               ~init:(Env.empty ())
                               ~f:(fun penv (pname, pmty) arg ->
                                 let _pid, pself = fresh_self program in
                                 let psig =
                                   elaborate_mty
                                     fresh
                                     program
                                     ~scope:def_scope
                                     ~viewpoint:def_scope
                                     ~self:pself
                                     ~env:penv
                                     ~report:(fun err ->
                                       Typecheck_error.explained_by
                                         Signature_check
                                         err;
                                       Error_sink.Reported.assume
                                         Signature_check)
                                     pmty
                                 in
                                 (match Env.sig_ arg with
                                  | Some arg_sig ->
                                    (match
                                       match_compiled_sig
                                         fresh
                                         program
                                         ~viewpoint
                                         ~resolve_alias:resolve_alias_sig
                                         ~arg_path:arg.path
                                         ~arg_sig
                                         ~param_sig:psig
                                     with
                                     | None -> ()
                                     | Some err_kind ->
                                       let w =
                                         report
                                           (Typecheck_error.create
                                              ~loc
                                              (Functor_argument_mismatch
                                                 { functor_ = functor_name
                                                 ; param = pname.txt
                                                 ; error = err_kind
                                                 }))
                                       in
                                       if Option.is_none !failed
                                       then failed := Some w)
                                  | None -> ());
                                 let psig_subst =
                                   Compiled_sig.instantiate_top
                                     fresh
                                     psig
                                     ~target:arg.path
                                 in
                                 Env.add_module
                                   penv
                                   pname.txt
                                   { path = arg.path
                                   ; sig_ = Lazy.from_val (Some psig_subst)
                                   ; real = arg.real
                                   ; local = arg.local
                                   ; views = arg.views
                                   })
                           in
                           match !failed with
                           | Some w -> `Error w
                           | None ->
                             (* Build a compiled view of [real_functor]'s result
                                types substituted with [param -> arg] and
                                [fpath -> applied_path] (longer param prefixes
                                first so [fpath.X] does not become [applied.X]). *)
                             let substitution =
                               List.map2_exn
                                 raw_params
                                 args
                                 ~f:(fun (pname, _) arg ->
                                   ( Module_path.child fpath (Name pname.txt)
                                   , arg.path ))
                               @ [ fpath, applied_path ]
                             in
                             (* A sealed module's members are its signature's. *)
                             let rec build_result_sig
                               (real_mod : Module_scope.t)
                               ~cur_path
                               =
                               match compile_seal fresh program real_mod with
                               | Some seal ->
                                 Compiled_sig.substitute_paths
                                   fresh
                                   substitution
                                   seal.instantiated
                               | None -> build_items real_mod ~cur_path
                             and build_items real_mod ~cur_path =
                               let items =
                                 List.filter_map
                                   (Module_scope.declarations real_mod)
                                   ~f:(fun toplevel ->
                                     match
                                       (fst (Toplevel.unattributed toplevel))
                                         .txt
                                     with
                                     | Type d ->
                                       let real_cn =
                                         Module_scope.canonical_name
                                           real_mod
                                           d.name.txt
                                       in
                                       (match
                                          Type_env.check
                                            program.type_env
                                            real_cn
                                        with
                                        | Ok checked ->
                                          let decl =
                                            Compiled_sig
                                            .substitute_paths_type_decl
                                              fresh
                                              substitution
                                              checked
                                          in
                                          let decl =
                                            match
                                              Module_scope.type_visibility
                                                viewpoint
                                                real_cn
                                            with
                                            | Abstract ->
                                              { decl with kind = Abstract }
                                            | Abstract_unsized ->
                                              { decl with
                                                kind = Abstract_unsized
                                              }
                                            | Transparent | Hidden -> decl
                                          in
                                          Some
                                            (Compiled_sig.Item.Type
                                               { decl
                                               ; reflected = None
                                               ; loc = d.name.loc
                                               ; name_loc = d.name.loc
                                               })
                                        | Error _ -> None)
                                     | Module (sub, _)
                                     | Sealed_module (sub, _, _) ->
                                       if List.exists
                                            raw_params
                                            ~f:(fun (p, _) ->
                                              String.equal p.txt sub.txt)
                                       then None
                                       else (
                                         let sub_mod =
                                           Module_scope.enter real_mod sub.txt
                                         in
                                         let sub_sig =
                                           build_result_sig
                                             sub_mod
                                             ~cur_path:
                                               (Module_path.child
                                                  cur_path
                                                  (Name sub.txt))
                                         in
                                         Some
                                           (Module
                                              { name = sub.txt
                                              ; sig_ = sub_sig
                                              ; loc = sub.loc
                                              ; name_loc = sub.loc
                                              }))
                                     | _ -> None)
                               in
                               Compiled_sig.Sig
                                 { self = cur_path
                                 ; items
                                 ; named_sigs = Canonical_name.Set.empty
                                 ; direct_sigs = Canonical_name.Set.empty
                                 ; sig_origin = None
                                 ; dropped = Intact
                                 ; witness = None
                                 }
                             in
                             let result_sig =
                               build_result_sig
                                 real_functor
                                 ~cur_path:applied_path
                             in
                             register_compiled_types
                               program.type_env
                               scope
                               result_sig;
                             finish_rest
                               ~real:real_functor
                               ~applied_path
                               ~result_sig:(Some result_sig)
                               rest_segs))))))))

and resolve_type_path
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~(env : Env.t)
  ~(report : Typecheck_error.t -> Error_sink.Reported.t)
  (path : Decl_path.t Located.t)
  : Decl_path.t Located.t
  =
  let record_type_ref (cn : Canonical_name.t) =
    match path.txt with
    | Path _ | Root _ ->
      let real_cn =
        if not (Module_path.mentions_self cn.module_)
        then cn
        else (
          let best =
            List.filter_map env.legacy_remaps ~f:(fun (legacy, self_path) ->
              Module_path.chop_prefix cn.module_ ~prefix:self_path
              |> Option.map ~f:(fun rest ->
                ( List.length self_path.segments
                , Canonical_name.create (Module_path.append legacy rest) cn.name
                )))
            |> List.max_elt ~compare:(Comparable.lift Int.compare ~f:fst)
          in
          match best with
          | Some (_, mapped) -> mapped
          | None -> cn)
      in
      if not (Module_path.mentions_self real_cn.module_)
      then
        Type_env.record_pending_type_reference
          program.type_env
          ~module_:scope
          real_cn
          ~loc:path.loc
    | Resolved _ | Resolved_module _ -> ()
  in
  let resolved cn =
    Env.record_written env cn path.txt;
    record_type_ref cn;
    { path with txt = Decl_path.resolved cn }
  in
  let resolved_with_views cn views =
    Env.record_written env cn path.txt;
    record_type_ref cn;
    { path with txt = Decl_path.Resolved { name = cn; views } }
  in
  let fail err = raise (Unresolved_path (report err)) in
  let unbound ?hidden_by () =
    let error = Typecheck_error.Kind.Unbound_type path.txt in
    let kind : Typecheck_error.Kind.t =
      match hidden_by with
      | None -> error
      | Some module_ ->
        Hidden_by_signature { error; module_; erroneous = false }
    in
    fail (Typecheck_error.create ~loc:path.loc kind)
  in
  let resolve_in_scope () =
    match env.local_lookup.find_type path.txt with
    | Found cn -> resolved cn
    | Shadowed -> unbound ()
    | Not_found ->
      (match
         Module_scope.find_type_ordered
           scope
           path.txt
           ~loc:path.loc
           ~unbound:(fun p -> Typecheck_error.Kind.Unbound_type p)
       with
       | Ok cn -> resolved cn
       | Error err -> fail err)
  in
  (* The type [ty_name] of the module [entry] of signature [sub_sig]: one its
     signature left out as erroneous is explained by why, and one of its real
     module it hides is said to be. *)
  let type_in_sig (entry : Env.mod_entry) sub_sig ty_name =
    match find_type_in_compiled_sig sub_sig ~name:ty_name with
    | Some (found_cn, _, _) -> resolved found_cn
    | None ->
      (match
         Compiled_sig.Dropped.witness_of
           (Compiled_sig.dropped sub_sig)
           (Type, ty_name)
       with
       | Some witness -> raise (Unresolved_path witness)
       | None ->
         let hidden =
           Option.exists entry.real ~f:(fun real ->
             Module_scope.has_member real Type ty_name)
         in
         unbound ?hidden_by:(Option.some_if hidden entry.path) ())
  in
  let resolve_segments ~is_root (segments : Path.Segment.t list) =
    match List.rev segments with
    | Name ty_name :: (_ :: _ as rev_mod_segs) ->
      let mod_segs = List.rev rev_mod_segs in
      let mod_path =
        if is_root then Decl_path.Root mod_segs else Decl_path.Path mod_segs
      in
      let first_failed =
        if is_root
        then None
        else (
          match mod_segs with
          | Name first :: _ -> Map.find env.failed_modules first
          | _ -> None)
      in
      let self_binding =
        if is_root || Option.is_some first_failed
        then None
        else (
          match mod_segs with
          | Name first :: more ->
            Option.map (Map.find env.self_modules first) ~f:(fun b -> b, more)
          | _ -> None)
      in
      (match self_binding with
       | Some (b, []) when Map.mem b.types ty_name ->
         resolved (Map.find_exn b.types ty_name)
       | Some (b, (Name next :: _ as more)) when Map.mem b.modules next ->
         resolve_type_path
           fresh
           program
           ~scope
           ~viewpoint
           ~env:{ env with modules = b.modules; self_module = None }
           ~report
           { path with txt = Path (more @ [ Name ty_name ]) }
       | Some _ | None ->
         let first_in_env =
           (not is_root)
           &&
           match mod_segs with
           | Name first :: _ -> Map.mem env.modules first
           | _ -> false
         in
         Option.iter first_failed ~f:(fun witness ->
           raise (Unresolved_path witness));
         let has_apply =
           List.exists mod_segs ~f:(function
             | Path.Segment.Apply _ -> true
             | Name _ | Struct_arg _ -> false)
         in
         let type_in_entry (entry : Env.mod_entry) =
           match Env.sig_ entry, entry.real, entry.local with
           | Some sub_sig, _, _ -> type_in_sig entry sub_sig ty_name
           | None, Some real_mod, _ ->
             (match
                Module_scope.type_in_module ~viewpoint ~target:real_mod ty_name
              with
              | Some (cn, _) -> resolved_with_views cn entry.views
              | None -> unbound ())
           | None, None, Some local ->
             (match local.find_type ty_name with
              | Some cn -> resolved_with_views cn entry.views
              | None -> unbound ())
           | None, None, None ->
             resolved_with_views
               (Canonical_name.create entry.path ty_name)
               entry.views
         in
         if has_apply
         then (
           match
             resolve_functor_app_module
               fresh
               program
               ~scope
               ~viewpoint
               ~env
               ~loc:path.loc
               ~report
               mod_path
           with
           | `Not_sig_local -> resolve_in_scope ()
           | `Error witness -> raise (Unresolved_path witness)
           | `Resolved entry -> type_in_entry entry)
         else if first_in_env
         then (
           match
             resolve_module_entry
               fresh
               program
               ~scope
               ~viewpoint
               ~env
               ~loc:path.loc
               ~report
               (Located.create ~loc:path.loc mod_path)
           with
           | Error witness -> raise (Unresolved_path witness)
           | Ok entry -> type_in_entry entry)
         else (
           let late_entry =
             if is_root
             then None
             else (
               match mod_segs with
               | Name first :: _ ->
                 let%bind.Option entry = Map.find env.late_modules first in
                 if Result.is_error
                      (Module_scope.find_module_ordered
                         scope
                         (Path [ Name first ])
                         ~loc:path.loc)
                 then Some (first, entry)
                 else None
               | _ -> None)
           in
           match late_entry with
           | Some (first, entry) ->
             let env =
               Env.add_module
                 (Env.with_late_modules env String.Map.empty)
                 first
                 entry
             in
             resolve_type_path fresh program ~scope ~viewpoint ~env ~report path
           | None -> resolve_in_scope ()))
    | _ -> resolve_in_scope ()
  in
  match path.txt with
  | Resolved { name = cn; views = [] }
    when (not (List.is_empty env.legacy_remaps))
         && Option.is_none (Module_scope.at_path scope cn.module_) ->
    let sorted_remaps =
      List.sort env.legacy_remaps ~compare:(fun (a, _) (b, _) ->
        Int.compare (List.length b.segments) (List.length a.segments))
    in
    let mapped_mod = Module_path.substitute cn.module_ sorted_remaps in
    if Module_path.equal mapped_mod cn.module_
    then path
    else resolved (Canonical_name.create mapped_mod cn.name)
  | Resolved _ | Resolved_module _ -> path
  | Path [ Name name ] when Map.mem env.types name ->
    resolved (Map.find_exn env.types name)
  | Path segments -> resolve_segments ~is_root:false segments
  | Root segments -> resolve_segments ~is_root:true segments

and apply_constraint
  ?enclosing
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~(env : Env.t)
  ~loc
  ~report
  (sig_ : Compiled_sig.t)
  (constraint_ : Module_type.Constraint.t)
  : Compiled_sig.t
  =
  let invalid msg =
    ignore
      (report (Typecheck_error.create ~loc (Invalid_constraint msg))
       : Error_sink.Reported.t);
    sig_
  in
  match constraint_ with
  | With_type (modules, with_decl) ->
    let name = with_decl.name.txt in
    let apply_rhs ~params ~rhs ?reflected () =
      let module_path = List.map modules ~f:(fun m -> m.txt) in
      let rhs_size : Compiled_sig.Rhs_size.t =
        match Type.canonical_ty rhs with
        | TVar ({ state = Unbound _; _ } as var)
          when not (Type.Var.is_sized_ty var) -> Inferred
        | _ ->
          if Type_env.with_viewpoint program.type_env viewpoint (fun () ->
               Package_sig.is_type_decl_sized
                 fresh
                 program.type_env
                 { Signature.Type_decl.name; params; kind = Alias rhs })
          then Sized
          else Unsized
      in
      match
        Compiled_sig.apply_with_type
          ?reflected
          ~rhs_size
          fresh
          ~module_path
          ~name
          ~params
          ~rhs
          ~loc
          sig_
      with
      | Error msg -> invalid msg
      | Ok (updated, cn, target_size) ->
        (match rhs_size, target_size, Type.canonical_ty rhs with
         | Inferred, `Sized, TVar var -> Package_sig.attach_sized_ty var
         | _ -> ());
        if Module_path.mentions_self cn.module_
        then
          Type_env.declare_compiled
            program.type_env
            scope
            cn
            { name; params; kind = Alias rhs };
        updated
    in
    (match enclosing, with_decl.kind with
     | Some enclosing, Alias rhs_syntax ->
       (match
          map_decl_paths
            with_decl
            ~f:(resolve_type_path fresh program ~scope ~viewpoint ~env ~report)
        with
        | exception Unresolved_path _ -> sig_
        | resolved_decl ->
          let rhs_syntax =
            match resolved_decl.kind with
            | Alias rhs -> rhs
            | _ -> rhs_syntax
          in
          let param_map, params =
            List.fold_map
              resolved_decl.params
              ~init:String.Map.empty
              ~f:(fun acc (param : Type_decl.Param.t Located.t) ->
                match param.txt with
                | Ty pname | Unsized_ty pname ->
                  let arg =
                    Type.ATy (TVar (Type.Var.create (Fresh.id fresh) Generic))
                  in
                  Map.set acc ~key:pname ~data:arg, arg
                | Row pname ->
                  let arg =
                    Type.ARow (RVar (Type.Var.create (Fresh.id fresh) Generic))
                  in
                  Map.set acc ~key:pname ~data:arg, arg
                | Mode pname ->
                  let mv = Mode.Var.create_generic (Fresh.modes fresh) in
                  let arg = Type.AMode (Mode_arg.Var mv) in
                  Map.set acc ~key:pname ~data:arg, arg)
          in
          (match
             Type_env.elaborate_with_enclosing
               ~local_lookup:(local_lookup_of_env fresh ~scope ~viewpoint env)
               program.type_env
               scope
               ~viewpoint
               ~enclosing
               ~params:param_map
               rhs_syntax
           with
           | Error err ->
             ignore (report err : Error_sink.Reported.t);
             sig_
           | Ok rhs -> apply_rhs ~params ~rhs ()))
     | _ ->
       (match Type_decl_check.error ~type_name:name with_decl with
        | Some err ->
          ignore (report err : Error_sink.Reported.t);
          sig_
        | None ->
          (match
             map_decl_paths
               with_decl
               ~f:
                 (resolve_type_path
                    fresh
                    program
                    ~scope
                    ~viewpoint
                    ~env
                    ~report)
           with
           | exception Unresolved_path _ -> sig_
           | resolved_decl ->
             let _tmp_id, tmp_self = fresh_self program in
             let tmp_cn = Canonical_name.create tmp_self name in
             Type_env.declare_sig
               ~report
               ~local_lookup:(local_lookup_of_env fresh ~scope ~viewpoint env)
               program.type_env
               scope
               tmp_cn
               resolved_decl;
             (match Type_env.check program.type_env tmp_cn with
              | Error _ -> sig_
              | Ok { params; kind = Alias rhs; _ } ->
                let reflected = Type_env.reflected program.type_env tmp_cn in
                apply_rhs ~params ~rhs ?reflected ()
              | Ok _ -> invalid "Expected a type alias in with-type constraint"))))
  | With_module (mod_name, target_path) ->
    (match
       resolve_module_entry
         fresh
         program
         ~scope
         ~viewpoint
         ~env
         ~loc
         ~report
         target_path
     with
     | Error _ -> sig_
     | Ok target_entry ->
       let descend_target prefix =
         match
           Env_module.descend_module
             fresh
             ~scope
             ~viewpoint
             env
             target_entry
             prefix
         with
         | Ok (Sig { sig_; _ }) -> Some (`Sig sig_)
         | Ok (Other (Real real)) -> Some (`Real real)
         | Ok (Other (Local local)) -> Some (`Local local)
         | Ok (Other (Path path)) -> Some (`Path path)
         | Error _ -> None
       in
       let con_with_abbr tcn params =
         let ty = Type_env.con program.type_env ~viewpoint tcn params in
         match ty with
         | Type.TCon (name', _) when Canonical_name.equal name' tcn -> ty
         | Type.TVar { abbreviation = Some { name = name'; _ }; _ }
           when Canonical_name.equal name' tcn -> ty
         | _ ->
           Fresh.abbreviation fresh { name = tcn; args = params } ~target:ty
       in
       let has_submodule ~prefix = Option.is_some (descend_target prefix) in
       let resolve_type ~prefix ~(decl : Signature.Type_decl.t) =
         let sized_ok tcn tdecl =
           match decl.kind with
           | Abstract_unsized -> true
           | Abstract | Alias _ | Variant _ | Record _ ->
             Type_env.with_viewpoint program.type_env viewpoint (fun () ->
               Package_sig.is_type_decl_sized
                 fresh
                 program.type_env
                 ~name:tcn
                 tdecl)
         in
         let resolve_canonical ~mismatch_loc tcn =
           match Type_env.check_decl_if_safe program.type_env tcn with
           | Some tdecl ->
             if Compiled_sig.same_param_kinds decl.params tdecl.params
                && sized_ok tcn tdecl
             then `Found (con_with_abbr tcn decl.params)
             else `Mismatch mismatch_loc
           | None ->
             let params_ok =
               match Type_env.params program.type_env tcn with
               | Some tparams ->
                 Compiled_sig.same_param_kinds decl.params tparams
               | None -> true
             in
             let unsized_mismatch =
               match decl.kind with
               | Abstract_unsized -> false
               | Abstract | Alias _ | Variant _ | Record _ ->
                 Type_env.with_viewpoint program.type_env viewpoint (fun () ->
                   Type_env.is_unsized_abstract program.type_env tcn)
             in
             if (not params_ok) || unsized_mismatch
             then `Mismatch mismatch_loc
             else `Found (Type.TCon (tcn, decl.params))
         in
         match descend_target prefix with
         | None -> `Missing
         | Some (`Sig sub_sig) ->
           (match find_type_in_compiled_sig sub_sig ~name:decl.name with
            | None -> `Missing
            | Some (tcn, tdecl, tloc) ->
              if Compiled_sig.same_param_kinds decl.params tdecl.params
                 && sized_ok tcn tdecl
              then `Found (con_with_abbr tcn decl.params)
              else `Mismatch tloc)
         | Some (`Real sub_mod) ->
           (match
              Module_scope.type_in_module ~viewpoint ~target:sub_mod decl.name
            with
            | None -> `Missing
            | Some (tcn, tloc) -> resolve_canonical ~mismatch_loc:tloc tcn)
         | Some (`Local sub_local) ->
           (match sub_local.find_type decl.name with
            | None -> `Missing
            | Some tcn -> resolve_canonical ~mismatch_loc:loc tcn)
         | Some (`Path sub_path) ->
           resolve_canonical
             ~mismatch_loc:loc
             (Canonical_name.create sub_path decl.name)
       in
       let check_manifest ~prefix ~(decl : Signature.Type_decl.t) ~loc:_ =
         let strengthen tcn (tdecl : Signature.Type_decl.t) =
           let kind =
             match Module_scope.type_visibility viewpoint tcn with
             | Abstract -> Signature.Type_decl.Kind.Abstract
             | Abstract_unsized -> Signature.Type_decl.Kind.Abstract_unsized
             | Transparent | Hidden -> tdecl.kind
           in
           match kind with
           | Abstract | Abstract_unsized ->
             { tdecl with kind = Alias (Type.TCon (tcn, tdecl.params)) }
           | Alias _ | Variant _ | Record _ -> { tdecl with kind }
         in
         match descend_target prefix with
         | None -> ()
         | Some (`Sig sub_sig) ->
           (match find_type_in_compiled_sig sub_sig ~name:decl.name with
            | None ->
              ignore
                (report
                   (Typecheck_error.create
                      ~loc
                      (Signature_missing { kind = "type"; name = decl.name }))
                 : Error_sink.Reported.t)
            | Some (tcn, tdecl, defined_at) ->
              let tdecl = strengthen tcn tdecl in
              if not
                   (type_decls_compatible
                      fresh
                      program
                      ~viewpoint
                      ~a_name:tcn
                      tdecl
                      decl)
              then
                ignore
                  (report
                     (Typecheck_error.create
                        ~loc
                        (Signature_type_mismatch
                           { name = decl.name; defined_at }))
                   : Error_sink.Reported.t))
         | Some (`Real sub_mod) ->
           (match
              Module_scope.type_in_module ~viewpoint ~target:sub_mod decl.name
            with
            | None ->
              let missing_path =
                match target_path.txt with
                | Path segs ->
                  Decl_path.Path
                    (segs
                     @ List.map prefix ~f:(fun n -> Path.Segment.Name n)
                     @ [ Path.Segment.Name decl.name ])
                | _ ->
                  Decl_path.of_canonical
                    (Canonical_name.create
                       (Module_scope.path sub_mod)
                       decl.name)
              in
              ignore
                (report
                   (Typecheck_error.create
                      ~loc:target_path.loc
                      (Unbound_type missing_path))
                 : Error_sink.Reported.t)
            | Some (tcn, defined_at) ->
              (match Type_env.check_decl_if_safe program.type_env tcn with
               | None -> ()
               | Some tdecl ->
                 let tdecl = strengthen tcn tdecl in
                 if not
                      (type_decls_compatible
                         fresh
                         program
                         ~viewpoint
                         ~a_name:tcn
                         tdecl
                         decl)
                 then
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Signature_type_mismatch
                              { name = decl.name; defined_at }))
                      : Error_sink.Reported.t)))
         | Some (`Local sub_local) ->
           (match sub_local.find_type decl.name with
            | None ->
              ignore
                (report
                   (Typecheck_error.create
                      ~loc
                      (Signature_missing { kind = "type"; name = decl.name }))
                 : Error_sink.Reported.t)
            | Some tcn ->
              (match Type_env.check_decl_if_safe program.type_env tcn with
               | None -> ()
               | Some tdecl ->
                 let tdecl = strengthen tcn tdecl in
                 if not
                      (type_decls_compatible
                         fresh
                         program
                         ~viewpoint
                         ~a_name:tcn
                         tdecl
                         decl)
                 then
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Signature_type_mismatch
                              { name = decl.name; defined_at = loc }))
                      : Error_sink.Reported.t)))
         | Some (`Path _) -> ()
       in
       let updated, updated_decls =
         Compiled_sig.apply_with_module
           fresh
           ~name:mod_name.txt
           ~loc
           ~has_submodule
           ~resolve_type
           ~check_manifest
           ~report:(fun err -> ignore (report err : Error_sink.Reported.t))
           sig_
       in
       List.iter updated_decls ~f:(fun (cn, decl) ->
         if Module_path.mentions_self cn.module_
         then Type_env.declare_compiled program.type_env scope cn decl);
       updated)

and elaborate_sig_items
  ~param_names
  ?(macro_depth = 0)
  ?(macro_step = [])
  ?enclosing
  ?legacy_self
  ?display_path
  fresh
  (program : Program_env.t)
  ~scope
  ~viewpoint
  ~self
  ~(env : Env.t)
  ~(report : Typecheck_error.t -> Error_sink.Reported.t)
  (raw_items : Module_type.Item.t list)
  : Compiled_sig.t
  =
  Work.incr Module_scope.module_type_work;
  let own_self_name = env.self_module in
  let env = Env.with_self_module env None in
  let add_local_module (e : Env.t) name entry =
    let e =
      { (Env.add_module e name entry) with
        self_modules = Map.remove e.self_modules name
      }
    in
    match own_self_name with
    | Some self_name -> Env.add_self_submodule e ~self_name ~sub_name:name entry
    | None -> e
  in
  let witness = ref None in
  let dropped = ref Compiled_sig.Dropped.Intact in
  let note_witness w = if Option.is_none !witness then witness := Some w in
  let add_dropped dropped' =
    dropped := Compiled_sig.Dropped.union !dropped dropped'
  in
  let drop witness members =
    note_witness witness;
    add_dropped
      (Items
         (Namespace.Name.Map.of_alist_reduce
            (List.map members ~f:(fun member -> member, witness))
            ~f:(fun first _ -> first)))
  in
  let drop_item witness (item : Module_type.Item.t) =
    drop witness (written_members item)
  in
  let report_sig err =
    let err = clean_self_error ~env ~self ~display_path err in
    let w = report err in
    note_witness w;
    w
  in
  let report_item (item : Module_type.Item.t) (splice_loc : Loc.t option) err =
    let err =
      match splice_loc with
      | None -> err
      | Some splice ->
        Generated.wrap_error (Generated.for_sig_item ~splice item) err
    in
    report_sig err
  in
  let any_splice_failed = ref false in
  let max_sig_splice_depth = 64 in
  let record_sig_error err =
    any_splice_failed := true;
    let w =
      match Typecheck_error.reported err with
      | Some witness ->
        note_witness witness;
        witness
      | None -> report_sig err
    in
    add_dropped (All w)
  in
  let report_depth_overflow ~origin =
    record_sig_error
      (Typecheck_error.create
         ~loc:origin
         (Declaration_splice_failed
            (Error.of_string
               (sprintf
                  "Signature splice expansion exceeded maximum depth (%d)"
                  max_sig_splice_depth))))
  in
  let eval_sig_macro kind (macro : Syntax.Macro.t) ~origin =
    match
      Program_env.evaluate_sig_macro_fn program scope kind macro ~loc:origin
    with
    | Ok fn -> Ok fn
    | Error err ->
      record_sig_error err;
      Error ()
  in
  let apply_sig_macro_raw
    (type a)
    (input_kind : a Generated_syntax.t)
    (fn : Interpreter.Value.t)
    (input : a)
    ~loc
    ~agreement_loc
    ~code
    ~step
    ~relocate_origin
    =
    match
      Program_env.apply_sig_macro
        program
        scope
        fn
        ~input_kind
        ~input
        ~loc
        ~agreement_loc
        ~code
        ~step
        ~relocate_origin
    with
    | Ok items -> Ok items
    | Error err ->
      record_sig_error err;
      Error ()
  in
  let rec collect_apply_rest acc = function
    | ({ txt = Module_type.Item.Apply_rest m; loc } : Module_type.Item.t)
      :: rest -> collect_apply_rest ((m, loc) :: acc) rest
    | rest -> List.rev acc, rest
  in
  let rec expand_sig_items ~depth ~step ~splice_loc items =
    let apply_default ~active_default ~agreement_loc ~item_idx expanded =
      match active_default with
      | None -> expanded
      | Some (d_fn, d_macro, d_loc) ->
        let d_expr = Syntax.Macro.to_expr d_macro in
        let default_step = -1 :: item_idx :: step in
        let rec go k acc raw_outputs failed = function
          | [] ->
            if not failed
            then
              Program_env.record_splice
                program
                ~viewpoint:scope
                ~loc:agreement_loc
                ~code:(Some d_expr)
                ~step:default_step
                (Sig_items (List.concat (List.rev raw_outputs)));
            List.concat (List.rev acc)
          | ((item : Module_type.Item.t), (orig_splice_loc, item_depth, _))
            :: rest ->
            let origin = Option.value orig_splice_loc ~default:d_loc in
            if item_depth >= max_sig_splice_depth
            then (
              report_depth_overflow ~origin;
              go (k + 1) acc raw_outputs true rest)
            else (
              match
                apply_sig_macro_raw
                  Generated_syntax.Sig_item
                  d_fn
                  item
                  ~loc:origin
                  ~agreement_loc:None
                  ~code:d_expr
                  ~step:(k :: default_step)
                  ~relocate_origin:[ item ]
              with
              | Error () ->
                if not failed
                then
                  Program_env.record_splice_failure
                    program
                    ~viewpoint:scope
                    ~loc:agreement_loc
                    ~code:(Some d_expr)
                    ~step:default_step
                    (Error_sink.Reported.assume Splice_error);
                go (k + 1) acc raw_outputs true rest
              | Ok generated ->
                let expanded_out =
                  expand_sig_items
                    ~depth:(item_depth + 1)
                    ~step:(k :: default_step)
                    ~splice_loc:(Some origin)
                    generated
                in
                go
                  (k + 1)
                  (expanded_out :: acc)
                  (generated :: raw_outputs)
                  failed
                  rest)
        in
        go 0 [] [] false expanded
    in
    let rec loop ~active_default item_idx acc = function
      | [] -> List.concat (List.rev acc)
      | ({ txt = Module_type.Item.Default_apply macro; loc } :
          Module_type.Item.t)
        :: rest ->
        let origin = Option.value splice_loc ~default:loc in
        let next_default =
          match eval_sig_macro Item macro ~origin with
          | Ok fn -> Some (fn, macro, origin)
          | Error () -> None
        in
        loop ~active_default:next_default (item_idx + 1) acc rest
      | { txt = Apply_rest _; _ } :: _ as all_rest ->
        let macros, tail = collect_apply_rest [] all_rest in
        let outer_loc = snd (List.hd_exn macros) in
        let outer_origin = Option.value splice_loc ~default:outer_loc in
        let next_step = if depth = 0 then [] else item_idx :: step in
        if depth + List.length macros > max_sig_splice_depth
        then (
          report_depth_overflow ~origin:outer_origin;
          List.concat (List.rev acc))
        else (
          let rec eval_all acc_fns = function
            | [] -> Ok (List.rev acc_fns)
            | (macro, m_loc) :: rest ->
              let m_origin = Option.value splice_loc ~default:m_loc in
              (match eval_sig_macro Block macro ~origin:m_origin with
               | Ok fn ->
                 eval_all ((fn, macro, m_origin, m_loc) :: acc_fns) rest
               | Error () -> Error ())
          in
          match eval_all [] macros with
          | Error () -> List.concat (List.rev acc)
          | Ok fns ->
            (* Compose outer-on-inner: innermost runs on [tail], outer runs on
               its output. *)
            let indexed_fns = List.mapi fns ~f:(fun k entry -> k, entry) in
            let applied =
              List.fold_right
                indexed_fns
                ~init:(Ok tail)
                ~f:(fun (k, (fn, macro, m_origin, m_loc)) cur ->
                  match cur with
                  | Error () -> Error ()
                  | Ok items ->
                    let m_step =
                      if k = 0 then next_step else k :: item_idx :: step
                    in
                    apply_sig_macro_raw
                      Generated_syntax.Sig_items
                      fn
                      items
                      ~loc:m_origin
                      ~agreement_loc:(Some m_loc)
                      ~code:(Syntax.Macro.to_expr macro)
                      ~step:m_step
                      ~relocate_origin:items)
            in
            let final =
              match applied with
              | Error () -> []
              | Ok generated ->
                let expanded =
                  expand_sig_items
                    ~depth:(depth + List.length macros)
                    ~step:(item_idx :: step)
                    ~splice_loc:(Some outer_origin)
                    generated
                in
                apply_default
                  ~active_default
                  ~agreement_loc:outer_loc
                  ~item_idx
                  expanded
            in
            List.concat (List.rev (final :: acc)))
      | ({ txt = Apply (macro, inner); loc } : Module_type.Item.t) :: rest ->
        let origin = Option.value splice_loc ~default:loc in
        let next_step = if depth = 0 then [] else item_idx :: step in
        let produced =
          if depth >= max_sig_splice_depth
          then (
            report_depth_overflow ~origin;
            [])
          else (
            match eval_sig_macro Item macro ~origin with
            | Error () -> []
            | Ok fn ->
              (match
                 apply_sig_macro_raw
                   Generated_syntax.Sig_item
                   fn
                   inner
                   ~loc:origin
                   ~agreement_loc:(Some loc)
                   ~code:(Syntax.Macro.to_expr macro)
                   ~step:next_step
                   ~relocate_origin:[ inner ]
               with
               | Error () -> []
               | Ok generated ->
                 let expanded =
                   expand_sig_items
                     ~depth:(depth + 1)
                     ~step:(item_idx :: step)
                     ~splice_loc:(Some origin)
                     generated
                 in
                 apply_default
                   ~active_default
                   ~agreement_loc:loc
                   ~item_idx
                   expanded))
        in
        loop ~active_default (item_idx + 1) (produced :: acc) rest
      | ({ txt = Include_apply (macro, block_items); loc } : Module_type.Item.t)
        :: rest ->
        let origin = Option.value splice_loc ~default:loc in
        let next_step = if depth = 0 then [] else item_idx :: step in
        let produced =
          if depth >= max_sig_splice_depth
          then (
            report_depth_overflow ~origin;
            [])
          else (
            match eval_sig_macro Block macro ~origin with
            | Error () -> []
            | Ok fn ->
              (match
                 apply_sig_macro_raw
                   Generated_syntax.Sig_items
                   fn
                   block_items
                   ~loc:origin
                   ~agreement_loc:(Some loc)
                   ~code:(Syntax.Macro.to_expr macro)
                   ~step:next_step
                   ~relocate_origin:block_items
               with
               | Error () -> []
               | Ok generated ->
                 let expanded =
                   expand_sig_items
                     ~depth:(depth + 1)
                     ~step:(item_idx :: step)
                     ~splice_loc:(Some origin)
                     generated
                 in
                 apply_default
                   ~active_default
                   ~agreement_loc:loc
                   ~item_idx
                   expanded))
        in
        loop ~active_default (item_idx + 1) (produced :: acc) rest
      | ({ txt = Include_splice expr; loc } : Module_type.Item.t) :: rest ->
        let origin = Option.value splice_loc ~default:loc in
        let produced =
          if depth >= max_sig_splice_depth
          then (
            report_depth_overflow ~origin;
            [])
          else (
            match
              Program_env.evaluate_sig_splice program scope expr ~loc:origin
            with
            | Ok generated ->
              let expanded =
                expand_sig_items
                  ~depth:(depth + 1)
                  ~step:(item_idx :: step)
                  ~splice_loc:(Some origin)
                  generated
              in
              apply_default
                ~active_default
                ~agreement_loc:loc
                ~item_idx
                expanded
            | Error err ->
              record_sig_error err;
              [])
        in
        loop ~active_default (item_idx + 1) (produced :: acc) rest
      | item :: rest ->
        let next_step = if depth = 0 then [] else item_idx :: step in
        let produced =
          apply_default
            ~active_default
            ~agreement_loc:item.loc
            ~item_idx
            [ item, (splice_loc, depth, next_step) ]
        in
        loop ~active_default (item_idx + 1) (produced :: acc) rest
    in
    loop ~active_default:None 0 [] items
  in
  let raw_items =
    expand_sig_items
      ~depth:macro_depth
      ~step:macro_step
      ~splice_loc:None
      raw_items
  in
  let declared =
    ref
      (Set.fold
         param_names
         ~init:Item_namespace.Name.Set.empty
         ~f:(fun acc name -> Set.add acc (Module, name)))
  in
  let accept_name ~report ~loc (name : Item_namespace.Name.t) =
    match name with
    | Value, _ -> true
    | _ when Set.mem !declared name ->
      ignore
        (report (Typecheck_error.create ~loc (Duplicate_signature_item name))
         : Error_sink.Reported.t);
      false
    | _ ->
      declared := Set.add !declared name;
      true
  in
  let display_member_name member =
    match display_path with
    | Some dp -> Module_path.to_string (Module_path.child dp (Name member))
    | None -> member
  in
  (* Detect mutual module-alias cycles within the same signature (e.g.
     [module M = N; module N = M]), matching [Module_scope]'s cycle reporting. *)
  let written_aliases =
    List.filter_map
      raw_items
      ~f:(fun ((item : Module_type.Item.t), (splice_loc, _, _)) ->
        match item.txt with
        | Module_alias (name, target) ->
          Some (name.txt, (target, item, splice_loc))
        | _ -> None)
  in
  let cyclic_aliases = String.Hash_set.create () in
  let cyclic_alias_first = ref None in
  let () =
    let state = String.Table.create () in
    let rec dfs name =
      match Hashtbl.find state name with
      | Some `Done -> false
      | Some `Visiting ->
        Hash_set.add cyclic_aliases name;
        true
      | None ->
        Hashtbl.set state ~key:name ~data:`Visiting;
        let in_cycle =
          match List.Assoc.find written_aliases name ~equal:String.equal with
          | Some ({ txt = Path (Name next :: _); _ }, _, _)
            when List.Assoc.mem written_aliases next ~equal:String.equal ->
            dfs next
          | _ -> false
        in
        Hashtbl.set state ~key:name ~data:`Done;
        if in_cycle then Hash_set.add cyclic_aliases name;
        in_cycle
    in
    List.iter written_aliases ~f:(fun (name, (target, item, splice_loc)) ->
      if dfs name && Option.is_none !cyclic_alias_first
      then (
        let w =
          report_item
            item
            splice_loc
            (Typecheck_error.create
               ~loc:target.loc
               (Module_alias_cycle (display_member_name name)))
        in
        cyclic_alias_first := Some w;
        drop w []))
  in
  let add_own_type (e : Env.t) name =
    let cn = Canonical_name.create self name in
    let e = Env.add_type e name cn in
    match Option.bind own_self_name ~f:(Map.find e.self_modules) with
    | None -> e
    | Some binding ->
      Env.add_self_module
        e
        (Option.value_exn own_self_name)
        { binding with types = Map.set binding.types ~key:name ~data:cn }
  in
  let written_types =
    List.filter_map raw_items ~f:(fun ((item : Module_type.Item.t), _) ->
      match item.txt with
      | Type decl -> Some decl.name.txt
      | _ -> None)
  in
  (* Step 1: In order, expand [Include]s, check duplicate names, and set up the
     one elaboration of each submodule and module type, and the one resolution
     of each module alias. An [Include] sees the items before it. A submodule or
     module type sees them and the signature's written types; it is elaborated
     when first needed (by a later [Include], or by step 3), once: elaborating
     it again for each would take time exponential in nesting. *)
  let before =
    ref
      (match own_self_name with
       | Some self_name ->
         Env.add_self_module
           env
           self_name
           { types = String.Map.empty; modules = String.Map.empty }
       | None -> env)
  in
  let initial_env = !before in
  let with_written_types (e : Env.t) =
    List.fold written_types ~init:e ~f:add_own_type
  in
  let add_compiled_to_env (e : Env.t) (item : Compiled_sig.Item.t) : Env.t =
    match item with
    | Type { decl; _ } -> add_own_type e decl.name
    | Module { name; sig_; _ } ->
      add_local_module
        e
        name
        { path = Module_path.child self (Name name)
        ; sig_ = Lazy.from_val (Some sig_)
        ; real = None
        ; local = None
        ; views = []
        }
    | Module_alias { name; target; views; _ } ->
      add_local_module
        e
        name
        { path = target
        ; sig_ = Lazy.from_val None
        ; real = None
        ; local = None
        ; views
        }
    | Module_type { name; sig_; name_loc; _ } ->
      Env.add_module_type
        e
        name
        ( Canonical_name.create (Option.value display_path ~default:self) name
        , name_loc
        , Lazy.from_val sig_ )
    | Implicit_module { name; type_params = []; implicit_params = []; sig_; _ }
      ->
      add_local_module
        e
        name
        { path = Module_path.child self (Name name)
        ; sig_ = Lazy.from_val (Some sig_)
        ; real = None
        ; local = None
        ; views = []
        }
    | Implicit_module _ | Val _ | Exception _ -> e
  in
  (* Step 2: declare the signature's types in the type environment, in order:
     after step 1, or those queued so far as soon as what an [Include] or module
     alias elaborates looks one up. A type's paths see the modules before it (as
     paths: their signatures are not needed) and all the signature's types known
     by then. *)
  let type_decl_valid = String.Table.create () in
  let known_types = ref String.Map.empty in
  let know_type name =
    known_types
    := Map.set !known_types ~key:name ~data:(Canonical_name.create self name)
  in
  List.iter written_types ~f:know_type;
  let pre_env = ref initial_env in
  let pending = Queue.create () in
  let pre_declare = function
    | `Compiled (Compiled_sig.Item.Type { decl; _ }) ->
      let cn = Canonical_name.create self decl.name in
      if Module_path.mentions_self self
      then Type_env.declare_compiled program.type_env scope cn decl
    | `Compiled (Module { name; sig_; _ }) ->
      pre_env
      := add_local_module
           !pre_env
           name
           { path = Module_path.child self (Name name)
           ; sig_ = Lazy.from_val (Some sig_)
           ; real = None
           ; local = None
           ; views = []
           }
    | `Compiled (Module_alias { name; target; views; _ }) ->
      pre_env
      := add_local_module
           !pre_env
           name
           { path = target
           ; sig_ = Lazy.from_val None
           ; real = None
           ; local = None
           ; views
           }
    | `Compiled (Module_type { name; sig_; name_loc; _ }) ->
      pre_env
      := Env.add_module_type
           !pre_env
           name
           ( Canonical_name.create (Option.value display_path ~default:self) name
           , name_loc
           , Lazy.from_val sig_ )
    | `Compiled
        (Implicit_module
          { name; type_params = []; implicit_params = []; sig_; _ }) ->
      pre_env
      := add_local_module
           !pre_env
           name
           { path = Module_path.child self (Name name)
           ; sig_ = Lazy.from_val (Some sig_)
           ; real = None
           ; local = None
           ; views = []
           }
    | `Compiled (Implicit_module _ | Val _ | Exception _) -> ()
    | `Written
        (({ txt = Type decl; loc } as item : Module_type.Item.t), splice_loc) ->
      let report_this = report_item item splice_loc in
      let cn = Canonical_name.create self decl.name.txt in
      let declare_failed failed =
        if Module_path.mentions_self self
        then
          Type_env.declare_sig
            ~report:report_this
            ~failed
            program.type_env
            scope
            cn
            { decl with kind = Malformed decl.kind };
        drop failed (members_of_type decl);
        Hashtbl.set type_decl_valid ~key:decl.name.txt ~data:false
      in
      (match decl.kind with
       | Abstract_unsized -> Type_env.note_unsized_type program.type_env
       | _ -> ());
      (match decl.kind with
       | Splice _ ->
         let w =
           report_this (Typecheck_error.create ~loc Splice_in_signature)
         in
         declare_failed w
       | Malformed _ -> declare_failed (Error_sink.Reported.assume Syntax_error)
       | _ ->
         (match
            Type_decl_check.error
              ~allow_unsized:true
              ~type_name:(display_member_name decl.name.txt)
              decl
          with
          | Some err ->
            let w = report_this err in
            declare_failed w
          | None ->
            (match
               map_decl_paths
                 decl
                 ~f:
                   (resolve_type_path
                      fresh
                      program
                      ~scope
                      ~viewpoint
                      ~env:!pre_env
                      ~report:report_this)
             with
             | exception Unresolved_path witness -> declare_failed witness
             | resolved_decl ->
               if Module_path.mentions_self self
               then
                 Type_env.declare_sig
                   ~report:report_this
                   ~local_lookup:
                     (local_lookup_of_env fresh ~scope ~viewpoint !pre_env)
                   program.type_env
                   scope
                   cn
                   resolved_decl;
               Hashtbl.set type_decl_valid ~key:decl.name.txt ~data:true)))
    | `Module (_, (name : Name.t), _) ->
      pre_env
      := add_local_module
           !pre_env
           name.txt
           { path = Module_path.child self (Name name.txt)
           ; sig_ = Lazy.from_val None
           ; real = None
           ; local = None
           ; views = []
           }
    | `Module_alias (_, (name : Name.t), resolved) ->
      (match resolved with
       | Ok entry -> pre_env := add_local_module !pre_env name.txt entry
       | Error witness -> pre_env := Env.fail_module !pre_env name.txt witness)
    | `Module_type _ | `Written _ | `Implicit_module _ -> ()
  in
  let flush_pending () =
    if not (Queue.is_empty pending)
    then (
      pre_env
      := Map.fold !known_types ~init:!pre_env ~f:(fun ~key ~data:_ e ->
           add_own_type e key);
      let entries = Queue.to_list pending in
      Queue.clear pending;
      List.iter entries ~f:pre_declare)
  in
  let queue entries =
    List.iter entries ~f:(fun entry ->
      (match entry with
       | `Compiled (Compiled_sig.Item.Type { decl; _ }) -> know_type decl.name
       | `Compiled _
       | `Written _
       | `Module _
       | `Module_type _
       | `Module_alias _
       | `Implicit_module _ -> ());
      Queue.enqueue pending entry);
    entries
  in
  let included_named_sigs = ref Canonical_name.Set.empty in
  let included_direct_sigs = ref Canonical_name.Set.empty in
  let only_named_includes = ref (not !any_splice_failed) in
  let included_bundle = Queue.create () in
  let included_manifest_types = String.Table.create () in
  let flat_entries =
    Type_env.declaring_on_demand
      program.type_env
      self
      ~declare:flush_pending
      ~f:(fun () ->
        List.concat_map
          raw_items
          ~f:
            (fun
              ((item : Module_type.Item.t), (splice_loc, item_depth, item_step))
            ->
            let report_this = report_item item splice_loc in
            (match item.txt with
             | Include _
             | Include_splice _
             | Apply _
             | Include_apply _
             | Default_apply _
             | Apply_rest _ -> ()
             | _ -> only_named_includes := false);
            queue
            @@
            match item.txt with
            | Include inc_mty ->
              let compiled_inc =
                elaborate_mty
                  ~macro_depth:item_depth
                  ~macro_step:item_step
                  ?enclosing
                  ?legacy_self
                  fresh
                  program
                  ~scope
                  ~viewpoint
                  ~self
                  ~env:(with_written_types !before)
                  ~report:report_this
                  inc_mty
              in
              Option.iter (Compiled_sig.witness compiled_inc) ~f:note_witness;
              add_dropped (Compiled_sig.dropped compiled_inc);
              (match compiled_inc with
               | Functor _ ->
                 only_named_includes := false;
                 add_dropped
                   (All
                      (report_this
                         (Typecheck_error.create
                            ~loc:inc_mty.loc
                            (Invalid_constraint
                               "A functor type is not a signature"))));
                 []
               | Sig
                   { items = inc_items; named_sigs; direct_sigs; sig_origin; _ }
                 ->
                 included_named_sigs
                 := Set.union !included_named_sigs named_sigs;
                 included_direct_sigs
                 := Set.union !included_direct_sigs direct_sigs;
                 (match sig_origin with
                  | Some (Named { name = inc_name; with_types }) ->
                    Queue.enqueue included_bundle (inc_name, with_types)
                  | Some (Include_bundle xs) ->
                    List.iter xs ~f:(Queue.enqueue included_bundle)
                  | None -> only_named_includes := false);
                 register_compiled_types program.type_env scope compiled_inc;
                 List.filter_map inc_items ~f:(fun ci ->
                   let same_manifest_type =
                     match ci with
                     | Compiled_sig.Item.Type
                         { decl = { name; params = []; kind = Alias rhs }; _ }
                       ->
                       (match Hashtbl.find included_manifest_types name with
                        | Some prev_rhs -> Type.same_ty prev_rhs rhs
                        | None -> false)
                     | _ -> false
                   in
                   if same_manifest_type
                   then None
                   else (
                     let dname = declared_name_of_compiled ci in
                     if accept_name ~report:report_this ~loc:item.loc dname
                     then (
                       (match ci with
                        | Compiled_sig.Item.Type
                            { decl = { name; params = []; kind = Alias rhs }
                            ; _
                            } ->
                          Hashtbl.set
                            included_manifest_types
                            ~key:name
                            ~data:rhs
                        | _ -> ());
                       before := add_compiled_to_env !before ci;
                       Some (`Compiled ci))
                     else None)))
            | _ ->
              let ok =
                match Stag_syntax.Interface.declared_name item with
                | None -> true
                | Some dname ->
                  accept_name ~report:report_this ~loc:item.loc dname
              in
              if not ok
              then []
              else (
                let sub_legacy name =
                  Option.map legacy_self ~f:(fun ls ->
                    Module_path.child ls (Name name))
                in
                let sub_display name =
                  Option.map display_path ~f:(fun dp ->
                    Module_path.child dp (Name name))
                in
                match item.txt with
                | Module (name, sub_mty) ->
                  let sub_self = Module_path.child self (Name name.txt) in
                  let env =
                    Env.with_self_module
                      (with_written_types !before)
                      (Some name.txt)
                  in
                  let sub_sig =
                    lazy
                      (elaborate_mty
                         ~macro_depth:item_depth
                         ~macro_step:item_step
                         ?legacy_self:(sub_legacy name.txt)
                         ?display_path:(sub_display name.txt)
                         fresh
                         program
                         ~scope
                         ~viewpoint
                         ~self:sub_self
                         ~env
                         ~report:report_this
                         sub_mty)
                  in
                  before
                  := add_local_module
                       !before
                       name.txt
                       { path = sub_self
                       ; sig_ = Lazy.map sub_sig ~f:Option.some
                       ; real = None
                       ; local = None
                       ; views = []
                       };
                  [ `Module (item, name, sub_sig) ]
                | Module_type (name, sub_mty) ->
                  let _sub_id, sub_self = fresh_self program in
                  let env = with_written_types !before in
                  let canon_name =
                    Canonical_name.create
                      (Option.value display_path ~default:self)
                      name.txt
                  in
                  Type_env.record_module_type_reference
                    program.type_env
                    ~module_:scope
                    ~declaration:name.loc
                    canon_name
                    ~loc:name.loc;
                  let sub_sig =
                    lazy
                      (elaborate_mty
                         ~macro_depth:item_depth
                         ~macro_step:item_step
                         ?display_path:(sub_display name.txt)
                         fresh
                         program
                         ~scope
                         ~viewpoint
                         ~self:sub_self
                         ~env
                         ~report:report_this
                         sub_mty
                       |> Compiled_sig.with_named_sig canon_name)
                  in
                  before
                  := Env.add_module_type
                       !before
                       name.txt
                       (canon_name, name.loc, sub_sig);
                  [ `Module_type (item, name, sub_sig) ]
                | Module_alias (name, target) ->
                  let resolved =
                    if Hash_set.mem cyclic_aliases name.txt
                    then Error (Option.value_exn !cyclic_alias_first)
                    else
                      resolve_module_entry
                        fresh
                        program
                        ~scope
                        ~viewpoint
                        ~env:!before
                        ~loc:target.loc
                        ~report:report_this
                        target
                  in
                  (match resolved with
                   | Ok entry ->
                     before := add_local_module !before name.txt entry
                   | Error witness ->
                     before := Env.fail_module !before name.txt witness);
                  [ `Module_alias (item, name, resolved) ]
                | Type _ | Val _ | Exception _ ->
                  [ `Written (item, splice_loc) ]
                | Implicit_module
                    { name
                    ; type_params
                    ; implicit_params
                    ; mty = im_mty
                    ; fallback
                    } ->
                  let sub_self = Module_path.child self (Name name.txt) in
                  let base_env = with_written_types !before in
                  let compiled_im =
                    lazy
                      (let seen_tp = String.Hash_set.create () in
                       let _, tp_self = fresh_self program in
                       let rigid_params =
                         List.filter_map
                           type_params
                           ~f:(fun (tp : Type_decl.Param.t Located.t) ->
                             let pname = Type_decl.Param.name tp.txt in
                             if Hash_set.strict_add seen_tp pname
                                |> Hash_set.Ok_or_duplicate.is_duplicate
                             then (
                               ignore
                                 (report_this
                                    (Typecheck_error.create
                                       ~loc:tp.loc
                                       (Duplicate_type_parameter
                                          { type_name = name.txt
                                          ; param = pname
                                          }))
                                  : Error_sink.Reported.t);
                               None)
                             else (
                               match tp.txt with
                               | (Ty pname | Unsized_ty pname) as param ->
                                 let cn = Canonical_name.create tp_self pname in
                                 Type_env.declare_compiled
                                   program.type_env
                                   scope
                                   cn
                                   { Signature.Type_decl.name = pname
                                   ; params = []
                                   ; kind = rigid_param_kind param
                                   };
                                 Some
                                   (Type_env.Implicit_param.Ty
                                      (pname, cn, Type.TCon (cn, [])))
                               | Mode pname ->
                                 let mv =
                                   Mode.Var.create_generic program.modes
                                 in
                                 Some (Type_env.Implicit_param.Mode (pname, mv))
                               | Row _ ->
                                 ignore
                                   (report_this
                                      (Typecheck_error.create
                                         ~loc:tp.loc
                                         (Implicit_module_unsupported_param
                                            { name = name.txt; param = pname }))
                                    : Error_sink.Reported.t);
                                 None))
                       in
                       let im_enclosing =
                         if List.is_empty rigid_params
                         then enclosing
                         else (
                           let param_map =
                             List.map rigid_params ~f:(function
                               | Type_env.Implicit_param.Ty (pname, _, ty) ->
                                 pname, Type.ATy ty
                               | Mode (pname, mv) ->
                                 pname, Type.AMode (Mode_arg.Var mv))
                             |> String.Map.of_alist_exn
                           in
                           Some
                             (Type_env.enclosing_with_params
                                program.type_env
                                ~outer:enclosing
                                ~params:param_map))
                       in
                       let param_env = ref base_env in
                       let seen_ip = String.Hash_set.create () in
                       let compiled_params =
                         List.filter_map
                           implicit_params
                           ~f:(fun ((pname : Name.t), pmty) ->
                             if Hash_set.strict_add seen_ip pname.txt
                                |> Hash_set.Ok_or_duplicate.is_duplicate
                             then (
                               ignore
                                 (report_this
                                    (Typecheck_error.create
                                       ~loc:pname.loc
                                       (Duplicate_signature_item
                                          (Module, pname.txt)))
                                  : Error_sink.Reported.t);
                               None)
                             else (
                               let pid, pself = fresh_self program in
                               let psig =
                                 elaborate_mty
                                   ~macro_depth:item_depth
                                   ~macro_step:item_step
                                   ?enclosing:im_enclosing
                                   fresh
                                   program
                                   ~scope
                                   ~viewpoint
                                   ~self:pself
                                   ~env:!param_env
                                   ~report:report_this
                                   pmty
                               in
                               Option.iter
                                 (Compiled_sig.witness psig)
                                 ~f:note_witness;
                               (match psig with
                                | Functor _ ->
                                  ignore
                                    (report_this
                                       (Typecheck_error.create
                                          ~loc:pmty.loc
                                          Implicit_functor_sig)
                                     : Error_sink.Reported.t)
                                | Sig _ ->
                                  register_compiled_types
                                    program.type_env
                                    scope
                                    psig);
                               param_env
                               := add_local_module
                                    !param_env
                                    pname.txt
                                    { path = pself
                                    ; sig_ = Lazy.from_val (Some psig)
                                    ; real = None
                                    ; local = None
                                    ; views = []
                                    };
                               Some
                                 { Compiled_sig.Param.name = pname.txt
                                 ; self = pid
                                 ; sig_ = psig
                                 ; loc = pname.loc
                                 }))
                       in
                       let res_sig =
                         elaborate_mty
                           ~macro_depth:item_depth
                           ~macro_step:item_step
                           ?enclosing:im_enclosing
                           ?legacy_self:(sub_legacy name.txt)
                           ?display_path:(sub_display name.txt)
                           fresh
                           program
                           ~scope
                           ~viewpoint
                           ~self:sub_self
                           ~env:!param_env
                           ~report:report_this
                           im_mty
                       in
                       Option.iter
                         (Compiled_sig.witness res_sig)
                         ~f:note_witness;
                       (match res_sig with
                        | Functor _ ->
                          ignore
                            (report_this
                               (Typecheck_error.create
                                  ~loc:im_mty.loc
                                  Implicit_functor_sig)
                             : Error_sink.Reported.t)
                        | Sig _
                          when (not (Compiled_sig.is_dropped res_sig))
                               && Option.is_none (Compiled_sig.witness res_sig)
                               && Set.is_empty (Compiled_sig.named_sigs res_sig)
                          ->
                          ignore
                            (report_this
                               (Typecheck_error.create
                                  ~loc:item.loc
                                  (Implicit_module_no_named_sig
                                     { name = name.txt }))
                             : Error_sink.Reported.t)
                        | Sig _ -> ());
                       let compiled_type_params, compiled_params, res_sig =
                         if List.is_empty rigid_params
                         then [], compiled_params, res_sig
                         else (
                           let cn_to_var = Canonical_name.Table.create () in
                           let gen_params =
                             List.map rigid_params ~f:(function
                               | Type_env.Implicit_param.Ty (pname, cn, _ty) ->
                                 let tv =
                                   Type.Var.create (Fresh.id fresh) Generic
                                 in
                                 if rigid_param_sized program cn
                                 then Package_sig.attach_sized_ty tv;
                                 let v = Type.TVar tv in
                                 Hashtbl.set cn_to_var ~key:cn ~data:v;
                                 pname, Type.ATy v
                               | Mode (pname, mv) ->
                                 pname, Type.AMode (Mode_arg.Var mv))
                           in
                           let replace_ty ty =
                             Compiled_sig.rewrite_ty_cons
                               fresh
                               ~needs_rewrite:(Hashtbl.mem cn_to_var)
                               ~rewrite_con:(fun cn args ->
                                 match Hashtbl.find cn_to_var cn, args with
                                 | Some v, [] -> `Replace v
                                 | _ -> `Unchanged)
                               ty
                           in
                           let compiled_params =
                             List.map compiled_params ~f:(fun p ->
                               { p with
                                 sig_ = Compiled_sig.map_types replace_ty p.sig_
                               })
                           in
                           let res_sig =
                             Compiled_sig.map_types replace_ty res_sig
                           in
                           gen_params, compiled_params, res_sig)
                       in
                       (match
                          Implicit_termination.check
                            ~name:name.txt
                            ~loc:item.loc
                            ~implicit_params:compiled_params
                            ~result_sig:res_sig
                        with
                        | Ok () -> ()
                        | Error err ->
                          ignore (report_this err : Error_sink.Reported.t));
                       { Compiled_sig.Implicit_module.name = name.txt
                       ; fallback
                       ; type_params = compiled_type_params
                       ; implicit_params = compiled_params
                       ; sig_ = res_sig
                       ; loc = item.loc
                       ; name_loc = name.loc
                       })
                  in
                  if List.is_empty type_params && List.is_empty implicit_params
                  then
                    before
                    := add_local_module
                         !before
                         name.txt
                         { path = sub_self
                         ; sig_ =
                             Lazy.map compiled_im ~f:(fun im -> Some im.sig_)
                         ; real = None
                         ; local = None
                         ; views = []
                         };
                  [ `Implicit_module (item, name, compiled_im) ]
                | Include _
                | Include_splice _
                | Apply _
                | Include_apply _
                | Default_apply _
                | Apply_rest _ -> assert false)))
  in
  (* Keep only the last [val] of each name, as in OCaml. *)
  let flat_entries =
    let seen_vals = String.Hash_set.create () in
    List.rev flat_entries
    |> List.filter ~f:(function
      | `Compiled (Compiled_sig.Item.Val { name; _ })
      | `Written ({ txt = Val { name = { txt = name; _ }; _ }; _ }, _) ->
        Hash_set.strict_add seen_vals name |> Hash_set.Ok_or_duplicate.is_ok
      | `Compiled _
      | `Written _
      | `Module _
      | `Module_type _
      | `Module_alias _
      | `Implicit_module _ -> true)
    |> List.rev
  in
  flush_pending ();
  let all_types_env =
    Map.fold !known_types ~init:initial_env ~f:(fun ~key ~data:_ e ->
      add_own_type e key)
  in
  (* Step 3: Elaborate structural items ([Type], [Module], [Module_alias],
     [Module_type]) in declaration order using [ordered] (so nested modules and
     module types only see preceding modules), then elaborate [Val] and
     [Exception] items against the full [ordered] env so they can reference
     sibling modules declared anywhere in this signature. *)
  let ordered = ref all_types_env in
  (* A type's definition may name a type of a module declared after it. *)
  List.iter flat_entries ~f:(function
    | `Module (_, _, sub_sig) ->
      register_compiled_types program.type_env scope (force sub_sig)
    | `Implicit_module (_, _, compiled_im) ->
      let im = force compiled_im in
      if List.is_empty im.type_params && List.is_empty im.implicit_params
      then register_compiled_types program.type_env scope im.sig_
    | `Compiled _ | `Written _ | `Module_alias _ | `Module_type _ -> ());
  let flat_arr = Array.of_list flat_entries in
  let results = Array.create ~len:(Array.length flat_arr) None in
  let env_at = Array.create ~len:(Array.length flat_arr) None in
  Array.iteri flat_arr ~f:(fun idx entry ->
    match entry with
    | `Compiled item ->
      ordered := add_compiled_to_env !ordered item;
      results.(idx) <- Some item
    | `Written ((item : Module_type.Item.t), splice_loc) ->
      let report_this = report_item item splice_loc in
      (match item.txt with
       | Type decl ->
         if Hashtbl.find type_decl_valid decl.name.txt
            |> Option.value ~default:false
         then (
           let cn = Canonical_name.create self decl.name.txt in
           match Type_env.check program.type_env cn with
           | Ok checked ->
             let reflected = Type_env.reflected program.type_env cn in
             results.(idx)
             <- Some
                  (Compiled_sig.Item.Type
                     { decl = checked
                     ; reflected
                     ; loc = item.loc
                     ; name_loc = decl.name.loc
                     })
           | Error err ->
             let witness =
               match Typecheck_error.reported err with
               | Some witness ->
                 note_witness witness;
                 witness
               | None -> report_this err
             in
             drop_item witness item)
       | Val _ | Exception _ -> env_at.(idx) <- Some !ordered
       | Module _
       | Module_alias _
       | Implicit_module _
       | Module_type _
       | Include _
       | Include_splice _
       | Apply _
       | Include_apply _
       | Default_apply _
       | Apply_rest _ -> assert false)
    | `Module ((item : Module_type.Item.t), (name : Name.t), sub_sig) ->
      let sub_sig = force sub_sig in
      Option.iter (Compiled_sig.witness sub_sig) ~f:note_witness;
      ordered
      := add_local_module
           !ordered
           name.txt
           { path = Module_path.child self (Name name.txt)
           ; sig_ = Lazy.from_val (Some sub_sig)
           ; real = None
           ; local = None
           ; views = []
           };
      results.(idx)
      <- Some
           (Compiled_sig.Item.Module
              { name = name.txt
              ; sig_ = sub_sig
              ; loc = item.loc
              ; name_loc = name.loc
              })
    | `Module_alias ((item : Module_type.Item.t), (name : Name.t), resolved) ->
      (match resolved with
       | Error witness ->
         ordered := Env.fail_module !ordered name.txt witness;
         drop witness []
       | Ok (entry : Env.mod_entry) ->
         ordered := add_local_module !ordered name.txt entry;
         results.(idx)
         <- Some
              (Compiled_sig.Item.Module_alias
                 { name = name.txt
                 ; target = entry.path
                 ; views = entry.views
                 ; loc = item.loc
                 ; name_loc = name.loc
                 }))
    | `Module_type ((item : Module_type.Item.t), (name : Name.t), sub_sig) ->
      let sub_sig = force sub_sig in
      Option.iter (Compiled_sig.witness sub_sig) ~f:note_witness;
      ordered
      := Env.add_module_type
           !ordered
           name.txt
           ( Canonical_name.create
               (Option.value display_path ~default:self)
               name.txt
           , name.loc
           , Lazy.from_val sub_sig );
      results.(idx)
      <- Some
           (Compiled_sig.Item.Module_type
              { name = name.txt
              ; sig_ = sub_sig
              ; loc = item.loc
              ; name_loc = name.loc
              })
    | `Implicit_module (_item, name, compiled_im) ->
      let im = force compiled_im in
      if List.is_empty im.type_params && List.is_empty im.implicit_params
      then
        ordered
        := add_local_module
             !ordered
             name.txt
             { path = Module_path.child self (Name name.txt)
             ; sig_ = Lazy.from_val (Some im.sig_)
             ; real = None
             ; local = None
             ; views = []
             };
      results.(idx) <- Some (Compiled_sig.Item.Implicit_module im));
  let all_modules = !ordered.modules in
  Array.iteri flat_arr ~f:(fun idx entry ->
    match entry with
    | `Compiled _
    | `Module _
    | `Module_alias _
    | `Module_type _
    | `Implicit_module _ -> ()
    | `Written ((item : Module_type.Item.t), splice_loc) ->
      let report_this = report_item item splice_loc in
      let val_env =
        match env_at.(idx) with
        | Some e -> Env.with_late_modules e all_modules
        | None -> !ordered
      in
      (match item.txt with
       | Val { name; mut_; ty } ->
         (match Sig_val.create ~mut_ ty with
          | Error error -> drop_item (report_this error) item
          | Ok sig_val ->
            (match
               Type_expr_paths.map_type_paths
                 sig_val.ty
                 ~f:
                   (resolve_type_path
                      fresh
                      program
                      ~scope
                      ~viewpoint
                      ~env:val_env
                      ~report:report_this)
             with
             | exception Unresolved_path witness -> drop_item witness item
             | resolved_ty ->
               let vars =
                 Type_env.Annotation_vars.create
                   ~signature:true
                   program.type_env
                   ~module_:scope
                   ~rank:1
               in
               let val_local_lookup =
                 local_lookup_of_env fresh ~scope ~viewpoint val_env
               in
               (match
                  Type_env.elaborate_viewed
                    ~local_lookup:val_local_lookup
                    ~allow_implicit:true
                    program.type_env
                    scope
                    vars
                    resolved_ty
                    ~viewpoint
                with
                | Ok (scheme, _) ->
                  List.iter
                    (Frame_seal.seal_val
                       fresh
                       program.type_env
                       ~viewpoint
                       ~value:(Canonical_name.create self name.txt)
                       ~wildcards:
                         (Type_env.Annotation_vars.frame_wildcards vars)
                       scheme)
                    ~f:(fun err ->
                      ignore (report_this err : Error_sink.Reported.t));
                  let { Value_modality.stage; provenance; access } =
                    sig_val.modality
                  in
                  let rec collect_curried
                    args
                    partials
                    (syn : Syntax.Type_expr.t)
                    (ty : Type.ty)
                    =
                    match syn.txt, Type.canonical_ty ty with
                    | (Constrained (inner, _) | Bounded (inner, _)), _ ->
                      collect_curried args partials inner ty
                    | ( (Arrow (_, syn_res) | Curried_arrow (_, _, syn_res))
                      , TArrow (arg_ty, res_ty, { arg; res; curry = _ }) ) ->
                      (match syn_res.txt with
                       | Arrow _ | Curried_arrow _ ->
                         collect_curried
                           ((arg_ty, arg) :: args)
                           (res :: partials)
                           syn_res
                           res_ty
                       | _ ->
                         List.rev ((arg_ty, arg) :: args), List.rev partials)
                    | _ -> List.rev args, List.rev partials
                  in
                  let curried_args, curried_partials =
                    collect_curried [] [] sig_val.ty scheme
                  in
                  if not (List.is_empty curried_partials)
                  then (
                    let mode_err = ref None in
                    ignore
                      (Mode.Private.Undo.atomically (fun () ->
                         let ctx =
                           Mode_rules.Ctx.create
                             ~modes:(Fresh.modes fresh)
                             ~rank:1
                             ~holds:(fun ~loc result ->
                               match result with
                               | Ok () -> true
                               | Error err ->
                                 if Option.is_none !mode_err
                                 then
                                   mode_err
                                   := Some
                                        (Typecheck_error.create
                                           ~loc
                                           (Mode_error err));
                                 false)
                             ~crossing:
                               (Type_env.mode_crossing
                                  ~viewpoint
                                  program.type_env)
                             ~report:(fun err ->
                               if Option.is_none !mode_err
                               then mode_err := Some err)
                             ~allocated:(fun _ -> None)
                             ~locks:[]
                         in
                         let closure =
                           Mode_rules.annotated_sig
                             ~why:
                               (sprintf
                                  "the signature gives %s mode %s"
                                  name.txt)
                             ctx
                             ~stage
                             ~provenance
                             ~access
                             ~loc:sig_val.modality_loc
                         in
                         let arg_modes =
                           List.map curried_args ~f:(fun (_, side) ->
                             Arrow_modes.Side.to_var
                               (Fresh.modes fresh)
                               ~rank:1
                               side)
                         in
                         let partial_modes =
                           List.map curried_partials ~f:(fun side ->
                             Arrow_modes.Side.to_var
                               (Fresh.modes fresh)
                               ~rank:1
                               side)
                         in
                         ignore
                           (Mode_rules.Function.partial_applications
                              ctx
                              ~closure
                              ~arg_modes
                              ~partial_modes
                              ~loc:item.loc
                            : Typed.Allocation.Id.t list);
                         Error ())
                       : (unit, unit) Result.t);
                    Option.iter !mode_err ~f:(fun err ->
                      ignore (report_this err : Error_sink.Reported.t)));
                  Scheme.generalize fresh ~rank:0 [ scheme ];
                  results.(idx)
                  <- Some
                       (Compiled_sig.Item.Val
                          { name = name.txt
                          ; mut_ = sig_val.mut_
                          ; scheme
                          ; stage
                          ; provenance
                          ; access
                          ; loc = item.loc
                          ; name_loc = name.loc
                          ; mode_loc = sig_val.modality_loc
                          })
                | Error err -> drop_item (report_this err) item)))
       | Exception (name, args) ->
         (match
            List.map
              args
              ~f:
                (Type_expr_paths.map_type_paths
                   ~f:
                     (resolve_type_path
                        fresh
                        program
                        ~scope
                        ~viewpoint
                        ~env:val_env
                        ~report:report_this))
          with
          | exception Unresolved_path witness -> drop_item witness item
          | resolved_args ->
            let exn_local_lookup =
              local_lookup_of_env fresh ~scope ~viewpoint val_env
            in
            let elaborated =
              List.fold_result resolved_args ~init:[] ~f:(fun acc arg ->
                let%bind.Result ty, modality =
                  match arg.txt with
                  | Modality (inner, mode) ->
                    let%bind.Result modality =
                      Type_decl_check.member_modality ~params:[] mode
                    in
                    let%map.Result ty =
                      Type_env.elaborate_viewed_declared
                        ~local_lookup:exn_local_lookup
                        program.type_env
                        scope
                        inner
                        ~viewpoint
                    in
                    ty, modality
                  | _ ->
                    let%map.Result ty =
                      Type_env.elaborate_viewed_declared
                        ~local_lookup:exn_local_lookup
                        program.type_env
                        scope
                        arg
                        ~viewpoint
                    in
                    ty, Member_modality.Id
                in
                match
                  Type_env.with_viewpoint program.type_env viewpoint (fun () ->
                    Package_sig.require_sized_result fresh program.type_env ty)
                with
                | Ok () -> Ok ((ty, modality) :: acc)
                | Error err ->
                  Error (Typecheck_error.unification_error ~loc:arg.loc err))
            in
            (match elaborated with
             | Error err -> drop_item (report_this err) item
             | Ok rev_args ->
               let args, modalities = List.unzip (List.rev rev_args) in
               results.(idx)
               <- Some
                    (Compiled_sig.Item.Exception
                       { ctor = { name = name.txt; args; modalities }
                       ; loc = item.loc
                       ; name_loc = name.loc
                       })))
       | Type _
       | Module _
       | Module_alias _
       | Implicit_module _
       | Module_type _
       | Include _
       | Include_splice _
       | Apply _
       | Include_apply _
       | Default_apply _
       | Apply_rest _ -> ()));
  let items = Array.to_list results |> List.filter_opt in
  let sig_origin =
    if !only_named_includes && not (Queue.is_empty included_bundle)
    then
      Some
        (Compiled_sig.Sig_origin.Include_bundle (Queue.to_list included_bundle))
    else None
  in
  Compiled_sig.Sig
    { self
    ; items
    ; named_sigs = !included_named_sigs
    ; direct_sigs = !included_direct_sigs
    ; sig_origin
    ; dropped = !dropped
    ; witness = !witness
    }

and compile_named
  fresh
  (program : Program_env.t)
  ~name
  ~name_loc
  ~scope
  (mty : Module_type.t)
  : Compiled_sig.t
  =
  Type_env.record_module_type_reference
    program.type_env
    ~module_:scope
    ~declaration:name_loc
    name
    ~loc:name_loc;
  match Program_env.find_compiled_module_type program name with
  | Some cached -> cached
  | None ->
    let compiled =
      Type_env.without_active_implicit_modes program.type_env ~f:(fun () ->
        Program_env.with_compiling_module_type program name ~f:(fun () ->
          let _id, self = fresh_self program in
          let display_path = Canonical_name.path name in
          let report error =
            Program_env.report program (Module_scope.within scope error)
          in
          elaborate_mty
            ~display_path
            fresh
            program
            ~scope
            ~viewpoint:scope
            ~self
            ~env:(Env.empty ())
            ~report
            mty))
      |> Compiled_sig.with_named_sig name
    in
    Program_env.set_compiled_module_type program name compiled;
    compiled

and compile_seal fresh (program : Program_env.t) (sealed : Module_scope.t)
  : Program_env.Compiled_seal.t option
  =
  let sealed_path = Module_scope.path sealed in
  match Program_env.find_compiled_seal program sealed_path with
  | Some cached -> Some cached
  | None ->
    (match Program_env.compiling_seal_errors program sealed_path with
     | Some errors ->
       let%map.Option info = Module_scope.seal_info sealed in
       let witness =
         match info with
         | Compiled _ -> Error_sink.Reported.assume Signature_check
         | Sealed { mty; _ }
         | Functor_param { mty; _ }
         | Functor_result { mty; _ }
         | Instance_param { mty; _ }
         | Instance_result { mty; _ } ->
           Queue.enqueue
             errors
             (Typecheck_error.create ~loc:mty.loc (Signature_cycle sealed_path));
           Error_sink.Reported.assume Signature_check
       in
       let failed =
         Compiled_sig.Sig
           { self = sealed_path
           ; items = []
           ; named_sigs = Canonical_name.Set.empty
           ; direct_sigs = Canonical_name.Set.empty
           ; sig_origin = None
           ; dropped = All witness
           ; witness = Some witness
           }
       in
       { Program_env.Compiled_seal.uninstantiated = failed
       ; instantiated = failed
       ; errors = Queue.create ()
       ; module_types = []
       }
     | None ->
       let%map.Option info = Module_scope.seal_info sealed in
       let errors = Queue.create () in
       let report error =
         Queue.enqueue errors error;
         Error_sink.Reported.assume Signature_check
       in
       let (uninstantiated, instantiated), module_types =
         Type_env.without_active_implicit_modes program.type_env ~f:(fun () ->
           Program_env.collecting_module_types program ~f:(fun () ->
             Program_env.with_compiling_seal
               program
               sealed_path
               ~errors
               ~f:(fun () ->
                 let add_params ~scope ~as_self env params =
                   List.fold
                     params
                     ~init:(env, [])
                     ~f:(fun (env, self_to_real) (pname, pscope) ->
                       let ppath = Module_scope.path pscope in
                       let use_self =
                         as_self
                         ||
                         match Module_scope.seal_info pscope with
                         | Some
                             ( Functor_param _
                             | Instance_param _
                             | Compiled _
                             | Sealed _
                             | Instance_result _ ) -> true
                         | _ -> false
                       in
                       match
                         if use_self
                         then compile_seal fresh program pscope
                         else None
                       with
                       | Some p_seal ->
                         let _pid, pself = fresh_self program in
                         let p_self_sig =
                           Compiled_sig.substitute_paths
                             fresh
                             [ ppath, pself ]
                             p_seal.instantiated
                         in
                         register_compiled_types
                           program.type_env
                           scope
                           p_self_sig;
                         let env =
                           Env.add_module
                             env
                             pname
                             { path = pself
                             ; sig_ = Lazy.from_val (Some p_self_sig)
                             ; real = None
                             ; local = None
                             ; views = []
                             }
                           |> Env.add_legacy_remap ~legacy:ppath ~self:pself
                         in
                         env, (pself, ppath) :: self_to_real
                       | None ->
                         let env =
                           Env.add_module
                             env
                             pname
                             { path = ppath
                             ; sig_ = Lazy.from_val None
                             ; real = Some pscope
                             ; local = None
                             ; views = []
                             }
                         in
                         env, self_to_real)
                 in
                 let self_module_name =
                   match Module_path.split_last sealed_path with
                   | Some (_, Name name) -> Some name
                   | Some (_, (Apply _ | Struct_arg _)) | None -> None
                 in
                 let implicit_cns, implicit_modes, param_map =
                   let owners =
                     Module_scope.enclosing_implicit_type_param_owners sealed
                   in
                   let cns = ref [] in
                   let modes = ref [] in
                   let param_map =
                     List.fold
                       (List.rev owners)
                       ~init:String.Map.empty
                       ~f:(fun acc owner ->
                         let owner_params =
                           match
                             Type_env.find_implicit_type_params
                               program.type_env
                               owner
                           with
                           | Some params -> params
                           | None ->
                             (match
                                Module_scope.find_module_at_path sealed owner
                              with
                              | Some owner_scope ->
                                ensure_implicit_type_params program owner_scope
                              | None -> [])
                         in
                         List.fold
                           owner_params
                           ~init:acc
                           ~f:(fun acc -> function
                           | Type_env.Implicit_param.Ty (pname, cn, ty) ->
                             cns := cn :: !cns;
                             Map.set acc ~key:pname ~data:(Type.ATy ty)
                           | Mode (pname, mv) ->
                             modes := mv :: !modes;
                             Map.set
                               acc
                               ~key:pname
                               ~data:(Type.AMode (Mode_arg.Var mv))))
                   in
                   !cns, !modes, param_map
                 in
                 let implicit_enclosing =
                   if Map.is_empty param_map
                   then None
                   else
                     Some
                       (Type_env.enclosing_with_params
                          program.type_env
                          ~outer:None
                          ~params:param_map)
                 in
                 let generalize_vals_for_implicit_params (csig : Compiled_sig.t)
                   =
                   if List.is_empty implicit_cns && List.is_empty implicit_modes
                   then csig
                   else (
                     let rec walk_sig : Compiled_sig.t -> Compiled_sig.t
                       = function
                       | Functor _ as f -> f
                       | Sig s ->
                         let items =
                           List.map s.items ~f:(function
                             | Compiled_sig.Item.Val v ->
                               let cn_to_gen = Canonical_name.Table.create () in
                               List.iter implicit_cns ~f:(fun cn ->
                                 if not (Hashtbl.mem cn_to_gen cn)
                                 then (
                                   let tv =
                                     Type.Var.create (Fresh.id fresh) Generic
                                   in
                                   if rigid_param_sized program cn
                                   then Package_sig.attach_sized_ty tv;
                                   Hashtbl.set
                                     cn_to_gen
                                     ~key:cn
                                     ~data:(Type.TVar tv)));
                               let scheme =
                                 if Hashtbl.is_empty cn_to_gen
                                 then v.scheme
                                 else
                                   Compiled_sig.rewrite_ty_cons
                                     ~drop_changed_abbrev:true
                                     fresh
                                     ~needs_rewrite:(Hashtbl.mem cn_to_gen)
                                     ~rewrite_con:(fun cn args ->
                                       match
                                         Hashtbl.find cn_to_gen cn, args
                                       with
                                       | Some tv, [] -> `Replace tv
                                       | _ -> `Unchanged)
                                     v.scheme
                               in
                               let scheme =
                                 if List.is_empty implicit_modes
                                 then scheme
                                 else (
                                   let mv_to_gen = Int.Table.create () in
                                   List.iter implicit_modes ~f:(fun mv ->
                                     let id = Mode.Var.id mv in
                                     if not (Hashtbl.mem mv_to_gen id)
                                     then
                                       Hashtbl.set
                                         mv_to_gen
                                         ~key:id
                                         ~data:
                                           (Mode.Var.create_generic
                                              program.modes));
                                   let mapper : Type.Mapper.t =
                                     { ty = (fun v -> Type.TVar v)
                                     ; row = (fun v -> Type.RVar v)
                                     ; presence = (fun v -> Type.PVar v)
                                     ; keeps = (fun _ -> true)
                                     ; id = (fun () -> Fresh.id fresh)
                                     ; mode =
                                         (fun mv ->
                                           Hashtbl.find
                                             mv_to_gen
                                             (Mode.Var.id mv)
                                           |> Option.value ~default:mv)
                                     }
                                   in
                                   Type.map_ty mapper scheme)
                               in
                               Compiled_sig.Item.Val { v with scheme }
                             | Compiled_sig.Item.Module m ->
                               Compiled_sig.Item.Module
                                 { m with sig_ = walk_sig m.sig_ }
                             | Compiled_sig.Item.Implicit_module im ->
                               Compiled_sig.Item.Implicit_module
                                 { im with sig_ = walk_sig im.sig_ }
                             | ( Type _
                               | Exception _
                               | Module_alias _
                               | Module_type _ ) as item -> item)
                         in
                         Sig { s with items }
                     in
                     walk_sig csig)
                 in
                 let compile_mty ?(self_to_real = []) ~scope ~env ~viewpoint mty
                   =
                   let id, self = fresh_self program in
                   let raw_uninstantiated =
                     elaborate_mty
                       ?enclosing:implicit_enclosing
                       ~legacy_self:sealed_path
                       ~display_path:sealed_path
                       fresh
                       program
                       ~scope
                       ~viewpoint
                       ~self
                       ~env
                       ~report
                       mty
                     |> generalize_vals_for_implicit_params
                   in
                   let uninstantiated =
                     if List.is_empty self_to_real
                     then raw_uninstantiated
                     else
                       Compiled_sig.substitute_paths
                         fresh
                         self_to_real
                         raw_uninstantiated
                   in
                   let instantiated =
                     Compiled_sig.substitute_root
                       fresh
                       ~self:id
                       ~target:sealed_path
                       uninstantiated
                   in
                   uninstantiated, instantiated
                 in
                 match info with
                 | Compiled compiled -> compiled, compiled
                 | Sealed { mty; scope } ->
                   (* A functor in a view is the functor its view's signature
                      declares. *)
                   let from_enclosing =
                     match mty.txt with
                     | Functor _ ->
                       let ancestors =
                         match Module_scope.scopes_out sealed with
                         | _ :: rest -> List.rev rest
                         | [] -> []
                       in
                       List.find_map ancestors ~f:(fun anc ->
                         let anc_path = Module_scope.path anc in
                         let anc_is_view =
                           match
                             ( Module_scope.scopes_out anc
                             , Module_path.split_last anc_path )
                           with
                           | _ :: parent :: _, Some (_, Name anc_name) ->
                             Module_scope.has_submodule parent anc_name
                             && Module_scope.is_view parent anc_name
                           | _ -> false
                         in
                         if (not anc_is_view)
                            || Program_env.is_compiling_seal program anc_path
                         then None
                         else (
                           let%bind.Option suffix =
                             Module_path.chop_prefix
                               sealed_path
                               ~prefix:anc_path
                           in
                           let%bind.Option { instantiated; _ } =
                             compile_seal fresh program anc
                           in
                           match
                             Compiled_sig.descend fresh instantiated suffix
                           with
                           | Some (Compiled_sig.Functor _ as sub_sig) ->
                             Some (sub_sig, sub_sig)
                           | _ -> None))
                     | _ -> None
                   in
                   (match from_enclosing with
                    | Some compiled -> compiled
                    | None ->
                      let env =
                        Env.with_self_module (Env.empty ()) self_module_name
                      in
                      compile_mty ~scope ~env ~viewpoint:scope mty)
                 | Functor_param { mty; scope; earlier_params } ->
                   let env, self_to_real =
                     add_params
                       ~scope
                       ~as_self:true
                       (Env.empty ())
                       earlier_params
                   in
                   let env = Env.with_self_module env self_module_name in
                   compile_mty ~self_to_real ~scope ~env ~viewpoint:scope mty
                 | Functor_result { mty; scope; params } ->
                   let env, self_to_real =
                     add_params ~scope ~as_self:true (Env.empty ()) params
                   in
                   let env = Env.with_self_module env self_module_name in
                   compile_mty ~self_to_real ~scope ~env ~viewpoint:scope mty
                 | Instance_param { mty; scope; earlier_params; target } ->
                   let env, self_to_real =
                     add_params
                       ~scope
                       ~as_self:true
                       (Env.empty ())
                       earlier_params
                   in
                   let ((_, base_instantiated) as base) =
                     compile_mty ~self_to_real ~scope ~env ~viewpoint:scope mty
                   in
                   (match target with
                    | None -> base
                    | Some target ->
                      let resolve_viewpoint =
                        if Option.is_some
                             (Module_scope.at_path
                                scope
                                (Module_scope.path target))
                        then scope
                        else Module_scope.root target
                      in
                      let submodule_target ~prefix =
                        let%map.Option sub =
                          descend_real_module
                            ~viewpoint:resolve_viewpoint
                            target
                            prefix
                        in
                        Module_scope.path sub
                      in
                      let strengthened =
                        Compiled_sig.strengthen
                          fresh
                          ~target:(Module_scope.path target)
                          ~submodule_target
                          ~resolve_type:(fun cn args ->
                            Type_env.con
                              program.type_env
                              ~viewpoint:resolve_viewpoint
                              cn
                              args)
                          base_instantiated
                      in
                      strengthened, strengthened)
                 | Instance_result { mty; scope; functor_; params } ->
                   let env, self_to_real =
                     add_params ~scope ~as_self:false (Env.empty ()) params
                   in
                   let base_uninstantiated, base_instantiated =
                     compile_mty ~self_to_real ~scope ~env ~viewpoint:scope mty
                   in
                   let functor_path = Module_scope.path functor_ in
                   let param_subs =
                     List.map params ~f:(fun (pname, arg_scope) ->
                       ( Module_path.child functor_path (Name pname)
                       , Module_scope.path arg_scope ))
                     @ [ functor_path, sealed_path ]
                   in
                   let uninstantiated =
                     Compiled_sig.substitute_paths
                       fresh
                       param_subs
                       base_uninstantiated
                     |> expand_aliases_in_compiled_sig
                          fresh
                          program
                          ~viewpoint:scope
                   in
                   let instantiated =
                     Compiled_sig.substitute_paths
                       fresh
                       param_subs
                       base_instantiated
                     |> expand_aliases_in_compiled_sig
                          fresh
                          program
                          ~viewpoint:scope
                   in
                   uninstantiated, instantiated)))
       in
       let result =
         { Program_env.Compiled_seal.uninstantiated
         ; instantiated
         ; errors
         ; module_types
         }
       in
       Program_env.set_compiled_seal program sealed_path result;
       result)

and seal_compiled ?viewpoint fresh program (seal : Module_scope.Seal.t) =
  let%bind.Option root = compile_seal fresh program seal.sealed in
  let%bind.Option suffix =
    Module_path.chop_prefix seal.self ~prefix:(Module_scope.path seal.sealed)
  in
  let%map.Option descended =
    Compiled_sig.descend fresh root.instantiated suffix
  in
  let has_apply =
    List.exists seal.self.segments ~f:(function
      | Module_path.Segment.Apply _ -> true
      | Name _ | Struct_arg _ -> false)
  in
  if has_apply
  then (
    let viewpoint =
      match viewpoint with
      | Some vp -> vp
      | None ->
        List.nth (Module_scope.scopes_out seal.sealed) 1
        |> Option.value ~default:seal.sealed
    in
    expand_aliases_in_compiled_sig fresh program ~viewpoint descended)
  else descended
;;

let elaborate
  ?viewpoint
  ?report
  ?enclosing
  ?(local_lookup = Type_env.Local_lookup.empty)
  fresh
  (program : Program_env.t)
  scope
  mty
  =
  let viewpoint = Option.value viewpoint ~default:scope in
  let report =
    Option.value report ~default:(fun error ->
      Program_env.report program (Module_scope.within scope error))
  in
  let _id, self = fresh_self program in
  elaborate_mty
    ?enclosing
    fresh
    program
    ~scope
    ~viewpoint
    ~self
    ~env:(Env.empty ~local_lookup ())
    ~report
    mty
;;

let elaborate_sealed
  fresh
  (program : Program_env.t)
  ~sealed
  ~viewpoint
  ~name
  mty
  =
  let report error =
    Typecheck_error.explained_by Signature_check error;
    Error_sink.Reported.assume Signature_check
  in
  let _id, self = fresh_self program in
  let legacy_self = Module_path.child (Module_scope.path sealed) (Name name) in
  elaborate_mty
    ~legacy_self
    ~display_path:legacy_self
    fresh
    program
    ~scope:sealed
    ~viewpoint
    ~self
    ~env:(Env.empty ())
    ~report
    mty
;;

let elaborate_implicit_sig
  fresh
  (program : Program_env.t)
  ~module_
  ~viewpoint
  ~enclosing
  ~local_lookup
  ~param_name
  mty
  ~loc
  : ( Type.Implicit_sig.t * Compiled_sig.t * Type_env.Local_lookup.Module.t
      , Typecheck_error.t )
      Result.t
  =
  let first_error = ref None in
  let report err =
    if Option.is_none !first_error then first_error := Some err;
    Error_sink.Reported.assume Signature_check
  in
  let compiled =
    elaborate
      ~viewpoint
      ~report
      ?enclosing
      ~local_lookup
      fresh
      program
      module_
      mty
  in
  match !first_error with
  | Some err -> Error err
  | None ->
    (match compiled with
     | Functor _ -> Error (Typecheck_error.create ~loc Implicit_functor_sig)
     | Sig { self; items; named_sigs; sig_origin; _ } ->
       register_compiled_types program.type_env module_ compiled;
       let self_id =
         match Module_path.self_id self with
         | Some id -> id
         | None -> Program_env.fresh_self_id program
       in
       let sig_name, with_types =
         match sig_origin with
         | Some (Named { name; with_types }) -> Some name, with_types
         | Some (Include_bundle _) | None -> None, []
       in
       let sig_types =
         List.filter_map items ~f:(function
           | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ } ->
             (match kind with
              | Abstract | Abstract_unsized -> Some (name, None)
              | Alias rhs -> Some (name, Some rhs)
              | Variant _ | Record _ -> None)
           | _ -> None)
       in
       let rec to_inline_package_sig (csig : Compiled_sig.t)
         : Type.package_sig option
         =
         match csig with
         | Functor _ -> None
         | Sig { self = pself; items = pitems; _ } ->
           let pitems =
             List.filter_map pitems ~f:(function
               | Compiled_sig.Item.Type { decl = { name; params; kind }; _ } ->
                 Some
                   (Type.PType
                      { name
                      ; params
                      ; kind = Signature.Type_decl.Kind.to_package_kind kind
                      })
               | Val v ->
                 Some
                   (Type.PVal
                      { name = v.name
                      ; mut_ = v.mut_
                      ; unsized = false
                      ; ty = v.scheme
                      ; stage = v.stage
                      ; provenance = v.provenance
                      ; access = v.access
                      })
               | Exception { ctor = { name; args; modalities }; _ } ->
                 Some (Type.PException { name; args; modalities })
               | Module { name; sig_; _ } ->
                 Option.map (to_inline_package_sig sig_) ~f:(fun psig ->
                   Type.PModule { name; sig_ = psig })
               | Module_alias { name; target; _ } ->
                 Some (Type.PModule_alias { name; target })
               | Module_type { name; sig_; _ } ->
                 Option.map (to_inline_package_sig sig_) ~f:(fun psig ->
                   Type.PModule_type { name; sig_ = psig })
               | Implicit_module _ -> None)
           in
           Some { Type.self = pself; items = pitems; name = None }
       in
       let inline_sig =
         match sig_name with
         | Some _ -> None
         | None -> to_inline_package_sig compiled
       in
       let rec mod_handle_of_compiled (csig : Compiled_sig.t)
         : Type_env.Local_lookup.Module.t option
         =
         match csig with
         | Functor _ -> None
         | Sig { self = cself; _ } ->
           Some
             { Type_env.Local_lookup.Module.path = cself
             ; real_scope = None
             ; find_submodule =
                 (fun name ->
                   Option.bind
                     (Compiled_sig.find_module csig name)
                     ~f:mod_handle_of_compiled)
             ; find_type =
                 (fun name ->
                   Option.map (Compiled_sig.find_type csig name) ~f:(fun _ ->
                     Canonical_name.create cself name))
             }
       in
       let mod_handle = Option.value_exn (mod_handle_of_compiled compiled) in
       let implicit_sig : Type.Implicit_sig.t =
         { param = param_name
         ; self = self_id
         ; sig_name
         ; named_sigs
         ; with_types
         ; sig_types
         ; inline_sig
         }
       in
       Ok (implicit_sig, compiled, mod_handle))
;;

let report_seal_errors fresh program sealed ~report =
  Option.map (compile_seal fresh program sealed) ~f:(fun seal ->
    Program_env.Compiled_seal.report_errors seal ~report;
    seal)
;;

let instantiate fresh params result ~args ~target =
  List.fold2_exn
    params
    args
    ~init:result
    ~f:(fun acc (p : Compiled_sig.Param.t) arg ->
      Compiled_sig.substitute_root fresh ~self:p.self ~target:arg acc)
  |> Compiled_sig.instantiate_top fresh ~target
;;

let instantiate_functor_result
  fresh
  program
  ~viewpoint
  params
  result
  ~args
  ~target
  =
  instantiate fresh params result ~args ~target
  |> expand_aliases_in_compiled_sig fresh program ~viewpoint
;;

let compiled_functor_of_source
  fresh
  program
  (source : Module_scope.Application_functor.t)
  =
  match source with
  | View view ->
    (match compile_seal fresh program view with
     | Some { instantiated; _ } -> Ok instantiated
     | None -> Error None)
  | Sealed (seal, name) ->
    (match seal_compiled fresh program seal with
     | Some compiled ->
       (match Compiled_sig.find_module compiled name with
        | Some functor_ -> Ok functor_
        | None -> Error (Compiled_sig.witness compiled))
     | None -> Error None)
  | Functor functor_mod ->
    (match Module_scope.compiled_functor_sig functor_mod with
     | Some compiled -> Ok compiled
     | None -> Error None)
;;

module Inapplicable = struct
  type t =
    | Explained of Error_sink.Reported.t
    | Not_a_functor
    | Arity of int
  [@@deriving sexp_of]
end

let application_param_sigs
  fresh
  program
  ~(source : Module_scope.Application_functor.t)
  ~arg_paths
  =
  let instantiate_compiled_params (params : Compiled_sig.Param.t list) =
    if List.length params <> List.length arg_paths
    then Error (Inapplicable.Arity (List.length params))
    else (
      let rev_prev = ref [] in
      List.map2_exn params arg_paths ~f:(fun p arg_path ->
        let sig_ =
          List.fold
            (List.rev !rev_prev)
            ~init:p.sig_
            ~f:(fun acc (prev_self, prev_arg) ->
              Compiled_sig.substitute_root
                fresh
                ~self:prev_self
                ~target:prev_arg
                acc)
        in
        let sig_ = Compiled_sig.instantiate_top fresh ~target:arg_path sig_ in
        rev_prev := (p.self, arg_path) :: !rev_prev;
        p.name, sig_)
      |> Ok)
  in
  match compiled_functor_of_source fresh program source, source with
  | Ok (Functor { params; witness = Some witness; _ }), _ ->
    if List.length params = List.length arg_paths
    then instantiate_compiled_params params
    else Error (Explained witness)
  | Ok (Functor { params; witness = None; _ }), _ ->
    instantiate_compiled_params params
  | Ok (Sig _ as sig_), (View _ | Sealed _) ->
    (match Compiled_sig.witness sig_ with
     | Some witness -> Error (Explained witness)
     | None -> Error Not_a_functor)
  | Error (Some witness), (View _ | Sealed _) -> Error (Explained witness)
  | Error None, (View _ | Sealed _) ->
    (* A view or sealed source is made only for a module its seal declares a
       functor, so the seal compiles to a signature holding it. *)
    raise_s
      [%message
        "application_param_sigs: uncompiled seal"
          (arg_paths : Module_path.t list)]
  | (Ok (Sig _) | Error _), Functor functor_mod ->
    let functor_path = Module_scope.path functor_mod in
    let param_names =
      match Module_scope.functor_definition functor_mod with
      | Some (_, raw_params, _) ->
        List.map raw_params ~f:(fun ((p : Name.t), _) -> p.txt)
      | None -> []
    in
    if List.length param_names <> List.length arg_paths
    then Error (Arity (List.length param_names))
    else (
      let rev_subs = ref [] in
      List.map2_exn param_names arg_paths ~f:(fun pname arg_path ->
        let param_mod = Module_scope.enter functor_mod pname in
        let sig_ =
          match compile_seal fresh program param_mod with
          | Some { uninstantiated; _ } ->
            let sig_ =
              Compiled_sig.substitute_paths
                fresh
                (List.rev !rev_subs)
                uninstantiated
            in
            Compiled_sig.instantiate_top fresh ~target:arg_path sig_
          | None ->
            (* A parameter is always sealed by its signature. *)
            raise_s
              [%message
                "application_param_sigs: unsealed parameter"
                  ~param:(Module_path.to_string (Module_scope.path param_mod))]
        in
        rev_subs
        := (Module_path.child functor_path (Name pname), arg_path) :: !rev_subs;
        pname, sig_)
      |> Ok)
;;

let application_result_sig fresh program ~source ~arg_paths =
  match compiled_functor_of_source fresh program source with
  | Ok (Functor { params; result; _ })
    when List.length params = List.length arg_paths ->
    Some
      (List.fold2_exn params arg_paths ~init:result ~f:(fun acc p arg_path ->
         Compiled_sig.substitute_root fresh ~self:p.self ~target:arg_path acc))
  | Ok (Functor _ | Sig _) | Error _ -> None
;;

let compiled_hooks fresh (program : Program_env.t) ~in_prelude
  : Module_scope.Compiled_hooks.t
  =
  { compile_seal =
      (fun scope ->
        (* A seal being elaborated is not known yet ([seal_pending]): the
           scope's queries see its module as before it is sealed. *)
        if Program_env.is_compiling_seal program (Module_scope.path scope)
        then None
        else
          Option.map (compile_seal fresh program scope) ~f:(fun s ->
            s.instantiated))
  ; seal_pending =
      (fun scope ->
        Program_env.is_compiling_seal program (Module_scope.path scope))
  ; declare_item =
      (fun scope item ->
        match item with
        | Compiled_sig.Item.Type { decl; reflected; loc = _; name_loc } ->
          Type_env.declare_compiled_type
            ?reflected
            program.type_env
            scope
            ~loc:name_loc
            decl
        | Val v -> Program_env.declare_compiled_val program scope ~in_prelude v
        | Exception { ctor; loc; name_loc = _ } ->
          Type_env.declare_compiled_exception program.type_env scope ~loc ctor
        | Module_type { name; sig_; loc = _; name_loc = _ } ->
          Program_env.set_compiled_module_type
            program
            (Module_scope.canonical_name scope name)
            sig_
        | Implicit_module im ->
          Implicit_entry.Store.register
            program.implicit_store
            ~parent:(Module_scope.path scope)
            (Implicit_entry.of_compiled_item
               ~parent:(Module_scope.path scope)
               im)
        | Module _ | Module_alias _ -> ())
  ; instantiate = instantiate fresh
  ; expand_aliases =
      (fun ~viewpoint sig_ ->
        expand_aliases_in_compiled_sig fresh program ~viewpoint sig_)
  ; strengthen_param =
      (fun ~viewpoint ~target params ~param_index ~args ~param_path ->
        let earlier_params = List.take params param_index in
        let earlier_args = List.take args param_index in
        let param = List.nth_exn params param_index in
        let inst =
          instantiate_functor_result
            fresh
            program
            ~viewpoint
            earlier_params
            param.sig_
            ~args:earlier_args
            ~target:param_path
        in
        let resolve_viewpoint =
          if Option.is_some
               (Module_scope.at_path viewpoint (Module_scope.path target))
          then viewpoint
          else Module_scope.root target
        in
        let submodule_target ~prefix =
          let%map.Option sub =
            descend_real_module ~viewpoint:resolve_viewpoint target prefix
          in
          Module_scope.path sub
        in
        Compiled_sig.strengthen
          fresh
          ~target:(Module_scope.path target)
          ~submodule_target
          ~resolve_type:(fun cn args ->
            Type_env.con program.type_env ~viewpoint:resolve_viewpoint cn args)
          inst)
  }
;;
