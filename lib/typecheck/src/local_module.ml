open! Import

module Evidence_site = struct
  type t =
    { template : Canonical_name.t
    ; site : int list
    ; signature : Type_key.Moded.t * Type_key.Moded.t * Type_key.Moded.t
         [@hash.ignore]
    }
  [@@deriving compare, equal, hash, sexp_of]
end

module Sealed_modality = struct
  type t =
    { stage : Mode.Stage.t
    ; provenance : Mode.Provenance.t
    ; access : Mode.Access.t
    }
  [@@deriving sexp_of]
end

module Value_binding = struct
  type t =
    | Local of
        { entry : Env.Entry.t
        ; mut_ : bool
        ; sealed_modality : Sealed_modality.t option
        }
    | Package_slot of
        { pkg_entry : Env.Entry.t
        ; pkg_slots : Type.Package_slot.t list
        ; index : int
        ; ty : Type.ty
        ; mut_ : bool
        ; slot_is_mut : bool
        ; stage : Mode.Stage.t
        ; provenance : Mode.Provenance.t
        ; access : Mode.Access.t
        }
    | Toplevel of
        { toplevel : Toplevel_binding.t
        ; seals : (Module_scope.Seal.t list[@sexp.opaque])
        ; sealed_ty : Type.ty option
        ; mut_ : bool
        ; sealed_modality : Sealed_modality.t option
        }
  [@@deriving sexp_of]
end

module Exn_binding = struct
  type t =
    | Static of Canonical_name.t * Signature.Constructor.t
    | Local of
        { tag_entry : Env.Entry.t
        ; ctor : Signature.Constructor.t
        }
    | Package_slot of
        { pkg_entry : Env.Entry.t
        ; pkg_slots : Type.Package_slot.t list
        ; index : int
        ; ctor : Signature.Constructor.t
        }
  [@@deriving sexp_of]
end

type t =
  { path : Module_path.t
  ; local_id : int option
  ; evidence_site : Evidence_site.t option
  ; types : Canonical_name.t String.Map.t
  ; constructors : (Canonical_name.t * int) String.Map.t
  ; fields : (Canonical_name.t * int) String.Map.t
  ; values : Value_binding.t String.Map.t
  ; exceptions : Exn_binding.t String.Map.t
  ; submodules : t String.Map.t
  ; module_types : Compiled_sig.t String.Map.t
  ; implicit_modules : Compiled_sig.Implicit_module.t list
  ; real_scope : Module_scope.t option
  ; viewpoint : Module_scope.t option
  ; from_package : bool
  }

let empty ~path ?local_id () =
  { path
  ; local_id
  ; evidence_site = None
  ; types = String.Map.empty
  ; constructors = String.Map.empty
  ; fields = String.Map.empty
  ; values = String.Map.empty
  ; exceptions = String.Map.empty
  ; submodules = String.Map.empty
  ; module_types = String.Map.empty
  ; implicit_modules = []
  ; real_scope = None
  ; viewpoint = None
  ; from_package = false
  }
;;

let rec is_unpacked_package (t : t) : bool =
  t.from_package
  || Map.exists t.values ~f:(function
    | Value_binding.Package_slot _ -> true
    | Local _ | Toplevel _ -> false)
  || Map.exists t.exceptions ~f:(function
    | Exn_binding.Package_slot _ -> true
    | Static _ | Local _ -> false)
  || Map.exists t.submodules ~f:is_unpacked_package
;;

let of_static_module ~viewpoint (mod_scope : Module_scope.t) =
  { (empty ~path:(Module_scope.path mod_scope) ()) with
    real_scope = Some mod_scope
  ; viewpoint = Some viewpoint
  }
;;

let fresh_type_args fresh ~type_env ~modes ~rank params =
  List.map params ~f:(function
    | Type.ATy param ->
      let var = Fresh.var fresh ~rank in
      let sized =
        match Type.canonical_ty param with
        | TVar param -> Type.Var.is_sized_ty param
        | TCon (name, []) ->
          (match Type_env.checked_decl type_env name with
           | Some { kind = Abstract_unsized; _ } -> false
           | Some _ | None -> true)
        | _ -> false
      in
      if sized then Package_sig.attach_sized_ty var;
      Type.ATy (Type.TVar var)
    | Type.ARow _ -> Type.ARow (Type.RVar (Fresh.var fresh ~rank))
    | Type.AMode _ -> Type.AMode (Mode_arg.Var (Mode.Var.create modes ~rank)))
;;

let of_static_with_type_params
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (entry : Implicit_entry.t)
  (mod_scope : Module_scope.t)
  =
  let base = of_static_module ~viewpoint mod_scope in
  if List.is_empty entry.type_params
  then base
  else (
    let params = List.map entry.type_params ~f:snd in
    let fresh_args =
      fresh_type_args
        fresh
        ~type_env:program.type_env
        ~modes:program.modes
        ~rank
        params
    in
    let inst_ty ty =
      Compiled_sig.substitute_params fresh ~params ~args:fresh_args ty
    in
    let inst_sig = Compiled_sig.map_types inst_ty entry.sig_ in
    let local_id = Fresh.id fresh in
    let alias_mod_path =
      Module_path.local ~id:local_id ~name:entry.name ~rank []
    in
    match inst_sig with
    | Functor _ -> base
    | Sig { items; _ } ->
      let types =
        List.fold items ~init:base.types ~f:(fun acc item ->
          match item with
          | Compiled_sig.Item.Type
              { decl = { name; params; kind = Alias rhs }; _ } ->
            let cn = Canonical_name.create alias_mod_path name in
            Type_env.declare_local_type
              program.type_env
              viewpoint
              cn
              { Signature.Type_decl.name; params; kind = Alias rhs };
            Map.set acc ~key:name ~data:cn
          | _ -> acc)
      in
      { base with types })
;;

module Slot_key = struct
  module T = struct
    type t = string list * bool [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

let rec find_submodule (m : t) (path : string list) : t option =
  match path with
  | [] -> Some m
  | seg :: rest ->
    (match Map.find m.submodules seg with
     | Some sub -> find_submodule sub rest
     | None ->
       (match m.real_scope, m.viewpoint with
        | Some static_mod, Some viewpoint ->
          let%bind.Option sub_scope =
            Module_scope.submodule_in_module ~viewpoint ~target:static_mod seg
          in
          find_submodule (of_static_module ~viewpoint sub_scope) rest
        | _ -> None))
;;

let resolve_built_module
  ?(find_outer_local = fun _ -> None)
  (built : t Module_path.Table.t)
  ~enclosing
  (path : Module_path.t)
  : t
  =
  let rec try_prefixes (cur : Module_path.t) (suffix : string list) =
    match Hashtbl.find built cur with
    | Some m ->
      (match find_submodule m suffix with
       | Some found -> Some found
       | None -> None)
    | None ->
      (match Module_path.split_last cur with
       | Some (parent, Module_path.Segment.Name seg) ->
         try_prefixes parent (seg :: suffix)
       | _ -> None)
  in
  match try_prefixes path [] with
  | Some m -> m
  | None ->
    (match find_outer_local path with
     | Some m -> m
     | None ->
       (match Module_scope.at_path enclosing path with
        | Some static_mod -> of_static_module ~viewpoint:enclosing static_mod
        | None -> empty ~path ()))
;;

let of_package_sig
  ?find_outer_local
  fresh
  type_env
  ~enclosing
  ~local_id
  ~name
  ~rank
  ~pkg_entry
  (psig : Type.package_sig)
  =
  let target = Module_path.local ~id:local_id ~name ~rank [] in
  let id () = Fresh.id fresh in
  let pkg_slots = Type.package_slots ~target ~id psig in
  let slot_indices =
    List.foldi pkg_slots ~init:Slot_key.Map.empty ~f:(fun index acc slot ->
      let is_exn =
        match slot.kind with
        | Exn -> true
        | Val _ | Unsized_val _ | Mut _ | Unsized_mut _ -> false
      in
      Map.set acc ~key:(slot.path, is_exn) ~data:index)
  in
  let apply_substs substs ty =
    List.fold substs ~init:ty ~f:(fun ty (self_id, tgt) ->
      Type.substitute_package_self ~self:self_id ~target:tgt ~id ty)
  in
  let apply_substs_sig substs (sig_ : Type.package_sig) =
    List.fold substs ~init:sig_ ~f:(fun sig_ (self_id, tgt) ->
      Type.substitute_package_sig_self ~self:self_id ~target:tgt ~id sig_)
  in
  let extend_substs substs (sig_ : Type.package_sig) cur_target =
    match sig_.self with
    | { root = Self self_id; segments = [] } -> (self_id, cur_target) :: substs
    | _ -> substs
  in
  let built = Module_path.Table.create () in
  let rec build ~prefix ~substs ~cur_target (sig_ : Type.package_sig) : t =
    let substs = extend_substs substs sig_ cur_target in
    let base =
      { (empty
           ~path:cur_target
           ?local_id:(if List.is_empty prefix then Some local_id else None)
           ())
        with
        from_package = true
      }
    in
    let result =
      List.fold sig_.items ~init:base ~f:(fun acc item ->
        match item with
        | Type.PType { name = tname; params; kind } ->
          let cn = Canonical_name.create cur_target tname in
          let sig_kind : Signature.Type_decl.Kind.t =
            match Signature.Type_decl.Kind.of_package_kind kind with
            | Abstract -> Abstract
            | Abstract_unsized -> Abstract_unsized
            | Alias ty -> Alias (apply_substs substs ty)
            | Variant ctors ->
              Variant
                (List.map ctors ~f:(fun (c : Signature.Constructor.t) ->
                   { c with args = List.map c.args ~f:(apply_substs substs) }))
            | Record fields ->
              Record
                (List.map fields ~f:(fun (f : Signature.Field.t) ->
                   { f with ty = apply_substs substs f.ty }))
          in
          let unsized_abstract =
            match sig_kind with
            | Abstract | Abstract_unsized -> true
            | Alias _ | Variant _ | Record _ -> false
          in
          let decl : Signature.Type_decl.t =
            { name = tname; params; kind = sig_kind }
          in
          Type_env.declare_local_type
            ~unsized_abstract
            type_env
            enclosing
            cn
            decl;
          let constructors =
            match sig_kind with
            | Variant ctors ->
              List.foldi ctors ~init:acc.constructors ~f:(fun idx m c ->
                Map.set
                  m
                  ~key:c.name
                  ~data:(Canonical_name.create cur_target c.name, idx))
            | Abstract | Abstract_unsized | Alias _ | Record _ ->
              acc.constructors
          in
          let fields =
            match sig_kind with
            | Record fs ->
              List.foldi fs ~init:acc.fields ~f:(fun idx m f ->
                Map.set
                  m
                  ~key:f.name
                  ~data:(Canonical_name.create cur_target f.name, idx))
            | Abstract | Abstract_unsized | Alias _ | Variant _ -> acc.fields
          in
          { acc with
            types = Map.set acc.types ~key:tname ~data:cn
          ; constructors
          ; fields
          }
        | PVal
            { name = vname; mut_; unsized = _; ty; stage; provenance; access }
          ->
          let full_path = List.rev (vname :: prefix) in
          let index = Map.find_exn slot_indices (full_path, false) in
          let ty = apply_substs substs ty in
          let binding =
            Value_binding.Package_slot
              { pkg_entry
              ; pkg_slots
              ; index
              ; ty
              ; mut_
              ; slot_is_mut = mut_
              ; stage
              ; provenance
              ; access
              }
          in
          { acc with values = Map.set acc.values ~key:vname ~data:binding }
        | PException { name = ename; args; modalities } ->
          let full_path = List.rev (ename :: prefix) in
          let index = Map.find_exn slot_indices (full_path, true) in
          let ctor : Signature.Constructor.t =
            { name = ename
            ; args = List.map args ~f:(apply_substs substs)
            ; modalities
            }
          in
          let binding =
            Exn_binding.Package_slot { pkg_entry; pkg_slots; index; ctor }
          in
          { acc with
            exceptions = Map.set acc.exceptions ~key:ename ~data:binding
          }
        | PModule { name = mname; sig_ = sub_sig } ->
          let sub_target = Module_path.child cur_target (Name mname) in
          let sub =
            build
              ~prefix:(mname :: prefix)
              ~substs
              ~cur_target:sub_target
              sub_sig
          in
          Hashtbl.set built ~key:sub_target ~data:sub;
          { acc with submodules = Map.set acc.submodules ~key:mname ~data:sub }
        | PModule_alias { name = mname; target = alias_target } ->
          let resolved_target =
            List.fold substs ~init:alias_target ~f:(fun p (self_id, tgt) ->
              Module_path.substitute_root p ~self:self_id ~target:tgt)
          in
          let sub =
            resolve_built_module
              ?find_outer_local
              built
              ~enclosing
              resolved_target
          in
          let alias_path = Module_path.child cur_target (Name mname) in
          Hashtbl.set built ~key:alias_path ~data:sub;
          { acc with submodules = Map.set acc.submodules ~key:mname ~data:sub }
        | PModule_type { name = mtname; sig_ = mt_sig } ->
          let mt_sig = apply_substs_sig substs mt_sig in
          let compiled = Package_sig.to_compiled_sig mt_sig in
          { acc with
            module_types = Map.set acc.module_types ~key:mtname ~data:compiled
          })
    in
    Hashtbl.set built ~key:cur_target ~data:result;
    result
  in
  build ~prefix:[] ~substs:[] ~cur_target:target psig
;;

let of_compiled_param
  ?find_outer_local
  (program : Program_env.t)
  ~enclosing
  ~level
  ~modes
  ~loc
  (compiled : Compiled_sig.t)
  : t
  =
  let built : t Module_path.Table.t = Module_path.Table.create () in
  let rec build (csig : Compiled_sig.t) : t =
    match csig with
    | Functor _ -> empty ~path:(Module_path.program []) ()
    | Sig { self; items; _ } ->
      let result =
        List.fold items ~init:(empty ~path:self ()) ~f:(fun acc item ->
          match item with
          | Compiled_sig.Item.Type { decl; _ } ->
            let cn = Canonical_name.create self decl.name in
            Type_env.declare_local_type
              ~unsized_abstract:
                (match decl.kind with
                 | Abstract_unsized -> true
                 | _ -> false)
              program.type_env
              enclosing
              cn
              decl;
            let constructors =
              match decl.kind with
              | Variant ctors ->
                List.foldi ctors ~init:acc.constructors ~f:(fun i m ctor ->
                  Map.set m ~key:ctor.name ~data:(cn, i))
              | _ -> acc.constructors
            in
            let fields =
              match decl.kind with
              | Record flds ->
                List.foldi flds ~init:acc.fields ~f:(fun i m fld ->
                  Map.set m ~key:fld.name ~data:(cn, i))
              | _ -> acc.fields
            in
            { acc with
              types = Map.set acc.types ~key:decl.name ~data:cn
            ; constructors
            ; fields
            }
          | Val v ->
            let ident = Program_env.fresh_ident program v.name in
            (* A parameter's value is its argument's, which specialisation
               refers to where it is used: a frame never holds it. *)
            Program_env.add_info program ident ~ty:v.scheme ~level;
            Typed.Ident.map_info
              ident
              ~owner:(Program_env.owner program)
              ~f:(fun info -> { info with polymorphic = true });
            let mode =
              Binding.of_mode
                (Mode_rules.annotated_sig
                   modes
                   ~stage:v.stage
                   ~provenance:v.provenance
                   ~access:v.access
                   ~loc)
            in
            let entry : Env.Entry.t =
              { scheme = v.scheme
              ; level
              ; quote_id = None
              ; mode
              ; held = Option.some_if v.mut_ mode
              ; shape = None
              ; locks = []
              ; binder = Local ident
              ; defining = false
              ; evidence = None
              ; sealed = true
              }
            in
            { acc with
              values =
                Map.set
                  acc.values
                  ~key:v.name
                  ~data:
                    (Value_binding.Local
                       { entry; mut_ = v.mut_; sealed_modality = None })
            }
          | Exception { ctor; _ } ->
            let tag_ident = Program_env.fresh_ident program ctor.name in
            let mode =
              Binding.of_mode
                (Mode_rules.annotated_sig
                   modes
                   ~stage:Portable
                   ~provenance:Static
                   ~access:Read_only
                   ~loc)
            in
            let tag_entry : Env.Entry.t =
              { scheme = Type.exn_tag
              ; level
              ; quote_id = None
              ; mode
              ; held = None
              ; shape = None
              ; locks = []
              ; binder = Local tag_ident
              ; defining = false
              ; evidence = None
              ; sealed = true
              }
            in
            { acc with
              exceptions =
                Map.set
                  acc.exceptions
                  ~key:ctor.name
                  ~data:(Exn_binding.Local { tag_entry; ctor })
            }
          | Module { name = mname; sig_ = sub_sig; _ } ->
            let sub = build sub_sig in
            { acc with
              submodules = Map.set acc.submodules ~key:mname ~data:sub
            }
          | Module_alias { name = mname; target; _ } ->
            let sub =
              resolve_built_module ?find_outer_local built ~enclosing target
            in
            let alias_path = Module_path.child self (Name mname) in
            Hashtbl.set built ~key:alias_path ~data:sub;
            { acc with
              submodules = Map.set acc.submodules ~key:mname ~data:sub
            }
          | Module_type { name = mtname; sig_ = mt_sig; _ } ->
            { acc with
              module_types = Map.set acc.module_types ~key:mtname ~data:mt_sig
            }
          | Implicit_module im ->
            { acc with implicit_modules = acc.implicit_modules @ [ im ] })
      in
      Hashtbl.set built ~key:self ~data:result;
      result
  in
  build compiled
;;

let split_member_path (path : string list) =
  match List.rev path with
  | [] -> None
  | member :: rev_mods -> Some (List.rev rev_mods, member)
;;

let find_type (m : t) (path : string list) : Canonical_name.t option =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.types name with
  | Some cn -> Some cn
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some viewpoint ->
       Module_scope.type_in_module ~viewpoint ~target:static_mod name
       |> Option.map ~f:fst
     | _ -> None)
;;

let find_value (program : Program_env.t) (m : t) (path : string list)
  : Value_binding.t option
  =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.values name with
  | Some v -> Some v
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some viewpoint ->
       let%bind.Option cn, seals =
         Module_scope.value_in_module ~viewpoint ~target:static_mod name
       in
       Option.map (Program_env.find_toplevel program cn) ~f:(fun toplevel ->
         Value_binding.Toplevel
           { toplevel
           ; seals
           ; sealed_ty = None
           ; mut_ = Toplevel_binding.is_mut toplevel
           ; sealed_modality = None
           })
     | _ -> None)
;;

let find_constructor (program : Program_env.t) (m : t) (path : string list)
  : (Canonical_name.t * int) option
  =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.constructors name with
  | Some c -> Some c
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some _viewpoint ->
       let cn = Module_scope.canonical_name static_mod name in
       (match Type_env.constructor program.type_env cn ~loc:Loc.none with
        | Ok ctor -> Some (ctor.name, ctor.index)
        | Error _ -> None)
     | _ -> None)
;;

let find_field (program : Program_env.t) (m : t) (path : string list)
  : (Canonical_name.t * int) option
  =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.fields name with
  | Some f -> Some f
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some _viewpoint ->
       let cn = Module_scope.canonical_name static_mod name in
       (match Type_env.field program.type_env cn ~loc:Loc.none with
        | Ok field -> Some (Type_env.Field.name field, field.index)
        | Error _ -> None)
     | _ -> None)
;;

let find_exception (program : Program_env.t) (m : t) (path : string list)
  : Exn_binding.t option
  =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.exceptions name with
  | Some e -> Some e
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some _viewpoint ->
       let cn = Module_scope.canonical_name static_mod name in
       if Type_env.has_exception program.type_env cn
       then (
         match Type_env.check_exception program.type_env cn with
         | Ok ctor ->
           Some
             (Exn_binding.Static
                ( cn
                , { Signature.Constructor.name
                  ; args = ctor.args
                  ; modalities = ctor.modalities
                  } ))
         | Error _ -> None)
       else None
     | _ -> None)
;;

let find_module_type
  fresh
  (program : Program_env.t)
  (m : t)
  (path : string list)
  : Compiled_sig.t option
  =
  let%bind.Option mods, name = split_member_path path in
  let%bind.Option sub = find_submodule m mods in
  match Map.find sub.module_types name with
  | Some mt -> Some mt
  | None ->
    (match sub.real_scope, sub.viewpoint with
     | Some static_mod, Some viewpoint ->
       let%map.Option canon_name, name_loc, def_mty, def_scope =
         Module_scope.module_type_in_module ~viewpoint ~target:static_mod name
       in
       (match Program_env.find_compiled_module_type program canon_name with
        | Some cached -> cached
        | None ->
          Compiled_sig_elab.compile_named
            fresh
            program
            ~name:canon_name
            ~name_loc
            ~scope:def_scope
            def_mty)
     | _ -> None)
;;

module Match_callbacks = struct
  type t =
    { match_static : Module_scope.t -> Compiled_sig.t -> loc:Loc.t -> unit
    ; match_implicits :
        Module_path.t
        -> Compiled_sig.Implicit_module.t list
        -> Compiled_sig.t
        -> unit
    ; equivalent_module_types : Compiled_sig.t -> Compiled_sig.t -> bool
    ; check_val_type :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> mut_:bool
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> unit
    ; pack_val :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> Typed.Expr.t
    ; pack_mut :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> Typed.Expr.t Typed.Expr.Mut_target.t
    ; pack_exn :
        Exn_binding.t -> loc:Loc.t -> Typed.Expr.t Typed.Expr.Exn_source.t
    ; report : Typecheck_error.t -> unit
    }
end

(* What a signature's type stands for in the module matched against it. *)
module Sig_type = struct
  type t =
    | Defined of Canonical_name.t (** A type the module defines. *)
    | Inferred of Type.ty
    (** A package's existential type its module does not define, found as its
        first value mentioning it is matched. *)
end

let expand_with_type_map
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~(type_map : Sig_type.t Canonical_name.Map.t)
  (ty : Type.ty)
  =
  let ty =
    if Map.is_empty type_map
    then ty
    else
      Compiled_sig.rewrite_ty_cons
        fresh
        ~needs_rewrite:(Map.mem type_map)
        ~rewrite_con:(fun cn args ->
          match Map.find type_map cn with
          | Some (Sig_type.Defined target_cn) ->
            `Replace (Type_env.con program.type_env ~viewpoint target_cn args)
          | Some (Inferred ty) -> `Replace ty
          | None -> `Unchanged)
        ty
  in
  Type_env.expand_aliases_for_viewpoint fresh program.type_env ~viewpoint ty
;;

let check_type_item
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  ~loc
  ~report
  ~type_map
  ~(source : t)
  ~(sig_self : Module_path.t)
  (decl : Signature.Type_decl.t)
  : Sig_type.t Canonical_name.Map.t
  =
  let sig_cn = Canonical_name.create sig_self decl.name in
  match find_type source [ decl.name ] with
  | None ->
    report
      (Typecheck_error.create
         ~loc
         (Signature_missing { kind = "type"; name = decl.name }));
    type_map
  | Some src_cn ->
    let type_map =
      Map.set type_map ~key:sig_cn ~data:(Sig_type.Defined src_cn)
    in
    (match Type_env.check program.type_env src_cn with
     | Error _ -> type_map
     | Ok defined ->
       let matches =
         if not (Compiled_sig.same_param_kinds decl.params defined.params)
         then false
         else (
           let expand ty =
             expand_with_type_map fresh program ~viewpoint ~type_map ty
           in
           match decl.kind with
           | Abstract_unsized -> true
           | Abstract ->
             Type_env.with_viewpoint program.type_env viewpoint (fun () ->
               Package_sig.is_type_decl_sized
                 fresh
                 program.type_env
                 ~name:src_cn
                 defined)
           | Alias sig_rhs ->
             let src_ty =
               match defined.kind with
               | Alias b -> b
               | Abstract | Abstract_unsized | Variant _ | Record _ ->
                 Type.TCon (src_cn, defined.params)
             in
             Type_env.with_viewpoint program.type_env viewpoint
             @@ fun () ->
             let inst_side params ty =
               params @ [ Type.ATy (expand ty) ]
               |> Scheme.instantiate_args fresh ~rank
             in
             (match
                Type_equivalence.equivalent fresh ~rank (fun () ->
                  let a = inst_side decl.params sig_rhs in
                  let b = inst_side defined.params src_ty in
                  Ok (List.zip_exn a b))
              with
              | Ok ok -> ok
              | Error (_ : Nothing.t) -> .)
           | Variant cs ->
             (match defined.kind with
              | Variant ds when List.length cs = List.length ds ->
                List.for_all2_exn cs ds ~f:(fun c d ->
                  String.equal c.name d.name
                  && List.length c.args = List.length d.args
                  && List.equal Member_modality.equal c.modalities d.modalities)
                && (Type_env.with_viewpoint program.type_env viewpoint
                    @@ fun () ->
                    let inst_side params tys =
                      params @ List.map tys ~f:(fun ty -> Type.ATy (expand ty))
                      |> Scheme.instantiate_args fresh ~rank
                    in
                    (match
                       Type_equivalence.equivalent fresh ~rank (fun () ->
                         let a =
                           inst_side
                             decl.params
                             (List.concat_map cs ~f:(fun c -> c.args))
                         in
                         let b =
                           inst_side
                             defined.params
                             (List.concat_map ds ~f:(fun d -> d.args))
                         in
                         Ok (List.zip_exn a b))
                     with
                     | Ok ok -> ok
                     | Error (_ : Nothing.t) -> .))
              | _ -> false)
           | Record fs ->
             (match defined.kind with
              | Record gs when List.length fs = List.length gs ->
                List.for_all2_exn fs gs ~f:(fun f g ->
                  String.equal f.name g.name
                  && Member_modality.equal f.modality g.modality)
                && (Type_env.with_viewpoint program.type_env viewpoint
                    @@ fun () ->
                    let inst_side params tys =
                      params @ List.map tys ~f:(fun ty -> Type.ATy (expand ty))
                      |> Scheme.instantiate_args fresh ~rank
                    in
                    (match
                       Type_equivalence.equivalent fresh ~rank (fun () ->
                         let a =
                           inst_side
                             decl.params
                             (List.map fs ~f:(fun f -> f.ty))
                         in
                         let b =
                           inst_side
                             defined.params
                             (List.map gs ~f:(fun g -> g.ty))
                         in
                         Ok (List.zip_exn a b))
                     with
                     | Ok ok -> ok
                     | Error (_ : Nothing.t) -> .))
              | _ -> false))
       in
       if not matches
       then
         report
           (Typecheck_error.create
              ~loc
              (Signature_type_mismatch { name = decl.name; defined_at = loc }));
       type_map)
;;

let check_exception_match
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  ~type_map
  (expected : Signature.Constructor.t)
  (actual : Signature.Constructor.t)
  =
  List.length expected.args = List.length actual.args
  && List.equal Member_modality.equal expected.modalities actual.modalities
  && (Type_env.with_viewpoint program.type_env viewpoint
      @@ fun () ->
      let expand ty =
        expand_with_type_map fresh program ~viewpoint ~type_map ty
      in
      let inst tys =
        List.map tys ~f:(fun ty -> Type.ATy (expand ty))
        |> Scheme.instantiate_args fresh ~rank
      in
      match
        Type_equivalence.equivalent fresh ~rank (fun () ->
          Ok (List.zip_exn (inst expected.args) (inst actual.args)))
      with
      | Ok ok -> ok
      | Error (_ : Nothing.t) -> .)
;;

let same_module_path viewpoint a b =
  Module_path.equal a b
  ||
  match
    ( Module_scope.transparent_path viewpoint a
    , Module_scope.transparent_path viewpoint b )
  with
  | Some pa, Some pb -> Module_path.equal pa pb
  | _ -> false
;;

let resolve_expected_alias_target
  ~(self_modules : t Int.Map.t)
  ~(self_subst : (int * Module_path.t) list)
  (target : Module_path.t)
  =
  let names_of_segments segs =
    List.map segs ~f:(function
      | Module_path.Segment.Name s -> Some s
      | Apply _ | Struct_arg _ -> None)
    |> Option.all
  in
  let substituted () =
    List.fold self_subst ~init:target ~f:(fun p (sid, tgt) ->
      Module_path.substitute_root p ~self:sid ~target:tgt)
  in
  match target.root with
  | Self sid ->
    (match Map.find self_modules sid, names_of_segments target.segments with
     | Some src_mod, Some names ->
       (match find_submodule src_mod names with
        | Some sub -> sub.path
        | None -> substituted ())
     | _ -> substituted ())
  | Prelude | Program | Local _ -> substituted ()
;;

let check_module_alias_item
  ~viewpoint
  ~loc
  ~report
  ~self_modules
  ~self_subst
  ~(src : t)
  ~name
  ~target
  =
  let expected_path =
    resolve_expected_alias_target ~self_modules ~self_subst target
  in
  match find_submodule src [ name ] with
  | None ->
    report
      (Typecheck_error.create
         ~loc
         (Signature_missing { kind = "module"; name }))
  | Some actual_sub ->
    if not (same_module_path viewpoint actual_sub.path expected_path)
    then
      report
        (Typecheck_error.create
           ~loc
           (Signature_module_alias_mismatch
              { name; expected = Resolved_module expected_path }))
;;

let check_module_type_item
  fresh
  (program : Program_env.t)
  ~loc
  ~(cb : Match_callbacks.t)
  ~self_subst
  ~(src : t)
  ~name
  ~(expected_sig : Compiled_sig.t)
  =
  match find_module_type fresh program src [ name ] with
  | None ->
    cb.report
      (Typecheck_error.create
         ~loc
         (Signature_missing { kind = "module type"; name }))
  | Some actual_sig ->
    let expected_sig =
      List.fold self_subst ~init:expected_sig ~f:(fun s (sid, tgt) ->
        Compiled_sig.substitute_root fresh ~self:sid ~target:tgt s)
    in
    if not (cb.equivalent_module_types expected_sig actual_sig)
    then
      cb.report
        (Typecheck_error.create
           ~loc
           (Signature_module_type_mismatch { name; defined_at = loc }))
;;

let match_and_pack
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  ~loc
  (cb : Match_callbacks.t)
  ~(source : t)
  (target_psig : Type.package_sig)
  : Typed.Expr.t Typed.Expr.Pack_slot.t list * Type.Package_slot.t list
  =
  let is_static = Option.is_some source.real_scope in
  (match source.real_scope with
   | Some static_mod ->
     let compiled =
       Package_sig.to_compiled_sig ~loc target_psig
       |> Compiled_sig.instantiate_top
            fresh
            ~target:(Module_scope.path static_mod)
     in
     cb.match_static static_mod compiled ~loc
   | None -> ());
  let slots = Queue.create () in
  let slot_kinds = Queue.create () in
  let dummy_error_expr =
    { Typed.Expr.desc = Error []
    ; ty = Type.error
    ; loc
    ; made = Typed.Expr.Made.none
    }
  in
  let rec walk
    ~prefix
    ~type_map
    ~self_modules
    ~self_subst
    ~(src : t)
    (psig : Type.package_sig)
    : Sig_type.t Canonical_name.Map.t
    =
    let self_modules, self_subst =
      match psig.self with
      | { root = Self sid; segments = [] } ->
        Map.set self_modules ~key:sid ~data:src, (sid, src.path) :: self_subst
      | _ -> self_modules, self_subst
    in
    List.fold psig.items ~init:type_map ~f:(fun type_map item ->
      match item with
      | Type.PType { name; params; kind } ->
        let sig_cn = Canonical_name.create psig.self name in
        if is_static
        then (
          match find_type src [ name ] with
          | Some src_cn ->
            Map.set type_map ~key:sig_cn ~data:(Sig_type.Defined src_cn)
          | None -> type_map)
        else if List.is_empty params && Option.is_none (find_type src [ name ])
        then (
          (* A package's type is existential: one its module does not define is
             whatever its values give it, or what a [with type] makes it. *)
          match kind with
          | PAbstract ->
            Map.set
              type_map
              ~key:sig_cn
              ~data:(Inferred (TVar (Fresh.var fresh ~rank)))
          | PAlias ty ->
            Map.set
              type_map
              ~key:sig_cn
              ~data:
                (Inferred
                   (expand_with_type_map fresh program ~viewpoint ~type_map ty))
          | PVariant _ | PRecord _ ->
            cb.report
              (Typecheck_error.create
                 ~loc
                 (Signature_missing { kind = "type"; name }));
            type_map)
        else (
          let sig_kind = Signature.Type_decl.Kind.of_package_kind kind in
          check_type_item
            fresh
            program
            ~viewpoint
            ~rank
            ~loc
            ~report:cb.report
            ~type_map
            ~source:src
            ~sig_self:psig.self
            { Signature.Type_decl.name; params; kind = sig_kind })
      | PVal { name; mut_; unsized; ty; stage; provenance; access } ->
        let expected_ty =
          expand_with_type_map fresh program ~viewpoint ~type_map ty
        in
        let slot_path = List.rev (name :: prefix) in
        let slot_kind : Type.Package_slot.kind =
          match mut_, unsized with
          | false, false -> Val expected_ty
          | false, true -> Unsized_val expected_ty
          | true, false -> Mut expected_ty
          | true, true -> Unsized_mut expected_ty
        in
        Queue.enqueue
          slot_kinds
          { Type.Package_slot.path = slot_path; kind = slot_kind };
        (match find_value program src [ name ] with
         | None ->
           if not is_static
           then
             cb.report
               (Typecheck_error.create
                  ~loc
                  (Signature_missing { kind = "value"; name }));
           Queue.enqueue slots (Typed.Expr.Pack_slot.Val dummy_error_expr)
         | Some binding ->
           if mut_
           then (
             let target =
               cb.pack_mut
                 ~name
                 binding
                 ~expected_ty
                 ~stage
                 ~provenance
                 ~access
                 ~loc
             in
             Queue.enqueue slots (Typed.Expr.Pack_slot.Mut target))
           else (
             let expr =
               cb.pack_val
                 ~name
                 binding
                 ~expected_ty
                 ~stage
                 ~provenance
                 ~access
                 ~loc
             in
             Queue.enqueue slots (Typed.Expr.Pack_slot.Val expr)));
        type_map
      | PException { name; args; modalities } ->
        let expected_ctor : Signature.Constructor.t =
          { name; args; modalities }
        in
        let slot_path = List.rev (name :: prefix) in
        Queue.enqueue
          slot_kinds
          { Type.Package_slot.path = slot_path; kind = Exn };
        (match find_exception program src [ name ] with
         | None ->
           if not is_static
           then
             cb.report
               (Typecheck_error.create
                  ~loc
                  (Signature_missing { kind = "exception"; name }));
           Queue.enqueue
             slots
             (Typed.Expr.Pack_slot.Exn
                (Static (Canonical_name.create src.path name)))
         | Some binding ->
           if not is_static
           then (
             let actual_ctor =
               match binding with
               | Static (_, c)
               | Local { ctor = c; _ }
               | Package_slot { ctor = c; _ } -> c
             in
             if not
                  (check_exception_match
                     fresh
                     program
                     ~viewpoint
                     ~rank
                     ~type_map
                     expected_ctor
                     actual_ctor)
             then
               cb.report
                 (Typecheck_error.create
                    ~loc
                    (Signature_exception_mismatch { name; defined_at = loc })));
           Queue.enqueue
             slots
             (Typed.Expr.Pack_slot.Exn (cb.pack_exn binding ~loc)));
        type_map
      | PModule { name; sig_ = sub_sig } ->
        let sub_src =
          match find_submodule src [ name ] with
          | Some s -> s
          | None ->
            if not is_static
            then
              cb.report
                (Typecheck_error.create
                   ~loc
                   (Signature_missing { kind = "module"; name }));
            empty ~path:(Module_path.child src.path (Name name)) ()
        in
        let type_map =
          walk
            ~prefix:(name :: prefix)
            ~type_map
            ~self_modules
            ~self_subst
            ~src:sub_src
            sub_sig
        in
        let child_self = Module_path.child psig.self (Name name) in
        if Module_path.equal sub_sig.self child_self
        then type_map
        else
          Map.fold type_map ~init:type_map ~f:(fun ~key ~data acc ->
            match Module_path.chop_prefix key.module_ ~prefix:sub_sig.self with
            | None -> acc
            | Some segs ->
              let alias_cn =
                Canonical_name.create
                  (Module_path.append child_self segs)
                  key.name
              in
              Map.set acc ~key:alias_cn ~data)
      | PModule_alias { name; target } ->
        if not is_static
        then
          check_module_alias_item
            ~viewpoint
            ~loc
            ~report:cb.report
            ~self_modules
            ~self_subst
            ~src
            ~name
            ~target;
        type_map
      | PModule_type { name; sig_ } ->
        if not is_static
        then
          check_module_type_item
            fresh
            program
            ~loc
            ~cb
            ~self_subst
            ~src
            ~name
            ~expected_sig:(Package_sig.to_compiled_sig ~loc sig_);
        type_map)
  in
  ignore
    (walk
       ~prefix:[]
       ~type_map:Canonical_name.Map.empty
       ~self_modules:Int.Map.empty
       ~self_subst:[]
       ~src:source
       target_psig
     : Sig_type.t Canonical_name.Map.t);
  Queue.to_list slots, Queue.to_list slot_kinds
;;

let seal
  ?(strengthen = false)
  ?find_outer_local
  fresh
  (program : Program_env.t)
  ~viewpoint
  ~rank
  ~loc
  ~local_id
  ~name
  (cb : Match_callbacks.t)
  ~(source : t)
  (compiled_sig : Compiled_sig.t)
  : t
  =
  let target_root =
    if strengthen
    then source.path
    else Module_path.local ~id:local_id ~name ~rank []
  in
  let is_static = Option.is_some source.real_scope in
  (match source.real_scope with
   | Some static_mod ->
     let instantiated =
       Compiled_sig.instantiate_top
         fresh
         ~target:(Module_scope.path static_mod)
         compiled_sig
     in
     cb.match_static static_mod instantiated ~loc
   | None -> ());
  let built = Module_path.Table.create () in
  let rec build_sealed
    ~is_top
    ~type_map
    ~self_modules
    ~self_subst
    ~seal_subst
    ~cur_target
    ~(src : t)
    (sig_ : Compiled_sig.t)
    : t * Sig_type.t Canonical_name.Map.t
    =
    match sig_ with
    | Functor _ ->
      cb.report (Typecheck_error.create ~loc Package_functor_sig);
      ( empty
          ~path:cur_target
          ?local_id:(if is_top then Some local_id else None)
          ()
      , type_map )
    | Sig ({ self; items; _ } as signature) ->
      let self_modules, self_subst, seal_subst =
        match self with
        | { root = Self sid; segments = [] } ->
          ( Map.set self_modules ~key:sid ~data:src
          , (sid, src.path) :: self_subst
          , (sid, cur_target) :: seal_subst )
        | _ -> self_modules, self_subst, seal_subst
      in
      let apply_seal_subst ty =
        List.fold seal_subst ~init:ty ~f:(fun ty (sid, tgt) ->
          Compiled_sig.substitute_root_ty fresh ~self:sid ~target:tgt ty)
      in
      let implicit_modules =
        let items =
          List.filter items ~f:(function
            | Compiled_sig.Item.Implicit_module _ -> true
            | _ -> false)
        in
        if List.is_empty items
        then []
        else (
          let project subst =
            List.fold
              subst
              ~init:(Compiled_sig.Sig { signature with items })
              ~f:(fun s (sid, target) ->
                Compiled_sig.substitute_root fresh ~self:sid ~target s)
          in
          if not is_static
          then
            cb.match_implicits
              src.path
              src.implicit_modules
              (project self_subst);
          Compiled_sig.implicit_modules (project seal_subst))
      in
      let base =
        { (empty
             ~path:cur_target
             ?local_id:(if is_top then Some local_id else None)
             ())
          with
          implicit_modules
        ; from_package = src.from_package
        }
      in
      let result, type_map =
        List.fold items ~init:(base, type_map) ~f:(fun (acc, type_map) item ->
          match item with
          | Type { decl; _ } ->
            let type_map =
              let sig_cn = Canonical_name.create self decl.name in
              if is_static
              then (
                match find_type src [ decl.name ] with
                | Some src_cn ->
                  Map.set type_map ~key:sig_cn ~data:(Sig_type.Defined src_cn)
                | None -> type_map)
              else
                check_type_item
                  fresh
                  program
                  ~viewpoint
                  ~rank
                  ~loc
                  ~report:cb.report
                  ~type_map
                  ~source:src
                  ~sig_self:self
                  decl
            in
            let sealed_cn = Canonical_name.create cur_target decl.name in
            let sealed_kind : Signature.Type_decl.Kind.t =
              match decl.kind with
              | Abstract -> Abstract
              | Abstract_unsized -> Abstract_unsized
              | Alias ty -> Alias (apply_seal_subst ty)
              | Variant ctors ->
                Variant
                  (List.map ctors ~f:(fun (c : Signature.Constructor.t) ->
                     { c with args = List.map c.args ~f:apply_seal_subst }))
              | Record fields ->
                Record
                  (List.map fields ~f:(fun (f : Signature.Field.t) ->
                     { f with ty = apply_seal_subst f.ty }))
            in
            let sealed_decl : Signature.Type_decl.t =
              { decl with kind = sealed_kind }
            in
            let runtime_decl =
              match sealed_kind with
              | Abstract | Abstract_unsized ->
                (match find_type src [ decl.name ] with
                 | Some src_cn ->
                   let alias_decl : Signature.Type_decl.t =
                     { sealed_decl with
                       kind = Alias (Type.TCon (src_cn, decl.params))
                     }
                   in
                   if Type_env.with_viewpoint
                        program.type_env
                        viewpoint
                        (fun () ->
                           Package_sig.is_type_decl_sized
                             fresh
                             program.type_env
                             alias_decl)
                   then Some alias_decl
                   else None
                 | None -> None)
              | Alias _ | Variant _ | Record _ -> None
            in
            let unsized_abstract =
              match sealed_kind, runtime_decl with
              | Abstract_unsized, _ -> true
              | Abstract, None -> true
              | _ -> false
            in
            if not strengthen
            then
              Type_env.declare_local_type
                ~unsized_abstract
                ?runtime_decl
                program.type_env
                viewpoint
                sealed_cn
                sealed_decl;
            let constructors =
              match sealed_kind with
              | Variant ctors ->
                List.foldi ctors ~init:acc.constructors ~f:(fun idx m c ->
                  Map.set
                    m
                    ~key:c.name
                    ~data:(Canonical_name.create cur_target c.name, idx))
              | Abstract | Abstract_unsized | Alias _ | Record _ ->
                acc.constructors
            in
            let fields =
              match sealed_kind with
              | Record fs ->
                List.foldi fs ~init:acc.fields ~f:(fun idx m f ->
                  Map.set
                    m
                    ~key:f.name
                    ~data:(Canonical_name.create cur_target f.name, idx))
              | Abstract | Abstract_unsized | Alias _ | Variant _ -> acc.fields
            in
            ( { acc with
                types = Map.set acc.types ~key:decl.name ~data:sealed_cn
              ; constructors
              ; fields
              }
            , type_map )
          | Val val_ ->
            let expected_ty_concrete =
              expand_with_type_map
                fresh
                program
                ~viewpoint
                ~type_map
                val_.scheme
            in
            let sealed_ty =
              if strengthen
              then expected_ty_concrete
              else apply_seal_subst val_.scheme
            in
            let acc =
              match find_value program src [ val_.name ] with
              | None ->
                if not is_static
                then
                  cb.report
                    (Typecheck_error.create
                       ~loc
                       (Signature_missing { kind = "value"; name = val_.name }));
                acc
              | Some binding ->
                if not is_static
                then
                  cb.check_val_type
                    ~name:val_.name
                    binding
                    ~expected_ty:expected_ty_concrete
                    ~mut_:val_.mut_
                    ~stage:val_.stage
                    ~provenance:val_.provenance
                    ~access:val_.access
                    ~loc;
                let sm : Sealed_modality.t =
                  { stage = val_.stage
                  ; provenance = val_.provenance
                  ; access = val_.access
                  }
                in
                let sealed_binding : Value_binding.t =
                  match binding with
                  | Local { entry; mut_ = _; sealed_modality = _ } ->
                    Local
                      { entry = { entry with scheme = sealed_ty }
                      ; mut_ = val_.mut_
                      ; sealed_modality = Some sm
                      }
                  | Package_slot ps ->
                    Package_slot
                      { ps with
                        ty = sealed_ty
                      ; mut_ = val_.mut_
                      ; stage = val_.stage
                      ; provenance = val_.provenance
                      ; access = val_.access
                      }
                  | Toplevel tl ->
                    Toplevel
                      { tl with
                        sealed_ty = Some sealed_ty
                      ; mut_ = val_.mut_
                      ; sealed_modality = Some sm
                      }
                in
                { acc with
                  values =
                    Map.set acc.values ~key:val_.name ~data:sealed_binding
                }
            in
            acc, type_map
          | Exception { ctor; _ } ->
            let sealed_ctor =
              { ctor with args = List.map ctor.args ~f:apply_seal_subst }
            in
            let acc =
              match find_exception program src [ ctor.name ] with
              | None ->
                if not is_static
                then
                  cb.report
                    (Typecheck_error.create
                       ~loc
                       (Signature_missing
                          { kind = "exception"; name = ctor.name }));
                acc
              | Some binding ->
                if not is_static
                then (
                  let actual_ctor =
                    match binding with
                    | Static (_, c)
                    | Local { ctor = c; _ }
                    | Package_slot { ctor = c; _ } -> c
                  in
                  if not
                       (check_exception_match
                          fresh
                          program
                          ~viewpoint
                          ~rank
                          ~type_map
                          ctor
                          actual_ctor)
                  then
                    cb.report
                      (Typecheck_error.create
                         ~loc
                         (Signature_exception_mismatch
                            { name = ctor.name; defined_at = loc })));
                let sealed_binding : Exn_binding.t =
                  match binding with
                  | Static (cn, _) -> Static (cn, sealed_ctor)
                  | Local l -> Local { l with ctor = sealed_ctor }
                  | Package_slot ps ->
                    Package_slot { ps with ctor = sealed_ctor }
                in
                { acc with
                  exceptions =
                    Map.set acc.exceptions ~key:ctor.name ~data:sealed_binding
                }
            in
            acc, type_map
          | Module { name = mname; sig_ = sub_sig; _ } ->
            let sub_target = Module_path.child cur_target (Name mname) in
            let sub_src =
              match find_submodule src [ mname ] with
              | Some s -> s
              | None ->
                if not is_static
                then
                  cb.report
                    (Typecheck_error.create
                       ~loc
                       (Signature_missing { kind = "module"; name = mname }));
                empty ~path:(Module_path.child src.path (Name mname)) ()
            in
            let sealed_sub, type_map =
              build_sealed
                ~is_top:false
                ~type_map
                ~self_modules
                ~self_subst
                ~seal_subst
                ~cur_target:sub_target
                ~src:sub_src
                sub_sig
            in
            let type_map =
              match sub_sig with
              | Sig { self = sub_self; _ } ->
                let child_self = Module_path.child self (Name mname) in
                if Module_path.equal sub_self child_self
                then type_map
                else
                  Map.fold type_map ~init:type_map ~f:(fun ~key ~data acc ->
                    match
                      Module_path.chop_prefix key.module_ ~prefix:sub_self
                    with
                    | None -> acc
                    | Some segs ->
                      let alias_cn =
                        Canonical_name.create
                          (Module_path.append child_self segs)
                          key.name
                      in
                      Map.set acc ~key:alias_cn ~data)
              | Functor _ -> type_map
            in
            Hashtbl.set built ~key:sub_target ~data:sealed_sub;
            ( { acc with
                submodules = Map.set acc.submodules ~key:mname ~data:sealed_sub
              }
            , type_map )
          | Module_alias { name = mname; target = alias_target; _ } ->
            if not is_static
            then
              check_module_alias_item
                ~viewpoint
                ~loc
                ~report:cb.report
                ~self_modules
                ~self_subst
                ~src
                ~name:mname
                ~target:alias_target;
            let resolved_target =
              List.fold seal_subst ~init:alias_target ~f:(fun p (sid, tgt) ->
                Module_path.substitute_root p ~self:sid ~target:tgt)
            in
            let sub =
              resolve_built_module
                ?find_outer_local
                built
                ~enclosing:viewpoint
                resolved_target
            in
            let alias_path = Module_path.child cur_target (Name mname) in
            Hashtbl.set built ~key:alias_path ~data:sub;
            ( { acc with
                submodules = Map.set acc.submodules ~key:mname ~data:sub
              }
            , type_map )
          | Module_type { name = mtname; sig_ = mt_sig; _ } ->
            if not is_static
            then
              check_module_type_item
                fresh
                program
                ~loc
                ~cb
                ~self_subst
                ~src
                ~name:mtname
                ~expected_sig:mt_sig;
            let mt_sig =
              List.fold seal_subst ~init:mt_sig ~f:(fun s (sid, tgt) ->
                Compiled_sig.substitute_root fresh ~self:sid ~target:tgt s)
            in
            ( { acc with
                module_types = Map.set acc.module_types ~key:mtname ~data:mt_sig
              }
            , type_map )
          | Implicit_module im ->
            if List.is_empty im.implicit_params
            then (
              match find_submodule src [ im.name ] with
              | None -> acc, type_map
              | Some sub_src ->
                let sealed_sub, type_map =
                  if List.is_empty im.type_params
                  then
                    build_sealed
                      ~is_top:false
                      ~type_map
                      ~self_modules
                      ~self_subst
                      ~seal_subst
                      ~cur_target:(Module_path.child cur_target (Name im.name))
                      ~src:sub_src
                      im.sig_
                  else sub_src, type_map
                in
                ( { acc with
                    submodules =
                      Map.set acc.submodules ~key:im.name ~data:sealed_sub
                  }
                , type_map ))
            else acc, type_map)
      in
      Hashtbl.set built ~key:cur_target ~data:result;
      result, type_map
  in
  fst
    (build_sealed
       ~is_top:true
       ~type_map:Canonical_name.Map.empty
       ~self_modules:Int.Map.empty
       ~self_subst:[]
       ~seal_subst:[]
       ~cur_target:target_root
       ~src:source
       compiled_sig)
;;
