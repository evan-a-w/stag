open! Import
open Syntax

module Env = struct
  type mod_entry =
    { path : Module_path.t
    ; sig_ : Compiled_sig.t option
    ; real : Module_scope.t option
    ; views : Decl_name.View.t list
    }

  type t =
    { types : Canonical_name.t String.Map.t
    ; modules : mod_entry String.Map.t
    ; failed_modules : String.Set.t
    ; module_types : Compiled_sig.t String.Map.t
    ; legacy_remaps : (Module_path.t * Module_path.t) list
    ; written_paths : Decl_path.t Canonical_name.Table.t
    }

  let empty () =
    { types = String.Map.empty
    ; modules = String.Map.empty
    ; failed_modules = String.Set.empty
    ; module_types = String.Map.empty
    ; legacy_remaps = []
    ; written_paths = Canonical_name.Table.create ()
    }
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
    ; failed_modules = Set.remove t.failed_modules name
    }
  ;;

  let fail_module t name =
    { t with
      modules = Map.remove t.modules name
    ; failed_modules = Set.add t.failed_modules name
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
        | Val _ | Exception _ | Module_alias _ | Module_type _ -> ())
  | Functor _ -> ()
;;

let instantiate_top_self fresh (sig_ : Compiled_sig.t) ~target =
  match sig_ with
  | Sig { self = { root = Self id; segments = [] }; _ } ->
    Compiled_sig.substitute_root fresh ~self:id ~target sig_
  | Sig _ | Functor _ -> sig_
;;

let find_item_in_sig (sig_ : Compiled_sig.t) ~f =
  match sig_ with
  | Sig { items; _ } -> List.find_map items ~f
  | Functor _ -> None
;;

let rec descend_real_module ~viewpoint target = function
  | [] -> Some target
  | sub :: rest ->
    let%bind.Option next =
      Module_scope.submodule_in_module ~viewpoint ~target sub
    in
    descend_real_module ~viewpoint next rest
;;

let rec descend_compiled_sig (sig_ : Compiled_sig.t) = function
  | [] -> Some sig_
  | sub :: rest ->
    let%bind.Option sub_sig =
      find_item_in_sig sig_ ~f:(function
        | Compiled_sig.Item.Module { name; sig_; _ } when String.equal name sub
          -> Some sig_
        | _ -> None)
    in
    descend_compiled_sig sub_sig rest
;;

(* Descends into a compiled signature following both [Module] and [Module_alias]
   items (resolving alias targets against [scope] or [env]). *)
let rec descend_sig_or_real
  ~scope
  ~viewpoint
  ~(env : Env.t)
  (sig_ : Compiled_sig.t)
  = function
  | [] -> Some (`Sig sig_)
  | sub :: rest ->
    (match
       find_item_in_sig sig_ ~f:(function
         | Compiled_sig.Item.Module { name; sig_; _ } when String.equal name sub
           -> Some (`Sub_sig sig_)
         | Module_alias { name; target; _ } when String.equal name sub ->
           Some (`Alias target)
         | _ -> None)
     with
     | None -> None
     | Some (`Sub_sig sub_sig) ->
       descend_sig_or_real ~scope ~viewpoint ~env sub_sig rest
     | Some (`Alias target) ->
       (match Module_scope.at_path scope target with
        | Some real_mod ->
          descend_real_module ~viewpoint real_mod rest
          |> Option.map ~f:(fun m -> `Real m)
        | None ->
          (* Check if [target] matches a module in [env.modules]. *)
          let via_env =
            Map.data env.modules
            |> List.find_map ~f:(fun (entry : Env.mod_entry) ->
              let%bind.Option suffix =
                Module_path.chop_prefix target ~prefix:entry.path
              in
              let%bind.Option suffix_names =
                Option.all
                  (List.map suffix ~f:(function
                    | Module_path.Segment.Name n -> Some n
                    | Apply _ | Struct_arg _ | Sig_stub _ -> None))
              in
              match entry.sig_, entry.real with
              | Some s, _ ->
                descend_sig_or_real
                  ~scope
                  ~viewpoint
                  ~env
                  s
                  (suffix_names @ rest)
              | None, Some m ->
                descend_real_module ~viewpoint m (suffix_names @ rest)
                |> Option.map ~f:(fun m -> `Real m)
              | None, None -> None)
          in
          via_env))
;;

let find_type_in_compiled_sig (sig_ : Compiled_sig.t) ~prefix ~name =
  let%bind.Option sub = descend_compiled_sig sig_ prefix in
  match sub with
  | Sig { self; items; _ } ->
    List.find_map items ~f:(function
      | Compiled_sig.Item.Type { decl; loc } when String.equal decl.name name ->
        Some (Canonical_name.create self name, decl, loc)
      | _ -> None)
  | Functor _ -> None
;;

let find_module_type_in_compiled_sig (sig_ : Compiled_sig.t) segments =
  match List.rev segments with
  | name :: rev_prefix ->
    let%bind.Option sub = descend_compiled_sig sig_ (List.rev rev_prefix) in
    find_item_in_sig sub ~f:(function
      | Compiled_sig.Item.Module_type { name = name'; sig_; _ }
        when String.equal name' name -> Some sig_
      | _ -> None)
  | [] -> None
;;

(* Structural comparison of two compiled type declarations (used when matching a
   signature-declared module against a functor parameter signature or checking
   manifest types in [with module]). *)
let type_decls_compatible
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
    | _, Abstract -> true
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

(* Checks whether [arg_sig] satisfies [param_sig], returning the first mismatch
   error kind, if any. Used when applying a functor [F(X)] inside a signature
   where [X] is a signature-declared module or functor parameter. *)
let rec match_compiled_sig
  fresh
  ~(arg_path : Module_path.t)
  ~(arg_sig : Compiled_sig.t)
  ~(param_sig : Compiled_sig.t)
  : Typecheck_error.Kind.t option
  =
  if Option.is_some (Compiled_sig.witness arg_sig)
     || Option.is_some (Compiled_sig.witness param_sig)
  then None
  else (
    let param_sig = instantiate_top_self fresh param_sig ~target:arg_path in
    match arg_sig, param_sig with
    | Sig { items = arg_items; _ }, Sig { items = param_items; _ } ->
      List.find_map param_items ~f:(fun item ->
        match item with
        | Compiled_sig.Item.Type { decl = pdecl; _ } ->
          (match
             List.find_map arg_items ~f:(function
               | Compiled_sig.Item.Type { decl; loc }
                 when String.equal decl.name pdecl.name -> Some (decl, loc)
               | _ -> None)
           with
           | None ->
             Some
               (Typecheck_error.Kind.Signature_missing
                  { kind = "type"; name = pdecl.name })
           | Some (adecl, defined_at) ->
             if type_decls_compatible adecl pdecl
             then None
             else
               Some (Signature_type_mismatch { name = pdecl.name; defined_at }))
        | Val pval ->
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
                 && Mode.Provenance.compare aval.provenance pval.provenance <= 0
                 && Mode.Access.compare aval.access pval.access <= 0
               in
               let ty_ok =
                 let result = ref true in
                 ignore
                   (Mode.Private.Undo.atomically (fun () ->
                      let inst_a =
                        Scheme.instantiate fresh ~rank:1 aval.scheme
                      in
                      let inst_p =
                        Scheme.instantiate fresh ~rank:2 pval.scheme
                      in
                      (match Unify.unify_ty fresh ~ty1:inst_a ~ty2:inst_p with
                       | Ok () -> ()
                       | Error _ -> result := false);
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
        | Exception pexc ->
          (match
             List.find_map arg_items ~f:(function
               | Compiled_sig.Item.Exception aexc
                 when String.equal aexc.ctor.name pexc.ctor.name -> Some aexc
               | _ -> None)
           with
           | None ->
             Some
               (Signature_missing { kind = "exception"; name = pexc.ctor.name })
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
        | Module { name; sig_ = psig; _ } ->
          (match
             List.find_map arg_items ~f:(function
               | Compiled_sig.Item.Module { name = n; sig_; _ }
                 when String.equal n name -> Some sig_
               | _ -> None)
           with
           | None -> Some (Signature_missing { kind = "module"; name })
           | Some asig ->
             match_compiled_sig
               fresh
               ~arg_path:(Module_path.child arg_path (Name name))
               ~arg_sig:asig
               ~param_sig:psig)
        | Module_type { name; sig_ = _; _ } ->
          let found =
            List.exists arg_items ~f:(function
              | Compiled_sig.Item.Module_type { name = n; _ } ->
                String.equal n name
              | _ -> false)
          in
          if found
          then None
          else Some (Signature_missing { kind = "module type"; name })
        | Module_alias { name; target; _ } ->
          let found =
            List.exists arg_items ~f:(function
              | Compiled_sig.Item.Module_alias a when String.equal a.name name
                -> Module_path.equal a.target target
              | Module { name = n; _ } when String.equal n name -> true
              | _ -> false)
          in
          if found
          then None
          else Some (Signature_missing { kind = "module"; name }))
    | Functor _, Sig _ ->
      Some (Invalid_constraint "A functor type is not a signature")
    | Sig _, Functor _ -> Some (Invalid_constraint "Expected a functor")
    | ( Functor { params = ap; result = ar; _ }
      , Functor { params = pp; result = pr; _ } ) ->
      if List.length ap <> List.length pp
      then Some (Invalid_constraint "Functor parameter count mismatch")
      else
        Option.first_some
          (List.find_map (List.zip_exn ap pp) ~f:(fun (a, p) ->
             match_compiled_sig
               fresh
               ~arg_path:(Module_path.self p.self [])
               ~arg_sig:p.sig_
               ~param_sig:a.sig_))
          (match_compiled_sig fresh ~arg_path ~arg_sig:ar ~param_sig:pr))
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
  | Module { name; _ } | Module_alias { name; _ } -> Module, name
  | Module_type { name; _ } -> Module_type, name
;;

let map_decl_paths (decl : Type_decl.t) ~f : Type_decl.t =
  let map = Module_scope.map_type_paths ~f in
  let kind : Type_decl.Kind.t =
    match decl.kind with
    | Abstract | Splice _ | Malformed _ -> decl.kind
    | Alias ty -> Alias (map ty)
    | Variant constructors ->
      Variant
        (List.map constructors ~f:(fun (name, tys) -> name, List.map tys ~f:map))
    | Record fields ->
      Record (List.map fields ~f:(fun (name, ty) -> name, map ty))
  in
  { decl with kind }
;;

exception Unresolved_path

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
  let restore_decl_path (p : Decl_path.t) =
    match p with
    | Resolved { name; _ } when Module_path.mentions_self name.module_ ->
      (match Hashtbl.find env.written_paths name with
       | Some written -> written
       | None -> Decl_path.of_canonical (display_cn name))
    | _ -> p
  in
  let kind : Typecheck_error.Kind.t =
    match error.kind with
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
  { error with kind }
;;

let rec elaborate_mty
  ?(param_names = String.Set.empty)
  ?legacy_self
  ?display_path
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
  let dropped_sig () =
    Compiled_sig.Sig { self; items = []; dropped = true; witness = !witness }
  in
  match mty.txt with
  | Functor _ ->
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
            ?legacy_self:param_legacy
            ?display_path:param_display
            fresh
            program
            ~scope
            ~viewpoint
            ~self:param_self
            ~env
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
            ; sig_ = Some param_sig
            ; real = None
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
    let _ = dropped_sig in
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
  let dropped ?witness () =
    Compiled_sig.Sig { self; items = []; dropped = true; witness }
  in
  let instantiate compiled =
    let inst = instantiate_top_self fresh compiled ~target:self in
    inst
  in
  match path with
  | Path [ Name name ] when Map.mem env.module_types name ->
    instantiate (Map.find_exn env.module_types name)
  | path ->
    let in_env =
      match path with
      | Path segments ->
        (match Path.names segments with
         | Some (first :: (_ :: _ as rest)) ->
           (match Map.find env.modules first with
            | Some { sig_ = Some mod_sig; _ } ->
              find_module_type_in_compiled_sig mod_sig rest
            | Some { sig_ = None; _ } | None -> None)
         | Some ([] | [ _ ]) | None -> None)
      | Root _ | Resolved _ | Resolved_module _ -> None
    in
    (match in_env with
     | Some compiled -> instantiate compiled
     | None ->
       (match Module_scope.find_module_type scope path ~loc with
        | Error error ->
          let w = report error in
          dropped ~witness:w ()
        | Ok (canon_name, def_mty, def_scope) ->
          Program_env.use_seals program (Module_type canon_name);
          if Program_env.is_compiling_module_type program canon_name
          then (
            let w =
              report
                (Typecheck_error.create
                   ~loc
                   (Module_type_cycle (Canonical_name.to_string canon_name)))
            in
            dropped ~witness:w ())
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
                  ~scope:def_scope
                  def_mty
            in
            instantiate compiled)))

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
    match Module_scope.find_module_ordered scope target.txt ~loc:target.loc with
    | Ok (real_mod, views) ->
      Ok
        { Env.path = Module_scope.path real_mod
        ; sig_ = None
        ; real = Some real_mod
        ; views
        }
    | Error error -> Error (report error)
  in
  let resolve_from_env first more =
    match Map.find env.modules first with
    | None -> resolve_in_scope ()
    | Some entry ->
      (match more with
       | [] -> Ok entry
       | _ ->
         (match entry.sig_, entry.real with
          | Some mod_sig, _ ->
            (match descend_compiled_sig mod_sig more with
             | Some sub_sig ->
               Ok
                 { Env.path =
                     Module_path.append entry.path (names_segments more)
                 ; sig_ = Some sub_sig
                 ; real = None
                 ; views = []
                 }
             | None ->
               Error
                 (report
                    (Typecheck_error.create
                       ~loc:target.loc
                       (Unbound_module target.txt))))
          | None, Some real_mod ->
            (match descend_real_module ~viewpoint real_mod more with
             | Some sub ->
               Ok
                 { Env.path = Module_scope.path sub
                 ; sig_ = None
                 ; real = Some sub
                 ; views = entry.views
                 }
             | None ->
               Error
                 (report
                    (Typecheck_error.create
                       ~loc:target.loc
                       (Unbound_module target.txt))))
          | None, None ->
            Ok
              { Env.path = Module_path.append entry.path (names_segments more)
              ; sig_ = None
              ; real = None
              ; views = entry.views
              }))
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
       Ok { Env.path; sig_ = None; real = Some real_mod; views = [] }
     | None -> Ok { Env.path; sig_ = None; real = None; views = [] })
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
        | Path (Name first :: _) when Map.mem env.modules first -> true
        | Path segs | Root segs ->
          List.exists segs ~f:(function
            | Path.Segment.Apply (f, args) ->
              (match p with
               | Path (Apply _ :: _) when Map.mem env.modules f -> true
               | _ -> List.exists args ~f:path_mentions_env)
            | Name _ | Struct_arg _ -> false)
        | Resolved _ | Resolved_module _ -> false
      in
      if not (path_mentions_env path)
      then `Not_sig_local
      else (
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
            | Path [ Name f ] when Map.mem env.modules f ->
              let entry = Map.find_exn env.modules f in
              Ok (`Compiled (entry.path, entry.sig_))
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
                (match functor_kind with
                 | `Compiled
                     ( fpath
                     , Some (Compiled_sig.Functor { params; result; witness })
                     ) ->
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
                         ~f:(fun acc param arg ->
                           (match arg.sig_ with
                            | Some arg_sig ->
                              (match
                                 match_compiled_sig
                                   fresh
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
                       instantiate_top_self
                         fresh
                         subst_result
                         ~target:applied_path
                     in
                     register_compiled_types program.type_env scope subst_result;
                     match !failed with
                     | Some w -> `Error w
                     | None ->
                       (match Path.names rest_segs with
                        | None -> `Not_sig_local
                        | Some rest_names ->
                          (match
                             descend_compiled_sig subst_result rest_names
                           with
                           | Some sub_sig ->
                             `Resolved
                               { Env.path =
                                   Module_path.append
                                     applied_path
                                     (names_segments rest_names)
                               ; sig_ = Some sub_sig
                               ; real = None
                               ; views = []
                               }
                           | None ->
                             `Error
                               (report
                                  (Typecheck_error.create
                                     ~loc
                                     (Unbound_module path))))))
                 | `Compiled (_, _) ->
                   `Error
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Not_a_functor functor_name)))
                 | `Real real_functor ->
                   let fpath = Module_scope.path real_functor in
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
                        (* Compile each parameter signature in [def_scope] and
                           check each signature-local argument against it. *)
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
                                    Error_sink.Reported.assume Signature_check)
                                  pmty
                              in
                              (match arg.sig_ with
                               | Some arg_sig ->
                                 (match
                                    match_compiled_sig
                                      fresh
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
                                instantiate_top_self fresh psig ~target:arg.path
                              in
                              Env.add_module
                                penv
                                pname.txt
                                { path = arg.path
                                ; sig_ = Some psig_subst
                                ; real = arg.real
                                ; views = arg.views
                                })
                        in
                        match !failed with
                        | Some w -> `Error w
                        | None ->
                          (* Build a compiled view of [real_functor]'s result
                             types substituted with [param -> arg] and
                             [fpath -> applied_path]. *)
                          let substitution =
                            (fpath, applied_path)
                            :: List.map2_exn
                                 raw_params
                                 args
                                 ~f:(fun (pname, _) arg ->
                                   ( Module_path.child fpath (Name pname.txt)
                                   , arg.path ))
                          in
                          let rec build_result_sig
                            (real_mod : Module_scope.t)
                            ~cur_path
                            =
                            let items =
                              List.filter_map
                                (Module_scope.declarations real_mod)
                                ~f:(fun toplevel ->
                                  match
                                    (fst (Toplevel.unattributed toplevel)).txt
                                  with
                                  | Type d ->
                                    let real_cn =
                                      Module_scope.canonical_name
                                        real_mod
                                        d.name.txt
                                    in
                                    (match
                                       Type_env.check program.type_env real_cn
                                     with
                                     | Ok checked ->
                                       let decl =
                                         Compiled_sig.substitute_paths_type_decl
                                           fresh
                                           substitution
                                           checked
                                       in
                                       let decl =
                                         if Module_scope.Type_visibility.equal
                                              (Module_scope.type_visibility
                                                 viewpoint
                                                 real_cn)
                                              Abstract
                                         then { decl with kind = Abstract }
                                         else decl
                                       in
                                       Some
                                         (Compiled_sig.Item.Type
                                            { decl; loc = d.name.loc })
                                     | Error _ -> None)
                                  | Module (sub, _) | Sealed_module (sub, _, _)
                                    ->
                                    if List.exists raw_params ~f:(fun (p, _) ->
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
                                           }))
                                  | _ -> None)
                            in
                            Compiled_sig.Sig
                              { self = cur_path
                              ; items
                              ; dropped = false
                              ; witness = None
                              }
                          in
                          let result_sig =
                            build_result_sig real_functor ~cur_path:applied_path
                          in
                          register_compiled_types
                            program.type_env
                            scope
                            result_sig;
                          (match Path.names rest_segs with
                           | None -> `Not_sig_local
                           | Some rest_names ->
                             (match
                                descend_compiled_sig result_sig rest_names
                              with
                              | Some sub_sig ->
                                `Resolved
                                  { Env.path =
                                      Module_path.append
                                        applied_path
                                        (names_segments rest_names)
                                  ; sig_ = Some sub_sig
                                  ; real = None
                                  ; views = []
                                  }
                              | None ->
                                `Error
                                  (report
                                     (Typecheck_error.create
                                        ~loc
                                        (Unbound_module path))))))))))))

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
  let resolved cn =
    Env.record_written env cn path.txt;
    { path with txt = Decl_path.resolved cn }
  in
  let resolved_with_views cn views =
    Env.record_written env cn path.txt;
    { path with txt = Decl_path.Resolved { name = cn; views } }
  in
  let resolve_in_scope () =
    match
      Module_scope.find_type_ordered
        scope
        path.txt
        ~loc:path.loc
        ~unbound:(fun p -> Typecheck_error.Kind.Unbound_type p)
    with
    | Ok cn -> resolved cn
    | Error err ->
      ignore (report err : Error_sink.Reported.t);
      raise Unresolved_path
  in
  let resolve_segments ~is_root (segments : Path.Segment.t list) =
    match List.rev segments with
    | Name ty_name :: (_ :: _ as rev_mod_segs) ->
      let mod_segs = List.rev rev_mod_segs in
      let mod_path =
        if is_root then Decl_path.Root mod_segs else Decl_path.Path mod_segs
      in
      let first_failed =
        (not is_root)
        &&
        match mod_segs with
        | Name first :: _ -> Set.mem env.failed_modules first
        | _ -> false
      in
      let first_in_env =
        (not is_root)
        &&
        match mod_segs with
        | Name first :: _ -> Map.mem env.modules first
        | _ -> false
      in
      if first_failed then raise Unresolved_path;
      let has_apply =
        List.exists mod_segs ~f:(function
          | Path.Segment.Apply _ -> true
          | Name _ | Struct_arg _ -> false)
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
        | `Error _ -> raise Unresolved_path
        | `Resolved entry ->
          let cn = Canonical_name.create entry.path ty_name in
          (match entry.sig_ with
           | Some sub_sig ->
             (match
                find_type_in_compiled_sig sub_sig ~prefix:[] ~name:ty_name
              with
              | Some (found_cn, _, _) -> resolved found_cn
              | None ->
                ignore
                  (report
                     (Typecheck_error.create
                        ~loc:path.loc
                        (Unbound_type path.txt))
                   : Error_sink.Reported.t);
                raise Unresolved_path)
           | None -> resolved_with_views cn entry.views))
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
        | Error _ -> raise Unresolved_path
        | Ok entry ->
          (match entry.sig_, entry.real with
           | Some sub_sig, _ ->
             (match
                find_type_in_compiled_sig sub_sig ~prefix:[] ~name:ty_name
              with
              | Some (found_cn, _, _) -> resolved found_cn
              | None ->
                ignore
                  (report
                     (Typecheck_error.create
                        ~loc:path.loc
                        (Unbound_type path.txt))
                   : Error_sink.Reported.t);
                raise Unresolved_path)
           | None, Some real_mod ->
             (match
                Module_scope.type_in_module ~viewpoint ~target:real_mod ty_name
              with
              | Some (cn, _) -> resolved_with_views cn entry.views
              | None ->
                ignore
                  (report
                     (Typecheck_error.create
                        ~loc:path.loc
                        (Unbound_type path.txt))
                   : Error_sink.Reported.t);
                raise Unresolved_path)
           | None, None ->
             resolved_with_views
               (Canonical_name.create entry.path ty_name)
               entry.views))
      else resolve_in_scope ()
    | _ -> resolve_in_scope ()
  in
  match path.txt with
  | Resolved { name = cn; views = [] }
    when (not (List.is_empty env.legacy_remaps))
         && Option.is_none (Module_scope.at_path scope cn.module_) ->
    let best =
      List.filter_map env.legacy_remaps ~f:(fun (legacy, self_path) ->
        Module_path.chop_prefix cn.module_ ~prefix:legacy
        |> Option.map ~f:(fun rest ->
          ( List.length legacy.segments
          , Canonical_name.create (Module_path.append self_path rest) cn.name )))
      |> List.max_elt ~compare:(Comparable.lift Int.compare ~f:fst)
    in
    (match best with
     | Some (_, remapped) -> resolved remapped
     | None -> path)
  | Resolved _ | Resolved_module _ -> path
  | Path [ Name name ] when Map.mem env.types name ->
    resolved (Map.find_exn env.types name)
  | Path segments -> resolve_segments ~is_root:false segments
  | Root segments -> resolve_segments ~is_root:true segments

and apply_constraint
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
    (match Type_decl_check.error ~type_name:name with_decl with
     | Some err ->
       ignore (report err : Error_sink.Reported.t);
       sig_
     | None ->
       (match
          map_decl_paths
            with_decl
            ~f:(resolve_type_path fresh program ~scope ~viewpoint ~env ~report)
        with
        | exception Unresolved_path -> sig_
        | resolved_decl ->
          let _tmp_id, tmp_self = fresh_self program in
          let tmp_cn = Canonical_name.create tmp_self name in
          Type_env.declare_sig
            ~report
            program.type_env
            scope
            tmp_cn
            resolved_decl;
          (match Type_env.check program.type_env tmp_cn with
           | Error _ -> sig_
           | Ok { params; kind = Alias rhs; _ } ->
             let module_path = List.map modules ~f:(fun m -> m.txt) in
             (match
                Compiled_sig.apply_with_type
                  fresh
                  ~module_path
                  ~name
                  ~params
                  ~rhs
                  ~loc
                  sig_
              with
              | Error msg -> invalid msg
              | Ok (updated, cn) ->
                if Module_path.mentions_self cn.module_
                then
                  Type_env.declare_compiled
                    program.type_env
                    scope
                    cn
                    { name; params; kind = Alias rhs };
                updated)
           | Ok _ -> invalid "Expected a type alias in with-type constraint")))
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
         match target_entry.sig_, target_entry.real with
         | Some target_sig, _ ->
           descend_sig_or_real ~scope ~viewpoint ~env target_sig prefix
         | None, Some real_mod ->
           descend_real_module ~viewpoint real_mod prefix
           |> Option.map ~f:(fun m -> `Real m)
         | None, None ->
           Some
             (`Path
               (Module_path.append target_entry.path (names_segments prefix)))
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
         match descend_target prefix with
         | None -> `Missing
         | Some (`Sig sub_sig) ->
           (match
              find_type_in_compiled_sig sub_sig ~prefix:[] ~name:decl.name
            with
            | None -> `Missing
            | Some (tcn, tdecl, tloc) ->
              if Compiled_sig.same_param_kinds decl.params tdecl.params
              then `Found (con_with_abbr tcn decl.params)
              else `Mismatch tloc)
         | Some (`Real sub_mod) ->
           (match
              Module_scope.type_in_module ~viewpoint ~target:sub_mod decl.name
            with
            | None -> `Missing
            | Some (tcn, tloc) ->
              (match Type_env.check program.type_env tcn with
               | Error _ -> `Mismatch tloc
               | Ok tdecl ->
                 if Compiled_sig.same_param_kinds decl.params tdecl.params
                 then `Found (con_with_abbr tcn decl.params)
                 else `Mismatch tloc))
         | Some (`Path sub_path) ->
           let tcn = Canonical_name.create sub_path decl.name in
           `Found (con_with_abbr tcn decl.params)
       in
       let check_manifest ~prefix ~(decl : Signature.Type_decl.t) ~loc:_ =
         let strengthen tcn (tdecl : Signature.Type_decl.t) =
           let kind =
             if Module_scope.Type_visibility.equal
                  (Module_scope.type_visibility viewpoint tcn)
                  Abstract
             then Signature.Type_decl.Kind.Abstract
             else tdecl.kind
           in
           match kind with
           | Abstract ->
             { tdecl with kind = Alias (Type.TCon (tcn, tdecl.params)) }
           | Alias _ | Variant _ | Record _ -> { tdecl with kind }
         in
         match descend_target prefix with
         | None -> ()
         | Some (`Sig sub_sig) ->
           (match
              find_type_in_compiled_sig sub_sig ~prefix:[] ~name:decl.name
            with
            | None ->
              ignore
                (report
                   (Typecheck_error.create
                      ~loc
                      (Signature_missing { kind = "type"; name = decl.name }))
                 : Error_sink.Reported.t)
            | Some (tcn, tdecl, defined_at) ->
              let tdecl = strengthen tcn tdecl in
              if not (type_decls_compatible tdecl decl)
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
              (match Type_env.check program.type_env tcn with
               | Error _ -> ()
               | Ok tdecl ->
                 let tdecl = strengthen tcn tdecl in
                 if not (type_decls_compatible tdecl decl)
                 then
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Signature_type_mismatch
                              { name = decl.name; defined_at }))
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
  let witness = ref None in
  let dropped = ref false in
  let note_witness w = if Option.is_none !witness then witness := Some w in
  let report_here err =
    let err = clean_self_error ~env ~self ~display_path err in
    let w = report err in
    note_witness w;
    w
  in
  let declared =
    ref
      (Set.fold
         param_names
         ~init:Item_namespace.Name.Set.empty
         ~f:(fun acc name -> Set.add acc (Module, name)))
  in
  let accept_name ~loc (name : Item_namespace.Name.t) =
    match name with
    | Value, _ -> true
    | _ when Set.mem !declared name ->
      ignore
        (report_here
           (Typecheck_error.create ~loc (Duplicate_signature_item name))
         : Error_sink.Reported.t);
      false
    | _ ->
      declared := Set.add !declared name;
      true
  in
  (* Step 1: Expand [Include]s in order, keeping track of preceding items so
     each [Include] sees what came before it, and checking duplicate names. *)
  let before = ref env in
  let add_compiled_to_env (e : Env.t) (item : Compiled_sig.Item.t) : Env.t =
    match item with
    | Type { decl; _ } ->
      Env.add_type e decl.name (Canonical_name.create self decl.name)
    | Module { name; sig_; _ } ->
      Env.add_module
        e
        name
        { path = Module_path.child self (Name name)
        ; sig_ = Some sig_
        ; real = None
        ; views = []
        }
    | Module_alias { name; target; views; _ } ->
      Env.add_module e name { path = target; sig_ = None; real = None; views }
    | Module_type { name; sig_; _ } -> Env.add_module_type e name sig_
    | Val _ | Exception _ -> e
  in
  let has_include =
    List.exists raw_items ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Include _ -> true
      | _ -> false)
  in
  let flat_entries =
    List.concat_map raw_items ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Include inc_mty ->
        let compiled_inc =
          elaborate_mty
            ?legacy_self
            fresh
            program
            ~scope
            ~viewpoint
            ~self
            ~env:!before
            ~report:report_here
            inc_mty
        in
        Option.iter (Compiled_sig.witness compiled_inc) ~f:note_witness;
        if Compiled_sig.is_dropped compiled_inc then dropped := true;
        (match compiled_inc with
         | Functor _ ->
           ignore
             (report_here
                (Typecheck_error.create
                   ~loc:inc_mty.loc
                   (Invalid_constraint "A functor type is not a signature"))
              : Error_sink.Reported.t);
           dropped := true;
           []
         | Sig { items = inc_items; _ } ->
           register_compiled_types program.type_env scope compiled_inc;
           List.filter_map inc_items ~f:(fun ci ->
             let dname = declared_name_of_compiled ci in
             if accept_name ~loc:item.loc dname
             then (
               before := add_compiled_to_env !before ci;
               Some (`Compiled ci))
             else None))
      | _ ->
        let ok =
          match Stag_syntax.Interface.declared_name item with
          | None -> true
          | Some dname -> accept_name ~loc:item.loc dname
        in
        if not ok
        then []
        else (
          (* Update [before] lightly for any following [Include] before full
             elaboration. *)
          if has_include
          then (
            match item.txt with
            | Type decl ->
              before
              := Env.add_type
                   !before
                   decl.name.txt
                   (Canonical_name.create self decl.name.txt)
            | Module (name, sub_mty) ->
              let sub_self = Module_path.child self (Name name.txt) in
              let sub_legacy =
                Option.map legacy_self ~f:(fun ls ->
                  Module_path.child ls (Name name.txt))
              in
              let sub_sig =
                elaborate_mty
                  ?legacy_self:sub_legacy
                  fresh
                  program
                  ~scope
                  ~viewpoint
                  ~self:sub_self
                  ~env:!before
                  ~report:(fun err ->
                    Typecheck_error.explained_by Signature_check err;
                    Error_sink.Reported.assume Signature_check)
                  sub_mty
              in
              before
              := Env.add_module
                   !before
                   name.txt
                   { path = sub_self
                   ; sig_ = Some sub_sig
                   ; real = None
                   ; views = []
                   }
            | Module_alias (name, target) ->
              (match
                 resolve_module_entry
                   fresh
                   program
                   ~scope
                   ~viewpoint
                   ~env:!before
                   ~loc:target.loc
                   ~report:(fun err ->
                     Typecheck_error.explained_by Signature_check err;
                     Error_sink.Reported.assume Signature_check)
                   target
               with
               | Ok entry -> before := Env.add_module !before name.txt entry
               | Error _ -> before := Env.remove_module !before name.txt)
            | Module_type (name, sub_mty) ->
              let _sub_id, sub_self = fresh_self program in
              let sub_legacy =
                Option.map legacy_self ~f:(fun ls ->
                  Module_path.child ls (Name name.txt))
              in
              let sub_sig =
                elaborate_mty
                  ?legacy_self:sub_legacy
                  fresh
                  program
                  ~scope
                  ~viewpoint
                  ~self:sub_self
                  ~env:!before
                  ~report:(fun err ->
                    Typecheck_error.explained_by Signature_check err;
                    Error_sink.Reported.assume Signature_check)
                  sub_mty
              in
              before := Env.add_module_type !before name.txt sub_sig
            | Val _ | Exception _ | Include _ -> ());
          [ `Written item ]))
  in
  (* Keep only the last [val] of each name, as in OCaml. *)
  let flat_entries =
    let seen_vals = String.Hash_set.create () in
    List.rev flat_entries
    |> List.filter ~f:(function
      | `Compiled (Compiled_sig.Item.Val { name; _ })
      | `Written { txt = Val { name = { txt = name; _ }; _ }; _ } ->
        Hash_set.strict_add seen_vals name |> Hash_set.Ok_or_duplicate.is_ok
      | `Compiled _ | `Written _ -> true)
    |> List.rev
  in
  (* Step 2: Pre-register all types declared in this signature so mutual
     recursion between types works, and nested modules/vals see all local types. *)
  let all_types_env =
    List.fold flat_entries ~init:env ~f:(fun acc -> function
      | `Compiled (Compiled_sig.Item.Type { decl; _ }) ->
        Env.add_type acc decl.name (Canonical_name.create self decl.name)
      | `Written { txt = Type decl; _ } ->
        Env.add_type
          acc
          decl.name.txt
          (Canonical_name.create self decl.name.txt)
      | `Compiled _ | `Written _ -> acc)
  in
  let display_member_name member =
    match display_path with
    | Some dp -> Module_path.to_string (Module_path.child dp (Name member))
    | None -> member
  in
  (* Detect mutual module-alias cycles within the same signature (e.g.
     [module M = N; module N = M]), matching [Module_scope]'s cycle reporting. *)
  let written_aliases =
    List.filter_map flat_entries ~f:(function
      | `Written { txt = Module_alias (name, target); _ } ->
        Some (name.txt, target)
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
          | Some { txt = Path (Name next :: _); _ }
            when List.Assoc.mem written_aliases next ~equal:String.equal ->
            dfs next
          | _ -> false
        in
        Hashtbl.set state ~key:name ~data:`Done;
        if in_cycle then Hash_set.add cyclic_aliases name;
        in_cycle
    in
    List.iter written_aliases ~f:(fun (name, target) ->
      if dfs name && Option.is_none !cyclic_alias_first
      then (
        let w =
          report_here
            (Typecheck_error.create
               ~loc:target.loc
               (Module_alias_cycle (display_member_name name)))
        in
        cyclic_alias_first := Some w;
        dropped := true))
  in
  (* Resolve local module paths in declaration order for type pre-declaration. *)
  let type_decl_valid = String.Table.create () in
  let () =
    let pre_env = ref all_types_env in
    List.iter flat_entries ~f:(function
      | `Compiled (Compiled_sig.Item.Type { decl; _ }) ->
        let cn = Canonical_name.create self decl.name in
        if Module_path.mentions_self self
        then Type_env.declare_compiled program.type_env scope cn decl
      | `Compiled (Module { name; sig_; _ }) ->
        pre_env
        := Env.add_module
             !pre_env
             name
             { path = Module_path.child self (Name name)
             ; sig_ = Some sig_
             ; real = None
             ; views = []
             }
      | `Compiled (Module_alias { name; target; views; _ }) ->
        pre_env
        := Env.add_module
             !pre_env
             name
             { path = target; sig_ = None; real = None; views }
      | `Compiled (Module_type { name; sig_; _ }) ->
        pre_env := Env.add_module_type !pre_env name sig_
      | `Compiled (Val _ | Exception _) -> ()
      | `Written ({ txt = Type decl; loc } : Module_type.Item.t) ->
        let cn = Canonical_name.create self decl.name.txt in
        let declare_failed failed =
          if Module_path.mentions_self self
          then
            Type_env.declare_sig
              ~report:report_here
              ~failed
              program.type_env
              scope
              cn
              { decl with kind = Malformed decl.kind };
          dropped := true;
          Hashtbl.set type_decl_valid ~key:decl.name.txt ~data:false
        in
        (match decl.kind with
         | Splice _ ->
           let w =
             report_here (Typecheck_error.create ~loc Splice_in_signature)
           in
           declare_failed w
         | Malformed _ ->
           declare_failed (Error_sink.Reported.assume Syntax_error)
         | _ ->
           (match
              Type_decl_check.error
                ~type_name:(display_member_name decl.name.txt)
                decl
            with
            | Some err ->
              let w = report_here err in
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
                        ~report:report_here)
               with
               | exception Unresolved_path ->
                 let w =
                   Option.value
                     !witness
                     ~default:(Error_sink.Reported.assume Signature_check)
                 in
                 declare_failed w
               | resolved_decl ->
                 if Module_path.mentions_self self
                 then
                   Type_env.declare_sig
                     ~report:report_here
                     program.type_env
                     scope
                     cn
                     resolved_decl;
                 Hashtbl.set type_decl_valid ~key:decl.name.txt ~data:true)))
      | `Written { txt = Module (name, _); _ } ->
        pre_env
        := Env.add_module
             !pre_env
             name.txt
             { path = Module_path.child self (Name name.txt)
             ; sig_ = None
             ; real = None
             ; views = []
             }
      | `Written { txt = Module_alias (name, target); _ } ->
        if Hash_set.mem cyclic_aliases name.txt
        then pre_env := Env.fail_module !pre_env name.txt
        else (
          match
            resolve_module_entry
              fresh
              program
              ~scope
              ~viewpoint
              ~env:!pre_env
              ~loc:target.loc
              ~report:(fun err ->
                Typecheck_error.explained_by Signature_check err;
                Error_sink.Reported.assume Signature_check)
              target
          with
          | Ok entry -> pre_env := Env.add_module !pre_env name.txt entry
          | Error _ -> pre_env := Env.fail_module !pre_env name.txt)
      | `Written _ -> ())
  in
  (* Step 3: Elaborate all items in order with [ordered] env (all local types,
     plus modules/aliases/module_types declared before this item). *)
  let ordered = ref all_types_env in
  let items =
    List.filter_map flat_entries ~f:(function
      | `Compiled item ->
        ordered := add_compiled_to_env !ordered item;
        Some item
      | `Written (item : Module_type.Item.t) ->
        (match item.txt with
         | Type decl ->
           if not
                (Hashtbl.find type_decl_valid decl.name.txt
                 |> Option.value ~default:false)
           then None
           else (
             let cn = Canonical_name.create self decl.name.txt in
             match Type_env.check program.type_env cn with
             | Ok checked ->
               Some (Compiled_sig.Item.Type { decl = checked; loc = item.loc })
             | Error err ->
               Option.iter (Typecheck_error.reported err) ~f:note_witness;
               dropped := true;
               None)
         | Val { name; mut_; ty } ->
           (match ty.txt with
            | Modality (_, { txt = Var _ | Var_at _ | Meet_vars _; loc }) ->
              ignore
                (report_here
                   (Typecheck_error.create
                      ~loc
                      (Invalid_mode
                         "a signature item's modality can't be a variable"))
                 : Error_sink.Reported.t);
              dropped := true;
              None
            | _ ->
              let sig_val = Sig_val.create ~mut_ ty in
              (match
                 Module_scope.map_type_paths
                   sig_val.ty
                   ~f:
                     (resolve_type_path
                        fresh
                        program
                        ~scope
                        ~viewpoint
                        ~env:!ordered
                        ~report:report_here)
               with
               | exception Unresolved_path ->
                 dropped := true;
                 None
               | resolved_ty ->
                 let vars =
                   Type_env.Annotation_vars.create
                     ~signature:true
                     program.type_env
                     ~rank:1
                 in
                 (match
                    Type_env.elaborate_viewed
                      program.type_env
                      scope
                      vars
                      resolved_ty
                      ~viewpoint
                  with
                  | Ok (scheme, _) ->
                    Scheme.generalize fresh ~rank:0 [ scheme ];
                    Some
                      (Compiled_sig.Item.Val
                         { name = name.txt
                         ; mut_ = sig_val.mut_
                         ; scheme
                         ; stage = Sig_val.stage sig_val
                         ; provenance = Sig_val.provenance sig_val
                         ; access = Sig_val.access sig_val
                         ; loc = item.loc
                         })
                  | Error err ->
                    ignore (report_here err : Error_sink.Reported.t);
                    dropped := true;
                    None)))
         | Exception (name, args) ->
           (match
              List.map
                args
                ~f:
                  (Module_scope.map_type_paths
                     ~f:
                       (resolve_type_path
                          fresh
                          program
                          ~scope
                          ~viewpoint
                          ~env:!ordered
                          ~report:report_here))
            with
            | exception Unresolved_path ->
              dropped := true;
              None
            | resolved_args ->
              let elaborated =
                List.fold_result resolved_args ~init:[] ~f:(fun acc arg ->
                  let%map.Result ty =
                    Type_env.elaborate_viewed_declared
                      program.type_env
                      scope
                      arg
                      ~viewpoint
                  in
                  ty :: acc)
              in
              (match elaborated with
               | Error err ->
                 ignore (report_here err : Error_sink.Reported.t);
                 dropped := true;
                 None
               | Ok rev_args ->
                 let args = List.rev rev_args in
                 Some
                   (Compiled_sig.Item.Exception
                      { ctor =
                          { name = name.txt
                          ; args
                          ; modalities =
                              List.map args ~f:(fun _ -> Member_modality.Id)
                          }
                      ; loc = item.loc
                      })))
         | Module (name, sub_mty) ->
           let sub_self = Module_path.child self (Name name.txt) in
           let sub_legacy =
             Option.map legacy_self ~f:(fun ls ->
               Module_path.child ls (Name name.txt))
           in
           let sub_display =
             Option.map display_path ~f:(fun dp ->
               Module_path.child dp (Name name.txt))
           in
           let sub_sig =
             elaborate_mty
               ?legacy_self:sub_legacy
               ?display_path:sub_display
               fresh
               program
               ~scope
               ~viewpoint
               ~self:sub_self
               ~env:!ordered
               ~report:report_here
               sub_mty
           in
           Option.iter (Compiled_sig.witness sub_sig) ~f:note_witness;
           register_compiled_types program.type_env scope sub_sig;
           ordered
           := Env.add_module
                !ordered
                name.txt
                { path = sub_self
                ; sig_ = Some sub_sig
                ; real = None
                ; views = []
                };
           Some
             (Compiled_sig.Item.Module
                { name = name.txt; sig_ = sub_sig; loc = item.loc })
         | Module_alias (name, target) ->
           if Hash_set.mem cyclic_aliases name.txt
           then (
             ordered := Env.fail_module !ordered name.txt;
             dropped := true;
             None)
           else (
             match
               resolve_module_entry
                 fresh
                 program
                 ~scope
                 ~viewpoint
                 ~env:!ordered
                 ~loc:target.loc
                 ~report:report_here
                 target
             with
             | Error _ ->
               ordered := Env.fail_module !ordered name.txt;
               dropped := true;
               None
             | Ok entry ->
               ordered := Env.add_module !ordered name.txt entry;
               Some
                 (Compiled_sig.Item.Module_alias
                    { name = name.txt
                    ; target = entry.path
                    ; views = entry.views
                    ; loc = item.loc
                    }))
         | Module_type (name, sub_mty) ->
           let _sub_id, sub_self = fresh_self program in
           let sub_legacy =
             Option.map legacy_self ~f:(fun ls ->
               Module_path.child ls (Name name.txt))
           in
           let sub_display =
             Option.map display_path ~f:(fun dp ->
               Module_path.child dp (Name name.txt))
           in
           let sub_sig =
             elaborate_mty
               ?legacy_self:sub_legacy
               ?display_path:sub_display
               fresh
               program
               ~scope
               ~viewpoint
               ~self:sub_self
               ~env:!ordered
               ~report:report_here
               sub_mty
           in
           Option.iter (Compiled_sig.witness sub_sig) ~f:note_witness;
           ordered := Env.add_module_type !ordered name.txt sub_sig;
           Some
             (Compiled_sig.Item.Module_type
                { name = name.txt; sig_ = sub_sig; loc = item.loc })
         | Include _ -> assert false))
  in
  Compiled_sig.Sig { self; items; dropped = !dropped; witness = !witness }

and compile_named
  fresh
  (program : Program_env.t)
  ~name
  ~scope
  (mty : Module_type.t)
  : Compiled_sig.t
  =
  match Program_env.find_compiled_module_type program name with
  | Some cached -> cached
  | None ->
    let compiled =
      Program_env.with_compiling_module_type program name ~f:(fun () ->
        let _id, self = fresh_self program in
        let display_path = Canonical_name.path name in
        let report error =
          Program_env.report program (Module_scope.within scope error)
        in
        elaborate_mty
          ~legacy_self:display_path
          ~display_path
          fresh
          program
          ~scope
          ~viewpoint:scope
          ~self
          ~env:(Env.empty ())
          ~report
          mty)
    in
    Program_env.set_compiled_module_type program name compiled;
    compiled
;;

let elaborate ?viewpoint ?report fresh (program : Program_env.t) scope mty =
  let viewpoint = Option.value viewpoint ~default:scope in
  let report =
    Option.value report ~default:(fun error ->
      Program_env.report program (Module_scope.within scope error))
  in
  let _id, self = fresh_self program in
  elaborate_mty
    fresh
    program
    ~scope
    ~viewpoint
    ~self
    ~env:(Env.empty ())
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
