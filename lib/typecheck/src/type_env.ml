open! Import
open Syntax
module Value_layout = Stag_types.Value_layout
module Abstract_layout = Stag_types.Abstract_layout

module Constructor = struct
  type t =
    { name : Canonical_name.t
    ; type_name : Canonical_name.t
    ; index : int
    ; args : Type.ty list
    ; result : Type.ty
    ; modalities : Member_modality.t list
    }
  [@@deriving sexp_of]
end

module Field = struct
  type t =
    { record_type : Typed.Record_type.t
    ; record : Type.ty
    ; index : int
    ; ty : Type.ty
    ; modality : Member_modality.t
    }
  [@@deriving sexp_of]

  let name t = t.record_type.fields.(t.index)
end

module Viewed_key = struct
  module T = struct
    type t =
      { decl : Canonical_name.t
      ; viewpoint : Module_path.t
      }
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Pending_layouts = struct
  (** Of a type a splice is computing: whether it has pointers whatever its
      arguments, and for each argument of a type or row, whether one with
      pointers gives it pointers. *)
  type t =
    { whole : Mode.Layout.t
    ; args : Mode.Layout.t option list
    }
end

module Implicit_instance = struct
  type t =
    { owner : Module_path.t
    ; tys : Type.ty Canonical_name.Map.t
    ; modes : Mode.Var.t Int.Map.t
    }
end

module Local_lookup = struct
  module Result = struct
    type 'a t =
      | Found of 'a
      | Shadowed
      | Not_found
  end

  module Module = struct
    type t =
      { path : Module_path.t
      ; real_scope : Module_scope.t option
      ; find_submodule : string -> t option
      ; find_type : string -> Canonical_name.t option
      }
  end

  type t =
    { find_type : Syntax.Decl_path.t -> Canonical_name.t Result.t
    ; find_module_type : Syntax.Decl_path.t -> Compiled_sig.t Result.t
    ; find_module : Syntax.Decl_path.t -> Module.t Result.t
    ; implicit_instance : Implicit_instance.t option
    }

  let empty =
    { find_type = (fun _ -> Not_found)
    ; find_module_type = (fun _ -> Not_found)
    ; find_module = (fun _ -> Not_found)
    ; implicit_instance = None
    }
  ;;
end

module Decl = struct
  module Prepared = struct
    type t =
      { kind : Signature.Type_decl.Kind.t
      ; reflected : Reflected_decl.Kind.t option
      }
  end

  module State = struct
    type t =
      | Unchecked
      | Prepared of Prepared.t
      | Checking_prepare of { reentered : bool }
      | Checking_own_layout of Prepared.t
      | Checking_seal_layout of
          { decl : Signature.Type_decl.t
          ; reflected : Reflected_decl.t option
          }
      | Checked of
          { decl : Signature.Type_decl.t
          ; reflected : Reflected_decl.t option
          }
      | Failed of Error_sink.Reported.t
  end

  type t =
    { mutable decl : Type_decl.t (* Its definition once computed, if spliced. *)
    ; name : Canonical_name.t
    ; module_ : Module_scope.t
    ; local_lookup : Local_lookup.t
    ; params : Type.arg list Lazy.t
    ; compiled : Signature.Type_decl.t option
    ; report_override : (Typecheck_error.t -> Error_sink.Reported.t) option
    ; mutable wrap_error : Typecheck_error.t -> Typecheck_error.t
    ; mutable used_while_defined : bool
    ; mutable pending_layouts : Pending_layouts.t option
    (** Asked for while its splice computes its definition, until it is known. *)
    ; mutable value_parameters : Int.Set.t option
    ; mutable state : State.t
    }

  let params t = force t.params

  let failed_witness t =
    match t.state with
    | Failed reported -> Some reported
    | Unchecked
    | Prepared _
    | Checking_prepare _
    | Checking_own_layout _
    | Checking_seal_layout _
    | Checked _ -> None
  ;;

  let param_map t ~params =
    List.zip_exn
      (List.map t.decl.params ~f:(fun param -> Type_decl.Param.name param.txt))
      params
    |> String.Map.of_alist_exn
  ;;
end

module Exception_decl = struct
  type t =
    { args : Type_expr.t list
    ; mutable failed : Error_sink.Reported.t option
    (** Malformed, or checking it reported an error. *)
    ; module_ : Module_scope.t
    ; wrap_error : Typecheck_error.t -> Typecheck_error.t
    ; mutable checked : Constructor.t option
    }
end

module Type_splice = struct
  module State = struct
    type t =
      | Evaluating
      | Evaluated of (Type_expr.t, Typecheck_error.t) Result.t
  end

  type t =
    { expr : Expr.t
    ; module_ : Module_path.t
        (* A functor's instances evaluate its body's splices anew. *)
    ; mutable state : State.t
    }
end

(* Whether what a [Link] reaches is pointer-free, if it reaches only the
   variables of its [Type.frontier]: then that and which of their layouts it
   depends on are the same until the frontier is, or a variable of it is
   generalized, or made unbound again. *)
module Attribute = struct
  type t = { within : 'a. Canonical_name.t -> (unit -> 'a) -> 'a }
end

(* The links cached while a scope runs, forgotten when it ends: they may refer
   to what the scope makes. *)
module Forgetting = struct
  type t =
    { mutable scopes : (unit -> unit) Stack.t list (** Innermost first. *) }

  let create () = { scopes = [] }

  let set t table ~key ~data =
    (match t.scopes with
     | [] -> ()
     | restores :: _ ->
       let old = Hashtbl.find table key in
       Stack.push restores (fun () ->
         match old with
         | Some old -> Hashtbl.set table ~key ~data:old
         | None -> Hashtbl.remove table key));
    Hashtbl.set table ~key ~data
  ;;
end

module Link_layout = struct
  type t =
    { target : Type.ty
    ; frontier : (Type.ty, Nothing.t) Type.Var.t list
    ; generic : bool list
    ; viewpoint : Module_path.t option
    ; pointer_free : bool
    ; depends_on : (Type.ty, Nothing.t) Type.Var.t list
    }

  let generic (frontier : (Type.ty, Nothing.t) Type.Var.t list) =
    List.map frontier ~f:(fun (var : _ Type.Var.t) ->
      match var.state with
      | Generic -> true
      | Unbound _ | Link _ -> false)
  ;;

  (* With undo, as the structure between [target] and [frontier] may be. *)
  let set table ~forgetting (var : (Type.ty, Nothing.t) Type.Var.t) t =
    let old = Hashtbl.find table var.id in
    Mode.Private.Undo.change
      ~undo:(fun () ->
        match old with
        | Some old -> Hashtbl.set table ~key:var.id ~data:old
        | None -> Hashtbl.remove table var.id)
      (fun () -> Forgetting.set forgetting table ~key:var.id ~data:t)
  ;;

  let find
    table
    (var : (Type.ty, Nothing.t) Type.Var.t)
    ~target
    ~frontier
    ~viewpoint
    =
    match Hashtbl.find table var.id with
    | Some t
      when phys_equal t.target target
           && List.equal phys_equal t.frontier frontier
           && List.equal Bool.equal t.generic (generic frontier)
           && Option.equal Module_path.equal t.viewpoint viewpoint -> Some t
    | Some _ | None -> None
  ;;
end

module Link_no_cell = struct
  type t =
    { target : Type.ty
    ; frontier : (Type.ty, Nothing.t) Type.Var.t list
    ; generic : bool list
    ; viewpoint : Module_path.t option
    ; no_cell : bool
    }

  let set table ~forgetting (var : (Type.ty, Nothing.t) Type.Var.t) t =
    let old = Hashtbl.find table var.id in
    Mode.Private.Undo.change
      ~undo:(fun () ->
        match old with
        | Some old -> Hashtbl.set table ~key:var.id ~data:old
        | None -> Hashtbl.remove table var.id)
      (fun () -> Forgetting.set forgetting table ~key:var.id ~data:t)
  ;;

  let find
    table
    (var : (Type.ty, Nothing.t) Type.Var.t)
    ~target
    ~frontier
    ~viewpoint
    =
    match Hashtbl.find table var.id with
    | Some t
      when phys_equal t.target target
           && List.equal phys_equal t.frontier frontier
           && List.equal Bool.equal t.generic (Link_layout.generic frontier)
           && Option.equal Module_path.equal t.viewpoint viewpoint ->
      Some t.no_cell
    | Some _ | None -> None
  ;;
end

module Enclosing_vars = struct
  type t =
    { elaborate :
        ?local_lookup:Local_lookup.t
        -> Module_scope.t
        -> viewpoint:Module_scope.t
        -> params:Type.arg String.Map.t
        -> Syntax.Type_expr.t
        -> (Type.ty, Typecheck_error.t) Result.t
    }
end

module Implicit_param = struct
  type t =
    | Ty of string * Canonical_name.t * Type.ty
    | Mode of string * Mode.Var.t
end

module Active_implicit_modes = struct
  type t = { by_id : Mode.Var.t Int.Map.t }

  let empty = { by_id = Int.Map.empty }

  let of_alist alist =
    List.fold alist ~init:empty ~f:(fun acc (mv, fresh_v) ->
      let by_id =
        if Map.mem acc.by_id (Mode.Var.id mv)
        then acc.by_id
        else Map.set acc.by_id ~key:(Mode.Var.id mv) ~data:fresh_v
      in
      { by_id })
  ;;
end

type t =
  { fresh : Fresh.t
  ; evaluate_splice :
      Module_scope.t
      -> Expr.t
      -> loc:Loc.t
      -> (Type_expr.t, Typecheck_error.t) Result.t
  ; type_splices : Type_splice.t list Loc.Table.t
      (* By location, then physically and by module: each splice is evaluated
         once per module it is in. *)
  ; types : Decl.t Canonical_name.Table.t
  ; exceptions : Exception_decl.t Canonical_name.Table.t
  ; constructors : Constructor.t Canonical_name.Table.t
  ; fields : Field.t Canonical_name.Table.t
  ; constructor_types : Canonical_name.t Canonical_name.Table.t
  ; field_types : Canonical_name.t Canonical_name.Table.t
  (** The type declaring each constructor and field, whose entry in
      [constructors] or [fields] is added once it is checked. *)
  ; declared_types : Loc.t Canonical_name.Table.t
  ; declared_members : Loc.t Canonical_name.Table.t
  (** Constructors and fields, whose names differ by case. *)
  ; references : Name_reference.t Loc.Table.t option
  ; pending_type_references :
      (Module_scope.t * Canonical_name.t * Loc.t) Queue.t option
  ; report : Typecheck_error.t -> Error_sink.Reported.t
  ; on_type_decl : name:Canonical_name.t -> decl:Signature.Type_decl.t -> unit
  ; ensured_types : Canonical_name.Hash_set.t
  ; unsized_abstracts : Canonical_name.Hash_set.t
  ; mutable has_unsized_seal : bool
  ; sized_params_cache : Int.Set.t Viewed_key.Table.t
  ; layouts : Var_layout.t Set_once.t
  (** Set by [create]: what a layout is depends on the types declared. *)
  ; link_layouts : Link_layout.t Int.Table.t
  (** Of [Link]s of type variables, by id. *)
  ; link_no_cell_strict : Link_no_cell.t Int.Table.t
  ; link_no_cell_optimistic : Link_no_cell.t Int.Table.t
  ; forgetting : Forgetting.t
  ; mutable viewpoint : Module_scope.t option
  (** Where types are seen from, if not where they are resolved: a sealed
      module's abstract types are opaque outside it. *)
  ; viewpoints : Module_scope.t Module_path.Table.t
  (** Known module scopes by path, for evaluating deferred layout and crossing
      demands at the viewpoint where they were created. *)
  ; viewed_kinds : Signature.Type_decl.Kind.t Viewed_key.Table.t
  (** Kinds of declarations as seen from outside a seal, by declaration and
      viewpoint. *)
  ; variances : Variance.t list Viewed_key.Table.t
  (** Variances of declarations, by declaration and viewpoint. *)
  ; mutable import : Module_path.t -> bool
  ; declare_on_demand : (unit -> unit) Module_path.Table.t
  ; declare_later : (unit -> unit) Canonical_name.Table.t
  (** What declares the types of a signature being elaborated, by its path. *)
  ; mutable found : (Canonical_name.t -> unit) option
  ; mutable attribute : Attribute.t
  ; mutable seal_lookup :
      viewpoint:Module_scope.t -> Module_scope.Seal.t -> Compiled_sig.t option
  ; mutable attach_sized_ty : (Type.ty, Nothing.t) Type.Var.t -> unit
  ; mutable attach_sized_row : (Type.row, Type.bound) Type.Var.t -> unit
  ; mutable require_sized : Type.ty -> (unit, Type.unification_error) Result.t
  ; mutable package_elaborate :
      module_:Module_scope.t
      -> viewpoint:Module_scope.t
      -> enclosing:Enclosing_vars.t option
      -> local_lookup:Local_lookup.t
      -> Syntax.Module_type.t
      -> loc:Loc.t
      -> (Type.package_sig, Typecheck_error.t) Result.t
  ; mutable implicit_sig_elaborate :
      module_:Module_scope.t
      -> viewpoint:Module_scope.t
      -> enclosing:Enclosing_vars.t option
      -> local_lookup:Local_lookup.t
      -> param_name:string
      -> Syntax.Module_type.t
      -> loc:Loc.t
      -> ( Type.Implicit_sig.t * Compiled_sig.t * Local_lookup.Module.t
           , Typecheck_error.t )
           Result.t
  ; implicit_type_params : Implicit_param.t list Module_path.Table.t
  ; active_implicit_modes : Active_implicit_modes.t Stack.t
  (** Adds what declares the name, if it is of a unit of the prelude not added
      yet: whether it added anything. *)
  }

let create_tables
  fresh
  ~record_references
  ~report
  ~evaluate_splice
  ~on_type_decl
  =
  { fresh
  ; evaluate_splice
  ; type_splices = Loc.Table.create ()
  ; report
  ; on_type_decl
  ; ensured_types = Canonical_name.Hash_set.create ()
  ; unsized_abstracts = Canonical_name.Hash_set.create ()
  ; has_unsized_seal = false
  ; sized_params_cache = Viewed_key.Table.create ()
  ; types = Canonical_name.Table.create ()
  ; exceptions = Canonical_name.Table.create ()
  ; constructors = Canonical_name.Table.create ()
  ; fields = Canonical_name.Table.create ()
  ; constructor_types = Canonical_name.Table.create ()
  ; field_types = Canonical_name.Table.create ()
  ; declared_types = Canonical_name.Table.create ()
  ; declared_members = Canonical_name.Table.create ()
  ; references = Option.some_if record_references (Loc.Table.create ())
  ; pending_type_references = Option.some_if record_references (Queue.create ())
  ; layouts = Set_once.create ()
  ; link_layouts = Int.Table.create ()
  ; link_no_cell_strict = Int.Table.create ()
  ; link_no_cell_optimistic = Int.Table.create ()
  ; forgetting = Forgetting.create ()
  ; viewpoint = None
  ; viewpoints = Module_path.Table.create ()
  ; viewed_kinds = Viewed_key.Table.create ()
  ; variances = Viewed_key.Table.create ()
  ; import = (fun _ -> false)
  ; declare_on_demand = Module_path.Table.create ()
  ; declare_later = Canonical_name.Table.create ()
  ; found = None
  ; attribute = { within = (fun _ f -> f ()) }
  ; seal_lookup = (fun ~viewpoint:_ _ -> None)
  ; attach_sized_ty = (fun _ -> ())
  ; attach_sized_row = (fun _ -> ())
  ; require_sized = (fun _ -> Ok ())
  ; package_elaborate =
      (fun ~module_:_ ~viewpoint:_ ~enclosing:_ ~local_lookup:_ _ ~loc ->
        Error
          (Typecheck_error.create
             ~loc
             (Internal_error
                (Error.of_string "Type_env.package_elaborate not initialized"))))
  ; implicit_sig_elaborate =
      (fun ~module_:_
        ~viewpoint:_
        ~enclosing:_
        ~local_lookup:_
        ~param_name:_
        _
        ~loc ->
        Error
          (Typecheck_error.create
             ~loc
             (Internal_error
                (Error.of_string
                   "Type_env.implicit_sig_elaborate not initialized"))))
  ; implicit_type_params = Module_path.Table.create ()
  ; active_implicit_modes = Stack.create ()
  }
;;

let current_active_implicit_modes t =
  Stack.top t.active_implicit_modes
  |> Option.value ~default:Active_implicit_modes.empty
;;

let with_active_implicit_modes t alist ~f =
  if List.is_empty alist && Stack.is_empty t.active_implicit_modes
  then f ()
  else (
    Stack.push t.active_implicit_modes (Active_implicit_modes.of_alist alist);
    Exn.protect ~f ~finally:(fun () ->
      ignore (Stack.pop_exn t.active_implicit_modes : Active_implicit_modes.t)))
;;

let without_active_implicit_modes t ~f =
  if Stack.is_empty t.active_implicit_modes
  then f ()
  else (
    Stack.push t.active_implicit_modes Active_implicit_modes.empty;
    Exn.protect ~f ~finally:(fun () ->
      ignore (Stack.pop_exn t.active_implicit_modes : Active_implicit_modes.t)))
;;

let subst_active_implicit_modes t ty =
  let active = current_active_implicit_modes t in
  if Map.is_empty active.by_id
  then ty
  else (
    let mapper : Type.Mapper.t =
      { ty = (fun v -> Type.TVar v)
      ; row = (fun v -> Type.RVar v)
      ; presence = (fun v -> Type.PVar v)
      ; keeps = (fun _ -> true)
      ; id = (fun () -> Fresh.id t.fresh)
      ; mode =
          (fun mv ->
            Map.find active.by_id (Mode.Var.id mv) |> Option.value ~default:mv)
      }
    in
    Type.map_ty mapper ty)
;;

let builtins =
  List.filter_map Builtin_type.declared ~f:(fun builtin ->
    let%map.Option params = builtin.declared in
    { Type_decl.name = Located.create builtin.name.name
    ; params =
        List.map params ~f:(fun (param : Builtin_type.Param.t) ->
          Located.create
            (match param with
             | Ty name -> Type_decl.Param.Ty name
             | Mode name -> Type_decl.Param.Mode name))
    ; kind = Abstract
    ; nonrec_ = false
    })
;;

let builtin_names =
  List.map Builtin_type.declared ~f:(fun builtin -> builtin.name)
  |> Canonical_name.Set.of_list
;;

let find_resolved t module_ namespace path ~loc ~unbound ~find =
  let%bind.Result name =
    Module_scope.find module_ namespace path ~loc ~unbound
  in
  find t name ~loc
;;

(* The canonical name, and the name reflection sees it by (see
   [Module_scope.find_type]). *)
let resolve_type
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  (path : Decl_path.t)
  ~loc
  =
  match path with
  | Resolved { name; views = [] }
    when Module_path.mentions_self name.module_
         || Module_path.is_local name.module_ -> Ok (name, name)
  | Resolved decl ->
    let%map.Result name, (_ : Module_scope.Seal.t list) =
      Module_scope.resolved_seen module_ decl Type ~loc ~unbound:(fun path ->
        Unbound_type path)
    in
    (match Module_scope.through_param module_ name with
     | Some { canonical; _ } -> canonical, name
     | None -> name, name)
  | Path _ ->
    (match local_lookup.find_type path with
     | Found cn -> Ok (cn, cn)
     | Shadowed -> Error (Typecheck_error.create ~loc (Unbound_type path))
     | Not_found ->
       Module_scope.find_type module_ path ~loc ~unbound:(fun path ->
         Unbound_type path))
  | Root _ | Resolved_module _ ->
    Module_scope.find_type module_ path ~loc ~unbound:(fun path ->
      Unbound_type path)
;;

let rec has_splice (expr : Type_expr.t) =
  match expr.txt with
  | Splice _ -> true
  | Var _ | Wildcard -> false
  | Con (_, args) ->
    List.exists args ~f:(function
      | Ty ty -> has_splice ty
      | Row row -> row_has_splice row
      | Mode _ -> false)
  | Arrow (ty1, ty2) | Curried_arrow (ty1, _, ty2) ->
    has_splice ty1 || has_splice ty2
  | Implicit_arrow (_, mty, ty) -> mty_has_splice mty || has_splice ty
  | Tuple tys -> List.exists tys ~f:has_splice
  | Code { inner; context } -> has_splice inner || row_has_splice context
  | Record row | Variant row -> row_has_splice row
  | Mut ty
  | Immut ty
  | Maybe_mut (_, ty)
  | Maybe_present (_, ty)
  | Moded (ty, _)
  | Write_mode (ty, _)
  | Constrained (ty, _)
  | Recursive (ty, _)
  | Modality (ty, _) -> has_splice ty
  | Bounded (ty, bounds) ->
    has_splice ty
    || List.exists bounds ~f:(fun (bound : Type_expr.Bound.t) ->
      match bound.txt with
      | Row_bound { lower; upper; _ } ->
        row_has_splice lower || row_has_splice upper
      | Presence_bound _ -> false
      | Equal { left; right; _ } -> has_splice left || has_splice right
      | Assign { ty; _ } -> has_splice ty)
  | Package mty -> mty_has_splice mty
  | Coroutine { arg; yield; ret; frame } ->
    has_splice arg
    || has_splice yield
    || has_splice ret
    || Option.exists frame ~f:(function
      | Wildcard _ -> false
      | Type ty -> has_splice ty)
  | Unboxed_arrow { arg; ret; frame } ->
    has_splice arg
    || has_splice ret
    || Option.exists frame ~f:(function
      | Wildcard _ -> false
      | Type ty -> has_splice ty)

and mty_has_splice (mty : Syntax.Module_type.t) =
  match mty.txt with
  | Path _ -> false
  | Sig items ->
    List.exists items ~f:(fun (item : Syntax.Module_type.Item.t) ->
      match item.txt with
      | Type decl -> kind_has_splice decl.kind
      | Val { ty; _ } -> has_splice ty
      | Exception (_, tys) -> List.exists tys ~f:has_splice
      | Module (_, sub) | Module_type (_, sub) | Include sub ->
        mty_has_splice sub
      | Implicit_module { implicit_params; mty; _ } ->
        List.exists implicit_params ~f:(fun (_, p) -> mty_has_splice p)
        || mty_has_splice mty
      | Module_alias _ -> false
      | Include_splice _
      | Apply _
      | Include_apply _
      | Default_apply _
      | Apply_rest _ -> true)
  | With (inner, With_type (_, decl)) ->
    mty_has_splice inner || kind_has_splice decl.kind
  | With (inner, With_module _) -> mty_has_splice inner
  | Functor ((_, param), res) -> mty_has_splice param || mty_has_splice res

and row_has_splice (row : Type_expr.row) =
  match row.txt with
  | Empty | Var _ -> false
  | Extend (_, ty, rest) -> has_splice ty || row_has_splice rest
  | Absent (_, rest) -> row_has_splice rest

and kind_has_splice : Type_decl.Kind.t -> bool = function
  | Splice _ -> true
  | Abstract | Abstract_unsized -> false
  | Alias ty -> has_splice ty
  | Variant constructors ->
    List.exists constructors ~f:(fun (_, args) ->
      List.exists args ~f:has_splice)
  | Record fields -> List.exists fields ~f:(fun (_, ty) -> has_splice ty)
  | Malformed kind -> kind_has_splice kind
;;

(* What a splice gives may not contain splices, so that evaluating splices ends.
   If its evaluation is abandoned (raising [Uses_unfinished]), it is evaluated
   anew. *)
let evaluate_splice t module_ (expr : Expr.t) ~loc =
  let splices = Hashtbl.find_multi t.type_splices expr.loc in
  let path = Module_scope.path module_ in
  match
    List.find splices ~f:(fun splice ->
      phys_equal splice.expr expr && Module_path.equal splice.module_ path)
  with
  | Some { state = Evaluated result; _ } -> result
  | Some { state = Evaluating; _ } ->
    Error (Typecheck_error.create ~loc Type_splice_cycle)
  | None ->
    let splice = { Type_splice.expr; module_ = path; state = Evaluating } in
    Hashtbl.add_multi t.type_splices ~key:expr.loc ~data:splice;
    (match t.evaluate_splice module_ expr ~loc with
     | exception exn ->
       Hashtbl.change t.type_splices expr.loc ~f:(fun splices ->
         match
           List.filter (Option.value splices ~default:[]) ~f:(fun splice' ->
             not (phys_equal splice splice'))
         with
         | [] -> None
         | splices -> Some splices);
       raise exn
     | result ->
       let result =
         match result with
         | Ok generated when has_splice generated ->
           Result.Error (Typecheck_error.create ~loc Nested_type_splice)
         | Ok _ | Error _ -> result
       in
       splice.state <- Evaluated result;
       result)
;;

let set_import t import = t.import <- import

let declaring_on_demand t module_ ~declare ~f =
  let outer = Hashtbl.find t.declare_on_demand module_ in
  Hashtbl.set t.declare_on_demand ~key:module_ ~data:(fun () ->
    Option.iter outer ~f:(fun declare -> declare ());
    declare ());
  Exn.protect ~f ~finally:(fun () ->
    match outer with
    | Some outer -> Hashtbl.set t.declare_on_demand ~key:module_ ~data:outer
    | None -> Hashtbl.remove t.declare_on_demand module_)
;;

let find t table name =
  let found =
    match Hashtbl.find table name with
    | Some _ as found -> found
    | None ->
      let module_ = name.Canonical_name.module_ in
      (match Hashtbl.find_and_remove t.declare_later name with
       | Some declare ->
         declare ();
         Hashtbl.find table name
       | None ->
         (match Hashtbl.find t.declare_on_demand module_ with
          | Some declare ->
            declare ();
            Hashtbl.find table name
          | None -> if t.import module_ then Hashtbl.find table name else None))
  in
  (match t.found, found with
   | Some on_found, Some _ -> on_found name
   | _ -> ());
  found
;;

let fresh t = t.fresh

let declare_later t name declare =
  Hashtbl.set t.declare_later ~key:name ~data:declare
;;

let set_found t on_found = t.found <- Some on_found
let set_attribute t attribute = t.attribute <- attribute

let owner_decl t name =
  if Hashtbl.mem t.types name
  then name
  else (
    match Hashtbl.find t.constructor_types name with
    | Some type_name -> type_name
    | None -> Hashtbl.find t.field_types name |> Option.value ~default:name)
;;

let find_exn t table name =
  match find t table name with
  | Some found -> found
  | None -> raise_s [%message "Type_env: not found" (name : Canonical_name.t)]
;;

let mem t table name = Option.is_some (find t table name)

let record_reference t ~module_ ~declared name ~loc =
  Option.iter t.references ~f:(fun references ->
    if not (Module_scope.in_instance module_ && Hashtbl.mem references loc)
    then
      Option.iter (find t declared name) ~f:(fun declaration ->
        Hashtbl.set
          references
          ~key:loc
          ~data:{ Name_reference.name; declaration }))
;;

let record_type_reference t ~module_ name ~loc =
  record_reference t ~module_ ~declared:t.declared_types name ~loc
;;

let record_member_reference t ~module_ name ~loc =
  record_reference t ~module_ ~declared:t.declared_members name ~loc
;;

let record_pending_type_reference t ~module_ name ~loc =
  Option.iter t.pending_type_references ~f:(fun pending ->
    Queue.enqueue pending (module_, name, loc))
;;

let record_module_type_reference t ~module_ ~declaration name ~loc =
  Option.iter t.references ~f:(fun references ->
    if (not (Loc.is_none loc))
       && (not (Loc.is_none declaration))
       && not (Module_scope.in_instance module_ && Hashtbl.mem references loc)
    then
      Hashtbl.set references ~key:loc ~data:{ Name_reference.name; declaration })
;;

let references t =
  Option.map t.references ~f:(fun references ->
    Option.iter t.pending_type_references ~f:(fun pending ->
      Queue.iter pending ~f:(fun (module_, name, loc) ->
        if not (Hashtbl.mem references loc)
        then record_type_reference t ~module_ name ~loc));
    Hashtbl.to_alist references
    |> List.sort ~compare:(Comparable.lift Loc.compare ~f:fst))
;;

let find_type ?(local_lookup = Local_lookup.empty) t module_ path ~loc =
  let%bind.Result name, reflected =
    resolve_type ~local_lookup t module_ path ~loc
  in
  match find t t.types name with
  | Some decl ->
    (match path with
     | Path _ | Root _ -> record_type_reference t ~module_ name ~loc
     | Resolved _ | Resolved_module _ -> ());
    Ok (decl, reflected)
  | None ->
    Error
      (Typecheck_error.create ~loc (Unbound_type (Decl_path.of_canonical name)))
;;

(* The implicit modules whose parameters are in scope, innermost first: the one
   [instance] is of, around [module_]'s. *)
let implicit_param_owners ?(instance : Implicit_instance.t option) module_ =
  Option.to_list (Option.map instance ~f:(fun i -> i.owner))
  @ Module_scope.enclosing_implicit_type_param_owners module_
;;

let find_implicit_mode_param
  ?(instance : Implicit_instance.t option)
  t
  module_
  name
  =
  List.find_map (implicit_param_owners ?instance module_) ~f:(fun owner ->
    Option.bind (Hashtbl.find t.implicit_type_params owner) ~f:(fun params ->
      List.find_map params ~f:(function
        | Implicit_param.Mode (pname, mv) when String.equal pname name ->
          Some
            (Option.bind instance ~f:(fun i ->
               Map.find i.modes (Mode.Var.id mv))
             |> Option.value ~default:mv)
        | Implicit_param.Ty _ | Implicit_param.Mode _ -> None)))
;;

type env = t

module Annotation_vars = struct
  (* A curried arrow's result written without a mode, constrained once the
     annotation's constraints are, as what they fix of the arguments it holds
     bounds it; with its arrow's [curry] in a signature, which that decides. *)
  module Partial = struct
    type t =
      { partial : Mode.Var.t
      ; curry : Mode.Var.t option
      ; captured : Arrow_modes.Side.t list
      ; loc : Loc.t
      }
  end

  type t =
    { env : env
    ; module_ : Module_scope.t
    ; fresh : Fresh.t
    ; layouts : Var_layout.t
    ; rank : Type.Rank.t
    ; tys : Type.ty String.Table.t
    ; rows : Type.row String.Table.t
    ; modes : Mode.Var.t String.Table.t
    ; presences : Type.presence String.Table.t
    ; unsized_tys : String.Hash_set.t
    ; unsized_rows : String.Hash_set.t
    ; checked_unsized_tys : Loc.t String.Table.t
    ; checked_unsized_rows : Loc.t String.Table.t
    ; pointer_free_tys : String.Hash_set.t
    ; pointer_free_rows : String.Hash_set.t
    ; signature : bool
    ; relation : Mode_relation.t
    ; inline : (Mode.Var.t * Mode.Var.t option * Inline_mode.t) Queue.t
    ; partials : Partial.t Queue.t
    (** Each side written [exclave(m)] or with bounds, not yet constrained, as
        that depends on where the side is in the type it is of: its variable,
        and its base's. *)
    ; frame_wildcards : Frame_wildcard.t Queue.t
    ; implicit_instance : Implicit_instance.t option
    }

  let create ?(signature = false) ?implicit_instance (env : env) ~module_ ~rank =
    { env
    ; module_
    ; implicit_instance
    ; fresh = env.fresh
    ; inline = Queue.create ()
    ; partials = Queue.create ()
    ; layouts = Set_once.get_exn env.layouts
    ; rank
    ; tys = String.Table.create ()
    ; rows = String.Table.create ()
    ; modes = String.Table.create ()
    ; presences = String.Table.create ()
    ; unsized_tys = String.Hash_set.create ()
    ; unsized_rows = String.Hash_set.create ()
    ; checked_unsized_tys = String.Table.create ()
    ; checked_unsized_rows = String.Table.create ()
    ; pointer_free_tys = String.Hash_set.create ()
    ; pointer_free_rows = String.Hash_set.create ()
    ; signature
    ; relation = Submode
    ; frame_wildcards = Queue.create ()
    }
  ;;

  let frame_wildcard t ~(ability : Frame_ability.t) ~loc =
    match ability with
    | (Free | Copy) when not t.signature ->
      Error (Typecheck_error.create ~loc Frame_ability_outside_signature)
    | Opaque | Free | Copy ->
      let var = Fresh.var t.fresh ~rank:t.rank in
      t.env.attach_sized_ty var;
      Queue.enqueue t.frame_wildcards { Frame_wildcard.var; ability; loc };
      Ok (Type.TVar var)
  ;;

  let frame_wildcards t = Queue.to_list t.frame_wildcards

  let ty_wildcard t ~loc =
    if t.signature
    then Error (Typecheck_error.create ~loc Type_wildcard_outside_annotation)
    else Ok (Type.TVar (Fresh.var t.fresh ~rank:t.rank))
  ;;

  let register_unsized_constraints t constraints =
    List.iter constraints ~f:(function
      | Syntax.Mode_expr.Constraint.Unsized (Ty name) ->
        Hash_set.add t.unsized_tys name
      | Unsized (Row name) -> Hash_set.add t.unsized_rows name
      | Pointer_free _ | Submode _ | Row_implicit _ -> ())
  ;;

  let rec pre_register_unsized t (expr : Syntax.Type_expr.t) =
    match expr.txt with
    | Constrained (inner, constraints) ->
      register_unsized_constraints t constraints;
      pre_register_unsized t inner
    | Moded (inner, _)
    | Write_mode (inner, _)
    | Bounded (inner, _)
    | Recursive (inner, _)
    | Modality (inner, _)
    | Mut inner
    | Immut inner
    | Maybe_mut (_, inner)
    | Maybe_present (_, inner) -> pre_register_unsized t inner
    | Arrow (a, b) | Curried_arrow (a, _, b) ->
      pre_register_unsized t a;
      pre_register_unsized t b
    | Implicit_arrow (_, _, b) -> pre_register_unsized t b
    | Tuple xs -> List.iter xs ~f:(pre_register_unsized t)
    | Con (_, args) ->
      List.iter args ~f:(function
        | Syntax.Type_expr.Ty ty -> pre_register_unsized t ty
        | Row row -> pre_register_unsized_row t row
        | Mode _ -> ())
    | Code { inner; context } ->
      pre_register_unsized t inner;
      pre_register_unsized_row t context
    | Record row | Variant row -> pre_register_unsized_row t row
    | Coroutine { arg; yield; ret; frame } ->
      pre_register_unsized t arg;
      pre_register_unsized t yield;
      pre_register_unsized t ret;
      Option.iter frame ~f:(function
        | Wildcard _ -> ()
        | Type ty -> pre_register_unsized t ty)
    | Unboxed_arrow { arg; ret; frame } ->
      pre_register_unsized t arg;
      pre_register_unsized t ret;
      Option.iter frame ~f:(function
        | Wildcard _ -> ()
        | Type ty -> pre_register_unsized t ty)
    | Var _ | Wildcard | Package _ | Splice _ -> ()

  and pre_register_unsized_row t (row : Syntax.Type_expr.row) =
    match row.txt with
    | Empty | Var _ -> ()
    | Absent (_, rest) -> pre_register_unsized_row t rest
    | Extend (_, ty, rest) ->
      pre_register_unsized t ty;
      pre_register_unsized_row t rest
  ;;

  let verify_unsized t : (unit, Typecheck_error.t) Result.t =
    let check_ty =
      Hashtbl.fold
        t.checked_unsized_tys
        ~init:(Ok ())
        ~f:(fun ~key:name ~data:loc acc ->
          let%bind.Result () = acc in
          match Hashtbl.find t.tys name with
          | Some ty ->
            (match Type.canonical_ty ty with
             | TVar v when Type.Var.is_sized_ty v ->
               Error
                 (Typecheck_error.create
                    ~loc
                    (Invalid_mode
                       (sprintf "'%s is already constrained to be sized" name)))
             | _ -> Ok ())
          | None -> Ok ())
    in
    let%bind.Result () = check_ty in
    Hashtbl.fold
      t.checked_unsized_rows
      ~init:(Ok ())
      ~f:(fun ~key:name ~data:loc acc ->
        let%bind.Result () = acc in
        match Hashtbl.find t.rows name with
        | Some row ->
          (match Type.canonical_row row with
           | RVar v when Type.Var.is_sized_row v ->
             Error
               (Typecheck_error.create
                  ~loc
                  (Invalid_mode
                     (sprintf "..'%s is already constrained to be sized" name)))
           | _ -> Ok ())
        | None -> Ok ())
  ;;

  (* A mode or presence variable's name is not also another kind's (a type and a
     row variable may share one, as in [<'r>{..'r}]). *)
  let only_kind name ~loc ~(in_ : _ Hashtbl.t) ~others ~default =
    match Hashtbl.find in_ name with
    | Some var -> Ok var
    | None when List.exists others ~f:(fun other -> other name) ->
      Error (Typecheck_error.create ~loc (Type_variable_kind_mismatch name))
    | None ->
      let var = default () in
      Hashtbl.set in_ ~key:name ~data:var;
      Ok var
  ;;

  let ty t name ~loc =
    only_kind
      name
      ~loc
      ~in_:t.tys
      ~others:[ Hashtbl.mem t.modes; Hashtbl.mem t.presences ]
      ~default:(fun () ->
        let var = Fresh.var t.fresh ~rank:t.rank in
        if not (Hash_set.mem t.unsized_tys name) then t.env.attach_sized_ty var;
        Type.TVar var)
  ;;

  let row t name ~loc =
    only_kind
      name
      ~loc
      ~in_:t.rows
      ~others:[ Hashtbl.mem t.modes; Hashtbl.mem t.presences ]
      ~default:(fun () ->
        let var = Fresh.var t.fresh ~rank:t.rank in
        if not (Hash_set.mem t.unsized_rows name)
        then t.env.attach_sized_row var;
        Type.RVar var)
  ;;

  let fresh_mode t = Mode.Var.create (Fresh.modes t.fresh) ~rank:t.rank

  let mode t (name : Syntax.Mode_expr.Var_name.t) ~loc =
    match name with
    | Anonymous -> Ok (fresh_mode t)
    | Named name ->
      only_kind
        name
        ~loc
        ~in_:t.modes
        ~others:
          [ Hashtbl.mem t.tys; Hashtbl.mem t.rows; Hashtbl.mem t.presences ]
        ~default:(fun () ->
          match
            find_implicit_mode_param
              ?instance:t.implicit_instance
              t.env
              t.module_
              name
          with
          | Some canonical_mv ->
            Map.find
              (current_active_implicit_modes t.env).by_id
              (Mode.Var.id canonical_mv)
            |> Option.value_or_thunk ~default:(fun () -> fresh_mode t)
          | None -> fresh_mode t)
  ;;

  let presence t name ~loc =
    only_kind
      name
      ~loc
      ~in_:t.presences
      ~others:[ Hashtbl.mem t.tys; Hashtbl.mem t.rows; Hashtbl.mem t.modes ]
      ~default:(fun () -> Type.PVar (Fresh.var t.fresh ~rank:t.rank))
  ;;

  module Param_var = struct
    type t =
      | Ty of Type.ty
      | Row of Type.row
      | Mode of Mode.Var.t
  end

  let param t (param : Syntax.Type_decl.Param.t) ~loc =
    match param with
    | Ty name | Unsized_ty name ->
      ty t name ~loc |> Result.map ~f:(fun ty -> Param_var.Ty ty)
    | Row name ->
      row t name ~loc |> Result.map ~f:(fun row -> Param_var.Row row)
    | Mode name ->
      mode t (Named name) ~loc
      |> Result.map ~f:(fun mode -> Param_var.Mode mode)
  ;;

  let bind t name : Param_var.t -> unit = function
    | Ty ty -> Hashtbl.set t.tys ~key:name ~data:ty
    | Row row -> Hashtbl.set t.rows ~key:name ~data:row
    | Mode mode -> Hashtbl.set t.modes ~key:name ~data:mode
  ;;

  (* In a constraint, [_] would relate nothing else. *)
  let related t (name : Syntax.Mode_expr.Var_name.t) ~loc =
    match name with
    | Anonymous ->
      Error (Typecheck_error.create ~loc Anonymous_mode_in_constraint)
    | Named _ -> mode t name ~loc
  ;;
end

(* A mode atom written as a type argument, as in [cell[t, external]]. *)
let atom_of_path (path : Path.t) =
  match path with
  | [ Name name ] -> Syntax.Mode_expr.Atom.of_string name
  | _ -> None
;;

(* An argument as of its parameter's kind, [None] if of another: a mode variable
   or a single mode atom parses as a type. *)
let resolve_arg (param : Type_decl.Param.t) (arg : Type_expr.arg)
  : Type_expr.arg option
  =
  match param, arg with
  | Mode _, Ty { txt = Var name; loc } ->
    Some (Mode (Located.create ~loc (Mode_expr.Var (Named name))))
  | Mode _, Ty { txt = Wildcard; loc } ->
    Some (Mode (Located.create ~loc (Mode_expr.Var Anonymous)))
  | Mode _, Ty { txt = Con ({ txt = Path path; _ }, []); loc } ->
    Option.map (atom_of_path path) ~f:(fun atom ->
      Type_expr.Mode (Located.create ~loc (Mode_expr.Atoms [ atom ])))
  | Mode _, Mode _ | (Ty _ | Unsized_ty _), (Ty _ | Row _) | Row _, Row _ ->
    Some arg
  | Mode _, (Ty _ | Row _)
  | (Ty _ | Unsized_ty _), Mode _
  | Row _, (Ty _ | Mode _) -> None
;;

let arg_loc : Type_expr.arg -> Loc.t = function
  | Ty { loc; _ } | Row { loc; _ } | Mode { loc; _ } -> loc
;;

(* [ptr[t @@ m]] is [ptr[t, m]], and [ptr[t]] is [ptr[t, nonportable gc]].
   Likewise [offset[s, t @@ m]] is [offset[s, t, m]], and [offset[s, t]] is
   [offset[s, t, nonportable external]]: the modality of no field. *)
module Ptr_sugar = struct
  type t =
    | Modality of Loc.t
    | Default
    | Args

  let mode_arg_atoms ({ stage; provenance } : Mode_arg.Const.t)
    : Mode_expr.Atom.t list
    =
    let stage : Mode_expr.Atom.t =
      match stage with
      | Const -> Const
      | Portable -> Portable
      | Nonportable -> Nonportable
    in
    let provenance : Mode_expr.Atom.t =
      match provenance with
      | Static -> Static
      | Gc -> Gc
      | External -> External
    in
    [ stage; provenance ]
  ;;

  let desugar (args : Type_expr.arg list) ~arity ~default ~loc =
    let default = mode_arg_atoms default in
    if List.length args <> arity - 1
    then args, Args
    else (
      match List.rev args with
      | Ty { txt = Modality (ty, mode); loc } :: rest ->
        List.rev_append rest [ Type_expr.Ty ty; Mode mode ], Modality loc
      | ((Ty _ | Row _) as arg) :: rest ->
        ( List.rev_append
            rest
            [ arg; Mode (Located.create ~loc (Mode_expr.Atoms default)) ]
        , Default )
      | _ -> args, Args)
  ;;

  let resugar t (args : Type_expr.arg list) =
    match t, List.rev args with
    | Modality loc, Mode mode :: Ty ty :: rest ->
      List.rev
        (Type_expr.Ty (Located.create ~loc (Type_expr.Modality (ty, mode)))
         :: rest)
    | Default, Mode _ :: rest -> List.rev rest
    | (Modality _ | Default | Args), _ -> args
  ;;
end

module Vars = struct
  module Bound = struct
    type t = { f : 'a. 'a Mode.Axis.t -> 'a -> (unit, Mode.Error.t) Result.t }
  end

  type t =
    | Params of Type.arg String.Map.t
    | Annotation of Annotation_vars.t

  let error ~loc kind = Error (Typecheck_error.create ~loc kind)

  (* A declaration's parameter, which [_] never is. *)
  let declared_param params (name : Syntax.Mode_expr.Var_name.t) ~loc =
    match name with
    | Named param when Map.mem params param ->
      Ok (param, Map.find_exn params param)
    | Named _ | Anonymous -> error ~loc (Mode_variable_in_declaration name)
  ;;

  let ty t name ~loc : (Type.ty, Typecheck_error.t) Result.t =
    match t with
    | Annotation vars -> Annotation_vars.ty vars name ~loc
    | Params params ->
      (match Map.find params name with
       | Some (ATy ty) -> Ok ty
       | Some (ARow _ | AMode _) ->
         error ~loc (Type_variable_kind_mismatch name)
       | None -> error ~loc (Unbound_type_variable name))
  ;;

  (* Whether an unmarked context entry is assigned: either, in an annotation,
     but not in a declaration, which can't introduce a variable. *)
  let assigned : t -> Type.presence = function
    | Annotation vars -> PVar (Fresh.var vars.fresh ~rank:vars.rank)
    | Params _ -> Absent
  ;;

  let presence t name ~loc : (Type.presence, Typecheck_error.t) Result.t =
    match t with
    | Annotation vars -> Annotation_vars.presence vars name ~loc
    | Params params ->
      (match Map.find params name with
       | Some (ATy _ | ARow _ | AMode _) ->
         error ~loc (Type_variable_kind_mismatch name)
       | None -> error ~loc (Unbound_type_variable name))
  ;;

  let row t name ~loc : (Type.row, Typecheck_error.t) Result.t =
    match t with
    | Annotation vars -> Annotation_vars.row vars name ~loc
    | Params params ->
      (match Map.find params name with
       | Some (ARow row) -> Ok row
       | Some (ATy _ | AMode _) -> error ~loc (Type_variable_kind_mismatch name)
       | None -> error ~loc (Unbound_type_variable name))
  ;;

  (* Unwritten, in an annotation any (it is never printed, so reads back as what
     it annotates has), in a declaration the default. In a signature's [val],
     what its implementation is checked against, not a variable each use
     instantiates: of a curried arrow's result written with a mode,
     [Curried_capture.curry]; else the default, as a function value's, which the
     result's mode says how local it is. A curried result written without a mode
     has its own ([partial]). *)
  let curry t ~(res : Arrow_modes.Side.t) ~curried_result ~loc
    : Arrow_modes.Side.t
    =
    match t with
    | Annotation vars
      when (not vars.signature)
           || Mode_relation.unwritten_curry_is_any vars.relation ->
      Var (Annotation_vars.fresh_mode vars)
    | Annotation vars when curried_result ->
      (match Arrow_modes.Side.on_axis res Locality with
       | Point (locality, _) ->
         Fixed
           { Arrow_modes.default_const with
             locality = Curried_capture.curry ~upper:locality
           }
       | Var res_var ->
         let curry = Annotation_vars.fresh_mode vars in
         let reason =
           Mode.Reason.create ~loc "it is a curried arrow's partial application"
         in
         Mode.Error.ok_exn
           (Curried_capture.constrain_curry curry ~res:res_var reason);
         Var curry)
    | Annotation _ | Params _ -> Arrow_modes.default_curry
  ;;

  (* In an annotation, a variable fixed to [const], so that errors say why; in a
     declaration, [const]. *)
  let fixed t (const : Mode.Const.t) ~reason ~loc : Arrow_modes.Side.t =
    match t with
    | Params _ -> Fixed const
    | Annotation vars ->
      let var = Annotation_vars.fresh_mode vars in
      let reason = Mode.Reason.create ~loc reason in
      (match
         ( Mode.Var.at_least_const var const reason
         , Mode.Var.at_most_const var const reason )
       with
       | Ok (), Ok () -> ()
       | Error _, _ | _, Error _ ->
         raise_s [%message "a fresh mode variable is any constant"]);
      Var var
  ;;

  (* An arrow side written without a mode: the default. *)
  let unwritten t ~default ~loc =
    fixed t default ~reason:"its type is written without a mode" ~loc
  ;;

  (* A coroutine's frame written [_] or not at all: a declaration has no
     variables to give it. *)
  let frame_wildcard t ~ability ~loc : (Type.ty, Typecheck_error.t) Result.t =
    match t with
    | Params _ -> error ~loc Frame_wildcard_in_declaration
    | Annotation vars -> Annotation_vars.frame_wildcard vars ~ability ~loc
  ;;

  (* [_] as a type: any, of no layout of its own. *)
  let ty_wildcard t ~loc : (Type.ty, Typecheck_error.t) Result.t =
    match t with
    | Params _ -> error ~loc Type_wildcard_outside_annotation
    | Annotation vars -> Annotation_vars.ty_wildcard vars ~loc
  ;;

  (* A curried arrow's result written without a mode, with its arrow's [curry]:
     in an annotation, the partial application holding [captured]
     ([Curried_capture]), constrained by [elaborate] after the annotation's
     constraints; in a declaration, which has no variables, [curried], the
     arguments' join. *)
  let partial t ~curried ~captured ~loc
    : Arrow_modes.Side.t * Arrow_modes.Side.t
    =
    match t with
    | Params _ -> Fixed curried, Arrow_modes.default_curry
    | Annotation vars ->
      let partial = Annotation_vars.fresh_mode vars in
      let curry = Annotation_vars.fresh_mode vars in
      let free_curry =
        (not vars.signature)
        || Mode_relation.unwritten_curry_is_any vars.relation
      in
      Queue.enqueue
        vars.partials
        { partial
        ; curry = Option.some_if (not free_curry) curry
        ; captured
        ; loc
        };
      Var partial, Var curry
  ;;

  let mode_side t ({ txt; loc } : Syntax.Mode_expr.t) ~default
    : (Arrow_modes.Side.t, Typecheck_error.t) Result.t
    =
    (* A mode parameter's locality is [global] unless written with it. *)
    let var_side name (written : Mode.Locality.t option)
      : (Arrow_modes.Side.t, Typecheck_error.t) Result.t
      =
      let locality = Option.value written ~default:Global in
      let why () =
        Mode.Reason.create
          ~loc
          (match written with
           | Some locality ->
             sprintf
               "its type is written %s"
               (Mode.Locality.sexp_of_t locality
                |> Sexp.to_string
                |> String.lowercase)
           | None ->
             "it is a mode parameter on an arrow in a declaration, which is \
              global")
      in
      match t with
      | Annotation vars ->
        Result.map (Annotation_vars.mode vars name ~loc) ~f:(fun var ->
          match written with
          | Some _ -> Arrow_modes.Side.Var_at { var; locality; why = why () }
          | None -> Var var)
      | Params params ->
        (match%bind.Result declared_param params name ~loc with
         | _, AMode (Fixed const) ->
           Ok
             (Arrow_modes.Side.Fixed
                { (Mode_arg.Const.to_mode const) with locality })
         | _, AMode (Var var) -> Ok (Var_at { var; locality; why = why () })
         | name, (ATy _ | ARow _) ->
           error ~loc (Type_variable_kind_mismatch name))
    in
    match txt with
    | Var name -> var_side name None
    | Var_bounded (name, bounds) ->
      (match t with
       | Params _ ->
         error
           ~loc
           (Invalid_mode
              "a declaration's mode cannot have inline bounds: write the mode \
               parameter alone")
       | Annotation vars ->
         let%bind.Result var = Annotation_vars.mode vars name ~loc in
         let reason =
           Mode.Reason.create
             ~loc
             (sprintf
                "it is annotated %s"
                (Syntax.Mode_expr.to_string { txt; loc }))
         in
         let%map.Result () =
           Mode_var_bounds.apply
             var
             bounds
             ~resolve:(Annotation_vars.related vars)
             ~reason
             ~loc
         in
         Arrow_modes.Side.Var var)
    | Var_at (atom, name) -> var_side name (Some (Mode_atoms.locality atom))
    | Meet_vars _ ->
      error ~loc (Invalid_mode Syntax.Mode_expr.meet_vars_not_mode_argument)
    | Exclave _ | Bounded _ ->
      let%bind.Result inline = Inline_mode.of_syntax { txt; loc } ~default in
      (match t with
       | Params _ ->
         error
           ~loc
           (Invalid_mode
              "a declaration's mode is not `exclave(...)` or bounded: write \
               the mode it is")
       | Annotation vars ->
         let%map.Result base =
           match Inline_mode.base inline with
           | None -> Ok None
           | Some name ->
             Result.map (Annotation_vars.mode vars name ~loc) ~f:Option.some
         in
         (match base with
          | Some base when Inline_mode.is_identity inline ->
            Arrow_modes.Side.Var base
          | _ ->
            let var = Annotation_vars.fresh_mode vars in
            Queue.enqueue vars.inline (var, base, inline);
            Var var))
    | Atoms atoms ->
      let%map.Result const = Mode_atoms.declared atoms ~default ~loc in
      fixed
        t
        const
        ~reason:
          (sprintf
             "it is annotated %s"
             (List.map atoms ~f:Syntax.Mode_expr.Atom.to_string
              |> String.concat ~sep:" "))
        ~loc
  ;;

  (* A mode argument: of a type's mode parameter, or what the cell of a
     [ptr[t @@ mode]] may hold, which are on stage and provenance only. *)
  let mode_arg t ({ txt; loc } : Syntax.Mode_expr.t)
    : (Mode_arg.t, Typecheck_error.t) Result.t
    =
    match t, txt with
    | Annotation vars, Var name ->
      Result.map (Annotation_vars.mode vars name ~loc) ~f:(fun var ->
        Mode_arg.Var var)
    | Annotation vars, Var_bounded (name, bounds) ->
      (match name with
       | Anonymous when Mode_var_bounds.has_locality_or_access bounds ->
         error ~loc Locality_in_mode_argument
       | Anonymous | Named _ ->
         let%bind.Result var = Annotation_vars.mode vars name ~loc in
         let reason =
           Mode.Reason.create
             ~loc
             (sprintf
                "it is annotated %s"
                (Syntax.Mode_expr.to_string { txt; loc }))
         in
         let%map.Result () =
           Mode_var_bounds.apply
             var
             bounds
             ~resolve:(Annotation_vars.related vars)
             ~reason
             ~loc
         in
         Mode_arg.Var var)
    | Params _, Var_bounded _ ->
      error
        ~loc
        (Invalid_mode
           "a declaration's mode argument cannot have inline bounds: write the \
            mode parameter alone")
    | Params params, Var name ->
      (match%bind.Result declared_param params name ~loc with
       | _, AMode mode -> Ok mode
       | name, (ATy _ | ARow _) -> error ~loc (Type_variable_kind_mismatch name))
    | Annotation vars, Meet_vars (a, b) ->
      let%bind.Result a = Annotation_vars.mode vars a ~loc in
      let%bind.Result b = Annotation_vars.mode vars b ~loc in
      let c = Annotation_vars.fresh_mode vars in
      let reason =
        Mode.Reason.create
          ~loc
          (sprintf
             "it is annotated %s"
             (Syntax.Mode_expr.to_string { txt; loc }))
      in
      let%map.Result () =
        List.fold_result
          [ Mode.Axis.Any.T Stage; T Provenance ]
          ~init:()
          ~f:(fun () (T axis) ->
            let%bind.Result () = Mode.Var.submode_on c a axis reason in
            let%bind.Result () = Mode.Var.submode_on c b axis reason in
            Mode.Var.submode_meets_on a b c axis reason)
        |> Result.map_error ~f:(fun error ->
          Typecheck_error.create ~loc (Mode_error error))
      in
      Mode_arg.Var c
    | Params _, Meet_vars _ ->
      error
        ~loc
        (Invalid_mode "`meet(...)` is not a mode argument of a declaration")
    | _, Var_at _ -> error ~loc Locality_in_mode_argument
    | _, (Exclave _ | Bounded _) ->
      error ~loc (Invalid_mode Syntax.Mode_expr.inline_not_here)
    | _, Atoms atoms ->
      if List.exists atoms ~f:(fun atom ->
           match Syntax.Mode_expr.Atom.axis atom with
           | Locality | Access -> true
           | Stage | Provenance -> false)
      then error ~loc Locality_in_mode_argument
      else (
        let { Mode_arg.Const.stage; provenance } = Mode_arg.Const.default in
        let%map.Result const =
          Mode_atoms.declared
            atoms
            ~default:{ stage; provenance; locality = Global; access = Writable }
            ~loc
        in
        Mode_arg.Fixed (Mode_arg.Const.of_mode const))
  ;;

  let rec term_loc : Syntax.Mode_expr.Term.t -> Loc.t = function
    | Mode mode | Axis (_, mode) -> mode.loc
    | Axis_join (_, mode :: _) -> mode.loc
    | Axis_join (_, []) -> Loc.none
    | Meet (t, _)
    | Meet_terms (t, _)
    | Release t
    | Static_if_const t
    | Const_if_static t -> term_loc t
  ;;

  let rec term_var
    : Syntax.Mode_expr.Term.t -> Syntax.Mode_expr.Var_name.t option
    = function
    | Mode { txt = Var name | Var_bounded (name, _) | Var_at (_, name); _ }
    | Axis (_, { txt = Var name | Var_bounded (name, _) | Var_at (_, name); _ })
      -> Some name
    | Axis_join (_, modes) ->
      List.find_map modes ~f:(function
        | { txt = Var name | Var_bounded (name, _) | Var_at (_, name); _ } ->
          Some name
        | { txt = Atoms _ | Meet_vars _ | Exclave _ | Bounded _; _ } -> None)
    | Mode { txt = Atoms _ | Meet_vars _ | Exclave _ | Bounded _; _ }
    | Axis (_, { txt = Atoms _ | Meet_vars _ | Exclave _ | Bounded _; _ }) ->
      None
    | Meet (t, _)
    | Meet_terms (t, _)
    | Release t
    | Static_if_const t
    | Const_if_static t -> term_var t
  ;;

  (* A term as [(var, m)] list: [m(var)] on the right of [<=], or, on the left,
     as the morphism whose left adjoint it applies. [Axis_join] yields one pair
     per variable in the join. *)
  let rec term vars (expr : Syntax.Mode_expr.Term.t) ~loc =
    let open Result.Let_syntax in
    (* [m1] applied after [m2]'s left adjoint, on the left; [m1] of [m2], on the
       right: [Morphism.compose m2 m1] and [compose m1 m2]. *)
    let under t m ~left =
      let%map items = term vars t ~loc in
      List.map items ~f:(fun (var, inner) ->
        ( var
        , if left
          then Mode.Morphism.compose inner m
          else Mode.Morphism.compose m inner ))
    in
    match expr with
    | Axis (on, { txt = Var name; loc }) ->
      let%map var = Annotation_vars.related vars name ~loc in
      [ var, Mode.Morphism.identity (Mode_atoms.axis on) ]
    | Axis_join (on, modes) ->
      let%map rev =
        List.fold_result modes ~init:[] ~f:(fun acc mode ->
          match mode.txt with
          | Var name ->
            let%map var = Annotation_vars.related vars name ~loc:mode.loc in
            (var, Mode.Morphism.identity (Mode_atoms.axis on)) :: acc
          | Var_bounded _ ->
            Error
              (Typecheck_error.create
                 ~loc:mode.loc
                 (Invalid_mode Syntax.Mode_expr.var_bounded_in_constraint))
          | Var_at _ | Meet_vars _ ->
            Error
              (Typecheck_error.create
                 ~loc:mode.loc
                 (Invalid_mode Syntax.Mode_expr.var_at_in_constraint))
          | Exclave _ | Bounded _ ->
            Error
              (Typecheck_error.create
                 ~loc:mode.loc
                 (Invalid_mode Syntax.Mode_expr.inline_not_here))
          | Atoms _ ->
            Error
              (Typecheck_error.create
                 ~loc:mode.loc
                 (Invalid_mode "a constraint on one axis relates mode variables")))
      in
      List.rev rev
    | Meet (t, atom) ->
      let (T (on, point)) = Mode_atoms.point atom in
      let module C = (val Mode.Axis.chain on) in
      under t (Mode.Morphism.meet_with (T on) (C.index point)) ~left:true
    | Release t -> under t Mode.Morphism.release ~left:true
    | Static_if_const t -> under t Mode.Morphism.const_is_static ~left:false
    | Const_if_static t -> under t Mode.Morphism.runtime_is_gc ~left:false
    | Axis (_, { txt = Var_bounded _; _ }) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.var_bounded_in_constraint))
    | Axis (_, { txt = Var_at _ | Meet_vars _; _ }) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.var_at_in_constraint))
    | Axis (_, { txt = Exclave _ | Bounded _; _ }) ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode Syntax.Mode_expr.inline_not_here))
    | Mode _ | Axis (_, { txt = Atoms _; _ }) | Meet_terms _ ->
      Error
        (Typecheck_error.create
           ~loc
           (Invalid_mode "a constraint on one axis relates two mode variables"))
  ;;

  (* Of ['a] or [..'r], bound by the annotation. *)
  let layout
    (vars : Annotation_vars.t)
    (var : Syntax.Mode_expr.Layout_var.t)
    ~loc
    =
    let unbound ~other_kind =
      error
        ~loc
        (Unbound_constrained_variable
           { var; other_kind; constraint_name = "pointer_free" })
    in
    let%map.Result ty =
      match var with
      | Row name ->
        (match Hashtbl.find vars.rows name with
         | Some row -> Ok (Type.TRecord { id = -1; row })
         | None -> unbound ~other_kind:(Hashtbl.mem vars.tys name))
      | Ty name ->
        (match Hashtbl.find vars.tys name with
         | Some ty -> Ok ty
         | None -> unbound ~other_kind:(Hashtbl.mem vars.rows name))
    in
    Var_layout.layout_of vars.layouts ty
  ;;

  (* [lower <= upper]: between variables, on every axis or the one named, or
     bounding a variable by the atoms, on their axes. *)
  let rec mode_constraint
    ~module_
    ~(local_lookup : Local_lookup.t)
    t
    (constraint_ : Syntax.Mode_expr.Constraint.t)
    ~loc
    : (unit, Typecheck_error.t) Result.t
    =
    let reason =
      Mode.Reason.create
        ~loc
        (sprintf
           "it is annotated %s"
           (Syntax.Mode_expr.Constraint.to_string constraint_))
    in
    let checked result =
      Result.map_error result ~f:(fun error ->
        Typecheck_error.create ~loc (Mode_error error))
    in
    match t, constraint_ with
    | Params _, Pointer_free var -> error ~loc (Pointer_free_in_declaration var)
    | Params _, Unsized var -> error ~loc (Unsized_in_declaration var)
    | Annotation vars, Pointer_free var ->
      let conflict =
        match var with
        | Ty name -> Hash_set.mem vars.unsized_tys name
        | Row name -> Hash_set.mem vars.unsized_rows name
      in
      if conflict
      then
        error
          ~loc
          (Invalid_mode
             (sprintf
                "%s cannot be both pointer_free and unsized"
                (Syntax.Mode_expr.Layout_var.to_string var)))
      else (
        (match var with
         | Ty name -> Hash_set.add vars.pointer_free_tys name
         | Row name -> Hash_set.add vars.pointer_free_rows name);
        match%bind.Result layout vars var ~loc with
        | Pointer_free -> Ok ()
        | Has_pointers ->
          error
            ~loc
            (Invalid_mode
               (sprintf
                  "%s has pointers, so is not pointer_free"
                  (Syntax.Mode_expr.Layout_var.to_string var)))
        | Depends layouts ->
          checked
            (List.fold_result layouts ~init:() ~f:(fun () layout ->
               Mode.Layout.bound_by layout reason)))
    | Annotation vars, Unsized var ->
      let unbound ~other_kind =
        error
          ~loc
          (Unbound_constrained_variable
             { var; other_kind; constraint_name = "unsized" })
      in
      let conflict_msg () =
        error
          ~loc
          (Invalid_mode
             (sprintf
                "%s cannot be both pointer_free and unsized"
                (Syntax.Mode_expr.Layout_var.to_string var)))
      in
      let already_sized_msg () =
        error
          ~loc
          (Invalid_mode
             (sprintf
                "%s is already constrained to be sized"
                (Syntax.Mode_expr.Layout_var.to_string var)))
      in
      (match var with
       | Ty name ->
         (match Hashtbl.find vars.tys name with
          | None -> unbound ~other_kind:(Hashtbl.mem vars.rows name)
          | Some ty ->
            if Hash_set.mem vars.pointer_free_tys name
            then conflict_msg ()
            else (
              match Type.canonical_ty ty with
              | TVar v when Type.Var.is_sized_ty v -> already_sized_msg ()
              | TVar v
                when List.exists (Type.Var.layouts v) ~f:(fun (_, layout) ->
                       Option.is_some (Mode.Layout.bound layout)) ->
                conflict_msg ()
              | _ ->
                Hashtbl.set vars.checked_unsized_tys ~key:name ~data:loc;
                Ok ()))
       | Row name ->
         (match Hashtbl.find vars.rows name with
          | None -> unbound ~other_kind:(Hashtbl.mem vars.tys name)
          | Some row ->
            if Hash_set.mem vars.pointer_free_rows name
            then conflict_msg ()
            else (
              match Type.canonical_row row with
              | RVar v when Type.Var.is_sized_row v -> already_sized_msg ()
              | RVar v
                when List.exists (Type.Var.layouts v) ~f:(fun (_, layout) ->
                       Option.is_some (Mode.Layout.bound layout)) ->
                conflict_msg ()
              | _ ->
                Hashtbl.set vars.checked_unsized_rows ~key:name ~data:loc;
                Ok ())))
    | _, Submode { lower; upper } -> submode t ~lower ~upper ~loc
    | Params _, Row_implicit { row; sig_path = _ } ->
      error ~loc (Row_implicit_in_declaration row)
    | Annotation vars, Row_implicit { row; sig_path } ->
      (match Hashtbl.find vars.rows row with
       | None ->
         error
           ~loc
           (Unbound_constrained_variable
              { var = Row row
              ; other_kind = Hashtbl.mem vars.tys row
              ; constraint_name = "implicit constraint"
              })
       | Some row_ty ->
         let%bind.Result sig_cn =
           match local_lookup.find_module_type sig_path.txt with
           | Found csig ->
             (match Compiled_sig.sig_origin csig with
              | Some (Named { name; _ }) -> Ok name
              | Some (Include_bundle _) | None ->
                (match Set.min_elt (Compiled_sig.named_sigs csig) with
                 | Some cn -> Ok cn
                 | None ->
                   Error
                     (Typecheck_error.create
                        ~loc:sig_path.loc
                        (Unbound_module_type sig_path.txt))))
           | Shadowed ->
             Error
               (Typecheck_error.create
                  ~loc:sig_path.loc
                  (Unbound_module_type sig_path.txt))
           | Not_found ->
             let%map.Result cn, _, _, _ =
               Module_scope.find_module_type
                 module_
                 sig_path.txt
                 ~loc:sig_path.loc
             in
             cn
         in
         let rec attach_tail (r : Type.row) =
           match Type.canonical_row r with
           | RVar v -> Type.Var.add_row_implicit v sig_cn
           | RExtend (_, _, _, _, _, rest) -> attach_tail rest
           | REmpty -> ()
         in
         attach_tail row_ty;
         Ok ())

  and submode t ~lower ~upper ~loc =
    let constraint_ : Syntax.Mode_expr.Constraint.t =
      Submode { lower; upper }
    in
    let reason =
      Mode.Reason.create
        ~loc
        (sprintf
           "it is annotated %s"
           (Syntax.Mode_expr.Constraint.to_string constraint_))
    in
    let bound (atoms : Syntax.Mode_expr.Atom.t list) ~(f : Bound.t) =
      List.fold_result atoms ~init:() ~f:(fun () atom ->
        let (T (axis, point)) = Mode_atoms.point atom in
        f.f axis point)
    in
    let checked result =
      Result.map_error result ~f:(fun error ->
        Typecheck_error.create ~loc (Mode_error error))
    in
    match t, lower, upper with
    | Params _, _, _ ->
      (match Option.first_some (term_var lower) (term_var upper) with
       | Some name -> error ~loc (Mode_variable_in_declaration name)
       | None ->
         error ~loc (Invalid_mode "a constraint must be on a mode variable"))
    | Annotation vars, Mode lower, Mode upper ->
      (match lower.txt, upper.txt with
       | (Exclave _ | Bounded _), _ | _, (Exclave _ | Bounded _) ->
         error ~loc (Invalid_mode Syntax.Mode_expr.inline_not_here)
       | Var_bounded _, _ | _, Var_bounded _ ->
         error ~loc (Invalid_mode Syntax.Mode_expr.var_bounded_in_constraint)
       | (Var_at _ | Meet_vars _), _ | _, (Var_at _ | Meet_vars _) ->
         error ~loc (Invalid_mode Syntax.Mode_expr.var_at_in_constraint)
       | Atoms _, Atoms _ ->
         error ~loc (Invalid_mode "a constraint must be on a mode variable")
       | Var lower_name, Var upper_name ->
         let%bind.Result lower = Annotation_vars.related vars lower_name ~loc in
         let%bind.Result upper = Annotation_vars.related vars upper_name ~loc in
         checked (Mode.Var.submode lower upper reason)
       | Var lower, Atoms atoms ->
         let%bind.Result var = Annotation_vars.related vars lower ~loc in
         checked
           (bound
              atoms
              ~f:
                { f = (fun axis point -> Mode.Var.at_most var axis point reason)
                })
       | Atoms atoms, Var upper ->
         let%bind.Result var = Annotation_vars.related vars upper ~loc in
         checked
           (bound
              atoms
              ~f:
                { f =
                    (fun axis point -> Mode.Var.at_least var axis point reason)
                }))
    | Annotation vars, Meet_terms (a, b), upper ->
      let%bind.Result () =
        Syntax.Mode_expr.Constraint.check constraint_
        |> Result.map_error ~f:(fun message ->
          Typecheck_error.create ~loc (Invalid_mode message))
      in
      let var : Syntax.Mode_expr.Term.t -> _ = function
        | Mode { txt = Var name; loc } | Axis (_, { txt = Var name; loc }) ->
          Annotation_vars.related vars name ~loc
        | _ ->
          error ~loc (Invalid_mode "`meet(...)` of terms meets mode variables")
      in
      let meets a b c =
        checked
          (match upper with
           | Axis (Stage, _) -> Mode.Var.submode_meets_on a b c Stage reason
           | Axis (Provenance, _) ->
             Mode.Var.submode_meets_on a b c Provenance reason
           | Axis (Locality, _) ->
             Mode.Var.submode_meets_on a b c Locality reason
           | Axis (Access, _) -> Mode.Var.submode_meets_on a b c Access reason
           | _ -> Mode.Var.submode_meets a b c reason)
      in
      (* [meet(a, b, c) <= d] holds just when some [p] has [meet(a, b) <= p] and
         [meet(p, c) <= d]. *)
      let rec operand : Syntax.Mode_expr.Term.t -> _ = function
        | Meet_terms (a, b) ->
          let p = Annotation_vars.fresh_mode vars in
          let%map.Result () = meet a b p in
          p
        | term -> var term
      and meet a b c =
        let%bind.Result a = operand a in
        let%bind.Result b = var b in
        meets a b c
      in
      let%bind.Result c = var upper in
      meet a b c
    | Annotation vars, lower, upper ->
      let%bind.Result () =
        Syntax.Mode_expr.Constraint.check constraint_
        |> Result.map_error ~f:(fun message ->
          Typecheck_error.create ~loc (Invalid_mode message))
      in
      let%bind.Result lowers = term vars lower ~loc in
      let%bind.Result uppers = term vars upper ~loc in
      checked
        (List.fold_result lowers ~init:() ~f:(fun () (lower, left) ->
           List.fold_result uppers ~init:() ~f:(fun () (upper, right) ->
             Mode.Var.relate
               lower
               (Mode.Morphism.compose left right)
               upper
               reason)))
  ;;
end

(* An expansion of an alias: [knot], linked to the alias's body once elaborated,
   stands for the expansion. Each alias is expanded once per (physical)
   arguments during one elaboration, so references to it share the knot, also
   while it is being expanded, which closes a cycle. As the knot is a [Link],
   traversals of the expansion's shared occurrences take it once. It is
   [Generic] until linked, but only reachable from the elaboration, which stops
   at its first error and is then dropped. *)
module Expansion = struct
  type t =
    { args : Type.arg list
    ; knot : (Type.ty, Nothing.t) Type.Var.t
    ; mutable expanded : bool
    ; mutable reached_back : bool
    }

  let same_args t args =
    List.equal
      (fun (arg1 : Type.arg) (arg2 : Type.arg) ->
        match arg1, arg2 with
        | ATy ty1, ATy ty2 -> phys_equal ty1 ty2
        | ARow row1, ARow row2 -> phys_equal row1 row2
        | AMode mode1, AMode mode2 -> Mode_arg.same mode1 mode2
        | (ATy _ | ARow _ | AMode _), _ -> false)
      t.args
      args
  ;;
end

(* Like [List.map] then [Result.all], but stops at the first error. *)
let map_result xs ~f =
  List.fold_result xs ~init:[] ~f:(fun ys x ->
    let%map.Result y = f x in
    y :: ys)
  |> Result.map ~f:List.rev
;;

(* An application's result is computed at run time, so never [const]: neither is
   an arrow's result, which printing then leaves unsaid. *)
let result_floor (side : Arrow_modes.Side.t) ~loc =
  let never_const =
    Typecheck_error.create
      ~loc
      (Invalid_mode "the result of a function is never const")
  in
  match side with
  | Fixed { stage = Const; _ } -> Error never_const
  | Fixed { stage = Portable | Nonportable; _ } -> Ok ()
  | Var var | Var_at { var; _ } ->
    Mode.Var.at_least
      var
      Stage
      Portable
      (Mode.Reason.create ~loc "it is the result of a function")
    |> Result.map_error ~f:(fun (_ : Mode.Error.t) -> never_const)
;;

(* A mode argument is at least what its parameter's uses need of it, as a
   function's result is never [const]. *)
let mode_args_at_floors (decl : Decl.t) args ~loc =
  if not (Lazy.is_val decl.params)
  then Ok ()
  else
    List.zip_exn (force decl.params) args
    |> List.fold_result ~init:() ~f:(fun () (param, (arg : Type.arg)) ->
      match param, arg with
      | Type.AMode (Var param), AMode arg ->
        let floor = Mode.Var.lower param in
        (match arg with
         | Fixed const ->
           if Mode.Axis.Stage.compare const.stage floor.stage >= 0
              && Mode.Axis.Provenance.compare const.provenance floor.provenance
                 >= 0
           then Ok ()
           else
             Error
               (Typecheck_error.create
                  ~loc
                  (Invalid_mode
                     (sprintf
                        "this mode argument of %s must be at least %s"
                        (Canonical_name.to_string decl.name)
                        (List.filter_opt
                           [ Option.some_if
                               (not
                                  (Mode.Axis.Stage.equal
                                     floor.stage
                                     Mode.Axis.Stage.min))
                               (Mode.Axis.Stage.sexp_of_t floor.stage)
                           ; Option.some_if
                               (not
                                  (Mode.Axis.Provenance.equal
                                     floor.provenance
                                     Mode.Axis.Provenance.min))
                               (Mode.Axis.Provenance.sexp_of_t floor.provenance)
                           ]
                         |> List.map
                              ~f:(Fn.compose String.lowercase Sexp.to_string)
                         |> String.concat ~sep:" "))))
         | Var var ->
           let reason =
             Mode.Reason.create
               ~loc
               (sprintf
                  "it is a mode argument of %s"
                  (Canonical_name.to_string decl.name))
           in
           (let%bind.Result () =
              Mode.Var.at_least var Stage floor.stage reason
            in
            Mode.Var.at_least var Provenance floor.provenance reason)
           |> Result.map_error ~f:(fun error ->
             Typecheck_error.create ~loc (Mode_error error)))
      | _ -> Ok ())
;;

let record_viewpoint t viewpoint =
  Hashtbl.set t.viewpoints ~key:(Module_scope.path viewpoint) ~data:viewpoint
;;

let viewpoint_path t viewpoint =
  record_viewpoint t viewpoint;
  Module_scope.path viewpoint
;;

let lookup_viewpoint t path = Option.bind path ~f:(Hashtbl.find t.viewpoints)

let viewed t ~viewpoint f =
  record_viewpoint t viewpoint;
  let outer = t.viewpoint in
  t.viewpoint <- Some viewpoint;
  Exn.protect ~f ~finally:(fun () -> t.viewpoint <- outer)
;;

let with_viewpoint t viewpoint f = viewed t ~viewpoint f

(* The error a declaration failed with, unless reported already. Reporting
   checks nothing (the seals it uses are run later, [Deferred_seals]), so the
   declaration's [failed] can be set from the witness after: nothing checks it
   again in between. *)
let report_failed ?report t ~wrap_error (error : Typecheck_error.t) =
  Typecheck_error.report_wrapped
    error
    ~report:(Option.value report ~default:t.report)
    ~wrap:wrap_error
;;

(* [decl] as [viewpoint] sees it, if a signature crossed to reach it declares it
   manifest, compatibly: as that signature writes it. *)
let seen_manifest (decl : Decl.t) ~viewpoint =
  match Module_scope.sig_manifest viewpoint decl.name with
  | Some (_, (sig_decl : Compiled_sig.Type_decl.t))
    when Compiled_sig.same_param_kinds sig_decl.decl.params (Decl.params decl)
    ->
    let own =
      match decl.compiled, decl.decl.kind with
      | Some { kind = Alias _; _ }, _ | None, Alias _ -> `Alias
      | Some { kind = Variant _; _ }, _ | None, Variant _ -> `Variant
      | Some { kind = Record _; _ }, _ | None, Record _ -> `Record
      | Some { kind = Abstract | Abstract_unsized; _ }, _
      | None, (Abstract | Abstract_unsized | Splice _ | Malformed _) ->
        `Abstract
    in
    (match sig_decl.decl.kind, own with
     | Alias _, (`Alias | `Variant | `Record)
     | Variant _, `Variant
     | Record _, `Record -> Some sig_decl
     | _ -> None)
  | Some _ | None -> None
;;

(* [decl], if compiled, as the signature [viewpoint] sees it through declares it
   manifest ([seen_manifest]). *)
let seen_compiled (decl : Decl.t) ~viewpoint =
  match decl.compiled, seen_manifest decl ~viewpoint with
  | Some _, Some seen -> { decl with compiled = Some seen.decl }
  | (Some _ | None), _ -> decl
;;

(* The expansion of [decl] applied to [args] as the signature [viewpoint] sees
   it through writes it, if one declares it a manifest alias. *)
let seen_alias t (decl : Decl.t) ~viewpoint ~args =
  match
    Option.map (seen_manifest decl ~viewpoint) ~f:(fun seen -> seen.decl)
  with
  | Some { params; kind = Alias body; _ }
    when List.length params = List.length args ->
    Some
      (Compiled_sig.substitute_params t.fresh ~params ~args body
       |> subst_active_implicit_modes t)
  | Some _ | None -> None
;;

(* Whether [decl] is an alias as [viewpoint] sees it. *)
let seen_as_alias (decl : Decl.t) ~viewpoint =
  match seen_manifest decl ~viewpoint, decl.decl.kind with
  | Some { decl = { kind = Alias _; _ }; _ }, _ | None, Alias _ -> true
  | ( Some
        { decl =
            { kind = Variant _ | Record _ | Abstract | Abstract_unsized; _ }
        ; _
        }
    , _ )
  | ( None
    , ( Variant _
      | Record _
      | Abstract
      | Abstract_unsized
      | Splice _
      | Malformed _ ) ) -> false
;;

let extend_local_lookup
  (base : Local_lookup.t)
  ~name
  ~(mod_handle : Local_lookup.Module.t)
  : Local_lookup.t
  =
  let path_names (path : Syntax.Decl_path.t) =
    match path with
    | Path segments -> Syntax.Path.names segments
    | Root _ | Resolved _ | Resolved_module _ -> None
  in
  let rec descend_mod (m : Local_lookup.Module.t) = function
    | [] -> Some m
    | seg :: rest ->
      Option.bind (m.find_submodule seg) ~f:(fun sub -> descend_mod sub rest)
  in
  let find_in_mod (m : Local_lookup.Module.t) = function
    | [] -> None
    | [ tname ] -> m.find_type tname
    | segs ->
      let rev = List.rev segs in
      let tname = List.hd_exn rev in
      let mods = List.rev (List.tl_exn rev) in
      Option.bind (descend_mod m mods) ~f:(fun sub -> sub.find_type tname)
  in
  { find_type =
      (fun path ->
        match path_names path with
        | Some (first :: (_ :: _ as rest)) when String.equal first name ->
          (match find_in_mod mod_handle rest with
           | Some cn -> Found cn
           | None -> Shadowed)
        | _ -> base.find_type path)
  ; find_module =
      (fun path ->
        match path with
        | Resolved_module mp when Module_path.equal mp mod_handle.path ->
          Found mod_handle
        | _ ->
          (match path_names path with
           | Some (first :: rest) when String.equal first name ->
             (match descend_mod mod_handle rest with
              | Some m -> Found m
              | None -> Shadowed)
           | _ -> base.find_module path))
  ; find_module_type =
      (fun path ->
        match path_names path with
        | Some (first :: _ :: _) when String.equal first name -> Shadowed
        | _ -> base.find_module_type path)
  ; implicit_instance = base.implicit_instance
  }
;;

let find_implicit_type_param
  ?(instance : Implicit_instance.t option)
  t
  module_
  name
  =
  List.find_map (implicit_param_owners ?instance module_) ~f:(fun owner ->
    Option.bind (Hashtbl.find t.implicit_type_params owner) ~f:(fun params ->
      List.find_map params ~f:(function
        | Implicit_param.Ty (pname, cn, ty) when String.equal pname name ->
          Some
            (Option.bind instance ~f:(fun i -> Map.find i.tys cn)
             |> Option.value ~default:ty)
        | Implicit_param.Ty _ | Implicit_param.Mode _ -> None)))
;;

let decl_param_map t (decl : Decl.t) ~params =
  let base = Decl.param_map decl ~params in
  let active = current_active_implicit_modes t in
  List.fold
    (Module_scope.enclosing_implicit_type_param_owners decl.module_)
    ~init:base
    ~f:(fun acc owner ->
      match Hashtbl.find t.implicit_type_params owner with
      | None -> acc
      | Some iparams ->
        List.fold iparams ~init:acc ~f:(fun acc -> function
          | Implicit_param.Ty _ -> acc
          | Implicit_param.Mode (pname, mv) ->
            let mv =
              Map.find active.by_id (Mode.Var.id mv) |> Option.value ~default:mv
            in
            if Map.mem acc pname
            then acc
            else Map.set acc ~key:pname ~data:(Type.AMode (Mode_arg.Var mv))))
;;

(* Each elaborates to the type and the syntax with each type it names by its
   canonical name ([Resolved]), so that it names the same types wherever it is. *)
let rec elaborate'
  ?(local_lookup = Local_lookup.empty)
  ?(allow_implicit = false)
  ?(curried = Arrow_modes.default_const)
  ?(captured = [])
  t
  module_
  vars
  ~splices
  ~expansions
  (expr : Type_expr.t)
  : (Type.ty * Type_expr.t, Typecheck_error.t) Result.t
  =
  let elaborate =
    elaborate' ~local_lookup t module_ vars ~splices ~expansions
  in
  let elaborate_top =
    elaborate' ~local_lookup ~allow_implicit t module_ vars ~splices ~expansions
  in
  let elaborate_row ?allow_mut row =
    elaborate_row
      ~local_lookup
      ?allow_mut
      t
      module_
      vars
      ~splices
      ~expansions
      row
  in
  let loc = expr.loc in
  let side (ty : Type_expr.t) ~default ~elaborate =
    match ty.txt with
    | Moded (inner, mode) ->
      let%bind.Result elaborated, syntax = elaborate inner in
      let%map.Result side = Vars.mode_side vars mode ~default in
      elaborated, side, { ty with txt = Type_expr.Moded (syntax, mode) }
    | _ ->
      let%map.Result elaborated, syntax = elaborate ty in
      elaborated, Vars.unwritten vars ~default ~loc:ty.loc, syntax
  in
  let frame (written : Type_expr.Frame.t option) =
    match written with
    | Some (Type ty) ->
      let%map.Result ty, syntax = elaborate ty in
      ty, Some (Type_expr.Frame.Type syntax)
    | None ->
      let%map.Result ty = Vars.frame_wildcard vars ~ability:Opaque ~loc in
      ty, written
    | Some (Wildcard ability) ->
      let%map.Result ty = Vars.frame_wildcard vars ~ability ~loc in
      ty, written
  in
  let%map.Result ty, txt =
    match expr.txt with
    | Wildcard ->
      let%map.Result ty = Vars.ty_wildcard vars ~loc in
      ty, expr.txt
    | Var name ->
      let shadowed_by_param =
        match vars with
        | Vars.Params params -> Map.mem params name
        | Vars.Annotation _ -> false
      in
      if shadowed_by_param
      then (
        let%map.Result ty = Vars.ty vars name ~loc in
        ty, expr.txt)
      else (
        match
          find_implicit_type_param
            ?instance:local_lookup.implicit_instance
            t
            module_
            name
        with
        | Some rigid_ty -> Ok (rigid_ty, expr.txt)
        | None ->
          let%map.Result ty = Vars.ty vars name ~loc in
          ty, expr.txt)
    | Con (path, args) ->
      elaborate_con
        ~local_lookup
        t
        module_
        vars
        ~splices
        ~expansions
        path
        args
        ~loc
    | Arrow (ty1, ty2) ->
      let default = Arrow_modes.default_const in
      let%bind.Result ty1, side1, syntax1 = side ty1 ~default ~elaborate in
      (* A curried arrow's partial applications hold the arguments so far on its
         result spine, as in OxCaml, whether its results are written with modes
         or not. Written with a mode, its unwritten axes are the arguments'
         join. *)
      let captured = captured @ [ side1 ] in
      let var_bounds var = Mode.Var.lower var, Mode.Var.upper var in
      let%bind.Result ty2, side2, curry, syntax2 =
        match ty2.txt with
        | Arrow _ | Curried_arrow _ ->
          (* A named argument adds nothing: its locality isn't known. *)
          let curried = Arrow_modes.join_known curried side1 ~var:var_bounds in
          let%map.Result elaborated, syntax =
            elaborate'
              ~local_lookup
              ~curried
              ~captured
              t
              module_
              vars
              ~splices
              ~expansions
              ty2
          in
          let side2, curry =
            Vars.partial vars ~curried ~captured ~loc:ty2.loc
          in
          elaborated, side2, curry, syntax
        | Moded (({ txt = Arrow _ | Curried_arrow _; _ } as inner), mode) ->
          let curried = Arrow_modes.join_known curried side1 ~var:var_bounds in
          let%bind.Result side2 = Vars.mode_side vars mode ~default:curried in
          let curried =
            Arrow_modes.override_known curried side2 ~var:var_bounds
          in
          let%map.Result elaborated, syntax =
            elaborate'
              ~local_lookup
              ~curried
              ~captured
              t
              module_
              vars
              ~splices
              ~expansions
              inner
          in
          ( elaborated
          , side2
          , Vars.curry vars ~res:side2 ~curried_result:false ~loc:ty2.loc
          , { ty2 with txt = Type_expr.Moded (syntax, mode) } )
        | _ ->
          let%map.Result elaborated, side2, syntax =
            side ty2 ~default ~elaborate
          in
          ( elaborated
          , side2
          , Vars.curry vars ~res:side2 ~curried_result:false ~loc:ty2.loc
          , syntax )
      in
      let%map.Result () = result_floor side2 ~loc:syntax2.loc in
      ( Type.TArrow (ty1, ty2, { arg = side1; res = side2; curry })
      , Type_expr.Arrow (syntax1, syntax2) )
    | Curried_arrow (ty1, mode, ty2) ->
      (match vars with
       | Params _ ->
         Error
           (Typecheck_error.create
              ~loc:mode.loc
              (Invalid_mode
                 "a curried arrow mode (`-> @(...)`) is not allowed in a \
                  declaration"))
       | Annotation { signature = false; _ } ->
         Error
           (Typecheck_error.create
              ~loc:mode.loc
              (Invalid_mode
                 "a curried arrow mode (`-> @(...)`) is only allowed in a \
                  signature"))
       | Annotation { signature = true; _ } ->
         (match ty2.txt with
          | Arrow _ | Curried_arrow _ ->
            let default = Arrow_modes.default_const in
            let%bind.Result ty1, side1, syntax1 =
              match ty1.txt with
              | Moded (inner, arg_mode) ->
                let%bind.Result elaborated, syntax = elaborate inner in
                let%map.Result side = Vars.mode_side vars arg_mode ~default in
                ( elaborated
                , side
                , { ty1 with txt = Type_expr.Moded (syntax, arg_mode) } )
              | _ ->
                let%map.Result elaborated, syntax = elaborate ty1 in
                elaborated, Vars.unwritten vars ~default ~loc:ty1.loc, syntax
            in
            let var_bounds var = Mode.Var.lower var, Mode.Var.upper var in
            let curried_default =
              Arrow_modes.join_known curried side1 ~var:var_bounds
            in
            let%bind.Result side2 =
              Vars.mode_side vars mode ~default:curried_default
            in
            let curried =
              Arrow_modes.override_known curried_default side2 ~var:var_bounds
            in
            let%bind.Result ty2, syntax2 =
              elaborate'
                ~local_lookup
                ~curried
                ~captured:(captured @ [ side1 ])
                t
                module_
                vars
                ~splices
                ~expansions
                ty2
            in
            let%map.Result () = result_floor side2 ~loc:mode.loc in
            ( Type.TArrow
                ( ty1
                , ty2
                , { arg = side1
                  ; res = side2
                  ; curry =
                      Vars.curry
                        vars
                        ~res:side2
                        ~curried_result:true
                        ~loc:mode.loc
                  } )
            , Type_expr.Curried_arrow (syntax1, mode, syntax2) )
          | _ ->
            Error
              (Typecheck_error.create
                 ~loc:mode.loc
                 (Invalid_mode
                    "a curried arrow mode (`-> @(...)`) must be followed by \
                     another arrow"))))
    | Tuple tys ->
      let%map.Result tys = map_result tys ~f:elaborate in
      let tys, syntax = List.unzip tys in
      Type.TTuple tys, Type_expr.Tuple syntax
    | Code { inner; context } ->
      let default = Arrow_modes.default_const in
      let%bind.Result inner, mode, inner_syntax =
        match inner.txt with
        | Moded (ty, written) ->
          let%bind.Result elaborated, syntax = elaborate ty in
          let%map.Result mode = Vars.mode_side vars written ~default in
          ( elaborated
          , mode
          , { inner with txt = Type_expr.Moded (syntax, written) } )
        | _ ->
          let%map.Result elaborated, syntax = elaborate inner in
          elaborated, Vars.unwritten vars ~default ~loc:inner.loc, syntax
      in
      let%map.Result context, context_syntax = elaborate_row context in
      ( Type.TCode { inner; context; mode }
      , Type_expr.Code { inner = inner_syntax; context = context_syntax } )
    | Record row ->
      let%bind.Result row, syntax = elaborate_row row ~allow_mut:false in
      let%map.Result () = in_record t row ~loc in
      Fresh.record t.fresh row, Type_expr.Record syntax
    | Variant row ->
      let%bind.Result row, syntax = elaborate_row row ~allow_mut:false in
      let%map.Result () = in_record t row ~loc in
      Fresh.variant t.fresh row, Type_expr.Variant syntax
    | Splice e when splices ->
      let%bind.Result generated = evaluate_splice t module_ e ~loc in
      let%map.Result ty, syntax =
        elaborate generated
        |> Result.map_error ~f:(fun error ->
          Typecheck_error.create
            ~loc
            (In_type_splice { generated; error = error.kind }))
      in
      ty, syntax.txt
    | Splice _ -> Error (Typecheck_error.create ~loc Misplaced_type_splice)
    | Mut _ | Immut _ | Maybe_mut _ | Write_mode _ ->
      Error (Typecheck_error.create ~loc Misplaced_mut)
    | Maybe_present _ -> Error (Typecheck_error.create ~loc Misplaced_presence)
    | Recursive (body, ({ txt = name; loc = var_loc } as var)) ->
      let%bind.Result recursive = Vars.ty vars name ~loc:var_loc in
      let%bind.Result ty, syntax = elaborate body in
      let%bind.Result () =
        let occurs : unit Type.Iter.t =
          { ty =
              (fun ~guarded:_ var ->
                match Type.canonical_ty recursive with
                | TVar recursive when phys_equal var recursive -> Error ()
                | _ -> Ok ())
          ; row = (fun ~guarded:_ _ -> Ok ())
          ; presence = (fun ~guarded:_ _ -> Ok ())
          ; mode = (fun _ -> Ok ())
          }
        in
        match Type.canonical_ty recursive, Type.iter_ty occurs ty with
        | _, Error () -> Ok ()
        | TVar _, Ok () ->
          Error (Typecheck_error.create ~loc:var_loc (Not_recursive name))
        (* Named by an earlier [as]: this one only equates the types. *)
        | _, Ok () -> Ok ()
      in
      let%map.Result () =
        Unify.unify_ty t.fresh ~ty1:recursive ~ty2:ty
        |> Result.map_error ~f:(Typecheck_error.unification_error ~loc)
      in
      ty, Type_expr.Recursive (syntax, var)
    | Bounded (ty, bounds) ->
      let%bind.Result ty, syntax = elaborate_top ty in
      let%map.Result bounds =
        map_result
          bounds
          ~f:(elaborate_bound ~local_lookup t module_ vars ~splices ~expansions)
      in
      ty, Type_expr.Bounded (syntax, bounds)
    | Moded (_, mode) ->
      Error
        (Typecheck_error.create
           ~loc:mode.loc
           (Invalid_mode
              "a mode is only written on a function type's argument or result, \
               a code type's value, or a context entry"))
    | Constrained (ty, constraints) ->
      (match vars with
       | Annotation av ->
         Annotation_vars.register_unsized_constraints av constraints
       | Params _ -> ());
      let%bind.Result ty, syntax = elaborate_top ty in
      let%map.Result () =
        List.fold_result constraints ~init:() ~f:(fun () constraint_ ->
          Vars.mode_constraint
            ~module_
            ~local_lookup
            vars
            constraint_
            ~loc:
              (match constraint_ with
               | Submode { lower; upper } ->
                 Loc.merge (Vars.term_loc lower) (Vars.term_loc upper)
               | Pointer_free _ | Unsized _ | Row_implicit _ -> loc))
      in
      ty, Type_expr.Constrained (syntax, constraints)
    | Modality _ -> Error (Typecheck_error.create ~loc Misplaced_modality)
    | Implicit_arrow (param_name, mty, body) ->
      if not allow_implicit
      then Error (Typecheck_error.create ~loc Misplaced_implicit_arrow)
      else (
        let viewpoint = Option.value t.viewpoint ~default:module_ in
        let enclosing = enclosing_of_vars ~local_lookup t vars in
        let%bind.Result implicit_sig, _compiled, mod_handle =
          t.implicit_sig_elaborate
            ~module_
            ~viewpoint
            ~enclosing:(Some enclosing)
            ~local_lookup
            ~param_name:param_name.txt
            mty
            ~loc:mty.loc
        in
        let local_lookup' =
          extend_local_lookup local_lookup ~name:param_name.txt ~mod_handle
        in
        let%map.Result body_ty, body_syntax =
          elaborate'
            ~local_lookup:local_lookup'
            ~allow_implicit:true
            t
            module_
            vars
            ~splices
            ~expansions
            body
        in
        ( Type.TImplicit { param = implicit_sig; body = body_ty }
        , Type_expr.Implicit_arrow (param_name, mty, body_syntax) ))
    | Package mty ->
      let viewpoint = Option.value t.viewpoint ~default:module_ in
      let enclosing = enclosing_of_vars ~local_lookup t vars in
      let%map.Result psig =
        t.package_elaborate
          ~module_
          ~viewpoint
          ~enclosing:(Some enclosing)
          ~local_lookup
          mty
          ~loc
      in
      Type.TPackage psig, Type_expr.Package mty
    | Coroutine { arg; yield; ret; frame = written_frame } ->
      let default = Arrow_modes.default_const in
      let%bind.Result arg, arg_mode, arg_syntax =
        side arg ~default ~elaborate
      in
      let%bind.Result yield, yield_mode, yield_syntax =
        side yield ~default ~elaborate
      in
      let%bind.Result ret, ret_mode, ret_syntax =
        side ret ~default ~elaborate
      in
      let%bind.Result () = result_floor yield_mode ~loc:yield_syntax.loc in
      let%bind.Result () = result_floor ret_mode ~loc:ret_syntax.loc in
      let%map.Result frame, frame_syntax = frame written_frame in
      ( Type.TCoroutine
          { arg
          ; yield
          ; ret
          ; frame
          ; modes = { arg = arg_mode; yield = yield_mode; ret = ret_mode }
          }
      , Type_expr.Coroutine
          { arg = arg_syntax
          ; yield = yield_syntax
          ; ret = ret_syntax
          ; frame = frame_syntax
          } )
    | Unboxed_arrow { arg; ret; frame = written_frame } ->
      let default = Arrow_modes.default_const in
      let%bind.Result arg, arg_mode, arg_syntax =
        side arg ~default ~elaborate
      in
      let%bind.Result yield, yield_mode, yield_syntax =
        side ret ~default ~elaborate
      in
      let%bind.Result () = result_floor yield_mode ~loc:yield_syntax.loc in
      let%map.Result frame, frame_syntax = frame written_frame in
      ( Type.TCoroutine
          { arg
          ; yield
          ; ret = Type.never
          ; frame
          ; modes =
              Coroutine_modes.unboxed_closure ~arg:arg_mode ~yield:yield_mode
          }
      , Type_expr.Unboxed_arrow
          { arg = arg_syntax; ret = yield_syntax; frame = frame_syntax } )
  in
  ty, { expr with txt }

and enclosing_of_vars ~local_lookup:outer_local_lookup t (vars : Vars.t)
  : Enclosing_vars.t
  =
  { elaborate =
      (fun ?local_lookup module_ ~viewpoint ~params expr ->
        let local_lookup =
          Option.value local_lookup ~default:outer_local_lookup
        in
        let vars' : Vars.t =
          match vars with
          | Params outer ->
            Params
              (Map.merge_skewed outer params ~combine:(fun ~key:_ _ inner ->
                 inner))
          | Annotation av ->
            if Map.is_empty params
            then Annotation av
            else (
              let overlaid =
                Annotation_vars.create
                  ~signature:av.signature
                  t
                  ~module_:av.module_
                  ~rank:av.rank
              in
              Hashtbl.iteri av.tys ~f:(fun ~key ~data ->
                Hashtbl.set overlaid.tys ~key ~data);
              Hashtbl.iteri av.rows ~f:(fun ~key ~data ->
                Hashtbl.set overlaid.rows ~key ~data);
              Hashtbl.iteri av.presences ~f:(fun ~key ~data ->
                Hashtbl.set overlaid.presences ~key ~data);
              Hashtbl.iteri av.modes ~f:(fun ~key ~data ->
                Hashtbl.set overlaid.modes ~key ~data);
              Hash_set.iter
                av.unsized_tys
                ~f:(Hash_set.add overlaid.unsized_tys);
              Hash_set.iter
                av.unsized_rows
                ~f:(Hash_set.add overlaid.unsized_rows);
              Hash_set.iter
                av.pointer_free_tys
                ~f:(Hash_set.add overlaid.pointer_free_tys);
              Hash_set.iter
                av.pointer_free_rows
                ~f:(Hash_set.add overlaid.pointer_free_rows);
              Map.iteri params ~f:(fun ~key ~data ->
                match data with
                | Type.ATy ty -> Hashtbl.set overlaid.tys ~key ~data:ty
                | ARow row -> Hashtbl.set overlaid.rows ~key ~data:row
                | AMode (Var v) -> Hashtbl.set overlaid.modes ~key ~data:v
                | AMode (Fixed _) -> ());
              Annotation overlaid)
        in
        let%map.Result ty, _ =
          viewed t ~viewpoint (fun () ->
            elaborate'
              ~local_lookup
              t
              module_
              vars'
              ~splices:false
              ~expansions:(Canonical_name.Table.create ())
              expr)
        in
        ty)
  }

(* A row variable named in a code context may be in a record's too, and a row
   argument may be [mut], so a record's row may have been given assigned
   entries. *)
and in_record t row ~loc =
  Unify.in_record t.fresh row
  |> Result.map_error ~f:(Typecheck_error.unification_error ~loc)

(* Entries are [mut] only in contexts, and in row arguments, which may be. *)
and elaborate_row
  ?(local_lookup = Local_lookup.empty)
  ?(allow_mut = true)
  t
  module_
  vars
  ~splices
  ~expansions
  (row : Type_expr.row)
  : (Type.row * Type_expr.row, Typecheck_error.t) Result.t
  =
  (* A signature's rows may give a label more than once, as inferred ones do:
     the first entry shadows the others. *)
  let allow_duplicates =
    match vars with
    | Annotation vars -> vars.signature
    | Params _ -> false
  in
  let rec go (row : Type_expr.row) ~seen =
    let%map.Result elaborated, txt =
      match row.txt with
      | Empty -> Ok (Type.REmpty, row.txt)
      | (Extend ({ txt = name; loc }, _, _) | Absent ({ txt = name; loc }, _))
        when (not allow_duplicates) && Set.mem seen name ->
        Error (Typecheck_error.create ~loc (Duplicate_row_entry name))
      | Absent (({ txt = name; loc = _ } as label), rest) ->
        let%map.Result rest, rest_syntax = go rest ~seen:(Set.add seen name) in
        (* The type of an absent entry never matters. *)
        ( Type.RExtend (name, Absent, Absent, None, TTuple [], rest)
        , Type_expr.Absent (label, rest_syntax) )
      | Extend (({ txt = name; loc = _ } as label), entry, rest) ->
        let elaborate_entry (inner : Type_expr.t) =
          if not allow_mut
          then (
            let%map.Result ty, syntax =
              elaborate' ~local_lookup t module_ vars ~splices ~expansions inner
            in
            None, ty, syntax)
          else (
            let vars : Vars.t =
              match vars with
              | Annotation annotation_vars ->
                Annotation
                  { annotation_vars with
                    relation =
                      Mode_relation.of_row
                        annotation_vars.relation
                        ~context:true
                  }
              | Params _ -> vars
            in
            let default = Arrow_modes.default_const in
            let read_part (ty_expr : Type_expr.t) =
              match ty_expr.txt with
              | Moded (base, written) ->
                let%bind.Result ty, syntax =
                  elaborate'
                    ~local_lookup
                    t
                    module_
                    vars
                    ~splices
                    ~expansions
                    base
                in
                let%map.Result read = Vars.mode_side vars written ~default in
                ( read
                , ty
                , { ty_expr with txt = Type_expr.Moded (syntax, written) } )
              | _ ->
                let%map.Result ty, syntax =
                  elaborate'
                    ~local_lookup
                    t
                    module_
                    vars
                    ~splices
                    ~expansions
                    ty_expr
                in
                Vars.unwritten vars ~default ~loc:ty_expr.loc, ty, syntax
            in
            match inner.txt with
            | Write_mode (base, written_write) ->
              let%bind.Result read, ty, base_syntax = read_part base in
              let%map.Result write =
                Vars.mode_side vars written_write ~default
              in
              ( Some (Entry_modes.create ~read ~write)
              , ty
              , { inner with
                  txt = Type_expr.Write_mode (base_syntax, written_write)
                } )
            | _ ->
              let%map.Result read, ty, syntax = read_part inner in
              Some (Entry_modes.same_mode read), ty, syntax)
        in
        let%bind.Result (presence : Type.presence), entry, present =
          match entry.txt with
          | Maybe_present (({ txt = var; loc } as written), inner) ->
            let%map.Result presence = Vars.presence vars var ~loc in
            ( presence
            , inner
            , fun (syntax : Type_expr.t) ->
                { entry with txt = Type_expr.Maybe_present (written, syntax) } )
          | _ -> Ok (Type.Present, entry, Fn.id)
        in
        let marked (assigned : Type.presence) inner ~mark =
          let%map.Result mode, ty, inner_syntax = elaborate_entry inner in
          assigned, mode, ty, { entry with txt = mark inner_syntax }
        in
        let%bind.Result (assigned : Type.presence), mode, ty, ty_syntax =
          match entry.txt with
          | Mut inner when allow_mut ->
            marked Present inner ~mark:(fun ty -> Type_expr.Mut ty)
          | Immut inner when allow_mut ->
            marked Absent inner ~mark:(fun ty -> Type_expr.Immut ty)
          | Maybe_mut (({ txt = var; loc } as written), inner) when allow_mut ->
            let%bind.Result assigned = Vars.presence vars var ~loc in
            marked assigned inner ~mark:(fun ty ->
              Type_expr.Maybe_mut (written, ty))
          | _ ->
            let%map.Result mode, ty, ty_syntax = elaborate_entry entry in
            ( (if allow_mut then Vars.assigned vars else Type.Absent)
            , mode
            , ty
            , ty_syntax )
        in
        let%map.Result rest, rest_syntax = go rest ~seen:(Set.add seen name) in
        ( Type.RExtend (name, presence, assigned, mode, ty, rest)
        , Type_expr.Extend (label, present ty_syntax, rest_syntax) )
      | Var { txt = name; loc } ->
        let%map.Result var = Vars.row vars name ~loc in
        var, row.txt
    in
    elaborated, { row with txt }
  in
  go row ~seen:String.Set.empty

(* Through the unifier, so as inference makes the bound. *)
and elaborate_bound
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  vars
  ~splices
  ~expansions
  (bound : Type_expr.Bound.t)
  : (Type_expr.Bound.t, Typecheck_error.t) Result.t
  =
  let loc = bound.loc in
  let elaborate =
    elaborate' ~local_lookup t module_ vars ~splices ~expansions
  in
  let unification result =
    Result.map_error result ~f:(Typecheck_error.unification_error ~loc)
  in
  let guard_presence : Syntax.Name.t option -> _ = function
    | None -> Ok Type.Present
    | Some { txt; loc } -> Vars.presence vars txt ~loc
  in
  let%bind.Result rank =
    match vars with
    | Annotation vars -> Ok vars.rank
    | Params _ ->
      raise_s [%message "Type_env: bounds are only parsed on a [val]'s type"]
  in
  let elaborate_locks locks =
    map_result
      locks
      ~f:
        (fun
          (lock : Type_expr.Bound.Lock.t Located.t)
          : (Mode.Lock_chain.Lock.t, _) Result.t
        ->
        match lock.txt with
        | Closure mode ->
          let default = Arrow_modes.default_const in
          let%map.Result side =
            match mode with
            | Some mode -> Vars.mode_side vars mode ~default
            | None -> Ok (Vars.unwritten vars ~default ~loc:lock.loc)
          in
          Mode.Lock_chain.Lock.Closure
            (Arrow_modes.Side.to_var (Fresh.modes t.fresh) ~rank side)
        | Region -> Ok Region
        | Exclave -> Ok Exclave)
  in
  let%map.Result txt =
    match bound.txt with
    | Row_bound { lower; upper; except; locks } ->
      let%bind.Result lower_row, lower =
        elaborate_row ~local_lookup t module_ vars ~splices ~expansions lower
      in
      let%bind.Result upper_row, upper =
        elaborate_row ~local_lookup t module_ vars ~splices ~expansions upper
      in
      let%bind.Result elaborated_locks = elaborate_locks locks in
      let%map.Result () =
        Unify.constrain_row
          ~locks:elaborated_locks
          ~loc
          t.fresh
          ~row:lower_row
          ~bound:upper_row
          ~shadowed:
            (String.Set.of_list
               (List.map except ~f:(fun (name : Syntax.Name.t) -> name.txt)))
        |> unification
      in
      Type_expr.Bound.Row_bound { lower; upper; except; locks }
    | Presence_bound { lower; upper } ->
      let%bind.Result lower_presence =
        Vars.presence vars lower.txt ~loc:lower.loc
      in
      let%bind.Result upper_presence =
        Vars.presence vars upper.txt ~loc:upper.loc
      in
      let%map.Result () =
        match
          Unify.presence_at_most
            t.fresh
            ~presence:lower_presence
            ~bound:upper_presence
        with
        | Ok () -> Ok ()
        | Error Conflict ->
          Error (Typecheck_error.create ~loc Contradictory_bound)
        | Error (Unification error) -> unification (Error error)
      in
      bound.txt
    | Equal { guard; left; right } ->
      let%bind.Result presence = guard_presence guard in
      let%bind.Result ty1, left = elaborate left in
      let%bind.Result ty2, right = elaborate right in
      let%map.Result () =
        Unify.unify_if_present t.fresh ~presence ~ty1 ~ty2 |> unification
      in
      Type_expr.Bound.Equal { guard; left; right }
    | Assign { guard; name; ty; inner; outer; locks } ->
      let%bind.Result assigned = guard_presence guard in
      let%bind.Result elaborated_ty, ty = elaborate ty in
      let default = Arrow_modes.default_const in
      let%bind.Result inner_side = Vars.mode_side vars inner ~default in
      let%bind.Result outer_side = Vars.mode_side vars outer ~default in
      let%bind.Result elaborated_locks = elaborate_locks locks in
      let%map.Result () =
        let viewpoint =
          Some (viewpoint_path t (Option.value t.viewpoint ~default:module_))
        in
        Unify.constrain_if_assigned
          t.fresh
          ~assigned
          { name = name.txt
          ; ty = elaborated_ty
          ; outer = outer_side
          ; inner = inner_side
          ; locks = elaborated_locks
          ; loc
          ; viewpoint
          }
        |> unification
      in
      Type_expr.Bound.Assign { guard; name; ty; inner; outer; locks }
  in
  { bound with txt }

and elaborate_con
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  vars
  ~splices
  ~expansions
  ({ txt = path; loc = path_loc } as located_path : Decl_path.t Located.t)
  args
  ~loc
  =
  let error ~loc kind = Error (Typecheck_error.create ~loc kind) in
  let%bind.Result decl, reflected =
    find_type ~local_lookup t module_ path ~loc:path_loc
  in
  let%bind.Result () =
    match Decl.failed_witness decl with
    | Some reported -> Error (Typecheck_error.already_reported reported)
    | None -> Ok ()
  in
  let args, sugar =
    match
      Option.bind (Builtin_type.find decl.name) ~f:(fun b -> b.mode_sugar)
    with
    | Some { arity; default } -> Ptr_sugar.desugar args ~arity ~default ~loc
    | None -> args, Ptr_sugar.Args
  in
  let expected = List.length decl.decl.params in
  let got = List.length args in
  let%bind.Result () =
    if expected = got
    then Ok ()
    else error ~loc (Type_arity_mismatch { type_name = path; expected; got })
  in
  let%bind.Result args =
    map_result (List.zip_exn decl.decl.params args) ~f:(fun (param, arg) ->
      match param.txt, resolve_arg param.txt arg with
      | _, Some (Ty ty) ->
        let%map.Result ty, syntax =
          elaborate' ~local_lookup t module_ vars ~splices ~expansions ty
        in
        Type.ATy ty, Type_expr.Ty syntax
      (* [{...}] parses as a row, but is a record type for a type parameter. *)
      | (Ty _ | Unsized_ty _), Some (Row row) ->
        let%map.Result row, syntax =
          elaborate_row
            ~local_lookup
            ~allow_mut:false
            t
            module_
            vars
            ~splices
            ~expansions
            row
        in
        Type.ATy (Fresh.record t.fresh row), Type_expr.Row syntax
      | (Row _ | Mode _), Some (Row row) ->
        let%map.Result row, syntax =
          elaborate_row ~local_lookup t module_ vars ~splices ~expansions row
        in
        Type.ARow row, Type_expr.Row syntax
      | _, Some (Mode mode) ->
        let%map.Result mode_arg = Vars.mode_arg vars mode in
        Type.AMode mode_arg, Type_expr.Mode mode
      | _, None ->
        error
          ~loc:(arg_loc arg)
          (Type_arg_kind_mismatch { type_name = path; param = param.txt }))
  in
  let args, args_syntax = List.unzip args in
  let syntax =
    Type_expr.Con
      ( { located_path with txt = Decl_path.resolved reflected }
      , Ptr_sugar.resugar sugar args_syntax )
  in
  let%bind.Result () = mode_args_at_floors decl args ~loc in
  let%map.Result ty =
    let viewpoint = Option.value t.viewpoint ~default:module_ in
    match (seen_compiled decl ~viewpoint).compiled with
    | Some { params; kind = Alias body; _ } ->
      if (not (Module_path.mentions_self decl.name.module_))
         && (not (Module_path.is_local decl.name.module_))
         && Module_scope.Type_visibility.is_abstract
              (Module_scope.type_visibility viewpoint decl.name)
      then Ok (Type.TCon (decl.name, args))
      else (
        let target =
          Compiled_sig.substitute_params t.fresh ~params ~args body
          |> subst_active_implicit_modes t
        in
        Ok (Fresh.abbreviation t.fresh { name = decl.name; args } ~target))
    | Some { kind = Variant _ | Record _ | Abstract | Abstract_unsized; _ } ->
      Ok (Type.TCon (decl.name, args))
    | None ->
      let%bind.Result kind = definition decl ~loc in
      (match (kind : Type_decl.Kind.t) with
       | Variant _
       | Record _
       | Abstract
       | Abstract_unsized
       | Splice _
       | Malformed _ -> Ok (Type.TCon (decl.name, args))
       | Alias body ->
         let viewpoint = Option.value t.viewpoint ~default:module_ in
         if Module_scope.Type_visibility.is_abstract
              (Module_scope.type_visibility viewpoint decl.name)
         then Ok (Type.TCon (decl.name, args))
         else (
           let instances = Hashtbl.find_multi expansions decl.name in
           match
             List.find instances ~f:(fun expansion ->
               Expansion.same_args expansion args)
           with
           | Some expansion ->
             if not expansion.expanded then expansion.reached_back <- true;
             Ok (Type.TVar expansion.knot)
           | None ->
             if List.exists instances ~f:(fun expansion ->
                  not expansion.expanded)
             then error ~loc (Non_regular_recursive_alias decl.name)
             else
               (match seen_alias t decl ~viewpoint ~args with
                | Some target -> Ok target
                | None ->
                  viewed t ~viewpoint (fun () ->
                    expand t decl ~args ~expansions body)
                  |> Result.map ~f:fst)
               |> Result.map ~f:(fun target ->
                 Fresh.abbreviation t.fresh { name = decl.name; args } ~target)
               |> Result.map_error ~f:(fun (error : Typecheck_error.t) ->
                 (* Only a [mut] argument gets a record assigned entries. *)
                 match error.kind with
                 | Unification_error (Assigned_in_record _) ->
                   { error with loc }
                 | _ -> error)))
  in
  ty, syntax

(* Its definition, computed if spliced. While being computed, it is taken to be
   nominal, which [set_definition] checks. *)
and definition (decl : Decl.t) ~loc =
  match decl.decl.kind with
  | Splice _ when Module_scope.defining decl.module_ decl.decl.name.txt ->
    decl.used_while_defined <- true;
    Ok decl.decl.kind
  | Splice _ ->
    let%bind.Result () =
      Module_scope.force_definition decl.module_ decl.decl.name.txt ~loc
      |> Result.map_error ~f:(fun error ->
        Option.iter (Typecheck_error.reported error) ~f:(fun reported ->
          decl.state <- Failed reported);
        error)
    in
    (match Decl.failed_witness decl with
     | Some reported -> Error (Typecheck_error.already_reported reported)
     | None -> Ok decl.decl.kind)
  | Variant _ | Record _ | Alias _ | Abstract | Abstract_unsized | Malformed _
    -> Ok decl.decl.kind

and expand t (decl : Decl.t) ~args ~expansions body =
  let knot = Type.Var.create (Fresh.id t.fresh) Generic in
  let expansion =
    { Expansion.args; knot; expanded = false; reached_back = false }
  in
  Hashtbl.add_multi expansions ~key:decl.name ~data:expansion;
  let%bind.Result body, syntax =
    elaborate'
      ~local_lookup:decl.local_lookup
      t
      decl.module_
      (Params (decl_param_map t decl ~params:args))
      ~splices:true
      ~expansions
      body
  in
  (* Nominal types are taken to guard here, as their layouts may not be known
     yet: the layout of the declaration is checked after elaboration. *)
  let reaches_unguarded ?through_structure () =
    Value_layout.reaches_unguarded
      ?through_structure
      ~con:(fun (_ : Canonical_name.t) -> Some Int.Set.empty)
      ~needs_structure:true
      ~var:knot.id
      [ ATy body ]
  in
  if expansion.reached_back && reaches_unguarded ()
  then
    Error
      (Typecheck_error.create
         ~loc:decl.decl.name.loc
         (* Through a type constructor, a [ptr] would break the cycle. *)
         (if reaches_unguarded ~through_structure:true ()
          then Infinite_type_layout decl.name
          else Cyclic_type_alias decl.name))
  else (
    Type.Var.set_state knot (Link body);
    expansion.expanded <- true;
    Ok (Type.TVar knot, syntax))
;;

let elaborate
  ?(local_lookup = Local_lookup.empty)
  ?(allow_implicit = false)
  t
  module_
  (vars : Annotation_vars.t)
  expr
  ~splices
  =
  let elaborated =
    elaborate'
      ~local_lookup
      ~allow_implicit
      t
      module_
      (Annotation vars)
      ~splices
      ~expansions:(Canonical_name.Table.create ())
      expr
  in
  let inline = Queue.to_list vars.inline in
  Queue.clear vars.inline;
  let partials = Queue.to_list vars.partials in
  Queue.clear vars.partials;
  let%bind.Result ty, syntax = elaborated in
  (* Only with inline modes: reading variances forces the declarations of the
     types it names, which may be inline type splices not yet due. *)
  let%map.Result () =
    if List.is_empty inline
    then Ok ()
    else (
      let variances =
        Type.side_variances ~con:(Fresh.cons t.fresh).variances ty
      in
      List.fold_result inline ~init:() ~f:(fun () (var, base, inline) ->
        Inline_mode.constrain
          inline
          ~base
          var
          ~variance:
            (Hashtbl.find variances (Mode.Var.id var)
             |> Option.value ~default:Variance.Invariant)))
  in
  List.iter
    partials
    ~f:(fun { Annotation_vars.Partial.partial; curry; captured; loc } ->
      let reason =
        Mode.Reason.create
          ~loc
          "it is a partial application, written without a mode, holding the \
           arguments before it"
      in
      Mode.Error.ok_exn (Curried_capture.constrain partial ~captured reason);
      Option.iter curry ~f:(fun curry ->
        Mode.Error.ok_exn
          (Curried_capture.constrain_curry curry ~res:partial reason)));
  ty, syntax
;;

let elaborate_declared t module_ expr =
  without_active_implicit_modes t ~f:(fun () ->
    elaborate'
      t
      module_
      (Params String.Map.empty)
      ~splices:true
      ~expansions:(Canonical_name.Table.create ())
      expr
    |> Result.map ~f:fst)
;;

let declare_members t module_ (decl : Type_decl.t) ~name =
  let declares names table =
    List.iter names ~f:(fun ((member : Name.t), _) ->
      let key = Module_scope.canonical_name module_ member.txt in
      Hashtbl.add_exn table ~key ~data:name;
      Hashtbl.set t.declared_members ~key ~data:member.loc)
  in
  let rec declare_members : Type_decl.Kind.t -> unit = function
    | Alias _ | Abstract | Abstract_unsized | Splice _ -> ()
    | Malformed kind -> declare_members kind
    | Variant constructors -> declares constructors t.constructor_types
    | Record fields -> declares fields t.field_types
  in
  declare_members decl.kind
;;

let declare
  ?(lazily = false)
  ?(wrap_error = Fn.id)
  t
  module_
  (decl : Type_decl.t)
  =
  let name = Module_scope.canonical_name module_ decl.name.txt in
  let params =
    lazy
      (List.map decl.params ~f:(fun param ->
         match param.txt with
         | Ty _ | Unsized_ty _ ->
           Type.ATy (TVar (Type.Var.create (Fresh.id t.fresh) Generic))
         | Row _ -> ARow (RVar (Type.Var.create (Fresh.id t.fresh) Generic))
         | Mode _ -> AMode (Var (Mode.Var.create_generic (Fresh.modes t.fresh)))))
  in
  if not lazily then ignore (force params : Type.arg list);
  Hashtbl.set t.declared_types ~key:name ~data:decl.name.loc;
  record_type_reference t ~module_ name ~loc:decl.name.loc;
  Hashtbl.add_exn
    t.types
    ~key:name
    ~data:
      { Decl.decl
      ; name
      ; module_ =
          (if decl.nonrec_
           then Module_scope.without module_ Type decl.name.txt
           else module_)
      ; local_lookup = Local_lookup.empty
      ; params
      ; compiled = None
      ; report_override = None
      ; wrap_error
      ; used_while_defined = false
      ; pending_layouts = None
      ; value_parameters = None
      ; state =
          (match decl.kind with
           | Malformed _ -> Failed (Error_sink.Reported.assume Syntax_error)
           | Variant _
           | Record _
           | Alias _
           | Abstract
           | Abstract_unsized
           | Splice _ -> Unchecked)
      };
  declare_members t module_ decl ~name
;;

let declare_sig
  ?report
  ?(wrap_error = Fn.id)
  ?failed
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  name
  (decl : Type_decl.t)
  =
  assert (
    Module_path.mentions_self name.Canonical_name.module_
    || Module_path.is_local name.Canonical_name.module_);
  let params =
    lazy
      (List.map decl.params ~f:(fun param ->
         match param.txt with
         | Ty _ | Unsized_ty _ ->
           Type.ATy (TVar (Type.Var.create (Fresh.id t.fresh) Generic))
         | Row _ -> ARow (RVar (Type.Var.create (Fresh.id t.fresh) Generic))
         | Mode _ -> AMode (Var (Mode.Var.create_generic (Fresh.modes t.fresh)))))
  in
  ignore (force params : Type.arg list);
  Hashtbl.set
    t.types
    ~key:name
    ~data:
      { Decl.decl
      ; name
      ; module_
      ; local_lookup
      ; params
      ; compiled = None
      ; report_override = report
      ; wrap_error
      ; used_while_defined = false
      ; pending_layouts = None
      ; value_parameters = None
      ; state =
          (match failed, decl.kind with
           | Some w, _ -> Failed w
           | None, Malformed _ ->
             Failed (Error_sink.Reported.assume Syntax_error)
           | ( None
             , ( Variant _
               | Record _
               | Alias _
               | Abstract
               | Abstract_unsized
               | Splice _ ) ) -> Unchecked)
      };
  match decl.kind with
  | Abstract_unsized ->
    t.has_unsized_seal <- true;
    Hash_set.add t.unsized_abstracts name
  | Abstract | Alias _ | Variant _ | Record _ | Splice _ | Malformed _ ->
    Hash_set.remove t.unsized_abstracts name
;;

let declare_compiled t module_ name (compiled : Signature.Type_decl.t) =
  assert (
    Module_path.mentions_self name.Canonical_name.module_
    || Module_path.is_local name.Canonical_name.module_);
  let params_syntax =
    List.mapi compiled.params ~f:(fun i arg ->
      let pname = sprintf "'p%d" i in
      let desc : Type_decl.Param.t =
        match arg with
        | ATy _ -> Ty pname
        | ARow _ -> Row pname
        | AMode _ -> Mode pname
      in
      Located.create ~loc:Loc.none desc)
  in
  let decl : Type_decl.t =
    { name = Located.create ~loc:Loc.none compiled.name
    ; params = params_syntax
    ; kind = Abstract
    ; nonrec_ = false
    }
  in
  Hashtbl.set
    t.types
    ~key:name
    ~data:
      { Decl.decl
      ; name
      ; module_
      ; local_lookup = Local_lookup.empty
      ; params = Lazy.from_val compiled.params
      ; compiled = Some compiled
      ; report_override = None
      ; wrap_error = Fn.id
      ; used_while_defined = false
      ; pending_layouts = None
      ; value_parameters = None
      ; state = Checked { decl = compiled; reflected = None }
      };
  match compiled.kind with
  | Abstract_unsized ->
    t.has_unsized_seal <- true;
    Hash_set.add t.unsized_abstracts name
  | Abstract | Alias _ | Variant _ | Record _ ->
    Hash_set.remove t.unsized_abstracts name
;;

let declare_compiled_type
  ?reflected
  t
  module_
  ~loc
  (compiled : Signature.Type_decl.t)
  =
  let name = Module_scope.canonical_name module_ compiled.name in
  if not (Hashtbl.mem t.types name)
  then (
    let params_syntax =
      match reflected with
      | Some { Reflected_decl.params; _ }
        when List.length params = List.length compiled.params -> params
      | Some _ | None ->
        List.mapi compiled.params ~f:(fun i arg ->
          let pname = sprintf "'p%d" i in
          let desc : Type_decl.Param.t =
            match arg with
            | ATy _ -> Ty pname
            | ARow _ -> Row pname
            | AMode _ -> Mode pname
          in
          Located.create ~loc desc)
    in
    let decl : Type_decl.t =
      { name = Located.create ~loc compiled.name
      ; params = params_syntax
      ; kind = Abstract
      ; nonrec_ = false
      }
    in
    let reflected_kind =
      Option.map reflected ~f:(fun (r : Reflected_decl.t) -> r.kind)
    in
    Hashtbl.set t.declared_types ~key:name ~data:loc;
    record_type_reference t ~module_ name ~loc;
    Hashtbl.set
      t.types
      ~key:name
      ~data:
        { Decl.decl
        ; name
        ; module_
        ; local_lookup = Local_lookup.empty
        ; params = Lazy.from_val compiled.params
        ; compiled = Some compiled
        ; report_override = None
        ; wrap_error = Fn.id
        ; used_while_defined = false
        ; pending_layouts = None
        ; value_parameters = None
        ; state = Prepared { kind = compiled.kind; reflected = reflected_kind }
        };
    (match compiled.kind with
     | Abstract_unsized ->
       t.has_unsized_seal <- true;
       Hash_set.add t.unsized_abstracts name
     | Abstract | Alias _ | Variant _ | Record _ -> ());
    match compiled.kind with
    | Alias _ | Abstract | Abstract_unsized -> ()
    | Variant constructors ->
      List.iter constructors ~f:(fun (c : Signature.Constructor.t) ->
        let key = Module_scope.canonical_name module_ c.name in
        if not (Hashtbl.mem t.constructor_types key)
        then (
          Hashtbl.set t.constructor_types ~key ~data:name;
          Hashtbl.set t.declared_members ~key ~data:loc))
    | Record fields ->
      List.iter fields ~f:(fun (f : Signature.Field.t) ->
        let key = Module_scope.canonical_name module_ f.name in
        if not (Hashtbl.mem t.field_types key)
        then (
          Hashtbl.set t.field_types ~key ~data:name;
          Hashtbl.set t.declared_members ~key ~data:loc)))
;;

let declare_compiled_exception t module_ ~loc (ctor : Signature.Constructor.t) =
  let key = Module_scope.canonical_name module_ ctor.name in
  if not (Hashtbl.mem t.exceptions key)
  then (
    Hashtbl.set t.declared_members ~key ~data:loc;
    let { Typed.Constructor_ref.type_name; index; name = _ } =
      Typed.Constructor_ref.exception_ key
    in
    let checked =
      { Constructor.name = key
      ; type_name
      ; index
      ; args = ctor.args
      ; result = Type.TCon (type_name, [])
      ; modalities = ctor.modalities
      }
    in
    Hashtbl.set
      t.exceptions
      ~key
      ~data:
        { Exception_decl.args = []
        ; failed = None
        ; module_
        ; wrap_error = Fn.id
        ; checked = Some checked
        })
;;

let is_unsized_abstract t (name : Canonical_name.t) =
  Hash_set.mem t.unsized_abstracts name
  ||
  match t.viewpoint with
  | None -> false
  | Some viewpoint ->
    (not (Module_path.mentions_self name.module_))
    && (not (Module_path.is_local name.module_))
    && Module_scope.Type_visibility.equal
         (Module_scope.type_visibility viewpoint name)
         Abstract_unsized
;;

let note_unsized_type t = t.has_unsized_seal <- true

let has_unsized_types t =
  t.has_unsized_seal || not (Hash_set.is_empty t.unsized_abstracts)
;;

let checked_decl t (name : Canonical_name.t) =
  match Hashtbl.find t.types name with
  | Some { state = Checked { decl = checked; _ }; _ } -> Some checked
  | Some { state = Checking_seal_layout { decl = checked; _ }; _ } ->
    Some checked
  | Some { compiled = Some compiled; _ } -> Some compiled
  | Some { compiled = None; _ } | None -> None
;;

let is_abstract_from_viewpoint t (name : Canonical_name.t) =
  match t.viewpoint with
  | None -> false
  | Some viewpoint ->
    (not (Module_path.mentions_self name.module_))
    && (not (Module_path.is_local name.module_))
    && Module_scope.Type_visibility.is_abstract
         (Module_scope.type_visibility viewpoint name)
;;

let sized_params t (root : Canonical_name.t) : Int.Set.t option =
  let viewpoint_path =
    match t.viewpoint with
    | Some vp -> Module_scope.path vp
    | None -> Module_path.program []
  in
  let cache_key name = { Viewed_key.decl = name; viewpoint = viewpoint_path } in
  match Hashtbl.find t.sized_params_cache (cache_key root) with
  | Some cached -> Some cached
  | None ->
    let rec compute (visiting : Canonical_name.Set.t) (name : Canonical_name.t)
      : Int.Set.t option
      =
      match Hashtbl.find t.sized_params_cache (cache_key name) with
      | Some cached -> Some cached
      | None ->
        (match checked_decl t name with
         | None -> None
         | Some { params; kind; _ } ->
           if List.is_empty params
           then (
             Hashtbl.set
               t.sized_params_cache
               ~key:(cache_key name)
               ~data:Int.Set.empty;
             Some Int.Set.empty)
           else (
             let all_non_mode =
               List.foldi params ~init:Int.Set.empty ~f:(fun i acc arg ->
                 match arg with
                 | Type.ATy _ | ARow _ -> Set.add acc i
                 | AMode _ -> acc)
             in
             if is_abstract_from_viewpoint t name
             then (
               Hashtbl.set
                 t.sized_params_cache
                 ~key:(cache_key name)
                 ~data:all_non_mode;
               Some all_non_mode)
             else (
               match kind with
               | Abstract | Abstract_unsized ->
                 Hashtbl.set
                   t.sized_params_cache
                   ~key:(cache_key name)
                   ~data:all_non_mode;
                 Some all_non_mode
               | Alias _ | Variant _ | Record _ ->
                 let param_idx = Int.Table.create () in
                 List.iteri params ~f:(fun i arg ->
                   match arg with
                   | Type.ATy pty ->
                     (match Type.canonical_ty pty with
                      | TVar v -> Hashtbl.set param_idx ~key:v.id ~data:i
                      | _ -> ())
                   | ARow prow ->
                     (match Type.canonical_row prow with
                      | RVar v -> Hashtbl.set param_idx ~key:v.id ~data:i
                      | _ -> ())
                   | AMode _ -> ());
                 let visiting = Set.add visiting name in
                 let complete = ref true in
                 let rec walk_ty ~seen_links ~seen_nodes acc (ty : Type.ty) =
                   match ty with
                   | TVar { id; state = Link target; _ } ->
                     if Hash_set.mem seen_links id
                     then acc
                     else (
                       Hash_set.add seen_links id;
                       walk_ty ~seen_links ~seen_nodes acc target)
                   | TVar { id; state = Unbound _ | Generic; _ } ->
                     (match Hashtbl.find param_idx id with
                      | Some i -> Set.add acc i
                      | None -> acc)
                   | TArrow (a, r, _) ->
                     let acc = walk_ty ~seen_links ~seen_nodes acc a in
                     walk_ty ~seen_links ~seen_nodes acc r
                   | TTuple ts ->
                     List.fold ts ~init:acc ~f:(walk_ty ~seen_links ~seen_nodes)
                   | TCode { inner; context; mode = _ } ->
                     let acc = walk_ty ~seen_links ~seen_nodes acc inner in
                     walk_row ~seen_links ~seen_nodes acc context
                   | TRecord { id; row } | TVariant { id; row } ->
                     if Hash_set.mem seen_nodes id
                     then acc
                     else (
                       Hash_set.add seen_nodes id;
                       walk_row ~seen_links ~seen_nodes acc row)
                   | TPackage _ | TImplicit _ | TFrame _ -> acc
                   | TCoroutine { arg; yield; ret; frame; modes = _ } ->
                     List.fold
                       [ arg; yield; ret; frame ]
                       ~init:acc
                       ~f:(walk_ty ~seen_links ~seen_nodes)
                   | TCon (other, other_args) ->
                     if Type.is_always_sized_con other
                        || List.is_empty other_args
                     then acc
                     else if Canonical_name.equal other Type.array_name
                             || Option.is_some (Builtin_type.find other)
                     then
                       List.fold
                         other_args
                         ~init:acc
                         ~f:(walk_arg ~seen_links ~seen_nodes)
                     else if Set.mem visiting other
                     then
                       if Canonical_name.equal other name
                       then
                         (* Regular self-recursion on the same param does not
                            force that param to be sized; any other arg might. *)
                         List.foldi other_args ~init:acc ~f:(fun pos acc arg ->
                           let same_param =
                             match arg with
                             | Type.ATy t ->
                               (match Type.canonical_ty t with
                                | TVar v ->
                                  [%equal: int option]
                                    (Hashtbl.find param_idx v.id)
                                    (Some pos)
                                | _ -> false)
                             | ARow r ->
                               (match Type.canonical_row r with
                                | RVar v ->
                                  [%equal: int option]
                                    (Hashtbl.find param_idx v.id)
                                    (Some pos)
                                | _ -> false)
                             | AMode _ -> true
                           in
                           if same_param
                           then acc
                           else walk_arg ~seen_links ~seen_nodes acc arg)
                       else (
                         complete := false;
                         List.fold
                           other_args
                           ~init:acc
                           ~f:(walk_arg ~seen_links ~seen_nodes))
                     else (
                       match compute visiting other with
                       | None ->
                         complete := false;
                         List.fold
                           other_args
                           ~init:acc
                           ~f:(walk_arg ~seen_links ~seen_nodes)
                       | Some needed ->
                         List.foldi other_args ~init:acc ~f:(fun j acc arg ->
                           if Set.mem needed j
                           then walk_arg ~seen_links ~seen_nodes acc arg
                           else acc))
                 and walk_arg ~seen_links ~seen_nodes acc = function
                   | Type.ATy ty -> walk_ty ~seen_links ~seen_nodes acc ty
                   | ARow row -> walk_row ~seen_links ~seen_nodes acc row
                   | AMode _ -> acc
                 and walk_row ~seen_links ~seen_nodes acc (row : Type.row) =
                   match row with
                   | REmpty -> acc
                   | RVar { id; state = Link next; _ } ->
                     if Hash_set.mem seen_links id
                     then acc
                     else (
                       Hash_set.add seen_links id;
                       walk_row ~seen_links ~seen_nodes acc next)
                   | RVar { id; state = Unbound _ | Generic; _ } ->
                     (match Hashtbl.find param_idx id with
                      | Some i -> Set.add acc i
                      | None -> acc)
                   | RExtend (_, pres, _, _, ty, rest) ->
                     let acc =
                       match Type.canonical_presence pres with
                       | Absent -> acc
                       | Present | PVar _ ->
                         walk_ty ~seen_links ~seen_nodes acc ty
                     in
                     walk_row ~seen_links ~seen_nodes acc rest
                 in
                 let init = Int.Set.empty in
                 let walk_root acc ty =
                   walk_ty
                     ~seen_links:(Int.Hash_set.create ())
                     ~seen_nodes:(Int.Hash_set.create ())
                     acc
                     ty
                 in
                 let result =
                   match kind with
                   | Alias body -> walk_root init body
                   | Variant ctors ->
                     List.fold
                       ctors
                       ~init
                       ~f:(fun acc (c : Signature.Constructor.t) ->
                         List.fold c.args ~init:acc ~f:walk_root)
                   | Record fields ->
                     List.fold
                       fields
                       ~init
                       ~f:(fun acc (f : Signature.Field.t) ->
                         walk_root acc f.ty)
                   | Abstract | Abstract_unsized -> assert false
                 in
                 if !complete
                 then
                   Hashtbl.set
                     t.sized_params_cache
                     ~key:(cache_key name)
                     ~data:result;
                 Some result)))
    in
    compute Canonical_name.Set.empty root
;;

let declare_local_type
  ?(unsized_abstract = false)
  ?runtime_decl
  t
  module_
  (name : Canonical_name.t)
  (compiled : Signature.Type_decl.t)
  =
  let params_syntax =
    List.mapi compiled.params ~f:(fun i arg ->
      let pname = sprintf "'p%d" i in
      let desc : Type_decl.Param.t =
        match arg with
        | ATy _ -> Ty pname
        | ARow _ -> Row pname
        | AMode _ -> Mode pname
      in
      Located.create ~loc:Loc.none desc)
  in
  let decl : Type_decl.t =
    { name = Located.create ~loc:Loc.none compiled.name
    ; params = params_syntax
    ; kind = Abstract
    ; nonrec_ = false
    }
  in
  Hashtbl.set
    t.types
    ~key:name
    ~data:
      { Decl.decl
      ; name
      ; module_
      ; local_lookup = Local_lookup.empty
      ; params = Lazy.from_val compiled.params
      ; compiled = Some compiled
      ; report_override = None
      ; wrap_error = Fn.id
      ; used_while_defined = false
      ; pending_layouts = None
      ; value_parameters = None
      ; state = Checked { decl = compiled; reflected = None }
      };
  if unsized_abstract
     ||
     match compiled.kind with
     | Abstract_unsized -> true
     | Abstract | Alias _ | Variant _ | Record _ -> false
  then (
    t.has_unsized_seal <- true;
    Hash_set.add t.unsized_abstracts name);
  t.on_type_decl ~name ~decl:(Option.value runtime_decl ~default:compiled);
  match compiled.kind with
  | Alias _ | Abstract | Abstract_unsized -> ()
  | Variant constructors ->
    let result = Type.TCon (name, compiled.params) in
    List.iteri
      constructors
      ~f:(fun index { name = ctor_name; args; modalities } ->
        let key = Canonical_name.create name.module_ ctor_name in
        Hashtbl.set t.constructor_types ~key ~data:name;
        Hashtbl.set
          t.constructors
          ~key
          ~data:
            { Constructor.name = key
            ; type_name = name
            ; index
            ; args
            ; result
            ; modalities
            })
  | Record fields ->
    let record_type =
      { Typed.Record_type.name
      ; fields =
          Array.of_list_map fields ~f:(fun (f : Signature.Field.t) ->
            Canonical_name.create name.module_ f.name)
      }
    in
    List.iteri fields ~f:(fun index { name = _; ty; modality } ->
      let key = record_type.fields.(index) in
      Hashtbl.set t.field_types ~key ~data:name;
      Hashtbl.set
        t.fields
        ~key
        ~data:
          { Field.record_type
          ; index
          ; record = TCon (name, compiled.params)
          ; ty
          ; modality
          })
;;

let declare_local_exception
  t
  module_
  (key : Canonical_name.t)
  (ctor : Signature.Constructor.t)
  =
  let { Typed.Constructor_ref.type_name; index; name = _ } =
    Typed.Constructor_ref.exception_ key
  in
  let checked =
    { Constructor.name = key
    ; type_name
    ; index
    ; args = ctor.args
    ; result = Type.TCon (type_name, [])
    ; modalities = ctor.modalities
    }
  in
  Hashtbl.set
    t.exceptions
    ~key
    ~data:
      { Exception_decl.args = []
      ; failed = None
      ; module_
      ; wrap_error = Fn.id
      ; checked = Some checked
      }
;;

let has_type t name = mem t t.types name

let reflected t name =
  Option.bind (find t t.types name) ~f:(fun decl ->
    match decl.state with
    | Checked { reflected; _ } -> reflected
    | Unchecked
    | Prepared _
    | Checking_prepare _
    | Checking_own_layout _
    | Checking_seal_layout _
    | Failed _ -> None)
;;

let set_seal_lookup t f = t.seal_lookup <- f

let set_attach_sized t ~ty ~row ~require_sized =
  t.attach_sized_ty <- ty;
  t.attach_sized_row <- row;
  t.require_sized <- require_sized
;;

let set_package_elaborate t f = t.package_elaborate <- f
let set_implicit_sig_elaborate t f = t.implicit_sig_elaborate <- f

let elaborate_implicit_param
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  (vars : Annotation_vars.t)
  ~param_name
  mty
  ~loc
  =
  let viewpoint = Option.value t.viewpoint ~default:module_ in
  let enclosing = enclosing_of_vars ~local_lookup t (Vars.Annotation vars) in
  t.implicit_sig_elaborate
    ~module_
    ~viewpoint
    ~enclosing:(Some enclosing)
    ~local_lookup
    ~param_name
    mty
    ~loc
;;

let set_implicit_type_params t path params =
  Hashtbl.set t.implicit_type_params ~key:path ~data:params
;;

let find_implicit_type_params t path = Hashtbl.find t.implicit_type_params path

let enclosing_implicit_type_params t module_ =
  List.concat_map
    (Module_scope.enclosing_implicit_type_param_owners module_)
    ~f:(fun owner ->
      Hashtbl.find t.implicit_type_params owner |> Option.value ~default:[])
;;

let elaborate_with_enclosing
  ?local_lookup
  _t
  module_
  ~viewpoint
  ~(enclosing : Enclosing_vars.t)
  ~params
  expr
  =
  enclosing.elaborate ?local_lookup module_ ~viewpoint ~params expr
;;

(* Reported, as the type's definition, once its splice is evaluated. *)
let set_definition t name (kind : Type_decl.Kind.t) ~wrap_error ~loc =
  let decl = find_exn t t.types name in
  let error kind =
    decl.state
    <- Failed (t.report (decl.wrap_error (Typecheck_error.create ~loc kind)))
  in
  match kind with
  | Alias _ when decl.used_while_defined ->
    error (Type_definition_cycle { name; splice = loc })
  | _ when kind_has_splice kind -> error Nested_type_splice
  | Abstract_unsized -> error (Abstract_unsized_in_struct decl.decl.name.txt)
  | Alias _ | Variant _ | Record _ | Abstract | Malformed _ | Splice _ ->
    decl.decl <- { decl.decl with kind };
    decl.wrap_error <- Fn.compose decl.wrap_error wrap_error;
    declare_members t decl.module_ decl.decl ~name
;;

let declare_exception
  ?(wrap_error = Fn.id)
  t
  module_
  (name : Name.t)
  args
  ~malformed
  =
  let key = Module_scope.canonical_name module_ name.txt in
  Hashtbl.set t.declared_members ~key ~data:name.loc;
  Hashtbl.add_exn
    t.exceptions
    ~key
    ~data:
      { Exception_decl.args
      ; failed =
          Option.some_if malformed (Error_sink.Reported.assume Syntax_error)
      ; module_
      ; wrap_error
      ; checked = None
      }
;;

let has_exception t name = mem t t.exceptions name

let check_no_rigid_param t ~module_ ~type_name ~loc ty =
  let rigid_params = enclosing_implicit_type_params t module_ in
  if List.is_empty rigid_params
  then Ok ()
  else (
    let rigid_tys = Canonical_name.Table.create () in
    let rigid_modes = Int.Table.create () in
    List.iter rigid_params ~f:(function
      | Implicit_param.Ty (pname, rcn, _) ->
        Hashtbl.set rigid_tys ~key:rcn ~data:pname
      | Implicit_param.Mode (pname, rmv) ->
        Hashtbl.set rigid_modes ~key:(Mode.Var.id rmv) ~data:pname);
    let fail param =
      Error
        (Typecheck_error.create
           ~loc
           (Implicit_type_param_in_nominal_type { type_name; param }))
    in
    let%bind.Result () =
      if Hashtbl.is_empty rigid_tys
      then Ok ()
      else
        Type.iter_cons_ty ty ~f:(fun cn ->
          match Hashtbl.find rigid_tys cn with
          | Some param -> fail param
          | None -> Ok ())
    in
    if Hashtbl.is_empty rigid_modes
    then Ok ()
    else
      Type.iter_ty
        { ty = (fun ~guarded:_ _ -> Ok ())
        ; row = (fun ~guarded:_ _ -> Ok ())
        ; presence = (fun ~guarded:_ _ -> Ok ())
        ; mode =
            (fun mv ->
              match Hashtbl.find rigid_modes (Mode.Var.id mv) with
              | Some param -> fail param
              | None -> Ok ())
        }
        ty)
;;

(* Its arguments have no type variables, which nothing would bind. Errors are
   reported as [check]'s are. *)
let check_exception t name =
  let decl = find_exn t t.exceptions name in
  match decl.checked, decl.failed with
  | Some checked, _ -> Ok checked
  | None, Some reported -> Error (Typecheck_error.already_reported reported)
  | None, None ->
    t.attribute.within name
    @@ fun () ->
    Undo.permanent
    @@ fun () ->
    without_active_implicit_modes t ~f:(fun () ->
      Result.map_error ~f:(fun error ->
        let reported = report_failed t ~wrap_error:decl.wrap_error error in
        decl.failed <- Some reported;
        Typecheck_error.already_reported reported)
      @@
      let%map.Result args =
        viewed t ~viewpoint:decl.module_ (fun () ->
          map_result decl.args ~f:(fun arg ->
            let%bind.Result ty =
              elaborate'
                t
                decl.module_
                (Params String.Map.empty)
                ~splices:true
                ~expansions:(Canonical_name.Table.create ())
                arg
              |> Result.map ~f:fst
            in
            let%bind.Result () =
              check_no_rigid_param
                t
                ~module_:decl.module_
                ~type_name:name.name
                ~loc:arg.loc
                ty
            in
            let%map.Result () =
              t.require_sized ty
              |> Result.map_error
                   ~f:(Typecheck_error.unification_error ~loc:arg.loc)
            in
            ty))
      in
      let { Typed.Constructor_ref.type_name; index; name = _ } =
        Typed.Constructor_ref.exception_ name
      in
      let checked =
        { Constructor.name
        ; type_name
        ; index
        ; args
        ; result = Type.exn
        ; modalities = List.map args ~f:(fun _ -> Member_modality.Id)
        }
      in
      decl.checked <- Some checked;
      checked)
;;

let con t ~viewpoint name args =
  let unexpanded = Type.TCon (name, args) in
  let is_abstract () =
    (not (Module_path.mentions_self name.module_))
    && Module_scope.Type_visibility.is_abstract
         (Module_scope.type_visibility viewpoint name)
  in
  match Option.map (find t t.types name) ~f:(seen_compiled ~viewpoint) with
  | Some { compiled = Some { params; kind = Alias body; _ }; _ } ->
    if is_abstract ()
    then unexpanded
    else (
      let target =
        Compiled_sig.substitute_params t.fresh ~params ~args body
        |> subst_active_implicit_modes t
      in
      Fresh.abbreviation t.fresh { name; args } ~target)
  | Some
      { state =
          ( Checked { decl = { params; kind = Alias body; _ }; _ }
          | Checking_seal_layout { decl = { params; kind = Alias body; _ }; _ }
            )
      ; _
      }
    when Module_path.is_local name.module_ ->
    if is_abstract ()
    then unexpanded
    else (
      let target =
        Compiled_sig.substitute_params t.fresh ~params ~args body
        |> subst_active_implicit_modes t
      in
      Fresh.abbreviation t.fresh { name; args } ~target)
  | Some { compiled = Some _; _ } -> unexpanded
  | Some ({ decl = { kind = Alias body; _ }; _ } as decl)
    when not (is_abstract ()) ->
    (match
       match seen_alias t decl ~viewpoint ~args with
       | Some target -> Ok target
       | None ->
         viewed t ~viewpoint (fun () ->
           expand t decl ~args ~expansions:(Canonical_name.Table.create ()) body)
         |> Result.map ~f:fst
     with
     | Ok target -> Fresh.abbreviation t.fresh { name; args } ~target
     | Error _ -> unexpanded)
  | Some _ | None -> unexpanded
;;

let prepare_kind t (decl : Decl.t) =
  without_active_implicit_modes t ~f:(fun () ->
    let expansions = Canonical_name.Table.create () in
    let elaborate =
      elaborate'
        ~local_lookup:decl.local_lookup
        t
        decl.module_
        (Params (decl_param_map t decl ~params:(Decl.params decl)))
        ~splices:true
        ~expansions
    in
    (* A member's type, with its modality. *)
    let member (ty : Type_expr.t) =
      match ty.txt with
      | Modality (inner, mode) ->
        let%bind.Result modality =
          Type_decl_check.member_modality ~params:decl.decl.params mode
        in
        let%map.Result elaborated, syntax = elaborate inner in
        ( elaborated
        , { ty with txt = Type_expr.Modality (syntax, mode) }
        , modality )
      | _ ->
        let%map.Result elaborated, syntax = elaborate ty in
        elaborated, syntax, Member_modality.Id
    in
    let check_no_rigid_param ~loc ty =
      check_no_rigid_param
        t
        ~module_:decl.module_
        ~type_name:decl.name.name
        ~loc
        ty
    in
    let canonical_name name = Canonical_name.create decl.name.module_ name in
    match decl.decl.kind with
    | Alias body ->
      let%map.Result body, syntax =
        expand t decl ~args:(Decl.params decl) ~expansions body
      in
      ( Signature.Type_decl.Kind.Alias body
      , Some (Reflected_decl.Kind.Alias syntax) )
    | Abstract -> Ok (Signature.Type_decl.Kind.Abstract, None)
    | Abstract_unsized -> Ok (Signature.Type_decl.Kind.Abstract_unsized, None)
    | Splice _ ->
      raise_s
        [%message
          "Type_env.define: definition not computed"
            (decl.name : Canonical_name.t)]
    | Malformed _ ->
      raise_s
        [%message "Type_env.define: malformed" (decl.name : Canonical_name.t)]
    | Variant constructors ->
      let%map.Result constructors =
        map_result constructors ~f:(fun ((name : Name.t), args) ->
          let%bind.Result args = map_result args ~f:member in
          let args, syntax, modalities = List.unzip3 args in
          let%map.Result () =
            List.fold_result args ~init:() ~f:(fun () ty ->
              check_no_rigid_param ~loc:name.loc ty)
          in
          ( { Signature.Constructor.name = name.txt; args; modalities }
          , (Syntax.Decl_name.of_canonical (canonical_name name.txt), syntax) ))
      in
      let constructors, reflected = List.unzip constructors in
      ( Signature.Type_decl.Kind.Variant constructors
      , Some (Reflected_decl.Kind.Variant reflected) )
    | Record fields ->
      let%map.Result fields =
        map_result fields ~f:(fun ((name : Name.t), ty) ->
          let%bind.Result ty, syntax, modality = member ty in
          let%map.Result () = check_no_rigid_param ~loc:name.loc ty in
          ( { Signature.Field.name = name.txt; ty; modality }
          , (Syntax.Decl_name.of_canonical (canonical_name name.txt), syntax) ))
      in
      let fields, reflected = List.unzip fields in
      ( Signature.Type_decl.Kind.Record fields
      , Some (Reflected_decl.Kind.Record reflected) ))
;;

(* What is cached of a declaration is computed by [Undo.permanent]: it is the
   declaration's, whatever attempt first needed it. *)
let prepare t (decl : Decl.t) : (Decl.Prepared.t, Typecheck_error.t) Result.t =
  match decl.state with
  | Prepared prepared | Checking_own_layout prepared -> Ok prepared
  | Checking_seal_layout { decl = checked; reflected }
  | Checked { decl = checked; reflected } ->
    Ok
      { kind = checked.kind
      ; reflected = Option.map reflected ~f:(fun r -> r.kind)
      }
  | Failed reported -> Error (Typecheck_error.already_reported reported)
  | Unchecked | Checking_prepare _ ->
    Undo.permanent (fun () ->
      let%map.Result kind, reflected =
        viewed t ~viewpoint:decl.module_ (fun () -> prepare_kind t decl)
      in
      let prepared = { Decl.Prepared.kind; reflected } in
      (match decl.state with
       | Unchecked -> decl.state <- Prepared prepared
       | Checking_prepare _ -> decl.state <- Checking_own_layout prepared
       | Prepared _
       | Checking_own_layout _
       | Checking_seal_layout _
       | Checked _
       | Failed _ -> ());
      prepared)
;;

let substitute_compiled_kind
  fresh
  ~params
  ~args
  (kind : Signature.Type_decl.Kind.t)
  : Signature.Type_decl.Kind.t
  =
  let subst = Compiled_sig.substitute_params fresh ~params ~args in
  match kind with
  | Abstract -> Abstract
  | Abstract_unsized -> Abstract_unsized
  | Alias ty -> Alias (subst ty)
  | Variant ctors ->
    Variant
      (List.map ctors ~f:(fun c -> { c with args = List.map c.args ~f:subst }))
  | Record fields ->
    Record (List.map fields ~f:(fun f -> { f with ty = subst f.ty }))
;;

(* The kind of [decl] seen from [viewpoint], outside a seal around it: its
   member types keep the seal's abstract types opaque. *)
let viewed_kind t (decl : Decl.t) ~viewpoint =
  let key =
    { Viewed_key.decl = decl.name; viewpoint = Module_scope.path viewpoint }
  in
  match Hashtbl.find t.viewed_kinds key with
  | Some kind -> Some kind
  | None ->
    let from_compiled_seal =
      if Module_path.mentions_self decl.name.module_
      then None
      else
        Module_scope.crossed_seals viewpoint decl.name
        |> List.find_map ~f:(fun (seal : Module_scope.Seal.t) ->
          let%bind.Option compiled = t.seal_lookup ~viewpoint seal in
          let%bind.Option { decl = sig_decl; _ } =
            Compiled_sig.find_type compiled decl.decl.name.txt
          in
          match sig_decl.kind with
          | Abstract | Abstract_unsized -> None
          | (Alias _ | Variant _ | Record _) as kind
            when Compiled_sig.same_param_kinds
                   sig_decl.params
                   (Decl.params decl) ->
            Some
              (substitute_compiled_kind
                 t.fresh
                 ~params:sig_decl.params
                 ~args:(Decl.params decl)
                 kind)
          | Alias _ | Variant _ | Record _ -> None)
    in
    (match from_compiled_seal with
     | Some kind ->
       Hashtbl.set t.viewed_kinds ~key ~data:kind;
       Some kind
     | None ->
       (match
          match seen_manifest decl ~viewpoint with
          | Some { decl = { params; kind; _ }; _ } ->
            Ok
              (substitute_compiled_kind
                 t.fresh
                 ~params
                 ~args:(Decl.params decl)
                 kind)
          | None ->
            Undo.permanent (fun () ->
              viewed t ~viewpoint (fun () -> prepare_kind t decl))
            |> Result.map ~f:fst
        with
        | Ok kind ->
          Hashtbl.set t.viewed_kinds ~key ~data:kind;
          Some kind
        | Error _ -> None))
;;

(* The parameters [root] stores by value, as [viewpoint] sees it (by default,
   its own module). A type a seal makes abstract stores all of them, as the
   seal's interface tells no more, whether the program is checked whole or
   against interfaces. *)
let value_parameters ?viewpoint t (root : Decl.t) =
  Undo.permanent
  @@ fun () ->
  let visiting = Canonical_name.Hash_set.create () in
  (* A generated definition that is being evaluated is still opaque. Do not
     cache any summaries that could depend (even indirectly) on its layout. *)
  let complete = ref true in
  let rec visit (decl : Decl.t) ~viewpoint =
    (* Past a seal, as the seal describes it: if hidden, it's only seen inside,
       as itself. *)
    let seen =
      match viewpoint with
      | Some viewpoint
        when Module_scope.Type_visibility.is_abstract
               (Module_scope.type_visibility viewpoint decl.name) ->
        `Sealed_abstract
      | Some viewpoint ->
        (match Module_scope.sig_manifest viewpoint decl.name with
         | Some (_, sig_decl) -> `Viewed (viewpoint, sig_decl.name_loc)
         | None -> `Own)
      | None -> `Own
    in
    let infinite () =
      let loc =
        match seen with
        | `Viewed (_, loc) -> loc
        | `Own | `Sealed_abstract -> decl.decl.name.loc
      in
      Error (Typecheck_error.create ~loc (Infinite_type_layout decl.name))
    in
    match seen, decl.value_parameters with
    | `Sealed_abstract, _ -> Ok None
    | `Own, Some params -> Ok (Some params)
    | (`Own | `Viewed _), _ when Hash_set.mem visiting decl.name -> infinite ()
    | ((`Own | `Viewed _) as seen), _ ->
      let%bind.Result is_abstract_or_skip =
        match decl.compiled with
        | Some { kind = Abstract | Abstract_unsized; _ } ->
          Ok (Some (Abstract_layout.stored_parameters decl.name))
        | Some { kind = Variant _ | Record _ | Alias _; _ } -> Ok None
        | None ->
          let%map.Result kind = definition decl ~loc:decl.decl.name.loc in
          (match kind with
           | Splice _ ->
             complete := false;
             Some None
           | Abstract | Abstract_unsized ->
             Some (Abstract_layout.stored_parameters decl.name)
           | Malformed _ -> Some None
           | Record _ | Variant _ | Alias _ -> None)
      in
      (match is_abstract_or_skip with
       | Some result -> Ok result
       | None ->
         let%bind.Result kind, inner_viewpoint =
           match seen with
           | `Own ->
             let%map.Result { kind; _ } = prepare t decl in
             Some kind, decl.module_
           | `Viewed (viewpoint, _) ->
             Ok (viewed_kind t decl ~viewpoint, viewpoint)
         in
         let roots : Type.arg list option =
           match kind with
           | Some (Alias ty) -> Some [ ATy ty ]
           | Some (Record fields) ->
             Some
               (List.map fields ~f:(fun (field : Signature.Field.t) ->
                  Type.ATy field.ty))
           | Some (Variant constructors) ->
             Some
               (List.concat_map
                  constructors
                  ~f:(fun (ctor : Signature.Constructor.t) ->
                    List.map ctor.args ~f:(fun ty -> Type.ATy ty)))
           | Some (Abstract | Abstract_unsized) | None -> None
         in
         (match roots with
          | None -> Ok None
          | Some roots ->
            Hash_set.add visiting decl.name;
            let params =
              List.filter_mapi (Decl.params decl) ~f:(fun index -> function
                | ATy (TVar v) -> Some (v.id, index)
                | ARow (RVar v) -> Some (v.id, index)
                | AMode _ -> None
                | _ -> assert false)
              |> Int.Map.of_alist_exn
            in
            let stored = ref Int.Set.empty in
            let%map.Result () =
              Value_layout.iter
                ~con:(fun name ->
                  match find t t.types name with
                  | None -> Ok None
                  | Some { state = Failed _; _ } -> Ok None
                  | Some target ->
                    visit target ~viewpoint:(Some inner_viewpoint))
                ~var:(fun id ->
                  Option.iter (Map.find params id) ~f:(fun index ->
                    stored := Set.add !stored index);
                  Ok ())
                ~cycle:infinite
                roots
            in
            Hash_set.remove visiting decl.name;
            (match seen with
             | `Own when !complete -> decl.value_parameters <- Some !stored
             | `Own | `Viewed _ -> ());
            Some !stored))
  in
  visit root ~viewpoint
;;

let effective_viewpoint ~viewpoint (decl : Decl.t) =
  match viewpoint with
  | Some viewpoint -> viewpoint
  | None -> Module_scope.root decl.module_
;;

let decl_is_opaque ~viewpoint ?generated (decl : Decl.t) =
  match Module_scope.type_visibility viewpoint decl.name with
  | Transparent -> false
  | Abstract | Abstract_unsized -> true
  | Hidden -> not (Option.exists generated ~f:(fun g -> g decl.name))
;;

module Variance_node = struct
  type t =
    { name : Canonical_name.t
    ; key : Viewed_key.t
    ; params : Type.arg list
    ; kind : Signature.Type_decl.Kind.t
    ; index : int
    ; mutable lowlink : int
    ; mutable on_stack : bool
    ; mutable has_self_edge : bool
    ; mutable complete : bool
    }
end

(* A recursive group is solved by Tarjan SCC decomposition followed by a
   simultaneous least fixpoint per SCC, starting from [Bivariant]. Every
   declaration in an SCC that does not depend on an unresolved splice is cached
   once its SCC converges; a declaration whose splice is still computing isn't
   known, so what depends on it takes it to be invariant and isn't cached. *)
let immediate_variances ~viewpoint t name =
  match Builtin_type.find name with
  | Some builtin -> `Known (Some builtin.variances)
  | None ->
    (match find t t.types name with
     | None -> `Known None
     | Some decl ->
       let params = Decl.params decl in
       if List.is_empty params
       then `Known (Some [])
       else (
         let vp = effective_viewpoint ~viewpoint decl in
         if decl_is_opaque ~viewpoint:vp decl
         then `Known (Some (List.map params ~f:(fun _ -> Variance.Invariant)))
         else (
           let key =
             { Viewed_key.decl = decl.name; viewpoint = Module_scope.path vp }
           in
           match Hashtbl.find t.variances key with
           | Some variances -> `Known (Some variances)
           | None -> `Compute (decl, params, vp, key))))
;;

let variances ?viewpoint t name =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  match immediate_variances ~viewpoint t name with
  | `Known result -> result
  | `Compute (root_decl, root_params, root_vp, root_key) ->
    let next_index = ref 0 in
    let stack = Stack.create () in
    let nodes = Canonical_name.Table.create () in
    let solved : Variance.t list option Canonical_name.Table.t =
      Canonical_name.Table.create ()
    in
    let incomplete = Canonical_name.Hash_set.create () in
    let decl_kind (decl : Decl.t) ~vp =
      Undo.permanent (fun () ->
        match Module_scope.sig_manifest vp decl.name with
        | Some _ ->
          (match viewed_kind t decl ~viewpoint:vp with
           | Some kind -> Ok kind
           | None -> Error `Failed)
        | None ->
          (match decl.decl.kind, decl.state with
           | Splice _, _ | _, Checking_prepare _ -> Error `Incomplete
           | _, _ ->
             Result.map_error (prepare t decl) ~f:(fun _ -> `Failed)
             |> Result.map ~f:(fun ({ kind; _ } : Decl.Prepared.t) -> kind)))
    in
    let solve_scc (scc : Variance_node.t list) =
      let scc_complete = List.for_all scc ~f:(fun node -> node.complete) in
      let record (node : Variance_node.t) variances =
        Hashtbl.set solved ~key:node.name ~data:(Some variances);
        if scc_complete
        then Hashtbl.set t.variances ~key:node.key ~data:variances
        else Hash_set.add incomplete node.name
      in
      match scc with
      | [ node ] when not node.has_self_edge ->
        let con dep = Hashtbl.find solved dep |> Option.join in
        let variances =
          Param_variance.compute ~con ~params:node.params node.kind
        in
        record node variances
      | _ ->
        let current = Canonical_name.Table.create () in
        List.iter scc ~f:(fun node ->
          Hashtbl.set
            current
            ~key:node.name
            ~data:(List.map node.params ~f:(fun _ -> Variance.Bivariant)));
        let con dep =
          match Hashtbl.find current dep with
          | Some variances -> Some variances
          | None -> Hashtbl.find solved dep |> Option.join
        in
        let rec iterate () =
          let changed = ref false in
          List.iter scc ~f:(fun node ->
            let prev = Hashtbl.find_exn current node.name in
            let next =
              Param_variance.compute ~con ~params:node.params node.kind
            in
            if not ([%equal: Variance.t list] prev next)
            then (
              Hashtbl.set current ~key:node.name ~data:next;
              changed := true));
          if !changed then iterate ()
        in
        iterate ();
        List.iter scc ~f:(fun node ->
          record node (Hashtbl.find_exn current node.name))
    in
    let rec visit target : [ `On_stack of Variance_node.t | `Done ] =
      match immediate_variances ~viewpoint t target with
      | `Known result ->
        Hashtbl.set solved ~key:target ~data:result;
        `Done
      | `Compute (decl, params, vp, key) -> visit_decl target decl params vp key
    and visit_decl target decl params vp key =
      match decl_kind decl ~vp with
      | Error `Incomplete ->
        Hashtbl.set solved ~key:target ~data:None;
        Hash_set.add incomplete target;
        `Done
      | Error `Failed ->
        Hashtbl.set
          solved
          ~key:target
          ~data:(Some (List.map params ~f:(fun _ -> Variance.Invariant)));
        Hash_set.add incomplete target;
        `Done
      | Ok kind ->
        (match Hashtbl.find t.variances key with
         | Some variances ->
           Hashtbl.set solved ~key:target ~data:(Some variances);
           `Done
         | None ->
           let index = !next_index in
           incr next_index;
           let node : Variance_node.t =
             { name = target
             ; key
             ; params
             ; kind
             ; index
             ; lowlink = index
             ; on_stack = true
             ; has_self_edge = false
             ; complete = true
             }
           in
           Hashtbl.set nodes ~key:target ~data:node;
           Stack.push stack node;
           let seen_edges = Canonical_name.Hash_set.create () in
           ignore
             (Param_variance.compute
                ~params:node.params
                ~con:(fun dep ->
                  if Canonical_name.equal dep target
                  then node.has_self_edge <- true
                  else if not (Hash_set.mem seen_edges dep)
                  then (
                    Hash_set.add seen_edges dep;
                    match Hashtbl.find solved dep with
                    | Some _ ->
                      if Hash_set.mem incomplete dep then node.complete <- false
                    | None ->
                      (match Hashtbl.find nodes dep with
                       | Some dep_node ->
                         assert dep_node.on_stack;
                         node.lowlink <- Int.min node.lowlink dep_node.index
                       | None ->
                         (match visit dep with
                          | `On_stack dep_node ->
                            node.lowlink
                            <- Int.min node.lowlink dep_node.lowlink
                          | `Done ->
                            if Hash_set.mem incomplete dep
                            then node.complete <- false)));
                  None)
                node.kind
              : Variance.t list);
           if node.lowlink = node.index
           then (
             let rec pop acc =
               let top = Stack.pop_exn stack in
               top.on_stack <- false;
               let acc = top :: acc in
               if Canonical_name.equal top.name target then acc else pop acc
             in
             solve_scc (pop []);
             `Done)
           else `On_stack node)
    in
    ignore
      (visit_decl name root_decl root_params root_vp root_key
       : [ `On_stack of Variance_node.t | `Done ]);
    Hashtbl.find solved name |> Option.join
;;

let define t (decl : Decl.t) =
  let%bind.Result { kind; reflected } = prepare t decl in
  let%bind.Result (_ : Int.Set.t option) = value_parameters t decl in
  let canonical_name name = Canonical_name.create decl.name.module_ name in
  let reflected =
    Option.map reflected ~f:(fun kind ->
      { Reflected_decl.params = decl.decl.params; kind })
  in
  let checked =
    { Signature.Type_decl.name = decl.decl.name.txt
    ; params = Decl.params decl
    ; kind
    }
  in
  if not (Module_path.mentions_self decl.name.module_)
  then (
    if not (Set.mem builtin_names decl.name)
    then t.on_type_decl ~name:decl.name ~decl:checked;
    match kind with
    | Alias _ | Abstract | Abstract_unsized -> ()
    | Variant constructors ->
      let result = Type.TCon (decl.name, Decl.params decl) in
      List.iteri constructors ~f:(fun index { name; args; modalities } ->
        let name = canonical_name name in
        Hashtbl.add_exn
          t.constructors
          ~key:name
          ~data:
            { Constructor.name
            ; type_name = decl.name
            ; index
            ; args
            ; result
            ; modalities
            })
    | Record fields ->
      let record_type =
        { Typed.Record_type.name = decl.name
        ; fields =
            Array.of_list_map fields ~f:(fun (field : Signature.Field.t) ->
              canonical_name field.name)
        }
      in
      List.iteri fields ~f:(fun index { name = _; ty; modality } ->
        Hashtbl.add_exn
          t.fields
          ~key:record_type.fields.(index)
          ~data:
            { Field.record_type
            ; index
            ; record = TCon (decl.name, Decl.params decl)
            ; ty
            ; modality
            }));
  decl.state <- Checking_seal_layout { decl = checked; reflected };
  (* As the seals around it describe it, as when the program is checked against
     them. *)
  let%map.Result (_ : Int.Set.t option) =
    value_parameters t decl ~viewpoint:(Module_scope.root decl.module_)
  in
  decl.state <- Checked { decl = checked; reflected };
  checked
;;

let layouts t = Set_once.get_exn t.layouts

(* Each part of a type the typechecker looks through. *)
let work = Work.create "typecheck.types"

(* Whether [root] is pointer-free, taking the layouts not known yet, which it
   collects, to be: [`Nominal] is a declared type of arguments known to be
   pointer-free or not. *)
module Nominal_key = struct
  module T = struct
    type t = Canonical_name.t * bool list [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* Of [reaches_no_cell]: a link or a record or variant with what is known of the
   parameters, or a nominal type with what is known of its arguments. *)
module Reach_key = struct
  module T = struct
    type t =
      | Link of int * (int * bool) list
      | Row_link of int * (int * bool) list
      | Structural of int * (int * bool) list
      | Nominal of Nominal_key.t
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let builtin_pointer_free (builtin : Builtin_type.t) =
  match builtin.layout with
  | Pointer_free -> true
  | Has_pointers -> false
;;

let pointer_free' ~viewpoint ?generated t ~check root =
  Option.iter viewpoint ~f:(record_viewpoint t);
  let vp_path = Option.map viewpoint ~f:Module_scope.path in
  let can_cache = Option.is_none generated && Mode.Private.Undo.cacheable () in
  let collected = ref [] in
  let unknown layout =
    collected := layout :: !collected;
    true
  in
  (* The variables whose layouts are collected, and whether a declaration whose
     splice is being computed was reached, since the innermost [Link] being
     found. *)
  let reached = ref [] in
  let reached_pending = ref false in
  let unknown_var var =
    reached := var :: !reached;
    unknown (Var_layout.of_ty (layouts t) ~viewpoint:vp_path var)
  in
  (* What [f] collects, set apart. *)
  let collecting f =
    let outer = !collected in
    collected := [];
    let result = f () in
    let mine =
      List.dedup_and_sort !collected ~compare:(fun a b ->
        Int.compare (Mode.Layout.id a) (Mode.Layout.id b))
    in
    collected := outer;
    result, mine
  in
  let visiting = Canonical_name.Hash_set.create () in
  let visiting_ids = Int.Hash_set.create () in
  (* Shared aliases and nodes are visited once: a DAG of them is linear. *)
  let nominals = Nominal_key.Table.create () in
  let nodes = Int.Table.create () in
  let links = Int.Table.create () in
  let visit id ~f =
    (not (Hash_set.mem visiting_ids id))
    &&
    (Hash_set.add visiting_ids id;
     let result = f () in
     Hash_set.remove visiting_ids id;
     result)
  in
  let node ?(table = nodes) params id ~f =
    if not (Map.is_empty params)
    then visit id ~f
    else (
      match Hashtbl.find table id with
      | Some (result, mine) ->
        collected := mine @ !collected;
        result
      | None ->
        let ((result, mine) as data) = collecting (fun () -> visit id ~f) in
        Hashtbl.set table ~key:id ~data;
        collected := mine @ !collected;
        result)
  in
  let rec ty_ params (ty : Type.ty) =
    Work.incr work;
    match ty with
    | TVar { id; state = Generic; _ } when Map.mem params id ->
      Map.find_exn params id
    | TVar ({ id; state = Link target; _ } as var) ->
      let compute () =
        node ~table:links params id ~f:(fun () -> ty_ params target)
      in
      (match Type.frontier var with
       | Some frontier when Map.is_empty params ->
         link var ~target ~frontier ~compute
       | Some _ | None -> compute ())
    | _ ->
      (match Type.canonical_ty ty with
       | TVar ({ state = Unbound _; _ } as var) -> unknown_var var
       | TVar _
       | TArrow _
       | TCode _
       | TPackage _
       | TImplicit _
       | TCoroutine _
       | TFrame _ -> false
       | TCon (name, args) ->
         (match Builtin_type.find name with
          | Some builtin -> builtin_pointer_free builtin
          | None ->
            (match find t t.types name with
             | Some decl ->
               let vp = effective_viewpoint ~viewpoint decl in
               if decl_is_opaque ~viewpoint:vp ?generated decl
               then false
               else (
                 match decl with
                 | { decl = { kind = Splice _; _ }
                   ; state = Unchecked | Prepared _
                   ; _
                   }
                   when Option.is_none (Module_scope.sig_manifest vp decl.name)
                   -> pending params decl args
                 | { state = Checking_prepare _ | Checking_own_layout _; _ }
                   when Option.is_none (Module_scope.sig_manifest vp decl.name)
                   -> pending params decl args
                 | _ -> nominal name (List.map args ~f:(arg params)))
             | None -> false))
       | TTuple tys -> List.for_all tys ~f:(ty_ params)
       | TRecord { id; row } | TVariant { id; row } ->
         node params id ~f:(fun () -> row_ params row))
  and row_ params (row : Type.row) =
    match row with
    | RVar { id; state = Generic; _ } when Map.mem params id ->
      Map.find_exn params id
    | RVar { id; state = Link target; _ } ->
      node ~table:links params id ~f:(fun () -> row_ params target)
    | _ ->
      (match Type.canonical_row row with
       | REmpty -> true
       | RVar ({ state = Unbound _; _ } as var) ->
         unknown (Var_layout.of_row (layouts t) ~viewpoint:vp_path var)
       | RVar _ -> false
       | RExtend (_, presence, _, _, entry, rest) ->
         (match Type.canonical_presence presence with
          | Absent -> true
          | Present -> ty_ params entry
          | PVar var ->
            let presence () =
              Var_layout.of_presence (layouts t) ~viewpoint:vp_path var
            in
            (match collecting (fun () -> ty_ params entry) with
             | false, _ -> unknown (presence ())
             | true, [] -> true
             | true, entry ->
               (* Has pointers once present with an entry that has. *)
               unknown (Var_layout.both (layouts t) (presence ()) entry)))
         && row_ params rest)
  and arg params : Type.arg -> bool = function
    | ATy entry -> ty_ params entry
    | ARow entry -> row_ params entry
    | AMode _ -> true
  (* Its definition may reach one a splice is computing. *)
  and nominal name args =
    match Hashtbl.find nominals (name, args) with
    | Some (result, mine) ->
      collected := mine @ !collected;
      result
    | None ->
      let ((result, mine) as data) =
        collecting (fun () -> nominal' name args)
      in
      if not (Hash_set.mem visiting name)
      then Hashtbl.set nominals ~key:(name, args) ~data;
      collected := mine @ !collected;
      result
  and link var ~target ~frontier ~compute =
    match
      if can_cache
      then
        Link_layout.find t.link_layouts var ~target ~frontier ~viewpoint:vp_path
      else None
    with
    | Some { pointer_free; depends_on; _ } ->
      List.iter depends_on ~f:(fun var -> ignore (unknown_var var : bool));
      pointer_free
    | None ->
      let outer = !reached
      and outer_pending = !reached_pending in
      reached := [];
      reached_pending := false;
      let pointer_free, mine = collecting compute in
      let depends_on = !reached
      and pending = !reached_pending in
      reached := depends_on @ outer;
      reached_pending := pending || outer_pending;
      collected := mine @ !collected;
      let ids layouts = List.map layouts ~f:Mode.Layout.id |> Int.Set.of_list in
      (* Only what is found again from the variables is kept. *)
      if can_cache
         && (not pending)
         && Set.equal
              (ids mine)
              (ids
                 (List.map
                    depends_on
                    ~f:(Var_layout.of_ty (layouts t) ~viewpoint:vp_path)))
      then
        Link_layout.set
          t.link_layouts
          ~forgetting:t.forgetting
          var
          { target
          ; frontier
          ; generic = Link_layout.generic frontier
          ; viewpoint = vp_path
          ; pointer_free
          ; depends_on =
              List.dedup_and_sort depends_on ~compare:(fun a b ->
                Int.compare a.Type.Var.id b.id)
          };
      pointer_free
  (* Has pointers once its definition does, or an argument that has pointers
     where the definition gives it pointers. *)
  and pending params (decl : Decl.t) args =
    reached_pending := true;
    let own =
      match decl.pending_layouts with
      | Some layouts -> layouts
      | None ->
        let fresh () = Var_layout.above (layouts t) [] in
        let layouts =
          { Pending_layouts.whole = fresh ()
          ; args =
              List.map (Decl.params decl) ~f:(function
                | ATy _ | ARow _ -> Some (fresh ())
                | AMode _ -> None)
          }
        in
        decl.pending_layouts <- Some layouts;
        layouts
    in
    unknown own.whole
    && List.for_alli args ~f:(fun index arg' ->
      match arg' with
      | Type.AMode _ -> true
      | ATy _ | ARow _ ->
        let layout = Option.value_exn (List.nth_exn own.args index) in
        (match collecting (fun () -> arg params arg') with
         | false, _ -> unknown layout
         | true, [] -> true
         | true, lowers -> unknown (Var_layout.both (layouts t) layout lowers)))
  and nominal' name args =
    (not (Hash_set.mem visiting name))
    &&
    match find t t.types name with
    | None -> false
    | Some decl ->
      let vp = effective_viewpoint ~viewpoint decl in
      if decl_is_opaque ~viewpoint:vp ?generated decl
      then false
      else (
        let kind =
          match Module_scope.sig_manifest vp decl.name with
          | Some _ ->
            Option.map (viewed_kind t decl ~viewpoint:vp) ~f:(fun kind ->
              Decl.params decl, kind)
          | None ->
            (* A type computed by a splice isn't forced: that may need what is
               being checked. *)
            (match decl.state with
             | Checked { decl = checked; _ } ->
               Some (checked.params, checked.kind)
             | Checking_seal_layout { decl = checked; _ } ->
               reached_pending := true;
               Some (checked.params, checked.kind)
             | Checking_prepare _ | Checking_own_layout _ | Failed _ -> None
             | Unchecked | Prepared _ ->
               (match decl.decl.kind with
                | Splice _ -> None
                | Variant _
                | Record _
                | Alias _
                | Abstract
                | Abstract_unsized
                | Malformed _ ->
                  Result.ok (check name)
                  |> Option.map ~f:(fun (checked : Signature.Type_decl.t) ->
                    checked.params, checked.kind)))
        in
        match kind with
        | None -> false
        | Some (decl_params, kind) ->
          Hash_set.add visiting name;
          let params =
            List.zip_exn decl_params args
            |> List.filter_map ~f:(fun (param, pointer_free) ->
              match param with
              | ATy (TVar v) -> Some (v.id, pointer_free)
              | ARow (RVar v) -> Some (v.id, pointer_free)
              | _ -> None)
            |> Int.Map.of_alist_exn
          in
          let result =
            match kind with
            | Abstract | Abstract_unsized ->
              Option.exists (Builtin_type.find name) ~f:builtin_pointer_free
            | Alias body -> ty_ params body
            | Record fields ->
              List.for_all fields ~f:(fun (field : Signature.Field.t) ->
                ty_ params field.ty)
            | Variant constructors ->
              List.for_all
                constructors
                ~f:(fun (ctor : Signature.Constructor.t) ->
                  List.for_all ctor.args ~f:(ty_ params))
          in
          Hash_set.remove visiting name;
          result)
  in
  collecting (fun () ->
    match root with
    | `Ty ty -> ty_ Int.Map.empty ty
    | `Nominal (name, args) -> nominal name args)
;;

let layout_of' ~viewpoint ?generated t ~check root : Var_layout.Layout_of.t =
  match pointer_free' ~viewpoint ?generated t ~check root with
  | false, _ -> Has_pointers
  | true, unknown ->
    (match Mode.Layout.roots unknown with
     | [] -> Pointer_free
     | layouts -> Depends layouts)
;;

(* Once its splice has computed its definition, what was taken of it while it
   was being computed. *)
let decide_pending t (decl : Decl.t) ~check =
  Option.iter decl.pending_layouts ~f:(fun { whole; args } ->
    (* What depends on them may be in an attempt, which mustn't keep them. *)
    Undo.when_settled
    @@ fun () ->
    decl.pending_layouts <- None;
    let reason why =
      Mode.Reason.layout
        ~loc:decl.decl.name.loc
        (sprintf "its type turned out to be %s, %s" decl.decl.name.txt why)
    in
    let decide ~why layout pointer_free =
      match
        layout_of'
          ~viewpoint:(Some decl.module_)
          t
          ~check
          (`Nominal (decl.name, pointer_free))
      with
      | Pointer_free ->
        Mode.Layout.pointer_free layout;
        Ok ()
      | Has_pointers -> Mode.Layout.raise layout ~because:[ reason why ]
      | Depends lowers ->
        List.fold_result lowers ~init:() ~f:(fun () lower ->
          Mode.Layout.add_below ~lower layout)
    in
    let all = List.map args ~f:(fun _ -> true) in
    decide ~why:"whose definition has pointers" whole all
    :: List.filter_mapi args ~f:(fun index layout ->
      Option.map layout ~f:(fun layout ->
        decide
          ~why:"which has pointers when an argument that has them is"
          layout
          (List.mapi all ~f:(fun index' _ -> index <> index'))))
    |> List.iter ~f:(function
      | Ok () -> ()
      | Error error ->
        ignore
          (t.report
             (Typecheck_error.create ~loc:decl.decl.name.loc (Mode_error error))
           : Error_sink.Reported.t)))
;;

let rec check t name =
  let decl = find_exn t t.types name in
  let fail_decl error =
    (* Reported here, as the code that first used the declaration may be
       abandoned, and later uses are [Already_reported]. *)
    let reported =
      report_failed
        ?report:decl.report_override
        t
        ~wrap_error:decl.wrap_error
        error
    in
    decl.state <- Failed reported;
    Typecheck_error.already_reported reported
  in
  match decl.state with
  | Checked { decl; _ } | Checking_seal_layout { decl; _ } -> Ok decl
  | Failed reported -> Error (Typecheck_error.already_reported reported)
  | Checking_prepare { reentered = false } ->
    (* Re-entered during [prepare_kind] (e.g. reflection from a declaration
       splice that this type depends on): run one bounded [prepare_kind] pass so
       [Module_scope] reports any declaration-splice cycle at the real site,
       never calling [define] twice and never recursing further. *)
    (match decl.decl.kind with
     | Splice _ when Module_scope.defining decl.module_ decl.decl.name.txt ->
       Module_scope.force_definition
         decl.module_
         decl.decl.name.txt
         ~loc:decl.decl.name.loc
       |> Result.map_error ~f:decl.wrap_error
       |> Result.bind ~f:(fun () ->
         Error
           (Typecheck_error.create
              ~loc:decl.decl.name.loc
              (Cyclic_type_alias decl.name)))
     | Splice _
     | Variant _
     | Record _
     | Alias _
     | Abstract
     | Abstract_unsized
     | Malformed _ ->
       Undo.permanent (fun () ->
         decl.state <- Checking_prepare { reentered = true };
         Exn.protect
           ~finally:(fun () ->
             match decl.state with
             | Checking_prepare { reentered = true } ->
               decl.state <- Checking_prepare { reentered = false }
             | Checking_prepare { reentered = false }
             | Unchecked
             | Prepared _
             | Checking_own_layout _
             | Checking_seal_layout _
             | Checked _
             | Failed _ -> ())
           ~f:(fun () ->
             match
               viewed t ~viewpoint:decl.module_ (fun () -> prepare_kind t decl)
             with
             | Error error -> Error (fail_decl error)
             | Ok _ ->
               Error
                 (fail_decl
                    (Typecheck_error.create
                       ~loc:decl.decl.name.loc
                       (Cyclic_type_alias decl.name))))))
  | Checking_prepare { reentered = true } | Checking_own_layout _ ->
    Error
      (Typecheck_error.create
         ~loc:decl.decl.name.loc
         (Cyclic_type_alias decl.name))
  | (Unchecked | Prepared _) as prev_state ->
    let next_state : Decl.State.t =
      match prev_state with
      | Prepared prepared -> Checking_own_layout prepared
      | Unchecked
      | Checking_prepare _
      | Checking_own_layout _
      | Checking_seal_layout _
      | Checked _
      | Failed _ -> Checking_prepare { reentered = false }
    in
    let run () =
      Undo.permanent
      @@ fun () ->
      decl.state <- next_state;
      Exn.protect
        ~finally:(fun () ->
          match decl.state with
          | Checking_prepare _ -> decl.state <- prev_state
          | Checking_own_layout prepared -> decl.state <- Prepared prepared
          | Checking_seal_layout _
          | Checked _
          | Failed _
          | Unchecked
          | Prepared _ -> ())
        ~f:(fun () ->
          (match decl.decl.kind with
           | Splice _ ->
             Module_scope.force_definition
               decl.module_
               decl.decl.name.txt
               ~loc:decl.decl.name.loc
             |> Result.map_error ~f:decl.wrap_error
           | Variant _
           | Record _
           | Alias _
           | Abstract
           | Abstract_unsized
           | Malformed _ -> Ok ())
          |> Result.bind ~f:(fun () ->
            match decl.state with
            | Checked { decl = checked; _ }
            | Checking_seal_layout { decl = checked; _ } -> Ok checked
            | Failed reported ->
              Error (Typecheck_error.already_reported reported)
            | Unchecked
            | Prepared _
            | Checking_prepare _
            | Checking_own_layout _ -> define t decl)
          |> Result.map ~f:(fun checked ->
            decide_pending t decl ~check:(check t);
            checked)
          |> Result.map_error ~f:fail_decl)
    in
    if Module_path.mentions_self name.module_
    then run ()
    else t.attribute.within name run
;;

let declare_local_syntax_type
  ?report
  ?(local_lookup = Local_lookup.empty)
  t
  module_
  (name : Canonical_name.t)
  (decl : Type_decl.t)
  =
  match Type_decl_check.abstract_unsized ~type_name:decl.name.txt decl with
  | Some err ->
    let reported = (Option.value report ~default:t.report) err in
    Error (Typecheck_error.already_reported reported)
  | None ->
    Hashtbl.set t.declared_types ~key:name ~data:decl.name.loc;
    record_type_reference t ~module_ name ~loc:decl.name.loc;
    (match decl.kind with
     | Variant constructors ->
       List.iter constructors ~f:(fun ((ctor : Name.t), _) ->
         Hashtbl.set
           t.declared_members
           ~key:(Canonical_name.create name.module_ ctor.txt)
           ~data:ctor.loc)
     | Record fields ->
       List.iter fields ~f:(fun ((field : Name.t), _) ->
         Hashtbl.set
           t.declared_members
           ~key:(Canonical_name.create name.module_ field.txt)
           ~data:field.loc)
     | Alias _ | Abstract | Abstract_unsized | Splice _ | Malformed _ -> ());
    declare_sig ?report ~local_lookup t module_ name decl;
    let%map.Result checked = check t name in
    (match checked.kind with
     | Alias _ | Abstract | Abstract_unsized -> ()
     | Variant constructors ->
       List.iter constructors ~f:(fun (c : Signature.Constructor.t) ->
         let key = Canonical_name.create name.module_ c.name in
         Hashtbl.set t.constructor_types ~key ~data:name)
     | Record fields ->
       List.iter fields ~f:(fun (f : Signature.Field.t) ->
         let key = Canonical_name.create name.module_ f.name in
         Hashtbl.set t.field_types ~key ~data:name));
    checked
;;

(* Whether checking [root] could evaluate a splice (directly, or through an
   unchecked declaration whose definition or by-value layout it would force). *)
let decl_reaches_splice t root =
  let seen = Canonical_name.Hash_set.create () in
  let rec visit_decl (decl : Decl.t) =
    match decl.state with
    | Checked _ | Failed _ -> false
    | Checking_prepare _ | Checking_own_layout _ | Checking_seal_layout _ ->
      true
    | Unchecked | Prepared _ ->
      if not
           (Hash_set.strict_add seen decl.name |> Hash_set.Ok_or_duplicate.is_ok)
      then false
      else
        kind_has_splice decl.decl.kind
        || kind_reaches_splice decl.module_ decl.decl.kind
  and kind_reaches_splice module_ = function
    | Splice _ -> true
    | Abstract | Abstract_unsized -> false
    | Alias ty -> expr_reaches_splice module_ ~by_value:true ty
    | Variant constructors ->
      List.exists constructors ~f:(fun (_, args) ->
        List.exists args ~f:(expr_reaches_splice module_ ~by_value:true))
    | Record fields ->
      List.exists fields ~f:(fun (_, ty) ->
        expr_reaches_splice module_ ~by_value:true ty)
    | Malformed kind -> kind_reaches_splice module_ kind
  and expr_reaches_splice module_ ~by_value (expr : Type_expr.t) =
    match expr.txt with
    | Splice _ -> true
    | Var _ | Wildcard -> false
    | Arrow (a, b) | Curried_arrow (a, _, b) ->
      expr_reaches_splice module_ ~by_value:false a
      || expr_reaches_splice module_ ~by_value:false b
    | Implicit_arrow (_, mty, b) ->
      mty_reaches_splice module_ mty
      || expr_reaches_splice module_ ~by_value:false b
    | Code { inner; context } ->
      expr_reaches_splice module_ ~by_value:false inner
      || row_reaches_splice module_ ~by_value:false context
    | Tuple tys -> List.exists tys ~f:(expr_reaches_splice module_ ~by_value)
    | Record row | Variant row -> row_reaches_splice module_ ~by_value row
    | Mut ty
    | Immut ty
    | Maybe_mut (_, ty)
    | Maybe_present (_, ty)
    | Moded (ty, _)
    | Write_mode (ty, _)
    | Constrained (ty, _)
    | Recursive (ty, _)
    | Modality (ty, _) -> expr_reaches_splice module_ ~by_value ty
    | Bounded (ty, bounds) ->
      expr_reaches_splice module_ ~by_value ty
      || List.exists bounds ~f:(fun (bound : Type_expr.Bound.t) ->
        match bound.txt with
        | Row_bound { lower; upper; _ } ->
          row_reaches_splice module_ ~by_value:false lower
          || row_reaches_splice module_ ~by_value:false upper
        | Presence_bound _ -> false
        | Equal { left; right; _ } ->
          expr_reaches_splice module_ ~by_value:false left
          || expr_reaches_splice module_ ~by_value:false right
        | Assign { ty; _ } -> expr_reaches_splice module_ ~by_value:false ty)
    | Package mty -> mty_reaches_splice module_ mty
    | Coroutine { arg; yield; ret; frame } ->
      expr_reaches_splice module_ ~by_value:false arg
      || expr_reaches_splice module_ ~by_value:false yield
      || expr_reaches_splice module_ ~by_value:false ret
      || Option.exists frame ~f:(function
        | Wildcard _ -> false
        | Type ty -> expr_reaches_splice module_ ~by_value ty)
    | Unboxed_arrow { arg; ret; frame } ->
      expr_reaches_splice module_ ~by_value:false arg
      || expr_reaches_splice module_ ~by_value:false ret
      || Option.exists frame ~f:(function
        | Wildcard _ -> false
        | Type ty -> expr_reaches_splice module_ ~by_value ty)
    | Con (path, args) ->
      (match Module_scope.peek module_ Type path.txt with
       | Needs_splice -> true
       | Not_found ->
         List.exists args ~f:(function
           | Ty ty -> expr_reaches_splice module_ ~by_value ty
           | Row row -> row_reaches_splice module_ ~by_value row
           | Mode _ -> false)
       | Found name ->
         let target = find t t.types name in
         let is_opaque_ptr =
           match target with
           | Some d -> Builtin_type.by_value_indirection d.name
           | None -> false
         in
         let arg_by_value = by_value && not is_opaque_ptr in
         let args_reach =
           List.exists args ~f:(function
             | Ty ty -> expr_reaches_splice module_ ~by_value:arg_by_value ty
             | Row row -> row_reaches_splice module_ ~by_value:arg_by_value row
             | Mode _ -> false)
         in
         let target_reaches =
           match target with
           | None -> false
           | Some target ->
             (match target.decl.kind with
              | Splice _ | Alias _ -> visit_decl target
              | Variant _ | Record _ | Abstract | Abstract_unsized | Malformed _
                -> by_value && visit_decl target)
         in
         args_reach || target_reaches)
  and row_reaches_splice module_ ~by_value (row : Type_expr.row) =
    match row.txt with
    | Empty | Var _ -> false
    | Extend (_, ty, rest) ->
      expr_reaches_splice module_ ~by_value ty
      || row_reaches_splice module_ ~by_value rest
    | Absent (_, rest) -> row_reaches_splice module_ ~by_value rest
  and mty_reaches_splice module_ (mty : Syntax.Module_type.t) =
    match mty.txt with
    | Path _ -> true
    | Sig items ->
      List.exists items ~f:(fun (item : Syntax.Module_type.Item.t) ->
        match item.txt with
        | Type decl -> kind_reaches_splice module_ decl.kind
        | Val { ty; _ } -> expr_reaches_splice module_ ~by_value:true ty
        | Exception (_, tys) ->
          List.exists tys ~f:(expr_reaches_splice module_ ~by_value:true)
        | Module (_, sub) | Module_type (_, sub) | Include sub ->
          mty_reaches_splice module_ sub
        | Implicit_module { implicit_params; mty; _ } ->
          List.exists implicit_params ~f:(fun (_, p) ->
            mty_reaches_splice module_ p)
          || mty_reaches_splice module_ mty
        | Module_alias _
        | Include_splice _
        | Apply _
        | Include_apply _
        | Default_apply _
        | Apply_rest _ -> true)
    | With (inner, With_type (_, decl)) ->
      mty_reaches_splice module_ inner || kind_reaches_splice module_ decl.kind
    | With (_, With_module _) -> true
    | Functor ((_, param), res) ->
      mty_reaches_splice module_ param || mty_reaches_splice module_ res
  in
  visit_decl root
;;

let ensure_with t ~visited =
  let visit id =
    Hash_set.strict_add visited id |> Hash_set.Ok_or_duplicate.is_ok
  in
  let rec walk_ty (ty : Type.ty) =
    match ty with
    | TVar { id; state = Link next; _ } -> if visit id then walk_ty next
    | TVar { state = Unbound _ | Generic; _ } -> ()
    | TCon (name, args) ->
      List.iter args ~f:walk_arg;
      ensure_con name
    | TArrow (arg, res, _) ->
      walk_ty arg;
      walk_ty res
    | TTuple tys -> List.iter tys ~f:walk_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.iter [ arg; yield; ret; frame ] ~f:walk_ty
    | TFrame { id = _; args } -> List.iter args ~f:walk_ty
    | TCode { inner; context } ->
      walk_ty inner;
      walk_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if visit id then walk_row row
    | TPackage psig -> walk_package_sig psig
    | TImplicit { param; body } ->
      List.iter param.with_types ~f:(fun w -> walk_ty w.rhs);
      List.iter param.sig_types ~f:(fun (_, st) -> Option.iter st ~f:walk_ty);
      Option.iter param.inline_sig ~f:walk_package_sig;
      walk_ty body
  and walk_package_sig (psig : Type.package_sig) =
    List.iter psig.items ~f:(function
      | Type.PVal { ty; _ } -> walk_ty ty
      | PException { args; _ } -> List.iter args ~f:walk_ty
      | PType { kind; _ } ->
        (match kind with
         | PAbstract -> ()
         | PAlias ty -> walk_ty ty
         | PVariant ctors ->
           List.iter ctors ~f:(fun (_, args, _) -> List.iter args ~f:walk_ty)
         | PRecord fields -> List.iter fields ~f:(fun (_, ty, _) -> walk_ty ty))
      | PModule { sig_; _ } | PModule_type { sig_; _ } -> walk_package_sig sig_
      | PModule_alias _ -> ())
  and walk_arg (arg : Type.arg) =
    match arg with
    | ATy ty -> walk_ty ty
    | ARow row -> walk_row row
    | AMode _ -> ()
  and walk_row (row : Type.row) =
    match row with
    | REmpty -> ()
    | RVar { id; state = Link next; _ } -> if visit id then walk_row next
    | RVar { state = Unbound _ | Generic; _ } -> ()
    | RExtend (_, _, _, _, ty, rest) ->
      walk_ty ty;
      walk_row rest
  and ensure_con name =
    if (not (Set.mem builtin_names name))
       && not (Hash_set.mem t.ensured_types name)
    then (
      match find t t.types name with
      | None -> ()
      | Some decl ->
        let checked =
          match decl.state with
          | Checked { decl; _ } -> Some decl
          | Checking_prepare _
          | Checking_own_layout _
          | Checking_seal_layout _
          | Failed _ -> None
          | Unchecked | Prepared _ ->
            if decl_reaches_splice t decl
            then None
            else Result.ok (check t name)
        in
        (match checked with
         | Some checked ->
           Hash_set.add t.ensured_types name;
           walk_kind checked.kind
         | None ->
           if Option.is_some (Decl.failed_witness decl)
           then Hash_set.add t.ensured_types name))
  and walk_kind (kind : Signature.Type_decl.Kind.t) =
    match kind with
    | Abstract | Abstract_unsized -> ()
    | Alias ty -> walk_ty ty
    | Variant constructors ->
      List.iter constructors ~f:(fun (c : Signature.Constructor.t) ->
        List.iter c.args ~f:walk_ty)
    | Record fields ->
      List.iter fields ~f:(fun (f : Signature.Field.t) -> walk_ty f.ty)
  in
  walk_ty, ensure_con
;;

let ensure_decl t name =
  let _, ensure_con = ensure_with t ~visited:(Int.Hash_set.create ()) in
  ensure_con name
;;

let check_decl_if_safe t (name : Canonical_name.t) =
  match find t t.types name with
  | None -> None
  | Some decl ->
    (match decl.state with
     | Checked { decl; _ } | Checking_seal_layout { decl; _ } -> Some decl
     | Checking_prepare _ | Checking_own_layout _ | Failed _ -> None
     | Unchecked | Prepared _ ->
       (match decl.compiled with
        | Some compiled -> Some compiled
        | None ->
          if decl_reaches_splice t decl then None else Result.ok (check t name)))
;;

let ensure_types t ty =
  let walk_ty, _ = ensure_with t ~visited:(Int.Hash_set.create ()) in
  walk_ty ty
;;

let ensure_expr_types t root =
  let walk_ty, ensure_con = ensure_with t ~visited:(Int.Hash_set.create ()) in
  let rec walk_pattern (pattern : Typed.Pattern.t) =
    walk_ty pattern.ty;
    match pattern.desc with
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> ()
    | Deref p | Poly_variant (_, Some p) -> walk_pattern p
    | Tuple ps | Array { items = ps; open_ = _ } | Construct (_, ps) | Error ps
      -> List.iter ps ~f:walk_pattern
    | Record fields -> List.iter fields ~f:(fun (_, p) -> walk_pattern p)
    | Poly_record { fields; rest = _ } ->
      List.iter fields ~f:(fun (_, p) -> walk_pattern p)
    | Dynamic_exception { args; _ } -> List.iter args ~f:walk_pattern
    | Or (p1, p2) ->
      walk_pattern p1;
      walk_pattern p2
  and walk_expr (expr : Typed.Expr.t) =
    walk_ty expr.ty;
    (match expr.desc with
     | Match { scrutinee = _; cases; exception_cases } ->
       List.iter cases ~f:(fun (pattern, _) -> walk_pattern pattern);
       List.iter exception_cases ~f:(fun (pattern, _) -> walk_pattern pattern)
     (* Compiled, [run] erases the code it runs. *)
     | Var (Intrinsic Run, _) -> ensure_con Prelude_name.Stag.Expr.t
     | _ -> ());
    Typed.Expr.iter_children expr ~f:(fun _ child -> walk_expr child)
  in
  walk_expr root
;;

let members t type_name ~kind ~members =
  match find t t.types type_name with
  | None -> Ok None
  | Some decl ->
    let%map.Result checked = check t type_name in
    kind checked.kind
    |> Option.map ~f:(fun names ->
      List.map names ~f:(fun name ->
        find_exn t members (Canonical_name.create decl.name.module_ name)))
;;

let record_fields t type_name =
  members t type_name ~members:t.fields ~kind:(function
    | Record fields ->
      Some (List.map fields ~f:(fun (field : Signature.Field.t) -> field.name))
    | Variant _ | Alias _ | Abstract | Abstract_unsized -> None)
;;

let record_type t type_name =
  let%map.Result fields = record_fields t type_name in
  match fields with
  | Some (field :: _) -> field.record_type
  | Some [] | None ->
    raise_s [%message "Not a record type" (type_name : Canonical_name.t)]
;;

let variant_constructors t type_name =
  members t type_name ~members:t.constructors ~kind:(function
    | Variant constructors ->
      Some
        (List.map
           constructors
           ~f:(fun (constructor : Signature.Constructor.t) -> constructor.name))
    | Record _ | Alias _ | Abstract | Abstract_unsized -> None)
;;

let viewed_type_decl t ~viewpoint name : Signature.Type_decl.t option =
  match find t t.types name with
  | None -> None
  | Some decl ->
    let vp = effective_viewpoint ~viewpoint:(Some viewpoint) decl in
    if decl_is_opaque ~viewpoint:vp decl
    then None
    else (
      match Module_scope.sig_manifest vp decl.name with
      | Some _ ->
        Option.map (viewed_kind t decl ~viewpoint:vp) ~f:(fun kind ->
          { Signature.Type_decl.name = decl.decl.name.txt
          ; params = Decl.params decl
          ; kind
          })
      | None ->
        (match decl.compiled with
         | Some compiled -> Some compiled
         | None -> Result.ok (check t name)))
;;

(* The entry of the constructor or field of canonical name [name], checking its
   type. *)
let find_member t ~types ~members name ~loc ~unbound =
  match find t types name with
  | None ->
    Error (Typecheck_error.create ~loc (unbound (Decl_path.of_canonical name)))
  | Some type_name ->
    let%map.Result (_ : Signature.Type_decl.t) = check t type_name in
    find_exn t members name
;;

let constructor t name ~loc =
  if mem t t.exceptions name
  then check_exception t name
  else
    find_member
      t
      ~types:t.constructor_types
      ~members:t.constructors
      name
      ~loc
      ~unbound:(fun path -> Unbound_constructor path)
;;

let field t name ~loc =
  find_member
    t
    ~types:t.field_types
    ~members:t.fields
    name
    ~loc
    ~unbound:(fun path -> Unbound_field path)
;;

(* A member of canonical name [name], of type [type_name], as seen from
   [module_]: unbound if a seal hides it. When [seals] is already known (from
   [resolved_seen] or [find_seen]), reuses it rather than resolving again. *)
let view_member_with_seals t module_ ~type_name ~seals ~f =
  match seals with
  | [] -> None
  | _ :: _ ->
    Option.bind (find t t.types type_name) ~f:(fun decl ->
      Option.bind (viewed_kind t decl ~viewpoint:module_) ~f)
;;

let view_member
  ?seals
  t
  module_
  ~namespace
  ~type_name
  ~views
  name
  ~loc
  ~unbound
  ~f
  =
  match seals with
  | Some seals -> Ok (view_member_with_seals t module_ ~type_name ~seals ~f)
  | None ->
    let%map.Result (_ : Canonical_name.t), seals =
      Module_scope.resolved_seen module_ { name; views } namespace ~loc ~unbound
    in
    view_member_with_seals t module_ ~type_name ~seals ~f
;;

let expand_aliases_for_viewpoint
  fresh
  t
  ~(viewpoint : Module_scope.t)
  (ty : Type.ty)
  =
  let is_transparent_alias name =
    if Module_path.mentions_self name.Canonical_name.module_
    then false
    else if Module_path.is_local name.module_
    then (
      match find t t.types name with
      | Some { compiled = Some { kind = Alias _; _ }; _ }
      | Some
          { state =
              ( Checked { decl = { kind = Alias _; _ }; _ }
              | Checking_seal_layout { decl = { kind = Alias _; _ }; _ } )
          ; _
          } -> true
      | _ -> false)
    else if Option.is_none (Module_scope.at_path viewpoint name.module_)
    then false
    else (
      match Module_scope.unview_for_viewpoint viewpoint name with
      | Some target_cn -> Option.is_some (find t t.types target_cn)
      | None ->
        Module_scope.Type_visibility.equal
          (Module_scope.type_visibility viewpoint name)
          Transparent
        &&
          (match
             Option.map (find t t.types name) ~f:(seen_compiled ~viewpoint)
           with
          | Some { compiled = Some { kind = Alias _; _ }; _ } -> true
          | Some { compiled = Some _; _ } -> false
          | Some decl -> seen_as_alias decl ~viewpoint
          | None -> false))
  in
  let rec expand_ty ~expanding ty =
    Compiled_sig.rewrite_ty_cons
      fresh
      ~needs_rewrite:(fun name ->
        (not (Set.mem expanding name)) && is_transparent_alias name)
      ~rewrite_con:(fun name args ->
        if Set.mem expanding name
        then `Unchanged
        else (
          let name_changed, name' =
            match Module_scope.unview_for_viewpoint viewpoint name with
            | Some target when Option.is_some (find t t.types target) ->
              true, target
            | Some _ | None -> false, name
          in
          let expanded =
            if not (Set.mem expanding name')
            then (
              match Module_scope.type_visibility viewpoint name' with
              | Transparent ->
                (match
                   Option.map
                     (find t t.types name')
                     ~f:(seen_compiled ~viewpoint)
                 with
                 | Some { compiled = Some { params; kind = Alias body; _ }; _ }
                   when List.length params = List.length args ->
                   let target =
                     Compiled_sig.substitute_params fresh ~params ~args body
                   in
                   Some (expand_ty ~expanding:(Set.add expanding name') target)
                 | Some
                     { state =
                         ( Checked { decl = { params; kind = Alias body; _ }; _ }
                         | Checking_seal_layout
                             { decl = { params; kind = Alias body; _ }; _ } )
                     ; _
                     }
                   when Module_path.is_local name'.module_
                        && List.length params = List.length args ->
                   let target =
                     Compiled_sig.substitute_params fresh ~params ~args body
                   in
                   Some (expand_ty ~expanding:(Set.add expanding name') target)
                 | Some { compiled = Some _; _ } -> None
                 | Some decl ->
                   (match seen_alias t decl ~viewpoint ~args, decl with
                    | Some target, _ ->
                      Some
                        (expand_ty ~expanding:(Set.add expanding name') target)
                    | None, ({ decl = { kind = Alias body; _ }; _ } as seen)
                      when List.length seen.decl.params = List.length args ->
                      (match
                         viewed t ~viewpoint (fun () ->
                           expand
                             t
                             seen
                             ~args
                             ~expansions:(Canonical_name.Table.create ())
                             body)
                       with
                       | Ok (target, _) ->
                         Some
                           (expand_ty
                              ~expanding:(Set.add expanding name')
                              target)
                       | Error _ -> None)
                    | _ -> None)
                 | None -> None)
              | Abstract | Abstract_unsized | Hidden -> None)
            else None
          in
          match expanded with
          | Some target ->
            `Replace (Fresh.abbreviation fresh { name = name'; args } ~target)
          | None ->
            if name_changed
            then `Replace (Type.TCon (name', args))
            else `Unchanged))
      ty
  in
  expand_ty ~expanding:Canonical_name.Set.empty ty
;;

let rec open_type_for_viewpoint
  fresh
  t
  ~(viewpoint : Module_scope.t)
  (ty : Type.ty)
  =
  open_argument_types fresh t ~viewpoint ty
  |> open_type_for_viewpoint_once fresh t ~viewpoint

(* The types of a specialisation's implicit arguments, as the call it was made
   for sees them. *)
and open_argument_types fresh t ~viewpoint ty =
  match Module_scope.argument_views viewpoint with
  | [] -> ty
  | views ->
    let view_of name =
      List.find_map views ~f:(fun (view : Module_scope.Argument_view.t) ->
        Option.some_if (Set.mem (force view.names) name) view.seen_from)
    in
    Type.rewrite_cons
      ty
      ~id:(fun () -> Fresh.id fresh)
      ~needs_rewrite:(fun name -> Option.is_some (view_of name))
      ~rewrite_con:(fun ~expanding name args ->
        match view_of name with
        | Some seen_from when not (Set.mem expanding name) ->
          (match
             open_type_for_viewpoint
               fresh
               t
               ~viewpoint:seen_from
               (Type.TCon (name, args))
           with
           | Type.TCon (name', _) when Canonical_name.equal name' name ->
             `Unchanged
           | seen -> `Expand (name, seen))
        | Some _ | None -> `Unchanged)

and open_type_for_viewpoint_once
  fresh
  t
  ~(viewpoint : Module_scope.t)
  (ty : Type.ty)
  =
  let is_alias_decl (decl : Decl.t) =
    match decl.compiled with
    | Some { kind = Alias _; _ } -> true
    | Some { kind = Variant _ | Record _ | Abstract | Abstract_unsized; _ } ->
      false
    | None -> seen_as_alias decl ~viewpoint
  in
  let needs_open_con name =
    match Module_scope.unview_for_viewpoint viewpoint name with
    | Some target_cn -> Option.is_some (find t t.types target_cn)
    | None ->
      Module_scope.seen_through_own_seal viewpoint name
      && Module_scope.Type_visibility.equal
           (Module_scope.type_visibility viewpoint name)
           Transparent
      && Option.exists (find t t.types name) ~f:is_alias_decl
  in
  Type.rewrite_cons
    ty
    ~id:(fun () -> Fresh.id fresh)
    ~needs_rewrite:needs_open_con
    ~rewrite_con:(fun ~expanding name args' ->
      let name_changed, name' =
        match Module_scope.unview_for_viewpoint viewpoint name with
        | Some target when Option.is_some (find t t.types target) ->
          true, target
        | Some _ | None -> false, name
      in
      let expanded =
        if (name_changed || Module_scope.seen_through_own_seal viewpoint name')
           && not (Set.mem expanding name')
        then (
          match Module_scope.type_visibility viewpoint name' with
          | Transparent ->
            (match
               Option.map (find t t.types name') ~f:(seen_compiled ~viewpoint)
             with
             | Some { compiled = Some { params; kind = Alias body; _ }; _ }
               when List.length params = List.length args' ->
               Some
                 (Compiled_sig.substitute_params fresh ~params ~args:args' body)
             | Some { compiled = Some _; _ } -> None
             | Some decl ->
               (match seen_alias t decl ~viewpoint ~args:args', decl with
                | Some expanded, _ -> Some expanded
                | None, ({ decl = { kind = Alias body; _ }; _ } as seen)
                  when List.length seen.decl.params = List.length args' ->
                  (match
                     viewed t ~viewpoint (fun () ->
                       expand
                         t
                         seen
                         ~args:args'
                         ~expansions:(Canonical_name.Table.create ())
                         body)
                   with
                   | Ok (expanded_ty, _) -> Some expanded_ty
                   | Error _ -> None)
                | _ -> None)
             | None -> None)
          | Abstract | Abstract_unsized | Hidden -> None)
        else None
      in
      match expanded with
      | Some expanded_ty -> `Expand (name', expanded_ty)
      | None ->
        if name_changed then `Replace (Type.TCon (name', args')) else `Unchanged)
;;

(* The types mentioned by [name]'s definition, if an alias. *)
let alias_mentions t name =
  let body =
    match find t t.types name with
    | Some { compiled = Some { kind = Alias body; _ }; _ }
    | Some
        { state =
            ( Checked { decl = { kind = Alias body; _ }; _ }
            | Checking_seal_layout { decl = { kind = Alias body; _ }; _ } )
        ; _
        } -> Some body
    | Some _ | None -> None
  in
  let mentioned = Queue.create () in
  Option.iter body ~f:(fun body ->
    Type.iter_cons_ty body ~f:(fun name ->
      Queue.enqueue mentioned name;
      Ok ())
    |> (ignore : (unit, unit) Result.t -> unit));
  Queue.to_list mentioned
;;

let argument_view t ~viewpoint ~inside args : Module_scope.Argument_view.t =
  (* What [viewpoint] opens [name] to (through the seals it sees through, which
     an implementation's alias body doesn't say), so the specialisation opens
     those types as it does. *)
  let opened_mentions name =
    match find t t.types name with
    | None -> []
    | Some decl ->
      let args = Decl.params decl in
      let ty = Type.TCon (name, args) in
      let mentioned = Queue.create () in
      let mentions ty =
        Type.iter_cons_ty ty ~f:(fun name ->
          Queue.enqueue mentioned name;
          Ok ())
        |> (ignore : (unit, unit) Result.t -> unit)
      in
      (* As the signatures [viewpoint] and the specialised code ([inside]) see
         it through write it, and as [viewpoint] opens it: the code can meet the
         argument's types by any of these names. *)
      Option.iter (seen_alias t decl ~viewpoint ~args) ~f:mentions;
      Option.iter (seen_alias t decl ~viewpoint:inside ~args) ~f:mentions;
      mentions (open_type_for_viewpoint t.fresh t ~viewpoint ty);
      Queue.to_list mentioned
  in
  let names =
    lazy
      (let rec mention seen = function
         | [] -> seen
         | name :: rest when Set.mem seen name -> mention seen rest
         | name :: rest ->
           mention
             (Set.add seen name)
             (alias_mentions t name @ opened_mentions name @ rest)
       in
       Hashtbl.keys t.types
       |> List.filter ~f:(fun (name : Canonical_name.t) ->
         List.exists args ~f:(fun prefix ->
           Module_path.is_prefix name.module_ ~prefix))
       |> mention Canonical_name.Set.empty
       (* Only the names [viewpoint] opens to something else are opened from it:
          another (say [list]) would be opened down the whole chain of
          specialisations for nothing, at each of its occurrences. *)
       |> Set.filter ~f:(fun name ->
         match find t t.types name with
         | None -> false
         | Some decl ->
           (match
              open_type_for_viewpoint
                t.fresh
                t
                ~viewpoint
                (Type.TCon (name, Decl.params decl))
            with
            | TCon (name', _) -> not (Canonical_name.equal name name')
            | _ -> true)))
  in
  { args; names; seen_from = viewpoint }
;;

let view_seen_field ?seals ?(views = []) t module_ (field : Field.t) ~loc =
  let%map.Result viewed =
    view_member
      ?seals
      t
      module_
      ~namespace:Field
      ~type_name:field.record_type.name
      ~views
      (Field.name field)
      ~loc
      ~unbound:(fun path -> Unbound_field path)
      ~f:(function
        | Record fields ->
          let { Signature.Field.ty; _ } = List.nth_exn fields field.index in
          Some { field with ty }
        | Variant _ | Alias _ | Abstract | Abstract_unsized -> None)
  in
  let field = Option.value viewed ~default:field in
  let ty = open_type_for_viewpoint t.fresh t ~viewpoint:module_ field.ty in
  if phys_equal ty field.ty then field else { field with ty }
;;

let find_field t module_ ({ txt = path; loc } : Decl_path.t Located.t) =
  match path with
  | Resolved decl ->
    let%bind.Result name, seals =
      Module_scope.resolved_seen module_ decl Field ~loc ~unbound:(fun path ->
        Unbound_field path)
    in
    let%bind.Result field = field t name ~loc in
    view_seen_field ~seals t module_ field ~loc
  | Path _ | Root _ | Resolved_module _ ->
    let%bind.Result name, seals =
      Module_scope.find_seen module_ Field path ~loc ~unbound:(fun path ->
        Unbound_field path)
    in
    let%bind.Result field = field t name ~loc in
    record_member_reference t ~module_ (Field.name field) ~loc;
    view_seen_field ~seals t module_ field ~loc
;;

let elaborate_viewed_declared
  ?(local_lookup = Local_lookup.empty)
  ?(params = String.Map.empty)
  t
  module_
  expr
  ~viewpoint
  =
  viewed t ~viewpoint (fun () ->
    elaborate'
      ~local_lookup
      t
      module_
      (Params params)
      ~splices:false
      ~expansions:(Canonical_name.Table.create ())
      expr)
  |> Result.map ~f:fst
;;

let enclosing_with_params t ~(outer : Enclosing_vars.t option) ~params
  : Enclosing_vars.t
  =
  { elaborate =
      (fun ?local_lookup mod_ ~viewpoint ~params:inner expr ->
        let merged =
          Map.merge_skewed params inner ~combine:(fun ~key:_ _ v -> v)
        in
        match outer with
        | Some outer ->
          outer.elaborate ?local_lookup mod_ ~viewpoint ~params:merged expr
        | None ->
          elaborate_viewed_declared
            ?local_lookup
            t
            mod_
            ~params:merged
            ~viewpoint
            expr)
  }
;;

(* An exception's arguments are those of the outermost signature declaring it,
   as seen from [module_]. *)
let view_exception t module_ ~seals (constructor : Constructor.t) =
  List.find_map seals ~f:(fun (seal : Module_scope.Seal.t) ->
    let compiled =
      Option.value (t.seal_lookup ~viewpoint:module_ seal) ~default:seal.sig_
    in
    let%map.Option { ctor; _ } =
      Compiled_sig.find_exception compiled seal.name
    in
    { constructor with args = ctor.args; modalities = ctor.modalities })
  |> Option.value ~default:constructor
;;

let view_seen_constructor
  ?seals
  ?(views = [])
  t
  module_
  (constructor : Constructor.t)
  ~loc
  =
  let open_constructor (constructor : Constructor.t) =
    let args =
      List.map
        constructor.args
        ~f:(open_type_for_viewpoint t.fresh t ~viewpoint:module_)
    in
    if List.for_all2_exn args constructor.args ~f:phys_equal
    then constructor
    else { constructor with args }
  in
  if mem t t.exceptions constructor.name
  then (
    let seals =
      match seals with
      | Some seals -> seals
      | None -> Module_scope.crossed_seals module_ constructor.name
    in
    Ok (open_constructor (view_exception t module_ ~seals constructor)))
  else (
    let%map.Result viewed =
      view_member
        ?seals
        t
        module_
        ~namespace:Constructor
        ~type_name:constructor.type_name
        ~views
        constructor.name
        ~loc
        ~unbound:(fun path -> Unbound_constructor path)
        ~f:(function
          | Variant constructors ->
            let { Signature.Constructor.args; modalities; name = _ } =
              List.nth_exn constructors constructor.index
            in
            Some { constructor with args; modalities }
          | Record _ | Alias _ | Abstract | Abstract_unsized -> None)
    in
    open_constructor (Option.value viewed ~default:constructor))
;;

let find_named_constructor
  t
  module_
  ({ txt = path; loc } : Decl_path.t Located.t)
  =
  match path with
  | Resolved decl ->
    let%bind.Result name, seals =
      Module_scope.resolved_seen
        module_
        decl
        Constructor
        ~loc
        ~unbound:(fun path -> Unbound_constructor path)
    in
    let%bind.Result constructor = constructor t name ~loc in
    let%map.Result constructor =
      view_seen_constructor ~seals t module_ constructor ~loc
    in
    let views = Decl_name.add_views constructor.name [] ~added:decl.views in
    constructor, views
  | Path _ | Root _ | Resolved_module _ ->
    let%bind.Result name, seals, views =
      Module_scope.find_seen_named
        module_
        Constructor
        path
        ~loc
        ~unbound:(fun path -> Unbound_constructor path)
    in
    let%bind.Result constructor = constructor t name ~loc in
    record_member_reference t ~module_ constructor.name ~loc;
    let%map.Result constructor =
      view_seen_constructor ~seals t module_ constructor ~loc
    in
    let views = Decl_name.add_views constructor.name [] ~added:views in
    constructor, views
;;

let find_constructor t module_ path =
  Result.map (find_named_constructor t module_ path) ~f:fst
;;

let view_constructor ?views t module_ constructor ~loc =
  view_seen_constructor ?views t module_ constructor ~loc
;;

let view_field ?views t module_ (field : Field.t) ~loc =
  view_seen_field ?views t module_ field ~loc
;;

(* A type of a functor instance's parameter is reflected as its body's
   parameter's, the parameter's signature's, with the body's names the
   instance's: as in the body, whatever the argument is. *)
let rename_reflected
  (reflected : Reflected_decl.t option)
  ~(rename : Module_scope.Namespace.t -> Canonical_name.t -> Canonical_name.t)
  =
  let renamed namespace name =
    Decl_name.of_canonical (rename namespace name.Decl_name.name)
  in
  let ty =
    Type_expr_paths.map_type_paths ~f:(fun path ->
      match path.txt with
      | Resolved decl -> { path with txt = Resolved (renamed Type decl) }
      | Path _ | Root _ | Resolved_module _ -> path)
  in
  Option.map reflected ~f:(fun { Reflected_decl.params; kind } ->
    { Reflected_decl.params
    ; kind =
        (match kind with
         | Variant constructors ->
           Variant
             (List.map constructors ~f:(fun (name, args) ->
                renamed Constructor name, List.map args ~f:ty))
         | Record fields ->
           Record
             (List.map fields ~f:(fun (name, arg) -> renamed Field name, ty arg))
         | Alias body -> Alias (ty body))
    })
;;

(* In an instance, as the body reflects it, so that its splices see what the
   body's do, but named as the instance's code names it. Where the body names no
   such declaration (the instance reached it by a name the body didn't write,
   eg. [G (A)] for the body's [G (O)] or the reverse), it is reflected as the
   instance sees it: if a splice's expansion then differs from the body's,
   [Splice_agreement] reports it. *)
let rec reflect t (decl : Decl_name.t) ~viewpoint =
  match
    let%bind.Option body_name, body, rename =
      Module_scope.in_body viewpoint decl.name
    in
    let%map.Option reflected =
      Result.ok
        (reflect_outside_instance
           t
           (Decl_name.of_canonical body_name)
           ~viewpoint:body)
    in
    rename_reflected reflected ~rename:(fun _ name -> rename name)
  with
  | Some reflected -> Ok reflected
  | None -> reflect_outside_instance t decl ~viewpoint

and reflect_outside_instance t decl ~viewpoint =
  match Module_scope.through_param viewpoint decl.name with
  | Some { generic; instance; functor_; canonical = _ } ->
    let%map.Result reflected =
      reflect t (Decl_name.of_canonical generic) ~viewpoint:functor_
    in
    rename_reflected reflected ~rename:(fun namespace name ->
      Option.value
        (Module_scope.rename_in_instance ~functor_ ~instance namespace name)
        ~default:name)
  | None ->
    (* An instance's declarations name its parameters' types by the parameter,
       for its own code: outside it, they are the arguments'. *)
    let%map.Result reflected = reflect_canonical t decl ~viewpoint in
    rename_reflected reflected ~rename:(fun namespace name ->
      match namespace with
      | Type ->
        (match Module_scope.through_param viewpoint name with
         | Some { canonical; instance; _ }
           when not (Module_scope.is_within viewpoint ~outer:instance) ->
           canonical
         | Some _ | None -> name)
      | Constructor | Field | Value | Module_type -> name)

and reflect_canonical t (decl : Decl_name.t) ~viewpoint =
  match
    Module_scope.resolved_seen
      viewpoint
      decl
      Type
      ~loc:Loc.none
      ~unbound:(fun path -> Unbound_type path)
  with
  | Error _ -> Ok None
  | Ok (name, seals) ->
    let abstract_in_a_seal =
      List.exists seals ~f:(fun seal ->
        match Module_scope.sig_type seal with
        | Some { decl = { kind = Abstract | Abstract_unsized; _ }; _ } -> true
        | Some { decl = { kind = Variant _ | Record _ | Alias _; _ }; _ } | None
          -> false)
    in
    if abstract_in_a_seal
    then Ok None
    else (
      let%bind.Result (_ : Signature.Type_decl.t) = check t name in
      let decl = find_exn t t.types name in
      match seen_manifest decl ~viewpoint with
      | Some seen -> Ok seen.reflected
      | None ->
        (match decl.state with
         | Checked { reflected; _ } | Checking_seal_layout { reflected; _ } ->
           Ok reflected
         | Unchecked
         | Prepared _
         | Checking_prepare _
         | Checking_own_layout _
         | Failed _ -> Ok None))
;;

let modality (modality : Member_modality.t) ~(of_ : Type.ty) : Modality.t =
  match modality with
  | Id -> Modality.id
  | Meet const -> Modality.of_step (Meet const)
  | Param index ->
    (match Type.canonical_ty of_ with
     | TCon (_, args) ->
       (match List.nth_exn args index with
        | AMode mode -> Modality.of_step (Param mode)
        | ATy _ | ARow _ ->
          raise_s
            [%message "Type_env.modality: not a mode argument" (index : int)])
     | _ -> raise_s [%message "Type_env.modality: not of a type constructor"])
;;

let field_modality t name ~record =
  modality (find_exn t t.fields name).modality ~of_:record
;;

let layout_of_at ~viewpoint ?generated t ty : Var_layout.Layout_of.t =
  layout_of' ~viewpoint ?generated t ~check:(check t) (`Ty ty)
;;

let layout_of ?viewpoint ?generated t ty : Var_layout.Layout_of.t =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  layout_of_at ~viewpoint ?generated t ty
;;

let reaches_no_cell'
  ~viewpoint
  ?generated
  ~unbound_var
  ?(allow_closures = true)
  t
  ty
  =
  Option.iter viewpoint ~f:(record_viewpoint t);
  let vp_path = Option.map viewpoint ~f:Module_scope.path in
  (* A conjunction over what is reachable, keyed by what is known of the
     arguments: a state seen before adds nothing. *)
  let cache =
    if unbound_var then t.link_no_cell_optimistic else t.link_no_cell_strict
  in
  let can_cache =
    allow_closures && Option.is_none generated && Mode.Private.Undo.cacheable ()
  in
  let seen = Reach_key.Hash_set.create () in
  let uncacheable = ref false in
  let once key f =
    if Hash_set.mem seen key
    then (
      uncacheable := true;
      true)
    else (
      Hash_set.add seen key;
      f ())
  in
  let rec ty_ params (ty : Type.ty) =
    match ty with
    | TVar ({ id; state = Link target; _ } as var) ->
      (match Type.frontier var with
       | Some frontier when can_cache && Map.is_empty params ->
         (match
            Link_no_cell.find cache var ~target ~frontier ~viewpoint:vp_path
          with
          | Some no_cell -> no_cell
          | None ->
            let outer_uncacheable = !uncacheable in
            uncacheable := false;
            let no_cell =
              once
                (Link (id, Map.to_alist params))
                (fun () -> ty_ params target)
            in
            let sub_uncacheable = !uncacheable in
            uncacheable := sub_uncacheable || outer_uncacheable;
            if not sub_uncacheable
            then
              Link_no_cell.set
                cache
                ~forgetting:t.forgetting
                var
                { target
                ; frontier
                ; generic = Link_layout.generic frontier
                ; viewpoint = vp_path
                ; no_cell
                };
            no_cell)
       | Some _ | None ->
         once (Link (id, Map.to_alist params)) (fun () -> ty_ params target))
    | _ -> ty_canonical params (Type.canonical_ty ty)
  and ty_canonical params (ty : Type.ty) =
    match ty with
    | TVar { id; state = Generic; _ } when Map.mem params id ->
      Map.find_exn params id
    | TVar _ -> unbound_var
    | TArrow _ | TCode _ | TImplicit _ -> allow_closures
    (* A frame has its run state, assigned as it runs. *)
    | TCoroutine _ | TFrame _ -> false
    | TCon (name, args) ->
      (match Builtin_type.find name with
       | Some { cells = None_reached; _ } -> true
       | Some { cells = Reached; _ } -> false
       | Some { cells = Of_contents; _ } -> List.for_all args ~f:(arg params)
       | None -> nominal name (List.map args ~f:(arg params)))
    | TTuple tys -> List.for_all tys ~f:(ty_ params)
    | TRecord { id; row } | TVariant { id; row } ->
      once (Structural (id, Map.to_alist params)) (fun () -> row_ params row)
    | TPackage psig -> package_sig_no_cell params psig
  and package_sig_no_cell params (psig : Type.package_sig) =
    List.for_all psig.items ~f:(function
      | Type.PVal { mut_ = true; _ } -> false
      | PVal { mut_ = false; ty; _ } -> ty_ params ty
      | PException _ -> true
      | PModule { sig_; _ } -> package_sig_no_cell params sig_
      | PType _ | PModule_alias _ | PModule_type _ -> true)
  and row_ params (row : Type.row) =
    match row with
    | RVar { id; state = Link target; _ } ->
      once (Row_link (id, Map.to_alist params)) (fun () -> row_ params target)
    | _ ->
      (match Type.canonical_row row with
       | REmpty -> true
       | RVar { id; state = Generic; _ } when Map.mem params id ->
         Map.find_exn params id
       | RVar _ -> unbound_var
       | RExtend (_, presence, _, _, entry, rest) ->
         (match Type.canonical_presence presence with
          | Absent -> true
          | Present | PVar _ -> ty_ params entry)
         && row_ params rest)
  and arg params : Type.arg -> bool = function
    | ATy entry -> ty_ params entry
    | ARow entry -> row_ params entry
    | AMode _ -> true
  and nominal name args =
    once (Nominal (name, args))
    @@ fun () ->
    match find t t.types name with
    | None -> false
    | Some decl ->
      let vp = effective_viewpoint ~viewpoint decl in
      if decl_is_opaque ~viewpoint:vp ?generated decl
      then false
      else (
        let kind =
          match Module_scope.sig_manifest vp decl.name with
          | Some _ ->
            Option.map (viewed_kind t decl ~viewpoint:vp) ~f:(fun kind ->
              Decl.params decl, kind)
          | None ->
            (match decl.state with
             | Checked { decl = checked; _ } ->
               Some (checked.params, checked.kind)
             | Checking_seal_layout { decl = checked; _ } ->
               uncacheable := true;
               Some (checked.params, checked.kind)
             | Checking_prepare _ | Checking_own_layout _ ->
               uncacheable := true;
               None
             | Failed _ -> None
             | Unchecked | Prepared _ ->
               (match decl.decl.kind with
                | Splice _ ->
                  uncacheable := true;
                  None
                | Variant _
                | Record _
                | Alias _
                | Abstract
                | Abstract_unsized
                | Malformed _ ->
                  Result.ok (check t name)
                  |> Option.map ~f:(fun (checked : Signature.Type_decl.t) ->
                    checked.params, checked.kind)))
        in
        match kind with
        | Some (decl_params, kind) ->
          let params =
            List.zip_exn decl_params args
            |> List.filter_map ~f:(fun (param, holds) ->
              match param with
              | ATy (TVar v) -> Some (v.id, holds)
              | ARow (RVar v) -> Some (v.id, holds)
              | _ -> None)
            |> Int.Map.of_alist_exn
          in
          (match kind with
           | Abstract | Abstract_unsized -> false
           | Alias body -> ty_ params body
           | Record fields ->
             List.for_all fields ~f:(fun (field : Signature.Field.t) ->
               ty_ params field.ty)
           | Variant constructors ->
             List.for_all
               constructors
               ~f:(fun (ctor : Signature.Constructor.t) ->
                 List.for_all ctor.args ~f:(ty_ params)))
        | None -> false)
  in
  ty_ Int.Map.empty ty
;;

let reaches_no_cell_at ~viewpoint ?generated t ty =
  reaches_no_cell' ~viewpoint ?generated ~unbound_var:false t ty
;;

let reaches_no_cell ?viewpoint ?generated t ty =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  reaches_no_cell_at ~viewpoint ?generated t ty
;;

let crosses_access ?viewpoint ?generated t ty =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  match layout_of_at ~viewpoint ?generated t ty with
  | Pointer_free | Has_pointers -> reaches_no_cell_at ~viewpoint ?generated t ty
  | Depends _ -> false
;;

let crosses_copy_trivial ?viewpoint ?generated t ty =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  match layout_of_at ~viewpoint ?generated t ty with
  | Pointer_free | Has_pointers ->
    reaches_no_cell'
      ~viewpoint
      ?generated
      ~unbound_var:false
      ~allow_closures:false
      t
      ty
  | Depends _ -> false
;;

let mode_crossing_at ~viewpoint t ty =
  let immediate () =
    if reaches_no_cell_at ~viewpoint t ty
    then Mode.Crossing.immediate
    else { Mode.Crossing.immediate with access = Never }
  in
  let guarded layout =
    let crossing = Mode.Crossing.while_pointer_free layout in
    if reaches_no_cell' ~viewpoint ~unbound_var:true t ty
    then crossing
    else { crossing with access = Never }
  in
  match layout_of_at ~viewpoint t ty with
  | Pointer_free -> immediate ()
  | Depends layouts
    when List.for_all layouts ~f:(fun layout ->
           Option.is_some (Mode.Layout.bound layout)) -> immediate ()
  | Has_pointers ->
    if reaches_no_cell_at ~viewpoint t ty
    then { Mode.Crossing.none with access = Always }
    else Mode.Crossing.none
  | Depends [ layout ] -> guarded layout
  | Depends deps -> guarded (Var_layout.above (layouts t) deps)
;;

let mode_crossing ?viewpoint t ty =
  let viewpoint = Option.first_some viewpoint t.viewpoint in
  mode_crossing_at ~viewpoint t ty
;;

let create
  ?(record_references = false)
  ?first_layout_id
  fresh
  ~report
  ~evaluate_splice
  ~on_type_decl
  =
  let t =
    create_tables
      fresh
      ~record_references
      ~report
      ~evaluate_splice
      ~on_type_decl
  in
  let current_viewpoint () = Option.map t.viewpoint ~f:Module_scope.path in
  Fresh.set_cons
    fresh
    { value_parameters =
        (fun name ->
          Option.bind (find t t.types name) ~f:(fun decl ->
            let viewpoint =
              Option.value t.viewpoint ~default:(Module_scope.root decl.module_)
            in
            match value_parameters t decl ~viewpoint with
            | Ok params -> params
            | Error _ -> None))
    ; variances = (fun name -> variances t name)
    ; crossing =
        (fun ?viewpoint ty ->
          let viewpoint =
            match viewpoint with
            | Some path -> lookup_viewpoint t path
            | None -> t.viewpoint
          in
          mode_crossing_at ~viewpoint t ty)
    ; current_viewpoint
    ; seen_through =
        (fun name args ->
          Option.bind t.viewpoint ~f:(fun viewpoint ->
            match
              open_type_for_viewpoint fresh t ~viewpoint (TCon (name, args))
            with
            | TCon (name', _) when Canonical_name.equal name name' -> None
            | opened -> Some opened))
    };
  Set_once.set_exn
    t.layouts
    (Var_layout.create
       ?first_id:first_layout_id
       ~layout_of:(fun ~viewpoint ty ->
         let viewpoint = lookup_viewpoint t viewpoint in
         layout_of_at ~viewpoint t ty)
       ~current_viewpoint
       ());
  t
;;

let elaborate_viewed
  ?(local_lookup = Local_lookup.empty)
  ?(allow_implicit = false)
  t
  module_
  vars
  expr
  ~viewpoint
  =
  viewed t ~viewpoint (fun () ->
    elaborate ~local_lookup ~allow_implicit t module_ vars expr ~splices:false)
;;

let params t name = Option.map (find t t.types name) ~f:Decl.params

module Slice = struct
  type t =
    { types : (Canonical_name.t * Decl.t) list
    ; exceptions : (Canonical_name.t * Exception_decl.t) list
    ; constructors : (Canonical_name.t * Constructor.t) list
    ; fields : (Canonical_name.t * Field.t) list
    ; constructor_types : (Canonical_name.t * Canonical_name.t) list
    ; field_types : (Canonical_name.t * Canonical_name.t) list
    ; declared_types : (Canonical_name.t * Loc.t) list
    ; declared_members : (Canonical_name.t * Loc.t) list
    ; unsized_abstracts : Canonical_name.t list
    ; has_unsized_seal : bool
    }
end

let slice t ~own =
  let own_table table =
    Hashtbl.filteri table ~f:(fun ~key ~data:_ -> own key) |> Hashtbl.to_alist
  in
  { Slice.types = own_table t.types
  ; exceptions = own_table t.exceptions
  ; constructors = own_table t.constructors
  ; fields = own_table t.fields
  ; constructor_types = own_table t.constructor_types
  ; field_types = own_table t.field_types
  ; declared_types = own_table t.declared_types
  ; declared_members = own_table t.declared_members
  ; unsized_abstracts =
      Hash_set.to_list t.unsized_abstracts |> List.filter ~f:own
  ; has_unsized_seal = t.has_unsized_seal
  }
;;

let add_slice t (slice : Slice.t) =
  let add table entries =
    List.iter entries ~f:(fun (key, data) -> Hashtbl.set table ~key ~data)
  in
  add t.types slice.types;
  add t.exceptions slice.exceptions;
  add t.constructors slice.constructors;
  add t.fields slice.fields;
  add t.constructor_types slice.constructor_types;
  add t.field_types slice.field_types;
  add t.declared_types slice.declared_types;
  add t.declared_members slice.declared_members;
  List.iter slice.unsized_abstracts ~f:(Hash_set.add t.unsized_abstracts);
  if slice.has_unsized_seal then t.has_unsized_seal <- true
;;

(* Failed declarations too: [variances] and [value_parameters] may still cache
   what they [prepare]. *)
let freeze t (slice : Slice.t) =
  List.iter slice.types ~f:(fun (name, decl) ->
    t.attribute.within name (fun () ->
      ignore (check t name : _ Result.t);
      ignore (value_parameters t decl : _ Result.t);
      ignore (variances ~viewpoint:decl.module_ t name : Variance.t list option)));
  List.iter slice.exceptions ~f:(fun (name, _) ->
    t.attribute.within name (fun () ->
      ignore (check_exception t name : _ Result.t)))
;;

let forgetting_new_variables t ~f =
  let restores = Stack.create () in
  t.forgetting.scopes <- restores :: t.forgetting.scopes;
  Exn.protect ~f ~finally:(fun () ->
    t.forgetting.scopes <- List.tl_exn t.forgetting.scopes;
    Stack.until_empty restores (fun restore -> restore ()))
;;
