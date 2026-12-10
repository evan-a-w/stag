open! Import
open Syntax

module Namespace = struct
  type t =
    | Value
    | Type
    | Constructor
    | Field
    | Module_type
  [@@deriving sexp_of, compare, equal, hash]
end

(* Members are named per namespace, and modules too. *)
module Member_kind = struct
  type t =
    | Member of Namespace.t
    | Module
  [@@deriving sexp_of, compare, equal, hash]

  let duplicate t name : Typecheck_error.Kind.t =
    match t with
    | Member Value -> Duplicate_toplevel name
    | Member Type -> Duplicate_type name
    | Member Constructor -> Duplicate_constructor name
    | Member Field -> Duplicate_field name
    | Member Module_type -> Duplicate_module name
    | Module -> Duplicate_module name
  ;;
end

module Member = struct
  type t = Member_kind.t * string [@@deriving sexp_of, compare, hash]

  include functor Hashable.Make_plain
end

(* A signature item that failed to elaborate, dropped, or, if [None], a whole
   signature, with the path of the module it describes. *)
module Dropped = struct
  type t =
    { self : Module_path.t
    ; item : Module_type.Item.t option
    }
end

(* A named module type's elaboration describing the module [self]. *)
module Expansion = struct
  type t =
    { name : Canonical_name.t
    ; self : Module_path.t
    }
  [@@deriving sexp_of, compare, hash]

  include functor Hashable.Make_plain
end

module With_module_key = struct
  type t =
    { target : Module_path.t
    ; type_name : string
    ; loc : Loc.t
    }
  [@@deriving sexp_of, compare, hash]

  include functor Hashable.Make_plain
end

(* A signature's item [mty] declaring the functor [name] of [module_]. *)
module Sig_functor_key = struct
  type t =
    { module_ : Module_path.t
    ; name : string
    ; mty : Module_type.t
    }
  [@@deriving sexp_of, compare]

  include functor Comparable.Make_plain
end

(* The k-th entry of a module is at [At [k]], the j-th an include at [At p]
   generates at [At (p @ [j])]. Lists compare lexicographically, a prefix first,
   so an include is before what it generates. *)
module Position = struct
  type t =
    | At of int list
    | End
  [@@deriving compare]

  let before t t' = compare t t' < 0
end

module Force_error = struct
  type t =
    | Failed of Typecheck_error.t
    | Uses_unfinished
end

(* Of an unsealed alias: what the signature modules describing it say. *)
module Implied = struct
  type t =
    | Unknown (* Not yet: a seal it is in is still being elaborated. *)
    | Undescribed
    | Described of Module_type.Item.t list
  (* Their items, which make it a view as a sealed alias is. *)
end

type module_ =
  { members : splice option Member.Table.t
      (* By the include generating them, [None] for the others. *)
  ; modules : module_ Module_path.Segment.Table.t
  ; entries : entry Queue.t
  ; includes : splice Queue.t
      (* Its own includes and types' definitions [type t = .~e], and those they
         generate. *)
  ; definitions : splice String.Table.t (* By type name. *)
  ; path : Module_path.t
  ; loc : Loc.t
  ; enclosing : t option
  ; splice : splice option (* Of a spliced module. *)
  ; alias : alias option
  ; mutable seal : (Module_type.t * t) option
      (* Its signature, and where the module is declared. *)
  ; mutable sig_ : (Module_type.Item.t list * Dropped.t list) option
      (* [seal]'s, elaborated, and what elaborating it dropped. *)
  ; mutable sig_pending : bool (* [sig_] is being elaborated. *)
  ; module_types : (Module_type.t * t) String.Table.t
  ; program : program
  ; warnings : Warning.Settings.t (* At its start. *)
  ; mutable functor_ : functor_ option
  ; mutable instance : instance option
  ; mutable param : param option
  ; mutable compiled_seal : Compiled_sig.t option
  ; mutable view_instance_of : (module_ * module_ list) option
  }

(* A functor: its module holds its parameters, then its body, checked once with
   the parameters' types abstract. *)
and functor_ =
  { params : (Name.t * Module_type.t) list
  ; result : Module_type.t option
  ; body : Toplevel.t list
  ; declared : bool
  ; compiled : Compiled_sig.t option
  (* By its signature ([Interface_stub] or [Compiled_sig.Functor]): [body] is of
     the stubs of [result]. *)
  }

(* [functor_] applied to [args]: its body, where its parameters are aliases of
   the arguments, as a module of the module enclosing the functor. *)
and instance =
  { functor_ : module_
  ; args : module_ list
  ; arg_params : Module_path.Set.t list
      (* Instance parameters each argument depended on when applied. *)
  ; params : module_ String.Table.t
      (* Its parameters, by name: views of its arguments, named only from within
         it. *)
  ; mutable iterated : bool (* By [iter_declarations]. *)
  ; mutable param_items : (string * Module_type.Item.t list) list option
      (* Its parameters' signatures, describing its arguments, once needed. *)
  ; mutable emitted : bool
  ; creator : module_ option
      (* The module whose code applied the functor, first. *)
  ; cut : bool
      (* Made, within an instance of the same functor, from that instance's
         members or arguments, or nested too deeply: its body is not checked, as
         each such instance would make another, without bound. Its types are
         usable, its values not. *)
  ; depth : int (* Of the instances whose code made it, nested, and it. *)
  ; too_deep : Error_sink.Reported.t option
  (* Nested more than [max_instance_depth], made empty, which is reported. *)
  }

(* A functor's parameter: a module made of its signature's items, declared when
   first opened. *)
and param = { mutable populated : bool }

(* Of [module N = path], from [from], following it once resolved. *)
and alias =
  { target : Decl_path.t Located.t
  ; from : t
  ; mutable state : alias_state
  ; mutable viewed : bool (* Of a view: [populate_view] done. *)
  ; mutable implied : Implied.t
  ; mutable through : (module_ * Path.t) list
      (* The aliases its target's path crosses, once resolved, each with the
         names its path has after it. *)
  ; mutable through_views : Decl_name.View.t list
      (* The views crossed as views while resolving its target. *)
  ; mutable through_params : Module_path.Set.t
  (* The instance parameters crossed while resolving its target. *)
  }

and alias_state =
  | Unresolved
  | Resolving
  | Resolved of module_
  | Unresolvable of Typecheck_error.t (* Reported by its declaration's check. *)

and t =
  { module_ : module_
  ; position : Position.t
  ; warnings : Warning.Settings.t
  ; hidden : Member.t option
      (* Not visible from here, but from the enclosing module: of [nonrec]. *)
  ; layer : program option
  (* Of a check of a part of a [shared] root (a prelude unit): what the checker
     makes in the shared modules while checking it. *)
  }

and entry =
  | Written of
      { toplevel : Toplevel.t
      ; scope : t
      ; generated_by : splice option
      }
  | Included of splice

and splice =
  { expr : Expr.t
  ; toplevel : Toplevel.t
  ; loc : Loc.t
  ; scope : t (* Where it is written, at its position. *)
  ; into : into
  ; mutable state : state
  }

and into =
  | Into_include of entry Queue.t
  | Into_module of string
  | Into_type of Type_decl.t (* The definition of this written type. *)

and state =
  | Pending
  | Forcing
  | Done of Toplevel.t list
  | Failed of Error_sink.Reported.t

(* Shared by the modules of a root. *)
and program =
  { declare : t -> Toplevel.t -> generated_by:splice option -> unit
  ; force : splice -> (Toplevel.t list, Force_error.t) Result.t
  ; report : Typecheck_error.t -> Error_sink.Reported.t
  ; report_always : Typecheck_error.t -> Error_sink.Reported.t
      (* Even from an instance, whose errors are muted. *)
  ; outside : t option (* The root's enclosing scope. *)
  ; expansions : (Module_type.t * Dropped.t list) Expansion.Table.t
  ; expanding : Canonical_name.Hash_set.t
      (* Module types currently being expanded, by canonical name: one met again
         is defined in terms of itself, raising [Module_type_cycle]. *)
  ; instances : module_ Queue.t (* Made, in order. *)
  ; applications : application Queue.t (* Not yet checked. *)
  ; with_module_checks : with_module_check Queue.t (* Not yet checked. *)
  ; with_module_checked : With_module_key.Hash_set.t (* Already queued. *)
  ; mutable sig_functors :
      (module_ * Module_type.Item.t list) Sig_functor_key.Map.t
      (* By [sig_functor]'s key: the functor, and its result's items. *)
  ; unvisited : module_ Queue.t
      (* Hidden modules made since [iter_declarations] last visited them. *)
  ; mutable top : module_ option
      (* The root module of the program whose state this is: past it, a resolved
         path is looked for outside. *)
  ; shared : bool (* By several programs within it. *)
  ; foreign : module_ Module_path.Segment.Table.t Module_path.Table.t
      (* The instances this program made of functors outside it, by the path of
         the module they are in, then name: not in that module's [modules],
         which other programs may share. Also those of the roots around it that
         aren't [shared], checked with it. *)
  ; import : Module_path.t -> unit
      (* Adds what declares the canonical name, if outside the program. *)
  ; compiled : compiled_hooks option
  ; owns : (Module_path.t -> bool) option
  ; populated_params : Module_path.Hash_set.t
  }

and compiled_hooks =
  { compile_seal : t -> Compiled_sig.t option
  ; declare_item : t -> Compiled_sig.Item.t -> unit
  ; instantiate_functor_result :
      viewpoint:t
      -> Compiled_sig.Param.t list
      -> Compiled_sig.t
      -> args:Module_path.t list
      -> target:Module_path.t
      -> Compiled_sig.t
  ; strengthen_param :
      viewpoint:t
      -> target:t
      -> Compiled_sig.Param.t list
      -> param_index:int
      -> args:Module_path.t list
      -> param_path:Module_path.t
      -> Compiled_sig.t
  }

(* An instance first made by applying its functor at [loc], from [viewpoint], to
   the arguments [args] name. Through a seal's view of a functor, [applied] is
   the view of the instance, and [params] the items of the signature's
   parameters describing the arguments. *)
and application =
  { applied : module_
  ; viewpoint : t
  ; args : Decl_path.t list
  ; loc : Loc.t
  ; functor_name : string
  ; arg_modules : module_ list
  ; params : (string * Module_type.Item.t list) list option
  ; view_functor : module_ option
  ; cut_only : bool
  (* Not checked, as made by an instance's code, but for arguments in an
     instance cut short, which none of its uses could see the values of. *)
  }

(* A manifest type of [S with module M = P] to verify against [P]. *)
and with_module_check =
  { viewpoint : t
  ; target : Module_path.t
  ; target_items : Module_type.Item.t list option
  ; decl : Type_decl.t
  ; loc : Loc.t
  }

module Splice = struct
  type nonrec t = splice

  let expr (t : t) = t.expr
  let toplevel (t : t) = t.toplevel
  let loc (t : t) = t.loc
  let module_ (t : t) = t.scope

  let defines_type (t : t) =
    match t.into with
    | Into_type _ -> true
    | Into_include _ | Into_module _ -> false
  ;;

  let generated (t : t) =
    match t.state with
    | Done toplevels -> Some toplevels
    | Pending | Forcing | Failed _ -> None
  ;;
end

module Made = struct
  type t = module_ Module_path.Segment.Table.t Module_path.Table.t

  let create () = Module_path.Table.create ()

  let owned (t : t) ~own : t =
    Hashtbl.filter_mapi t ~f:(fun ~key:_ ~data:made ->
      let made = Hashtbl.filter made ~f:(fun module_ -> own module_.path) in
      Option.some_if (not (Hashtbl.is_empty made)) made)
  ;;

  let adopt (t : t) (made : t) =
    Hashtbl.iteri made ~f:(fun ~key ~data:made ->
      let into =
        Hashtbl.find_or_add t key ~default:Module_path.Segment.Table.create
      in
      Hashtbl.iteri made ~f:(fun ~key ~data -> Hashtbl.add_exn into ~key ~data))
  ;;
end

let sexp_of_t t = Module_path.sexp_of_t t.module_.path
let member_string path name = Canonical_name.create path name
let member_name (module_ : module_) name = member_string module_.path name
let canonical_name t name = member_name t.module_ name
let child (module_ : module_) segment = Module_path.child module_.path segment

(* The name it is declared with in its parent. *)
let last_name (module_ : module_) =
  match Module_path.split_last module_.path with
  | Some (_, segment) -> Module_path.Segment.name segment
  | None -> raise_s [%message "Module_scope.last_name: a root module"]
;;

let path t = t.module_.path
let expansion_count t = Hashtbl.length t.module_.program.expansions

let encloses t name =
  Module_path.is_prefix name.Canonical_name.module_ ~prefix:(path t)
;;

module Layer = struct
  type t = program
end

let viewer_of (t : t) =
  match t.layer with
  | Some layer when t.module_.program.shared -> layer
  | Some _ | None -> t.module_.program
;;

let layer_of (viewer : program) (module_ : module_) =
  Option.some_if
    (module_.program.shared
     && (not viewer.shared)
     && Option.equal phys_equal viewer.top module_.program.top)
    viewer
;;

let with_viewer ~(viewer : program) (t : t) =
  match t.layer with
  | Some _ -> t
  | None -> { t with layer = layer_of viewer t.module_ }
;;

let at_end ?viewer module_ =
  let layer = Option.bind viewer ~f:(fun viewer -> layer_of viewer module_) in
  { module_; position = End; warnings = module_.warnings; hidden = None; layer }
;;

let warnings (t : t) = t.warnings

module Compiled_hooks = struct
  type scope = t

  type nonrec t = compiled_hooks =
    { compile_seal : scope -> Compiled_sig.t option
    ; declare_item : scope -> Compiled_sig.Item.t -> unit
    ; instantiate_functor_result :
        viewpoint:scope
        -> Compiled_sig.Param.t list
        -> Compiled_sig.t
        -> args:Module_path.t list
        -> target:Module_path.t
        -> Compiled_sig.t
    ; strengthen_param :
        viewpoint:scope
        -> target:scope
        -> Compiled_sig.Param.t list
        -> param_index:int
        -> args:Module_path.t list
        -> param_path:Module_path.t
        -> Compiled_sig.t
    }
end

let create_layer ?compiled (t : t) ~declare ~owns ~made ~import : Layer.t =
  let applications =
    Queue.filter t.module_.program.applications ~f:(fun application ->
      owns application.viewpoint.module_.path)
  in
  let with_module_checks =
    Queue.filter t.module_.program.with_module_checks ~f:(fun check ->
      owns check.viewpoint.module_.path)
  in
  { t.module_.program with
    declare
  ; shared = false
  ; foreign = made
  ; import
  ; compiled
  ; owns = Some owns
  ; populated_params = Module_path.Hash_set.create ()
  ; expanding = Canonical_name.Hash_set.create ()
  ; sig_functors = Sig_functor_key.Map.empty
  ; instances = Queue.create ()
  ; applications
  ; with_module_checks
  ; with_module_checked = With_module_key.Hash_set.create ()
  ; unvisited = Queue.create ()
  }
;;

let in_layer (t : t) (layer : Layer.t) = { t with layer = Some layer }

let instance_param (module_ : module_) name =
  Option.bind module_.instance ~f:(fun instance ->
    Hashtbl.find instance.params name)
;;

(* The module [name] of [module_], or its instance's parameter [name]. *)
let own_module (module_ : module_) name =
  match Hashtbl.find module_.modules (Name name) with
  | Some _ as found -> found
  | None -> instance_param module_ name
;;

(* The module [segment] of [module_], its instance's parameter, or the instance
   of that name [viewer]'s program made in it. *)
let find_sub ~(viewer : program) (module_ : module_) segment =
  match Hashtbl.find module_.modules segment, segment with
  | (Some _ as found), _ -> found
  | None, Module_path.Segment.Name name when Option.is_some module_.instance ->
    instance_param module_ name
  | None, (Name _ | Apply _ | Struct_arg _ | Sig_stub _) ->
    Option.bind (Hashtbl.find viewer.foreign module_.path) ~f:(fun made ->
      Hashtbl.find made segment)
;;

(* The modules of [module_], with the instances [viewer]'s program made in it. *)
let modules_seen ~(viewer : program) (module_ : module_) =
  Hashtbl.to_alist module_.modules
  @ Option.value_map
      (Hashtbl.find viewer.foreign module_.path)
      ~default:[]
      ~f:Hashtbl.to_alist
;;

let enter_segment ?viewer t segment =
  let viewer = viewer_of (Option.value viewer ~default:t) in
  match Hashtbl.find t.module_.modules segment with
  | Some sub -> at_end ~viewer sub
  | None ->
    at_end ~viewer (Option.value_exn (find_sub ~viewer t.module_ segment))
;;

let enter ?viewer t name = enter_segment ?viewer t (Name name)

let create ?alias ~path ~loc ~enclosing ~splice ~program ~warnings () =
  { members = Member.Table.create ()
  ; modules = Module_path.Segment.Table.create ()
  ; entries = Queue.create ()
  ; includes = Queue.create ()
  ; definitions = String.Table.create ()
  ; path
  ; loc
  ; enclosing
  ; splice
  ; alias
  ; seal = None
  ; sig_ = None
  ; sig_pending = false
  ; module_types = String.Table.create ()
  ; program
  ; warnings
  ; functor_ = None
  ; instance = None
  ; param = None
  ; compiled_seal = None
  ; view_instance_of = None
  }
;;

let create_root
  ?enclosing
  ?(path = Module_path.program [])
  ?(warnings = Warning.Settings.default)
  ~types
  ~declare
  ~force
  ~report
  ?(report_always = report)
  ?(import = ignore)
  ?(shared = false)
  ?made
  ?compiled
  ()
  =
  let program =
    { declare
    ; force
    ; report
    ; report_always
    ; outside = enclosing
    ; expansions = Expansion.Table.create ()
    ; expanding = Canonical_name.Hash_set.create ()
    ; instances = Queue.create ()
    ; applications = Queue.create ()
    ; with_module_checks = Queue.create ()
    ; with_module_checked = With_module_key.Hash_set.create ()
    ; sig_functors = Sig_functor_key.Map.empty
    ; unvisited = Queue.create ()
    ; top = None
    ; shared
    ; foreign =
        (match made, enclosing with
         | Some made, _ -> made
         | None, Some enclosing when not enclosing.module_.program.shared ->
           enclosing.module_.program.foreign
         | None, (Some _ | None) -> Made.create ())
    ; import
    ; compiled
    ; owns = None
    ; populated_params = Module_path.Hash_set.create ()
    }
  in
  let module_ =
    create ~path ~loc:Loc.none ~enclosing ~splice:None ~program ~warnings ()
  in
  program.top <- Some module_;
  List.iter types ~f:(fun name ->
    Hashtbl.set module_.members ~key:(Member Type, name) ~data:None);
  at_end module_
;;

let rec declarations_of entries =
  Queue.to_list entries
  |> List.concat_map ~f:(function
    | Written { toplevel; _ } -> [ toplevel ]
    | Included splice ->
      (match splice.into with
       | Into_include entries -> declarations_of entries
       | Into_module _ | Into_type _ -> []))
;;

let declarations t = declarations_of t.module_.entries

(* The members [toplevel] adds to the module it is in. *)
let rec members (toplevel : Toplevel.t) : (Member.t * Name.t) list =
  let member namespace (name : Name.t) =
    (Member_kind.Member namespace, name.txt), name
  in
  match toplevel.txt with
  | Attributed (toplevel, _) -> members toplevel
  | Let (name, _, _, _)
  | Let_nonrec (name, _, _, _)
  | Let_mut (name, _, _)
  | External { name; _ } -> [ member Value name ]
  | Type { name; params = _; kind; nonrec_ = _ } ->
    member Type name
    ::
    (let rec kind_members : Type_decl.Kind.t -> _ = function
       | Alias _ | Abstract | Splice _ -> []
       | Malformed kind -> kind_members kind
       | Variant constructors ->
         List.map constructors ~f:(fun (name, _) -> member Constructor name)
       | Record fields ->
         List.map fields ~f:(fun (name, _) -> member Field name)
     in
     kind_members kind)
  | Exception (name, _) | Malformed_exception (name, _) ->
    [ member Constructor name ]
  | Module (name, _)
  | Sealed_module (name, _, _)
  | Module_alias (name, _, _)
  | Module_splice (name, _, _)
  | Functor { name; _ } -> [ (Module, name.txt), name ]
  | Module_apply { name; args; _ } ->
    ((Module, name.txt), name)
    :: List.filter_mapi args ~f:(fun i arg ->
      match (arg : Module_arg.t) with
      | Arg_path _ -> None
      | Arg_struct _ ->
        let arg_name =
          { name with
            txt = Module_path.Segment.to_string (Struct_arg (name.txt, i))
          }
        in
        Some ((Member_kind.Module, arg_name.txt), arg_name))
  | Module_type (name, _) -> [ member Module_type name ]
  | Expect_test _ | Bench _ | Include _ | Attribute _ -> []
;;

(* [toplevels] but those whose names, or type parameters, are taken by those
   before them or by [taken], the members of the module [path] they are added
   to, and with types' constructors and fields so taken left out, each reported. *)
let rec unique_among ~path taken toplevels ~report =
  List.filter_map toplevels ~f:(fun (written : Toplevel.t) ->
    let error ~loc kind =
      report (Typecheck_error.create ~loc kind);
      None
    in
    let toplevel, _ = Toplevel.unattributed written in
    let params_unique =
      match toplevel.txt with
      | Type decl ->
        (match
           Type_decl_check.duplicate_param
             ~type_name:
               (Canonical_name.to_string (member_string path decl.name.txt))
             decl
         with
         | Some duplicate ->
           report duplicate;
           None
         | None -> Some ())
      | Let _
      | Let_nonrec _
      | Let_mut _
      | Exception _
      | External _
      | Malformed_exception _
      | Module _
      | Sealed_module _
      | Module_alias _
      | Module_type _
      | Module_splice _
      | Functor _
      | Module_apply _
      | Expect_test _
      | Bench _
      | Include _
      | Attributed _
      | Attribute _ -> Some ()
    in
    let%bind.Option () = params_unique in
    let added = Member.Hash_set.create () in
    let duplicates =
      List.filter (members toplevel) ~f:(fun (member, _) ->
        Hash_set.mem taken member
        || Hash_set.strict_add added member
           |> Hash_set.Ok_or_duplicate.is_duplicate)
    in
    let report_duplicate ((kind, name), (at : Name.t)) =
      error ~loc:at.loc (Member_kind.duplicate kind (member_string path name))
    in
    match duplicates, toplevel.txt with
    | ((_, (at : Name.t)) as duplicate) :: _, _
      when phys_equal at (snd (List.hd_exn (members toplevel))) ->
      report_duplicate duplicate
    | _ :: _, Type decl ->
      (* Kept without its duplicate constructors or fields. *)
      List.iter duplicates ~f:(fun duplicate ->
        ignore (report_duplicate duplicate : unit option));
      Hash_set.iter added ~f:(Hash_set.add taken);
      let kept (name, _) =
        not (List.exists duplicates ~f:(fun (_, at) -> phys_equal at name))
      in
      let rec kept_kind : Type_decl.Kind.t -> Type_decl.Kind.t = function
        | Variant constructors -> Variant (List.filter constructors ~f:kept)
        | Record fields -> Record (List.filter fields ~f:kept)
        | Malformed kind -> Malformed (kept_kind kind)
        | (Alias _ | Abstract | Splice _) as kind -> kind
      in
      Some
        (Toplevel.map_unattributed written ~f:(fun toplevel ->
           { toplevel with
             txt = Toplevel.Type { decl with kind = kept_kind decl.kind }
           }))
    | ( _ :: _
      , ( Let _
        | Let_nonrec _
        | Let_mut _
        | Exception _
        | External _
        | Malformed_exception _
        | Module _
        | Sealed_module _
        | Module_alias _
        | Module_type _
        | Module_splice _
        | Functor _
        | Module_apply _
        | Expect_test _
        | Bench _
        | Include _
        | Attributed _
        | Attribute _ ) ) ->
      (* Their only member, if any, is their name. *)
      assert false
    | [], _ ->
      Hash_set.iter added ~f:(Hash_set.add taken);
      Some
        (Toplevel.map_unattributed written ~f:(fun toplevel ->
           match toplevel.txt with
           | Module (name, toplevels) ->
             { toplevel with
               txt =
                 Toplevel.Module
                   ( name
                   , unique_among
                       ~path:(Module_path.child path (Name name.txt))
                       (Member.Hash_set.create ())
                       toplevels
                       ~report )
             }
           | Sealed_module (name, mty, toplevels) ->
             { toplevel with
               txt =
                 Toplevel.Sealed_module
                   ( name
                   , mty
                   , unique_among
                       ~path:(Module_path.child path (Name name.txt))
                       (Member.Hash_set.create ())
                       toplevels
                       ~report )
             }
           | Functor { name; params; result; body } ->
             let params =
               List.filter params ~f:(fun ((param : Name.t), _) ->
                 match
                   List.find params ~f:(fun ((other : Name.t), _) ->
                     String.equal other.txt param.txt)
                 with
                 | Some (first, _) when not (phys_equal first param) ->
                   ignore
                     (error
                        ~loc:param.loc
                        (Member_kind.duplicate
                           Module
                           (member_string
                              (Module_path.child path (Name name.txt))
                              param.txt))
                      : unit option);
                   false
                 | Some _ | None -> true)
             in
             { toplevel with
               txt =
                 Toplevel.Functor
                   { name
                   ; params
                   ; result
                   ; body =
                       unique_among
                         ~path:(Module_path.child path (Name name.txt))
                         (Member.Hash_set.of_list
                            (List.map params ~f:(fun ((param : Name.t), _) ->
                               Member_kind.Module, param.txt)))
                         body
                         ~report
                   }
             }
           | Module_apply { name; mty; functor_; args } ->
             { toplevel with
               txt =
                 Toplevel.Module_apply
                   { name
                   ; mty
                   ; functor_
                   ; args =
                       List.mapi args ~f:(fun i (arg : Module_arg.t) ->
                         match arg with
                         | Arg_path _ -> arg
                         | Arg_struct toplevels ->
                           Arg_struct
                             { toplevels with
                               txt =
                                 unique_among
                                   ~path:
                                     (Module_path.child
                                        path
                                        (Struct_arg (name.txt, i)))
                                   (Member.Hash_set.create ())
                                   toplevels.txt
                                   ~report
                             })
                   }
             }
           | Let _
           | Let_nonrec _
           | Let_mut _
           | Type _
           | Exception _
           | External _
           | Malformed_exception _
           | Module_alias _
           | Module_type _
           | Module_splice _
           | Expect_test _
           | Bench _
           | Include _
           | Attributed _
           | Attribute _ -> toplevel)))
;;

let unique module_ toplevels ~report =
  unique_among
    ~path:module_.path
    (Member.Hash_set.of_list (Hashtbl.keys module_.members))
    toplevels
    ~report
;;

let submodule
  ?alias
  ?program
  ?add
  ?(segment : Module_path.segment option)
  (scope : t)
  (name : Name.t)
  ~splice
  =
  let segment = Option.value segment ~default:(Name name.txt) in
  let module_ =
    create
      ?alias
      ~path:(Module_path.child scope.module_.path segment)
      ~loc:name.loc
      ~enclosing:(Some scope)
      ~splice
      ~program:(Option.value program ~default:scope.module_.program)
      ~warnings:scope.warnings
      ()
  in
  (match add with
   | Some add -> add module_
   | None -> Hashtbl.add_exn scope.module_.modules ~key:segment ~data:module_);
  module_
;;

(* The declaration of a functor's parameter: a module of its signature's items,
   declared when first opened. *)
let param_toplevel ((name : Name.t), mty) =
  Interface_stub.mark
    (Located.create ~loc:name.loc (Toplevel.Sealed_module (name, mty, [])))
;;

(* The written path [path] of a functor applied to the modules [args] name. *)
let applied (path : Decl_path.t) args : Decl_path.t =
  let apply segments =
    match List.rev segments with
    | Path.Segment.Name functor_ :: before ->
      List.rev (Path.Segment.Apply (functor_, args) :: before)
    | Apply (functor_, args') :: before ->
      List.rev (Path.Segment.Apply (functor_, args' @ args) :: before)
    | (Struct_arg _ :: _ | []) as reversed ->
      raise_s
        [%message
          "Module_scope.applied: not a functor's path"
            ~path:(Path.of_segments_exn (List.rev reversed) : Path.t)]
  in
  match path with
  | Path segments -> Path (apply segments)
  | Root segments -> Root (apply segments)
  | Resolved _ | Resolved_module _ ->
    raise_s [%message "Module_scope.applied: a functor's path is as written"]
;;

(* Adds [toplevels] to [module_], in place of the include [parent] if given. *)
let rec register module_ toplevels ~parent ~generated_by =
  let prefix, into, warnings =
    match parent with
    | None -> [], module_.entries, module_.warnings
    | Some
        { scope = { position = At prefix; warnings; _ }
        ; into = Into_include into
        ; _
        } -> prefix, into, warnings
    | Some _ -> raise_s [%message "Module_scope.register: not an include"]
  in
  ignore
    (List.fold toplevels ~init:warnings ~f:(fun warnings written ->
       let toplevel, attributes = Toplevel.unattributed written in
       let scope =
         { module_
         ; position = At (prefix @ [ Queue.length into ])
         ; warnings = Attribute.apply_warnings attributes warnings
         ; hidden = None
         ; layer = None
         }
       in
       let splice (expr : Expr.t) ~expansion ~into =
         let loc =
           match expansion with
           | None -> toplevel.loc
           | Some _ -> { toplevel.loc with stop = expr.loc.stop }
         in
         { expr; toplevel; loc; scope; into; state = Pending }
       in
       match toplevel.txt with
       | Attribute attribute -> Attribute.apply_warnings [ attribute ] warnings
       | Include (expr, expansion) ->
         let splice =
           splice expr ~expansion ~into:(Into_include (Queue.create ()))
         in
         Queue.enqueue into (Included splice);
         Queue.enqueue module_.includes splice;
         warnings
       | Let _
       | Let_nonrec _
       | Let_mut _
       | Type _
       | Exception _
       | External _
       | Malformed_exception _
       | Expect_test _
       | Bench _
       | Module _
       | Sealed_module _
       | Module_alias _
       | Module_type _
       | Module_splice _
       | Functor _
       | Module_apply _
       | Attributed _ ->
         module_.program.declare scope written ~generated_by;
         Queue.enqueue
           into
           (Written { toplevel = written; scope; generated_by });
         List.iter (members toplevel) ~f:(fun (member, _) ->
           Hashtbl.add_exn module_.members ~key:member ~data:parent);
         (match toplevel.txt with
          | Module (name, toplevels) ->
            let module_ = submodule scope name ~splice:None in
            register module_ toplevels ~parent:None ~generated_by
          | Sealed_module (name, mty, toplevels) ->
            let module_ = submodule scope name ~splice:None in
            module_.seal <- Some (mty, scope);
            register module_ toplevels ~parent:None ~generated_by
          | Module_alias (name, mty, target) ->
            let module_ =
              submodule
                scope
                name
                ~splice:None
                ~alias:
                  { target
                  ; from = scope
                  ; state = Unresolved
                  ; viewed = false
                  ; implied = Unknown
                  ; through = []
                  ; through_views = []
                  ; through_params = Module_path.Set.empty
                  }
            in
            module_.seal <- Option.map mty ~f:(fun mty -> mty, scope)
          | Functor { name; params; result; body } ->
            ignore
              (functor_module
                 scope
                 name
                 ~params
                 ~result
                 ~body
                 ~declared:(Interface_stub.is_stub attributes)
                 ~generated_by
               : module_)
          | Module_apply { name; mty; functor_ = target; args } ->
            let args =
              List.mapi args ~f:(fun i (arg : Module_arg.t) ->
                match arg with
                | Arg_path path -> path.txt
                | Arg_struct toplevels ->
                  let module_ =
                    submodule
                      scope
                      name
                      ~segment:(Struct_arg (name.txt, i))
                      ~splice:None
                  in
                  register module_ toplevels.txt ~parent:None ~generated_by;
                  Decl_path.Resolved_module module_.path)
            in
            let module_ =
              submodule
                scope
                name
                ~splice:None
                ~alias:
                  { target = { target with txt = applied target.txt args }
                  ; from = scope
                  ; state = Unresolved
                  ; viewed = false
                  ; implied = Unknown
                  ; through = []
                  ; through_views = []
                  ; through_params = Module_path.Set.empty
                  }
            in
            module_.seal <- Option.map mty ~f:(fun mty -> mty, scope)
          | Module_type (name, mty) ->
            (* As in OCaml, a module type isn't recursive: its own name in it is
               the enclosing modules'. *)
            Hashtbl.set
              module_.module_types
              ~key:name.txt
              ~data:
                ( mty
                , { scope with hidden = Some (Member Module_type, name.txt) } )
          | Module_splice (name, expr, expansion) ->
            ignore
              (submodule
                 scope
                 name
                 ~splice:
                   (Some (splice expr ~expansion ~into:(Into_module name.txt)))
               : module_)
          | Type ({ kind = Splice e; _ } as decl) ->
            let splice =
              { expr = e.txt
              ; toplevel
              ; loc = e.loc
              ; scope
              ; into = Into_type decl
              ; state = Pending
              }
            in
            Hashtbl.add_exn module_.definitions ~key:decl.name.txt ~data:splice;
            Queue.enqueue module_.includes splice
          | Let _
          | Let_nonrec _
          | Let_mut _
          | Type _
          | Exception _
          | External _
          | Malformed_exception _
          | Expect_test _
          | Bench _
          | Include _
          | Attributed _
          | Attribute _ -> ());
         warnings)
     : Warning.Settings.t)

and functor_module
  ?program
  ?add
  ?segment
  scope
  name
  ~params
  ~result
  ~body
  ~declared
  ~generated_by
  =
  let seen_params = String.Hash_set.create () in
  let params =
    List.filter params ~f:(fun ((param : Name.t), _) ->
      if Hash_set.mem seen_params param.txt
      then false
      else (
        Hash_set.add seen_params param.txt;
        true))
  in
  let functor_ = submodule ?program ?add ?segment scope name ~splice:None in
  let param_members =
    Member.Hash_set.of_list
      (List.map params ~f:(fun ((param : Name.t), _) ->
         Member_kind.Module, param.txt))
  in
  let body =
    unique_among ~path:functor_.path param_members body ~report:ignore
  in
  functor_.functor_ <- Some { params; result; body; declared; compiled = None };
  functor_.seal <- Option.map result ~f:(fun result -> result, scope);
  register
    functor_
    (List.map params ~f:param_toplevel)
    ~parent:None
    ~generated_by;
  (* Before the body, whose seals may name them. *)
  List.iter params ~f:(fun (param, _) ->
    (Hashtbl.find_exn functor_.modules (Name param.txt)).param
    <- Some { populated = false });
  register functor_ body ~parent:None ~generated_by;
  functor_
;;

let add t toplevels =
  register
    t.module_
    (unique t.module_ toplevels ~report:(fun error ->
       ignore (t.module_.program.report error : Error_sink.Reported.t)))
    ~parent:None
    ~generated_by:None
;;

let in_scope (t : t) : Typecheck_error.In_scope.t =
  let outside = t.module_.program.outside in
  let rec modules (t : t) =
    t.module_
    ::
    (match t.module_.enclosing with
     | Some enclosing
       when not
              (Option.exists outside ~f:(fun outside ->
                 phys_equal outside.module_ enclosing.module_)) ->
       modules enclosing
     | Some _ | None -> [])
  in
  let modules = modules t in
  let root = List.last_exn modules in
  (* Within the prelude, its root's names are the prelude's own. *)
  let modules, root_modules =
    if Module_path.equal root.path (Module_path.prelude [])
    then List.drop_last_exn modules, []
    else modules, [ root ]
  in
  let names ~modules kind =
    List.concat_map modules ~f:(fun module_ ->
      Hashtbl.to_alist module_.members
      |> List.filter_map ~f:(fun ((kind', name), generated_by) ->
        Option.some_if
          ([%equal: Member_kind.t] kind kind' && Option.is_none generated_by)
          name))
    |> String.Set.of_list
  in
  { types = names ~modules (Member Type)
  ; modules = names ~modules Module
  ; root_modules = names ~modules:root_modules Module
  }
;;

(* The program's root module, which root paths are found from: past it are the
   prelude and the builtin types. *)
let root t =
  let outside = t.module_.program.outside in
  let rec go (t : t) =
    match t.module_.enclosing with
    | Some enclosing
      when not
             (Option.exists outside ~f:(fun outside ->
                phys_equal outside.module_ enclosing.module_)) -> go enclosing
    | Some _ | None -> { t with position = End; hidden = None }
  in
  let root = go t in
  (* An instance another program made of a functor outside it (the prelude's) is
     seen by that program's root, not by the functor's, whose program did not
     make it. *)
  let root =
    match t.module_.program.top with
    | Some top when not (phys_equal root.module_.program t.module_.program) ->
      { root with module_ = top; position = End; hidden = None }
    | Some _ | None -> root
  in
  with_viewer ~viewer:(viewer_of t) root
;;

(* Where a written path is found from, and its segments. *)
let start t (path : Decl_path.t) =
  match path with
  | Path segments -> t, segments
  | Root segments -> root t, segments
  | Resolved _ | Resolved_module _ ->
    raise_s
      [%message
        "Module_scope: a resolved path is not looked up" (path : Decl_path.t)]
;;

(* [path] with the segments [segments], from where it is. *)
let names_segments names =
  List.map names ~f:(fun name -> Module_path.Segment.Name name)
;;

let segment_names segments =
  Option.all
    (List.map segments ~f:(function
      | Module_path.Segment.Name name -> Some name
      | Apply _ | Struct_arg _ | Sig_stub _ -> None))
;;

let with_names (path : Decl_path.t) segments : Decl_path.t =
  match path with
  | Path _ -> Path (Path.of_segments_exn segments)
  | Root _ -> Root (Path.of_segments_exn segments)
  | Resolved _ | Resolved_module _ -> path
;;

let within t error = Typecheck_error.within error ~in_scope:(lazy (in_scope t))

let splice_kind (splice : splice) : Typecheck_error.Splice_kind.t =
  match splice.into with
  | Into_type _ -> Type_definition
  | Into_include _ | Into_module _ -> Include
;;

(* [module_] is the canonical name of the module [splice] generates, if it is
   not an include. *)
let cycle ?module_ (splice : splice) ~name ~loc =
  Typecheck_error.create
    ~loc
    (Declaration_splice_cycle
       { name = Decl_path.to_string name
       ; module_
       ; splice = splice.loc
       ; splice_kind = splice_kind splice
       })
;;

(* Runs [splice], which is not running, adding what it generates to its module,
   or, for an include, to the module it is in, in its place. If it uses an
   unfinished toplevel, it is left pending. *)
module Forced = struct
  type t =
    | Forced
    | Failed of Error_sink.Reported.t
    | Uses_unfinished
end

let force (splice : splice) : Forced.t =
  match splice.state with
  | Done _ -> Forced
  | Failed reported -> Failed reported
  | Forcing -> raise_s [%message "Module_scope.force: already running"]
  | Pending ->
    splice.state <- Forcing;
    let in_module = splice.scope.module_ in
    let failed reported : Forced.t =
      splice.state <- Failed reported;
      Failed reported
    in
    let done_ toplevels : Forced.t =
      splice.state <- Done toplevels;
      Forced
    in
    (match in_module.program.force splice with
     | Error Uses_unfinished ->
       splice.state <- Pending;
       Uses_unfinished
     | Error (Failed error) ->
       (* Reported even if [Already_reported], so its witness is checked. *)
       failed (in_module.program.report error)
     | Ok toplevels ->
       let dropped = ref None in
       let report error =
         let reported = in_module.program.report (within splice.scope error) in
         if Option.is_none !dropped then dropped := Some reported
       in
       (match splice.into with
        | Into_type decl ->
          let type_member = Member_kind.Member Type, decl.name.txt in
          let taken =
            Member.Hash_set.of_list (Hashtbl.keys in_module.members)
          in
          Hash_set.remove taken type_member;
          (match unique_among ~path:in_module.path taken toplevels ~report with
           | [] ->
             (match !dropped with
              | Some reported -> failed reported
              | None ->
                raise_s
                  [%message "Module_scope.force: a type splice defined nothing"])
           | toplevels ->
             List.iter toplevels ~f:(fun toplevel ->
               in_module.program.declare
                 splice.scope
                 toplevel
                 ~generated_by:(Some splice);
               List.iter (members toplevel) ~f:(fun (member, _) ->
                 if not ([%compare.equal: Member.t] member type_member)
                 then
                   Hashtbl.add_exn
                     in_module.members
                     ~key:member
                     ~data:(Some splice)));
             done_ toplevels)
        | Into_include _ ->
          let toplevels = unique in_module toplevels ~report in
          register
            in_module
            toplevels
            ~parent:(Some splice)
            ~generated_by:(Some splice);
          done_ toplevels
        | Into_module name ->
          let module_ = Hashtbl.find_exn in_module.modules (Name name) in
          let toplevels = unique module_ toplevels ~report in
          register module_ toplevels ~parent:None ~generated_by:(Some splice);
          done_ toplevels))
;;

let failed (splice : splice) =
  match splice.state with
  | Failed reported -> Some reported
  | Pending | Forcing | Done _ -> None
;;

let is_before (splice : splice) position =
  Position.before splice.scope.position position
;;

(* Whether [splice] may generate [member]: a type's definition generates only
   constructors or fields. *)
let may_generate (splice : splice) ((kind, _) : Member.t) =
  match splice.into, kind with
  | Into_type _, Member (Constructor | Field) -> true
  | Into_type _, (Member (Value | Type | Module_type) | Module) -> false
  | (Into_include _ | Into_module _), _ -> true
;;

let first splices =
  List.min_elt splices ~compare:(fun (splice : splice) (splice' : splice) ->
    Position.compare splice.scope.position splice'.scope.position)
;;

(* As in OCaml, a module type sees only what is declared before it, even checked
   once its whole module is declared: from [t], whether [member] is declared
   later, if a module type, or, with [modules], a module. *)
let declared_later ~modules (t : t) ((kind, name) : Member.t) =
  let later (declared : t) = Position.before t.position declared.position in
  match t.position, kind with
  | End, _ -> false
  | At _, Member Module_type ->
    Option.exists (Hashtbl.find t.module_.module_types name) ~f:(fun (_, at) ->
      later at)
  | At _, Module when modules ->
    Option.exists
      (Option.bind
         (Hashtbl.find t.module_.modules (Name name))
         ~f:(fun module_ -> module_.enclosing))
      ~f:later
  | At _, (Member _ | Module) -> false
;;

module Lookup = struct
  type t =
    | Visible
    | Hidden of splice (* Generated by a splice after the position. *)
    | Absent of { blocked : splice option }
end

(* [member] of [t]'s module, seen from [t]. While it is not found, the first
   splice before [t] that may generate it, not yet forced, is. Unless it is
   running or uses an unfinished toplevel: then what it generates is unknown,
   and it is [blocked]. *)
let rec lookup ?(modules_ordered = false) (t : t) member =
  match Hashtbl.find t.module_.members member with
  | Some None when declared_later ~modules:modules_ordered t member ->
    Ok (Lookup.Absent { blocked = None })
  | Some None -> Ok Lookup.Visible
  | Some (Some splice) ->
    Ok (if is_before splice t.position then Lookup.Visible else Hidden splice)
  | None ->
    (match
       Queue.to_list t.module_.includes
       |> List.filter ~f:(fun splice ->
         may_generate splice member
         && is_before splice t.position
         &&
         match splice.state with
         | Done _ | Failed _ -> false
         | Pending | Forcing -> true)
       |> first
     with
     | None -> Ok (Absent { blocked = None })
     | Some ({ state = Forcing; _ } as splice) ->
       Ok (Absent { blocked = Some splice })
     | Some splice ->
       (match force splice with
        | Forced | Failed _ -> lookup ~modules_ordered t member
        | Uses_unfinished -> Ok (Absent { blocked = Some splice })))
;;

(* The witness of a splice that failed which may have generated [member], not
   found from [t]. *)
let rec after_failed_splice (t : t) member =
  match
    Queue.find_map t.module_.includes ~f:(fun splice ->
      if may_generate splice member && is_before splice t.position
      then failed splice
      else None)
  with
  | Some _ as reported -> reported
  | None ->
    Option.bind t.module_.enclosing ~f:(fun t -> after_failed_splice t member)
;;

module Found = struct
  type nonrec t =
    { scope : t option
    ; blocked : splice option (* The innermost include looked past. *)
    }
end

(* Whether [member] is a parameter of the instance [t] is in: named only from
   within it. *)
let is_instance_param_member (t : t) ((kind, name) : Member.t) =
  match kind with
  | Module -> Option.is_some (instance_param t.module_ name)
  | Member _ -> false
;;

let rec is_in (module_ : module_) ~(outer : module_) =
  phys_equal module_ outer
  || Option.exists module_.enclosing ~f:(fun enclosing ->
    is_in enclosing.module_ ~outer)
;;

(* [member] of [module_] as [viewpoint] sees it: an instance's parameters only
   from within the instance (a generated path may name it through its functor). *)
let lookup_from ~(viewpoint : t) module_ member =
  match%map.Result lookup (at_end module_) member with
  | (Hidden _ | Absent _)
    when is_instance_param_member (at_end module_) member
         && is_in viewpoint.module_ ~outer:module_ -> Lookup.Visible
  | found -> found
;;

(* The scope [member] is found in from [t] outwards. *)
let find_scope ?modules_ordered t member =
  let rec search (t : t) ~blocked =
    if Option.exists t.hidden ~f:([%compare.equal: Member.t] member)
    then outward t ~blocked
    else (
      match%bind.Result lookup ?modules_ordered t member with
      | Visible -> Ok { Found.scope = Some t; blocked }
      | (Hidden _ | Absent _) when is_instance_param_member t member ->
        Ok { Found.scope = Some t; blocked }
      | Hidden _ -> outward t ~blocked
      | Absent { blocked = here } ->
        outward t ~blocked:(Option.first_some blocked here))
  and outward (t : t) ~blocked =
    match t.module_.enclosing with
    | Some t -> search t ~blocked
    | None -> Ok { Found.scope = None; blocked }
  in
  search t ~blocked:None
;;

(* The splice after [t] that generates [member] ([Hidden]), or may but is
   blocked ([Absent]), in its module or one enclosing it, for messages: all
   their splices are forced, up to one that fails. *)
let rec generated_after (t : t) member =
  match lookup { t with position = End } member, lookup t member with
  | Ok Visible, Ok (Hidden splice) -> Some (Lookup.Hidden splice)
  | ( Ok (Absent { blocked = Some ({ state = Pending; _ } as splice) })
    , Ok (Absent { blocked = None }) ) ->
    Some (Absent { blocked = Some splice })
  | _ -> Option.bind t.module_.enclosing ~f:(fun t -> generated_after t member)
;;

let with_note (error : Typecheck_error.Kind.t) ~blocked ~after
  : Typecheck_error.Kind.t
  =
  match blocked, after with
  | Some (splice : splice), _
  | None, Some (Lookup.Absent { blocked = Some splice }) ->
    Maybe_generated_by_running_include
      { error
      ; include_ = splice.loc
      ; splice_kind = splice_kind splice
      ; after = Option.is_none blocked
      }
  | None, Some (Hidden splice) ->
    Generated_after_include
      { error; include_ = splice.loc; splice_kind = splice_kind splice }
  | None, (Some (Visible | Absent { blocked = None }) | None) -> error
;;

(* The location of the module path [written] at the start of the path at [loc],
   if written without spaces as for [path]. *)
let prefix_loc (loc : Loc.t) ~(path : Decl_path.t) ~written =
  let len = String.length (Decl_path.to_string (with_names path written)) in
  if loc.start.#line = loc.stop.#line
     && loc.stop.#offset - loc.start.#offset
        = String.length (Decl_path.to_string path)
  then
    { loc with
      stop =
        #{ loc.start with
           col = loc.start.#col + len
         ; offset = loc.start.#offset + len
         }
    }
  else loc
;;

(* The elaborated items of a sealed module's signature (and any items dropped
   while elaborating); set below [find], which elaborating a signature uses. *)
let elaborate_seal
  : (module_ -> Module_type.t -> t -> Module_type.Item.t list * Dropped.t list)
      ref
  =
  ref (fun _ _ _ -> [], [])
;;

module Elab = struct
  type t =
    { dropped : Dropped.t Queue.t option
    ; named_used : Canonical_name.Hash_set.t option
    }

  let empty = { dropped = None; named_used = None }

  let note_dropped t items =
    Option.iter t.dropped ~f:(fun into -> Queue.enqueue_all into items)
  ;;

  let note_named t name =
    Option.iter t.named_used ~f:(fun used -> Hash_set.add used name)
  ;;

  let collecting_dropped t f =
    let into = Queue.create () in
    let result = f { t with dropped = Some into } in
    result, Queue.to_list into
  ;;
end

let sealed_items (t : t) =
  let module_ = t.module_ in
  Option.map module_.seal ~f:(fun (mty, scope) ->
    match module_.sig_ with
    | Some (items, _) -> items
    | None ->
      (* A signature naming its own module's members finds them hidden. *)
      module_.sig_ <- Some ([], []);
      module_.sig_pending <- true;
      (match
         Exn.protect
           ~f:(fun () ->
             !elaborate_seal
               module_
               mty
               (with_viewer ~viewer:(viewer_of t) scope))
           ~finally:(fun () -> module_.sig_pending <- false)
       with
       | (items, _) as sig_ ->
         module_.sig_ <- Some sig_;
         items
       | exception exn ->
         (* A module type cycle through it: elaborated again where met. *)
         module_.sig_ <- None;
         raise exn))
;;

(* Registers the structural names/submodules of [compiled] into [module_] and
   declares its items into the current check via [hooks.declare_item]. *)
let rec register_compiled_sig
  ~(viewer : program)
  ~(hooks : compiled_hooks)
  ~declare_structural
  (module_ : module_)
  (compiled : Compiled_sig.t)
  =
  let add_member kind name =
    if declare_structural && not (Hashtbl.mem module_.members (kind, name))
    then Hashtbl.set module_.members ~key:(kind, name) ~data:None
  in
  match compiled with
  | Compiled_sig.Functor _ -> ()
  | Compiled_sig.Sig { items; _ } ->
    let scope = at_end ~viewer module_ in
    List.iter items ~f:(fun item ->
      match item with
      | Compiled_sig.Item.Type { decl; reflected = _; loc = _; name_loc = _ } ->
        add_member (Member Type) decl.name;
        (match decl.kind with
         | Variant constructors ->
           List.iter constructors ~f:(fun (c : Signature.Constructor.t) ->
             add_member (Member Constructor) c.name)
         | Record fields ->
           List.iter fields ~f:(fun (f : Signature.Field.t) ->
             add_member (Member Field) f.name)
         | Alias _ | Abstract -> ());
        hooks.declare_item scope item
      | Val v ->
        add_member (Member Value) v.name;
        hooks.declare_item scope item
      | Exception { ctor; loc = _; name_loc = _ } ->
        add_member (Member Constructor) ctor.name;
        hooks.declare_item scope item
      | Module { name; sig_ = Sig _ as sub_sig; loc; name_loc = _ } ->
        let sub =
          match Hashtbl.find module_.modules (Name name) with
          | Some existing -> existing
          | None ->
            add_member Module name;
            submodule scope (Located.create ~loc name) ~splice:None
        in
        register_compiled_sig ~viewer ~hooks ~declare_structural sub sub_sig
      | Module
          { name
          ; sig_ = Functor { params; result; witness = _ } as func_sig
          ; loc
          ; name_loc = _
          } ->
        if declare_structural && not (Hashtbl.mem module_.modules (Name name))
        then (
          add_member Module name;
          let empty_mty loc = Located.create ~loc (Module_type.Sig []) in
          let sub = submodule scope (Located.create ~loc name) ~splice:None in
          let seen_params = String.Hash_set.create () in
          let params =
            List.filter params ~f:(fun (p : Compiled_sig.Param.t) ->
              Hash_set.strict_add seen_params p.name
              |> Hash_set.Ok_or_duplicate.is_ok)
          in
          let syn_params =
            List.map params ~f:(fun (p : Compiled_sig.Param.t) ->
              Located.create ~loc:p.loc p.name, empty_mty p.loc)
          in
          sub.functor_
          <- Some
               { params = syn_params
               ; result = None
               ; body = []
               ; declared = true
               ; compiled = Some func_sig
               };
          sub.compiled_seal <- Some result;
          let rev_before = ref [] in
          List.iter params ~f:(fun (p : Compiled_sig.Param.t) ->
            let p_name = Located.create ~loc:p.loc p.name in
            Hashtbl.set sub.members ~key:(Module, p.name) ~data:None;
            let p_mod = submodule (at_end ~viewer sub) p_name ~splice:None in
            p_mod.param <- Some { populated = false };
            let earlier = List.rev !rev_before in
            let p_sig =
              hooks.instantiate_functor_result
                ~viewpoint:scope
                earlier
                p.sig_
                ~args:
                  (List.map earlier ~f:(fun (prev : Compiled_sig.Param.t) ->
                     child sub (Name prev.name)))
                ~target:p_mod.path
            in
            p_mod.compiled_seal <- Some p_sig;
            rev_before := p :: !rev_before))
      | Module_alias { name; target; views = _; loc; name_loc = _ } ->
        if declare_structural && not (Hashtbl.mem module_.modules (Name name))
        then (
          add_member Module name;
          ignore
            (submodule
               scope
               (Located.create ~loc name)
               ~splice:None
               ~alias:
                 { target =
                     Located.create ~loc (Decl_path.Resolved_module target)
                 ; from = scope
                 ; state = Unresolved
                 ; viewed = false
                 ; implied = Unknown
                 ; through = []
                 ; through_views = []
                 ; through_params = Module_path.Set.empty
                 }
             : module_))
      | Module_type { name; sig_ = _; loc; name_loc = _ } ->
        if declare_structural
        then (
          add_member (Member Module_type) name;
          let empty_mty = Located.create ~loc (Module_type.Sig []) in
          Hashtbl.set
            module_.module_types
            ~key:name
            ~data:
              ( empty_mty
              , { scope with hidden = Some (Member Module_type, name) } ));
        hooks.declare_item scope item)
;;

(* Declares the items of a functor's parameter, made of its compiled signature. *)
let populate_param ?viewer (module_ : module_) =
  match module_.param with
  | None -> ()
  | Some param ->
    let effective =
      if not module_.program.shared
      then Some module_.program
      else
        Option.bind viewer ~f:(fun (viewer : program) ->
          match viewer.owns with
          | Some owns when owns module_.path -> Some viewer
          | Some _ | None -> None)
    in
    Option.iter effective ~f:(fun viewer ->
      Option.iter viewer.compiled ~f:(fun hooks ->
        if not (Hash_set.mem viewer.populated_params module_.path)
        then (
          Hash_set.add viewer.populated_params module_.path;
          let declare_structural = not param.populated in
          param.populated <- true;
          Option.iter
            (hooks.compile_seal (at_end ~viewer module_))
            ~f:(fun compiled ->
              register_compiled_sig
                ~viewer
                ~hooks
                ~declare_structural
                module_
                compiled))))
;;

(* The items of the signature modules describing [module_] where it is, in the
   sealed modules enclosing it, if any describes it by its items. *)
let describing_items (module_ : module_) =
  let pending = ref false in
  let rec walk items : Module_path.segment list -> _ = function
    | [] -> None
    | (Apply _ | Struct_arg _ | Sig_stub _) :: _ -> None
    | Name name :: rest ->
      List.find_map items ~f:(fun (item : Module_type.Item.t) ->
        match item.txt with
        | Module (name', { txt = Sig items; _ })
          when String.equal name'.txt name ->
          (match rest with
           | [] -> Some items
           | _ :: _ -> walk items rest)
        | _ -> None)
  in
  let rec go (enclosing : t option) =
    match enclosing with
    | None -> []
    | Some scope ->
      let sealed = scope.module_ in
      let here =
        match sealed.seal, sealed.alias with
        | Some _, None ->
          if sealed.sig_pending then pending := true;
          let items = Option.value (sealed_items (at_end sealed)) ~default:[] in
          Option.to_list
            (Option.bind
               (Module_path.chop_prefix module_.path ~prefix:sealed.path)
               ~f:(walk items))
        | _ -> []
      in
      here @ go sealed.enclosing
  in
  let found = go module_.enclosing in
  ( (match found with
     | [] -> None
     | _ :: _ -> Some (List.concat found))
  , !pending )
;;

(* The innermost sealed module whose signature describes [module_]. *)
let innermost_describer (module_ : module_) =
  let rec go (enclosing : t option) =
    match enclosing with
    | None -> None
    | Some scope ->
      let sealed = scope.module_ in
      (match
         ( sealed.seal
         , sealed.alias
         , Module_path.chop_prefix module_.path ~prefix:sealed.path )
       with
       | _, _, Some suffix
         when List.exists suffix ~f:Module_path.Segment.is_sig_stub -> None
       | Some _, None, Some _ -> Some sealed
       | _ -> go sealed.enclosing)
  in
  go module_.enclosing
;;

(* Whether [module_], an unsealed alias, is its target from [viewpoint]: inside
   the seal its view gets its declarations from, as the implementation the
   signature describes, it is a plain alias (as in OCaml); a view only outside. *)
let seen_as_target (module_ : module_) ~(viewpoint : t) =
  match module_.alias, module_.seal with
  | Some _, None ->
    (match innermost_describer module_ with
     | Some sealed ->
       Module_path.is_prefix viewpoint.module_.path ~prefix:sealed.path
     | None -> true)
  | Some _, Some _ | None, _ -> false
;;

(* Of an unsealed alias: the items of the signature modules describing it, which
   make it a view of its target, as a sealed alias is. *)
let implied_items (module_ : module_) =
  match module_.alias, module_.seal with
  | Some { implied = Described items; _ }, None -> Some items
  | Some { implied = Undescribed; _ }, None -> None
  | Some alias, None ->
    let implied, pending = describing_items module_ in
    if not pending
    then
      alias.implied
      <- (match implied with
          | Some items -> Described items
          | None -> Undescribed);
    implied
  | None, _ | Some _, Some _ -> None
;;

(* A sealed alias, or an alias a signature describes: it has its own types, its
   signature's, as aliases of its target's. *)
let is_view (module_ : module_) =
  Option.is_some module_.alias
  && (Option.is_some module_.seal || Option.is_some (implied_items module_))
;;

let is_param t name =
  match t.module_.functor_ with
  | Some { params; _ } ->
    List.exists params ~f:(fun ((param : Name.t), _) ->
      String.equal param.txt name)
  | None -> false
;;

(* A parameter of a functor's instance: a view of its argument, sealed by the
   parameter's signature strengthened by the argument. *)
let is_instance_param (module_ : module_) =
  match module_.enclosing, Module_path.split_last module_.path with
  | Some enclosing, Some (_, Name name) ->
    Option.exists
      (instance_param enclosing.module_ name)
      ~f:(phys_equal module_)
  | Some _, Some (_, (Apply _ | Struct_arg _ | Sig_stub _)) | _, None | None, _
    -> false
;;

(* Whether the view [module_] is its target's as OCaml's strengthening makes it:
   an instance's parameter, or a module of one. Its signature's types are its
   target's, nominal ones included. *)
let rec is_strengthened (module_ : module_) =
  is_instance_param module_
  || (Option.is_some module_.alias
      &&
      match module_.enclosing with
      | Some enclosing -> is_strengthened enclosing.module_
      | None -> false)
;;

let view_items (module_ : module_) =
  match module_.seal with
  | Some _ -> sealed_items (at_end module_)
  | None -> implied_items module_
;;

module Seal = struct
  type nonrec t =
    { module_ : t
    ; sealed : t
    ; items : Module_type.Item.t list
    ; self : Module_path.t
    ; name : string
    }
end

module Seal_info = struct
  type scope = t

  type t =
    | Sealed of
        { mty : Syntax.Module_type.t
        ; scope : scope
        }
    | Functor_param of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; earlier_params : (string * scope) list
        }
    | Functor_result of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; params : (string * scope) list
        }
    | Instance_param of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; earlier_params : (string * scope) list
        ; target : scope option
        }
    | Instance_result of
        { mty : Syntax.Module_type.t
        ; scope : scope
        ; functor_ : scope
        ; params : (string * scope) list
        }
    | Compiled of Compiled_sig.t
    | View_instance of
        { view : scope
        ; args : Module_path.t list
        ; items : Syntax.Module_type.Item.t list
        ; scope : scope
        }
end

let compiled_functor_sig (t : t) =
  Option.bind t.module_.functor_ ~f:(fun f -> f.compiled)
;;

let ensure_param_populated (t : t) =
  populate_param ~viewer:(viewer_of t) t.module_
;;

let has_member (t : t) (namespace : Namespace.t) name =
  Hashtbl.mem t.module_.members (Member namespace, name)
;;

let has_submodule (t : t) name = Hashtbl.mem t.module_.members (Module, name)

let rec map_type_paths (ty : Type_expr.t) ~f : Type_expr.t =
  let go ty = map_type_paths ty ~f in
  let row row = map_row_paths row ~f in
  { ty with
    txt =
      (match ty.txt with
       | (Var _ | Splice _) as desc -> desc
       | Con (path, args) ->
         Con
           ( f path
           , List.map args ~f:(fun (arg : Type_expr.arg) : Type_expr.arg ->
               match arg with
               | Ty { txt = Con ({ txt = Path names; _ }, []); _ }
                 when match names with
                      | [ Name name ] ->
                        Option.is_some (Mode_expr.Atom.of_string name)
                      | _ -> false ->
                 (* A mode argument, read as one by the parameter's kind. *)
                 arg
               | Ty ty -> Ty (go ty)
               | Row r -> Row (row r)
               | Mode _ -> arg) )
       | Arrow (a, b) -> Arrow (go a, go b)
       | Curried_arrow (a, m, b) -> Curried_arrow (go a, m, go b)
       | Tuple tys -> Tuple (List.map tys ~f:go)
       | Code { inner; context } ->
         Code { inner = go inner; context = row context }
       | Record r -> Record (row r)
       | Variant r -> Variant (row r)
       | Mut ty -> Mut (go ty)
       | Immut ty -> Immut (go ty)
       | Maybe_mut (p, ty) -> Maybe_mut (p, go ty)
       | Maybe_present (p, ty) -> Maybe_present (p, go ty)
       | Moded (ty, m) -> Moded (go ty, m)
       | Write_mode (ty, m) -> Write_mode (go ty, m)
       | Constrained (ty, c) -> Constrained (go ty, c)
       | Bounded (ty, bounds) ->
         Bounded (go ty, List.map bounds ~f:(map_bound_paths ~f))
       | Recursive (ty, var) -> Recursive (go ty, var)
       | Modality (ty, m) -> Modality (go ty, m))
  }

and map_bound_paths (bound : Type_expr.Bound.t) ~f : Type_expr.Bound.t =
  { bound with
    txt =
      (match bound.txt with
       | Row_bound { lower; upper; except; locks } ->
         Row_bound
           { lower = map_row_paths lower ~f
           ; upper = map_row_paths upper ~f
           ; except
           ; locks
           }
       | Presence_bound _ as desc -> desc
       | Equal { guard; left; right } ->
         Equal
           { guard
           ; left = map_type_paths left ~f
           ; right = map_type_paths right ~f
           }
       | Assign { guard; name; ty; inner; outer; locks } ->
         Assign { guard; name; ty = map_type_paths ty ~f; inner; outer; locks })
  }

and map_row_paths (row : Type_expr.row) ~f : Type_expr.row =
  { row with
    txt =
      (match row.txt with
       | (Empty | Var _) as desc -> desc
       | Extend (name, ty, rest) ->
         Extend (name, map_type_paths ty ~f, map_row_paths rest ~f)
       | Absent (name, rest) -> Absent (name, map_row_paths rest ~f))
  }
;;

let map_decl_paths (decl : Type_decl.t) ~f =
  let rec kind (kind' : Type_decl.Kind.t) : Type_decl.Kind.t =
    match kind' with
    | Variant constructors ->
      Variant
        (List.map constructors ~f:(fun (name, tys) ->
           name, List.map tys ~f:(map_type_paths ~f)))
    | Record fields ->
      Record (List.map fields ~f:(fun (name, ty) -> name, map_type_paths ty ~f))
    | Alias ty -> Alias (map_type_paths ty ~f)
    | Abstract | Splice _ -> kind'
    | Malformed inner -> Malformed (kind inner)
  in
  { decl with kind = kind decl.kind }
;;

(* [items] with the [Resolved] paths in them mapped by [f]. *)
let rec map_item_paths items ~f =
  List.map items ~f:(fun (item : Module_type.Item.t) ->
    let type_ ty = map_type_paths ty ~f in
    let txt : Module_type.Item.desc =
      match item.txt with
      | Type decl -> Type (map_decl_paths decl ~f)
      | Val { name; mut_; ty } -> Val { name; mut_; ty = type_ ty }
      | Exception (name, tys) -> Exception (name, List.map tys ~f:type_)
      | Module (name, mty) -> Module (name, map_module_type_paths mty ~f)
      | Module_type (name, mty) ->
        Module_type (name, map_module_type_paths mty ~f)
      | Module_alias (name, target) -> Module_alias (name, f target)
      | Include mty -> Include (map_module_type_paths mty ~f)
    in
    { item with txt })

and map_module_type_paths (mty : Module_type.t) ~f : Module_type.t =
  match mty.txt with
  | Sig items -> { mty with txt = Sig (map_item_paths items ~f) }
  | Functor ((name, param), result) ->
    { mty with
      txt =
        Functor
          ( (name, map_module_type_paths param ~f)
          , map_module_type_paths result ~f )
    }
  | Path _ | With _ -> mty
;;

(* The parameters of the elaborated functor type [mty], and its result's items. *)
let functor_parts (mty : Module_type.t) =
  let rec strip (mty : Module_type.t) params =
    match mty.txt with
    | Functor (param, result) -> strip result (param :: params)
    | Sig items -> Some (List.rev params, items)
    | Path _ | With _ -> None
  in
  strip mty []
;;

let zipped a b =
  match List.zip a b with
  | Ok zipped -> Some zipped
  | Unequal_lengths -> None
;;

(* [path], if resolved, as [Module_path.substitute] maps its module's path. *)
let substitute substitution (path : Decl_path.t Located.t) =
  match path.txt with
  | Resolved decl ->
    { path with
      txt =
        Decl_path.Resolved
          { decl with
            name =
              { decl.name with
                module_ = Module_path.substitute decl.name.module_ substitution
              }
          }
    }
  | Resolved_module module_ ->
    { path with
      txt = Resolved_module (Module_path.substitute module_ substitution)
    }
  | Path _ | Root _ -> path
;;

(* The items of the functor type [mty] of the functor [functor_path] describe
   its instance [instance_path] applied to [arg_paths]: its result's, the
   parameters' paths replaced by the arguments'. *)
let instance_items mty ~functor_path ~instance_path ~arg_paths =
  let%bind.Option params, items = functor_parts mty in
  let%map.Option params = zipped params arg_paths in
  let substitution =
    List.map params ~f:(fun (((param : Name.t), _), arg) ->
      Module_path.child functor_path (Name param.txt), arg)
    @ [ functor_path, instance_path ]
  in
  map_item_paths items ~f:(substitute substitution)
;;

(* The items of the parameters' signatures of the functor type [mty] of the
   functor [functor_path], by name, describing the arguments [arg_paths]: the
   parameters' paths replaced by the arguments'. *)
let param_items mty ~functor_path ~arg_paths =
  let%bind.Option params, _ = functor_parts mty in
  let%map.Option params = zipped params arg_paths in
  let substitution =
    List.map params ~f:(fun (((param : Name.t), _), arg) ->
      Module_path.child functor_path (Name param.txt), arg)
  in
  List.map params ~f:(fun (((param : Name.t), (mty : Module_type.t)), _) ->
    ( param.txt
    , match mty.txt with
      | Sig items -> map_item_paths items ~f:(substitute substitution)
      | Path _ | With _ | Functor _ -> [] ))
;;

(* The items of the module [name] of the signature [items], for [with module]:
   none for an alias, whose types are its target's. *)
let sig_module items name =
  List.find_map items ~f:(fun (item : Module_type.Item.t) ->
    match item.txt with
    | Module (name', { txt = Sig items; _ }) when String.equal name'.txt name ->
      Some items
    | Module_alias (name', _) when String.equal name'.txt name -> Some []
    | _ -> None)
;;

let follow_alias
  : (?viewer:program
     -> module_
     -> alias
     -> (module_, Typecheck_error.t) Result.t)
      ref
  =
  ref (fun ?viewer:_ _ _ ->
    raise_s [%message "Module_scope.follow_alias: not set"])
;;

let populate : (?viewer:program -> module_ -> unit) ref =
  ref (fun ?viewer:_ _ -> ())
;;

let followed ?viewer (module_ : module_) =
  match module_.alias with
  | None -> module_
  | Some alias ->
    (match !follow_alias ?viewer module_ alias with
     | Ok target -> target
     | Error _ -> module_)
;;

(* [module_] with its aliases followed transitively (cycle-safe). *)
let final ?viewer (module_ : module_) =
  let rec go seen module_ =
    let next = followed ?viewer module_ in
    if phys_equal next module_ || List.mem seen next ~equal:phys_equal
    then module_
    else go (module_ :: seen) next
  in
  go [] module_
;;

(* The root module [path] is in: the program's, or the prelude's around it. *)
let rec root_of t path =
  let root =
    Option.value_or_thunk t.module_.program.top ~default:(fun () ->
      (root t).module_)
  in
  (* The program's root and the builtins' have the empty program path, the
     prelude's the empty prelude path. *)
  match
    Option.bind root.program.outside ~f:(fun outside -> root_of outside path)
  with
  | Some (outer : module_)
    when not (Module_path.equal outer.path (Module_path.program [])) ->
    Some outer
  | Some _ | None ->
    Option.some_if (Module_path.is_prefix path ~prefix:root.path) root
;;

(* Whether code of [module_] is checked with some functor's parameters abstract,
   not run: a functor's, or an instance's of such code. *)
let rec is_generic (module_ : module_) =
  Option.is_some module_.functor_
  || (match module_.instance with
      | Some { args; _ } -> List.exists args ~f:is_generic
      | None -> false)
  ||
  match module_.enclosing with
  | Some enclosing -> is_generic enclosing.module_
  | None -> false
;;

(* Whether the module path [name] starts with [path], or one of the arguments of
   its applications (at any depth) does; with [in_args], only the latter. *)
let rec mentions ?(in_args = false) (name : Module_path.t) ~path =
  ((not in_args) && Module_path.is_prefix name ~prefix:path)
  || List.exists name.segments ~f:(segment_mentions ~path)

and segment_mentions (segment : Module_path.segment) ~path =
  match segment with
  | Apply (functor_, args) ->
    segment_mentions functor_ ~path || List.exists args ~f:(mentions ~path)
  | Name _ | Struct_arg _ | Sig_stub _ -> false
;;

(* Whether applying [functor_] to [args] from code of [within] is part of an
   unbounded recursion: [within] is in an instance of [functor_] (lexically, or
   through the code that applied the functors of the instances it is in) whose
   members [args] are made from, or one of whose arguments is applied to make
   one of [args]. *)
let recursive_instance ?arg_params (functor_ : module_) args ~within =
  let arg_paths = List.map args ~f:(fun (arg : module_) -> arg.path) in
  let all_arg_params =
    Option.map arg_params ~f:(fun params ->
      List.fold params ~init:Module_path.Set.empty ~f:Set.union)
  in
  let rec go (module_ : module_) ~seen =
    if Set.mem seen module_.path
    then false
    else (
      let seen = Set.add seen module_.path in
      let here, creator =
        match module_.instance with
        | Some instance ->
          let depends_on_param =
            match all_arg_params with
            | None -> true
            | Some params ->
              Set.exists params ~f:(fun param_path ->
                Module_path.is_prefix param_path ~prefix:module_.path)
          in
          ( phys_equal instance.functor_ functor_
            && (List.exists arg_paths ~f:(mentions ~path:module_.path)
                || (depends_on_param
                    && List.exists
                         instance.args
                         ~f:(fun (enclosing : module_) ->
                           List.exists
                             arg_paths
                             ~f:(mentions ~in_args:true ~path:enclosing.path)))
               )
          , instance.creator )
        | None -> false, None
      in
      here
      || Option.exists creator ~f:(go ~seen)
      || Option.exists module_.enclosing ~f:(fun enclosing ->
        go enclosing.module_ ~seen))
  in
  Option.exists within ~f:(go ~seen:Module_path.Set.empty)
;;

(* How many instances' code made the instance [within]'s code applies a functor
   in, nested: from no instance, 0. *)
let rec instance_depth (module_ : module_) =
  match module_.instance, module_.enclosing with
  | Some { depth; _ }, _ -> depth
  | None, Some enclosing -> instance_depth enclosing.module_
  | None, None -> 0
;;

let max_instance_depth = 100

let rec module_in_cut (module_ : module_) =
  match module_.instance, module_.enclosing with
  | Some { cut = true; _ }, _ -> true
  | _, Some enclosing -> module_in_cut enclosing.module_
  | _, None -> false
;;

(* The arguments of the instances [module_] is in. *)
let rec instance_args (module_ : module_) =
  (match module_.instance with
   | Some { args; _ } -> args
   | None -> [])
  @
  match module_.enclosing with
  | Some enclosing -> instance_args enclosing.module_
  | None -> []
;;

let rec enclosing_instances (module_ : module_) =
  (match module_.instance with
   | Some instance -> [ module_, instance ]
   | None -> [])
  @
  match module_.enclosing with
  | Some enclosing -> enclosing_instances enclosing.module_
  | None -> []
;;

(* Whether [module_] is of [instances] (in one, or an argument of one), or
   applies them. *)
let rec mentions (module_ : module_) ~instances =
  List.exists instances ~f:(fun ((outer : module_), (instance : instance)) ->
    is_in module_ ~outer || List.mem instance.args module_ ~equal:phys_equal)
  || List.exists (instance_args module_) ~f:(mentions ~instances)
;;

(* Whether an application from code of [within] of [functor_] to [args] (as
   found) is checked. One of what the instances [within] is in were applied to
   holds as its functor's body's does, whose check reports its errors: checking
   it again would see the arguments differently, and could take long, as types
   of instances made ever deeper can grow without bound. One of none of them is
   the body's own, which a check sharing the body's module (the prelude's, in a
   program checked with it) need not check otherwise. *)
let checks_application (within : module_) ~functor_ ~args =
  let instances = enclosing_instances within in
  List.is_empty instances
  || not (List.exists (functor_ :: args) ~f:(mentions ~instances))
;;

(* Of a module made in [container], a module of [program], by code of [within]:
   the program it is made by, if it is outside [program]'s, whose state it is
   in, so that the other programs [program]'s modules are outside of don't see
   it. Its code is [program]'s, as it sees root paths. *)
let maker ~within (program : program) =
  match within with
  | Some (within : t) ->
    let viewer = viewer_of within in
    if not (Option.equal phys_equal viewer.top program.top)
    then Some { viewer with outside = program.outside }
    else if program.shared && not viewer.shared
    then Some viewer
    else None
  | None -> None
;;

(* The module [name] of [container] made by [maker], if made, after adding what
   declares [functor_] to [maker]'s program, where the module may be. *)
let find_made ~maker ~(functor_ : module_) (container : module_) name =
  match maker with
  | None -> find_sub ~viewer:container.program container name
  | Some maker ->
    (match find_sub ~viewer:maker container name with
     | Some _ as found -> found
     | None ->
       maker.import functor_.path;
       find_sub ~viewer:maker container name)
;;

let add_made ~maker (container : module_) name module_ =
  match maker with
  | None -> Hashtbl.add_exn container.modules ~key:name ~data:module_
  | Some maker ->
    Hashtbl.add_exn
      (Hashtbl.find_or_add
         maker.foreign
         container.path
         ~default:Module_path.Segment.Table.create)
      ~key:name
      ~data:module_
;;

(* The segment of [functor_]'s instance applied to [args], in the module
   enclosing [functor_]. *)
let application_segment (functor_ : module_) (args : module_ list)
  : Module_path.segment
  =
  match Module_path.split_last functor_.path with
  | Some (_, last) -> Apply (last, List.map args ~f:(fun arg -> arg.path))
  | None -> raise_s [%message "Module_scope: a root module is not a functor"]
;;

(* The instance of [functor_] (aliases followed) applied to [args] (aliases
   followed): a module of the module enclosing it, made once. [application] is
   checked if [checks] (see [checks_application]). *)
let instantiate
  ?within
  ?loc
  ?arg_params
  (functor_ : module_)
  args
  ~application
  ~checks
  =
  let { params; result; body; declared = by_signature } =
    Option.value_exn functor_.functor_
  in
  let declared = Option.value_exn functor_.enclosing in
  let container = declared.module_ in
  let name = application_segment functor_ args in
  (* With [container]'s program, which may not have made [functor_] (a
     signature's functor in a shared module). *)
  let maker = maker ~within container.program in
  let program = Option.value maker ~default:container.program in
  match find_made ~maker ~functor_ container name with
  | Some instance ->
    (* Made before, maybe where its argument was seen as matching a weaker
       signature: the argument is checked from here too. *)
    if checks
    then
      Option.iter application ~f:(fun application ->
        Queue.enqueue program.applications (application instance));
    instance
  | None ->
    let within_module = Option.map within ~f:(fun (t : t) -> t.module_) in
    let depth =
      1 + Option.value_map within_module ~default:0 ~f:instance_depth
    in
    let too_deep =
      if depth > max_instance_depth
      then
        Some
          (program.report_always
             (Typecheck_error.create
                ~loc:(Option.value loc ~default:functor_.loc)
                (Functor_applications_too_deep max_instance_depth)))
      else None
    in
    let cut =
      Option.is_some too_deep
      || recursive_instance ?arg_params functor_ args ~within:within_module
    in
    let instance =
      create
        ~path:(Module_path.child container.path name)
        ~loc:functor_.loc
        ~enclosing:(Some declared)
        ~splice:None
        ~program
        ~warnings:functor_.warnings
        ()
    in
    let arg_params =
      Option.value
        arg_params
        ~default:(List.map args ~f:(fun _ -> Module_path.Set.empty))
    in
    instance.instance
    <- Some
         { functor_
         ; args
         ; arg_params
         ; params = String.Table.create ()
         ; iterated = cut
         ; param_items = None
         ; emitted = false
         ; creator = within_module
         ; cut
         ; depth
         ; too_deep
         };
    instance.seal <- Option.map result ~f:(fun result -> result, declared);
    add_made ~maker container name instance;
    Queue.enqueue program.instances instance;
    if Option.is_none too_deep
    then
      if checks || List.exists args ~f:module_in_cut
      then
        Option.iter application ~f:(fun application ->
          Queue.enqueue
            program.applications
            { (application instance) with cut_only = not checks });
    (* Each parameter is its argument as [module O : S = A] sees it, [S]
       strengthened by [A]. They are before the body. *)
    let params_scope =
      { module_ = instance
      ; position = At []
      ; warnings = instance.warnings
      ; hidden = None
      ; layer = None
      }
    in
    let compiled_functor =
      Option.bind functor_.functor_ ~f:(fun f -> f.compiled)
    in
    let arg_paths = List.map args ~f:(fun arg -> arg.path) in
    List.iteri
      (List.zip_exn params args)
      ~f:(fun i (((param : Name.t), mty), arg) ->
        let module_ =
          create
            ~alias:
              { target =
                  Located.create
                    ~loc:param.loc
                    (Decl_path.Resolved_module arg.path)
              ; from = params_scope
              ; state = Unresolved
              ; viewed = false
              ; implied = Unknown
              ; through = []
              ; through_views = []
              ; through_params = Module_path.Set.empty
              }
            ~path:(child instance (Name param.txt))
            ~loc:param.loc
            ~enclosing:(Some params_scope)
            ~splice:None
            ~program
            ~warnings:instance.warnings
            ()
        in
        module_.seal <- Some (mty, params_scope);
        (match compiled_functor, program.compiled with
         | Some (Compiled_sig.Functor { params = cparams; _ }), Some hooks ->
           module_.compiled_seal
           <- Some
                (hooks.strengthen_param
                   ~viewpoint:params_scope
                   ~target:(at_end ~viewer:program arg)
                   cparams
                   ~param_index:i
                   ~args:arg_paths
                   ~param_path:module_.path)
         | _ -> ());
        Hashtbl.add_exn
          (Option.value_exn instance.instance).params
          ~key:param.txt
          ~data:module_);
    (match compiled_functor, program.compiled with
     | ( Some (Compiled_sig.Functor { params = cparams; result = cresult; _ })
       , Some hooks )
       when Option.is_none too_deep ->
       let instantiated =
         hooks.instantiate_functor_result
           ~viewpoint:params_scope
           cparams
           cresult
           ~args:arg_paths
           ~target:instance.path
       in
       instance.compiled_seal <- Some instantiated;
       register_compiled_sig
         ~viewer:program
         ~hooks
         ~declare_structural:true
         instance
         instantiated
     | _ ->
       let body =
         match by_signature, result with
         | _ when Option.is_some too_deep -> []
         | true, Some { txt = Sig items; _ } ->
           (* An elaborated signature's resolved paths name the parameters, so
              the instance's stubs are of its signature describing it. One not
              elaborated (a library's interface) names them as [body] does. *)
           let substitution =
             List.map2_exn params args ~f:(fun ((param : Name.t), _) arg ->
               Module_path.child functor_.path (Name param.txt), arg.path)
             @ [ functor_.path, instance.path ]
           in
           Option.value
             (Interface_stub.of_items
                (map_item_paths items ~f:(substitute substitution)))
             ~default:body
         | true, Some { txt = Path _ | With _ | Functor _; _ }
         | true, None
         | false, _ -> body
       in
       register instance body ~parent:None ~generated_by:None);
    instance
;;

(* Of a view's member declared a functor by its signature: the functor it is a
   view of, and its elaborated functor type. *)
let functor_view (module_ : module_) =
  match module_.alias, module_.seal, module_.functor_ with
  | Some _, Some (({ txt = Functor _; _ } as mty), _), None ->
    let rec target (module_ : module_) =
      match module_.functor_, module_.alias with
      | Some _, _ -> Some module_
      | None, Some _ ->
        let next = followed module_ in
        if phys_equal next module_ then None else target next
      | None, None -> None
    in
    Option.map (target module_) ~f:(fun target -> target, mty)
  | _ -> None
;;

(* The view [view] (as [functor_view]) applied to [args]: of the instance of the
   functor it is a view of, sealed by its functor type's result, made once per
   view, so as fresh as the view's types. *)
let view_instance
  ?within
  ?loc
  ?arg_params
  (view : module_)
  args
  ~application
  ~checks
  =
  let target, mty = Option.value_exn (functor_view view) in
  let enclosing = Option.value_exn view.enclosing in
  let container = enclosing.module_ in
  let name = application_segment view args in
  let maker = maker ~within view.program in
  let program = Option.value maker ~default:view.program in
  let check module_ ~checks =
    Option.iter application ~f:(fun application ->
      Queue.enqueue
        program.applications
        { (application
             module_
             ~params:
               (param_items
                  mty
                  ~functor_path:view.path
                  ~arg_paths:(List.map args ~f:(fun arg -> arg.path))))
          with
          view_functor = Some view
        ; cut_only = not checks
        })
  in
  match find_made ~maker ~functor_:view container name with
  | Some instance ->
    (* As [instantiate]'s: checked from each application. *)
    if checks then check instance ~checks;
    instance
  | None ->
    let instance =
      instantiate
        ?within
        ?loc
        ?arg_params
        target
        args
        ~application:None
        ~checks:false
    in
    let path = Module_path.child container.path name in
    let items =
      instance_items
        mty
        ~functor_path:view.path
        ~instance_path:path
        ~arg_paths:(List.map args ~f:(fun arg -> arg.path))
      |> Option.value ~default:[]
    in
    let scope = snd (Option.value_exn view.seal) in
    let module_ =
      create
        ~alias:
          { target =
              Located.create
                ~loc:view.loc
                (Decl_path.Resolved_module instance.path)
          ; from = scope
          ; state = Resolved instance
          ; viewed = false
          ; implied = Unknown
          ; through = []
          ; through_views = []
          ; through_params = Module_path.Set.empty
          }
        ~path
        ~loc:view.loc
        ~enclosing:(Some enclosing)
        ~splice:None
        ~program
        ~warnings:view.warnings
        ()
    in
    module_.seal <- Some ({ mty with txt = Sig items }, scope);
    module_.sig_ <- Some (items, []);
    module_.view_instance_of <- Some (view, args);
    add_made ~maker container name module_;
    if checks || List.exists args ~f:module_in_cut then check module_ ~checks;
    !populate ~viewer:program module_;
    module_
;;

(* [module_] as an argument names it: a strengthened view as its target, as an
   instance's parameter names its argument. *)
let rec instance_arg ?viewer (module_ : module_) =
  if is_strengthened module_
  then (
    let target = followed ?viewer module_ in
    if phys_equal target module_ then module_ else instance_arg ?viewer target)
  else module_
;;

(* [functor_], a functor or a view of one, applied to [args]. *)
let apply ?within ?loc ?arg_params functor_ args ~application =
  let checks =
    Option.for_all within ~f:(fun (t : t) ->
      checks_application t.module_ ~functor_ ~args)
  in
  let viewer = Option.map within ~f:viewer_of in
  let args = List.map args ~f:(instance_arg ?viewer) in
  match functor_.functor_ with
  | Some _ ->
    instantiate
      ?within
      ?loc
      ?arg_params
      functor_
      args
      ~application:
        (Option.map application ~f:(fun application instance ->
           application instance ~params:None))
      ~checks
  | None ->
    view_instance ?within ?loc ?arg_params functor_ args ~application ~checks
;;

(* The parameters' count of [functor_], a functor or a view of one. *)
let arity (functor_ : module_) =
  match functor_.functor_, functor_view functor_ with
  | Some { params; _ }, _ -> Some (List.length params)
  | None, Some (_, mty) ->
    Option.map (functor_parts mty) ~f:(fun (params, _) -> List.length params)
  | None, None -> None
;;

let rec module_at ?viewer t (path : Module_path.t) =
  let viewer = Option.value viewer ~default:(viewer_of t) in
  match root_of t path with
  | None -> None
  | Some root ->
    List.fold_until
      (Option.value_exn (Module_path.chop_prefix path ~prefix:root.path))
      ~init:root
      ~f:(fun module_ segment ->
        match find_sub ~viewer module_ segment, segment with
        | Some module_, _ ->
          populate_param ~viewer module_;
          Continue module_
        | None, (Name _ | Struct_arg _ | Sig_stub _) -> Stop None
        | None, Apply (base, args) ->
          (* Named by a signature's substituted path: applied to modules already
             checked. *)
          (match
             ( Option.map (find_sub ~viewer module_ base) ~f:(fun base ->
                 match functor_view base with
                 | Some _ -> base
                 | None -> followed ~viewer base)
             , List.map args ~f:(fun arg ->
                 Option.map (module_at ~viewer t arg) ~f:(fun arg ->
                   let arg = instance_arg ~viewer arg in
                   if is_view arg then arg else followed ~viewer arg))
               |> Option.all )
           with
           | Some functor_, Some args
             when [%equal: int option]
                    (arity functor_)
                    (Some (List.length args)) ->
             Continue
               (apply
                  ~within:t
                  ~loc:t.module_.loc
                  functor_
                  args
                  ~application:
                    (Some
                       (fun applied ~params ->
                         { applied
                         ; viewpoint = t
                         ; args =
                             List.map args ~f:(fun arg ->
                               Decl_path.Resolved_module arg.path)
                         ; loc = t.module_.loc
                         ; functor_name = Module_path.to_string functor_.path
                         ; arg_modules = args
                         ; params
                         ; view_functor = None
                         ; cut_only = false
                         })))
           | _ -> Stop None))
      ~finish:Option.some
;;

(* A module of a seal's signature, at [path] in the sealed module: its items,
   elaborated in [scope], describe the module [described] (aliases followed);
   [None] for an alias the signature declares of a module outside the seal,
   which shows all of it. *)
module Level = struct
  type t =
    { path : Module_path.t
    ; scope : module_
    ; described : module_
    ; items : Module_type.Item.t list option
    }
end

let rec levels ~viewer ~(sealed : module_) ~path (module_ : module_) items
  : Level.t list
  =
  let scope =
    if is_view module_
    then (
      !populate ~viewer module_;
      module_)
    else followed ~viewer module_
  in
  { path; scope; described = scope; items = Some items }
  :: List.concat_map items ~f:(fun (item : Module_type.Item.t) ->
    match item.txt with
    | Module (name, { txt = Sig items; _ }) ->
      (match Hashtbl.find scope.modules (Name name.txt) with
       | Some sub ->
         levels
           ~viewer
           ~sealed
           ~path:(Module_path.child path (Name name.txt))
           sub
           items
       | None -> [])
    | Module (name, ({ txt = Functor _; _ } as mty)) ->
      let own_levels =
        match Hashtbl.find scope.modules (Name name.txt) with
        | Some sub ->
          let sub = final ~viewer sub in
          let functor_path = child scope (Name name.txt) in
          let sub_path = Module_path.child path (Name name.txt) in
          (match sub.functor_ with
           | Some { params = impl_params; _ } ->
             let arg_paths =
               List.map impl_params ~f:(fun (param, _) ->
                 Module_path.child sub.path (Name param.txt))
             in
             let body_levels =
               match
                 instance_items
                   mty
                   ~functor_path
                   ~instance_path:sub.path
                   ~arg_paths
               with
               | Some items -> levels ~viewer ~sealed ~path:sub_path sub items
               | None -> []
             in
             let param_levels =
               match
                 param_items mty ~functor_path ~arg_paths
                 |> Option.bind ~f:(fun sig_params ->
                   zipped impl_params sig_params)
               with
               | Some paired ->
                 List.concat_map
                   paired
                   ~f:(fun ((impl_param, _), (_, param_items)) ->
                     match Hashtbl.find sub.modules (Name impl_param.txt) with
                     | Some param_mod ->
                       levels
                         ~viewer
                         ~sealed
                         ~path:
                           (Module_path.child sub_path (Name impl_param.txt))
                         param_mod
                         param_items
                     | None -> [])
               | None -> []
             in
             body_levels @ param_levels
           | None -> [])
        | None -> []
      in
      own_levels
      @ List.fold
          (modules_seen ~viewer scope)
          ~init:[]
          ~f:(fun levels' (key, instance) ->
            let of_functor =
              match (key : Module_path.segment) with
              | Apply (Name base, _) -> String.equal base name.txt
              | Apply ((Apply _ | Struct_arg _ | Sig_stub _), _)
              | Name _ | Struct_arg _ | Sig_stub _ -> false
            in
            let path = Module_path.child path key in
            match instance.instance with
            | Some { args; _ } when of_functor ->
              (match
                 instance_items
                   mty
                   ~functor_path:(child scope (Name name.txt))
                   ~instance_path:instance.path
                   ~arg_paths:(List.map args ~f:(fun arg -> arg.path))
               with
               | Some items ->
                 levels ~viewer ~sealed ~path instance items @ levels'
               | None -> levels')
            | None when of_functor ->
              (* A view's instance, sealed by the functor type's result. *)
              (match instance.sig_ with
               | Some (items, _) ->
                 levels ~viewer ~sealed ~path instance items @ levels'
               | None -> levels')
            | Some _ | None -> levels')
    | Module_alias (name, { txt = Resolved_module target; _ }) ->
      if Module_path.is_prefix target ~prefix:sealed.path
      then []
      else (
        match module_at ~viewer (at_end ~viewer sealed) target with
        | Some target ->
          let target = followed target in
          [ { path = Module_path.child path (Name name.txt)
            ; scope = target
            ; described = target
            ; items = None
            }
          ]
        | None -> [])
    | _ -> [])
;;

let is_struct_arg_module (arg : module_) =
  match Module_path.split_last arg.path with
  | Some (_, Struct_arg _) -> true
  | Some (_, (Name _ | Apply _ | Sig_stub _)) | None -> false
;;

(* Whether [instance]'s [arg] originated inside [sealed] (either [instance] was
   applied from inside [sealed], or from an outer instance that passed [arg]
   from inside [sealed]). *)
let arg_from_within (instance : instance) ~(arg : module_) ~(sealed : module_) =
  let rec go ~seen (creator : module_) =
    if Set.mem seen creator.path
    then false
    else if Module_path.is_prefix creator.path ~prefix:sealed.path
    then true
    else (
      let seen = Set.add seen creator.path in
      List.exists (enclosing_instances creator) ~f:(fun (_, outer) ->
        List.mem outer.args arg ~equal:phys_equal
        && Option.exists outer.creator ~f:(go ~seen)))
  in
  Option.exists instance.creator ~f:(go ~seen:Module_path.Set.empty)
;;

(* The seals [t] sees the member of the module [path] through. An instance's
   code sees the members of its arguments through its parameters (or for a
   [struct] argument's hidden module, or a resolved type strengthened from a
   parameter) as its application did, so not through the seals of modules
   strictly enclosing an argument when the application was within that seal.
   Direct written references outside the parameter ([~direct:true]), or
   applications made outside the seal, still cross the seal. *)
let seals_on ?(direct = false) t path =
  let viewer = viewer_of t in
  let enclosing_args =
    lazy
      (List.concat_map (enclosing_instances t.module_) ~f:(fun (_, inst) ->
         List.filter_map inst.args ~f:(fun (arg : module_) ->
           if Module_path.is_prefix path ~prefix:arg.path
              && ((not direct) || is_struct_arg_module arg)
           then Some (inst, arg)
           else None)))
  in
  let encloses_arg (module_ : module_) =
    List.exists (Lazy.force enclosing_args) ~f:(fun (inst, arg) ->
      (not (Module_path.equal arg.path module_.path))
      && Module_path.is_prefix arg.path ~prefix:module_.path
      && arg_from_within inst ~arg ~sealed:module_)
  in
  let rec go acc (module_ : module_) segments =
    let acc =
      match module_.seal with
      | Some _
        when not
               (Module_path.is_prefix t.module_.path ~prefix:module_.path
                || encloses_arg module_) -> module_ :: acc
      | Some _ | None -> acc
    in
    match segments with
    | [] -> List.rev acc
    | segment :: segments ->
      (match find_sub ~viewer module_ segment with
       | None -> List.rev acc
       | Some sub when Module_path.Segment.is_sig_stub segment ->
         (* Made by the checker to match a signature, as if outside every
            enclosing seal. *)
         go [] sub segments
       | Some sub -> go acc sub segments)
  in
  match root_of t path with
  | Some root ->
    go
      []
      root
      (Option.value_exn (Module_path.chop_prefix path ~prefix:root.path))
  | None -> []
;;

(* The member [name] of [module_] seen from [t], reached through the aliases
   [through]: for each seal crossed (enclosing [module_] or an alias of
   [through], not [t]), outermost first, the modules of its signature describing
   [module_]. A seal whose signature declares an alias of all of it is left out;
   one with no such module hides it. *)
let sealed_views ?(direct = false) ?(through = []) t (module_ : module_) name =
  (* The modules the member may be described as: the views of its module the
     written path crosses, outermost first, then the module. *)
  let described =
    let target = final module_ in
    Option.to_list (Option.some_if (is_view module_) module_)
    @ List.filter through ~f:(fun crossed ->
      is_view crossed && phys_equal (final crossed) target)
    @ [ target ]
  in
  List.concat_map (through @ [ module_ ]) ~f:(fun (m : module_) ->
    seals_on ~direct t m.path)
  |> List.stable_dedup ~compare:(fun (a : module_) b ->
    Module_path.compare a.path b.path)
  |> List.filter_map ~f:(fun sealed ->
    let viewer = viewer_of t in
    let items =
      Option.value (sealed_items (at_end ~viewer sealed)) ~default:[]
    in
    let levels = levels ~viewer ~sealed ~path:sealed.path sealed items in
    let crossed_level (level : Level.t) =
      List.exists through ~f:(fun m -> Module_path.equal m.path level.path)
      || Module_path.equal module_.path level.path
    in
    let open_alias (level : Level.t) =
      Option.is_none level.items
      && crossed_level level
      && not
           (List.exists levels ~f:(fun other ->
              Option.is_some other.items
              && (not (Module_path.is_prefix level.path ~prefix:other.path))
              && crossed_level other))
    in
    if List.exists levels ~f:open_alias
    then None
    else (
      let describing =
        List.find_map described ~f:(fun described ->
          match
            List.filter levels ~f:(fun level ->
              Option.is_some level.items && phys_equal level.described described)
          with
          | [] -> None
          | describing -> Some describing)
        |> Option.value ~default:[]
      in
      Some
        ( (match describing with
           | level :: _ -> level.path
           | [] -> sealed.path)
        , List.filter_map describing ~f:(fun level ->
            Option.map level.items ~f:(fun items ->
              { Seal.module_ = at_end ~viewer level.scope
              ; sealed = at_end ~viewer sealed
              ; items
              ; self = level.path
              ; name
              }))
        , List.filter
            (Option.value_map sealed.sig_ ~default:[] ~f:snd)
            ~f:(fun { self; item = _ } ->
              List.exists describing ~f:(fun level ->
                Module_path.equal self level.path)) )))
;;

let seal_views ?direct ?through t module_ name =
  List.map
    (sealed_views ?direct ?through t module_ name)
    ~f:(fun (_, seals, _) -> seals)
;;

(* The items of the outermost seal [t] sees [module_] through describing it. *)
let outer_view t (module_ : t) =
  List.find_map (seal_views t module_.module_ "") ~f:List.hd
;;

let member_seals t (module_ : t) name =
  List.concat (seal_views t module_.module_ name)
;;

let crossed_seals t canonical =
  let { Canonical_name.module_; name } = canonical in
  match module_at t module_ with
  | None when List.is_empty module_.segments ->
    (* A builtin, outside every module. *)
    []
  | None ->
    raise_s
      [%message
        "Module_scope.crossed_seals: unknown module"
          (canonical : Canonical_name.t)
          ~viewpoint:(t.module_.path : Module_path.t)]
  | Some module_ -> member_seals t (at_end ~viewer:(viewer_of t) module_) name
;;

let sig_val (seal : Seal.t) =
  List.find_map seal.items ~f:(fun item ->
    match item.txt with
    | Val { name; mut_; ty } when String.equal name.txt seal.name ->
      Some (Sig_val.create ~mut_ ty)
    | _ -> None)
;;

let sig_type (seal : Seal.t) =
  List.find_map seal.items ~f:(fun item ->
    match item.txt with
    | Type decl when String.equal decl.name.txt seal.name -> Some decl
    | _ -> None)
;;

let exposes (seal : Seal.t) (kind : Member_kind.t) =
  let name = seal.name in
  List.exists seal.items ~f:(fun item ->
    match kind, item.txt with
    | Member Value, Val { name = name'; _ }
    | Member Type, Type { name = name'; _ }
    | Module, (Module (name', _) | Module_alias (name', _))
    | Member Module_type, Module_type (name', _)
    | Member Constructor, Exception (name', _) -> String.equal name'.txt name
    | Member Constructor, Type { kind = Variant constructors; _ } ->
      List.exists constructors ~f:(fun ((c : Name.t), _) ->
        String.equal c.txt name)
    | Member Field, Type { kind = Record fields; _ } ->
      List.exists fields ~f:(fun ((f : Name.t), _) -> String.equal f.txt name)
    | _ -> false)
;;

let hides_seals seals kind =
  not (List.exists seals ~f:(fun seal -> exposes seal kind))
;;

(* Whether a seal of [views] hides the member they are of, of [kind]. *)
let hides views kind =
  List.exists views ~f:(fun seals -> hides_seals seals kind)
;;

let is_direct_path ?path through =
  match path with
  | Some (Decl_path.Path _ | Root _) ->
    not (List.exists through ~f:is_instance_param)
  | Some (Resolved _ | Resolved_module _) | None -> false
;;

let sealed_hiding ?direct ?through t name namespace =
  let { Canonical_name.module_; name } = name in
  match module_at t module_ with
  | None -> None
  | Some module_ ->
    List.find_map
      (sealed_views ?direct ?through t module_ name)
      ~f:(fun (sig_, seals, dropped) ->
        Option.some_if
          (hides_seals seals (Member namespace))
          ( sig_
          , List.exists dropped ~f:(fun { Dropped.item; self } ->
              match item with
              | None -> true
              | Some item ->
                exposes
                  { Seal.module_ = at_end ~viewer:(viewer_of t) module_
                  ; sealed = at_end ~viewer:(viewer_of t) module_
                  ; items = [ item ]
                  ; self
                  ; name
                  }
                  (Member namespace)) ))
;;

let hiding_seal t name namespace = sealed_hiding t name namespace

(* The member module [name] of [module_], with its declarations generated. *)
let open_module_here ~viewer module_ name ~path ~loc =
  let module_ = Option.value_exn (own_module module_ name) in
  populate_param ~viewer module_;
  let cycle splice =
    cycle splice ~module_:(Module_path.to_string module_.path) ~name:path ~loc
  in
  let%map.Result () =
    match module_.splice with
    | None -> Ok ()
    | Some splice ->
      (match splice.state with
       | Forcing -> Error (cycle splice)
       | Pending | Done _ | Failed _ ->
         (match force splice with
          | Forced -> Ok ()
          | Failed reported -> Error (Typecheck_error.already_reported reported)
          | Uses_unfinished -> Error (cycle splice)))
  in
  module_
;;

(* The aliases a path crosses, each with the names the path has after it, as
   written, the views it crosses, and the module its first name is a member of. *)
module Crossed = struct
  type t =
    { mutable through : (module_ * Path.t) list
    ; mutable views : Decl_name.View.t list
    ; mutable params : Module_path.Set.t
    ; mutable from : module_ option
    }

  let create () =
    { through = []; views = []; params = Module_path.Set.empty; from = None }
  ;;

  let modules t = List.map t.through ~f:fst

  let clear t =
    t.through <- [];
    t.views <- []
  ;;

  let add_params t params = t.params <- Set.union t.params params

  let instance_param_origins (module_ : module_) =
    if not (is_instance_param module_)
    then Module_path.Set.empty
    else (
      let origins =
        match module_.enclosing, Module_path.split_last module_.path with
        | Some enc, Some (_, Name name) ->
          (match enc.module_.instance with
           | Some { functor_; arg_params; _ } ->
             (match functor_.functor_ with
              | Some { params; _ } ->
                (match
                   List.findi params ~f:(fun _ ((p : Name.t), _) ->
                     String.equal p.txt name)
                 with
                 | Some (i, _) ->
                   Option.value
                     (List.nth arg_params i)
                     ~default:Module_path.Set.empty
                 | None -> Module_path.Set.empty)
              | None -> Module_path.Set.empty)
           | None -> Module_path.Set.empty)
        | _ -> Module_path.Set.empty
      in
      Set.add origins module_.path)
  ;;

  (* [module_], then the aliases its alias's target path [through] crosses. *)
  let add
    ?(views = [])
    ?(params = Module_path.Set.empty)
    t
    module_
    ~rest
    ~through
    =
    t.through
    <- t.through
       @ ((module_, rest)
          :: List.map through ~f:(fun (crossed, after) -> crossed, after @ rest)
         );
    t.views <- t.views @ views;
    t.params
    <- Set.union t.params (Set.union params (instance_param_origins module_))
  ;;
end

let view_of (module_ : module_) (alias : alias) =
  match alias.state with
  | Resolved target ->
    Some { Decl_name.View.path = module_.path; target = target.path }
  | Unresolved | Resolving | Unresolvable _ -> None
;;

(* [path] cut to the module whose path ends before [rest]. *)
let module_prefix (path : Decl_path.t) ~rest : Decl_path.t =
  match path with
  | Path segments | Root segments ->
    with_names
      path
      (List.take segments (List.length segments - List.length rest))
  | Resolved _ | Resolved_module _ -> path
;;

(* Within [functor_]'s body or an instance of it, the innermost such: a path
   reflection gives there names the body's members through the functor
   ([Decl_ref.root_path]), as code there means them. *)
let enclosing_of_functor (viewpoint : t) (functor_ : module_) =
  let rec go (module_ : module_) =
    if phys_equal module_ functor_
    then Some module_
    else (
      match module_.instance with
      | Some { functor_ = f; _ } when phys_equal f functor_ -> Some module_
      | Some _ | None ->
        Option.bind module_.enclosing ~f:(fun enclosing -> go enclosing.module_))
  in
  go viewpoint.module_
;;

(* The member module [name] of [module_], with its declarations generated, and
   aliases followed but sealed ones (views of their targets): a written path's
   [rest] is what follows [name] in it. *)
let rec open_module
  ?(crossed = Crossed.create ())
  ?(functor_ok = false)
  module_
  name
  ~rest
  ~viewpoint
  ~path
  ~loc
  =
  let parent = module_ in
  let%bind.Result module_ =
    open_module_here ~viewer:(viewer_of viewpoint) module_ name ~path ~loc
  in
  let is_functor =
    Option.is_some module_.functor_ || Option.is_some (functor_view module_)
  in
  match
    match path with
    | Root _ when is_functor && not functor_ok ->
      enclosing_of_functor viewpoint module_
    | Root _ | Path _ | Resolved _ | Resolved_module _ -> None
  with
  | Some enclosing -> Ok enclosing
  | None ->
    let%bind.Result () =
      if is_functor && not functor_ok
      then
        Error
          (Typecheck_error.create
             ~loc
             (Functor_as_module (Decl_path.to_string (module_prefix path ~rest))))
      else Ok ()
    in
    if hides
         (seal_views ~through:(Crossed.modules crossed) viewpoint parent name)
         Module
    then
      Error
        (Typecheck_error.create
           ~loc
           (Unbound_module (module_prefix path ~rest)))
    else (
      match module_.alias with
      | None -> Ok module_
      | Some alias ->
        (match is_view module_ && not (seen_as_target module_ ~viewpoint) with
         | true ->
           populate_view module_ alias;
           Crossed.add
             crossed
             module_
             ~rest
             ~through:alias.through
             ~views:
               (Option.to_list (view_of module_ alias) @ alias.through_views)
             ~params:alias.through_params;
           Ok module_
         | false ->
           let%map.Result target =
             alias_target ~viewer:(viewer_of viewpoint) module_ alias
           in
           Crossed.add
             crossed
             module_
             ~rest
             ~through:alias.through
             ~views:alias.through_views
             ~params:alias.through_params;
           target))

and alias_target ?viewer module_ alias =
  match alias.state with
  | Resolved target -> Ok target
  | Unresolvable _ -> Error (unresolvable module_ alias)
  | Resolving ->
    Error
      (Typecheck_error.create
         ~loc:alias.target.loc
         (Module_alias_cycle (Module_path.to_string module_.path)))
  | Unresolved ->
    alias.state <- Resolving;
    let crossed = Crossed.create () in
    let from =
      match viewer with
      | Some viewer -> with_viewer ~viewer alias.from
      | None -> alias.from
    in
    let result =
      find_module ~crossed from alias.target.txt ~loc:alias.target.loc
    in
    alias.through <- crossed.through;
    alias.through_views <- crossed.views;
    alias.through_params <- crossed.params;
    alias.state
    <- (match result with
        | Ok target -> Resolved target
        | Error error -> Unresolvable error);
    Result.map_error result ~f:(fun _ -> unresolvable module_ alias)

and unresolvable module_ alias =
  Typecheck_error.create ~loc:alias.target.loc (Alias_unresolvable module_.path)

(* Declares the types and modules of a sealed alias's signature, as aliases of
   its target's. *)
and populate_view ?viewer module_ alias =
  if not (alias.viewed || Option.is_some (functor_view module_))
  then (
    alias.viewed <- true;
    match alias_target ?viewer module_ alias with
    | Error error ->
      ignore (module_.program.report error : Error_sink.Reported.t)
    | Ok target ->
      Option.iter target.alias ~f:(fun target_alias ->
        if is_view target then populate_view ?viewer target target_alias);
      (* Several seals may describe it: each restricts it from outside, but it
         declares each member once, as the innermost describes it. *)
      let items =
        let declared = ref Item_namespace.Name.Set.empty in
        List.filter
          (Option.value (view_items module_) ~default:[])
          ~f:(fun item ->
            match Stag_syntax.Interface.declared_name item with
            | None -> true
            | Some name when Set.mem !declared name -> false
            | Some name ->
              declared := Set.add !declared name;
              true)
      in
      let resolved name = Decl_path.resolved (member_name target name) in
      let toplevels =
        List.filter_map items ~f:(fun (item : Module_type.Item.t) ->
          let toplevel txt = Some { item with txt } in
          match item.txt with
          | Type ({ kind = Variant _ | Record _; _ } as decl)
            when Hashtbl.mem target.members (Member Type, decl.name.txt) ->
            (* Its own nominal type, as its signature declares it, over the
               view's types: as the target's, checked when the signature is. *)
            toplevel (Toplevel.Type decl)
          | Type decl
            when Hashtbl.mem target.members (Member Type, decl.name.txt) ->
            let loc = decl.name.loc in
            let arg (param : Type_decl.Param.t Located.t) : Type_expr.arg =
              match param.txt with
              | Ty name -> Ty { txt = Var name; loc }
              | Row name -> Row { txt = Var { txt = name; loc }; loc }
              | Mode name -> Mode { txt = Var (Named name); loc }
            in
            let con : Type_expr.t =
              { txt =
                  Con
                    ( { txt = resolved decl.name.txt; loc }
                    , List.map decl.params ~f:arg )
              ; loc
              }
            in
            toplevel
              (Toplevel.Type { decl with kind = Alias con; nonrec_ = false })
          | Module (name, mty) when Hashtbl.mem target.modules (Name name.txt)
            ->
            (* Within an implied view, its signature's modules are views as it
               is. *)
            let mty = Option.some_if (Option.is_some module_.seal) mty in
            toplevel
              (Toplevel.Module_alias
                 ( name
                 , mty
                 , { txt = Resolved_module (child target (Name name.txt))
                   ; loc = name.loc
                   } ))
          | Module_alias
              (name, ({ txt = Resolved_module path; _ } as alias_target))
            when Module_path.is_prefix path ~prefix:module_.path ->
            (* An alias of a module of the signature: of the view's. *)
            toplevel (Toplevel.Module_alias (name, None, alias_target))
          | Module_alias (name, { txt = Resolved_module _; _ })
            when Hashtbl.mem target.modules (Name name.txt) ->
            (* An alias of an external module: route through [target]'s member
               so any seal on [target] still applies. *)
            toplevel
              (Toplevel.Module_alias
                 ( name
                 , None
                 , { txt = Resolved_module (child target (Name name.txt))
                   ; loc = name.loc
                   } ))
          | _ -> None)
      in
      register module_ toplevels ~parent:None ~generated_by:None)

(* Whether the generated root path [path] goes through a [struct] argument's
   hidden module, [M#1]. *)
and names_struct_arg (path : Decl_path.t) =
  match path with
  | Resolved _ | Resolved_module _ | Path _ -> false
  | Root segments ->
    List.exists segments ~f:(function
      | Struct_arg _ -> true
      | Name _ | Apply _ -> false)

(* Whether [arg] is the argument at [position] of an instance of [functor_]: a
   [struct] argument's module is only named as that, so that it shows no more
   than the instance it was written for. *)
and is_struct_arg_of arg ~functor_ ~position =
  Queue.exists arg.program.instances ~f:(fun (instance : module_) ->
    match instance.instance with
    | Some { functor_ = functor'; args; _ } ->
      Module_path.equal functor'.path functor_.path
      &&
        (match List.nth args position with
        | Some arg' -> phys_equal arg' arg
        | None -> false)
    | None -> false)

(* The instance of [functor_], which [functor_path] names, applied to the
   modules the written [arg_paths] name from [t]. *)
and apply_written ?crossed t functor_ ~functor_path arg_paths ~loc =
  let%bind.Result resolved_args =
    List.map arg_paths ~f:(fun arg ->
      let arg_crossed = Crossed.create () in
      let%map.Result module_ = find_module ~crossed:arg_crossed t arg ~loc in
      module_, arg_crossed.params)
    |> Result.all
  in
  let args = List.map resolved_args ~f:fst in
  let arg_params = List.map resolved_args ~f:snd in
  Option.iter crossed ~f:(fun crossed ->
    List.iter arg_params ~f:(Crossed.add_params crossed));
  let functor_name = Decl_path.to_string functor_path in
  let%bind.Result () =
    List.zip_exn arg_paths args
    |> List.mapi ~f:(fun i (arg_path, arg) ->
      if names_struct_arg arg_path
         && not (is_struct_arg_of arg ~functor_ ~position:i)
      then
        Error
          (Typecheck_error.create
             ~loc
             (Struct_argument_named
                { argument = Decl_path.to_string arg_path
                ; functor_ = functor_name
                }))
      else Ok ())
    |> Result.all_unit
  in
  match arity functor_ with
  | None -> Error (Typecheck_error.create ~loc (Not_a_functor functor_name))
  | Some expected when expected <> List.length args ->
    Error
      (Typecheck_error.create
         ~loc
         (Functor_arity
            { functor_ = functor_name; expected; got = List.length args }))
  | Some _ ->
    Ok
      (apply
         ~within:t
         ~loc
         ~arg_params
         functor_
         args
         ~application:
           (Some
              (fun applied ~params ->
                { applied
                ; viewpoint = t
                ; args = arg_paths
                ; loc
                ; functor_name = Module_path.to_string functor_.path
                ; arg_modules = args
                ; params
                ; view_functor = None
                ; cut_only = false
                })))

(* The module the segment [segment] of the written [path] names in [module_]
   from [viewpoint] (as [open_module]), [rest] the segments after it: a member
   module, the instance of a member functor applied to the arguments, or a
   [struct] argument's module. *)
and open_segment
  ?(crossed = Crossed.create ())
  ?functor_ok
  module_
  (segment : Path.Segment.t)
  ~rest
  ~viewpoint
  ~path
  ~loc
  =
  match segment with
  | Name name ->
    open_module ~crossed ?functor_ok module_ name ~rest ~viewpoint ~path ~loc
  | Struct_arg (name, i) ->
    (match Hashtbl.find module_.modules (Struct_arg (name, i)) with
     | Some arg
       when List.is_empty
              (seal_views
                 ~through:(Crossed.modules crossed)
                 viewpoint
                 module_
                 name) ->
       (* No signature declares it, so any seal around it hides it. *)
       Ok arg
     | Some _ | None ->
       Error
         (Typecheck_error.create
            ~loc
            (Unbound_module (module_prefix path ~rest))))
  | Apply (name, args) ->
    (* The instance is seen through its own seals, not those of the path to its
       functor. *)
    Crossed.clear crossed;
    let%bind.Result functor_ =
      open_module ~functor_ok:true module_ name ~rest ~viewpoint ~path ~loc
    in
    let functor_path =
      match module_prefix path ~rest with
      | (Path segments | Root segments) as prefix ->
        with_names
          prefix
          (List.drop_last_exn segments @ [ Path.Segment.Name name ])
      | (Resolved _ | Resolved_module _) as prefix -> prefix
    in
    let%map.Result instance =
      apply_written ~crossed viewpoint functor_ ~functor_path args ~loc
    in
    if is_view instance then Crossed.add crossed instance ~rest ~through:[];
    instance

(* The module [path] names from [t], aliases followed. *)
and find_module
  ?(crossed = Crossed.create ())
  ?(functor_ok = false)
  ?modules_ordered
  (t : t)
  (path : Decl_path.t)
  ~loc
  =
  let viewpoint = t in
  let unbound () = Error (Typecheck_error.create ~loc (Unbound_module path)) in
  let found_at module_path =
    match module_at t module_path with
    | None -> unbound ()
    | Some module_ ->
      (match module_.alias with
       | Some alias
         when is_view module_ && not (seen_as_target module_ ~viewpoint) ->
         populate_view ~viewer:(viewer_of viewpoint) module_ alias;
         Crossed.add
           crossed
           module_
           ~rest:[]
           ~through:alias.through
           ~views:(Option.to_list (view_of module_ alias) @ alias.through_views);
         Ok module_
       | Some alias ->
         let%map.Result target =
           alias_target ~viewer:(viewer_of viewpoint) module_ alias
         in
         Crossed.add
           crossed
           module_
           ~rest:[]
           ~through:alias.through
           ~views:alias.through_views;
         target
       | None -> Ok module_)
  in
  match path with
  | Resolved decl -> found_at (Canonical_name.path decl.name)
  | Resolved_module module_path -> found_at module_path
  | Path _ | Root _ ->
    let rec go module_ segment rest =
      let%bind.Result module_ =
        open_segment
          ~crossed
          ~functor_ok:(functor_ok && List.is_empty rest)
          module_
          segment
          ~rest
          ~viewpoint
          ~path
          ~loc
      in
      members module_ rest
    and members module_ = function
      | [] -> Ok module_
      | (Path.Segment.Struct_arg _ as next) :: rest -> go module_ next rest
      | ((Name name | Apply (name, _)) as next) :: rest ->
        (match%bind.Result lookup_from ~viewpoint module_ (Module, name) with
         | Visible -> go module_ next rest
         | Hidden _ | Absent _ -> unbound ())
    in
    let t, segments = start t path in
    (match segments with
     | [] -> assert false
     | head :: rest ->
       (match%bind.Result find_segment_scope ?modules_ordered t head with
        | { Found.scope = None; _ } -> unbound ()
        | { Found.scope = Some found; _ } -> go found.module_ head rest))

(* The scope the first segment of a written path is found in from [t]. *)
and find_segment_scope ?modules_ordered t (segment : Path.Segment.t) =
  match segment with
  | Name name | Apply (name, _) -> find_scope ?modules_ordered t (Module, name)
  | Struct_arg (name, i) ->
    let rec search (t : t) =
      if Hashtbl.mem t.module_.modules (Struct_arg (name, i))
      then Some t
      else Option.bind t.module_.enclosing ~f:search
    in
    Ok { Found.scope = search t; blocked = None }
;;

let () = follow_alias := alias_target

let () =
  populate
  := fun ?viewer module_ ->
       Option.iter module_.alias ~f:(populate_view ?viewer module_)
;;

(* The declarations a splice generates, which are, or will be, those of the
   module [path] or in it, which is the spliced module if [spliced]. *)
module Generated = struct
  type t =
    { path : Module_path.t
    ; toplevels : Toplevel.t list
    ; spliced : bool
    }

  module Found = struct
    type t =
      | Found of Canonical_name.t
      | Absent (* Its first name is not declared. *)
      | Unbound
      | Through_alias (* Found through an alias, once added. *)
  end

  let rec find toplevels ~path namespace names : Found.t =
    match names with
    | [] -> assert false
    | name :: rest ->
      let member : Member.t =
        match rest with
        | [] -> Member namespace, name
        | _ :: _ -> Module, name
      in
      (match
         List.find toplevels ~f:(fun toplevel ->
           List.exists (members toplevel) ~f:(fun (member', _) ->
             [%compare.equal: Member.t] member member'))
       with
       | None -> Absent
       | Some toplevel ->
         (match rest, toplevel.txt with
          | [], _ -> Found (member_string path name)
          | _ :: _, Module (_, toplevels) ->
            (match
               find
                 toplevels
                 ~path:(Module_path.child path (Name name))
                 namespace
                 rest
             with
             | Found name -> Found name
             | Through_alias -> Through_alias
             | Absent | Unbound -> Unbound)
          | _ :: _, Module_alias _ -> Through_alias
          | _ :: _, _ -> Unbound))
  ;;

  (* [names] from within [module_], if they name [t]'s declarations, so that
     they are found before [t] is added to its module. *)
  let find_from t (module_ : module_) namespace segments : Found.t =
    match t, Path.names segments with
    | None, _ | _, None -> Absent
    | Some t, Some names ->
      if Module_path.equal module_.path t.path
      then find t.toplevels ~path:t.path namespace names
      else (
        match names with
        | head :: (_ :: _ as rest)
          when t.spliced && Module_path.equal (child module_ (Name head)) t.path
          ->
          (match find t.toplevels ~path:t.path namespace rest with
           | Found name -> Found name
           | Through_alias -> Through_alias
           | Absent | Unbound -> Unbound)
        | _ -> Absent)
  ;;
end

(* [name] of [module_] then [rest], from outside it, past [blocked]. Errors of
   names not found are passed through [hint]. *)
(* An instance made empty, as nested too deeply, which is reported. *)
let too_deep (module_ : module_) =
  Option.bind module_.instance ~f:(fun instance -> instance.too_deep)
;;

let rec find_member
  ?generated
  module_
  namespace
  name
  rest
  ~path
  ~written
  ~loc
  ~unbound
  ~blocked
  ~hint
  ~viewpoint
  ~crossed
  =
  match Generated.find_from generated module_ namespace (name :: rest) with
  | Found name -> Ok name
  | Unbound -> Error (Typecheck_error.create ~loc (unbound path))
  | Absent | Through_alias ->
    find_written
      ?generated
      module_
      namespace
      name
      rest
      ~path
      ~written
      ~loc
      ~unbound
      ~blocked
      ~hint
      ~viewpoint
      ~crossed

and find_written
  ?generated
  module_
  namespace
  name
  rest
  ~path
  ~written
  ~loc
  ~unbound
  ~blocked
  ~hint
  ~viewpoint
  ~crossed
  =
  let written_before = written in
  let written = written @ [ name ] in
  let member : Member.t =
    match rest with
    | [] -> Member namespace, Path.Segment.name name
    | _ :: _ -> Module, Path.Segment.name name
  in
  let found =
    match name with
    | Struct_arg (arg, i) ->
      Ok
        (if Hashtbl.mem module_.modules (Struct_arg (arg, i))
         then Lookup.Visible
         else Absent { blocked = None })
    | Name _ | Apply _ -> lookup_from ~viewpoint module_ member
  in
  match%bind.Result found with
  | (Hidden _ | Absent _) when is_view module_ ->
    (* A sealed alias: what its signature does not declare is its target's. *)
    let%bind.Result target =
      alias_target module_ (Option.value_exn module_.alias)
    in
    find_written
      ?generated
      target
      namespace
      name
      rest
      ~path
      ~written:written_before
      ~loc
      ~unbound
      ~blocked
      ~hint
      ~viewpoint
      ~crossed
  | Visible ->
    (match rest, name with
     | [], Name name -> Ok (member_name module_ name)
     | [], (Apply _ | Struct_arg _) ->
       Error (Typecheck_error.create ~loc (unbound path))
     | next :: rest, _ ->
       let%bind.Result module_ =
         open_segment
           ~crossed
           module_
           name
           ~rest:(next :: rest)
           ~viewpoint
           ~path
           ~loc
       in
       find_member
         ?generated
         module_
         namespace
         next
         rest
         ~path
         ~written
         ~loc
         ~unbound
         ~blocked
         ~hint
         ~viewpoint
         ~crossed)
  | (Hidden _ | Absent _) as found ->
    let blocked =
      match found with
      | Absent { blocked = here } -> Option.first_some blocked here
      | Hidden _ | Visible -> blocked
    in
    let kind, loc =
      match rest with
      | [] -> unbound path, loc
      | _ :: _ ->
        ( Typecheck_error.Kind.Unbound_module (with_names path written)
        , prefix_loc loc ~path ~written )
    in
    (match
       Option.first_some
         (after_failed_splice (at_end module_) member)
         (too_deep module_)
     with
     | Some reported -> Error (Typecheck_error.already_reported reported)
     | None ->
       Error
         (hint
            (Typecheck_error.create ~loc (with_note kind ~blocked ~after:None))))
;;

let rec has_path module_ namespace = function
  | [] -> false
  | [ name ] -> Hashtbl.mem module_.members (Member namespace, name)
  | name :: rest ->
    Hashtbl.find module_.modules (Name name)
    |> Option.exists ~f:(fun module_ -> has_path module_ namespace rest)
;;

(* [error] for [head :: rest], found in [found], unless it shadows the prelude's
   [head], which has [rest]. *)
let with_prelude_hint found ~head ~rest namespace (error : Typecheck_error.t) =
  match found.module_.program.outside, Path.names (head :: rest) with
  | Some prelude, Some names when has_path prelude.module_ namespace names ->
    let head = Path.Segment.name head in
    { error with
      kind =
        Shadowed_prelude_module
          { error = error.kind
          ; module_ = head
          ; shadowed_by = (Option.value_exn (own_module found.module_ head)).loc
          }
    }
  | (Some _ | None), _ -> error
;;

module Resolved = struct
  type t =
    | Found of Canonical_name.t
    | Unbound (* Its first name is not found. *)
end

module Type_visibility = struct
  type t =
    | Transparent
    | Abstract
    | Hidden
  [@@deriving sexp_of, compare, equal]
end

(* Whether an enclosing functor instance of [t] has a parameter whose signature
   declares [module_]'s [type_name] as a manifest type (not merely an abstract
   type strengthened to [target.t] by [elaborate_seal]). *)
let param_manifest t (module_ : module_) type_name =
  let target = final module_ in
  let viewer = viewer_of t in
  List.find_map (enclosing_instances t.module_) ~f:(fun (_, inst) ->
    Hashtbl.to_alist inst.params
    |> List.find_map ~f:(fun (param_name, (param : module_)) ->
      let param_target = final param in
      match Module_path.chop_prefix target.path ~prefix:param_target.path with
      | None -> None
      | Some rel_segments ->
        let declared_manifest =
          match own_module inst.functor_ param_name with
          | None -> false
          | Some functor_param ->
            let rec walk_items (items : Module_type.Item.t list) = function
              | [] ->
                List.exists items ~f:(fun (item : Module_type.Item.t) ->
                  match item.txt with
                  | Type ({ kind = Alias _ | Variant _ | Record _; _ } as decl)
                    when String.equal decl.name.txt type_name -> true
                  | _ -> false)
              | Module_path.Segment.Name seg :: rest ->
                List.exists items ~f:(fun (item : Module_type.Item.t) ->
                  match item.txt with
                  | Module (sub, { txt = Sig sub_items; _ })
                    when String.equal sub.txt seg -> walk_items sub_items rest
                  | _ -> false)
              | (Apply _ | Struct_arg _ | Sig_stub _) :: _ -> false
            in
            let functor_items =
              Option.value
                (sealed_items (at_end ~viewer functor_param))
                ~default:[]
            in
            walk_items functor_items rel_segments
        in
        if not declared_manifest
        then None
        else (
          let items =
            Option.value (sealed_items (at_end ~viewer param)) ~default:[]
          in
          let levels =
            levels ~viewer ~sealed:param ~path:param.path param items
          in
          List.find_map levels ~f:(fun level ->
            if phys_equal (final level.described) target
            then
              Option.bind level.items ~f:(fun items ->
                let seal =
                  { Seal.module_ = at_end ~viewer level.scope
                  ; sealed = at_end ~viewer param
                  ; items
                  ; self = level.path
                  ; name = type_name
                  }
                in
                match sig_type seal with
                | Some ({ kind = Alias _ | Variant _ | Record _; _ } as decl) ->
                  Some (seal.module_, decl)
                | Some { kind = Abstract | Splice _ | Malformed _; _ } | None ->
                  None)
            else None))))
;;

(* A type is [Abstract] past a seal whose signature declares it, by every module
   describing its module, only abstract; [Hidden] past a seal that omits it
   completely (so it can't be named past the seal, though values of it may flow
   out through polymorphism); otherwise [Transparent]. *)
let type_visibility
  t
  ({ Canonical_name.module_; name = type_name } as canonical_name :
    Canonical_name.t)
  : Type_visibility.t
  =
  if Module_path.mentions_self module_
  then Transparent
  else (
    match module_.segments with
    | [] -> Transparent
    | _ :: _ ->
      (match module_at t module_ with
       | None ->
         raise_s
           [%message
             "Module_scope.type_visibility: unknown module"
               (canonical_name : Canonical_name.t)]
       | Some module_ ->
         let views = seal_views ~direct:true t module_ type_name in
         if List.is_empty views
         then Transparent
         else if List.exists views ~f:(fun seals ->
                   let declared = List.filter_map seals ~f:sig_type in
                   (not (List.is_empty declared))
                   && List.for_all declared ~f:(fun (decl : Type_decl.t) ->
                     match decl.kind with
                     | Abstract -> true
                     | _ -> false))
         then
           if Option.is_some (param_manifest t module_ type_name)
           then Transparent
           else Abstract
         else if List.exists views ~f:(fun seals ->
                   List.is_empty (List.filter_map seals ~f:sig_type))
         then
           if Option.is_some (param_manifest t module_ type_name)
           then Transparent
           else Hidden
         else Transparent))
;;

let unview_for_viewpoint (viewpoint : t) (name : Canonical_name.t)
  : Canonical_name.t option
  =
  let vp_path = viewpoint.module_.path in
  let rec view_target_for ~seen (m : module_) =
    if (not (is_view m)) || List.exists seen ~f:(phys_equal m)
    then None
    else (
      match m.alias with
      | None -> None
      | Some alias ->
        (match !follow_alias m alias with
         | Ok target ->
           if seen_as_target m ~viewpoint
              || Module_path.is_prefix vp_path ~prefix:target.path
           then Some target.path
           else view_target_for ~seen:(m :: seen) target
         | Error _ -> None))
  in
  let rec step ~seen_paths (path : Module_path.t) =
    if List.mem seen_paths path ~equal:Module_path.equal
    then None
    else (
      let rec scan (prefix : Module_path.t) rest =
        match rest with
        | [] -> None
        | seg :: rest' ->
          let prefix' = Module_path.child prefix seg in
          (match module_at viewpoint prefix' with
           | None -> None
           | Some m ->
             (match view_target_for ~seen:[] m with
              | Some target_path ->
                let rewritten = Module_path.append target_path rest' in
                (match step ~seen_paths:(path :: seen_paths) rewritten with
                 | Some deeper -> Some deeper
                 | None -> Some rewritten)
              | None -> scan prefix' rest'))
      in
      scan { path with segments = [] } path.segments)
  in
  Option.map (step ~seen_paths:[] name.module_) ~f:(fun module_ ->
    Canonical_name.create module_ name.name)
;;

let seen_through_own_seal (viewpoint : t) (cn : Canonical_name.t) =
  let rec go (m : module_) =
    (Option.is_some m.seal
     &&
     match Module_path.chop_prefix cn.module_ ~prefix:m.path with
     | Some suffix ->
       not (List.exists suffix ~f:Module_path.Segment.is_sig_stub)
     | None -> false)
    ||
    match m.enclosing with
    | Some enc -> go enc.module_
    | None -> false
  in
  go viewpoint.module_
;;

(* Past a seal whose signature declares a type manifest, the type is as the
   signature writes it, in the scope of the signature's module: the outermost
   such seal. *)
let sig_manifest t name =
  let { Canonical_name.module_; name = type_name } = name in
  match module_at t module_ with
  | None -> None
  | Some module_ ->
    let views = seal_views ~direct:true t module_ type_name in
    if List.is_empty views
    then None
    else (
      match
        List.find_map views ~f:(fun seals ->
          List.find_map seals ~f:(fun seal ->
            match sig_type seal with
            | Some ({ kind = Alias _ | Variant _ | Record _; _ } as decl) ->
              Some (seal.module_, decl)
            | Some { kind = Abstract | Splice _ | Malformed _; _ } | None ->
              None))
      with
      | Some _ as found -> found
      | None -> param_manifest t module_ type_name)
;;

(* [name], a member of the namespace [namespace]: as the target's, if the module
   declaring it is a strengthened view (its types, constructors and fields are
   its target's). *)
let rec through_strengthened t namespace name =
  match (namespace : Namespace.t) with
  | Value | Module_type -> name
  | Type | Constructor | Field ->
    let { Canonical_name.module_ = path; name = member } = name in
    (match module_at t path with
     | Some module_ when is_strengthened module_ ->
       let target = followed module_ in
       if phys_equal target module_
       then name
       else through_strengthened t namespace (member_name target member)
     | Some _ | None -> name)
;;

(* What [path] refers to in the program from [t], and the innermost include
   looked past to find its first name. *)
let find_path
  ?generated
  ?(crossed = Crossed.create ())
  ?modules_ordered
  t
  namespace
  (path : Decl_path.t)
  ~loc
  ~unbound
  =
  let modules_ordered =
    Option.value
      modules_ordered
      ~default:([%equal: Namespace.t] namespace Module_type)
  in
  let viewpoint = t in
  (* Members a seal hides are unbound, however they are reached. *)
  let sealed_check name ~blocked =
    let through = Crossed.modules crossed in
    let direct = is_direct_path ~path through in
    match sealed_hiding ~direct ~through t name namespace with
    | None ->
      Ok (Resolved.Found (through_strengthened t namespace name), blocked)
    | Some (module_, erroneous) ->
      Error
        (Typecheck_error.create
           ~loc
           (Hidden_by_signature { error = unbound path; module_; erroneous }))
  in
  match path with
  | Resolved_module _ -> Error (Typecheck_error.create ~loc (unbound path))
  | Resolved decl ->
    (* A member of a module the checker named, such as a [struct] argument's. *)
    (match module_at t decl.name.module_ with
     | Some module_
       when Option.is_some
              (Hashtbl.find module_.members (Member namespace, decl.name.name))
       -> sealed_check decl.name ~blocked:None
     | Some _ | None -> Ok (Resolved.Unbound, None))
  | Path _ | Root _ ->
    let t, segments = start t path in
    (match segments with
     | [] -> assert false
     | [ Name name ] ->
       let%bind.Result { scope; blocked } =
         find_scope t (Member namespace, name)
       in
       (match scope with
        | Some scope -> sealed_check (canonical_name scope name) ~blocked
        | None -> Ok (Resolved.Unbound, blocked))
     | [ (Apply _ | Struct_arg _) ] ->
       Error (Typecheck_error.create ~loc (unbound path))
     | head :: member :: rest ->
       (match%bind.Result find_segment_scope ~modules_ordered t head with
        | { scope = None; blocked } -> Ok (Resolved.Unbound, blocked)
        | { scope = Some found; blocked } ->
          crossed.from <- Some found.module_;
          (match
             Generated.find_from generated found.module_ namespace segments
           with
           | Found name -> Ok (Resolved.Found name, blocked)
           | Unbound -> Error (Typecheck_error.create ~loc (unbound path))
           | Absent | Through_alias ->
             let%bind.Result module_ =
               open_segment
                 ~crossed
                 found.module_
                 head
                 ~rest:(member :: rest)
                 ~viewpoint
                 ~path
                 ~loc
             in
             let%bind.Result name =
               find_member
                 ~viewpoint
                 ~crossed
                 ?generated
                 module_
                 namespace
                 member
                 rest
                 ~path
                 ~written:[ head ]
                 ~loc
                 ~unbound
                 ~blocked
                 ~hint:
                   (with_prelude_hint
                      found
                      ~head
                      ~rest:(member :: rest)
                      namespace)
             in
             sealed_check name ~blocked)))
;;

(* The error for [path], whose first name is not found from [t] past [blocked]. *)
let unbound_head t namespace (path : Decl_path.t) ~loc ~unbound ~blocked =
  match path with
  | Resolved _ | Resolved_module _ -> Typecheck_error.create ~loc (unbound path)
  | Path _ | Root _ ->
    let t, segments = start t path in
    let member, kind, loc =
      match segments, namespace with
      | [], _ -> assert false
      | [ name ], _ ->
        ( (Member_kind.Member namespace, Path.Segment.name name)
        , unbound path
        , loc )
      | Name head :: _, Namespace.Value when Prim.is_module head ->
        (Module, head), unbound path, loc
      | head :: _, _ ->
        ( (Module, Path.Segment.name head)
        , Typecheck_error.Kind.Unbound_module (with_names path [ head ])
        , prefix_loc loc ~path ~written:[ head ] )
    in
    (match after_failed_splice t member with
     | Some reported -> Typecheck_error.already_reported reported
     | None ->
       let after =
         match blocked with
         | Some _ -> None
         | None -> generated_after t member
       in
       Typecheck_error.create ~loc (with_note kind ~blocked ~after))
;;

module Peek = struct
  type t =
    | Found of Canonical_name.t
    | Needs_splice
    | Not_found
end

let lookup_unforced (t : t) member =
  match Hashtbl.find t.module_.members member with
  | Some None -> `Visible
  | Some (Some splice) ->
    if is_before splice t.position then `Visible else `Hidden
  | None ->
    if Queue.exists t.module_.includes ~f:(fun splice ->
         may_generate splice member
         && is_before splice t.position
         &&
         match splice.state with
         | Pending | Forcing -> true
         | Done _ | Failed _ -> false)
    then `Needs_splice
    else `Absent
;;

let find_scope_unforced t member =
  let rec search (t : t) =
    if Option.exists t.hidden ~f:([%compare.equal: Member.t] member)
    then outward t
    else (
      match lookup_unforced t member with
      | `Visible -> `Found t
      | `Needs_splice -> `Needs_splice
      | (`Hidden | `Absent) when is_instance_param_member t member -> `Found t
      | `Hidden | `Absent -> outward t)
  and outward (t : t) =
    match t.module_.enclosing with
    | Some t -> search t
    | None -> `Not_found
  in
  search t
;;

let open_module_unforced (module_ : module_) name =
  let module_ = Option.value_exn (own_module module_ name) in
  match module_.splice with
  | None -> `Ok module_
  | Some splice ->
    (match splice.state with
     | Done _ -> `Ok module_
     | Pending | Forcing -> `Needs_splice
     | Failed _ -> `Not_found)
;;

let rec find_member_unforced (module_ : module_) namespace names =
  let scope = at_end module_ in
  match names with
  | [] -> assert false
  | [ name ] ->
    (match lookup_unforced scope (Member namespace, name) with
     | `Visible -> Peek.Found (canonical_name scope name)
     | `Needs_splice -> Needs_splice
     | `Hidden | `Absent -> Not_found)
  | head :: rest ->
    (match lookup_unforced scope (Module, head) with
     | `Visible ->
       (match open_module_unforced module_ head with
        | `Ok sub -> find_member_unforced sub namespace rest
        | `Needs_splice -> Needs_splice
        | `Not_found -> Not_found)
     | `Needs_splice -> Needs_splice
     | `Hidden | `Absent -> Not_found)
;;

let peek t namespace (path : Decl_path.t) : Peek.t =
  match path with
  | Resolved decl -> Found decl.name
  | Resolved_module _ -> Not_found
  | Path _ | Root _ ->
    let t, segments = start t path in
    (* Applications are not made unforced. *)
    (match Option.value (Path.names segments) ~default:[] with
     | [] -> Not_found
     | [ name ] ->
       (match find_scope_unforced t (Member namespace, name) with
        | `Found scope -> Found (canonical_name scope name)
        | `Needs_splice -> Needs_splice
        | `Not_found -> Not_found)
     | head :: rest ->
       (match find_scope_unforced t (Module, head) with
        | `Found scope ->
          (match open_module_unforced scope.module_ head with
           | `Ok module_ -> find_member_unforced module_ namespace rest
           | `Needs_splice -> Needs_splice
           | `Not_found -> Not_found)
        | `Needs_splice -> Needs_splice
        | `Not_found -> Not_found))
;;

let find_ordered ?modules_ordered t namespace path ~loc ~unbound =
  match%bind.Result
    find_path ?modules_ordered t namespace path ~loc ~unbound
  with
  | Found name, None -> Ok name
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked ->
    Error (unbound_head t namespace path ~loc ~unbound ~blocked)
;;

let find t namespace path ~loc ~unbound =
  find_ordered t namespace path ~loc ~unbound
;;

let all_paths_resolved t decl =
  let resolved = ref true in
  ignore
    (map_decl_paths decl ~f:(fun path ->
       (match path.txt with
        | Resolved decl ->
          if Option.is_none (module_at t decl.name.module_)
          then resolved := false
        | Resolved_module path ->
          if Option.is_none (module_at t path) then resolved := false
        | Path _ | Root _ -> resolved := false);
       path)
     : Type_decl.t);
  !resolved
;;

let named_sig scope (path : Decl_path.t) ~loc =
  let%bind.Result name =
    find scope Module_type path ~loc ~unbound:(fun path ->
      Typecheck_error.Kind.Unbound_module_type path)
  in
  let is_hidden_or_later =
    (match scope.hidden with
     | Some (Member Module_type, hidden_name) ->
       Canonical_name.equal
         name
         (Canonical_name.create scope.module_.path hidden_name)
     | _ -> false)
    || (Module_path.equal name.module_ scope.module_.path
        && declared_later ~modules:false scope (Member Module_type, name.name))
  in
  if is_hidden_or_later
  then Error (Typecheck_error.create ~loc (Unbound_module_type path))
  else (
    let { Canonical_name.module_; name = mty_name } = name in
    match
      Option.bind (module_at scope module_) ~f:(fun module_ ->
        Hashtbl.find module_.module_types mty_name)
    with
    | Some (mty, scope) -> Ok (name, mty, scope)
    | None -> Error (Typecheck_error.create ~loc (Unbound_module_type path)))
;;

exception Unresolved_sig_path

let invalid_constraint ~loc message =
  Typecheck_error.create ~loc (Invalid_constraint message)
;;

(* What an alias a signature declares names. *)
module Sig_alias = struct
  type t =
    | Declared of Module_path.t
    (* The canonical path of a module a signature declares. *)
    | Module of module_

  let canonical = function
    | Declared path -> path
    | Module module_ -> module_.path
  ;;
end

(* The names of the types and modules of enclosing signatures, by the canonical
   names of the types and modules they describe. *)
module Outer = struct
  type self_module =
    { path : Module_path.t
    ; types : String.Set.t
    ; modules : String.Set.t
    ; aliases : Sig_alias.t String.Map.t
    }

  type t =
    { types : Canonical_name.t String.Map.t
    ; modules : Module_path.t String.Map.t
    ; aliases : Sig_alias.t String.Map.t
    ; selves : self_module String.Map.t
    ; module_types : module_type String.Map.t
    ; module_items : Module_type.Item.t list Lazy.t Module_path.Map.t
    (* Those declared before, by enclosing signatures, by their names. *)
    }

  (* As written, and what is visible to it. *)
  and module_type =
    { mty : Module_type.t
    ; outer : t
    }

  let empty =
    { types = String.Map.empty
    ; modules = String.Map.empty
    ; aliases = String.Map.empty
    ; selves = String.Map.empty
    ; module_types = String.Map.empty
    ; module_items = Module_path.Map.empty
    }
  ;;

  (* A module or alias shadows the other of the same name. *)
  let add_module t name canonical =
    { t with
      modules = Map.set t.modules ~key:name ~data:canonical
    ; aliases = Map.remove t.aliases name
    ; selves = Map.remove t.selves name
    }
  ;;

  let add_alias t name alias =
    { t with
      aliases = Map.set t.aliases ~key:name ~data:alias
    ; modules = Map.remove t.modules name
    ; selves = Map.remove t.selves name
    }
  ;;

  let rec add_module_items t path (items : Module_type.Item.t list) =
    let t =
      { t with
        module_items =
          Map.set t.module_items ~key:path ~data:(Lazy.from_val items)
      }
    in
    List.fold items ~init:t ~f:(fun t (item : Module_type.Item.t) ->
      match item.txt with
      | Module (sub, { txt = Sig sub_items; _ }) ->
        add_module_items t (Module_path.child path (Name sub.txt)) sub_items
      | _ -> t)
  ;;

  let add_lazy_module_items t path items =
    { t with module_items = Map.set t.module_items ~key:path ~data:items }
  ;;

  let add_param t ~name ~self ~items =
    add_module_items (add_module t name self) self items
  ;;

  module Module_items = struct
    type t =
      | Items of Module_path.t * Module_type.Item.t list
      | Alias of Module_path.t * Module_path.segment list
      | Missing_in_items
      | Not_in_outer
  end

  let find_module_items t path : Module_items.t =
    let rec find ~seen ~from_alias path : Module_items.t =
      if Set.mem seen path
      then (
        match from_alias with
        | Some _ -> Missing_in_items
        | None -> Not_in_outer)
      else (
        let seen = Set.add seen path in
        let rec walk_items (items : Module_type.Item.t list) segments
          : Module_items.t
          =
          match segments with
          | [] -> Items (path, items)
          | Module_path.Segment.Name name :: rest ->
            (match
               List.find_map items ~f:(fun (item : Module_type.Item.t) ->
                 match item.txt with
                 | Module (sub, { txt = Sig sub_items; _ })
                   when String.equal sub.txt name ->
                   Some (walk_items sub_items rest)
                 | Module_alias (sub, { txt = Resolved_module target; _ })
                   when String.equal sub.txt name ->
                   Some
                     (find
                        ~seen
                        ~from_alias:(Some (target, rest))
                        (Module_path.append target rest))
                 | _ -> None)
             with
             | Some res -> res
             | None -> Missing_in_items)
          | (Apply _ | Struct_arg _ | Sig_stub _) :: _ -> Missing_in_items
        in
        match Map.find t.module_items path with
        | Some items -> Items (path, Lazy.force items)
        | None ->
          let rec climb prefix suffix : Module_items.t =
            match Module_path.split_last prefix with
            | None ->
              (match from_alias with
               | Some (base, rest) -> Alias (base, rest)
               | None -> Not_in_outer)
            | Some (parent, seg) ->
              let suffix = seg :: suffix in
              (match Map.find t.module_items parent with
               | Some items -> walk_items (Lazy.force items) suffix
               | None -> climb parent suffix)
          in
          climb path [])
    in
    find ~seen:Module_path.Set.empty ~from_alias:None path
  ;;

  let add_self t name self_module =
    { t with selves = Map.set t.selves ~key:name ~data:self_module }
  ;;

  (* The canonical name of the module or alias [name]. *)
  let module_canonical t name =
    match Map.find t.modules name with
    | Some _ as canonical -> canonical
    | None -> Option.map (Map.find t.aliases name) ~f:Sig_alias.canonical
  ;;
end

(* Resolves [base] (a resolved module path) and then [rest] within it from
   [scope], following transparent aliases, keeping sealed views, and respecting
   visibility for [rest]. *)
let resolve_real_module
  scope
  (base : Module_path.t)
  (rest : Module_path.segment list)
  ~loc
  =
  let viewer = viewer_of scope in
  let follow (module_ : module_) =
    populate_param ~viewer module_;
    Option.iter module_.splice ~f:(fun splice ->
      match splice.state with
      | Pending ->
        (match force splice with
         | Forced | Failed _ | Uses_unfinished -> ())
      | Forcing | Done _ | Failed _ -> ());
    match module_.alias with
    | None -> Some module_
    | Some alias
      when is_view module_ && not (seen_as_target module_ ~viewpoint:scope) ->
      populate_view ~viewer module_ alias;
      Some module_
    | Some alias ->
      Option.map
        (Result.ok (alias_target ~viewer module_ alias))
        ~f:(fun m ->
          populate_param ~viewer m;
          m)
  in
  let step_base module_ segment =
    match follow module_ with
    | None -> None
    | Some module_ ->
      (match find_sub ~viewer module_ segment, segment with
       | Some sub, _ -> follow sub
       | None, (Name _ | Struct_arg _ | Sig_stub _) -> None
       | None, Apply (base_name, args) ->
         (match
            ( Option.map (find_sub ~viewer module_ base_name) ~f:(fun base ->
                match functor_view base with
                | Some _ -> base
                | None -> followed ~viewer base)
            , List.map args ~f:(fun arg ->
                Option.map (module_at ~viewer scope arg) ~f:(fun arg ->
                  let arg = instance_arg ~viewer arg in
                  if is_view arg then arg else followed ~viewer arg))
              |> Option.all )
          with
          | Some functor_, Some args
            when [%equal: int option] (arity functor_) (Some (List.length args))
            -> Some (apply ~within:scope ~loc functor_ args ~application:None)
          | _ -> None))
  in
  let%bind.Option root = root_of scope base in
  let%bind.Option base_segments =
    Module_path.chop_prefix base ~prefix:root.path
  in
  let%bind.Option base_module =
    List.fold_until
      base_segments
      ~init:root
      ~f:(fun m seg ->
        match step_base m seg with
        | Some m -> Continue m
        | None -> Stop None)
      ~finish:follow
  in
  let crossed = Crossed.create () in
  let path = Decl_path.Resolved_module base_module.path in
  let rec walk_rest module_ = function
    | [] -> Some module_
    | Module_path.Segment.Name name :: more ->
      (match lookup_from ~viewpoint:scope module_ (Module, name) with
       | Ok Visible ->
         (match
            open_module
              ~crossed
              module_
              name
              ~rest:
                (List.filter_map more ~f:(function
                  | Module_path.Segment.Name n -> Some (Path.Segment.Name n)
                  | Apply _ | Struct_arg _ | Sig_stub _ -> None))
              ~viewpoint:scope
              ~path
              ~loc
          with
          | Ok sub -> walk_rest sub more
          | Error _ -> None)
       | Ok (Hidden _ | Absent _) | Error _ -> None)
    | (Apply _ | Struct_arg _ | Sig_stub _) :: _ -> None
  in
  walk_rest base_module rest
;;

(* The declaration and location of type [name] in a concrete or sealed [m], as
   seen from [scope]. *)
let type_in_real_module scope (m : module_) name =
  let viewer = viewer_of scope in
  let find_in_seal (seal : Seal.t) =
    List.find_map seal.items ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Type d when String.equal d.name.txt name -> Some (d, item.loc)
      | _ -> None)
  in
  let rec from_module ~seen (m : module_) =
    if Set.mem seen m.path
    then None
    else (
      let seen = Set.add seen m.path in
      populate_param ~viewer m;
      let views = seal_views scope m "" in
      if List.exists views ~f:List.is_empty
      then None
      else (
        match views, m.alias with
        | _ :: _, _ ->
          let found_per_seal =
            List.map views ~f:(fun seals -> List.find_map seals ~f:find_in_seal)
          in
          if List.for_all found_per_seal ~f:Option.is_some
          then List.hd_exn found_per_seal
          else None
        | [], Some alias ->
          (match alias_target ~viewer m alias with
           | Ok target -> from_module ~seen target
           | Error _ -> None)
        | [], None ->
          (match lookup_from ~viewpoint:scope m (Member Type, name) with
           | Ok Visible ->
             List.find_map (declarations_of m.entries) ~f:(fun toplevel ->
               let toplevel, _ = Toplevel.unattributed toplevel in
               match toplevel.txt with
               | Type d when String.equal d.name.txt name ->
                 Some (d, toplevel.loc)
               | _ -> None)
           | Ok (Hidden _ | Absent _) | Error _ -> None)))
  in
  from_module ~seen:Module_path.Set.empty m
;;

(* [mty]'s items, written at [scope], describing the module [self]: without
   includes, nested signatures elaborated, and type paths [Resolved] but for
   those starting with the name of a type (alone) or module declared alongside,
   which name the described module's. *)
(* [item], included at [loc], located there unless it is already within it (as
   an item a [with] constraint there replaces). *)
let included_at (item : Module_type.Item.t) ~(loc : Loc.t) : Module_type.Item.t =
  let within (inner : Loc.t) =
    Loc.File.equal inner.file loc.file
    && inner.start.#offset >= loc.start.#offset
    && inner.stop.#offset <= loc.stop.#offset
  in
  if within item.loc
  then item
  else (
    let name (name : Name.t) = { name with loc } in
    let txt : Module_type.Item.desc =
      match item.txt with
      | Type decl -> Type { decl with name = name decl.name }
      | Val { name = n; mut_; ty } -> Val { name = name n; mut_; ty }
      | Exception (n, tys) -> Exception (name n, tys)
      | Module (n, mty) -> Module (name n, mty)
      | Module_alias (n, target) -> Module_alias (name n, target)
      | Module_type (n, mty) -> Module_type (name n, mty)
      | Include mty -> Include mty
    in
    { txt; loc })
;;

let work = Work.create "typecheck.module_types"

exception Module_type_cycle of Canonical_name.t

let drop_all ~elab ~self =
  Elab.note_dropped elab [ { Dropped.self; item = None } ];
  []
;;

(* [f ()], expanding the module type [name]: [None] if it is defined in terms of
   itself and this is the outermost expansion, which reports it. *)
let expanding_named ~(owner : program) name ~loc ~report f =
  let outermost = Hash_set.is_empty owner.expanding in
  Hash_set.add owner.expanding name;
  match
    Exn.protect ~f ~finally:(fun () -> Hash_set.remove owner.expanding name)
  with
  | result -> Some result
  | exception Module_type_cycle name when outermost ->
    report
      (Typecheck_error.create
         ~loc
         (Module_type_cycle (Canonical_name.to_string_hum name)));
    None
;;

(* Why an alias of a signature names nothing. *)
module Local_alias_error = struct
  type t =
    | Error of Typecheck_error.t (* Reported by its item. *)
    | Of_other_alias
  (* Through an alias that names nothing, whose item reports why: the alias its
     target goes through, or the one a cycle is met again at. *)
end

(* [owner] is the program the elaboration is for, whose [expansions] those it
   makes are, even of module types of the prelude, which other programs share. *)
let rec elaborate_sig
  ?(elab = Elab.empty)
  ?(is_module = false)
  ?(param_names = String.Set.empty)
  (mty : Module_type.t)
  scope
  ~(owner : program)
  ~self
  ~(outer : Outer.t)
  ~report
  =
  match mty.txt with
  | Sig items ->
    elaborate_items
      ~elab
      ~is_module
      ~param_names
      items
      scope
      ~owner
      ~self
      ~outer
      ~report
  | Path path ->
    (match
       (elaborate_path
          ~elab
          path
          scope
          ~owner
          ~self
          ~outer
          ~loc:mty.loc
          ~report)
         .txt
     with
     | Sig items -> check_param_collisions ~param_names items ~report
     | Functor _ | Path _ | With _ -> not_a_signature ~elab mty ~self ~report)
  | With (inner, constraint_) ->
    let items =
      elaborate_sig
        ~elab
        ~is_module
        ~param_names
        inner
        scope
        ~owner
        ~self
        ~outer
        ~report
    in
    constrain items constraint_ scope ~owner ~outer ~report ~loc:mty.loc
  | Functor _ -> not_a_signature ~elab mty ~self ~report

and check_param_collisions ~param_names items ~report =
  if Set.is_empty param_names
  then items
  else
    List.filter items ~f:(fun (item : Module_type.Item.t) ->
      match Stag_syntax.Interface.declared_name item with
      | Some ((Module, name) as declared) when Set.mem param_names name ->
        report
          (Typecheck_error.create
             ~loc:item.loc
             (Duplicate_signature_item declared));
        false
      | Some _ | None -> true)

and not_a_signature ~elab (mty : Module_type.t) ~self ~report =
  report
    (Typecheck_error.create
       ~loc:mty.loc
       (Invalid_constraint "A functor type is not a signature"));
  drop_all ~elab ~self

(* The module type [path] names, elaborated as [elaborate_mty] through the
   module types it is defined as: their definitions' errors are reported where
   they are checked, so only those of naming them are here. *)
and elaborate_path
  ~elab
  (path : Decl_path.t)
  scope
  ~(owner : program)
  ~self
  ~(outer : Outer.t)
  ~loc
  ~report
  : Module_type.t
  =
  let dropped () =
    { Located.txt = Module_type.Sig (drop_all ~elab ~self); loc }
  in
  match path with
  | Path [ Name name ] when Map.mem outer.module_types name ->
    let { Outer.mty; outer } = Map.find_exn outer.module_types name in
    elaborate_mty
      ~elab
      ~is_module:false
      mty
      scope
      ~owner
      ~self
      ~outer
      ~report:(Typecheck_error.explained_by Signature_check)
  | path ->
    let in_outer =
      match path with
      | Path segments -> outer_module_type scope segments ~outer ~loc
      | Root _ | Resolved _ | Resolved_module _ -> None
    in
    (match in_outer with
     | Some mty -> mty
     | None ->
       (match named_sig scope path ~loc with
        | Error error ->
          report error;
          dropped ()
        | Ok (name, mty, at) ->
          Elab.note_named elab name;
          if Hash_set.mem owner.expanding name
          then raise (Module_type_cycle name);
          let expansions = owner.expansions in
          (match Hashtbl.find expansions { name; self } with
           | Some (mty, dropped) ->
             Elab.note_dropped elab dropped;
             mty
           | None ->
             (match
                expanding_named ~owner name ~loc ~report (fun () ->
                  Elab.collecting_dropped elab (fun elab ->
                    elaborate_mty
                      ~elab
                      ~is_module:false
                      mty
                      at
                      ~owner
                      ~self
                      ~outer:Outer.empty
                      ~report:(Typecheck_error.explained_by Signature_check)))
              with
              | Some (mty, dropped) ->
                Hashtbl.set expansions ~key:{ name; self } ~data:(mty, dropped);
                Elab.note_dropped elab dropped;
                mty
              | None -> dropped ()))))

(* The module type [segments] names in a module of an enclosing signature, as
   [sig_alias] resolves its module: of that signature's items, already
   elaborated with them. *)
and outer_module_type scope segments ~outer ~loc =
  match List.rev segments with
  | (Name name : Path.Segment.t) :: (_ :: _ as rev_module) ->
    (match
       sig_alias
         scope
         (Located.create ~loc (Decl_path.Path (List.rev rev_module)))
         ~outer
     with
     | Ok (Declared path) ->
       (match Outer.find_module_items outer path with
        | Items (_, items) ->
          List.find_map items ~f:(fun (item : Module_type.Item.t) ->
            match item.txt with
            | Module_type (name', mty) when String.equal name'.txt name ->
              Some mty
            | _ -> None)
        | Alias _ | Missing_in_items | Not_in_outer -> None)
     | Ok (Module _) | Error _ -> None)
  | _ -> None

(* [mty] elaborated as [elaborate_sig]'s items, or a functor type, whose
   parameters' signatures are elaborated describing modules of [self], and its
   result describing [self], where the parameters name those modules. *)
and elaborate_mty
  ?(elab = Elab.empty)
  ?(is_module = false)
  ?functor_name
  ?(param_names = String.Set.empty)
  (mty : Module_type.t)
  scope
  ~owner
  ~self
  ~(outer : Outer.t)
  ~report
  : Module_type.t
  =
  match mty.txt with
  | Functor ((name, param), result) ->
    if Set.mem param_names name.txt
    then
      report
        (Typecheck_error.create
           ~loc:name.loc
           (Duplicate_signature_item (Module, name.txt)));
    let param_self = Module_path.child self (Name name.txt) in
    let param_items =
      elaborate_sig ~elab param scope ~owner ~self:param_self ~outer ~report
    in
    let param = { param with txt = Module_type.Sig param_items } in
    let outer =
      Outer.add_param outer ~name:name.txt ~self:param_self ~items:param_items
    in
    let outer =
      match functor_name, result.txt with
      | Some fname, Functor _ -> outer
      | Some fname, (Sig _ | Path _ | With _) ->
        if String.equal fname name.txt
        then outer
        else Outer.add_module outer fname self
      | None, _ -> outer
    in
    let param_names = Set.add param_names name.txt in
    { mty with
      txt =
        Functor
          ( (name, param)
          , elaborate_mty
              ~elab
              ~is_module
              ?functor_name:
                (match functor_name with
                 | Some fname when String.equal fname name.txt -> None
                 | other -> other)
              ~param_names
              result
              scope
              ~owner
              ~self
              ~outer
              ~report )
    }
  | Path path ->
    let mty =
      elaborate_path ~elab path scope ~owner ~self ~outer ~loc:mty.loc ~report
    in
    if Set.is_empty param_names
    then mty
    else (
      let rec check_mty param_names (mty : Module_type.t) : Module_type.t =
        match mty.txt with
        | Sig items ->
          { mty with
            txt = Sig (check_param_collisions ~param_names items ~report)
          }
        | Functor ((name, param), result) ->
          if Set.mem param_names name.txt
          then
            report
              (Typecheck_error.create
                 ~loc:name.loc
                 (Duplicate_signature_item (Module, name.txt)));
          { mty with
            txt =
              Functor
                ((name, param), check_mty (Set.add param_names name.txt) result)
          }
        | Path _ | With _ -> mty
      in
      check_mty param_names mty)
  | Sig _ | With _ ->
    { mty with
      txt =
        Module_type.Sig
          (elaborate_sig
             ~elab
             ~is_module
             ~param_names
             mty
             scope
             ~owner
             ~self
             ~outer
             ~report)
    }

and elaborate_items
  ~elab
  ?(is_module = false)
  ?(param_names = String.Set.empty)
  items
  scope
  ~owner
  ~self
  ~outer
  ~report
  =
  Work.incr work;
  let declared =
    ref
      (Set.fold
         param_names
         ~init:Item_namespace.Name.Set.empty
         ~f:(fun acc name -> Set.add acc (Module, name)))
  in
  (* A later item declaring a name again is an error, at it (or its [include]),
     and dropped; but for a [val], which, as in OCaml, replaces the earlier. *)
  (* A type whose parameters or members' modalities are invalid is reported
     here, as a module type is elaborated only where used, and kept, malformed,
     so that the items after it don't see another of its name. *)
  let checked (item : Module_type.Item.t) : Module_type.Item.t =
    match item.txt with
    | Type { kind = Malformed _; _ } -> item
    | Type decl ->
      (match
         Type_decl_check.error
           ~type_name:
             (Canonical_name.to_string (member_string self decl.name.txt))
           decl
       with
       | Some error ->
         report error;
         { item with txt = Type { decl with kind = Malformed decl.kind } }
       | None -> item)
    | _ -> item
  in
  let first ~(loc : Loc.t) (item : Module_type.Item.t) =
    match Stag_syntax.Interface.declared_name item with
    | None | Some (Value, _) -> true
    | Some name when Set.mem !declared name ->
      report (Typecheck_error.create ~loc (Duplicate_signature_item name));
      false
    | Some name ->
      declared := Set.add !declared name;
      true
  in
  (* What the items before see: as in OCaml, a signature's module types and
     includes see the items before them. *)
  let before = ref outer in
  let saw (item : Module_type.Item.t) =
    let outer = !before in
    before
    := match item.txt with
       | Type decl ->
         { outer with
           types =
             Map.set
               outer.types
               ~key:decl.name.txt
               ~data:(member_string self decl.name.txt)
         }
       | Module (name, mty) ->
         let path = Module_path.child self (Name name.txt) in
         let outer' = Outer.add_module outer name.txt path in
         Outer.add_lazy_module_items
           outer'
           path
           (lazy
             (match
                fst
                  (Elab.collecting_dropped elab (fun elab ->
                     elaborate_mty
                       ~elab
                       mty
                       scope
                       ~owner
                       ~self:path
                       ~outer
                       ~report:(Typecheck_error.explained_by Signature_check)))
              with
              | { txt = Sig items; _ } -> items
              | { txt = Functor _ | Path _ | With _; _ } -> []))
       | Module_alias (name, target) ->
         (match sig_alias scope target ~outer with
          | Ok alias -> Outer.add_alias outer name.txt alias
          | Error _ ->
            { outer with
              modules = Map.remove outer.modules name.txt
            ; aliases = Map.remove outer.aliases name.txt
            ; selves = Map.remove outer.selves name.txt
            })
       | Module_type (name, mty) ->
         { outer with
           module_types =
             Map.set outer.module_types ~key:name.txt ~data:{ Outer.mty; outer }
         }
       | Val _ | Exception _ | Include _ -> outer
  in
  let items =
    List.concat_map items ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Include mty ->
        List.filter_map
          (elaborate_sig ~elab mty scope ~owner ~self ~outer:!before ~report)
          ~f:(fun included ->
            let included = checked (included_at included ~loc:item.loc) in
            saw included;
            Option.some_if (first ~loc:item.loc included) (`Elaborated included))
      | _ ->
        let item = checked item in
        saw item;
        Option.to_list
          (Option.some_if (first ~loc:item.loc item) (`Written item)))
  in
  let items =
    let val_name (`Elaborated item | `Written item) =
      match (item : Module_type.Item.t).txt with
      | Val { name; _ } -> Some name.txt
      | _ -> None
    in
    let later = String.Hash_set.create () in
    List.rev items
    |> List.filter ~f:(fun item ->
      match val_name item with
      | None -> true
      | Some name ->
        (match Hash_set.strict_add later name with
         | Ok -> true
         | Duplicate -> false))
    |> List.rev
  in
  let names f =
    List.filter_map items ~f:(fun (`Elaborated item | `Written item) ->
      f (item : Module_type.Item.t).txt)
  in
  let types =
    names (function
      | Type decl -> Some decl.name.txt
      | _ -> None)
  in
  let modules =
    names (function
      | Module (name, _) -> Some name.txt
      | _ -> None)
  in
  let aliases =
    names (function
      | Module_alias (name, target) -> Some (name.txt, target)
      | _ -> None)
  in
  let is_module_item name = List.mem modules name ~equal:String.equal in
  let is_alias name = List.Assoc.mem aliases name ~equal:String.equal in
  (* What the signature's aliases name: their errors are reported by the first
     alias they are met through, a cycle's by the alias it is met again at. *)
  let alias_results = String.Table.create () in
  let cyclic = String.Hash_set.create () in
  let rec local_alias name =
    match Hashtbl.find alias_results name with
    | Some (Some result) -> result
    | Some None ->
      Hash_set.add cyclic name;
      Error Local_alias_error.Of_other_alias
    | None ->
      Hashtbl.set alias_results ~key:name ~data:None;
      let target = List.Assoc.find_exn aliases name ~equal:String.equal in
      let result : (_, Local_alias_error.t) Result.t =
        match local_target target with
        | _ when Hash_set.mem cyclic name ->
          Error
            (Error
               (Typecheck_error.create
                  ~loc:target.loc
                  (Module_alias_cycle
                     (Module_path.to_string
                        (Module_path.child self (Name name))))))
        | result -> result
      in
      Hashtbl.set alias_results ~key:name ~data:(Some result);
      result
  and local_target (target : Decl_path.t Located.t) =
    let local names : (Sig_alias.t, Local_alias_error.t) Result.t option =
      match names with
      | first :: _ when is_module_item first ->
        Some (Ok (Declared (Module_path.append self (names_segments names))))
      | first :: more when is_alias first ->
        Some
          (match local_alias first with
           | Ok alias ->
             sig_alias_member scope alias more ~loc:target.loc
             |> Result.map_error ~f:(fun error -> Local_alias_error.Error error)
           | Error _ -> Error Of_other_alias)
      | _ -> None
    in
    let found =
      match target.txt with
      | Path segments -> Option.bind (Path.names segments) ~f:local
      | Resolved_module path ->
        Option.bind
          (Module_path.chop_prefix path ~prefix:self)
          ~f:(fun segments ->
            Option.bind (segment_names segments) ~f:(function
              | [] -> None
              | names -> local names))
      | Root _ | Resolved _ -> None
    in
    match found with
    | Some result -> result
    | None ->
      sig_alias scope target ~outer
      |> Result.map_error ~f:(fun error -> Local_alias_error.Error error)
  in
  let local_path path =
    (not (Module_path.equal path self))
    && Module_path.is_prefix path ~prefix:self
  in
  let sibling name =
    if is_module_item name
    then Some (Module_path.child self (Name name))
    else if is_alias name
    then (
      match local_alias name with
      | Ok alias -> Some (Sig_alias.canonical alias)
      | Error _ -> raise Unresolved_sig_path)
    else Outer.module_canonical outer name
  in
  let self_name =
    if is_module
    then
      Option.bind (Module_path.split_last self) ~f:(function
        | _, Module_path.Segment.Name name -> Some name
        | _, (Apply _ | Struct_arg _ | Sig_stub _) -> None)
    else None
  in
  let resolve (path : Decl_path.t Located.t) =
    match path.txt with
    | Path segments ->
      (match segments with
       | [ Name name ] when List.mem types name ~equal:String.equal -> path
       | Name name :: _ :: _ when is_module_item name -> path
       | Name name :: (_ :: _ as rest) when is_alias name ->
         (match local_alias name with
          | Error _ -> raise Unresolved_sig_path
          | Ok (Declared declared) when local_path declared -> path
          | Ok alias -> through_alias scope alias rest path ~report)
       | Name name :: (_ :: _ as rest)
         when Option.equal String.equal self_name (Some name) ->
         (match rest with
          | [ Name ty ] when List.mem types ty ~equal:String.equal ->
            { path with
              txt = Decl_path.resolved (Canonical_name.create self ty)
            }
          | Name sub :: (_ :: _ as more) when is_module_item sub ->
            (match Path.names more with
             | Some more_names ->
               { path with
                 txt =
                   Resolved
                     (Decl_name.of_canonical
                        (Option.value_exn
                           (Canonical_name.of_path
                              (Module_path.append
                                 self
                                 (names_segments (sub :: more_names))))))
               }
             | None -> resolve_outer scope path ~outer ~sibling ~report)
          | Name sub :: (_ :: _ as more) when is_alias sub ->
            (match local_alias sub with
             | Error _ -> raise Unresolved_sig_path
             | Ok alias -> through_alias scope alias more path ~report)
          | _ -> resolve_outer scope path ~outer ~sibling ~report)
       | _ -> resolve_outer scope path ~outer ~sibling ~report)
    | Root _ | Resolved _ | Resolved_module _ ->
      resolve_outer scope path ~outer ~sibling ~report
  in
  let add_alias outer name =
    match local_alias name with
    | Ok alias -> Outer.add_alias outer name alias
    | Error _ ->
      { outer with
        modules = Map.remove outer.modules name
      ; aliases = Map.remove outer.aliases name
      ; selves = Map.remove outer.selves name
      }
  in
  let module_types = ref outer.module_types in
  (* What a nested signature sees: the whole signature's types, and, as in
     OCaml, only the modules and aliases before it. *)
  let self_record =
    ref
      { Outer.path = self
      ; types = String.Set.of_list types
      ; modules = String.Set.empty
      ; aliases = String.Map.empty
      }
  in
  let ordered =
    let base =
      { outer with
        types =
          List.fold types ~init:outer.types ~f:(fun map name ->
            Map.set map ~key:name ~data:(member_string self name))
      }
    in
    ref
      (match self_name with
       | Some name -> Outer.add_self base name !self_record
       | None -> base)
  in
  let nested ~is_module ?functor_name name mty ~(sees : Outer.t) =
    elaborate_mty
      ~elab
      ~is_module
      ?functor_name
      mty
      scope
      ~owner
      ~self:(Module_path.child self (Name name))
      ~outer:{ sees with module_types = !module_types }
      ~report
  in
  let rec elaborate_item = function
    | `Elaborated item -> Some item
    | `Written (item : Module_type.Item.t) ->
      (match
         match item.txt with
         | Type decl -> Module_type.Item.Type (map_decl_paths decl ~f:resolve)
         | Val { name; mut_; ty } ->
           Val { name; mut_; ty = map_type_paths ty ~f:resolve }
         | Exception (name, tys) ->
           Exception (name, List.map tys ~f:(map_type_paths ~f:resolve))
         | Module (name, mty) ->
           Module
             ( name
             , nested
                 ~is_module:true
                 ~functor_name:name.txt
                 name.txt
                 mty
                 ~sees:!ordered )
         | Module_alias (name, target) ->
           (match
              resolve_application scope target.txt ~sibling ~loc:target.loc
            with
            | Some resolved ->
              Module_alias (name, { target with txt = Resolved_module resolved })
            | None -> alias_item name target)
         | Module_type (name, mty) ->
           Module_type
             (name, nested ~is_module:false name.txt mty ~sees:!ordered)
         | Include _ -> assert false
       with
       | txt -> Some { item with txt }
       | exception Unresolved_sig_path ->
         Elab.note_dropped elab [ { Dropped.self; item = Some item } ];
         None)
  and alias_item (name : Name.t) (target : Decl_path.t Located.t)
    : Module_type.Item.desc
    =
    match local_alias name.txt, target.txt with
    | Error error, _ ->
      (match error with
       | Error error -> report error
       | Of_other_alias -> ());
      raise Unresolved_sig_path
    | Ok _, Path (Name first :: _ as segments)
      when is_module_item first || is_alias first ->
      (match Path.names segments with
       | Some names ->
         Module_alias
           ( name
           , { target with
               txt =
                 Resolved_module
                   (Module_path.append self (names_segments names))
             } )
       | None -> raise Unresolved_sig_path)
    | Ok (Declared path), _ ->
      Module_alias (name, { target with txt = Resolved_module path })
    | Ok (Module module_), _ ->
      Module_alias (name, { target with txt = Resolved_module module_.path })
  in
  let update_self ~f =
    Option.iter self_name ~f:(fun name ->
      self_record := f !self_record;
      if Map.mem !ordered.selves name
      then ordered := Outer.add_self !ordered name !self_record)
  in
  List.filter_map items ~f:(fun item ->
    let elaborated = elaborate_item item in
    (match item with
     | `Written ({ txt = Module_type (name, mty); _ } : Module_type.Item.t)
     | `Elaborated { txt = Module_type (name, mty); _ } ->
       let outer = { !ordered with module_types = !module_types } in
       module_types
       := Map.set !module_types ~key:name.txt ~data:{ Outer.mty; outer }
     | `Written { txt = Module (name, _); _ }
     | `Elaborated { txt = Module (name, _); _ } ->
       let path = Module_path.child self (Name name.txt) in
       let next = Outer.add_module !ordered name.txt path in
       (ordered
        := match elaborated with
           | Some { txt = Module (_, { txt = Sig sub_items; _ }); _ } ->
             Outer.add_module_items next path sub_items
           | _ -> next);
       update_self ~f:(fun s ->
         { s with
           modules = Set.add s.modules name.txt
         ; aliases = Map.remove s.aliases name.txt
         })
     | `Written { txt = Module_alias (name, _); _ }
     | `Elaborated { txt = Module_alias (name, _); _ } ->
       ordered := add_alias !ordered name.txt;
       update_self ~f:(fun s ->
         match local_alias name.txt with
         | Ok alias ->
           { s with
             aliases = Map.set s.aliases ~key:name.txt ~data:alias
           ; modules = Set.remove s.modules name.txt
           }
         | Error _ ->
           { s with
             modules = Set.remove s.modules name.txt
           ; aliases = Map.remove s.aliases name.txt
           })
     | `Written _ | `Elaborated _ -> ());
    elaborated)

(* [path], if one of its segments applies a functor and at least one of its
   functors or arguments is named by [sibling] (declared alongside in a
   signature, unless rooted): its canonical path, if all are found. Applications
   naming only modules already in [scope] return [None] so callers resolve them
   through [find_module] and check their arguments. *)
and resolve_application scope (path : Decl_path.t) ~sibling ~loc =
  let used_sibling = ref false in
  let module_path ?functor_ok (path : Decl_path.t) =
    let found path =
      match find_module ?functor_ok scope path ~loc with
      | Ok module_ -> Some module_.path
      | Error _ -> None
    in
    match path with
    | Path (Name first :: rest) ->
      (match sibling first, Path.names rest with
       | Some canonical, Some rest ->
         used_sibling := true;
         Some (Module_path.append canonical (names_segments rest))
       | Some _, None -> None
       | None, _ -> found path)
    | Path _ | Root _ | Resolved _ | Resolved_module _ -> found path
  in
  let rec applied (path : Decl_path.t) =
    let%bind.Option segments =
      match path with
      | Path segments | Root segments -> Some segments
      | Resolved _ | Resolved_module _ -> None
    in
    let%map.Option i, functor_, args =
      List.find_mapi segments ~f:(fun i (segment : Path.Segment.t) ->
        match segment with
        | Apply (functor_, args) -> Some (i, functor_, args)
        | Name _ | Struct_arg _ -> None)
    in
    let%bind.Option functor_ =
      module_path
        ~functor_ok:true
        (with_names
           path
           (List.take segments i @ [ Path.Segment.Name functor_ ]))
    in
    let%bind.Option parent, functor_ = Module_path.split_last functor_ in
    let%bind.Option args = Option.all (List.map args ~f:arg) in
    let%map.Option rest =
      Option.all
        (List.map
           (List.drop segments (i + 1))
           ~f:(fun (segment : Path.Segment.t) : Module_path.segment option ->
             match segment with
             | Name name -> Some (Name name)
             | Struct_arg (name, i) -> Some (Struct_arg (name, i))
             | Apply (functor_, args) ->
               Option.map
                 (Option.all (List.map args ~f:arg))
                 ~f:(fun args ->
                   Module_path.Segment.Apply (Name functor_, args))))
    in
    Module_path.append (Module_path.child parent (Apply (functor_, args))) rest
  and arg (path : Decl_path.t) =
    match applied path with
    | Some resolved -> resolved
    | None -> module_path path
  in
  Option.bind
    (Option.join (applied path))
    ~f:(fun resolved -> Option.some_if !used_sibling resolved)

(* [path] to the type [rest] of the module [alias] names. *)
and through_alias
  scope
  (alias : Sig_alias.t)
  rest
  (path : Decl_path.t Located.t)
  ~report
  =
  match alias, Path.names rest with
  | Declared declared, Some rest ->
    { path with
      txt =
        Resolved
          (Decl_name.of_canonical
             (Option.value_exn
                (Canonical_name.of_path
                   (Module_path.append declared (names_segments rest)))))
    }
  | Declared _, None -> raise Unresolved_sig_path
  | Module module_, _ ->
    (match
       find
         (at_end ~viewer:(viewer_of scope) module_)
         Type
         (Path (Path.of_segments_exn rest))
         ~loc:path.loc
         ~unbound:(fun _ -> Unbound_type path.txt)
     with
     | Ok name -> { path with txt = Decl_path.resolved name }
     | Error error ->
       report error;
       raise Unresolved_sig_path)

(* The module [alias] names, then [more] in it. *)
and sig_alias_member scope (alias : Sig_alias.t) more ~loc
  : (Sig_alias.t, _) Result.t
  =
  match alias, more with
  | _, [] -> Ok alias
  | Declared path, _ ->
    Ok (Declared (Module_path.append path (names_segments more)))
  | Module module_, _ ->
    find_module
      scope
      (Resolved_module (Module_path.append module_.path (names_segments more)))
      ~loc
    |> Result.map ~f:(fun module_ -> Sig_alias.Module module_)

(* What an alias's [target] names, at [scope] unless it names a module or alias
   of an enclosing signature. *)
and sig_alias scope (target : Decl_path.t Located.t) ~(outer : Outer.t)
  : (Sig_alias.t, _) Result.t
  =
  let found () =
    find_module ~modules_ordered:true scope target.txt ~loc:target.loc
    |> Result.map ~f:(fun module_ -> Sig_alias.Module module_)
  in
  match
    resolve_application
      scope
      target.txt
      ~sibling:(Outer.module_canonical outer)
      ~loc:target.loc
  with
  | Some resolved -> Ok (Declared resolved)
  | None ->
    (match target.txt with
     | Path segments ->
       (match Path.names segments with
        | Some (first :: more) when Map.mem outer.modules first ->
          Ok
            (Declared
               (Module_path.append
                  (Map.find_exn outer.modules first)
                  (names_segments more)))
        | Some (first :: more) when Map.mem outer.aliases first ->
          sig_alias_member
            scope
            (Map.find_exn outer.aliases first)
            more
            ~loc:target.loc
        | Some _ | None -> found ())
     | Root _ | Resolved _ -> found ()
     | Resolved_module path ->
       (match module_at scope path with
        | Some module_ -> Ok (Module (followed module_))
        | None -> Ok (Declared path)))

(* [path], [Resolved] at [scope] unless it names a type or module of an
   enclosing signature, its functor applications' modules named by [sibling] as
   [resolve_application]'s. *)
and resolve_outer
  scope
  (path : Decl_path.t Located.t)
  ~(outer : Outer.t)
  ~sibling
  ~report
  =
  let resolved name = { path with txt = Decl_path.resolved name } in
  match path.txt with
  | Resolved _ | Resolved_module _ -> path
  | Path [ Name name ] when Map.mem outer.types name ->
    resolved (Map.find_exn outer.types name)
  | Path _ | Root _ ->
    (match
       ( Option.bind
           (resolve_application scope path.txt ~sibling ~loc:path.loc)
           ~f:Canonical_name.of_path
       , path.txt )
     with
     | Some name, _ ->
       { path with txt = Resolved (Decl_name.of_canonical name) }
     | None, Path segments ->
       (match Path.names segments with
        | Some names -> resolve_unapplied scope path names ~outer ~report
        | None -> resolve_at scope path ~report)
     | None, (Root _ | Resolved _ | Resolved_module _) ->
       resolve_at scope path ~report)

and resolve_unapplied
  scope
  (path : Decl_path.t Located.t)
  names
  ~(outer : Outer.t)
  ~report
  =
  let resolved_in base rest =
    { path with
      txt =
        Decl_path.Resolved
          (Decl_name.of_canonical
             (Option.value_exn
                (Canonical_name.of_path
                   (Module_path.append base (names_segments rest)))))
    }
  in
  let fallback () =
    match names with
    | name :: (_ :: _ as rest) when Map.mem outer.modules name ->
      resolved_in (Map.find_exn outer.modules name) rest
    | name :: (_ :: _ as rest) when Map.mem outer.aliases name ->
      through_alias
        scope
        (Map.find_exn outer.aliases name)
        (List.map rest ~f:(fun name -> Path.Segment.Name name))
        path
        ~report
    | _ -> resolve_at scope path ~report
  in
  match names with
  | name :: (_ :: _ as rest) when Map.mem outer.selves name ->
    (match Map.find_exn outer.selves name, rest with
     | self_mod, [ ty ] when Set.mem self_mod.types ty ->
       resolved_in self_mod.path [ ty ]
     | self_mod, sub :: (_ :: _ as more) when Set.mem self_mod.modules sub ->
       resolved_in self_mod.path (sub :: more)
     | self_mod, sub :: (_ :: _ as more) when Map.mem self_mod.aliases sub ->
       through_alias
         scope
         (Map.find_exn self_mod.aliases sub)
         (List.map more ~f:(fun name -> Path.Segment.Name name))
         path
         ~report
     | _ -> fallback ())
  | _ -> fallback ()

and resolve_at scope (path : Decl_path.t Located.t) ~report =
  match
    find_ordered
      ~modules_ordered:true
      scope
      Type
      path.txt
      ~loc:path.loc
      ~unbound:(fun path -> Typecheck_error.Kind.Unbound_type path)
  with
  | Ok name -> { path with txt = Decl_path.resolved name }
  | Error error ->
    report error;
    raise Unresolved_sig_path

(* The constraint's right-hand sides are resolved at [scope], where [outer]
   holds. *)
and constrain
  items
  (constraint_ : Module_type.Constraint.t)
  scope
  ~(owner : program)
  ~outer
  ~report
  ~loc
  =
  let resolve path =
    resolve_outer
      scope
      path
      ~outer
      ~sibling:(Outer.module_canonical outer)
      ~report
  in
  let replaced = ref false in
  let replace_type name ~f =
    List.map items ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Type decl when String.equal decl.name.txt name ->
        replaced := true;
        Located.create ~loc (Module_type.Item.Type (f decl))
      | _ -> item)
  in
  match constraint_ with
  | With_type (module_ :: modules, with_decl) ->
    let found = ref false in
    let items =
      List.map items ~f:(fun (item : Module_type.Item.t) ->
        match item.txt with
        | Module (name, ({ txt = Sig sub; _ } as mty))
          when String.equal name.txt module_.txt ->
          found := true;
          let sub =
            constrain
              sub
              (With_type (modules, with_decl))
              scope
              ~owner
              ~outer
              ~report
              ~loc
          in
          { item with
            txt = Module_type.Item.Module (name, { mty with txt = Sig sub })
          }
        | _ -> item)
    in
    if not !found
    then
      report
        (invalid_constraint
           ~loc
           (sprintf "The signature has no module %s" module_.txt));
    items
  | With_type ([], with_decl) ->
    let name = with_decl.name.txt in
    (match Type_decl_check.error ~type_name:name with_decl with
     | Some error ->
       report error;
       items
     | None ->
       (match map_decl_paths with_decl ~f:resolve with
        | exception Unresolved_sig_path -> items
        | with_decl ->
          let items =
            replace_type name ~f:(fun (decl : Type_decl.t) ->
              match decl.kind with
              | Abstract when Type_decl.same_param_kinds decl with_decl ->
                { with_decl with name = decl.name }
              | Abstract
                when List.length decl.params = List.length with_decl.params ->
                report
                  (invalid_constraint
                     ~loc
                     (sprintf
                        "The parameters of type %s have different kinds in the \
                         signature"
                        name));
                decl
              | Abstract ->
                report
                  (invalid_constraint
                     ~loc
                     (sprintf
                        "The type %s has %d parameters in the signature, not %d"
                        name
                        (List.length decl.params)
                        (List.length with_decl.params)));
                decl
              | _ ->
                report
                  (invalid_constraint
                     ~loc
                     (sprintf
                        "The type %s can't be constrained: the signature \
                         already defines it"
                        name));
                decl)
          in
          if not !replaced
          then
            report
              (invalid_constraint
                 ~loc
                 (sprintf "The signature has no type %s" name));
          items))
  | With_module (name, target) ->
    (match sig_module items name.txt with
     | None ->
       report
         (invalid_constraint
            ~loc
            (sprintf "The signature has no module %s" name.txt));
       items
     | Some sub_items ->
       (match sig_alias scope target ~outer with
        | Error error ->
          report error;
          items
        | Ok target_alias ->
          let target_module = Sig_alias.canonical target_alias in
          let resolve_target path =
            match Outer.find_module_items outer path with
            | Items (canonical, items) -> `Items (canonical, items)
            | Alias (base, rest) ->
              (match resolve_real_module scope base rest ~loc with
               | Some module_ -> `Module module_
               | None -> `Missing)
            | Missing_in_items -> `Missing
            | Not_in_outer ->
              let rest =
                Option.value
                  (Module_path.chop_prefix path ~prefix:target_module)
                  ~default:[]
              in
              (match resolve_real_module scope target_module rest ~loc with
               | Some module_ -> `Module module_
               | None -> `Missing)
          in
          let declared_target =
            match target_alias with
            | Declared target_mod ->
              (match resolve_target target_mod with
               | `Items _ | `Module _ -> Some target_mod
               | `Missing -> None)
            | Module _ -> None
          in
          let rec strengthen items ~prefix =
            List.filter_map items ~f:(fun (item : Module_type.Item.t) ->
              match item.txt with
              | Type decl ->
                let resolve_written () =
                  let path =
                    let more = prefix @ [ decl.name.txt ] in
                    match target.txt with
                    | Path segments ->
                      Decl_path.Path (segments @ Path.of_list_exn more)
                    | Root segments -> Root (segments @ Path.of_list_exn more)
                    | Resolved_module target ->
                      Resolved
                        (Decl_name.of_canonical
                           (Canonical_name.create
                              (Module_path.append
                                 target
                                 (names_segments prefix))
                              decl.name.txt))
                    | Resolved target ->
                      Resolved
                        { target with
                          name =
                            Canonical_name.create
                              (Module_path.append
                                 (Canonical_name.path target.name)
                                 (names_segments prefix))
                              decl.name.txt
                        }
                  in
                  match resolve { target with txt = path } with
                  | exception Unresolved_sig_path -> None
                  | path -> Some path
                in
                let resolved_type_path target_path =
                  Located.create
                    ~loc:target.loc
                    (Decl_path.Resolved
                       (Decl_name.of_canonical
                          (Canonical_name.create target_path decl.name.txt)))
                in
                (match decl.kind with
                 | Abstract ->
                   let path =
                     match declared_target with
                     | None -> resolve_written ()
                     | Some target_mod ->
                       let cur_target =
                         Module_path.append target_mod (names_segments prefix)
                       in
                       let check_type ~canonical found =
                         match found with
                         | None ->
                           report
                             (Typecheck_error.create
                                ~loc
                                (Signature_missing
                                   { kind = "type"; name = decl.name.txt }));
                           None
                         | Some (defined, defined_at)
                           when not (Type_decl.same_param_kinds decl defined) ->
                           report
                             (Typecheck_error.create
                                ~loc
                                (Signature_type_mismatch
                                   { name = decl.name.txt; defined_at }));
                           None
                         | Some _ -> Some (resolved_type_path canonical)
                       in
                       (match resolve_target cur_target with
                        | `Missing -> None
                        | `Items (canonical, cur_items) ->
                          let found =
                            List.find_map
                              cur_items
                              ~f:(fun (item : Module_type.Item.t) ->
                                match item.txt with
                                | Type d
                                  when String.equal d.name.txt decl.name.txt ->
                                  Some (d, item.loc)
                                | _ -> None)
                          in
                          check_type ~canonical found
                        | `Module m ->
                          check_type
                            ~canonical:m.path
                            (type_in_real_module scope m decl.name.txt))
                   in
                   Option.map path ~f:(fun path ->
                     let args =
                       List.map decl.params ~f:(fun param ->
                         match param.txt with
                         | Ty name -> Type_expr.Ty { param with txt = Var name }
                         | Row name ->
                           Type_expr.Row
                             { param with txt = Var { param with txt = name } }
                         | Mode name ->
                           Type_expr.Mode { param with txt = Var (Named name) })
                     in
                     Located.create
                       ~loc
                       (Module_type.Item.Type
                          { decl with
                            kind = Alias { path with txt = Con (path, args) }
                          }))
                 | Alias _ | Variant _ | Record _ | Splice _ | Malformed _ ->
                   let ok =
                     match declared_target with
                     | Some _ -> true
                     | None -> Option.is_some (resolve_written ())
                   in
                   if not ok
                   then None
                   else (
                     (let target_mod = target_module in
                      let raw_target =
                        Module_path.append target_mod (names_segments prefix)
                      in
                      let target, target_items =
                        match resolve_target raw_target with
                        | `Module m -> m.path, None
                        | `Items (canonical, items) -> canonical, Some items
                        | `Missing -> raw_target, None
                      in
                      let key : With_module_key.t =
                        { target; type_name = decl.name.txt; loc }
                      in
                      if not (Hash_set.mem owner.with_module_checked key)
                      then (
                        Hash_set.add owner.with_module_checked key;
                        Queue.enqueue
                          owner.with_module_checks
                          { viewpoint = scope; target; target_items; decl; loc }));
                     Some item))
              | Module (sub, ({ txt = Sig sub_items; _ } as mty)) ->
                let sub_prefix = prefix @ [ sub.txt ] in
                let missing_sub =
                  match declared_target with
                  | None -> false
                  | Some target_mod ->
                    let sub_target =
                      Module_path.append target_mod (names_segments sub_prefix)
                    in
                    (match resolve_target sub_target with
                     | `Missing ->
                       report
                         (Typecheck_error.create
                            ~loc
                            (Signature_missing
                               { kind = "module"; name = sub.txt }));
                       true
                     | `Items _ | `Module _ -> false)
                in
                if missing_sub
                then None
                else
                  Some
                    { item with
                      txt =
                        Module_type.Item.Module
                          ( sub
                          , { mty with
                              txt =
                                Module_type.Sig
                                  (strengthen sub_items ~prefix:sub_prefix)
                            } )
                    }
              | _ -> Some item)
          in
          let strengthened = strengthen sub_items ~prefix:[] in
          List.map items ~f:(fun (item : Module_type.Item.t) ->
            match item.txt with
            | Module (sub, mty) when String.equal sub.txt name.txt ->
              { item with
                txt =
                  Module_type.Item.Module
                    (sub, { mty with txt = Module_type.Sig strengthened })
              }
            | _ -> item)))
;;

(* What a functor's parameters [params] name in its signatures: the modules
   [path] maps them to. *)
let params_outer params ~path =
  { Outer.empty with
    modules =
      List.fold
        params
        ~init:String.Map.empty
        ~f:(fun map ((name : Name.t), _) ->
          Map.set map ~key:name.txt ~data:(path name.txt))
  }
;;

(* Elaborates [params] left-to-right in [scope], accumulating each parameter's
   module binding and elaborated items into [Outer.t] so subsequent parameters
   and a functor's result signature see them. *)
let elaborate_params_outer
  ?(elab = Elab.empty)
  ?(init = Outer.empty)
  params
  scope
  ~owner
  ~path
  ~report
  =
  List.fold params ~init ~f:(fun outer ((param : Name.t), mty) ->
    let param_self = path param.txt in
    let param_items =
      elaborate_sig ~elab mty scope ~owner ~self:param_self ~outer ~report
    in
    Outer.add_param outer ~name:param.txt ~self:param_self ~items:param_items)
;;

let strengthened (decl : Type_decl.t) ~name : Type_decl.t =
  let args =
    List.map decl.params ~f:(fun param ->
      match param.txt with
      | Ty var -> Type_expr.Ty { param with txt = Var var }
      | Row var ->
        Type_expr.Row { param with txt = Var { param with txt = var } }
      | Mode var -> Type_expr.Mode { param with txt = Var (Named var) })
  in
  { decl with
    kind =
      Alias
        (Located.create
           ~loc:decl.name.loc
           (Type_expr.Con
              (Located.create ~loc:decl.name.loc (Decl_path.resolved name), args)))
  }
;;

(* The module [name] of [module_] as a view of it sees it: views kept, other
   aliases followed. *)
let viewed_module (module_ : module_) name =
  let%bind.Option sub = Hashtbl.find module_.modules (Name name) in
  populate_param sub;
  match sub.alias with
  | None -> Some sub
  | Some alias when is_view sub ->
    populate_view sub alias;
    Some sub
  | Some alias -> Result.ok (alias_target sub alias)
;;

(* [items], a signature describing [target], strengthened by it: its abstract
   types are [target]'s, as OCaml's [S with type t = A.t ...]. *)
let rec strengthen items ~(target : module_) =
  populate_param target;
  Option.iter target.alias ~f:(fun alias ->
    if is_view target then populate_view target alias);
  List.map items ~f:(fun (item : Module_type.Item.t) ->
    match item.txt with
    | Type ({ kind = Abstract; _ } as decl)
      when Hashtbl.mem target.members (Member Type, decl.name.txt) ->
      { item with
        txt =
          Module_type.Item.Type
            (strengthened decl ~name:(member_name target decl.name.txt))
      }
    | Module (name, ({ txt = Sig items; _ } as mty)) ->
      (match viewed_module target name.txt with
       | Some sub ->
         { item with
           txt =
             Module (name, { mty with txt = Sig (strengthen items ~target:sub) })
         }
       | None -> item)
    | _ -> item)
;;

let () =
  elaborate_seal
  := fun module_ mty scope ->
       Elab.collecting_dropped Elab.empty (fun elab ->
         let elaborate ~outer =
           elaborate_sig
             ~elab
             ~is_module:true
             mty
             scope
             ~owner:(viewer_of scope)
             ~self:module_.path
             ~outer
             ~report:(Typecheck_error.explained_by Signature_check)
         in
         match module_.param, module_.functor_, module_.instance with
         | None, None, None when is_instance_param module_ ->
           let instance = (Option.value_exn module_.enclosing).module_ in
           let { params; _ } =
             Option.value_exn
               (Option.value_exn instance.instance).functor_.functor_
           in
           let name = last_name module_ in
           let before =
             List.take_while params ~f:(fun ((param : Name.t), _) ->
               not (String.equal param.txt name))
           in
           let items =
             elaborate
               ~outer:
                 (params_outer before ~path:(fun name ->
                    child instance (Name name)))
           in
           (match alias_target module_ (Option.value_exn module_.alias) with
            | Ok target -> strengthen items ~target
            | Error _ -> items)
         | Some _, _, _ ->
           let functor_ = (Option.value_exn module_.enclosing).module_ in
           let declared = Option.value_exn functor_.enclosing in
           let { params; _ } = Option.value_exn functor_.functor_ in
           let name = last_name module_ in
           let before =
             List.take_while params ~f:(fun ((param : Name.t), _) ->
               not (String.equal param.txt name))
           in
           elaborate
             ~outer:
               (elaborate_params_outer
                  ~elab
                  before
                  declared
                  ~owner:(viewer_of scope)
                  ~path:(fun name -> child functor_ (Name name))
                  ~report:(Typecheck_error.explained_by Signature_check))
         | None, Some { params; _ }, _ ->
           elaborate
             ~outer:
               (elaborate_params_outer
                  ~elab
                  params
                  scope
                  ~owner:(viewer_of scope)
                  ~path:(fun name -> child module_ (Name name))
                  ~report:(Typecheck_error.explained_by Signature_check))
         | None, None, Some { functor_; args } ->
           let { params; _ } = Option.value_exn functor_.functor_ in
           let args =
             List.zip_exn
               (List.map params ~f:(fun ((param : Name.t), _) -> param.txt))
               args
           in
           (* A result already resolved (a signature's functor's) names the
              functor's parameters: the instance's are its arguments. *)
           let mty =
             map_module_type_paths
               mty
               ~f:
                 (substitute
                    (List.map args ~f:(fun (param, (arg : module_)) ->
                       child functor_ (Name param), arg.path)
                     @ [ functor_.path, module_.path ]))
           in
           elaborate_sig
             ~elab
             ~is_module:true
             mty
             scope
             ~owner:(viewer_of scope)
             ~self:module_.path
             ~report:(Typecheck_error.explained_by Signature_check)
             ~outer:
               (params_outer params ~path:(fun name ->
                  (List.Assoc.find_exn args name ~equal:String.equal).path))
         | None, None, None -> elaborate ~outer:Outer.empty)
;;

module Elaborated_signature = struct
  type t =
    { mty : Module_type.t
    ; module_types : Canonical_name.t list
    ; complete : bool
    }

  let items t =
    match t.mty.txt with
    | Sig items -> items
    | Path _ | With _ | Functor _ -> []
  ;;
end

let elaborate_signature ?(is_module = false) t mty ~self ~report
  : Elaborated_signature.t
  =
  let used = Canonical_name.Hash_set.create () in
  let mty, dropped =
    Elab.collecting_dropped
      { Elab.empty with named_used = Some used }
      (fun elab ->
         elaborate_mty
           ~elab
           ~is_module
           mty
           t
           ~owner:t.module_.program
           ~self
           ~outer:Outer.empty
           ~report)
  in
  { mty
  ; module_types =
      Hash_set.to_list used |> List.sort ~compare:Canonical_name.compare
  ; complete = List.is_empty dropped
  }
;;

let dropped_within (t : t) self =
  let rec go (module_ : module_) =
    List.exists
      (Option.value_map module_.sig_ ~default:[] ~f:snd)
      ~f:(fun (dropped : Dropped.t) ->
        Module_path.is_prefix dropped.self ~prefix:self)
    || Option.exists module_.enclosing ~f:(fun enclosing ->
      go enclosing.module_)
  in
  go t.module_
;;

module Value = struct
  type t =
    | Toplevel of
        { name : Canonical_name.t
        ; seals : Seal.t list
        ; views : Decl_name.View.t list
        }
    | Prim of Prim.t
    | Intrinsic of Intrinsic.t
    | Unbound
end

let not_in_scope path = Typecheck_error.Kind.Not_in_scope path

(* The items of the signatures of [functor_]'s parameters, by name, describing
   the modules [args]. *)
let param_signatures ~(viewer : t) (functor_ : module_) (args : module_ list) =
  let { params; _ } = Option.value_exn functor_.functor_ in
  let declared = Option.value_exn functor_.enclosing in
  let outer before =
    params_outer before ~path:(fun name ->
      let i, _ =
        List.findi_exn params ~f:(fun _ ((param : Name.t), _) ->
          String.equal param.txt name)
      in
      (List.nth_exn args i).path)
  in
  List.mapi params ~f:(fun i ((param : Name.t), mty) ->
    ( param.txt
    , elaborate_sig
        mty
        declared
        ~owner:(viewer_of viewer)
        ~self:(List.nth_exn args i).path
        ~outer:(outer (List.take params i))
        ~report:(Typecheck_error.explained_by Signature_check) ))
;;

(* The seals crossed to reach [name] along the path [crossed] records, outermost
   first. *)
let path_seals ?path t name ~(crossed : Crossed.t) =
  let { Canonical_name.module_; name = member } = name in
  let through = Crossed.modules crossed in
  let direct = is_direct_path ?path through in
  match module_at t module_ with
  | None -> []
  | Some module_ -> List.concat (seal_views ~direct ~through t module_ member)
;;

(* The views [crossed] records seen as views, outermost first. *)
let crossed_views ~(crossed : Crossed.t) =
  List.stable_dedup crossed.views ~compare:Decl_name.View.compare
;;

let find_seen_named t namespace path ~loc ~unbound =
  let crossed = Crossed.create () in
  match%bind.Result find_path ~crossed t namespace path ~loc ~unbound with
  | Found name, None ->
    Ok (name, path_seals t name ~path ~crossed, crossed_views ~crossed)
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked ->
    Error (unbound_head t namespace path ~loc ~unbound ~blocked)
;;

let find_seen t namespace path ~loc ~unbound =
  let crossed = Crossed.create () in
  match%bind.Result find_path ~crossed t namespace path ~loc ~unbound with
  | Found name, None -> Ok (name, path_seals t name ~path ~crossed)
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked ->
    Error (unbound_head t namespace path ~loc ~unbound ~blocked)
;;

(* The member [decl] names seen from [t] through its views (folded innermost to
   outermost), as the root path naming it through them would be: each module
   found structurally, from the root of the resulting canonical path, gated by
   the seals between [t] and it. *)
let find_through_view t namespace (decl : Decl_name.t) ~loc ~unbound =
  let seen = Option.value_exn (Decl_name.through_view decl) in
  let full = Canonical_name.path seen in
  let path = Decl_path.Resolved_module full in
  let crossed = Crossed.create () in
  let unbound_error () =
    Typecheck_error.create ~loc (unbound (Decl_path.of_canonical seen))
  in
  let member_of module_ member rest ~written =
    let%bind.Result name =
      find_member
        ~viewpoint:t
        ~crossed
        module_
        namespace
        member
        rest
        ~path
        ~written
        ~loc
        ~unbound
        ~blocked:None
        ~hint:Fn.id
    in
    match sealed_hiding ~through:(Crossed.modules crossed) t name namespace with
    | Some (module_, erroneous) ->
      Error
        (Typecheck_error.create
           ~loc
           (Hidden_by_signature
              { error = unbound (Decl_path.of_canonical seen)
              ; module_
              ; erroneous
              }))
    | None -> Ok (name, path_seals t name ~crossed)
  in
  let members_of (from : module_) segments =
    crossed.from <- Some from;
    match segments with
    | [] -> Error (unbound_error ())
    | [ member ] -> member_of from member [] ~written:[]
    | head :: member :: rest ->
      let%bind.Result module_ =
        open_segment
          ~crossed
          from
          head
          ~rest:(member :: rest)
          ~viewpoint:t
          ~path
          ~loc
      in
      member_of module_ member rest ~written:[ head ]
  in
  let as_written segments =
    List.map
      segments
      ~f:(fun (segment : Module_path.segment) : Path.Segment.t ->
        match segment with
        | Name name | Sig_stub (name, _) -> Name name
        | Struct_arg (name, i) -> Struct_arg (name, i)
        | Apply _ -> raise_s [%message "find_through_view: an application"])
  in
  (* A functor's instance is not a member of its enclosing module: found as
     [module_at] makes it, from its application, then its members from it. *)
  let last_application =
    List.filter_mapi full.segments ~f:(fun i (segment : Module_path.segment) ->
      match segment with
      | Apply _ -> Some i
      | Name _ | Struct_arg _ | Sig_stub _ -> None)
    |> List.last
  in
  match last_application with
  | Some i ->
    (match
       module_at t { full with segments = List.take full.segments (i + 1) }
     with
     | None -> Error (unbound_error ())
     | Some instance ->
       members_of instance (as_written (List.drop full.segments (i + 1))))
  | None ->
    (match root_of t full with
     | None -> Error (unbound_error ())
     | Some root ->
       (match Module_path.chop_prefix full ~prefix:root.path with
        | None | Some ([] | [ _ ]) -> Error (unbound_error ())
        | Some (head :: _ as segments) ->
          if not (Hashtbl.mem root.modules head)
          then Error (unbound_error ())
          else members_of root (as_written segments)))
;;

(* The views of the program and the prelude, but those within views, which a
   path through them crosses. *)
let all_views t =
  let rec walk (module_ : module_) =
    Hashtbl.data module_.modules
    |> List.sort ~compare:(fun (a : module_) b ->
      Module_path.compare a.path b.path)
    |> List.concat_map ~f:(fun (sub : module_) ->
      if is_view sub
      then [ sub ]
      else (
        match sub.alias with
        | Some _ -> []
        | None -> walk sub))
  in
  let rec roots (module_ : module_) =
    module_
    :: Option.value_map module_.program.outside ~default:[] ~f:(fun outside ->
      roots (root outside).module_)
  in
  List.concat_map (roots (root t).module_) ~f:walk
;;

let resolved_seen t (decl : Decl_name.t) namespace ~loc ~unbound =
  match Decl_name.through_view decl with
  | Some _ -> find_through_view t namespace decl ~loc ~unbound
  | None ->
    let canonical = decl.name in
    (match hiding_seal t canonical namespace with
     | None -> Ok (canonical, crossed_seals t canonical)
     | Some (sealed, erroneous) ->
       (* Named canonically, as code checked inside a module a signature hides
          names its members: seen through the unique view exposing it (distinct
          views have distinct seals, so multiple exposing views are rejected as
          [Ambiguous_view]). *)
       let seen =
         List.filter_map (all_views t) ~f:(fun (view : module_) ->
           let target = (final view).path in
           if Decl_name.within decl.name ~module_:target
           then
             find_through_view
               t
               namespace
               { decl with views = [ { path = view.path; target } ] }
               ~loc
               ~unbound
             |> Result.ok
             |> Option.map ~f:(fun seen -> view, seen)
           else None)
       in
       let key (name, seals) =
         ( name
         , List.map seals ~f:(fun (seal : Seal.t) ->
             seal.module_.module_.path, seal.name) )
       in
       (match seen with
        | [] ->
          Error
            (Typecheck_error.create
               ~loc
               (Hidden_by_signature
                  { error = unbound (Decl_path.of_canonical canonical)
                  ; module_ = sealed
                  ; erroneous
                  }))
        | (_, first) :: others ->
          if List.for_all others ~f:(fun (_, other) ->
               [%equal: Canonical_name.t * (Module_path.t * string) list]
                 (key first)
                 (key other))
          then Ok first
          else
            Error
              (Typecheck_error.create
                 ~loc
                 (Ambiguous_view
                    { name = decl.name
                    ; views =
                        List.map seen ~f:(fun ((view : module_), _) ->
                          view.path)
                    }))))
;;

let at_path t (path : Module_path.t) =
  Option.map (module_at t path) ~f:(at_end ~viewer:(viewer_of t))
;;

(* Prims are outside the root module, so found only where the program has
   nothing of their name: no value, or no module for a path. The prelude also
   names them as [Prim.<prim>] (eg. [Prim.String.length], as [Core.String] hides
   [String.length]), which nothing shadows. *)
let find_value t path ~loc : (Value.t, _) Result.t =
  let in_prelude = lazy (Module_path.Root.equal t.module_.path.root Prelude) in
  let names =
    match (path : Decl_path.t) with
    | Path names | Root names -> names
    | Resolved _ | Resolved_module _ -> []
  in
  match names with
  | Name "Prim" :: (_ :: _ as prim) when Lazy.force in_prelude ->
    (match Prim.find prim with
     | Some prim -> Ok (Prim prim)
     | None -> Error (Typecheck_error.create ~loc (not_in_scope path)))
  | _ ->
    let crossed = Crossed.create () in
    (match%bind.Result
       find_path ~crossed t Value path ~loc ~unbound:not_in_scope
     with
     | Found name, None ->
       Ok
         (Value.Toplevel
            { name
            ; seals = path_seals ~path t name ~crossed
            ; views = crossed_views ~crossed
            })
     | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
     | Unbound, blocked ->
       let intrinsic =
         if Lazy.force in_prelude then Intrinsic.find names else None
       in
       (match Prim.find names, blocked, intrinsic, (path : Decl_path.t) with
        | Some _, Some splice, _, _ -> Error (cycle splice ~name:path ~loc)
        | Some prim, None, _, _ -> Ok (Prim prim)
        | None, None, Some intrinsic, _ -> Ok (Intrinsic intrinsic)
        | None, None, None, (Path [ Name _ ] | Resolved _ | Resolved_module _)
          -> Ok Unbound
        | None, _, _, _ ->
          Error (unbound_head t Value path ~loc ~unbound:not_in_scope ~blocked)))
;;

let unbound_value t path ~loc =
  unbound_head t Value path ~loc ~unbound:not_in_scope ~blocked:None
;;

let generated_after_value t name =
  Option.is_some (generated_after t (Member_kind.Member Value, name))
;;

let iter t ~f ~instances_only =
  let force splice =
    match force splice with
    | Forced | Failed _ -> ()
    | Uses_unfinished ->
      raise_s
        [%message
          "Module_scope.iter_declarations: a splice uses an unfinished toplevel"]
  in
  let rec iter_instance (module_ : module_) =
    match module_.instance with
    | Some ({ iterated = false; _ } as instance) ->
      instance.iterated <- true;
      List.iter
        (Option.value_exn instance.functor_.functor_).params
        ~f:(fun ((param : Name.t), _) ->
          iter_view (Hashtbl.find_exn instance.params param.txt));
      iter_module module_
    | Some { iterated = true; _ } | None -> ()
  and iter_module module_ =
    populate_param ~viewer:(viewer_of t) module_;
    Option.iter module_.splice ~f:force;
    iter_entries module_.entries
  and iter_entries entries =
    Queue.iter entries ~f:(function
      | Included splice ->
        force splice;
        (match splice.into with
         | Into_include entries -> iter_entries entries
         | Into_module _ | Into_type _ -> ())
      | Written { toplevel; scope; generated_by } ->
        let viewer = viewer_of t in
        f (with_viewer ~viewer scope) toplevel ~generated_by;
        (match (fst (Toplevel.unattributed toplevel)).txt with
         | Module (name, _)
         | Sealed_module (name, _, _)
         | Module_splice (name, _, _)
         | Functor { name; _ } ->
           iter_module (Hashtbl.find_exn scope.module_.modules (Name name.txt))
         | Module_apply { name; args; _ } ->
           List.iteri args ~f:(fun i (arg : Module_arg.t) ->
             match arg with
             | Arg_path _ -> ()
             | Arg_struct _ ->
               iter_module
                 (Hashtbl.find_exn
                    scope.module_.modules
                    (Struct_arg (name.txt, i))));
           let module_ =
             Hashtbl.find_exn scope.module_.modules (Name name.txt)
           in
           Option.iter module_.alias ~f:(fun alias ->
             match alias_target ~viewer module_ alias with
             | Error _ -> ()
             | Ok instance ->
               iter_instance (final ~viewer instance);
               if is_view module_
               then (
                 populate_view ~viewer module_ alias;
                 iter_module module_))
         | Module_alias (name, _, _) ->
           iter_view (Hashtbl.find_exn scope.module_.modules (Name name.txt))
         | Let _
         | Let_nonrec _
         | Let_mut _
         | Type _
         | Exception _
         | External _
         | Malformed_exception _
         | Expect_test _
         | Bench _
         | Module_type _
         | Include _
         | Attributed _
         | Attribute _ -> ()))
  and iter_view module_ =
    if is_view module_
    then
      Option.iter module_.alias ~f:(fun alias ->
        populate_view ~viewer:(viewer_of t) module_ alias;
        iter_module module_)
  in
  if not instances_only then iter_module t.module_;
  let iterated = ref false in
  let rec drain () =
    let program = viewer_of t in
    let unvisited = program.unvisited in
    let hidden = Queue.to_list unvisited in
    Queue.clear unvisited;
    let pending =
      Queue.filter program.instances ~f:(fun (instance : module_) ->
        match instance.instance with
        | Some { iterated; _ } -> not iterated
        | None -> false)
    in
    if not (List.is_empty hidden && Queue.is_empty pending)
    then (
      iterated := true;
      List.iter hidden ~f:iter_module;
      Queue.iter pending ~f:iter_instance;
      drain ())
  in
  drain ();
  !iterated
;;

let iter_declarations t ~f = ignore (iter t ~f ~instances_only:false : bool)
let iter_new_instances t ~f = iter t ~f ~instances_only:true

let defining (t : t) name =
  match (Hashtbl.find_exn t.module_.definitions name).state with
  | Forcing -> true
  | Pending | Done _ | Failed _ -> false
;;

let force_definition (t : t) name ~loc =
  let splice = Hashtbl.find_exn t.module_.definitions name in
  let cycle () =
    Error
      (Typecheck_error.create
         ~loc
         (Type_definition_cycle
            { name = canonical_name t name; splice = splice.loc }))
  in
  match splice.state with
  | Forcing -> cycle ()
  | Pending | Done _ | Failed _ ->
    (match force splice with
     | Forced -> Ok ()
     | Failed reported -> Error (Typecheck_error.already_reported reported)
     | Uses_unfinished -> cycle ())
;;

let splices t =
  let rec splices module_ =
    Option.to_list module_.splice
    @ Queue.to_list module_.includes
    @ List.concat_map (Hashtbl.data module_.modules) ~f:splices
  in
  splices t.module_
;;

(* What [path] names where it is used in [toplevels], which [splice] generated,
   within their modules [modules] where [locals] are bound. *)
let resolve_in_expansion
  (splice : splice)
  toplevels
  namespace
  ~modules
  ~locals
  (path : Decl_path.t)
  =
  let generated =
    let in_module = splice.scope.module_.path in
    match splice.into with
    | Into_include _ | Into_type _ ->
      { Generated.path = in_module; toplevels; spliced = false }
    | Into_module name ->
      { path = Module_path.child in_module (Name name)
      ; toplevels
      ; spliced = true
      }
  in
  let from_splice (path : Decl_path.t) =
    match
      find_path
        ~generated
        splice.scope
        namespace
        path
        ~loc:splice.loc
        ~unbound:not_in_scope
    with
    | Ok (Found name, None) -> Some name
    | Ok (Unbound, None) ->
      (match namespace, path with
       | Value, (Path names | Root names) ->
         Option.map (Prim.find names) ~f:Prim.canonical_name
       | _ -> None)
    | Ok (_, Some _) | Error _ -> None
  in
  match path with
  | Resolved _ | Resolved_module _ ->
    raise_s
      [%message
        "Module_scope: a resolved path is not looked up" (path : Decl_path.t)]
  | Root _ -> from_splice path
  | Path segments ->
    let body modules =
      List.fold modules ~init:toplevels ~f:(fun toplevels name ->
        List.find_map_exn toplevels ~f:(fun (toplevel : Toplevel.t) ->
          match toplevel.txt with
          | (Module (name', toplevels) | Sealed_module (name', _, toplevels))
            when String.equal name'.txt name -> Some toplevels
          | _ -> None))
    in
    let rec within depth =
      if depth < 0
      then from_splice path
      else (
        let modules = List.take modules depth in
        match
          Option.value_map
            (Path.names segments)
            ~default:Generated.Found.Absent
            ~f:(fun names ->
              Generated.find
                (body modules)
                ~path:
                  (Module_path.append generated.path (names_segments modules))
                namespace
                names)
        with
        | Found name -> Some name
        | Through_alias -> from_splice path
        | Unbound -> None
        | Absent -> within (depth - 1))
    in
    (match segments with
     | [ Name name ] when Set.mem locals name -> None
     | _ -> within (List.length modules))
;;

let path_from_splice splice toplevels namespace ~modules ~locals path =
  let resolve =
    resolve_in_expansion splice toplevels namespace ~modules ~locals
  in
  let%bind.Option name, through_view =
    match (path : Decl_path.t) with
    | Resolved decl -> Some (decl.name, Decl_name.through_view decl)
    | Path _ | Root _ -> Option.map (resolve path) ~f:(fun name -> name, None)
    | Resolved_module _ -> None
  in
  let resolves path =
    Option.some_if
      (Option.equal Canonical_name.equal (resolve path) (Some name))
      path
  in
  (* Through a view, the path names the view, which sees it through it. *)
  let full, shortest =
    match through_view with
    | Some seen ->
      let full = Canonical_name.path seen in
      let view_depth =
        match path with
        | Resolved { views = view :: _; _ } ->
          List.length full.segments - List.length view.path.segments + 1
        | Resolved { views = []; _ } | Path _ | Root _ | Resolved_module _ -> 1
      in
      full, view_depth
    | None -> Canonical_name.path name, 1
  in
  let%bind.Option segments =
    Path.written_segments full ~arg:Decl_path.of_module_path
  in
  let length = List.length segments in
  List.init
    (length - shortest + 1)
    ~f:(fun i -> Decl_path.Path (List.drop segments (length - shortest - i)))
  |> List.find_map ~f:resolves
  |> function
  | Some path -> Some path
  | None ->
    (match full.root, segments with
     | Prelude, Name "Prim" :: (_ :: _ as segments) | _, segments ->
       resolves (Root segments))
;;

let without t namespace name =
  { t with hidden = Some (Member_kind.Member namespace, name) }
;;

let module_type_scope t name =
  with_viewer
    ~viewer:(viewer_of t)
    (snd (Hashtbl.find_exn t.module_.module_types name))
;;

let resolve_alias t name =
  let viewer = viewer_of t in
  let module_ = Hashtbl.find_exn t.module_.modules (Name name) in
  match module_.alias with
  | None -> Ok None
  | Some alias ->
    (match alias_target ~viewer module_ alias, alias.state with
     | Ok target, _ -> Ok (Some (at_end ~viewer target))
     | Error _, Unresolvable error -> Error error
     | Error error, (Unresolved | Resolving | Resolved _) -> Error error)
;;

let is_transparent_alias (m : module_) =
  Option.is_some m.alias && (not (is_view m)) && Option.is_none m.seal
;;

let follow_transparent ~viewer (m : module_) =
  if is_view m || Option.is_some m.seal
  then Ok m
  else (
    match m.alias with
    | None -> Ok m
    | Some alias ->
      (match alias_target ~viewer m alias, alias.state with
       | Ok target, _ -> Ok target
       | Error _, Unresolvable error -> Error error
       | Error error, (Unresolved | Resolving | Resolved _) -> Error error))
;;

let underlying t name =
  let viewer = viewer_of t in
  let rec go (module_ : module_) =
    match module_.alias with
    | None -> Ok (at_end ~viewer module_)
    | Some alias -> Result.bind (alias_target ~viewer module_ alias) ~f:go
  in
  go (Hashtbl.find_exn t.module_.modules (Name name))
;;

let view_exceptions t name =
  let module_ = Hashtbl.find_exn t.module_.modules (Name name) in
  if not (is_view module_)
  then []
  else
    Option.value (view_items module_) ~default:[]
    |> List.filter_map ~f:(fun (item : Module_type.Item.t) ->
      match item.txt with
      | Exception (name, _) -> Some name
      | _ -> None)
    |> List.stable_dedup ~compare:(fun (a : Name.t) b ->
      String.compare a.txt b.txt)
;;

let is_view t name = is_view (Hashtbl.find_exn t.module_.modules (Name name))

let is_described_view t name =
  let module_ = Hashtbl.find_exn t.module_.modules (Name name) in
  Option.is_some module_.alias
  && Option.is_none module_.seal
  && Option.is_some (implied_items module_)
;;

let rec scopes_out t =
  t
  ::
  (match t.module_.enclosing with
   | Some enclosing ->
     scopes_out (at_end ~viewer:(viewer_of t) enclosing.module_)
   | None -> [])
;;

let checked_as_target t name ~viewpoint =
  seen_as_target (Hashtbl.find_exn t.module_.modules (Name name)) ~viewpoint
;;

let printable t ~self mty =
  (* [t]'s module and those enclosing it, with the types and modules they
     declare. *)
  let modules_out =
    lazy
      (let rec go (module_ : module_) =
         let names kind =
           Hashtbl.keys module_.members
           |> List.filter_map ~f:(fun (kind', name) ->
             Option.some_if ([%equal: Member_kind.t] kind kind') name)
           |> String.Set.of_list
         in
         (module_.path, names (Member Type), names Module)
         ::
         (match module_.enclosing with
          | Some enclosing -> go enclosing.module_
          | None -> [])
       in
       go t.module_)
  in
  (* Innermost first: each signature the items are in, by its canonical path,
     with the types and modules it declares, then [t]'s module. *)
  let level self (items : Module_type.Item.t list) =
    let names f = String.Set.of_list (List.filter_map items ~f) in
    ( self
    , names (fun item ->
        match item.txt with
        | Type decl -> Some decl.name.txt
        | _ -> None)
    , names (fun item ->
        match item.txt with
        | Module (name, _) | Module_alias (name, _) -> Some name.txt
        | _ -> None) )
  in
  let unresolve levels ~kind (path : Decl_path.t Located.t) =
    let declared_within inner ~kind (segments : Path.t) =
      List.exists inner ~f:(fun (_, types, modules) ->
        match kind, segments with
        | `Type, [ Name name ] -> Set.mem types name
        | `Type, first :: _ | `Module, first :: _ ->
          Set.mem modules (Path.Segment.name first)
        | (`Type | `Module), [] -> false)
    in
    let rec shown ~kind (full : Module_path.t) : Decl_path.t option =
      let%bind.Option segments =
        Path.written_segments full ~arg:(fun arg ->
          Option.value (shown ~kind:`Module arg) ~default:(Resolved_module arg))
      in
      match full.root with
      | Prelude ->
        let shadowed =
          List.exists levels ~f:(fun (_, types, modules) ->
            match kind, segments with
            | `Type, [ Name name ] -> Set.mem types name
            | _, first :: _ -> Set.mem modules (Path.Segment.name first)
            | _, [] -> false)
        in
        Some (if shadowed then Decl_path.Root segments else Path segments)
      | Self _ -> None
      | Program ->
        let rec relative inner : _ -> Decl_path.t option = function
          | [] -> Some (Decl_path.Root segments)
          | ((self, _, _) as level) :: outer ->
            (match
               Option.bind
                 (Module_path.chop_prefix full ~prefix:self)
                 ~f:(fun rest ->
                   Path.written_segments
                     { full with segments = rest }
                     ~arg:(fun arg ->
                       Option.value
                         (shown ~kind:`Module arg)
                         ~default:(Resolved_module arg)))
             with
             | Some (_ :: _ as rest) when not (declared_within inner ~kind rest)
               -> Some (Path rest)
             | _ -> relative (inner @ [ level ]) outer)
        in
        relative [] (levels @ Lazy.force modules_out)
    in
    let txt =
      match path.txt with
      | Resolved decl -> shown ~kind (Canonical_name.path decl.name)
      | Resolved_module module_ -> shown ~kind module_
      | Path _ | Root _ -> None
    in
    Option.value_map txt ~default:path ~f:(fun txt -> { path with txt })
  in
  (* A functor type's parameters are modules declared at [self] to its
     parameters after them and its result. *)
  let rec module_type levels ~self ~params (mty : Module_type.t) =
    let with_params levels =
      if List.is_empty params
      then levels
      else (self, String.Set.empty, String.Set.of_list params) :: levels
    in
    match mty.txt with
    | Sig items ->
      let levels = with_params (level self items :: levels) in
      { mty with txt = Module_type.Sig (List.map items ~f:(item levels)) }
    | Functor ((name, param), result) ->
      let param =
        module_type
          (with_params levels)
          ~self:(Module_path.child self (Name name.txt))
          ~params:[]
          param
      in
      { mty with
        txt =
          Functor
            ( (name, param)
            , module_type levels ~self ~params:(params @ [ name.txt ]) result )
      }
    | Path _ | With _ -> mty
  and item levels (item : Module_type.Item.t) =
    let unresolve_type = unresolve levels ~kind:`Type in
    let unresolve_module = unresolve levels ~kind:`Module in
    let nested name mty =
      let self, _, _ = List.hd_exn levels in
      module_type
        levels
        ~self:(Module_path.child self (Name name))
        ~params:[]
        mty
    in
    let txt : Module_type.Item.desc =
      match item.txt with
      | Type decl -> Type (map_decl_paths decl ~f:unresolve_type)
      | Val { name; mut_; ty } ->
        Val { name; mut_; ty = map_type_paths ty ~f:unresolve_type }
      | Exception (name, tys) ->
        Exception (name, List.map tys ~f:(map_type_paths ~f:unresolve_type))
      | Module (name, mty) -> Module (name, nested name.txt mty)
      | Module_type (name, mty) -> Module_type (name, nested name.txt mty)
      | Module_alias (name, target) ->
        Module_alias (name, unresolve_module target)
      | Include _ as txt -> txt
    in
    { item with txt }
  in
  module_type [] ~self ~params:[] mty
;;

module View = struct
  type nonrec t =
    | Hidden
    | Members of t
    | Signature of Seal.t
end

let rec view t path : View.t =
  match module_at t path with
  | None -> Hidden
  | Some module_ ->
    let views = seal_views t module_ "" in
    if List.exists views ~f:List.is_empty
    then Hidden
    else (
      match List.concat views, module_.alias with
      | seal :: _, _ -> Signature seal
      | [], Some alias ->
        (match alias_target ~viewer:(viewer_of t) module_ alias with
         | Ok target -> view t target.path
         | Error _ -> Hidden)
      | [], None -> Members (at_end ~viewer:(viewer_of t) module_))
;;

let transparent_alias ~viewpoint t name =
  let viewer = viewer_of viewpoint in
  match view viewpoint t.module_.path with
  | Hidden -> Ok None
  | Signature seal ->
    (match
       List.find_map seal.items ~f:(fun (item : Module_type.Item.t) ->
         match item.txt with
         | Module_alias (n, { txt = Resolved_module target_path; _ })
           when String.equal n.txt name -> Some target_path
         | _ -> None)
     with
     | None -> Ok None
     | Some target_path ->
       (match module_at ~viewer viewpoint target_path with
        | None -> Ok None
        | Some target ->
          Result.map (follow_transparent ~viewer target) ~f:(fun m ->
            Some (at_end ~viewer m))))
  | Members m ->
    (match Hashtbl.find m.module_.modules (Name name) with
     | None -> Ok None
     | Some sub ->
       if not (is_transparent_alias sub)
       then Ok None
       else (
         match follow_transparent ~viewer sub with
         | Ok target -> Ok (Some (at_end ~viewer target))
         | Error error -> Error error))
;;

let transparent_path t path =
  let viewer = viewer_of t in
  Option.bind (module_at ~viewer t path) ~f:(fun m ->
    match follow_transparent ~viewer m with
    | Ok target -> Some (instance_arg ~viewer target).path
    | Error _ -> Some m.path)
;;

let root_path t (path : Module_path.t) =
  let root = (root t).module_ in
  match Module_path.chop_prefix path ~prefix:root.path with
  | None | Some [] -> None
  | Some segments ->
    Option.map
      (Path.written_segments
         { path with segments }
         ~arg:Decl_path.of_module_path)
      ~f:(fun segments -> Decl_path.Root segments)
;;

let member_path (path : Decl_path.t) name : Decl_path.t =
  match path with
  | Path segments | Root segments -> with_names path (segments @ [ Name name ])
  | Resolved prefix ->
    Resolved
      { prefix with
        name = Canonical_name.create (Canonical_name.path prefix.name) name
      }
  | Resolved_module module_ ->
    Resolved (Decl_name.of_canonical (Canonical_name.create module_ name))
;;

let alias_source t name =
  Option.bind (Hashtbl.find t.module_.modules (Name name)) ~f:(fun module_ ->
    Option.map module_.alias ~f:(fun alias -> alias.from, alias.target.txt))
;;

let followed_path t path =
  Option.map (module_at t path) ~f:(fun module_ ->
    (final ~viewer:(viewer_of t) module_).path)
;;

let functor_params ?viewer t name =
  let viewer = viewer_of (Option.value viewer ~default:t) in
  Option.bind (find_sub ~viewer t.module_ name) ~f:(fun module_ ->
    (* A view's member may be an alias of the functor. *)
    let module_ =
      match functor_view module_ with
      | Some _ -> module_
      | None -> final ~viewer module_
    in
    match module_.functor_, functor_view module_ with
    | Some { params; _ }, _ ->
      Some (List.map params ~f:(fun ((param : Name.t), _) -> param.txt))
    | None, Some (_, mty) ->
      Option.map (functor_parts mty) ~f:(fun (params, _) ->
        List.map params ~f:(fun ((param : Name.t), _) -> param.txt))
    | None, None -> None)
;;

let check_functor_signature declared name ~params ~result ~report =
  let used = Canonical_name.Hash_set.create () in
  let elab = { Elab.empty with named_used = Some used } in
  let path = child declared.module_ (Name name) in
  let outer =
    elaborate_params_outer
      ~elab
      params
      declared
      ~owner:declared.module_.program
      ~path:(fun name -> Module_path.child path (Name name))
      ~report
  in
  Option.iter result ~f:(fun mty ->
    ignore
      (elaborate_sig
         ~elab
         mty
         declared
         ~owner:declared.module_.program
         ~self:path
         ~outer
         ~report
       : Module_type.Item.t list));
  Hash_set.to_list used |> List.sort ~compare:Canonical_name.compare
;;

(* The items of the signatures of [functor_]'s parameters describing [args], as
   the outermost seal [viewpoint] sees it through declares them, if one declares
   it a functor. *)
let sealed_param_signatures viewpoint (functor_ : module_) args =
  let name = last_name functor_ in
  List.concat
    (seal_views viewpoint (Option.value_exn functor_.enclosing).module_ name)
  |> List.find_map ~f:(fun (seal : Seal.t) ->
    List.find_map seal.items ~f:(fun item ->
      match item.txt with
      | Module (name', ({ txt = Functor _; _ } as mty))
        when String.equal name'.txt name ->
        param_items
          mty
          ~functor_path:(Module_path.child seal.self (Name name))
          ~arg_paths:(List.map args ~f:(fun (arg : module_) -> arg.path))
      | _ -> None))
;;

let seal_info (t : t) : Seal_info.t option =
  let viewer = viewer_of t in
  let module_ = t.module_ in
  match module_.compiled_seal with
  | Some compiled -> Some (Seal_info.Compiled compiled)
  | None ->
    (match module_.view_instance_of, module_.seal with
     | Some (view, args), Some ({ txt = Sig items; _ }, scope) ->
       Some
         (Seal_info.View_instance
            { view = at_end ~viewer view
            ; args = List.map args ~f:(fun a -> a.path)
            ; items
            ; scope = with_viewer ~viewer scope
            })
     | _, None -> None
     | _, Some (mty, scope) ->
       let scope = with_viewer ~viewer scope in
       (match module_.param, module_.functor_, module_.instance with
        | None, None, None when is_instance_param module_ ->
          let instance = (Option.value_exn module_.enclosing).module_ in
          let { params; _ } =
            Option.value_exn
              (Option.value_exn instance.instance).functor_.functor_
          in
          let name = last_name module_ in
          let before =
            List.take_while params ~f:(fun ((param : Name.t), _) ->
              not (String.equal param.txt name))
            |> List.filter_map ~f:(fun ((param : Name.t), _) ->
              Option.map (instance_param instance param.txt) ~f:(fun pm ->
                param.txt, at_end ~viewer pm))
          in
          let target =
            Option.bind module_.alias ~f:(fun alias ->
              Result.ok (alias_target ~viewer module_ alias)
              |> Option.map ~f:(at_end ~viewer))
          in
          Some
            (Seal_info.Instance_param
               { mty
               ; scope =
                   with_viewer
                     ~viewer
                     (Option.value_exn
                        (Option.value_exn instance.instance).functor_.enclosing)
               ; earlier_params = before
               ; target
               })
        | Some _, _, _ ->
          let functor_ = (Option.value_exn module_.enclosing).module_ in
          let declared =
            with_viewer ~viewer (Option.value_exn functor_.enclosing)
          in
          let { params; _ } = Option.value_exn functor_.functor_ in
          let name = last_name module_ in
          let before =
            List.take_while params ~f:(fun ((param : Name.t), _) ->
              not (String.equal param.txt name))
            |> List.filter_map ~f:(fun ((param : Name.t), _) ->
              Option.map
                (Hashtbl.find functor_.modules (Name param.txt))
                ~f:(fun pm -> param.txt, at_end ~viewer pm))
          in
          Some
            (Seal_info.Functor_param
               { mty; scope = declared; earlier_params = before })
        | None, Some { params; _ }, _ ->
          let params =
            List.filter_map params ~f:(fun ((param : Name.t), _) ->
              Option.map
                (Hashtbl.find module_.modules (Name param.txt))
                ~f:(fun pm -> param.txt, at_end ~viewer pm))
          in
          Some (Seal_info.Functor_result { mty; scope; params })
        | None, None, Some { functor_; args; _ } ->
          let { params; _ } = Option.value_exn functor_.functor_ in
          let params =
            List.map2_exn params args ~f:(fun ((param : Name.t), _) arg ->
              param.txt, at_end ~viewer arg)
          in
          Some
            (Seal_info.Instance_result
               { mty; scope; functor_ = at_end ~viewer functor_; params })
        | None, None, None -> Some (Seal_info.Sealed { mty; scope })))
;;

module Application_functor = struct
  type scope = t

  type t =
    | Functor of scope
    | View of scope
    | Sealed of Seal.t * string
end

let sealed_functor_seal viewpoint (functor_ : module_) =
  let name = last_name functor_ in
  List.concat
    (seal_views viewpoint (Option.value_exn functor_.enclosing).module_ name)
  |> List.find_map ~f:(fun (seal : Seal.t) ->
    if List.exists seal.items ~f:(fun item ->
         match item.txt with
         | Module (name', { txt = Functor _; _ }) -> String.equal name'.txt name
         | _ -> false)
    then Some (seal, name)
    else None)
;;

let check_applications t ~f =
  let viewer = viewer_of t in
  let checked = ref false in
  let check applications =
    while not (Queue.is_empty applications) do
      checked := true;
      let { applied
          ; viewpoint
          ; args = arg_paths
          ; loc
          ; functor_name
          ; arg_modules = args
          ; params
          ; view_functor = _
          ; cut_only
          }
        =
        Queue.dequeue_exn applications
      in
      let viewpoint = with_viewer ~viewer viewpoint in
      let params =
        match params, applied.instance with
        | Some params, _ -> params
        | None, None -> []
        | None, Some { functor_; _ } ->
          (match sealed_param_signatures viewpoint functor_ args with
           | Some params -> params
           | None -> param_signatures ~viewer:viewpoint functor_ args)
      in
      Option.iter
        (zipped params (List.zip_exn args arg_paths))
        ~f:
          (List.iter ~f:(fun ((param, items), (arg, arg_path)) ->
             f
               ~viewpoint
               ~applied:applied.path
               ~path:arg_path
               ~loc
               ~cut_only
               ~param
               ~functor_:functor_name
               (at_end ~viewer arg)
               ~items))
    done
  in
  check viewer.applications;
  (* The roots around it that aren't shared are checked with it. *)
  let rec outside (program : program) =
    Option.iter program.outside ~f:(fun (scope : t) ->
      if not scope.module_.program.shared
      then check scope.module_.program.applications;
      outside scope.module_.program)
  in
  outside t.module_.program;
  !checked
;;

let check_applications_compiled t ~f =
  let viewer = viewer_of t in
  let checked = ref false in
  let check applications =
    while not (Queue.is_empty applications) do
      checked := true;
      let { applied
          ; viewpoint
          ; args = arg_paths
          ; loc
          ; functor_name
          ; arg_modules = args
          ; params = _
          ; view_functor
          ; cut_only
          }
        =
        Queue.dequeue_exn applications
      in
      let viewpoint = with_viewer ~viewer viewpoint in
      let source : Application_functor.t option =
        match view_functor, applied.instance with
        | Some view, _ -> Some (View (at_end ~viewer view))
        | None, None -> None
        | None, Some { functor_; _ } ->
          (match sealed_functor_seal viewpoint functor_ with
           | Some (seal, name) -> Some (Sealed (seal, name))
           | None -> Some (Functor (at_end ~viewer functor_)))
      in
      Option.iter source ~f:(fun source ->
        f
          ~viewpoint
          ~applied:applied.path
          ~loc
          ~cut_only
          ~functor_name
          ~source
          ~args:
            (List.map2_exn args arg_paths ~f:(fun arg arg_path ->
               at_end ~viewer arg, arg_path)))
    done
  in
  check viewer.applications;
  let rec outside (program : program) =
    Option.iter program.outside ~f:(fun (scope : t) ->
      if not scope.module_.program.shared
      then check scope.module_.program.applications;
      outside scope.module_.program)
  in
  outside t.module_.program;
  !checked
;;

let check_with_modules t ~f =
  let viewer = viewer_of t in
  let checked = ref false in
  let check checks =
    while not (Queue.is_empty checks) do
      checked := true;
      let { viewpoint; target; target_items; decl; loc } =
        Queue.dequeue_exn checks
      in
      let viewpoint = with_viewer ~viewer viewpoint in
      match module_at ~viewer viewpoint target with
      | Some target ->
        f ~viewpoint ~target:(`Module (at_end ~viewer target)) ~decl ~loc
      | None ->
        Option.iter target_items ~f:(fun items ->
          f ~viewpoint ~target:(`Items (target, items)) ~decl ~loc)
    done
  in
  check viewer.with_module_checks;
  let rec outside (program : program) =
    Option.iter program.outside ~f:(fun (scope : t) ->
      if not scope.module_.program.shared
      then check scope.module_.program.with_module_checks;
      outside scope.module_.program)
  in
  outside t.module_.program;
  !checked
;;

(* The functor that a signature's item [mty] (elaborated) declares as the member
   [name] of [t]'s module, when [self] is the module's path in the signature: a
   hidden module of [t]'s, made once, with the signature's parameters, and of
   stubs of its result, which it is sealed by. *)
let sig_functor ~viewer t name mty ~self =
  let program = viewer_of viewer in
  let key = { Sig_functor_key.module_ = t.module_.path; name; mty } in
  match
    Option.first_some
      (Map.find program.sig_functors key)
      (Map.find t.module_.program.sig_functors key)
  with
  | Some found -> Some found
  | None ->
    (* Not in a view, where its members would be hidden. *)
    let holder = final ~viewer:program t.module_ in
    (* A module outside the program (the prelude's) is shared: what the program
       makes in it is its own. *)
    let maker = maker ~within:(Some viewer) holder.program in
    (* Numbered within [holder], so the same however the prelude is split. *)
    let stub : Module_path.segment =
      Sig_stub
        ( name
        , List.count
            (modules_seen ~viewer:program holder)
            ~f:(fun (segment, _) ->
              match segment with
              | Sig_stub (name', _) -> String.equal name' name
              | Name _ | Apply _ | Struct_arg _ -> false)
          + 1 )
    in
    let mty =
      map_module_type_paths
        mty
        ~f:
          (substitute
             [ ( Module_path.child self (Name name)
               , Module_path.child holder.path stub )
             ])
    in
    let stub_name = Located.create ~loc:mty.loc name in
    (match
       ( functor_parts mty
       , Interface_stub.of_items
           [ Located.create
               ~loc:mty.loc
               (Module_type.Item.Module (stub_name, mty))
           ]
         |> Option.map
              ~f:
                (List.map ~f:(fun toplevel ->
                   (fst (Toplevel.unattributed toplevel)).txt)) )
     with
     | ( Some (params, result)
       , Some
           [ Functor
               { name = _; params = stub_params; result = stub_result; body }
           ] ) ->
       (* Deduplicate parameter and body names so erroneous signatures with
          duplicate parameter names or parameter/member collisions never ICE. *)
       let dedup_params ps =
         let seen = String.Hash_set.create () in
         List.filter ps ~f:(fun ((param : Name.t), _) ->
           if Hash_set.mem seen param.txt
           then false
           else (
             Hash_set.add seen param.txt;
             true))
       in
       let params = dedup_params params in
       let stub_params = dedup_params stub_params in
       let param_members =
         Member.Hash_set.of_list
           (List.map stub_params ~f:(fun ((param : Name.t), _) ->
              Member_kind.Module, param.txt))
       in
       let body =
         unique_among
           ~path:(Module_path.child holder.path stub)
           param_members
           body
           ~report:(Typecheck_error.explained_by Signature_check)
       in
       let functor_ =
         functor_module
           ?program:maker
           ~add:(fun functor_ -> add_made ~maker holder stub functor_)
           ~segment:stub
           (at_end ~viewer:program holder)
           stub_name
           ~params:stub_params
           ~result:stub_result
           ~body
           ~declared:true
           ~generated_by:None
       in
       (* Unsealed, its parameters are visible to everything matched against
          them. *)
       functor_.seal <- None;
       List.iter params ~f:(fun ((param : Name.t), (mty : Module_type.t)) ->
         match mty.txt with
         | Sig items ->
           (Hashtbl.find_exn functor_.modules (Name param.txt)).sig_
           <- Some (items, [])
         | Path _ | With _ | Functor _ -> ());
       List.iter params ~f:(fun ((param : Name.t), _) ->
         populate_param
           ~viewer:program
           (Hashtbl.find_exn functor_.modules (Name param.txt)));
       program.sig_functors
       <- Map.set program.sig_functors ~key ~data:(functor_, result);
       Queue.enqueue program.unvisited functor_;
       Some (functor_, result)
     | _ -> None)
;;

let declared_functor ~viewer t name mty ~self =
  let viewer_prog = viewer_of viewer in
  (* A view's functor is matched against the signature as its target's. *)
  let t, name =
    match Hashtbl.find t.module_.modules (Name name) with
    | Some module_ when Option.is_some (functor_view module_) ->
      let target = final ~viewer:viewer_prog module_ in
      ( with_viewer ~viewer:viewer_prog (Option.value_exn target.enclosing)
      , last_name target )
    | Some _ | None -> t, name
  in
  Option.map
    (sig_functor ~viewer t name mty ~self)
    ~f:(fun ((functor_ : module_), result) ->
      ( with_viewer ~viewer:viewer_prog (Option.value_exn functor_.enclosing)
      , Module_path.split_last functor_.path |> Option.value_exn |> snd
      , result ))
;;

module Functor_match = struct
  type nonrec t =
    { stub : Module_path.t
    ; params : (string * string * t * Module_type.Item.t list) list
    ; result : t * Module_type.Item.t list
    }
end

(* Its declaration splices, and its modules', forced so that its declarations
   are all there to match. *)
let rec force_includes (module_ : module_) =
  let pending () =
    Queue.find module_.includes ~f:(fun splice ->
      match splice.state with
      | Pending -> true
      | Forcing | Done _ | Failed _ -> false)
  in
  let rec loop () =
    match pending () with
    | None -> ()
    | Some splice ->
      (match force splice with
       | Forced | Failed _ -> loop ()
       | Uses_unfinished -> ())
  in
  loop ();
  Hashtbl.iter module_.modules ~f:force_includes
;;

let functor_match ~viewer t name mty ~self : Functor_match.t option =
  let viewer_prog = viewer_of viewer in
  let%bind.Option functor_ = Hashtbl.find t.module_.modules (Name name) in
  let%bind.Option stub, result = sig_functor ~viewer t name mty ~self in
  let { params; _ } = Option.value_exn stub.functor_ in
  let args =
    List.map params ~f:(fun ((param : Name.t), _) ->
      Hashtbl.find_exn stub.modules (Name param.txt))
  in
  let arg_paths = List.map args ~f:(fun arg -> arg.path) in
  let functor_ =
    let rec follow_to_functor seen (m : module_) =
      if Option.is_some (functor_view m) || Option.is_some m.functor_
      then m
      else (
        let next = followed ~viewer:viewer_prog m in
        if phys_equal next m || List.mem seen next ~equal:phys_equal
        then m
        else follow_to_functor (m :: seen) next)
    in
    follow_to_functor [] functor_
  in
  let%map.Option impl_params, instance =
    match functor_view functor_ with
    | Some (_, view_mty) ->
      let%bind.Option impl_params =
        param_items view_mty ~functor_path:functor_.path ~arg_paths
      in
      let%map.Option () =
        Option.some_if (List.length args = List.length impl_params) ()
      in
      let instance =
        view_instance
          ~within:viewer
          functor_
          args
          ~application:None
          ~checks:false
      in
      impl_params, instance
    | None ->
      let%bind.Option { params = def_params; _ } = functor_.functor_ in
      let impl_params =
        Option.value_or_thunk
          (sealed_param_signatures viewer functor_ args)
          ~default:(fun () ->
            if List.length args = List.length def_params
            then param_signatures ~viewer functor_ args
            else [])
      in
      if List.length args <> List.length impl_params
      then None
      else (
        let instance =
          instantiate
            ~within:viewer
            functor_
            args
            ~application:None
            ~checks:false
        in
        force_includes instance;
        Some (impl_params, instance))
  in
  let substitution =
    List.map args ~f:(fun arg -> arg.path, arg.path)
    @ [ stub.path, instance.path ]
  in
  { Functor_match.stub = stub.path
  ; params =
      List.map2_exn
        params
        (List.zip_exn args impl_params)
        ~f:(fun ((param : Name.t), _) (arg, (impl_param, items)) ->
          param.txt, impl_param, at_end ~viewer:viewer_prog arg, items)
  ; result =
      ( at_end ~viewer:viewer_prog instance
      , map_item_paths result ~f:(substitute substitution) )
  }
;;

module Compiled_functor_match = struct
  type scope = t

  type t =
    { stub_params : (string * scope) list
    ; impl_source : Application_functor.t
    ; impl_param_names : string list
    ; instance : scope
    }
end

let functor_match_compiled ~viewer t name ~(params : Compiled_sig.Param.t list)
  : Compiled_functor_match.t option
  =
  let viewer_prog = viewer_of viewer in
  let%bind.Option hooks = viewer_prog.compiled in
  let%bind.Option functor_ = Hashtbl.find t.module_.modules (Name name) in
  let functor_ =
    let rec follow_to_functor seen (m : module_) =
      if Option.is_some (functor_view m) || Option.is_some m.functor_
      then m
      else (
        let next = followed ~viewer:viewer_prog m in
        if phys_equal next m || List.mem seen next ~equal:phys_equal
        then m
        else follow_to_functor (m :: seen) next)
    in
    follow_to_functor [] functor_
  in
  let impl_param_names =
    match functor_.functor_, functor_view functor_ with
    | Some { params = def_params; _ }, _ ->
      Some (List.map def_params ~f:(fun ((p : Name.t), _) -> p.txt))
    | None, Some (_, view_mty) ->
      Option.map (functor_parts view_mty) ~f:(fun (ps, _) ->
        List.map ps ~f:(fun ((p : Name.t), _) -> p.txt))
    | None, None -> None
  in
  let%bind.Option impl_param_names in
  if List.length impl_param_names <> List.length params
  then None
  else (
    let holder = final ~viewer:viewer_prog t.module_ in
    let maker = maker ~within:(Some viewer) holder.program in
    let stub_prog = Option.value maker ~default:holder.program in
    let stub : Module_path.segment =
      Sig_stub
        ( name
        , List.count
            (modules_seen ~viewer:viewer_prog holder)
            ~f:(fun (segment, _) ->
              match segment with
              | Sig_stub (name', _) -> String.equal name' name
              | Name _ | Apply _ | Struct_arg _ -> false)
          + 1 )
    in
    let stub_mod =
      create
        ~path:(Module_path.child holder.path stub)
        ~loc:Loc.none
        ~enclosing:(Some (at_end ~viewer:viewer_prog holder))
        ~splice:None
        ~program:stub_prog
        ~warnings:holder.warnings
        ()
    in
    add_made ~maker holder stub stub_mod;
    let rev_earlier_params = ref [] in
    let rev_earlier_paths = ref [] in
    let stub_params =
      List.map params ~f:(fun (p : Compiled_sig.Param.t) ->
        let p_mod =
          create
            ~path:(Module_path.child stub_mod.path (Name p.name))
            ~loc:p.loc
            ~enclosing:(Some (at_end ~viewer:viewer_prog stub_mod))
            ~splice:None
            ~program:stub_prog
            ~warnings:stub_mod.warnings
            ()
        in
        let inst_sig =
          hooks.instantiate_functor_result
            ~viewpoint:(at_end ~viewer:viewer_prog stub_mod)
            (List.rev !rev_earlier_params)
            p.sig_
            ~args:(List.rev !rev_earlier_paths)
            ~target:p_mod.path
        in
        p_mod.param <- Some { populated = false };
        p_mod.compiled_seal <- Some inst_sig;
        Hashtbl.set stub_mod.modules ~key:(Name p.name) ~data:p_mod;
        Hashtbl.set stub_mod.members ~key:(Module, p.name) ~data:None;
        populate_param ~viewer:viewer_prog p_mod;
        rev_earlier_params := p :: !rev_earlier_params;
        rev_earlier_paths := p_mod.path :: !rev_earlier_paths;
        p.name, p_mod)
    in
    let args = List.map stub_params ~f:snd in
    let%map.Option impl_source, instance =
      match functor_view functor_ with
      | Some _ ->
        let instance =
          view_instance
            ~within:viewer
            functor_
            args
            ~application:None
            ~checks:false
        in
        Some
          ( Application_functor.View (at_end ~viewer:viewer_prog functor_)
          , instance )
      | None ->
        let source =
          match sealed_functor_seal viewer functor_ with
          | Some (seal, sname) -> Application_functor.Sealed (seal, sname)
          | None ->
            Application_functor.Functor (at_end ~viewer:viewer_prog functor_)
        in
        let instance =
          instantiate
            ~within:viewer
            functor_
            args
            ~application:None
            ~checks:false
        in
        force_includes instance;
        Some (source, instance)
    in
    { Compiled_functor_match.stub_params =
        List.map stub_params ~f:(fun (pname, pmod) ->
          pname, at_end ~viewer:viewer_prog pmod)
    ; impl_source
    ; impl_param_names
    ; instance = at_end ~viewer:viewer_prog instance
    })
;;

let first_emitted t ~from =
  match t.module_.instance with
  | Some ({ emitted = false; cut = false; _ } as instance)
    when Option.equal phys_equal t.module_.program.top from.module_.program.top
    ->
    instance.emitted <- true;
    true
  | Some _ | None -> false
;;

let in_instance t =
  let rec in_instance (module_ : module_) =
    Option.is_some module_.instance
    ||
    match module_.enclosing with
    | Some enclosing -> in_instance enclosing.module_
    | None -> false
  in
  in_instance t.module_
;;

(* The canonical name [name] with its module's path mapped by [f]. *)
let map_name (name : Canonical_name.t) ~f =
  { name with module_ = f name.module_ }
;;

(* The modules along [path] from its root, innermost last, with [viewer]'s
   program's instances. *)
let modules_along t (path : Module_path.t) =
  match root_of t path with
  | None -> []
  | Some root ->
    let rec go (module_ : module_) = function
      | [] -> []
      | segment :: rest ->
        (match find_sub ~viewer:(viewer_of t) module_ segment with
         | Some sub -> (sub, rest) :: go sub rest
         | None -> [])
    in
    go root (Option.value_exn (Module_path.chop_prefix path ~prefix:root.path))
;;

let instance_origin t (canonical : Canonical_name.t) =
  let%map.Option module_, { functor_; args; _ }, rest =
    List.rev (modules_along t canonical.module_)
    |> List.find_map ~f:(fun ((module_ : module_), rest) ->
      Option.map module_.instance ~f:(fun instance -> module_, instance, rest))
  in
  let { params; _ } = Option.value_exn functor_.functor_ in
  let substitution =
    List.map2_exn params args ~f:(fun ((param : Name.t), _) arg ->
      child functor_ (Name param.txt), arg.path)
    @ [ functor_.path, module_.path ]
  in
  ( { canonical with module_ = Module_path.append functor_.path rest }
  , fun con ->
      let renamed =
        map_name con ~f:(fun path -> Module_path.substitute path substitution)
      in
      Option.some_if (not (Canonical_name.equal renamed con)) renamed )
;;

let is_cut t =
  match t.module_.instance with
  | Some { cut; _ } -> cut
  | None -> false
;;

let in_cut_instance t name =
  List.exists
    (modules_along t name.Canonical_name.module_)
    ~f:(fun ((module_ : module_), _) ->
      match module_.instance with
      | Some { cut; _ } -> cut
      | None -> false)
;;

let runs t = not (is_generic t.module_)

let names_functor t path =
  match find_module ~functor_ok:true t path ~loc:Loc.none with
  | Ok module_ -> Option.is_some (arity module_)
  | Error _ -> false
;;

let loc t = t.module_.loc
let in_cut t = module_in_cut (final ~viewer:(viewer_of t) t.module_)

let has_cut_argument t =
  let rec go (module_ : module_) =
    (match module_.instance with
     | Some { args; _ } -> List.exists args ~f:module_in_cut
     | None -> false)
    ||
    match module_.enclosing with
    | Some enclosing -> go enclosing.module_
    | None -> false
  in
  go t.module_
;;

let in_functor_body t =
  let rec go (module_ : module_) =
    Option.is_some module_.functor_
    || (match module_.instance with
        | Some { args; _ } -> List.exists args ~f:go
        | None -> false)
    ||
    match module_.enclosing with
    | Some enclosing -> go enclosing.module_
    | None -> false
  in
  go t.module_
;;

let param_of t =
  let rec go (module_ : module_) =
    match module_.enclosing with
    | None -> None
    | Some enclosing ->
      (match
         enclosing.module_.functor_, Module_path.split_last module_.path
       with
       | Some { params; _ }, Some (_, Name name)
         when List.exists params ~f:(fun ((param : Name.t), _) ->
                String.equal param.txt name) -> Some module_.path
       | _ -> go enclosing.module_)
  in
  go t.module_
;;

let is_within t ~outer =
  let rec go (m : module_) =
    phys_equal m outer.module_
    ||
    match m.enclosing with
    | Some e -> go e.module_
    | None -> false
  in
  go t.module_
;;

(* Whether [t] is in the module enclosing [module_]. *)
let within_enclosing t (module_ : module_) =
  Option.exists module_.enclosing ~f:(fun outer -> is_within t ~outer)
;;

let find_type t path ~loc ~unbound =
  let crossed = Crossed.create () in
  match%bind.Result find_path ~crossed t Type path ~loc ~unbound with
  | Found name, None ->
    Ok
      ( name
      , Option.value
          (List.find_map crossed.through ~f:(fun (module_, rest) ->
             if is_instance_param module_ && within_enclosing t module_
             then
               Option.map (Path.names rest) ~f:(fun names ->
                 Option.value_exn
                   (Canonical_name.of_path
                      (Module_path.append module_.path (names_segments names))))
             else None))
          ~default:name )
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked -> Error (unbound_head t Type path ~loc ~unbound ~blocked)
;;

module Param_type = struct
  type nonrec t =
    { canonical : Canonical_name.t
    ; generic : Canonical_name.t
    ; instance : t
    ; functor_ : t
    }
end

let rename_in_instance ~functor_ ~instance namespace name =
  let full = Canonical_name.path name in
  let%bind.Option rest =
    Module_path.chop_prefix full ~prefix:functor_.module_.path
  in
  let%bind.Option segments =
    Path.written_segments
      { full with segments = rest }
      ~arg:Decl_path.of_module_path
  in
  let%bind.Option path =
    match segments with
    | [] -> None
    | _ :: _ -> Some (Decl_path.Path segments)
  in
  let unbound path = not_in_scope path in
  match (namespace : Namespace.t) with
  | Type ->
    Result.ok (find_type instance path ~loc:Loc.none ~unbound)
    |> Option.map ~f:snd
  | _ -> Result.ok (find instance namespace path ~loc:Loc.none ~unbound)
;;

let through_param t name =
  let full = Canonical_name.path name in
  let segments = full.segments in
  let rec go i =
    if i >= List.length segments
    then None
    else (
      match module_at t { full with segments = List.take segments i } with
      | None -> None
      | Some module_ when is_instance_param module_ ->
        let instance =
          at_end
            ~viewer:(viewer_of t)
            (Option.value_exn module_.enclosing).module_
        in
        let functor_ =
          at_end
            ~viewer:(viewer_of t)
            (Option.value_exn instance.module_.instance).functor_
        in
        let%bind.Option written =
          Path.written_segments
            { full with segments = List.drop segments (i - 1) }
            ~arg:Decl_path.of_module_path
        in
        let path = Decl_path.Path written in
        let find t = find t Type path ~loc:Loc.none ~unbound:not_in_scope in
        (match find instance, find functor_ with
         | Ok canonical, Ok generic ->
           Some { Param_type.canonical; generic; instance; functor_ }
         | Error _, _ | _, Error _ -> None)
      | Some _ -> go (i + 1))
  in
  (* Only an instance's parameter is reached through an application. *)
  if List.exists segments ~f:(function
       | Module_path.Segment.Apply _ -> true
       | Name _ | Struct_arg _ | Sig_stub _ -> false)
  then go 1
  else None
;;

(* The instances [module_] is in, innermost first. *)
let instance_levels (module_ : module_) =
  let rec go (module_ : module_) =
    (match module_.instance with
     | Some { functor_; args; _ } ->
       let params =
         match functor_.functor_ with
         | Some { params; _ } ->
           List.map2_exn params args ~f:(fun ((param : Name.t), _) arg ->
             param.txt, arg.path)
         | None -> []
       in
       [ { Instance_paths.Level.instance_path = module_.path
         ; functor_path = functor_.path
         ; params
         }
       ]
     | None -> [])
    @
    match module_.enclosing with
    | Some enclosing -> go enclosing.module_
    | None -> []
  in
  go module_
;;

let body_relative t name =
  Instance_paths.unsubstitute_name (instance_levels t.module_) name
;;

let body_relative_path t path =
  Instance_paths.unsubstitute (instance_levels t.module_) path
;;

let body_relative_module t = body_relative_path t t.module_.path

let body_paths t path =
  Instance_paths.body_paths (instance_levels t.module_) path
;;

let in_body t name =
  match instance_levels t.module_ with
  | [] -> None
  | levels ->
    let%map.Option body =
      module_at t (Instance_paths.unsubstitute levels t.module_.path)
    in
    ( Instance_paths.unsubstitute_name levels name
    , at_end ~viewer:(viewer_of t) body
    , Instance_paths.resubstitute_name levels )
;;

let body_scope (t : t) =
  match instance_levels t.module_ with
  | [] -> None
  | levels ->
    let%map.Option body =
      module_at t (Instance_paths.unsubstitute levels t.module_.path)
    in
    let position : Position.t =
      match t.position, t.module_.instance, body.functor_ with
      | At (i :: rest), Some _, Some { params; _ } ->
        At ((i + List.length params) :: rest)
      | (At _ | End), _, _ -> t.position
    in
    { t with module_ = body; position; layer = layer_of (viewer_of t) body }
;;

let innermost_instance t =
  let rec go (module_ : module_) =
    match module_.instance with
    | Some { functor_; _ } -> Some (module_.path, functor_.path)
    | None ->
      Option.bind module_.enclosing ~f:(fun enclosing -> go enclosing.module_)
  in
  go t.module_
;;

let instance_param_module (module_ : module_) =
  let rec go (m : module_) =
    if is_instance_param m
    then Some m
    else Option.bind m.enclosing ~f:(fun enclosing -> go enclosing.module_)
  in
  go module_
;;

let instance_param_at t path =
  let%bind.Option module_ = module_at t path in
  let%map.Option param = instance_param_module module_ in
  param.path
;;

let instance_of_param t path =
  let%bind.Option module_ = module_at t path in
  let%bind.Option param = instance_param_module module_ in
  let%map.Option enclosing = param.enclosing in
  enclosing.module_.path
;;

let force_body_splice (splice : splice) =
  let t = splice.scope in
  match instance_levels t.module_ with
  | [] -> ()
  | levels ->
    Option.iter
      (module_at t (Instance_paths.unsubstitute levels t.module_.path))
      ~f:(fun body ->
        let force_if_pending (s : splice) =
          match s.state with
          | Pending ->
            (match force s with
             | Forced | Failed _ | Uses_unfinished -> ())
          | Forcing | Done _ | Failed _ -> ()
        in
        match splice.into with
        | Into_module name ->
          Option.iter (Hashtbl.find body.modules (Name name)) ~f:(fun sub ->
            Option.iter sub.splice ~f:force_if_pending)
        | Into_type decl ->
          Option.iter
            (Hashtbl.find body.definitions decl.name.txt)
            ~f:force_if_pending
        | Into_include _ ->
          Queue.iter body.includes ~f:(fun (s : splice) ->
            match s.into with
            | Into_include _ when Loc.equal s.loc splice.loc ->
              force_if_pending s
            | Into_include _ | Into_module _ | Into_type _ -> ()))
;;

let instance_arg_path (t : t) =
  (instance_arg ~viewer:(viewer_of t) t.module_).path
;;

let is_instance_param (t : t) = Option.is_some (instance_param_module t.module_)
let module_type_work = work
let find_module_type = named_sig

let find_module_ordered ?(functor_ok = false) t path ~loc =
  let crossed = Crossed.create () in
  let%map.Result m =
    find_module ~crossed ~functor_ok ~modules_ordered:true t path ~loc
  in
  at_end ~viewer:(viewer_of t) m, crossed_views ~crossed
;;

let find_type_ordered t path ~loc ~unbound =
  find_ordered ~modules_ordered:true t Type path ~loc ~unbound
;;

let functor_definition (t : t) =
  let m = followed t.module_ in
  match m.functor_, m.enclosing with
  | Some { params; result; _ }, Some enclosing ->
    Some (enclosing, params, result)
  | _ -> None
;;

let type_in_module ~viewpoint ~target name =
  let%map.Option _, loc = type_in_real_module viewpoint target.module_ name in
  let target_mod = followed target.module_ in
  Canonical_name.create target_mod.path name, loc
;;

let submodule_in_module ~viewpoint ~target name =
  let sub_path = Module_path.child target.module_.path (Name name) in
  match find_module viewpoint (Resolved_module sub_path) ~loc:Loc.none with
  | Ok m -> Some (at_end ~viewer:(viewer_of viewpoint) m)
  | Error _ -> None
;;
