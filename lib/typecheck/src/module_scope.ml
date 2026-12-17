open! Import
open Syntax
module Namespace = Namespace

module Default_macro_state = struct
  type t =
    | Pending
    | Forcing
    | Done of Interpreter.Value.t
    | Failed of Error_sink.Reported.t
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
    | Described (* Which makes it a view, as a sealed alias is. *)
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
  ; mutable alias : alias option
  ; mutable seal : seal option
  ; module_types : (Loc.t * Module_type.t * t) String.Table.t
  ; program : program
  ; warnings : Warning.Settings.t (* At its start. *)
  ; mutable functor_ : functor_ option
  ; mutable implicit_module : implicit_module_info option
  ; mutable instance : instance option
  ; mutable declared : declared option
  ; mutable compiled_seal : Compiled_sig.t option
  ; macro_depth : int
  ; macro_step : int list
  ; mutable unfinished_values : int
  (* Of its declared values and those of the modules in it, not yet inferred. *)
  }

and implicit_module_info =
  { type_params : Type_decl.Param.t Located.t list
  ; fallback : bool
  ; implicit_params : Implicit_param.t list
  ; mty : Module_type.t option
  ; rhs : Implicit_module_rhs.t option
  ; compiled_item : Compiled_sig.Implicit_module.t option
  ; decl_scope : t
  }

(* What a sealed module's signature is. *)
and seal =
  | Written_seal of Module_type.t * t (* And where the module is declared. *)
  | Compiled_seal of Compiled_sig.t
(* Instantiated: of a module of a view, its view's signature's. *)

(* A functor: its module holds its parameters, then its body, checked once with
   the parameters' types abstract. *)
and functor_ =
  { params : (Name.t * Module_type.t) list
  ; result : Module_type.t option
  ; body : Toplevel.t list
  ; compiled : Compiled_sig.t option
  (* Declared by a signature's functor item: [body] is empty. *)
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

(* A module made of its signature's items, declared when first opened. *)
and declared =
  { kind : declared_kind
  ; mutable populated : bool
  }

and declared_kind =
  | Param (* A functor's parameter. *)
  | Interface (* Known by its interface only: see [Interface_stub]. *)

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
      (* Of a check of a part of a [shared] root (a prelude unit): what the
         checker makes in the shared modules while checking it. *)
  ; hooks : compiled_hooks option
      (* Of the check viewing it, if its program has none: of another program
         viewing a [shared] root. *)
  ; argument_views : argument_view list
  }

and argument_view =
  { arg : Module_path.t
  ; seen_from : t
  }

and entry =
  | Written of
      { toplevel : Toplevel.t
      ; scope : t
      ; generated_by : splice option
      }
  | Included of splice

and default_macro =
  { macro : Macro.t
  ; loc : Loc.t
  ; scope : t
  ; step : int list
  ; mutable state : Default_macro_state.t
  }

and splice_kind =
  | Expr_splice of
      { expr : Expr.t
      ; defaults : default_macro list
      ; depth : int
      }
  | Macro_apply of
      { macro : Macro.t
      ; item : Toplevel.t
      ; defaults : default_macro list
      ; depth : int
      }
  | Macro_include_apply of
      { macro : Macro.t
      ; items : Toplevel.t list
      ; defaults : default_macro list
      ; depth : int
      }
  | Macro_default_eval of default_macro
  | Macro_default_apply of
      { default : default_macro
      ; rest_defaults : default_macro list
      ; items : Toplevel.t list
      ; depth : int
      }
  | Macro_apply_rest of
      { macros : (Macro.t * Loc.t) list
      ; items : Toplevel.t list
      ; defaults : default_macro list
      ; depth : int
      }

and splice =
  { kind : splice_kind
  ; toplevel : Toplevel.t
  ; loc : Loc.t
  ; scope : t (* Where it is written, at its position. *)
  ; step : int list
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
  { declare : t -> Toplevel.t -> generated_by:splice option -> unit -> unit
  ; force : splice -> (Toplevel.t list, Force_error.t) Result.t
  ; report : Typecheck_error.t -> Error_sink.Reported.t
  ; report_always : Typecheck_error.t -> Error_sink.Reported.t
      (* Even from an instance, whose errors are muted. *)
  ; outside : t option (* The root's enclosing scope. *)
  ; instances : module_ Queue.t (* Made, in order. *)
  ; implicit_uses :
      (Position.t
      * [ `Instance of module_ | `Specialization of Canonical_name.t ])
        Queue.t
        Module_path.Table.t
  ; applications : application Queue.t (* Not yet checked. *)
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
  ; populated : Module_path.Hash_set.t
  ; units : Module_path.Hash_set.t
  (* Modules whose modules are the units of a library: each sees all the others,
     whatever their order. *)
  }

and compiled_hooks =
  { compile_seal : t -> Compiled_sig.t option
  ; seal_pending : t -> bool
  ; declare_item : t -> Compiled_sig.Item.t -> unit
  ; instantiate :
      Compiled_sig.Param.t list
      -> Compiled_sig.t
      -> args:Module_path.t list
      -> target:Module_path.t
      -> Compiled_sig.t
  ; expand_aliases : viewpoint:t -> Compiled_sig.t -> Compiled_sig.t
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
  ; view_functor : module_ option
  ; cut_only : bool
  (* Not checked, as made by an instance's code, but for arguments in an
     instance cut short, which none of its uses could see the values of. *)
  }

module Splice = struct
  type nonrec t = splice

  module Default_macro = struct
    type t = default_macro

    type state = Default_macro_state.t =
      | Pending
      | Forcing
      | Done of Interpreter.Value.t
      | Failed of Error_sink.Reported.t

    let macro (t : t) = t.macro
    let loc (t : t) = t.loc
    let scope (t : t) = t.scope
    let step (t : t) = t.step
    let state (t : t) = t.state
    let set_state (t : t) state = t.state <- state
  end

  module Kind = struct
    type t = splice_kind =
      | Expr_splice of
          { expr : Expr.t
          ; defaults : Default_macro.t list
          ; depth : int
          }
      | Macro_apply of
          { macro : Macro.t
          ; item : Toplevel.t
          ; defaults : Default_macro.t list
          ; depth : int
          }
      | Macro_include_apply of
          { macro : Macro.t
          ; items : Toplevel.t list
          ; defaults : Default_macro.t list
          ; depth : int
          }
      | Macro_default_eval of Default_macro.t
      | Macro_default_apply of
          { default : Default_macro.t
          ; rest_defaults : Default_macro.t list
          ; items : Toplevel.t list
          ; depth : int
          }
      | Macro_apply_rest of
          { macros : (Macro.t * Loc.t) list
          ; items : Toplevel.t list
          ; defaults : Default_macro.t list
          ; depth : int
          }
  end

  let kind (t : t) = t.kind
  let step (t : t) = t.step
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
let instance_count t = Queue.length t.module_.program.instances

let last_name (module_ : module_) =
  match Module_path.split_last module_.path with
  | Some (_, segment) -> Module_path.Segment.name segment
  | None -> raise_s [%message "Module_scope.last_name: a root module"]
;;

let path t = t.module_.path

let encloses t name =
  Module_path.is_prefix name.Canonical_name.module_ ~prefix:(path t)
;;

module Layer = struct
  type t = program
end

let rec is_outer_program ~(viewer : program) (target : program) =
  let outside =
    match viewer.top with
    | Some top
      when (not (phys_equal top.program viewer)) && not top.program.shared ->
      top.program.outside
    | _ -> viewer.outside
  in
  match outside with
  | None -> false
  | Some outside ->
    let out_prog = outside.module_.program in
    phys_equal out_prog target
    || (Option.is_some out_prog.top
        && Option.equal phys_equal out_prog.top target.top)
    || is_outer_program ~viewer:out_prog target
;;

let viewer_of (t : t) =
  match t.layer with
  | Some layer
    when t.module_.program.shared
         || is_outer_program ~viewer:layer t.module_.program -> layer
  | Some _ | None -> t.module_.program
;;

let layer_of (viewer : program) (module_ : module_) =
  Option.some_if
    ((module_.program.shared
      && (not viewer.shared)
      && Option.equal phys_equal viewer.top module_.program.top)
     || ((not viewer.shared) && is_outer_program ~viewer module_.program))
    viewer
;;

let with_viewer ~(viewer : program) (t : t) =
  let replaced_layer =
    match t.layer with
    | None -> true
    | Some existing -> is_outer_program ~viewer existing
  in
  let t =
    if replaced_layer then { t with layer = layer_of viewer t.module_ } else t
  in
  if replaced_layer || Option.is_none t.hooks
  then (
    match viewer.compiled with
    | Some _ as hooks -> { t with hooks }
    | None -> t)
  else t
;;

let at_end ?viewer module_ =
  let layer = Option.bind viewer ~f:(fun viewer -> layer_of viewer module_) in
  { module_
  ; position = End
  ; warnings = module_.warnings
  ; hidden = None
  ; layer
  ; hooks = Option.bind viewer ~f:(fun (viewer : program) -> viewer.compiled)
  ; argument_views = []
  }
;;

(* The compiled signatures of the check viewing [t]. *)
let hooks_of (t : t) =
  match (viewer_of t).compiled with
  | Some _ as hooks -> hooks
  | None -> t.hooks
;;

let hooks_exn (t : t) =
  match hooks_of t with
  | Some hooks -> hooks
  | None ->
    raise_s
      [%message
        "Module_scope: no check viewing"
          ~module_:(t.module_.path : Module_path.t)]
;;

(* [module_]'s end, as the check viewing [t] sees it. *)
let at_end_from (t : t) module_ =
  { (at_end ~viewer:(viewer_of t) module_) with hooks = hooks_of t }
;;

let warnings (t : t) = t.warnings

module Compiled_hooks = struct
  type scope = t

  type nonrec t = compiled_hooks =
    { compile_seal : scope -> Compiled_sig.t option
    ; seal_pending : scope -> bool
    ; declare_item : scope -> Compiled_sig.Item.t -> unit
    ; instantiate :
        Compiled_sig.Param.t list
        -> Compiled_sig.t
        -> args:Module_path.t list
        -> target:Module_path.t
        -> Compiled_sig.t
    ; expand_aliases : viewpoint:scope -> Compiled_sig.t -> Compiled_sig.t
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

let instantiate_functor_result
  (hooks : compiled_hooks)
  ~viewpoint
  params
  result
  ~args
  ~target
  =
  hooks.instantiate params result ~args ~target
  |> hooks.expand_aliases ~viewpoint
;;

let create_layer ?compiled (t : t) ~declare ~owns ~made ~import : Layer.t =
  let applications =
    Queue.filter t.module_.program.applications ~f:(fun application ->
      owns application.viewpoint.module_.path)
  in
  { t.module_.program with
    declare
  ; shared = false
  ; foreign = made
  ; import
  ; compiled
  ; owns = Some owns
  ; populated = Module_path.Hash_set.create ()
  ; instances = Queue.create ()
  ; implicit_uses = Module_path.Table.create ()
  ; applications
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
  | None, (Name _ | Apply _ | Struct_arg _) ->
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

let create
  ?alias
  ?(macro_depth = 0)
  ?(macro_step = [])
  ~path
  ~loc
  ~enclosing
  ~splice
  ~program
  ~warnings
  ()
  =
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
  ; module_types = String.Table.create ()
  ; program
  ; warnings
  ; functor_ = None
  ; implicit_module = None
  ; instance = None
  ; declared = None
  ; compiled_seal = None
  ; unfinished_values = 0
  ; macro_depth
  ; macro_step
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
    ; instances = Queue.create ()
    ; implicit_uses = Module_path.Table.create ()
    ; applications = Queue.create ()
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
    ; populated = Module_path.Hash_set.create ()
    ; units = Module_path.Hash_set.create ()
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

let rec written_declarations entries ~f =
  Queue.to_list entries
  |> List.concat_map ~f:(function
    | Written { toplevel; scope; _ } -> [ f scope toplevel ]
    | Included splice ->
      (match splice.into with
       | Into_include entries -> written_declarations entries ~f
       | Into_module _ | Into_type _ -> []))
;;

let declarations_of entries = written_declarations entries ~f:(fun _ t -> t)
let declarations t = declarations_of t.module_.entries

(* The members [toplevel] adds to the module it is in. *)
let rec members (toplevel : Toplevel.t) : (Member.t * Name.t) list =
  let member namespace (name : Name.t) =
    (Member_kind.Member namespace, name.txt), name
  in
  match toplevel.txt with
  | Attributed (toplevel, _) -> members toplevel
  | Let (name, _, _, _, _)
  | Let_nonrec (name, _, _, _, _)
  | Let_mut (name, _, _)
  | External { name; _ } -> [ member Value name ]
  | Type { name; params = _; kind; nonrec_ = _ } ->
    member Type name
    ::
    (let rec kind_members : Type_decl.Kind.t -> _ = function
       | Alias _ | Abstract | Abstract_unsized | Splice _ -> []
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
  | Implicit_module { name; rhs; _ } ->
    ((Module, name.txt), name)
    ::
    (match rhs with
     | Implicit_apply { args; _ } ->
       List.filter_mapi args ~f:(fun i (arg : Module_arg.t) ->
         match arg with
         | Arg_path _ -> None
         | Arg_struct _ ->
           let arg_name =
             { name with
               txt = Module_path.Segment.to_string (Struct_arg (name.txt, i))
             }
           in
           Some ((Member_kind.Module, arg_name.txt), arg_name))
     | Implicit_struct _ | Implicit_alias _ -> [])
  | Expect_test _
  | Bench _
  | Include _
  | Attribute _
  | Apply _
  | Include_apply _
  | Default_apply _
  | Apply_rest _ -> []
;;

(* Checks [written]'s type/functor parameters and member uniqueness against
   [is_taken], reporting violations via [report] and returning the filtered
   toplevel (dropping duplicate constructors/fields on [Type] or duplicate
   parameters on [Functor]/[Implicit_module]), or [None] if the item itself
   should be dropped. *)
let filter_written ~path ~is_taken ~report (written : Toplevel.t)
  : Toplevel.t option
  =
  let error ~loc kind =
    report (Typecheck_error.create ~loc kind);
    None
  in
  let toplevel, _ = Toplevel.unattributed written in
  let params_unique =
    match toplevel.txt with
    | Type decl ->
      let type_name =
        Canonical_name.to_string (member_string path decl.name.txt)
      in
      (match
         Option.first_some
           (Type_decl_check.abstract_unsized ~type_name decl)
           (Type_decl_check.param_error ~type_name decl)
       with
       | Some err ->
         report err;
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
    | Attribute _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> Some ()
    | Implicit_module { name; type_params; _ } ->
      let seen = String.Hash_set.create () in
      let dup =
        List.find_map
          type_params
          ~f:(fun (param : Type_decl.Param.t Located.t) ->
            let pname = Type_decl.Param.name param.txt in
            if Hash_set.strict_add seen pname
               |> Hash_set.Ok_or_duplicate.is_duplicate
            then
              Some
                (Typecheck_error.create
                   ~loc:param.loc
                   (Duplicate_type_parameter
                      { type_name = name.txt; param = pname }))
            else None)
      in
      (match dup with
       | Some err ->
         report err;
         None
       | None -> Some ())
  in
  let%bind.Option () = params_unique in
  let added = Member.Hash_set.create () in
  let duplicates =
    List.filter (members toplevel) ~f:(fun (member, _) ->
      is_taken member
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
    let kept (name, _) =
      not (List.exists duplicates ~f:(fun (_, at) -> phys_equal at name))
    in
    let rec kept_kind : Type_decl.Kind.t -> Type_decl.Kind.t = function
      | Variant constructors -> Variant (List.filter constructors ~f:kept)
      | Record fields -> Record (List.filter fields ~f:kept)
      | Malformed kind -> Malformed (kept_kind kind)
      | (Alias _ | Abstract | Abstract_unsized | Splice _) as kind -> kind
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
      | Implicit_module _
      | Expect_test _
      | Bench _
      | Include _
      | Attributed _
      | Attribute _
      | Apply _
      | Include_apply _
      | Default_apply _
      | Apply_rest _ ) ) ->
    (* Their only member, if any, is their name. *)
    assert false
  | [], _ ->
    let dedup_module_params sub_name params =
      let seen = String.Hash_set.create () in
      List.filter params ~f:(fun ((param : Name.t), _) ->
        if Hash_set.strict_add seen param.txt
           |> Hash_set.Ok_or_duplicate.is_duplicate
        then (
          ignore
            (error
               ~loc:param.loc
               (Member_kind.duplicate
                  Module
                  (member_string
                     (Module_path.child path (Name sub_name))
                     param.txt))
             : unit option);
          false)
        else true)
    in
    Some
      (Toplevel.map_unattributed written ~f:(fun toplevel ->
         match toplevel.txt with
         | Functor { name; params; result; body } ->
           { toplevel with
             txt =
               Toplevel.Functor
                 { name
                 ; params = dedup_module_params name.txt params
                 ; result
                 ; body
                 }
           }
         | Implicit_module { name; type_params; implicit_params; mty; rhs } ->
           { toplevel with
             txt =
               Toplevel.Implicit_module
                 { name
                 ; type_params
                 ; implicit_params =
                     dedup_module_params name.txt implicit_params
                 ; mty
                 ; rhs
                 }
           }
         | Let _
         | Let_nonrec _
         | Let_mut _
         | Type _
         | Exception _
         | External _
         | Malformed_exception _
         | Module _
         | Sealed_module _
         | Module_alias _
         | Module_type _
         | Module_splice _
         | Module_apply _
         | Expect_test _
         | Bench _
         | Include _
         | Attributed _
         | Attribute _
         | Apply _
         | Include_apply _
         | Default_apply _
         | Apply_rest _ -> toplevel))
;;

let rec in_instance_module (module_ : module_) =
  Option.is_some module_.instance
  || Option.exists module_.enclosing ~f:(fun enclosing ->
    in_instance_module enclosing.module_)
;;

(* [scope], for the signature of its module [name]: as in OCaml, a module isn't
   recursive, so its signature doesn't see it. *)
let unrecursive scope (name : Name.t) =
  { scope with hidden = Some (Member_kind.Module, name.txt) }
;;

let submodule
  ?alias
  ?program
  ?add
  ?(segment : Module_path.segment option)
  ?(macro_depth = 0)
  ?(macro_step = [])
  (scope : t)
  (name : Name.t)
  ~splice
  =
  let segment = Option.value segment ~default:(Name name.txt) in
  let module_ =
    create
      ?alias
      ~macro_depth
      ~macro_step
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
  Located.create ~loc:name.loc (Toplevel.Sealed_module (name, mty, Struct []))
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

(* Adds [toplevels] to [module_], in place of the include [parent] if given: all
   of them and their modules, then declares them, then runs the checks their
   declarations return, which may name any of them. *)
let rec register
  ?(before_checks = Fn.id)
  ?(depth = 0)
  ?(step = [])
  ?(outer_defaults = [])
  ?report
  module_
  toplevels
  ~parent
  ~generated_by
  =
  let report =
    Option.value report ~default:(fun error ->
      ignore (module_.program.report error : Error_sink.Reported.t))
  in
  let declarations = Queue.create () in
  register_into
    ~declarations
    ~depth
    ~step
    ~outer_defaults
    ~report
    module_
    toplevels
    ~parent
    ~generated_by;
  let checks =
    Queue.to_list declarations |> List.map ~f:(fun declare -> declare ())
  in
  before_checks ();
  List.iter checks ~f:(fun check -> check ())

and register_into
  ~declarations
  ?(depth = 0)
  ?(step = [])
  ?(outer_defaults = [])
  ~report
  module_
  toplevels
  ~parent
  ~generated_by
  =
  let report_for_module error =
    if not (in_instance_module module_) then report error
  in
  let is_taken (member : Member.t) =
    Hashtbl.mem module_.members member
    ||
    match member, module_.instance with
    | (Module, name), Some inst -> Hashtbl.mem inst.params name
    | _ -> false
  in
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
  let enqueue_include_splice ~kind ~toplevel ~loc ~scope ~step =
    let splice =
      { kind
      ; toplevel
      ; loc
      ; scope
      ; step
      ; into = Into_include (Queue.create ())
      ; state = Pending
      }
    in
    Queue.enqueue into (Included splice);
    Queue.enqueue module_.includes splice
  in
  let is_plain_default_item (written : Toplevel.t) =
    let tl, attrs = Toplevel.unattributed written in
    let has_warning_attr =
      List.exists attrs ~f:(fun a -> Option.is_some (Attribute.warning_spec a))
    in
    if has_warning_attr
    then false
    else (
      match tl.txt with
      | Attribute _
      | Default_apply _
      | Apply_rest _
      | Apply _
      | Include_apply _
      | Include _ -> false
      | _ -> true)
  in
  let rec collect_apply_rest acc = function
    | written :: rest ->
      let tl, _ = Toplevel.unattributed written in
      (match tl.txt with
       | Apply_rest m -> collect_apply_rest ((m, written.loc) :: acc) rest
       | _ -> List.rev acc, written :: rest)
    | [] -> List.rev acc, []
  in
  let rec collect_plain_batch acc = function
    | written :: rest when is_plain_default_item written ->
      collect_plain_batch (written :: acc) rest
    | rest -> List.rev acc, rest
  in
  let register_written ~scope ~written ~next_step =
    match
      filter_written
        ~path:module_.path
        ~is_taken
        ~report:report_for_module
        written
    with
    | None -> ()
    | Some written ->
      let toplevel, attributes = Toplevel.unattributed written in
      let splice (expr : Expr.t) ~expansion ~into =
        let loc =
          match expansion with
          | None -> toplevel.loc
          | Some _ -> { toplevel.loc with stop = expr.loc.stop }
        in
        { kind = Expr_splice { expr; defaults = []; depth }
        ; toplevel
        ; loc
        ; scope
        ; step = next_step
        ; into
        ; state = Pending
        }
      in
      Queue.enqueue into (Written { toplevel = written; scope; generated_by });
      List.iter (members toplevel) ~f:(fun (member, _) ->
        Hashtbl.add_exn module_.members ~key:member ~data:parent);
      (match toplevel.txt with
       | Module (name, toplevels) ->
         let module_ =
           submodule
             ~macro_depth:depth
             ~macro_step:next_step
             scope
             name
             ~splice:None
         in
         register_into
           ~declarations
           ~depth
           ~step:next_step
           ~report
           module_
           toplevels
           ~parent:None
           ~generated_by
       | Sealed_module (name, mty, body) ->
         let module_ =
           submodule
             ~macro_depth:depth
             ~macro_step:next_step
             scope
             name
             ~splice:None
         in
         module_.seal <- Some (Written_seal (mty, unrecursive scope name));
         (match body with
          | Struct toplevels ->
            register_into
              ~declarations
              ~depth
              ~step:next_step
              ~report
              module_
              toplevels
              ~parent:None
              ~generated_by
          | Interface_stub ->
            module_.declared <- Some { kind = Interface; populated = false })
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
         module_.seal
         <- Option.map mty ~f:(fun mty ->
              Written_seal (mty, unrecursive scope name))
       | Functor { name; params; result; body } ->
         functor_module
           ~declarations
           ~depth
           ~step:next_step
           ~report
           scope
           name
           ~params
           ~result
           ~body
           ~generated_by
       | Module_apply { name; mty; functor_ = target; args } ->
         let args =
           List.mapi args ~f:(fun i (arg : Module_arg.t) ->
             match arg with
             | Arg_path path -> path.txt
             | Arg_struct toplevels ->
               let arg_step = if depth = 0 then [] else i :: next_step in
               let module_ =
                 submodule
                   ~macro_depth:depth
                   ~macro_step:arg_step
                   scope
                   name
                   ~segment:(Struct_arg (name.txt, i))
                   ~splice:None
               in
               register_into
                 ~declarations
                 ~depth
                 ~step:arg_step
                 ~report
                 module_
                 toplevels.txt
                 ~parent:None
                 ~generated_by;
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
         module_.seal
         <- Option.map mty ~f:(fun mty ->
              Written_seal (mty, unrecursive scope name))
       | Module_type (name, mty) ->
         (* As in OCaml, a module type isn't recursive: its own name in it is
            the enclosing modules'. *)
         Hashtbl.set
           module_.module_types
           ~key:name.txt
           ~data:
             ( name.loc
             , mty
             , { scope with hidden = Some (Member Module_type, name.txt) } )
       | Module_splice (name, expr, expansion) ->
         ignore
           (submodule
              ~macro_depth:depth
              ~macro_step:next_step
              scope
              name
              ~splice:
                (Some (splice expr ~expansion ~into:(Into_module name.txt)))
            : module_)
       | Type ({ kind = Splice e; _ } as decl) ->
         let splice =
           { kind = Expr_splice { expr = e.txt; defaults = []; depth }
           ; toplevel
           ; loc = e.loc
           ; scope
           ; step = next_step
           ; into = Into_type decl
           ; state = Pending
           }
         in
         Hashtbl.add_exn module_.definitions ~key:decl.name.txt ~data:splice;
         Queue.enqueue module_.includes splice
       | Implicit_module { name; type_params; implicit_params; mty; rhs } ->
         let info : implicit_module_info =
           { type_params
           ; fallback =
               List.exists attributes ~f:(fun a ->
                 String.equal a.name.txt "implicit.fallback")
           ; implicit_params
           ; mty
           ; rhs = Some rhs
           ; compiled_item = None
           ; decl_scope = unrecursive scope name
           }
         in
         let register_params sub =
           if not (List.is_empty implicit_params)
           then (
             register_into
               ~declarations
               ~depth
               ~step:next_step
               ~report
               sub
               (List.map implicit_params ~f:param_toplevel)
               ~parent:None
               ~generated_by;
             List.iter implicit_params ~f:(fun (param, _) ->
               (Hashtbl.find_exn sub.modules (Name param.txt)).declared
               <- Some { kind = Param; populated = false }))
         in
         let sub =
           submodule
             ~macro_depth:depth
             ~macro_step:next_step
             scope
             name
             ~splice:None
         in
         sub.implicit_module <- Some info;
         sub.seal
         <- Option.map mty ~f:(fun mty ->
              Written_seal (mty, unrecursive scope name));
         register_params sub;
         (match rhs with
          | Implicit_struct body ->
            register_into
              ~declarations
              ~depth
              ~step:next_step
              ~report
              sub
              body
              ~parent:None
              ~generated_by
          | Implicit_alias target ->
            let from =
              if List.is_empty implicit_params
              then scope
              else
                { (at_end ~viewer:scope.module_.program sub) with
                  hidden = Some (Module, name.txt)
                }
            in
            sub.alias
            <- Some
                 { target
                 ; from
                 ; state = Unresolved
                 ; viewed = false
                 ; implied = Unknown
                 ; through = []
                 ; through_views = []
                 ; through_params = Module_path.Set.empty
                 }
          | Implicit_apply { functor_ = target; args } ->
            let args =
              List.mapi args ~f:(fun i (arg : Module_arg.t) ->
                match arg with
                | Arg_path path -> path.txt
                | Arg_struct toplevels ->
                  let arg_step = if depth = 0 then [] else i :: next_step in
                  let arg_mod =
                    submodule
                      ~macro_depth:depth
                      ~macro_step:arg_step
                      scope
                      name
                      ~segment:(Struct_arg (name.txt, i))
                      ~splice:None
                  in
                  register_into
                    ~declarations
                    ~depth
                    ~step:arg_step
                    ~report
                    arg_mod
                    toplevels.txt
                    ~parent:None
                    ~generated_by;
                  Decl_path.Resolved_module arg_mod.path)
            in
            let from =
              if List.is_empty implicit_params
              then scope
              else
                { (at_end ~viewer:scope.module_.program sub) with
                  hidden = Some (Module, name.txt)
                }
            in
            sub.alias
            <- Some
                 { target = { target with txt = applied target.txt args }
                 ; from
                 ; state = Unresolved
                 ; viewed = false
                 ; implied = Unknown
                 ; through = []
                 ; through_views = []
                 ; through_params = Module_path.Set.empty
                 })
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
       | Attribute _
       | Apply _
       | Include_apply _
       | Default_apply _
       | Apply_rest _ -> ());
      (* Declared once its module is, which its signature's check needs. *)
      Queue.enqueue declarations (fun () ->
        module_.program.declare scope written ~generated_by)
  in
  let rec loop warnings local_default item_idx = function
    | [] -> ()
    | written :: tail ->
      let toplevel, attributes = Toplevel.unattributed written in
      let effective_defaults = Option.to_list local_default @ outer_defaults in
      let next_step = if depth = 0 then [] else item_idx :: step in
      let scope =
        { module_
        ; position = At (prefix @ [ Queue.length into ])
        ; warnings = Attribute.apply_warnings attributes warnings
        ; hidden = None
        ; layer = None
        ; hooks = None
        ; argument_views = []
        }
      in
      (match toplevel.txt with
       | Attribute attribute ->
         let warnings = Attribute.apply_warnings [ attribute ] warnings in
         loop warnings local_default (item_idx + 1) tail
       | Default_apply macro ->
         let dm : default_macro =
           { macro
           ; loc = written.loc
           ; scope
           ; step = next_step
           ; state = Pending
           }
         in
         enqueue_include_splice
           ~kind:(Macro_default_eval dm)
           ~toplevel:written
           ~loc:written.loc
           ~scope
           ~step:next_step;
         loop warnings (Some dm) (item_idx + 1) tail
       | Apply_rest _ ->
         let macros, remaining = collect_apply_rest [] (written :: tail) in
         let loc = snd (List.hd_exn macros) in
         enqueue_include_splice
           ~kind:
             (Macro_apply_rest
                { macros
                ; items = remaining
                ; defaults = effective_defaults
                ; depth
                })
           ~toplevel:written
           ~loc
           ~scope
           ~step:next_step
       | Apply (macro, inner) ->
         let item =
           List.fold attributes ~init:inner ~f:(fun acc attr ->
             { acc with txt = Toplevel.Attributed (acc, attr) })
         in
         enqueue_include_splice
           ~kind:
             (Macro_apply { macro; item; defaults = effective_defaults; depth })
           ~toplevel:written
           ~loc:written.loc
           ~scope
           ~step:next_step;
         loop warnings local_default (item_idx + 1) tail
       | Include_apply (macro, block_items) ->
         enqueue_include_splice
           ~kind:
             (Macro_include_apply
                { macro
                ; items = block_items
                ; defaults = effective_defaults
                ; depth
                })
           ~toplevel:written
           ~loc:written.loc
           ~scope
           ~step:next_step;
         loop warnings local_default (item_idx + 1) tail
       | Include (expr, expansion) ->
         let loc =
           match expansion with
           | None -> toplevel.loc
           | Some _ -> { toplevel.loc with stop = expr.loc.stop }
         in
         enqueue_include_splice
           ~kind:(Expr_splice { expr; defaults = effective_defaults; depth })
           ~toplevel
           ~loc
           ~scope
           ~step:next_step;
         loop warnings local_default (item_idx + 1) tail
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
       | Implicit_module _
       | Attributed _ ->
         (match effective_defaults with
          | default :: rest_defaults ->
            let batch, remaining =
              if is_plain_default_item written
              then collect_plain_batch [ written ] tail
              else [ written ], tail
            in
            enqueue_include_splice
              ~kind:
                (Macro_default_apply
                   { default; rest_defaults; items = batch; depth })
              ~toplevel:written
              ~loc:default.loc
              ~scope
              ~step:next_step;
            loop warnings local_default (item_idx + 1) remaining
          | [] ->
            register_written ~scope ~written ~next_step;
            loop warnings local_default (item_idx + 1) tail))
  in
  loop warnings None 0 toplevels

and functor_module
  ~declarations
  ~depth
  ~step
  ~report
  scope
  name
  ~params
  ~result
  ~body
  ~generated_by
  =
  let functor_ =
    submodule ~macro_depth:depth ~macro_step:step scope name ~splice:None
  in
  functor_.functor_ <- Some { params; result; body; compiled = None };
  functor_.seal
  <- Option.map result ~f:(fun result ->
       Written_seal (result, unrecursive scope name));
  register_into
    ~declarations
    ~depth
    ~step
    ~report
    functor_
    (List.map params ~f:param_toplevel)
    ~parent:None
    ~generated_by;
  (* Before the body, whose seals may name them. *)
  List.iter params ~f:(fun (param, _) ->
    (Hashtbl.find_exn functor_.modules (Name param.txt)).declared
    <- Some { kind = Param; populated = false });
  register_into
    ~declarations
    ~depth
    ~step
    ~report
    functor_
    body
    ~parent:None
    ~generated_by
;;

let add ?(units = []) t toplevels =
  List.iter units ~f:(Hash_set.add t.module_.program.units);
  register
    t.module_
    toplevels
    ~report:(fun error ->
      ignore (t.module_.program.report error : Error_sink.Reported.t))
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
      | Apply _ | Struct_arg _ -> None))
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
          let kept =
            List.filter_map toplevels ~f:(fun tl ->
              match
                filter_written
                  ~path:in_module.path
                  ~is_taken:(Hash_set.mem taken)
                  ~report
                  tl
              with
              | None -> None
              | Some tl ->
                let unattr, _ = Toplevel.unattributed tl in
                List.iter (members unattr) ~f:(fun (m, _) ->
                  Hash_set.add taken m);
                Some tl)
          in
          (match kept with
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
                 ~generated_by:(Some splice)
                 ();
               List.iter (members toplevel) ~f:(fun (member, _) ->
                 if not ([%compare.equal: Member.t] member type_member)
                 then
                   Hashtbl.add_exn
                     in_module.members
                     ~key:member
                     ~data:(Some splice)));
             done_ toplevels)
        | Into_include _ ->
          let outer_defaults, depth =
            match splice.kind with
            | Macro_default_eval _ -> [], 0
            | Expr_splice { defaults; depth; _ }
            | Macro_apply { defaults; depth; _ }
            | Macro_include_apply { defaults; depth; _ } -> defaults, depth + 1
            | Macro_apply_rest { macros; defaults; depth; _ } ->
              defaults, depth + List.length macros
            | Macro_default_apply { rest_defaults; depth; _ } ->
              rest_defaults, depth + 1
          in
          register
            ~before_checks:(fun () -> splice.state <- Done toplevels)
            ~depth
            ~step:splice.step
            ~outer_defaults
            ~report
            in_module
            toplevels
            ~parent:(Some splice)
            ~generated_by:(Some splice);
          Forced
        | Into_module name ->
          let module_ = Hashtbl.find_exn in_module.modules (Name name) in
          let depth =
            match splice.kind with
            | Expr_splice { depth; _ } -> depth + 1
            | Macro_apply { depth; _ }
            | Macro_include_apply { depth; _ }
            | Macro_default_apply { depth; _ }
            | Macro_apply_rest { depth; _ } -> depth + 1
            | Macro_default_eval _ -> 0
          in
          register
            ~before_checks:(fun () -> splice.state <- Done toplevels)
            ~depth
            ~step:splice.step
            ~report
            module_
            toplevels
            ~parent:None
            ~generated_by:(Some splice);
          Forced))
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

(* As in OCaml, a module type sees only the modules declared before it, even
   checked once its whole module is declared: from [t], with [modules], whether
   [member] is a module declared later. Module types, like types, are seen from
   anywhere in their module, a cycle of them being an error. So are a library's
   units, whatever their order. *)
let declared_later ~modules (t : t) ((kind, name) : Member.t) =
  let later (declared : t) = Position.before t.position declared.position in
  match t.position, kind with
  | End, _ -> false
  | At _, Module when Hash_set.mem t.module_.program.units t.module_.path ->
    false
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

(* The witness of the error that left [member] out of the signature of the
   module [module_], declared by its signature (as a parameter is): what
   explains it being unbound. *)
let dropped_by_signature (module_ : module_) ((kind, name) : Member.t) =
  match kind, module_.declared with
  | Member namespace, Some _ ->
    let scope = at_end module_ in
    let%bind.Option hooks = hooks_of scope in
    let%bind.Option sig_ = hooks.compile_seal scope in
    Compiled_sig.Dropped.witness_of (Compiled_sig.dropped sig_) (namespace, name)
  | (Member _ | Module), _ -> None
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
         | Alias _ | Abstract | Abstract_unsized -> ());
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
               ; compiled = Some func_sig
               };
          sub.compiled_seal <- Some result;
          let rev_before = ref [] in
          List.iter params ~f:(fun (p : Compiled_sig.Param.t) ->
            let p_name = Located.create ~loc:p.loc p.name in
            Hashtbl.set sub.members ~key:(Module, p.name) ~data:None;
            let p_mod = submodule (at_end ~viewer sub) p_name ~splice:None in
            p_mod.declared <- Some { kind = Param; populated = false };
            let earlier = List.rev !rev_before in
            let p_sig =
              instantiate_functor_result
                hooks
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
      | Module_type { name; sig_ = _; loc; name_loc } ->
        if declare_structural
        then (
          add_member (Member Module_type) name;
          let empty_mty = Located.create ~loc (Module_type.Sig []) in
          Hashtbl.set
            module_.module_types
            ~key:name
            ~data:
              ( name_loc
              , empty_mty
              , { scope with hidden = Some (Member Module_type, name) } ));
        hooks.declare_item scope item
      | Implicit_module
          ({ name; type_params; implicit_params; sig_; loc; name_loc = _ } as im)
        ->
        let sub =
          match Hashtbl.find module_.modules (Name name) with
          | Some existing -> existing
          | None ->
            add_member Module name;
            submodule scope (Located.create ~loc name) ~splice:None
        in
        if Option.is_none sub.implicit_module
        then (
          let empty_mty loc = Located.create ~loc (Module_type.Sig []) in
          let syn_params =
            List.map implicit_params ~f:(fun (p : Compiled_sig.Param.t) ->
              Located.create ~loc:p.loc p.name, empty_mty p.loc)
          in
          sub.implicit_module
          <- Some
               { type_params = []
               ; implicit_params = syn_params
               ; mty = None
               ; rhs = None
               ; compiled_item = Some im
               ; fallback = im.fallback
               ; decl_scope = scope
               });
        (* A module of type parameters only is one module, whose members are
           polymorphic in them; one of implicit parameters has its members per
           instance. *)
        ignore type_params;
        if List.is_empty implicit_params
        then register_compiled_sig ~viewer ~hooks ~declare_structural sub sig_
        else sub.compiled_seal <- Some sig_;
        hooks.declare_item scope item)
;;

(* The check that declares [module_]'s members of its signature, seen from
   [viewer]: a module shared by checks (of the prelude) has them declared by the
   check of the unit that owns it. *)
let declaring_viewer ?viewer (module_ : module_) =
  if not module_.program.shared
  then Some module_.program
  else
    Option.bind viewer ~f:(fun (viewer : program) ->
      match viewer.owns with
      | Some owns when owns module_.path -> Some viewer
      | Some _ | None -> None)
;;

(* Whether [viewer]'s check checks the code of [module_]: a module shared by
   checks (of the prelude) is checked by the check of the unit that owns it, and
   what a unit's check makes, by it. *)
let checked_by ~viewer (module_ : module_) =
  if module_.program.shared
  then
    Option.exists (declaring_viewer ~viewer module_) ~f:(fun declaring ->
      phys_equal declaring viewer)
  else Option.is_none module_.program.owns || phys_equal module_.program viewer
;;

(* Declares the items of a [declared] module, made of its compiled signature. *)
let populate_declared ?viewer (module_ : module_) =
  match module_.declared with
  | None -> ()
  | Some declared ->
    Option.iter (declaring_viewer ?viewer module_) ~f:(fun viewer ->
      Option.iter viewer.compiled ~f:(fun hooks ->
        let scope = at_end ~viewer module_ in
        (* Not yet while its signature is being elaborated: once it is. *)
        if not
             (Hash_set.mem viewer.populated module_.path
              || hooks.seal_pending scope)
        then (
          Hash_set.add viewer.populated module_.path;
          let declare_structural = not declared.populated in
          declared.populated <- true;
          Option.iter (hooks.compile_seal scope) ~f:(fun compiled ->
            register_compiled_sig
              ~viewer
              ~hooks
              ~declare_structural
              module_
              compiled))))
;;

(* The hooks of the check [viewer], or else of [module_]'s program. *)
let hooks_for ~(viewer : program) (module_ : module_) =
  Option.first_some viewer.compiled module_.program.compiled
;;

(* The modules of the signatures of the sealed modules enclosing [module_] that
   describe it where it is, innermost first, and whether one is being compiled. *)
let describing_sigs ~viewer ~hooks (module_ : module_) =
  let pending = ref false in
  let rec walk (sig_ : Compiled_sig.t) : Module_path.segment list -> _
    = function
    | [] -> Some sig_
    | (Apply _ | Struct_arg _) :: _ -> None
    | Name name :: rest ->
      (match Compiled_sig.find_module sig_ name with
       | Some (Sig _ as sub) -> walk sub rest
       | Some (Functor _) | None -> None)
  in
  let rec go (enclosing : t option) =
    match enclosing with
    | None -> []
    | Some scope ->
      let sealed = scope.module_ in
      let here =
        match sealed.seal, sealed.alias with
        | Some _, None ->
          let sealed_scope = at_end ~viewer sealed in
          if hooks.seal_pending sealed_scope then pending := true;
          Option.to_list
            (let%bind.Option suffix =
               Module_path.chop_prefix module_.path ~prefix:sealed.path
             in
             let%bind.Option sig_ = hooks.compile_seal sealed_scope in
             walk sig_ suffix)
        | _ -> []
      in
      here @ go sealed.enclosing
  in
  let found = go module_.enclosing in
  found, !pending
;;

(* The innermost sealed module whose signature describes [module_]. *)
let innermost_describer (module_ : module_) =
  let rec go (enclosing : t option) =
    match enclosing with
    | None -> None
    | Some scope ->
      let sealed = scope.module_ in
      (match sealed.seal, sealed.alias with
       | Some _, None
         when Module_path.is_prefix module_.path ~prefix:sealed.path ->
         Some sealed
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

(* Of an unsealed alias: the modules of the signatures describing it, which make
   it a view of its target, as a sealed alias is. *)
let implied_sigs ~viewer (module_ : module_) =
  match module_.alias, module_.seal with
  | Some { implied = Undescribed; _ }, None -> []
  | Some alias, None ->
    (match hooks_for ~viewer module_ with
     | None -> []
     | Some hooks ->
       let sigs, pending = describing_sigs ~viewer ~hooks module_ in
       if not pending
       then
         alias.implied
         <- (if List.is_empty sigs then Undescribed else Described);
       sigs)
  | None, _ | Some _, Some _ -> []
;;

let is_described ~viewer (module_ : module_) =
  match module_.alias, module_.seal with
  | Some { implied = Described; _ }, None -> true
  | Some { implied = Undescribed; _ }, None -> false
  | Some { implied = Unknown; _ }, None ->
    not (List.is_empty (implied_sigs ~viewer module_))
  | None, _ | Some _, Some _ -> false
;;

(* A sealed alias, or an alias a signature describes: it has its own types, its
   signature's, as aliases of its target's. *)
let is_view ~viewer (module_ : module_) =
  Option.is_some module_.alias
  && (Option.is_some module_.seal || is_described ~viewer module_)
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
  | Some _, Some (_, (Apply _ | Struct_arg _)) | _, None | None, _ -> false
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

(* The signatures a view's members are made of: its seal's, or else those of the
   signatures describing it, innermost first. *)
let view_sigs ~viewer ~hooks (module_ : module_) =
  match module_.seal with
  | Some _ -> Option.to_list (hooks.compile_seal (at_end ~viewer module_))
  | None -> implied_sigs ~viewer module_
;;

module Seal = struct
  type nonrec t =
    { module_ : t
    ; sealed : t
    ; sig_ : Compiled_sig.t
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
end

let compiled_functor_sig (t : t) =
  Option.bind t.module_.functor_ ~f:(fun f -> f.compiled)
;;

let ensure_declared_populated (t : t) =
  populate_declared ~viewer:(viewer_of t) t.module_
;;

let has_member (t : t) (namespace : Namespace.t) name =
  Hashtbl.mem t.module_.members (Member namespace, name)
;;

let has_submodule (t : t) name = Hashtbl.mem t.module_.members (Module, name)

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
    Option.value_or_thunk (viewer_of t).top ~default:(fun () ->
      (root t).module_)
  in
  (* The program's root and the builtins' have the empty program path, the
     prelude's the empty prelude path. *)
  match
    Option.bind root.program.outside ~f:(fun outside ->
      root_of { outside with layer = None } path)
  with
  | Some (outer : module_)
    when not (Module_path.equal outer.path (Module_path.program [])) ->
    Some outer
  | Some _ | None ->
    Option.some_if (Module_path.is_prefix path ~prefix:root.path) root
;;

let has_implicit_params (m : module_) =
  match m.implicit_module with
  | Some { implicit_params = _ :: _; _ } -> true
  | Some { implicit_params = []; _ } | None -> false
;;

let module_functor_params (m : module_) =
  match m.functor_, m.implicit_module with
  | Some { params; _ }, _ -> Some params
  | None, Some { implicit_params = _ :: _ as params; _ } -> Some params
  | None, (Some { implicit_params = []; _ } | None) -> None
;;

(* Whether code of [module_] is checked with some functor's parameters abstract,
   not run: a functor's, or an instance's of such code. *)
let rec is_generic (module_ : module_) =
  Option.is_some module_.functor_
  || has_implicit_params module_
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
  | Name _ | Struct_arg _ -> false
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
  let params, result, body_kind, compiled_functor =
    match functor_.functor_, functor_.implicit_module with
    | Some { params; result; body; compiled }, _ ->
      params, result, `Struct body, compiled
    | ( None
      , Some
          { implicit_params = _ :: _ as params
          ; mty = result
          ; rhs
          ; compiled_item
          ; _
          } ) ->
      let body_kind =
        match rhs with
        | Some (Implicit_struct body) -> `Struct body
        | Some (Implicit_alias target) -> `Alias target
        | Some (Implicit_apply { functor_ = target; args = fargs }) ->
          `Apply (target, fargs)
        | None -> `Compiled_only
      in
      let compiled =
        Option.map
          compiled_item
          ~f:(fun (im : Compiled_sig.Implicit_module.t) ->
            Compiled_sig.Functor
              { params = im.implicit_params
              ; result = im.sig_
              ; witness = Compiled_sig.witness im.sig_
              })
      in
      params, result, body_kind, compiled
    | None, (Some { implicit_params = []; _ } | None) ->
      raise_s
        [%message
          "Module_scope.instantiate: not a functor or implicit functor"
            ~path:(functor_.path : Module_path.t)]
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
         ; emitted = false
         ; creator = within_module
         ; cut
         ; depth
         ; too_deep
         };
    instance.seal
    <- Option.map result ~f:(fun result -> Written_seal (result, declared));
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
      ; hooks = None
      ; argument_views = []
      }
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
        module_.seal <- Some (Written_seal (mty, params_scope));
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
         instantiate_functor_result
           hooks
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
       if Option.is_none too_deep
       then (
         match body_kind with
         | `Struct body ->
           register
             ~depth:functor_.macro_depth
             ~step:functor_.macro_step
             instance
             body
             ~parent:None
             ~generated_by:None
         | `Alias target ->
           let from = at_end ~viewer:program instance in
           instance.alias
           <- Some
                { target
                ; from
                ; state = Unresolved
                ; viewed = false
                ; implied = Unknown
                ; through = []
                ; through_views = []
                ; through_params = Module_path.Set.empty
                }
         | `Apply (target, fargs) ->
           let from = at_end ~viewer:program instance in
           let resolved_args =
             List.mapi fargs ~f:(fun i (arg : Module_arg.t) ->
               match arg with
               | Arg_path path -> path.txt
               | Arg_struct toplevels ->
                 let arg_step =
                   if functor_.macro_depth = 0
                   then []
                   else i :: functor_.macro_step
                 in
                 let arg_mod =
                   submodule
                     ~macro_depth:functor_.macro_depth
                     ~macro_step:arg_step
                     from
                     (Located.create ~loc:functor_.loc (last_name functor_))
                     ~segment:(Struct_arg (last_name functor_, i))
                     ~splice:None
                 in
                 register
                   ~depth:functor_.macro_depth
                   ~step:arg_step
                   arg_mod
                   toplevels.txt
                   ~parent:None
                   ~generated_by:None;
                 Decl_path.Resolved_module arg_mod.path)
           in
           instance.alias
           <- Some
                { target =
                    { target with txt = applied target.txt resolved_args }
                ; from
                ; state = Unresolved
                ; viewed = false
                ; implied = Unknown
                ; through = []
                ; through_views = []
                ; through_params = Module_path.Set.empty
                }
         | `Compiled_only -> ()));
    instance
;;

(* Of a view of a functor, sealed by a functor type: the functor it is a view
   of, and its functor type's parameters' names. *)
let functor_view (module_ : module_) =
  let param_names =
    match module_.seal with
    | Some (Written_seal (({ txt = Functor _; _ } as mty), _)) ->
      let rec names (mty : Module_type.t) =
        match mty.txt with
        | Functor (((name : Name.t), _), result) -> name.txt :: names result
        | Sig _ | Path _ | With _ -> []
      in
      Some (names mty)
    | Some (Compiled_seal (Functor { params; _ })) ->
      Some
        (List.map params ~f:(fun (param : Compiled_sig.Param.t) -> param.name))
    | Some (Written_seal _ | Compiled_seal (Sig _)) | None -> None
  in
  match module_.alias, param_names, module_.functor_ with
  | Some _, Some param_names, None ->
    let rec target (module_ : module_) =
      match module_.functor_, has_implicit_params module_, module_.alias with
      | Some _, _, _ | None, true, _ -> Some module_
      | None, false, Some _ ->
        let next = followed module_ in
        if phys_equal next module_ then None else target next
      | None, false, None -> None
    in
    Option.map (target module_) ~f:(fun target -> target, param_names)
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
  let target, _ = Option.value_exn (functor_view view) in
  let enclosing = Option.value_exn view.enclosing in
  let container = enclosing.module_ in
  let name = application_segment view args in
  let maker = maker ~within view.program in
  let program = Option.value maker ~default:view.program in
  let check module_ ~checks =
    Option.iter application ~f:(fun application ->
      Queue.enqueue
        program.applications
        { (application module_) with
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
    let view_scope = at_end ~viewer:program view in
    let hooks =
      match
        Option.first_some (Option.bind within ~f:hooks_of) (hooks_of view_scope)
      with
      | Some hooks -> hooks
      | None ->
        raise_s
          [%message
            "Module_scope.view_instance: no check viewing"
              ~view:(view.path : Module_path.t)]
    in
    let seal = hooks.compile_seal view_scope in
    let instantiated =
      match seal with
      | Some (Functor { params; result; witness = _ })
        when List.length params = List.length args ->
        Some
          (hooks.instantiate
             params
             result
             ~args:(List.map args ~f:(fun (arg : module_) -> arg.path))
             ~target:path)
      | Some _ | None -> None
    in
    (* Not a functor of as many parameters: as the signature failed to
       elaborate, or the application of the view, of the functor of the
       signature's arity, reports. *)
    let unusable_witness () =
      match Option.bind seal ~f:Compiled_sig.witness with
      | Some witness -> witness
      | None -> Error_sink.Reported.assume Signature_check
    in
    let module_ =
      create
        ~alias:
          { target =
              Located.create
                ~loc:view.loc
                (Decl_path.Resolved_module instance.path)
          ; from = enclosing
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
    module_.seal
    <- Some
         (Compiled_seal
            (Option.value
               instantiated
               ~default:
                 (let witness = unusable_witness () in
                  Compiled_sig.Sig
                    { self = path
                    ; items = []
                    ; named_sigs = Canonical_name.Set.empty
                    ; direct_sigs = Canonical_name.Set.empty
                    ; sig_origin = None
                    ; dropped = All witness
                    ; witness = Some witness
                    })));
    add_made ~maker container name module_;
    Option.iter instantiated ~f:(fun instantiated ->
      module_.seal
      <- Some
           (Compiled_seal
              (hooks.expand_aliases
                 ~viewpoint:{ enclosing with hooks = Some hooks }
                 instantiated)));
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

let record_use scope use =
  Queue.enqueue
    (Hashtbl.find_or_add
       (viewer_of scope).implicit_uses
       scope.module_.path
       ~default:Queue.create)
    (scope.position, use)
;;

let use_specialization scope name = record_use scope (`Specialization name)

let use_instance scope (inst : t) =
  if Option.is_some inst.module_.instance
  then record_use scope (`Instance inst.module_)
;;

let is_emittable_instance (t : t) : bool =
  match t.module_.instance with
  | Some { iterated = true; cut = false; _ } -> not (is_generic t.module_)
  | Some _ | None -> false
;;

let enclosing_implicit_instance (t : t) : t option =
  let rec walk (m : module_) =
    match m.instance with
    | Some { functor_; _ } when has_implicit_params functor_ ->
      Some (at_end_from t m)
    | _ ->
      (match m.enclosing with
       | Some enc -> walk enc.module_
       | None -> None)
  in
  walk t.module_
;;

(* [functor_], a functor or a view of one, applied to [args]. *)
let apply
  ?(record_implicit_use = true)
  ?within
  ?loc
  ?arg_params
  functor_
  args
  ~application
  =
  let checks =
    Option.for_all within ~f:(fun (t : t) ->
      checks_application t.module_ ~functor_ ~args)
  in
  let viewer = Option.map within ~f:viewer_of in
  let args = List.map args ~f:(instance_arg ?viewer) in
  match functor_.functor_, has_implicit_params functor_ with
  | Some _, _ | None, true ->
    let inst =
      instantiate ?within ?loc ?arg_params functor_ args ~application ~checks
    in
    if record_implicit_use && has_implicit_params functor_
    then Option.iter within ~f:(fun scope -> record_use scope (`Instance inst));
    inst
  | None, false ->
    view_instance ?within ?loc ?arg_params functor_ args ~application ~checks
;;

(* The parameters' count of [functor_], a functor, implicit functor, or a view
   of one. *)
let arity (functor_ : module_) =
  match module_functor_params functor_, functor_view functor_ with
  | Some params, _ -> Some (List.length params)
  | None, Some (_, param_names) -> Some (List.length param_names)
  | None, None -> None
;;

(* Canonical paths can name members produced by a module splice or include. Use
   the same ordered lookup and blocking rules as for written paths. *)
let generated_submodule ~viewer (module_ : module_) name =
  let from_includes () =
    match lookup (at_end ~viewer module_) (Module, name) with
    | Ok Visible ->
      (match find_sub ~viewer module_ (Name name) with
       | Some sub -> `Found sub
       | None -> `Absent)
    | Ok (Absent { blocked = Some _ }) -> `Blocked
    | Ok (Hidden _ | Absent { blocked = None }) | Error _ -> `Absent
  in
  match module_.splice with
  | None -> from_includes ()
  | Some { state = Forcing; _ } -> `Blocked
  | Some splice ->
    (match force splice with
     | Forced -> from_includes ()
     | Failed _ -> `Absent
     | Uses_unfinished -> `Blocked)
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
          populate_declared ~viewer module_;
          Continue module_
        | None, Name name ->
          (match generated_submodule ~viewer module_ name with
           | `Found module_ ->
             populate_declared ~viewer module_;
             Continue module_
           | `Blocked | `Absent -> Stop None)
        | None, Struct_arg _ -> Stop None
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
                   if is_view ~viewer arg then arg else followed ~viewer arg))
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
                    (Option.some_if
                       (* A shared functor's applications are checked by the
                          check of the unit that owns it. *)
                       (checked_by ~viewer functor_)
                       (fun applied ->
                          { applied
                          ; viewpoint = t
                          ; args =
                              List.map args ~f:(fun arg ->
                                Decl_path.Resolved_module arg.path)
                          ; loc = t.module_.loc
                          ; functor_name = Module_path.to_string functor_.path
                          ; arg_modules = args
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
    ; sig_ : Compiled_sig.t Lazy.t option
    (* [None] for an alias of a module outside. *)
    }
end

let has_module_items = function
  | Compiled_sig.Functor _ -> false
  | Sig { items; _ } ->
    List.exists items ~f:(function
      | Compiled_sig.Item.Module _ | Implicit_module _ | Module_alias _ -> true
      | Type _ | Val _ | Exception _ | Module_type _ -> false)
;;

let rec path_visible_from t (path : Module_path.t) =
  Option.is_some (root_of t path)
  && List.for_all path.segments ~f:(segment_visible_from t)

and segment_visible_from t = function
  | Module_path.Segment.Name _ | Struct_arg _ -> true
  | Apply (base, args) ->
    segment_visible_from t base && List.for_all args ~f:(path_visible_from t)
;;

(* The modules [sig_], the compiled signature of [sealed] or one of its modules
   at [path], describes, each with the signature describing it: [sig_]'s module
   [module_], its submodules, the instances of its functors, made by its
   implementation or applications, and their parameters. Alias expansion for
   instantiated functor results is deferred lazily to the selected level so
   unrelated functor instances do not trigger cross-seal alias cycles. *)
let rec levels
  ~viewer
  ~(hooks : compiled_hooks)
  ~(sealed : module_)
  ?(expand_viewpoints = [])
  ~path
  (module_ : module_)
  (sig_ : Compiled_sig.t)
  : Level.t list
  =
  let scope =
    if is_view ~viewer module_
    then (
      !populate ~viewer module_;
      module_)
    else followed ~viewer module_
  in
  let expand_sig sig_ =
    List.fold expand_viewpoints ~init:sig_ ~f:(fun s viewpoint ->
      hooks.expand_aliases ~viewpoint s)
  in
  { path; scope; described = scope; sig_ = Some (lazy (expand_sig sig_)) }
  ::
  (match sig_ with
   | Functor _ -> []
   | Sig { items; _ } ->
     List.concat_map items ~f:(fun (item : Compiled_sig.Item.t) ->
       match item with
       | Module { name; sig_ = Sig _ as sub_sig; _ }
       | Implicit_module
           { name; implicit_params = []; sig_ = Sig _ as sub_sig; _ } ->
         (match Hashtbl.find scope.modules (Name name) with
          | Some sub ->
            levels
              ~viewer
              ~hooks
              ~sealed
              ~expand_viewpoints
              ~path:(Module_path.child path (Name name))
              sub
              sub_sig
          | None -> [])
       | Module { name; sig_ = Functor { params; result; _ }; _ }
       | Implicit_module
           { name; implicit_params = _ :: _ as params; sig_ = result; _ } ->
         let instance_levels ~path (instance : module_) args =
           let viewer_scope = at_end ~viewer sealed in
           if List.length args <> List.length params
              || not (List.for_all args ~f:(path_visible_from viewer_scope))
           then []
           else (
             let vp =
               { (Option.value_map
                    instance.enclosing
                    ~default:(at_end ~viewer sealed)
                    ~f:(with_viewer ~viewer))
                 with
                 hooks = Some hooks
               }
             in
             let expand_viewpoints = expand_viewpoints @ [ vp ] in
             if not (has_module_items result)
             then (
               let inst_scope =
                 if is_view ~viewer instance
                 then (
                   !populate ~viewer instance;
                   instance)
                 else followed ~viewer instance
               in
               [ { Level.path
                 ; scope = inst_scope
                 ; described = inst_scope
                 ; sig_ =
                     Some
                       (lazy
                         (let inst =
                            hooks.instantiate
                              params
                              result
                              ~args
                              ~target:instance.path
                          in
                          List.fold
                            expand_viewpoints
                            ~init:inst
                            ~f:(fun s viewpoint ->
                              hooks.expand_aliases ~viewpoint s)))
                 }
               ])
             else
               levels
                 ~viewer
                 ~hooks
                 ~sealed
                 ~expand_viewpoints
                 ~path
                 instance
                 (hooks.instantiate params result ~args ~target:instance.path))
         in
         let own_levels =
           match Hashtbl.find scope.modules (Name name) with
           | Some sub ->
             let sub = final ~viewer sub in
             let sub_path = Module_path.child path (Name name) in
             (match module_functor_params sub with
              | Some impl_params
                when List.length impl_params = List.length params ->
                let arg_paths =
                  List.map impl_params ~f:(fun (param, _) ->
                    Module_path.child sub.path (Name param.txt))
                in
                let param_levels =
                  List.concat_mapi impl_params ~f:(fun i (impl_param, _) ->
                    match Hashtbl.find sub.modules (Name impl_param.txt) with
                    | Some param_mod ->
                      let param = List.nth_exn params i in
                      levels
                        ~viewer
                        ~hooks
                        ~sealed
                        ~expand_viewpoints
                        ~path:(Module_path.child sub_path (Name impl_param.txt))
                        param_mod
                        (hooks.instantiate
                           (List.take params i)
                           param.sig_
                           ~args:(List.take arg_paths i)
                           ~target:param_mod.path)
                    | None -> [])
                in
                instance_levels ~path:sub_path sub arg_paths @ param_levels
              | Some _ | None -> [])
           | None -> []
         in
         own_levels
         @ List.fold
             (modules_seen ~viewer scope)
             ~init:[]
             ~f:(fun levels' (key, instance) ->
               let of_functor =
                 match (key : Module_path.segment) with
                 | Apply (Name base, _) ->
                   String.equal base name
                   && segment_visible_from (at_end ~viewer sealed) key
                 | Apply ((Apply _ | Struct_arg _), _) | Name _ | Struct_arg _
                   -> false
               in
               let path = Module_path.child path key in
               match instance.instance with
               | Some { args; _ } when of_functor ->
                 instance_levels
                   ~path
                   instance
                   (List.map args ~f:(fun (arg : module_) -> arg.path))
                 @ levels'
               | None when of_functor ->
                 (* A view's instance, sealed by the functor type's result. *)
                 (match hooks.compile_seal (at_end ~viewer instance) with
                  | Some instance_sig ->
                    levels ~viewer ~hooks ~sealed ~path instance instance_sig
                    @ levels'
                  | None -> levels')
               | Some _ | None -> levels')
       | Module_alias { name; target; _ } ->
         if Module_path.is_prefix target ~prefix:sealed.path
         then []
         else (
           match module_at ~viewer (at_end ~viewer sealed) target with
           | Some target ->
             let target = followed target in
             [ { path = Module_path.child path (Name name)
               ; scope = target
               ; described = target
               ; sig_ = None
               }
             ]
           | None -> [])
       | Type _ | Val _ | Exception _ | Module_type _ | Implicit_module _ -> []))
;;

let is_struct_arg_module (arg : module_) =
  match Module_path.split_last arg.path with
  | Some (_, Struct_arg _) -> true
  | Some (_, (Name _ | Apply _)) | None -> false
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
    Option.to_list
      (Option.some_if (is_view ~viewer:(viewer_of t) module_) module_)
    @ List.filter through ~f:(fun crossed ->
      is_view ~viewer:(viewer_of t) crossed && phys_equal (final crossed) target)
    @ [ target ]
  in
  List.concat_map (through @ [ module_ ]) ~f:(fun (m : module_) ->
    seals_on ~direct t m.path)
  |> List.stable_dedup ~compare:(fun (a : module_) b ->
    Module_path.compare a.path b.path)
  |> List.filter_map ~f:(fun sealed ->
    let viewer = viewer_of t in
    let hooks = hooks_exn t in
    let sealed_scope = at_end_from t sealed in
    let levels =
      match hooks.compile_seal sealed_scope with
      | Some sig_ -> levels ~viewer ~hooks ~sealed ~path:sealed.path sealed sig_
      | None -> []
    in
    let crossed_level (level : Level.t) =
      List.exists through ~f:(fun m -> Module_path.equal m.path level.path)
      || Module_path.equal module_.path level.path
    in
    let open_alias (level : Level.t) =
      Option.is_none level.sig_
      && crossed_level level
      && not
           (List.exists levels ~f:(fun other ->
              Option.is_some other.sig_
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
              Option.is_some level.sig_ && phys_equal level.described described)
          with
          | [] -> None
          | describing -> Some describing)
        |> Option.value ~default:[]
      in
      let seals =
        List.filter_map describing ~f:(fun level ->
          Option.map level.sig_ ~f:(fun sig_ ->
            { Seal.module_ = at_end_from t level.scope
            ; sealed = sealed_scope
            ; sig_ = Lazy.force sig_
            ; self = level.path
            ; name
            }))
      in
      Some
        ( (match describing with
           | level :: _ -> level.path
           | [] -> sealed.path)
        , seals )))
;;

let seal_views ?direct ?through t module_ name =
  List.map (sealed_views ?direct ?through t module_ name) ~f:(fun (_, seals) ->
    seals)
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
  | Some module_ -> member_seals t (at_end_from t module_) name
;;

let sig_val (seal : Seal.t) = Compiled_sig.find_val seal.sig_ seal.name
let sig_type (seal : Seal.t) = Compiled_sig.find_type seal.sig_ seal.name

let exposes (seal : Seal.t) (kind : Member_kind.t) =
  let name = seal.name in
  match seal.sig_ with
  | Functor _ -> false
  | Sig { items; _ } ->
    List.exists items ~f:(fun (item : Compiled_sig.Item.t) ->
      match kind, item with
      | Member Value, Val { name = name'; _ }
      | ( Module
        , ( Module { name = name'; _ }
          | Module_alias { name = name'; _ }
          | Implicit_module { name = name'; _ } ) )
      | Member Module_type, Module_type { name = name'; _ } ->
        String.equal name' name
      | Member Type, Type { decl; _ } -> String.equal decl.name name
      | Member Constructor, Exception { ctor; _ } -> String.equal ctor.name name
      | ( Member Constructor
        , Type { decl = { kind = Variant constructors; _ }; _ } ) ->
        List.exists constructors ~f:(fun (c : Signature.Constructor.t) ->
          String.equal c.name name)
      | Member Field, Type { decl = { kind = Record fields; _ }; _ } ->
        List.exists fields ~f:(fun (f : Signature.Field.t) ->
          String.equal f.name name)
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
      ~f:(fun (sig_, seals) ->
        Option.some_if
          (hides_seals seals (Member namespace))
          ( sig_
          , List.exists seals ~f:(fun (seal : Seal.t) ->
              Compiled_sig.Dropped.declares
                (Compiled_sig.dropped seal.sig_)
                (namespace, name)) ))
;;

let hiding_seal t name namespace = sealed_hiding t name namespace

(* The member module [name] of [module_], with its declarations generated. *)
let open_module_here ~viewer module_ name ~path ~loc =
  let module_ = Option.value_exn (own_module module_ name) in
  populate_declared ~viewer module_;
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
             (match module_functor_params functor_ with
              | Some params ->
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
        (match
           is_view ~viewer:(viewer_of viewpoint) module_
           && not (seen_as_target module_ ~viewpoint)
         with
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

(* Makes a view's members of its signature: its types as aliases of its target's
   (its nominal ones as the signature declares them), its modules as views of
   its target's, and the aliases it declares. The modules are made once, with
   the first check viewing it; the types are declared in each check declaring
   its members ([declaring_viewer]). *)
and populate_view ?viewer module_ alias =
  let viewer = Option.value viewer ~default:module_.program in
  if Option.is_none (functor_view module_)
  then (
    let structural = not alias.viewed in
    let declaring =
      Option.bind (declaring_viewer ~viewer module_) ~f:(fun declaring ->
        Option.bind declaring.compiled ~f:(fun hooks ->
          Option.some_if
            (Hash_set.strict_add declaring.populated module_.path
             |> Hash_set.Ok_or_duplicate.is_ok)
            (declaring, hooks)))
    in
    let viewing =
      match declaring with
      | Some _ -> declaring
      | None ->
        Option.bind (hooks_for ~viewer module_) ~f:(fun hooks ->
          Option.some_if structural (viewer, hooks))
    in
    Option.iter viewing ~f:(fun (viewer, hooks) ->
      alias.viewed <- true;
      match alias_target ~viewer module_ alias with
      | Error error ->
        if structural
        then ignore (module_.program.report error : Error_sink.Reported.t)
      | Ok target ->
        Option.iter target.alias ~f:(fun target_alias ->
          if is_view ~viewer target
          then populate_view ~viewer target target_alias);
        let scope = at_end ~viewer module_ in
        let declare item =
          Option.iter declaring ~f:(fun (_, (hooks : compiled_hooks)) ->
            hooks.declare_item scope item)
        in
        let add_member kind name =
          if structural && not (Hashtbl.mem module_.members (kind, name))
          then Hashtbl.set module_.members ~key:(kind, name) ~data:None
        in
        let blocked = ref false in
        let has_module name =
          Hashtbl.mem target.modules (Name name)
          ||
          match generated_submodule ~viewer target name with
          | `Found _ -> true
          | `Absent -> false
          | `Blocked ->
            (* Retry structural population after the splice completes. The
               declaring viewer still declares each type only once. *)
            blocked := true;
            false
        in
        let view_of ?implicit_item ~name ~loc ~seal ~(target : Module_path.t) ()
          =
          let sub =
            match Hashtbl.find module_.modules (Name name) with
            | Some sub -> Some sub
            | None when structural ->
              add_member Module name;
              let sub =
                submodule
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
              in
              sub.seal <- Option.map seal ~f:(fun sig_ -> Compiled_seal sig_);
              Some sub
            | None -> None
          in
          Option.iter sub ~f:(fun (sub : module_) ->
            (match implicit_item with
             | Some (im : Compiled_sig.Implicit_module.t)
               when structural && Option.is_none sub.implicit_module ->
               sub.implicit_module
               <- Some
                    { type_params = []
                    ; implicit_params = []
                    ; mty = None
                    ; rhs = None
                    ; compiled_item = Some im
                    ; fallback = im.fallback
                    ; decl_scope = scope
                    }
             | Some _ | None -> ());
            Option.iter sub.alias ~f:(fun sub_alias ->
              if is_view ~viewer sub then populate_view ~viewer sub sub_alias))
        in
        (* Several signatures may describe it: each restricts it from outside,
           but it declares each member once, as the innermost describes it. *)
        let declared = ref Item_namespace.Name.Set.empty in
        let first namespace name =
          let fresh = not (Set.mem !declared (namespace, name)) in
          declared := Set.add !declared (namespace, name);
          fresh
        in
        List.iter (view_sigs ~viewer ~hooks module_) ~f:(function
          | Compiled_sig.Functor _ -> ()
          | Sig { items; _ } ->
            List.iter items ~f:(fun (item : Compiled_sig.Item.t) ->
              match item with
              | Type ({ decl; reflected = _; loc = _; name_loc = _ } as type_)
                when first Type decl.name
                     && Hashtbl.mem target.members (Member Type, decl.name) ->
                add_member (Member Type) decl.name;
                (match decl.kind with
                 | Variant constructors ->
                   List.iter
                     constructors
                     ~f:(fun (c : Signature.Constructor.t) ->
                       add_member (Member Constructor) c.name);
                   declare item
                 | Record fields ->
                   List.iter fields ~f:(fun (f : Signature.Field.t) ->
                     add_member (Member Field) f.name);
                   declare item
                 | Alias _ | Abstract | Abstract_unsized ->
                   declare
                     (Type
                        { type_ with
                          decl =
                            { decl with
                              kind =
                                Alias
                                  (TCon
                                     ( Canonical_name.create
                                         target.path
                                         decl.name
                                     , decl.params ))
                            }
                        ; reflected = None
                        }))
              | Module { name; sig_; loc; name_loc = _ }
                when first Module name && has_module name ->
                (* Within an implied view, its signature's modules are views as
                   it is. *)
                view_of
                  ~name
                  ~loc
                  ~seal:(Option.some_if (Option.is_some module_.seal) sig_)
                  ~target:(child target (Name name))
                  ()
              | Implicit_module
                  ({ name; implicit_params = []; sig_; loc; _ } as im)
                when first Module name && has_module name ->
                view_of
                  ~implicit_item:im
                  ~name
                  ~loc
                  ~seal:(Option.some_if (Option.is_some module_.seal) sig_)
                  ~target:(child target (Name name))
                  ();
                declare item
              | Implicit_module
                  ({ name
                   ; implicit_params = _ :: _ as params
                   ; sig_ = result
                   ; loc
                   ; _
                   } as im)
                when first Module name && has_module name ->
                let functor_sig =
                  Compiled_sig.Functor { params; result; witness = None }
                in
                view_of
                  ~implicit_item:im
                  ~name
                  ~loc
                  ~seal:
                    (Option.some_if (Option.is_some module_.seal) functor_sig)
                  ~target:(child target (Name name))
                  ();
                declare item
              | Module_alias
                  { name; target = path; views = _; loc; name_loc = _ }
                when first Module name ->
                if Module_path.is_prefix path ~prefix:module_.path
                then
                  (* An alias of a module of the signature: of the view's. *)
                  view_of ~name ~loc ~seal:None ~target:path ()
                else if has_module name
                then
                  (* An alias of an external module: through [target]'s member,
                     so any seal on [target] still applies. *)
                  view_of
                    ~name
                    ~loc
                    ~seal:None
                    ~target:(child target (Name name))
                    ()
              | Type _
              | Module _
              | Module_alias _
              | Val _
              | Exception _
              | Module_type _
              | Implicit_module _ -> ()));
        if !blocked then alias.viewed <- false))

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
              (fun applied ->
                { applied
                ; viewpoint = t
                ; args = arg_paths
                ; loc
                ; functor_name = Module_path.to_string functor_.path
                ; arg_modules = args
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
    if is_view ~viewer:(viewer_of viewpoint) instance
    then Crossed.add crossed instance ~rest ~through:[];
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
         when is_view ~viewer:(viewer_of viewpoint) module_
              && not (seen_as_target module_ ~viewpoint) ->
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

let ensure_view_populated (t : t) =
  let viewer = viewer_of t in
  Option.iter t.module_.alias ~f:(fun alias ->
    if is_view ~viewer t.module_ then populate_view ~viewer t.module_ alias)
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
         let toplevel, _ = Toplevel.unattributed toplevel in
         (match rest, toplevel.txt with
          | [], _ -> Found (member_string path name)
          | _ :: _, Module (_, toplevels)
          | _ :: _, Sealed_module (_, _, Struct toplevels)
          | _ :: _, Implicit_module { rhs = Implicit_struct toplevels; _ } ->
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
          | _ :: _, Module_alias _
          | _ :: _, Implicit_module { rhs = Implicit_alias _; _ } ->
            Through_alias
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
  | (Hidden _ | Absent _) when is_view ~viewer:(viewer_of viewpoint) module_ ->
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
       List.find_map
         ~f:Lazy.force
         [ lazy (after_failed_splice (at_end module_) member)
         ; lazy (dropped_by_signature module_ member)
         ; lazy (too_deep module_)
         ]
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
    | Abstract_unsized
    | Hidden
  [@@deriving sexp_of, compare, equal]

  let is_abstract = function
    | Abstract | Abstract_unsized -> true
    | Transparent | Hidden -> false
  ;;
end

(* Whether an enclosing functor instance of [t] has a parameter whose signature
   declares [module_]'s [type_name] as a manifest type (not merely an abstract
   type strengthened to [target.t] by the instance's parameter's signature). *)
let param_manifest t (module_ : module_) type_name =
  let target = final module_ in
  let viewer = viewer_of t in
  let hooks = lazy (hooks_exn t) in
  let manifest (decl : Compiled_sig.Type_decl.t) =
    match decl.decl.kind with
    | Alias _ | Variant _ | Record _ -> Some decl
    | Abstract | Abstract_unsized -> None
  in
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
            let rec walk (sig_ : Compiled_sig.t) = function
              | [] ->
                Option.is_some
                  (Option.bind
                     (Compiled_sig.find_type sig_ type_name)
                     ~f:manifest)
              | Module_path.Segment.Name seg :: rest ->
                (match Compiled_sig.find_module sig_ seg with
                 | Some (Sig _ as sub) -> walk sub rest
                 | Some (Functor _) | None -> false)
              | (Apply _ | Struct_arg _) :: _ -> false
            in
            Option.exists
              ((Lazy.force hooks).compile_seal (at_end_from t functor_param))
              ~f:(fun sig_ -> walk sig_ rel_segments)
        in
        if not declared_manifest
        then None
        else (
          let hooks = Lazy.force hooks in
          let%bind.Option sig_ = hooks.compile_seal (at_end_from t param) in
          levels ~viewer ~hooks ~sealed:param ~path:param.path param sig_
          |> List.find_map ~f:(fun (level : Level.t) ->
            if phys_equal (final level.described) target
            then (
              let%bind.Option sig_ = level.sig_ in
              let%bind.Option decl =
                Compiled_sig.find_type (Lazy.force sig_) type_name
              in
              let%map.Option decl = manifest decl in
              at_end_from t level.scope, decl)
            else None))))
;;

(* A type is [Abstract] past a seal whose signature declares it, by every module
   describing its module, only abstract; [Hidden] past a seal that omits it
   completely (so it can't be named past the seal, though values of it may flow
   out through polymorphism); otherwise [Transparent]. *)
let argument_seen_from t (name : Canonical_name.t) =
  List.find_map t.argument_views ~f:(fun view ->
    Option.some_if
      (Module_path.is_prefix name.module_ ~prefix:view.arg)
      view.seen_from)
;;

let rec type_visibility t (name : Canonical_name.t) : Type_visibility.t =
  match argument_seen_from t name with
  | Some seen_from -> type_visibility seen_from name
  | None -> own_type_visibility t name

and own_type_visibility
  t
  ({ Canonical_name.module_; name = type_name } : Canonical_name.t)
  : Type_visibility.t
  =
  if Module_path.mentions_self module_ || Module_path.is_local module_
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
               (module_ : Module_path.t)
               (type_name : string)]
       | Some module_ ->
         let views = seal_views ~direct:true t module_ type_name in
         if List.is_empty views
         then Transparent
         else if List.exists views ~f:(fun seals ->
                   let declared = List.filter_map seals ~f:sig_type in
                   (not (List.is_empty declared))
                   && List.for_all
                        declared
                        ~f:(fun (decl : Compiled_sig.Type_decl.t) ->
                          match decl.decl.kind with
                          | Abstract | Abstract_unsized -> true
                          | _ -> false))
         then
           if Option.is_some (param_manifest t module_ type_name)
           then Transparent
           else if List.exists views ~f:(fun seals ->
                     let declared = List.filter_map seals ~f:sig_type in
                     (not (List.is_empty declared))
                     && List.for_all
                          declared
                          ~f:(fun (decl : Compiled_sig.Type_decl.t) ->
                            match decl.decl.kind with
                            | Abstract_unsized -> true
                            | _ -> false))
           then Abstract_unsized
           else Abstract
         else if List.exists views ~f:(fun seals ->
                   List.is_empty (List.filter_map seals ~f:sig_type))
         then
           if Option.is_some (param_manifest t module_ type_name)
           then Transparent
           else Hidden
         else Transparent))
;;

let rec unview_for_viewpoint (viewpoint : t) (name : Canonical_name.t)
  : Canonical_name.t option
  =
  match argument_seen_from viewpoint name with
  | Some seen_from -> unview_for_viewpoint seen_from name
  | None -> own_unview_for_viewpoint viewpoint name

and own_unview_for_viewpoint (viewpoint : t) (name : Canonical_name.t)
  : Canonical_name.t option
  =
  let vp_path = viewpoint.module_.path in
  let rec view_target_for ~seen (m : module_) =
    if (not (is_view ~viewer:(viewer_of viewpoint) m))
       || List.exists seen ~f:(phys_equal m)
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
    (Option.is_some m.seal && Module_path.is_prefix cn.module_ ~prefix:m.path)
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
            | Some
                ({ decl = { kind = Alias _ | Variant _ | Record _; _ }; _ } as
                 decl) -> Some (seal.module_, decl)
            | Some { decl = { kind = Abstract | Abstract_unsized; _ }; _ }
            | None -> None))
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
      let pending =
        match module_at t module_, hooks_of t with
        | Some sealed, Some hooks -> hooks.seal_pending (at_end_from t sealed)
        | None, _ | _, None -> false
      in
      (* Reached while its signature is elaborated: one that needs itself. *)
      Error
        (Typecheck_error.create
           ~loc
           (if pending
            then Signature_cycle module_
            else
              Hidden_by_signature { error = unbound path; module_; erroneous }))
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

(* Module types are seen from before their declarations: an unqualified [path]
   at [loc] naming one declared after it, where an enclosing module also has one
   of that name, is ambiguous to the reader. That enclosing one's name. *)
(* Of a reference by [path] from [scope] to the module type [name], declared at
   [declaring]: the module type of an enclosing module [path] named before the
   declaration, which [name], declared later, shadows there. *)
let shadowed_outer_module_type scope (path : Decl_path.t) ~loc ~name ~declaring =
  let rec position_in (from : t) =
    if phys_equal from.module_ declaring.module_
    then Some from.position
    else Option.bind from.module_.enclosing ~f:position_in
  in
  match path, position_in scope with
  | Path [ Name _ ], Some position
    when Position.before position declaring.position ->
    let%bind.Option outer = declaring.module_.enclosing in
    let outer = with_viewer ~viewer:(viewer_of scope) outer in
    (match
       find outer Module_type path ~loc ~unbound:(fun path ->
         Typecheck_error.Kind.Unbound_module_type path)
     with
     | Ok outer_name when not (Canonical_name.equal outer_name name) ->
       Some outer_name
     | Ok _ | Error _ -> None)
  | _ -> None
;;

let named_sig scope (path : Decl_path.t) ~loc =
  let%bind.Result name =
    find scope Module_type path ~loc ~unbound:(fun path ->
      Typecheck_error.Kind.Unbound_module_type path)
  in
  let is_hidden =
    match scope.hidden with
    | Some (Member Module_type, hidden_name) ->
      Canonical_name.equal
        name
        (Canonical_name.create scope.module_.path hidden_name)
    | _ -> false
  in
  if is_hidden
  then Error (Typecheck_error.create ~loc (Unbound_module_type path))
  else (
    let { Canonical_name.module_; name = mty_name } = name in
    match
      Option.bind (module_at scope module_) ~f:(fun module_ ->
        Hashtbl.find module_.module_types mty_name)
    with
    | Some (name_loc, mty, declaring) ->
      (match shadowed_outer_module_type scope path ~loc ~name ~declaring with
       | Some outer ->
         Error
           (Typecheck_error.create
              ~loc
              (Module_type_declared_later { path; later = name_loc; outer }))
       | None -> Ok (name, name_loc, mty, declaring))
    | None -> Error (Typecheck_error.create ~loc (Unbound_module_type path)))
;;

(* The location of the declaration of type [name] in a concrete or sealed [m],
   as seen from [scope]. *)
let type_in_real_module scope (m : module_) name =
  let viewer = viewer_of scope in
  let find_in_seal (seal : Seal.t) =
    Option.map
      (Compiled_sig.find_type seal.sig_ name)
      ~f:(fun (decl : Compiled_sig.Type_decl.t) -> decl.loc)
  in
  let rec from_module ~seen (m : module_) =
    if Set.mem seen m.path
    then None
    else (
      let seen = Set.add seen m.path in
      populate_declared ~viewer m;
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
             (match
                List.find_map (declarations_of m.entries) ~f:(fun toplevel ->
                  let toplevel, _ = Toplevel.unattributed toplevel in
                  match toplevel.txt with
                  | Type d when String.equal d.name.txt name ->
                    Some toplevel.loc
                  | _ -> None)
              with
              | Some _ as found -> found
              | None ->
                (match
                   Option.bind m.compiled_seal ~f:(fun csig ->
                     Option.map
                       (Compiled_sig.find_type csig name)
                       ~f:(fun (decl : Compiled_sig.Type_decl.t) -> decl.loc))
                 with
                 | Some _ as found -> found
                 | None ->
                   Option.some_if
                     (Hashtbl.mem m.members (Member Type, name))
                     m.loc))
           | Ok (Hidden _ | Absent _) | Error _ -> None)))
  in
  from_module ~seen:Module_path.Set.empty m
;;

let work = Work.create "typecheck.module_types"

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
        | Name name -> Name name
        | Struct_arg (name, i) -> Struct_arg (name, i)
        | Apply _ -> raise_s [%message "find_through_view: an application"])
  in
  (* A functor's instance is not a member of its enclosing module: found as
     [module_at] makes it, from its application, then its members from it. *)
  let last_application =
    List.filter_mapi full.segments ~f:(fun i (segment : Module_path.segment) ->
      match segment with
      | Apply _ -> Some i
      | Name _ | Struct_arg _ -> None)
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
      if is_view ~viewer:(viewer_of t) sub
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
  Option.map (module_at t path) ~f:(at_end_from t)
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

let iter ?(within_instance = fun _ ~f -> f ()) t ~f ~instances_only =
  let force splice =
    match force splice with
    | Forced | Failed _ -> ()
    | Uses_unfinished ->
      raise_s
        [%message
          "Module_scope.iter_declarations: a splice uses an unfinished toplevel"]
  in
  let is_declaring_viewer = checked_by ~viewer:(viewer_of t) in
  let rec iter_instance (module_ : module_) =
    match module_.instance with
    | Some ({ iterated = false; _ } as instance)
      when is_declaring_viewer module_ ->
      instance.iterated <- true;
      within_instance module_.path ~f:(fun () ->
        List.iter
          (Option.value_exn (module_functor_params instance.functor_))
          ~f:(fun ((param : Name.t), _) ->
            iter_view (Hashtbl.find_exn instance.params param.txt));
        iter_module module_;
        iter_view module_)
    | Some _ | None -> ()
  and iter_module module_ =
    populate_declared ~viewer:(viewer_of t) module_;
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
               if is_view ~viewer module_
               then (
                 populate_view ~viewer module_ alias;
                 iter_module module_))
         | Module_alias (name, _, _) ->
           iter_view (Hashtbl.find_exn scope.module_.modules (Name name.txt))
         | Implicit_module { name; implicit_params; rhs; _ } ->
           let sub = Hashtbl.find_exn scope.module_.modules (Name name.txt) in
           (match rhs with
            | Implicit_struct _ -> iter_module sub
            | Implicit_alias _ ->
              List.iter implicit_params ~f:(fun (param, _) ->
                Option.iter
                  (Hashtbl.find sub.modules (Name param.txt))
                  ~f:iter_module);
              iter_view sub
            | Implicit_apply { args; _ } ->
              List.iter implicit_params ~f:(fun (param, _) ->
                Option.iter
                  (Hashtbl.find sub.modules (Name param.txt))
                  ~f:iter_module);
              List.iteri args ~f:(fun i (arg : Module_arg.t) ->
                match arg with
                | Arg_path _ -> ()
                | Arg_struct _ ->
                  iter_module
                    (Hashtbl.find_exn
                       scope.module_.modules
                       (Struct_arg (name.txt, i))));
              Option.iter sub.alias ~f:(fun alias ->
                match alias_target ~viewer sub alias with
                | Error _ -> ()
                | Ok instance ->
                  iter_instance (final ~viewer instance);
                  if is_view ~viewer sub
                  then (
                    populate_view ~viewer sub alias;
                    iter_module sub)))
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
         | Attribute _
         | Apply _
         | Include_apply _
         | Default_apply _
         | Apply_rest _ -> ()))
  and iter_view module_ =
    if is_view ~viewer:(viewer_of t) module_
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
        | Some { iterated; _ } -> (not iterated) && is_declaring_viewer instance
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

let iter_new_instances ?within_instance t ~f =
  iter ?within_instance t ~f ~instances_only:true
;;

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
      List.fold_until
        modules
        ~init:toplevels
        ~f:(fun toplevels name ->
          match
            List.find_map toplevels ~f:(fun (toplevel : Toplevel.t) ->
              let toplevel, _ = Toplevel.unattributed toplevel in
              match toplevel.txt with
              | Module (name', toplevels)
              | Sealed_module (name', _, Struct toplevels)
              | Functor { name = name'; body = toplevels; _ }
              | Implicit_module
                  { name = name'; rhs = Implicit_struct toplevels; _ }
                when String.equal name'.txt name -> Some toplevels
              | _ -> None)
          with
          | Some toplevels -> Continue toplevels
          | None -> Stop None)
        ~finish:Option.some
    in
    let rec within depth =
      if depth < 0
      then from_splice path
      else (
        let modules = List.take modules depth in
        match
          Option.value_map
            (Option.both (Path.names segments) (body modules))
            ~default:Generated.Found.Absent
            ~f:(fun (names, items) ->
              Generated.find
                items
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
  let _, _, scope = Hashtbl.find_exn t.module_.module_types name in
  with_viewer ~viewer:(viewer_of t) scope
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
  Option.is_some m.alias
  && (not (is_view ~viewer:m.program m))
  && Option.is_none m.seal
;;

let follow_transparent ~viewer (m : module_) =
  if is_view ~viewer m || Option.is_some m.seal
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
  let viewer = viewer_of t in
  match hooks_for ~viewer module_ with
  | Some hooks when is_view ~viewer module_ ->
    view_sigs ~viewer ~hooks module_
    |> List.concat_map ~f:(function
      | Compiled_sig.Functor _ -> []
      | Sig { items; _ } ->
        List.filter_map items ~f:(function
          | Exception { ctor; loc = _; name_loc } ->
            Some (Located.create ~loc:name_loc ctor.name)
          | _ -> None))
    |> List.stable_dedup ~compare:(fun (a : Name.t) b ->
      String.compare a.txt b.txt)
  | Some _ | None -> []
;;

let module_is_view = is_view

let is_view t name =
  is_view ~viewer:(viewer_of t) (Hashtbl.find_exn t.module_.modules (Name name))
;;

let is_described_view t name =
  let module_ = Hashtbl.find_exn t.module_.modules (Name name) in
  Option.is_some module_.alias && is_described ~viewer:(viewer_of t) module_
;;

let rec scopes_out t =
  t
  ::
  (match t.module_.enclosing with
   | Some enclosing -> scopes_out (at_end_from t enclosing.module_)
   | None -> [])
;;

let checked_as_target t name ~viewpoint =
  seen_as_target (Hashtbl.find_exn t.module_.modules (Name name)) ~viewpoint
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
      | [], None -> Members (at_end_from t module_))
;;

let transparent_alias ~viewpoint t name =
  let viewer = viewer_of viewpoint in
  match view viewpoint t.module_.path with
  | Hidden -> Ok None
  | Signature seal ->
    (match
       Option.map
         (Compiled_sig.find_module_alias seal.sig_ name)
         ~f:(fun (alias : Compiled_sig.Module_alias.t) -> alias.target)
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
    Option.map module_.alias ~f:(fun alias ->
      ( { (with_viewer ~viewer:(viewer_of t) alias.from) with
          hooks = hooks_of t
        }
      , alias.target.txt )))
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
    | None, Some (_, param_names) -> Some param_names
    | None, None -> None)
;;

let is_sealed (t : t) = Option.is_some t.module_.seal

let has_sealed_submodule (t : t) name =
  match Hashtbl.find t.module_.modules (Name name) with
  | Some sub -> Option.is_some sub.seal
  | None -> false
;;

let seal_info (t : t) : Seal_info.t option =
  let viewer = viewer_of t in
  let from_t scope =
    let scope = with_viewer ~viewer scope in
    match scope.hooks with
    | Some _ -> scope
    | None -> { scope with hooks = hooks_of t }
  in
  let module_ = t.module_ in
  match module_.compiled_seal with
  | Some compiled -> Some (Seal_info.Compiled compiled)
  | None ->
    (match module_.seal with
     | None -> None
     | Some (Compiled_seal sig_) -> Some (Seal_info.Compiled sig_)
     | Some (Written_seal (mty, scope)) ->
       let scope = from_t scope in
       let param_declared =
         match module_.declared with
         | Some { kind = Param; _ } -> true
         | Some { kind = Interface; _ } | None -> false
       in
       (match param_declared, module_.functor_, module_.instance with
        | false, None, None when is_instance_param module_ ->
          let instance = (Option.value_exn module_.enclosing).module_ in
          let params =
            Option.value_exn
              (module_functor_params
                 (Option.value_exn instance.instance).functor_)
          in
          let name = last_name module_ in
          let before =
            List.take_while params ~f:(fun ((param : Name.t), _) ->
              not (String.equal param.txt name))
            |> List.filter_map ~f:(fun ((param : Name.t), _) ->
              Option.map (instance_param instance param.txt) ~f:(fun pm ->
                param.txt, at_end_from t pm))
          in
          let target =
            Option.bind module_.alias ~f:(fun alias ->
              Result.ok (alias_target ~viewer module_ alias)
              |> Option.map ~f:(at_end_from t))
          in
          Some
            (Seal_info.Instance_param
               { mty
               ; scope =
                   from_t
                     (Option.value_exn
                        (Option.value_exn instance.instance).functor_.enclosing)
               ; earlier_params = before
               ; target
               })
        | true, _, _ ->
          let functor_ = (Option.value_exn module_.enclosing).module_ in
          let declared =
            { (from_t (Option.value_exn functor_.enclosing)) with
              hidden = Some (Member_kind.Module, last_name functor_)
            }
          in
          let params =
            match functor_.functor_, functor_.implicit_module with
            | Some { params; _ }, _ -> params
            | None, Some { implicit_params; _ } -> implicit_params
            | None, None -> assert false
          in
          let name = last_name module_ in
          let before =
            List.take_while params ~f:(fun ((param : Name.t), _) ->
              not (String.equal param.txt name))
            |> List.filter_map ~f:(fun ((param : Name.t), _) ->
              Option.map
                (Hashtbl.find functor_.modules (Name param.txt))
                ~f:(fun pm -> param.txt, at_end_from t pm))
          in
          Some
            (Seal_info.Functor_param
               { mty; scope = declared; earlier_params = before })
        | false, Some { params; _ }, _ ->
          let params =
            List.filter_map params ~f:(fun ((param : Name.t), _) ->
              Option.map
                (Hashtbl.find module_.modules (Name param.txt))
                ~f:(fun pm -> param.txt, at_end_from t pm))
          in
          Some (Seal_info.Functor_result { mty; scope; params })
        | false, None, None
          when Option.exists module_.implicit_module ~f:(fun im ->
                 not (List.is_empty im.implicit_params)) ->
          let im = Option.value_exn module_.implicit_module in
          let params =
            List.filter_map im.implicit_params ~f:(fun ((param : Name.t), _) ->
              Option.map
                (Hashtbl.find module_.modules (Name param.txt))
                ~f:(fun pm -> param.txt, at_end_from t pm))
          in
          Some (Seal_info.Functor_result { mty; scope; params })
        | false, None, Some { functor_; args; _ } ->
          let params = Option.value_exn (module_functor_params functor_) in
          let params =
            List.map2_exn params args ~f:(fun ((param : Name.t), _) arg ->
              param.txt, at_end_from t arg)
          in
          Some
            (Seal_info.Instance_result
               { mty; scope; functor_ = at_end_from t functor_; params })
        | false, None, None -> Some (Seal_info.Sealed { mty; scope })))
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
    if match Compiled_sig.find_module seal.sig_ name with
       | Some (Functor _) -> true
       | Some (Sig _) | None -> false
    then Some (seal, name)
    else None)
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
          ; view_functor
          ; cut_only
          }
        =
        Queue.dequeue_exn applications
      in
      if checked_by ~viewer viewpoint.module_
      then (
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
                 at_end ~viewer arg, arg_path))))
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

let seen_functor ~viewer t name =
  let viewer_prog = viewer_of viewer in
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
  let at_end = at_end ~viewer:viewer_prog functor_ in
  match functor_.functor_, functor_view functor_ with
  | _, Some (_, param_names) ->
    Some (Application_functor.View at_end, param_names)
  | Some { params; _ }, None ->
    let param_names = List.map params ~f:(fun ((p : Name.t), _) -> p.txt) in
    (match sealed_functor_seal viewer functor_ with
     | Some (seal, sname) ->
       Some (Application_functor.Sealed (seal, sname), param_names)
     | None -> Some (Application_functor.Functor at_end, param_names))
  | None, None -> None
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
  let params = Option.value_exn (module_functor_params functor_) in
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
    || has_implicit_params module_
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
         ( module_functor_params enclosing.module_
         , Module_path.split_last module_.path )
       with
       | Some params, Some (_, Name name)
         when List.exists params ~f:(fun ((param : Name.t), _) ->
                String.equal param.txt name) -> Some module_.path
       | _ -> go enclosing.module_)
  in
  go t.module_
;;

let interface_stub_of t =
  let rec go (module_ : module_) =
    match module_.declared with
    | Some { kind = Interface; _ } -> Some module_.path
    | Some { kind = Param; _ } | None ->
      Option.bind module_.enclosing ~f:(fun enclosing -> go enclosing.module_)
  in
  go t.module_
;;

let is_declared t = Option.is_some t.module_.declared

let add_unfinished_values t delta =
  let rec go (module_ : module_) =
    module_.unfinished_values <- module_.unfinished_values + delta;
    Option.iter module_.enclosing ~f:(fun enclosing -> go enclosing.module_)
  in
  go t.module_
;;

let values_inferred t = t.module_.unfinished_values = 0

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
       | Name _ | Struct_arg _ -> false)
  then go 1
  else None
;;

(* The instances [module_] is in, innermost first. *)
let instance_levels (module_ : module_) =
  let rec go (module_ : module_) =
    (match module_.instance with
     | Some { functor_; args; _ } ->
       let params =
         match module_functor_params functor_ with
         | Some params ->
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
    , at_end_from t body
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
      match t.position, t.module_.instance, module_functor_params body with
      | At (i :: rest), Some _, Some params ->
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
          List.iter (Queue.to_list body.includes) ~f:(fun (s : splice) ->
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
  at_end_from t m, crossed_views ~crossed
;;

let find_type_ordered t path ~loc ~unbound =
  find_ordered ~modules_ordered:true t Type path ~loc ~unbound
;;

let functor_definition (t : t) =
  let m = followed t.module_ in
  match m.functor_, m.implicit_module, m.enclosing with
  | Some { params; result; _ }, _, Some enclosing ->
    Some (enclosing, params, result)
  | None, Some { implicit_params = _ :: _ as params; mty; _ }, Some enclosing ->
    Some (enclosing, params, mty)
  | _ -> None
;;

let type_in_module ~viewpoint ~target name =
  let viewer = viewer_of viewpoint in
  Option.iter target.module_.alias ~f:(fun alias ->
    if module_is_view ~viewer target.module_
    then populate_view ~viewer target.module_ alias);
  let%map.Option loc = type_in_real_module viewpoint target.module_ name in
  (* A view's types are its own, not its target's. *)
  let rec named_by seen (module_ : module_) =
    if module_is_view ~viewer module_
    then module_
    else (
      let next = followed ~viewer module_ in
      if phys_equal next module_ || List.mem seen next ~equal:phys_equal
      then module_
      else named_by (module_ :: seen) next)
  in
  Canonical_name.create (named_by [] target.module_).path name, loc
;;

let submodule_in_module ~viewpoint ~target name =
  let sub_path = Module_path.child target.module_.path (Name name) in
  match find_module viewpoint (Resolved_module sub_path) ~loc:Loc.none with
  | Ok m -> Some (at_end_from viewpoint m)
  | Error _ -> None
;;

let member_in_module ~viewpoint ~target namespace name ~unbound =
  let viewer = viewer_of viewpoint in
  let crossed = Crossed.create () in
  let search_mod =
    match target.module_.alias with
    | None -> target.module_
    | Some alias ->
      if module_is_view ~viewer target.module_
      then (
        populate_view ~viewer target.module_ alias;
        Crossed.add
          crossed
          target.module_
          ~rest:[ Path.Segment.Name name ]
          ~through:alias.through;
        target.module_)
      else (
        match alias_target ~viewer target.module_ alias with
        | Ok real ->
          Crossed.add
            crossed
            target.module_
            ~rest:[ Path.Segment.Name name ]
            ~through:alias.through;
          real
        | Error _ -> target.module_)
  in
  crossed.from <- Some search_mod;
  let path =
    Decl_path.Resolved
      (Decl_name.of_canonical (Canonical_name.create target.module_.path name))
  in
  match
    find_member
      ~viewpoint
      ~crossed
      search_mod
      namespace
      (Path.Segment.Name name)
      []
      ~path
      ~written:[]
      ~loc:Loc.none
      ~unbound
      ~blocked:None
      ~hint:Fn.id
  with
  | Error _ -> None
  | Ok cn ->
    (match
       sealed_hiding ~through:(Crossed.modules crossed) viewpoint cn namespace
     with
     | Some _ -> None
     | None -> Some (cn, crossed))
;;

let value_in_module ~viewpoint ~target name =
  let%map.Option cn, crossed =
    member_in_module ~viewpoint ~target Value name ~unbound:(fun p ->
      Typecheck_error.Kind.Not_in_scope p)
  in
  cn, path_seals viewpoint cn ~crossed
;;

let module_type_in_module ~viewpoint ~target name =
  let%bind.Option cn, _crossed =
    member_in_module ~viewpoint ~target Module_type name ~unbound:(fun p ->
      Typecheck_error.Kind.Unbound_module_type p)
  in
  let%bind.Option module_ = module_at viewpoint cn.module_ in
  let%map.Option name_loc, mty, scope =
    Hashtbl.find module_.module_types cn.name
  in
  cn, name_loc, mty, scope
;;

module Implicit_module_info = struct
  type nonrec t = implicit_module_info =
    { type_params : Type_decl.Param.t Located.t list
    ; fallback : bool
    ; implicit_params : Implicit_param.t list
    ; mty : Module_type.t option
    ; rhs : Implicit_module_rhs.t option
    ; compiled_item : Compiled_sig.Implicit_module.t option
    ; decl_scope : t
    }
end

let is_implicit_module (t : t) = Option.is_some t.module_.implicit_module
let implicit_module_info (t : t) = t.module_.implicit_module

let follow_aliases (t : t) : t =
  let viewer = viewer_of t in
  at_end_from t (final ~viewer t.module_)
;;

let enclosing (t : t) =
  Option.map t.module_.enclosing ~f:(with_viewer ~viewer:(viewer_of t))
;;

let find_module_at_path (viewpoint : t) (target : Module_path.t) =
  match target.root, target.segments with
  | (Self _ | Local _), _ -> None
  | (Program | Prelude), _ ->
    (match
       find_module
         ~functor_ok:true
         viewpoint
         (Resolved_module target)
         ~loc:Loc.none
     with
     | Ok m -> Some (at_end_from viewpoint m)
     | Error _ -> None)
;;

let implicit_modules (t : t) =
  let viewer = viewer_of t in
  populate_declared ~viewer t.module_;
  (match t.module_.splice with
   | None | Some { state = Forcing; _ } -> ()
   | Some splice -> ignore (force splice : Forced.t));
  let result = Queue.create () in
  let seen = String.Hash_set.create () in
  let add_if_implicit name =
    if Hash_set.strict_add seen name |> Hash_set.Ok_or_duplicate.is_ok
    then
      Option.iter (Hashtbl.find t.module_.modules (Name name)) ~f:(fun m ->
        if Option.is_some m.implicit_module
        then Queue.enqueue result (name, at_end_from t m))
  in
  let rec walk_entries entries =
    Queue.iter entries ~f:(function
      | Written { toplevel; _ } ->
        (match (fst (Toplevel.unattributed toplevel)).txt with
         | Implicit_module { name; _ } -> add_if_implicit name.txt
         | _ -> ())
      | Included splice ->
        (match splice.state with
         | Forcing | Failed _ -> ()
         | Pending ->
           (match force splice, splice.into with
            | Forced, Into_include entries -> walk_entries entries
            | _ -> ())
         | Done _ ->
           (match splice.into with
            | Into_include entries -> walk_entries entries
            | _ -> ())))
  in
  walk_entries t.module_.entries;
  (* Also pick up any implicit modules populated from a compiled signature. *)
  Hashtbl.iteri t.module_.modules ~f:(fun ~key ~data:m ->
    match key with
    | Name name when Option.is_some m.implicit_module -> add_if_implicit name
    | _ -> ());
  Queue.to_list result
;;

let implicit_module_param_scopes (t : t) =
  let m = t.module_ in
  match m.implicit_module, m.instance with
  | Some { implicit_params = _ :: _ as params; _ }, None ->
    List.filter_map params ~f:(fun ((param : Name.t), _) ->
      Option.map (Hashtbl.find m.modules (Name param.txt)) ~f:(fun pm ->
        param.txt, at_end_from t pm))
  | _, Some { functor_; params = param_tbl; _ }
    when has_implicit_params functor_ ->
    let params = Option.value ~default:[] (module_functor_params functor_) in
    List.filter_map params ~f:(fun ((param : Name.t), _) ->
      Option.map (Hashtbl.find param_tbl param.txt) ~f:(fun pm ->
        param.txt, at_end_from t pm))
  | _ -> []
;;

let enclosing_implicit_type_param_owners (t : t) =
  let rec walk acc (m : module_) =
    let acc =
      match m.implicit_module with
      | Some { type_params = _ :: _; _ } -> m.path :: acc
      | _ ->
        (match m.instance with
         | Some { functor_; _ } ->
           (match functor_.implicit_module with
            | Some { type_params = _ :: _; _ } -> functor_.path :: acc
            | _ -> acc)
         | None -> acc)
    in
    match m.enclosing with
    | Some enc -> walk acc enc.module_
    | None -> List.rev acc
  in
  walk [] t.module_
;;

let emission_order t =
  let declarations =
    written_declarations t.module_.entries ~f:(fun scope decl ->
      scope.position, `Declaration decl)
  in
  match Hashtbl.find (viewer_of t).implicit_uses t.module_.path with
  | None -> List.map declarations ~f:snd
  | Some uses ->
    (* Checking can visit declarations out of order. At a single position
       materialisation visits arguments before their application. *)
    let compare (a, _) (b, _) = Position.compare a b in
    let uses =
      Queue.to_list uses
      |> List.filter_map ~f:(function
        | position, `Specialization name -> Some (position, `Specialization name)
        | position, `Instance inst ->
          (match inst.instance with
           | Some { iterated = true; cut = false; _ } when not (is_generic inst)
             -> Some (position, `Instance (at_end_from t inst))
           | _ -> None))
      |> List.stable_sort ~compare
    in
    List.merge uses declarations ~compare |> List.map ~f:snd
;;

let instantiate_implicit ~within ~loc (functor_ : t) (args : t list) : t =
  let viewer = viewer_of within in
  let fmod = final ~viewer functor_.module_ in
  let arg_mods = List.map args ~f:(fun a -> a.module_) in
  let inst =
    apply
      ~record_implicit_use:false
      ~within
      ~loc
      fmod
      arg_mods
      ~application:None
  in
  let resolved =
    match inst.alias with
    | None -> inst
    | Some alias ->
      if module_is_view ~viewer inst
      then (
        populate_view ~viewer inst alias;
        inst)
      else (
        match alias_target ~viewer inst alias with
        | Ok target -> target
        | Error _ -> inst)
  in
  at_end_from within resolved
;;

let resubstitute_path t path =
  Instance_paths.resubstitute (instance_levels t.module_) path
;;

let resubstitute_functor_path t path =
  match Module_path.split_last path with
  | None -> path
  | Some (owner, functor_) ->
    Module_path.child (resubstitute_path t owner) functor_
;;

let create_synth_module ~within ~name ~types ~values : t =
  let viewer = viewer_of within in
  let root =
    match viewer.top with
    | Some top -> top
    | None -> within.module_
  in
  let seg = Module_path.Segment.Name name in
  let path = Module_path.child root.path seg in
  let synth =
    create
      ~path
      ~loc:Loc.none
      ~enclosing:(Some (at_end ~viewer root))
      ~splice:None
      ~program:viewer
      ~warnings:Warning.Settings.off
      ()
  in
  List.iter types ~f:(fun tname ->
    Hashtbl.set synth.members ~key:(Member Type, tname) ~data:None);
  List.iter values ~f:(fun vname ->
    Hashtbl.set synth.members ~key:(Member Value, vname) ~data:None);
  let maker = if root.program.shared then Some viewer else None in
  add_made ~maker root seg synth;
  at_end_from within synth
;;

let with_viewer_of ~viewer (target : t) : t =
  with_viewer ~viewer:(viewer_of viewer) target
;;

module Argument_view = struct
  type nonrec t = argument_view =
    { arg : Module_path.t
    ; seen_from : t
    }
end

let with_argument_view view t =
  { t with argument_views = view :: t.argument_views }
;;

let argument_views t = t.argument_views
