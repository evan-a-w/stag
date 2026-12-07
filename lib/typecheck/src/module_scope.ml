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
    { self : string list
    ; item : Module_type.Item.t option
    }
end

(* A named module type's elaboration describing the module [self]. *)
module Expansion = struct
  type t =
    { name : string (* Canonical. *)
    ; self : string list
    }
  [@@deriving sexp_of, compare, hash]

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
    | Described of Module_type.Item.t list
  (* Their items, which make it a view as a sealed alias is. *)
end

type module_ =
  { members : splice option Member.Table.t
      (* By the include generating them, [None] for the others. *)
  ; modules : module_ String.Table.t
  ; entries : entry Queue.t
  ; includes : splice Queue.t
      (* Its own includes and types' definitions [type t = .~e], and those they
         generate. *)
  ; definitions : splice String.Table.t (* By type name. *)
  ; path : string list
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
  }

(* Of [module N = path], from [from], following it once resolved. *)
and alias =
  { target : Decl_path.t Located.t
  ; from : t
  ; mutable state : alias_state
  ; mutable viewed : bool (* Of a view: [populate_view] done. *)
  ; mutable implied : Implied.t
  ; mutable through : module_ list
      (* The aliases its target's path crosses, once resolved. *)
  ; mutable through_views : Decl_name.View.t list
  (* The views crossed as views while resolving its target. *)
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
  | Failed (* Its error reported. *)

(* Shared by the modules of a root. *)
and program =
  { declare : t -> Toplevel.t -> generated_by:splice option -> unit
  ; force : splice -> (Toplevel.t list, Force_error.t) Result.t
  ; report : Typecheck_error.t -> unit
  ; outside : t option (* The root's enclosing scope. *)
  ; expansions : (Module_type.Item.t list * Dropped.t list) Expansion.Table.t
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
    | Pending | Forcing | Failed -> None
  ;;
end

let join path = String.concat path ~sep:"."
let sexp_of_t t = Sexp.Atom (join t.module_.path)
let canonical_name t name = join (t.module_.path @ [ name ])
let path t = t.module_.path
let module_path t = Module_path.of_segments t.module_.path

let at_end module_ =
  { module_; position = End; warnings = module_.warnings; hidden = None }
;;

let enter t name = at_end (Hashtbl.find_exn t.module_.modules name)
let warnings (t : t) = t.warnings

let create ?alias ~path ~loc ~enclosing ~splice ~program ~warnings () =
  { members = Member.Table.create ()
  ; modules = String.Table.create ()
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
  }
;;

let create_root
  ?enclosing
  ?(path = [])
  ?(warnings = Warning.Settings.default)
  ~types
  ~declare
  ~force
  ~report
  ()
  =
  let module_ =
    create
      ~path
      ~loc:Loc.none
      ~enclosing
      ~splice:None
      ~program:
        { declare
        ; force
        ; report
        ; outside = enclosing
        ; expansions = Expansion.Table.create ()
        }
      ~warnings
      ()
  in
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
  | Module_splice (name, _, _) -> [ (Module, name.txt), name ]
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
             ~type_name:(join (path @ [ decl.name.txt ]))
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
      error ~loc:at.loc (Member_kind.duplicate kind (join (path @ [ name ])))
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
                       ~path:(path @ [ name.txt ])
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
                       ~path:(path @ [ name.txt ])
                       (Member.Hash_set.create ())
                       toplevels
                       ~report )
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

let submodule ?alias (scope : t) (name : Name.t) ~splice =
  let module_ =
    create
      ?alias
      ~path:(scope.module_.path @ [ name.txt ])
      ~loc:name.loc
      ~enclosing:(Some scope)
      ~splice
      ~program:scope.module_.program
      ~warnings:scope.warnings
      ()
  in
  Hashtbl.add_exn scope.module_.modules ~key:name.txt ~data:module_;
  module_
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
;;

let add t toplevels =
  register
    t.module_
    (unique t.module_ toplevels ~report:t.module_.program.report)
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
    if [%equal: string list] root.path [ Prelude_path.root ]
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
  go t
;;

(* Where a written path is found from, and its names. *)
let start t (path : Decl_path.t) =
  match path with
  | Path names -> t, names
  | Root names -> root t, names
  | Resolved _ ->
    raise_s [%message "Module_scope: a resolved path is not looked up"]
;;

(* [path] with the names [names], from where it is. *)
let with_names (path : Decl_path.t) names : Decl_path.t =
  match path with
  | Path _ -> Path (Path.of_list_exn names)
  | Root _ -> Root (Path.of_list_exn names)
  | Resolved _ -> path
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
    | Failed
    | Uses_unfinished
end

let force (splice : splice) : Forced.t =
  match splice.state with
  | Done _ -> Forced
  | Failed -> Failed
  | Forcing -> raise_s [%message "Module_scope.force: already running"]
  | Pending ->
    splice.state <- Forcing;
    let in_module = splice.scope.module_ in
    let failed () : Forced.t =
      splice.state <- Failed;
      Failed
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
       in_module.program.report error;
       failed ()
     | Ok toplevels ->
       let report error =
         in_module.program.report (within splice.scope error)
       in
       (match splice.into with
        | Into_type decl ->
          let type_member = Member_kind.Member Type, decl.name.txt in
          let taken =
            Member.Hash_set.of_list (Hashtbl.keys in_module.members)
          in
          Hash_set.remove taken type_member;
          (match unique_among ~path:in_module.path taken toplevels ~report with
           | [] -> failed ()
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
          let module_ = Hashtbl.find_exn in_module.modules name in
          let toplevels = unique module_ toplevels ~report in
          register module_ toplevels ~parent:None ~generated_by:(Some splice);
          done_ toplevels))
;;

let is_failed (splice : splice) =
  match splice.state with
  | Failed -> true
  | Pending | Forcing | Done _ -> false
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
      (Option.bind (Hashtbl.find t.module_.modules name) ~f:(fun module_ ->
         module_.enclosing))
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
         | Done _ | Failed -> false
         | Pending | Forcing -> true)
       |> first
     with
     | None -> Ok (Absent { blocked = None })
     | Some ({ state = Forcing; _ } as splice) ->
       Ok (Absent { blocked = Some splice })
     | Some splice ->
       (match force splice with
        | Forced | Failed -> lookup ~modules_ordered t member
        | Uses_unfinished -> Ok (Absent { blocked = Some splice })))
;;

(* Whether a splice that failed may have generated [member], not found from [t]. *)
let rec after_failed_splice (t : t) member =
  Queue.exists t.module_.includes ~f:(fun splice ->
    is_failed splice
    && may_generate splice member
    && is_before splice t.position)
  || Option.exists t.module_.enclosing ~f:(fun t ->
    after_failed_splice t member)
;;

module Found = struct
  type nonrec t =
    { scope : t option
    ; blocked : splice option (* The innermost include looked past. *)
    }
end

(* The scope [member] is found in from [t] outwards. *)
let find_scope ?modules_ordered t member =
  let rec search (t : t) ~blocked =
    if Option.exists t.hidden ~f:([%compare.equal: Member.t] member)
    then outward t ~blocked
    else (
      match%bind.Result lookup ?modules_ordered t member with
      | Visible -> Ok { Found.scope = Some t; blocked }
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

(* The elaborated items of a sealed module's signature; set below [find], which
   elaborating a signature uses. *)
let elaborate_seal
  : (module_ -> Module_type.t -> t -> Module_type.Item.t list) ref
  =
  ref (fun _ _ _ -> [])
;;

(* Where the items dropped while elaborating are collected: by the innermost
   [collecting_dropped], which a cached elaboration's are given to again. *)
let dropped : Dropped.t Queue.t option ref = ref None

let note_dropped items =
  Option.iter !dropped ~f:(fun into -> Queue.enqueue_all into items)
;;

let collecting_dropped f =
  let outer = !dropped in
  let into = Queue.create () in
  dropped := Some into;
  let result = Exn.protect ~f ~finally:(fun () -> dropped := outer) in
  result, Queue.to_list into
;;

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
             collecting_dropped (fun () -> !elaborate_seal module_ mty scope))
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

(* The items of the signature modules describing [module_] where it is, in the
   sealed modules enclosing it, if any describes it by its items. *)
let describing_items (module_ : module_) =
  let pending = ref false in
  let rec walk items = function
    | [] -> None
    | name :: rest ->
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
            (walk items (List.drop module_.path (List.length sealed.path)))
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
      (match sealed.seal, sealed.alias with
       | Some _, None
         when List.is_prefix
                module_.path
                ~prefix:sealed.path
                ~equal:String.equal -> Some sealed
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
       List.is_prefix
         viewpoint.module_.path
         ~prefix:sealed.path
         ~equal:String.equal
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

let view_items (module_ : module_) =
  match module_.seal with
  | Some _ -> sealed_items (at_end module_)
  | None -> implied_items module_
;;

module Seal = struct
  type nonrec t =
    { module_ : t
    ; items : Module_type.Item.t list
    ; name : string
    }
end

let sig_module items name =
  List.find_map items ~f:(fun (item : Module_type.Item.t) ->
    match item.txt with
    | Module (name', { txt = Sig items; _ }) when String.equal name'.txt name ->
      Some items
    | Module_alias (name', _) when String.equal name'.txt name -> Some []
    | _ -> None)
;;

let follow_alias
  : (module_ -> alias -> (module_, Typecheck_error.t) Result.t) ref
  =
  ref (fun _ _ -> Error Typecheck_error.already_reported)
;;

let populate : (module_ -> unit) ref = ref ignore

let followed (module_ : module_) =
  match module_.alias with
  | None -> module_
  | Some alias ->
    (match !follow_alias module_ alias with
     | Ok target -> target
     | Error _ -> module_)
;;

(* The root module [path] is in: the program's, or the prelude's around it. *)
let rec root_of t path =
  let root = (root t).module_ in
  (* The program's root has the empty path, the prelude's [prelude]. *)
  match
    Option.bind root.program.outside ~f:(fun outside -> root_of outside path)
  with
  | Some (outer : module_) when not (List.is_empty outer.path) -> Some outer
  | Some _ | None ->
    Option.some_if
      (List.is_prefix path ~prefix:root.path ~equal:String.equal)
      root
;;

let module_at t names =
  match root_of t names with
  | None -> None
  | Some root ->
    List.fold_until
      (List.drop names (List.length root.path))
      ~init:root
      ~f:(fun module_ name ->
        match Hashtbl.find module_.modules name with
        | Some module_ -> Continue module_
        | None -> Stop None)
      ~finish:Option.some
;;

(* A module of a seal's signature, at [path] in the sealed module: its items,
   elaborated in [scope], describe the module [described] (aliases followed);
   [None] for an alias the signature declares of a module outside the seal,
   which shows all of it. *)
module Level = struct
  type t =
    { path : string list
    ; scope : module_
    ; described : module_
    ; items : Module_type.Item.t list option
    }
end

let rec levels ~(sealed : module_) ~path (module_ : module_) items
  : Level.t list
  =
  let scope =
    if is_view module_
    then (
      !populate module_;
      module_)
    else followed module_
  in
  { path; scope; described = scope; items = Some items }
  :: List.concat_map items ~f:(fun (item : Module_type.Item.t) ->
    match item.txt with
    | Module (name, { txt = Sig items; _ }) ->
      (match Hashtbl.find scope.modules name.txt with
       | Some sub -> levels ~sealed ~path:(path @ [ name.txt ]) sub items
       | None -> [])
    | Module_alias (name, { txt = Resolved target; _ }) ->
      let target = Canonical_name.to_segments target.name in
      if List.is_prefix target ~prefix:sealed.path ~equal:String.equal
      then []
      else (
        match module_at (at_end sealed) target with
        | Some target ->
          let target = followed target in
          [ { path = path @ [ name.txt ]
            ; scope = target
            ; described = target
            ; items = None
            }
          ]
        | None -> [])
    | _ -> [])
;;

(* The sealed modules on [path] (it included) enclosing no module of [t]. *)
let seals_on t path =
  let rec go (module_ : module_) names =
    let here =
      match module_.seal with
      | Some _
        when not
               (List.is_prefix
                  t.module_.path
                  ~prefix:module_.path
                  ~equal:String.equal) -> [ module_ ]
      | Some _ | None -> []
    in
    here
    @
    match names with
    | [] -> []
    | name :: names ->
      (match Hashtbl.find module_.modules name with
       | None -> []
       | Some sub -> go sub names)
  in
  match root_of t path with
  | Some root -> go root (List.drop path (List.length root.path))
  | None -> []
;;

(* The member [name] of [module_] seen from [t], reached through the aliases
   [through]: for each seal crossed (enclosing [module_] or an alias of
   [through], not [t]), outermost first, the modules of its signature describing
   [module_]. A seal whose signature declares an alias of all of it is left out;
   one with no such module hides it. *)
(* [module_] with its aliases followed. *)
let rec final module_ =
  let followed = followed module_ in
  if phys_equal followed module_ then module_ else final followed
;;

let sealed_views ?(through = []) t (module_ : module_) name =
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
    seals_on t m.path)
  |> List.stable_dedup ~compare:(fun (a : module_) b ->
    List.compare String.compare a.path b.path)
  |> List.filter_map ~f:(fun sealed ->
    let items = Option.value (sealed_items (at_end sealed)) ~default:[] in
    let levels = levels ~sealed ~path:sealed.path sealed items in
    let describing =
      List.find_map described ~f:(fun described ->
        match
          List.filter levels ~f:(fun level ->
            phys_equal level.described described)
        with
        | [] -> None
        | describing -> Some describing)
      |> Option.value ~default:[]
    in
    if List.exists describing ~f:(fun level -> Option.is_none level.items)
    then None
    else
      Some
        ( (match describing with
           | level :: _ -> level.path
           | [] -> sealed.path)
        , List.filter_map describing ~f:(fun level ->
            Option.map level.items ~f:(fun items ->
              { Seal.module_ = at_end level.scope; items; name }))
        , List.filter
            (Option.value_map sealed.sig_ ~default:[] ~f:snd)
            ~f:(fun { self; item = _ } ->
              List.exists describing ~f:(fun level ->
                [%equal: string list] self level.path)) ))
;;

let seal_views ?through t module_ name =
  List.map (sealed_views ?through t module_ name) ~f:(fun (_, seals, _) ->
    seals)
;;

let crossed_seals t name =
  let { Canonical_name.module_; name } = Canonical_name.of_string name in
  match module_at t (Module_path.to_segments module_) with
  | None -> []
  | Some module_ -> List.concat (seal_views t module_ name)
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

let sealed_hiding ?through t name namespace =
  let { Canonical_name.module_; name } = Canonical_name.of_string name in
  match module_at t (Module_path.to_segments module_) with
  | None -> None
  | Some module_ ->
    List.find_map
      (sealed_views ?through t module_ name)
      ~f:(fun (sig_, seals, dropped) ->
        Option.some_if
          (hides_seals seals (Member namespace))
          ( join sig_
          , List.exists dropped ~f:(fun { Dropped.item; self = _ } ->
              match item with
              | None -> true
              | Some item ->
                exposes
                  { Seal.module_ = at_end module_; items = [ item ]; name }
                  (Member namespace)) ))
;;

let hiding_seal t name namespace = sealed_hiding t name namespace

(* The member module [name] of [module_], with its declarations generated. *)
let open_module_here module_ name ~path ~loc =
  let module_ = Hashtbl.find_exn module_.modules name in
  let cycle splice =
    cycle splice ~module_:(join module_.path) ~name:path ~loc
  in
  let%map.Result () =
    match module_.splice with
    | None -> Ok ()
    | Some splice ->
      (match splice.state with
       | Forcing -> Error (cycle splice)
       | Pending | Done _ | Failed ->
         (match force splice with
          | Forced -> Ok ()
          | Failed -> Error Typecheck_error.already_reported
          | Uses_unfinished -> Error (cycle splice)))
  in
  module_
;;

(* The aliases a path crosses, and the module its first name is a member of. *)
module Crossed = struct
  type t =
    { mutable through : module_ list
    ; mutable views : Decl_name.View.t list
    ; mutable from : module_ option
    }

  let create () = { through = []; views = []; from = None }
end

let view_of (module_ : module_) (alias : alias) =
  match alias.state with
  | Resolved target ->
    Some
      { Decl_name.View.path = Module_path.of_segments module_.path
      ; target = Module_path.of_segments target.path
      }
  | Unresolved | Resolving | Unresolvable _ -> None
;;

(* [path] cut to the module whose path ends before [rest]. *)
let module_prefix (path : Decl_path.t) ~rest : Decl_path.t =
  match path with
  | Path names | Root names ->
    let names = (names :> string list) in
    with_names path (List.take names (List.length names - List.length rest))
  | Resolved _ -> path
;;

(* The member module [name] of [module_], with its declarations generated, and
   aliases followed but sealed ones (views of their targets): a written path's
   [rest] is what follows [name] in it. *)
let rec open_module
  ?(crossed = Crossed.create ())
  module_
  name
  ~rest
  ~viewpoint
  ~path
  ~loc
  =
  let parent = module_ in
  let%bind.Result module_ = open_module_here module_ name ~path ~loc in
  if hides (seal_views ~through:crossed.through viewpoint parent name) Module
  then
    Error
      (Typecheck_error.create ~loc (Unbound_module (module_prefix path ~rest)))
  else (
    match module_.alias with
    | None -> Ok module_
    | Some alias ->
      (match is_view module_ && not (seen_as_target module_ ~viewpoint) with
       | true ->
         populate_view module_ alias;
         crossed.through <- crossed.through @ (module_ :: alias.through);
         crossed.views
         <- crossed.views
            @ Option.to_list (view_of module_ alias)
            @ alias.through_views;
         Ok module_
       | false ->
         let%map.Result target = alias_target module_ alias in
         crossed.through <- crossed.through @ (module_ :: alias.through);
         crossed.views <- crossed.views @ alias.through_views;
         target))

and alias_target module_ alias =
  match alias.state with
  | Resolved target -> Ok target
  | Unresolvable _ -> Error (unresolvable module_ alias)
  | Resolving ->
    Error
      (Typecheck_error.create
         ~loc:alias.target.loc
         (Module_alias_cycle (join module_.path)))
  | Unresolved ->
    alias.state <- Resolving;
    let crossed = Crossed.create () in
    let result =
      find_module ~crossed alias.from alias.target.txt ~loc:alias.target.loc
    in
    alias.through <- crossed.through;
    alias.through_views <- crossed.views;
    alias.state
    <- (match result with
        | Ok target -> Resolved target
        | Error error -> Unresolvable error);
    Result.map_error result ~f:(fun _ -> unresolvable module_ alias)

and unresolvable module_ alias =
  Typecheck_error.create
    ~loc:alias.target.loc
    (Alias_unresolvable (join module_.path))

(* Declares the types and modules of a sealed alias's signature, as aliases of
   its target's. *)
and populate_view module_ alias =
  if not alias.viewed
  then (
    alias.viewed <- true;
    match alias_target module_ alias with
    | Error error -> module_.program.report error
    | Ok target ->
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
      let resolved name = Decl_path.resolved (join (target.path @ [ name ])) in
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
          | Module (name, mty) when Hashtbl.mem target.modules name.txt ->
            (* Within an implied view, its signature's modules are views as it
               is. *)
            let mty = Option.some_if (Option.is_some module_.seal) mty in
            toplevel
              (Toplevel.Module_alias
                 (name, mty, { txt = resolved name.txt; loc = name.loc }))
          | _ -> None)
      in
      register module_ toplevels ~parent:None ~generated_by:None)

(* The module [path] names from [t], aliases followed. *)
and find_module
  ?(crossed = Crossed.create ())
  ?modules_ordered
  (t : t)
  (path : Decl_path.t)
  ~loc
  =
  let viewpoint = t in
  let unbound () = Error (Typecheck_error.create ~loc (Unbound_module path)) in
  match path with
  | Resolved decl ->
    (match module_at t (Canonical_name.to_segments decl.name) with
     | None -> unbound ()
     | Some module_ ->
       (match module_.alias with
        | Some alias
          when is_view module_ && not (seen_as_target module_ ~viewpoint) ->
          populate_view module_ alias;
          crossed.through <- crossed.through @ (module_ :: alias.through);
          crossed.views
          <- crossed.views
             @ Option.to_list (view_of module_ alias)
             @ alias.through_views;
          Ok module_
        | Some alias ->
          let%map.Result target = alias_target module_ alias in
          crossed.through <- crossed.through @ (module_ :: alias.through);
          crossed.views <- crossed.views @ alias.through_views;
          target
        | None -> Ok module_))
  | Path _ | Root _ ->
    let t, names = start t path in
    (match (names :> string list) with
     | [] -> assert false
     | head :: rest ->
       (match%bind.Result find_scope ?modules_ordered t (Module, head) with
        | { scope = None; _ } -> unbound ()
        | { scope = Some found; _ } ->
          let rec go module_ name rest =
            let%bind.Result module_ =
              open_module ~crossed module_ name ~rest ~viewpoint ~path ~loc
            in
            match rest with
            | [] -> Ok module_
            | next :: rest ->
              (match%bind.Result lookup (at_end module_) (Module, next) with
               | Visible -> go module_ next rest
               | Hidden _ | Absent _ -> unbound ())
          in
          go found.module_ head rest))
;;

let () = follow_alias := alias_target

let () =
  populate
  := fun module_ -> Option.iter module_.alias ~f:(populate_view module_)
;;

(* The declarations a splice generates, which are, or will be, those of the
   module [path] or in it, which is the spliced module if [spliced]. *)
module Generated = struct
  type t =
    { path : string list
    ; toplevels : Toplevel.t list
    ; spliced : bool
    }

  module Found = struct
    type t =
      | Found of string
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
          | [], _ -> Found (join (path @ [ name ]))
          | _ :: _, Module (_, toplevels) ->
            (match find toplevels ~path:(path @ [ name ]) namespace rest with
             | Found name -> Found name
             | Through_alias -> Through_alias
             | Absent | Unbound -> Unbound)
          | _ :: _, Module_alias _ -> Through_alias
          | _ :: _, _ -> Unbound))
  ;;

  (* [names] from within [module_], if they name [t]'s declarations, so that
     they are found before [t] is added to its module. *)
  let find_from t (module_ : module_) namespace names : Found.t =
    match t with
    | None -> Absent
    | Some t ->
      if List.equal String.equal module_.path t.path
      then find t.toplevels ~path:t.path namespace names
      else (
        match names with
        | head :: (_ :: _ as rest)
          when t.spliced
               && List.equal String.equal (module_.path @ [ head ]) t.path ->
          (match find t.toplevels ~path:t.path namespace rest with
           | Found name -> Found name
           | Through_alias -> Through_alias
           | Absent | Unbound -> Unbound)
        | _ -> Absent)
  ;;
end

(* [name] of [module_] then [rest], from outside it, past [blocked]. Errors of
   names not found are passed through [hint]. *)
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
    | [] -> Member namespace, name
    | _ :: _ -> Module, name
  in
  match%bind.Result lookup (at_end module_) member with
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
    (match rest with
     | [] -> Ok (join (module_.path @ [ name ]))
     | next :: rest ->
       let%bind.Result module_ =
         open_module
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
    if after_failed_splice (at_end module_) member
    then Error Typecheck_error.already_reported
    else
      Error
        (hint
           (Typecheck_error.create ~loc (with_note kind ~blocked ~after:None)))
;;

let rec has_path module_ namespace = function
  | [] -> false
  | [ name ] -> Hashtbl.mem module_.members (Member namespace, name)
  | name :: rest ->
    Hashtbl.find module_.modules name
    |> Option.exists ~f:(fun module_ -> has_path module_ namespace rest)
;;

(* [error] for [head :: rest], found in [found], unless it shadows the prelude's
   [head], which has [rest]. *)
let with_prelude_hint found ~head ~rest namespace (error : Typecheck_error.t) =
  match found.module_.program.outside with
  | Some prelude when has_path prelude.module_ namespace (head :: rest) ->
    { error with
      kind =
        Shadowed_prelude_module
          { error = error.kind
          ; module_ = head
          ; shadowed_by = (Hashtbl.find_exn found.module_.modules head).loc
          }
    }
  | Some _ | None -> error
;;

module Resolved = struct
  type t =
    | Found of string
    | Unbound (* Its first name is not found. *)
end

module Type_visibility = struct
  type t =
    | Transparent
    | Abstract
    | Hidden
  [@@deriving sexp_of, compare, equal]
end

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
  match Module_path.to_segments module_ with
  | [] -> Transparent
  | segments ->
    (match module_at t segments with
     | None ->
       raise_s
         [%message
           "Module_scope.type_visibility: unknown module"
             (canonical_name : Canonical_name.t)]
     | Some module_ ->
       let views = seal_views t module_ type_name in
       if List.exists views ~f:(fun seals ->
            let declared = List.filter_map seals ~f:sig_type in
            (not (List.is_empty declared))
            && List.for_all declared ~f:(fun (decl : Type_decl.t) ->
              match decl.kind with
              | Abstract -> true
              | _ -> false))
       then Abstract
       else if List.exists views ~f:(fun seals ->
                 List.is_empty (List.filter_map seals ~f:sig_type))
       then Hidden
       else Transparent)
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
              || List.is_prefix vp_path ~prefix:target.path ~equal:String.equal
           then Some target.path
           else view_target_for ~seen:(m :: seen) target
         | Error _ -> None))
  in
  let rec step ~seen_paths segs =
    if List.mem seen_paths segs ~equal:[%equal: string list]
    then None
    else (
      let rec scan prefix rest =
        match rest with
        | [] -> None
        | seg :: rest' ->
          let prefix' = prefix @ [ seg ] in
          (match module_at viewpoint prefix' with
           | None -> None
           | Some m ->
             (match view_target_for ~seen:[] m with
              | Some target_path ->
                let rewritten = target_path @ rest' in
                (match step ~seen_paths:(segs :: seen_paths) rewritten with
                 | Some deeper -> Some deeper
                 | None -> Some rewritten)
              | None -> scan prefix' rest'))
      in
      scan [] segs)
  in
  Option.map
    (step ~seen_paths:[] (Module_path.to_segments name.module_))
    ~f:(fun segs ->
      Canonical_name.create (Module_path.of_segments segs) name.name)
;;

(* Past a seal whose signature declares a type manifest, the type is as the
   signature writes it, in the scope of the signature's module: the outermost
   such seal. *)
let sig_manifest t name =
  let { Canonical_name.module_; name = type_name } =
    Canonical_name.of_string name
  in
  match module_at t (Module_path.to_segments module_) with
  | None -> None
  | Some module_ ->
    List.find_map (seal_views t module_ type_name) ~f:(fun seals ->
      List.find_map seals ~f:(fun seal ->
        match sig_type seal with
        | Some ({ kind = Alias _ | Variant _ | Record _; _ } as decl) ->
          Some (seal.module_, decl)
        | Some { kind = Abstract | Splice _ | Malformed _; _ } | None -> None))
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
    match sealed_hiding ~through:crossed.through t name namespace with
    | None -> Ok (Resolved.Found name, blocked)
    | Some (module_, erroneous) ->
      Error
        (Typecheck_error.create
           ~loc
           (Hidden_by_signature { error = unbound path; module_; erroneous }))
  in
  let t, names = start t path in
  match (names :> string list) with
  | [] -> assert false
  | [ name ] ->
    let%bind.Result { scope; blocked } =
      find_scope t (Member namespace, name)
    in
    (match scope with
     | Some scope -> sealed_check (canonical_name scope name) ~blocked
     | None -> Ok (Resolved.Unbound, blocked))
  | head :: member :: rest ->
    (match%bind.Result find_scope ~modules_ordered t (Module, head) with
     | { scope = None; blocked } -> Ok (Resolved.Unbound, blocked)
     | { scope = Some found; blocked } ->
       crossed.from <- Some found.module_;
       (match
          Generated.find_from
            generated
            found.module_
            namespace
            (names :> string list)
        with
        | Found name -> Ok (Resolved.Found name, blocked)
        | Unbound -> Error (Typecheck_error.create ~loc (unbound path))
        | Absent | Through_alias ->
          let%bind.Result module_ =
            open_module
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
                (with_prelude_hint found ~head ~rest:(member :: rest) namespace)
          in
          sealed_check name ~blocked))
;;

(* The error for [path], whose first name is not found from [t] past [blocked]. *)
let unbound_head t namespace (path : Decl_path.t) ~loc ~unbound ~blocked =
  let t, names = start t path in
  let member, kind, loc =
    match (names :> string list), namespace with
    | [], _ -> assert false
    | [ name ], _ -> (Member_kind.Member namespace, name), unbound path, loc
    | head :: _, Namespace.Value when Prim.is_module head ->
      (Module, head), unbound path, loc
    | head :: _, _ ->
      ( (Module, head)
      , Typecheck_error.Kind.Unbound_module (with_names path [ head ])
      , prefix_loc loc ~path ~written:[ head ] )
  in
  if after_failed_splice t member
  then Typecheck_error.already_reported
  else (
    let after =
      match blocked with
      | Some _ -> None
      | None -> generated_after t member
    in
    Typecheck_error.create ~loc (with_note kind ~blocked ~after))
;;

module Peek = struct
  type t =
    | Found of string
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
         | Done _ | Failed -> false)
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
      | `Hidden | `Absent -> outward t)
  and outward (t : t) =
    match t.module_.enclosing with
    | Some t -> search t
    | None -> `Not_found
  in
  search t
;;

let open_module_unforced (module_ : module_) name =
  let module_ = Hashtbl.find_exn module_.modules name in
  match module_.splice with
  | None -> `Ok module_
  | Some splice ->
    (match splice.state with
     | Done _ -> `Ok module_
     | Pending | Forcing -> `Needs_splice
     | Failed -> `Not_found)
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
  | Resolved decl -> Found (Decl_name.canonical_string decl)
  | Path _ | Root _ ->
    let t, names = start t path in
    (match (names :> string list) with
     | [] -> assert false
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
                 when match (names :> string list) with
                      | [ name ] ->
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

let all_paths_resolved decl =
  let resolved = ref true in
  ignore
    (map_decl_paths decl ~f:(fun path ->
       (match path.txt with
        | Resolved _ -> ()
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
  let names = String.split name ~on:'.' in
  match
    Option.bind
      (module_at scope (List.drop_last_exn names))
      ~f:(fun module_ ->
        Hashtbl.find module_.module_types (List.last_exn names))
  with
  | Some (mty, scope) -> Ok (name, mty, scope)
  | None -> Error (Typecheck_error.create ~loc (Unbound_module_type path))
;;

exception Unresolved_sig_path

let invalid_constraint ~loc message =
  Typecheck_error.create ~loc (Invalid_constraint message)
;;

(* What an alias a signature declares names. *)
module Sig_alias = struct
  type t =
    | Declared of string list
    (* The canonical names of a module a signature declares. *)
    | Module of module_
end

(* The names of the types and modules of enclosing signatures, by the canonical
   names of the types and modules they describe. *)
module Outer = struct
  type self_module =
    { path : string list
    ; types : String.Set.t
    ; modules : String.Set.t
    ; aliases : Sig_alias.t String.Map.t
    }

  type t =
    { types : string String.Map.t
    ; modules : string String.Map.t
    ; aliases : Sig_alias.t String.Map.t
    ; selves : self_module String.Map.t
    ; module_types : module_type String.Map.t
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

  let add_self t name self_module =
    { t with selves = Map.set t.selves ~key:name ~data:self_module }
  ;;
end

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

(* The module types being expanded, by canonical name: one met again is defined
   in terms of itself, raising [Module_type_cycle] up to the outermost. *)
let expanding = String.Hash_set.create ()
let work = Work.create "typecheck.module_types"

exception Module_type_cycle of string

(* Where the canonical names of the module types elaborated are collected. *)
let named_used : String.Hash_set.t option ref = ref None

let drop_all ~self =
  note_dropped [ { Dropped.self; item = None } ];
  []
;;

let rec elaborate_sig
  ?(is_module = false)
  (mty : Module_type.t)
  scope
  ~self
  ~(outer : Outer.t)
  ~report
  =
  match mty.txt with
  | Sig items -> elaborate_items ~is_module items scope ~self ~outer ~report
  | Path (Path names)
    when match (names :> string list) with
         | [ name ] -> Map.mem outer.module_types name
         | _ -> false ->
    let { Outer.mty; outer } =
      Map.find_exn outer.module_types (List.hd_exn (names :> string list))
    in
    elaborate_sig ~is_module:false mty scope ~self ~outer ~report:ignore
  | Path path ->
    let expansions = scope.module_.program.expansions in
    let named = named_sig scope path ~loc:mty.loc in
    (match named, !named_used with
     | Ok (name, _, _), Some used -> Hash_set.add used name
     | _ -> ());
    (match named with
     | Ok (name, _, _) when Hash_set.mem expanding name ->
       raise (Module_type_cycle name)
     | Ok (name, _, _) when Hashtbl.mem expansions { name; self } ->
       let items, dropped = Hashtbl.find_exn expansions { name; self } in
       note_dropped dropped;
       items
     | Ok (name, mty', at) ->
       let outermost = Hash_set.is_empty expanding in
       Hash_set.add expanding name;
       (match
          Exn.protect
            ~f:(fun () ->
              collecting_dropped (fun () ->
                elaborate_sig
                  ~is_module:false
                  mty'
                  at
                  ~self
                  ~outer:Outer.empty
                  ~report:ignore))
            ~finally:(fun () -> Hash_set.remove expanding name)
        with
        | items, dropped ->
          Hashtbl.set expansions ~key:{ name; self } ~data:(items, dropped);
          note_dropped dropped;
          items
        | exception Module_type_cycle name when outermost ->
          report
            (Typecheck_error.create
               ~loc:mty.loc
               (Module_type_cycle (Prelude_path.to_string_hum name)));
          drop_all ~self)
     | Error error ->
       report error;
       drop_all ~self)
  | With (inner, constraint_) ->
    let items = elaborate_sig ~is_module inner scope ~self ~outer ~report in
    constrain items constraint_ scope ~outer ~report ~loc:mty.loc

and elaborate_items ~is_module items scope ~self ~outer ~report =
  Work.incr work;
  let declared = ref Item_namespace.Name.Set.empty in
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
         Type_decl_check.error ~type_name:(join (self @ [ decl.name.txt ])) decl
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
               ~data:(join (self @ [ decl.name.txt ]))
         }
       | Module (name, _) ->
         Outer.add_module outer name.txt (join (self @ [ name.txt ]))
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
          (elaborate_sig mty scope ~self ~outer:!before ~report)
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
      Error Typecheck_error.already_reported
    | None ->
      Hashtbl.set alias_results ~key:name ~data:None;
      let target = List.Assoc.find_exn aliases name ~equal:String.equal in
      let result =
        match local_target target with
        | _ when Hash_set.mem cyclic name ->
          Error
            (Typecheck_error.create
               ~loc:target.loc
               (Module_alias_cycle (join (self @ [ name ]))))
        | result -> result
      in
      Hashtbl.set alias_results ~key:name ~data:(Some result);
      result
  and local_target (target : Decl_path.t Located.t) =
    let local names : (Sig_alias.t, _) Result.t option =
      match names with
      | first :: _ when is_module_item first ->
        Some (Ok (Declared (self @ names)))
      | first :: more when is_alias first ->
        Some
          (match local_alias first with
           | Ok alias -> sig_alias_member scope alias more ~loc:target.loc
           | Error _ -> Error Typecheck_error.already_reported)
      | _ -> None
    in
    let found =
      match target.txt with
      | Path names -> local (names :> string list)
      | Resolved decl ->
        let names = Canonical_name.to_segments decl.name in
        if List.length names > List.length self
           && List.is_prefix names ~prefix:self ~equal:String.equal
        then local (List.drop names (List.length self))
        else None
      | Root _ -> None
    in
    match found with
    | Some result -> result
    | None -> sig_alias scope target ~outer
  in
  let local_path names =
    List.length names > List.length self
    && List.is_prefix names ~prefix:self ~equal:String.equal
  in
  let self_name = if is_module then List.last self else None in
  let resolve (path : Decl_path.t Located.t) =
    match path.txt with
    | Path names ->
      (match (names :> string list) with
       | [ name ] when List.mem types name ~equal:String.equal -> path
       | name :: _ :: _ when is_module_item name -> path
       | name :: (_ :: _ as rest) when is_alias name ->
         (match local_alias name with
          | Error _ -> raise Unresolved_sig_path
          | Ok (Declared names) when local_path names -> path
          | Ok alias -> through_alias scope alias rest path ~report)
       | name :: (_ :: _ as rest)
         when Option.equal String.equal self_name (Some name) ->
         (match rest with
          | [ ty ] when List.mem types ty ~equal:String.equal ->
            { path with txt = Decl_path.resolved (join (self @ [ ty ])) }
          | sub :: (_ :: _ as more) when is_module_item sub ->
            { path with txt = Decl_path.resolved (join (self @ (sub :: more))) }
          | sub :: (_ :: _ as more) when is_alias sub ->
            (match local_alias sub with
             | Error _ -> raise Unresolved_sig_path
             | Ok alias -> through_alias scope alias more path ~report)
          | _ -> resolve_outer scope path ~outer ~report)
       | _ -> resolve_outer scope path ~outer ~report)
    | Root _ | Resolved _ -> resolve_outer scope path ~outer ~report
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
            Map.set map ~key:name ~data:(join (self @ [ name ])))
      }
    in
    ref
      (match self_name with
       | Some name -> Outer.add_self base name !self_record
       | None -> base)
  in
  let nested ~is_module name mty ~(sees : Outer.t) =
    { mty with
      Located.txt =
        Module_type.Sig
          (elaborate_sig
             ~is_module
             mty
             scope
             ~self:(self @ [ name ])
             ~outer:{ sees with module_types = !module_types }
             ~report)
    }
  in
  let elaborate_item = function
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
           Module (name, nested ~is_module:true name.txt mty ~sees:!ordered)
         | Module_alias (name, target) ->
           (match local_alias name.txt, target.txt with
            | Error error, _ ->
              report error;
              raise Unresolved_sig_path
            | Ok _, Path names
              when let first = List.hd_exn (names :> string list) in
                   is_module_item first || is_alias first ->
              Module_alias
                ( name
                , { target with
                    txt =
                      Decl_path.resolved (join (self @ (names :> string list)))
                  } )
            | Ok (Declared names), _ ->
              Module_alias
                (name, { target with txt = Decl_path.resolved (join names) })
            | Ok (Module module_), _ ->
              Module_alias
                ( name
                , { target with txt = Decl_path.resolved (join module_.path) }
                ))
         | Module_type (name, mty) ->
           Module_type
             (name, nested ~is_module:false name.txt mty ~sees:!ordered)
         | Include _ -> assert false
       with
       | txt -> Some { item with txt }
       | exception Unresolved_sig_path ->
         note_dropped [ { Dropped.self; item = Some item } ];
         None)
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
       ordered
       := Outer.add_module !ordered name.txt (join (self @ [ name.txt ]));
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

(* [path] to the type [rest] of the module [alias] names. *)
and through_alias
  scope
  (alias : Sig_alias.t)
  rest
  (path : Decl_path.t Located.t)
  ~report
  =
  match alias with
  | Declared names ->
    { path with txt = Decl_path.resolved (join (names @ rest)) }
  | Module module_ ->
    (match
       find
         (at_end module_)
         Type
         (Path (Path.of_list_exn rest))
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
  | Declared names, _ -> Ok (Declared (names @ more))
  | Module module_, _ ->
    find_module scope (Decl_path.resolved (join (module_.path @ more))) ~loc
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
  match target.txt with
  | Path names ->
    (match (names :> string list) with
     | first :: more when Map.mem outer.modules first ->
       Ok
         (Declared
            (String.split (Map.find_exn outer.modules first) ~on:'.' @ more))
     | first :: more when Map.mem outer.aliases first ->
       sig_alias_member
         scope
         (Map.find_exn outer.aliases first)
         more
         ~loc:target.loc
     | _ -> found ())
  | Root _ -> found ()
  | Resolved decl ->
    let names = Canonical_name.to_segments decl.name in
    (match module_at scope names with
     | Some module_ -> Ok (Module (followed module_))
     | None -> Ok (Declared names))

(* [path], [Resolved] at [scope] unless it names a type or module of an
   enclosing signature. *)
and resolve_outer
  scope
  (path : Decl_path.t Located.t)
  ~(outer : Outer.t)
  ~report
  =
  let resolved name = { path with txt = Decl_path.resolved name } in
  match path.txt with
  | Resolved _ -> path
  | Path names ->
    let fallback () =
      match (names :> string list) with
      | name :: (_ :: _ as rest) when Map.mem outer.modules name ->
        resolved (join (Map.find_exn outer.modules name :: rest))
      | name :: (_ :: _ as rest) when Map.mem outer.aliases name ->
        through_alias scope (Map.find_exn outer.aliases name) rest path ~report
      | _ -> resolve_at scope path ~report
    in
    (match (names :> string list) with
     | [ name ] when Map.mem outer.types name ->
       resolved (Map.find_exn outer.types name)
     | name :: (_ :: _ as rest) when Map.mem outer.selves name ->
       (match Map.find_exn outer.selves name, rest with
        | self_mod, [ ty ] when Set.mem self_mod.types ty ->
          resolved (join (self_mod.path @ [ ty ]))
        | self_mod, sub :: (_ :: _ as more) when Set.mem self_mod.modules sub ->
          resolved (join (self_mod.path @ (sub :: more)))
        | self_mod, sub :: (_ :: _ as more) when Map.mem self_mod.aliases sub ->
          through_alias
            scope
            (Map.find_exn self_mod.aliases sub)
            more
            path
            ~report
        | _ -> fallback ())
     | _ -> fallback ())
  | Root _ -> resolve_at scope path ~report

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
  ~outer
  ~report
  ~loc
  =
  let resolve path = resolve_outer scope path ~outer ~report in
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
    (match Type_decl_check.duplicate_param ~type_name:name with_decl with
     | Some duplicate ->
       report duplicate;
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
       let rec strengthen items ~prefix =
         List.filter_map items ~f:(fun (item : Module_type.Item.t) ->
           match item.txt with
           | Type ({ kind = Abstract; _ } as decl) ->
             let path =
               match target.txt with
               | Path names ->
                 Decl_path.Path
                   (Path.of_list_exn
                      ((names :> string list) @ prefix @ [ decl.name.txt ]))
               | Root names ->
                 Root
                   (Path.of_list_exn
                      ((names :> string list) @ prefix @ [ decl.name.txt ]))
               | Decl_path.Resolved target ->
                 Decl_path.resolved
                   (String.concat
                      ~sep:"."
                      ((Decl_name.canonical_string target :: prefix)
                       @ [ decl.name.txt ]))
             in
             (match resolve { target with txt = path } with
              | exception Unresolved_sig_path -> None
              | path ->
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
                Some
                  (Located.create
                     ~loc
                     (Module_type.Item.Type
                        { decl with
                          kind = Alias { path with txt = Con (path, args) }
                        })))
           | Module (sub, ({ txt = Sig sub_items; _ } as mty)) ->
             Some
               { item with
                 txt =
                   Module_type.Item.Module
                     ( sub
                     , { mty with
                         txt =
                           Module_type.Sig
                             (strengthen
                                sub_items
                                ~prefix:(prefix @ [ sub.txt ]))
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
         | _ -> item))
;;

let () =
  elaborate_seal
  := fun module_ mty scope ->
       elaborate_sig
         ~is_module:true
         mty
         scope
         ~self:module_.path
         ~outer:Outer.empty
         ~report:ignore
;;

module Elaborated_signature = struct
  type t =
    { items : Module_type.Item.t list
    ; module_types : string list
    ; complete : bool
    }
end

let elaborate_signature ?(is_module = false) t mty ~self ~report
  : Elaborated_signature.t
  =
  let outer = !named_used in
  let used = String.Hash_set.create () in
  named_used := Some used;
  let items, dropped =
    Exn.protect
      ~f:(fun () ->
        collecting_dropped (fun () ->
          elaborate_sig ~is_module mty t ~self ~outer:Outer.empty ~report))
      ~finally:(fun () -> named_used := outer)
  in
  { items
  ; module_types = Hash_set.to_list used
  ; complete = List.is_empty dropped
  }
;;

let dropped_within (t : t) self =
  let rec go (module_ : module_) =
    List.exists
      (Option.value_map module_.sig_ ~default:[] ~f:snd)
      ~f:(fun (dropped : Dropped.t) ->
        List.is_prefix dropped.self ~prefix:self ~equal:String.equal)
    || Option.exists module_.enclosing ~f:(fun enclosing ->
      go enclosing.module_)
  in
  go t.module_
;;

module Value = struct
  type t =
    | Toplevel of
        { name : string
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
let path_seals t name ~(crossed : Crossed.t) =
  let { Canonical_name.module_; name = member } =
    Canonical_name.of_string name
  in
  match module_at t (Module_path.to_segments module_) with
  | None -> []
  | Some module_ ->
    List.concat (seal_views ~through:crossed.through t module_ member)
;;

(* The views [crossed] records seen as views, outermost first. *)
let crossed_views ~(crossed : Crossed.t) =
  List.stable_dedup crossed.views ~compare:Decl_name.View.compare
;;

let find_seen_named t namespace path ~loc ~unbound =
  let crossed = Crossed.create () in
  match%bind.Result find_path ~crossed t namespace path ~loc ~unbound with
  | Found name, None ->
    Ok (name, path_seals t name ~crossed, crossed_views ~crossed)
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked ->
    Error (unbound_head t namespace path ~loc ~unbound ~blocked)
;;

let find_seen t namespace path ~loc ~unbound =
  let crossed = Crossed.create () in
  match%bind.Result find_path ~crossed t namespace path ~loc ~unbound with
  | Found name, None -> Ok (name, path_seals t name ~crossed)
  | Found _, Some splice -> Error (cycle splice ~name:path ~loc)
  | Unbound, blocked ->
    Error (unbound_head t namespace path ~loc ~unbound ~blocked)
;;

(* The member [decl] names seen from [t] through its views (folded innermost to
   outermost), as the root path naming it through them would be: each module
   found structurally, from the root of the resulting canonical path, gated by
   the seals between [t] and it. *)
let find_through_view t namespace (decl : Decl_name.t) ~loc ~unbound =
  let names =
    Canonical_name.to_segments (Option.value_exn (Decl_name.through_view decl))
  in
  let path = Decl_path.Root (Path.of_list_exn names) in
  let crossed = Crossed.create () in
  let unbound_error () = Typecheck_error.create ~loc (unbound path) in
  match root_of t names with
  | None -> Error (unbound_error ())
  | Some root ->
    (match List.drop names (List.length root.path) with
     | [] | [ _ ] -> Error (unbound_error ())
     | head :: member :: rest ->
       if not (Hashtbl.mem root.modules head)
       then Error (unbound_error ())
       else (
         crossed.from <- Some root;
         let%bind.Result module_ =
           open_module
             ~crossed
             root
             head
             ~rest:(member :: rest)
             ~viewpoint:t
             ~path
             ~loc
         in
         let%bind.Result name =
           find_member
             ~viewpoint:t
             ~crossed
             module_
             namespace
             member
             rest
             ~path
             ~written:[ head ]
             ~loc
             ~unbound
             ~blocked:None
             ~hint:Fn.id
         in
         match sealed_hiding ~through:crossed.through t name namespace with
         | Some (module_, erroneous) ->
           Error
             (Typecheck_error.create
                ~loc
                (Hidden_by_signature
                   { error = unbound path; module_; erroneous }))
         | None -> Ok (name, path_seals t name ~crossed)))
;;

(* The views of the program and the prelude, but those within views, which a
   path through them crosses. *)
let all_views t =
  let rec walk (module_ : module_) =
    Hashtbl.data module_.modules
    |> List.sort ~compare:(fun (a : module_) b ->
      List.compare String.compare a.path b.path)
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
    let canonical = Decl_name.canonical_string decl in
    (match hiding_seal t canonical namespace with
     | None -> Ok (canonical, crossed_seals t canonical)
     | Some (sealed, erroneous) ->
       (* Named canonically, as code checked inside a module a signature hides
          names its members: seen through the unique view exposing it (distinct
          views have distinct seals, so multiple exposing views are rejected as
          [Ambiguous_view]). *)
       let seen =
         List.filter_map (all_views t) ~f:(fun (view : module_) ->
           let target = Module_path.of_segments (final view).path in
           if Decl_name.within decl.name ~module_:target
           then
             find_through_view
               t
               namespace
               { decl with
                 views =
                   [ { path = Module_path.of_segments view.path; target } ]
               }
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
                  { error = unbound (Decl_path.Path (Path.of_string canonical))
                  ; module_ = sealed
                  ; erroneous
                  }))
        | (_, first) :: others ->
          if List.for_all others ~f:(fun (_, other) ->
               [%equal: string * (string list * string) list]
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
                          Module_path.of_segments view.path)
                    }))))
;;

let at_path t (path : Module_path.t) =
  Option.map (module_at t (Module_path.to_segments path)) ~f:at_end
;;

(* Prims are outside the root module, so found only where the program has
   nothing of their name: no value, or no module for a path. The prelude also
   names them as [Prim.<prim>] (eg. [Prim.String.length], as [Core.String] hides
   [String.length]), which nothing shadows. *)
let find_value t path ~loc : (Value.t, _) Result.t =
  let in_prelude =
    lazy (Option.is_some (Prelude_path.relative (canonical_name t "_")))
  in
  let names =
    match (path : Decl_path.t) with
    | Path names | Root names -> names
    | Resolved _ -> raise_s [%message "Module_scope.find_value: resolved"]
  in
  match (names :> string list) with
  | "Prim" :: (_ :: _ as prim) when Lazy.force in_prelude ->
    (match Prim.find (Path.of_list_exn prim) with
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
            ; seals = path_seals t name ~crossed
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
        | None, None, None, Path names
          when List.length (names :> string list) = 1 -> Ok Unbound
        | None, _, _, _ ->
          Error (unbound_head t Value path ~loc ~unbound:not_in_scope ~blocked)))
;;

let unbound_value t path ~loc =
  unbound_head t Value path ~loc ~unbound:not_in_scope ~blocked:None
;;

let iter_declarations t ~f =
  let force splice =
    match force splice with
    | Forced | Failed -> ()
    | Uses_unfinished ->
      raise_s
        [%message
          "Module_scope.iter_declarations: a splice uses an unfinished toplevel"]
  in
  let rec iter_module module_ =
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
        f scope toplevel ~generated_by;
        (match (fst (Toplevel.unattributed toplevel)).txt with
         | Module (name, _)
         | Sealed_module (name, _, _)
         | Module_splice (name, _, _) ->
           iter_module (Hashtbl.find_exn scope.module_.modules name.txt)
         | Module_alias (name, _, _)
           when is_view (Hashtbl.find_exn scope.module_.modules name.txt) ->
           let module_ = Hashtbl.find_exn scope.module_.modules name.txt in
           Option.iter module_.alias ~f:(fun alias ->
             populate_view module_ alias;
             iter_module module_)
         | Let _
         | Let_nonrec _
         | Let_mut _
         | Type _
         | Exception _
         | External _
         | Malformed_exception _
         | Expect_test _
         | Bench _
         | Module_alias _
         | Module_type _
         | Include _
         | Attributed _
         | Attribute _ -> ()))
  in
  iter_module t.module_
;;

let defining (t : t) name =
  match (Hashtbl.find_exn t.module_.definitions name).state with
  | Forcing -> true
  | Pending | Done _ | Failed -> false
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
  | Pending | Done _ | Failed ->
    (match force splice with
     | Forced -> Ok ()
     | Failed -> Error Typecheck_error.already_reported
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
      { path = in_module @ [ name ]; toplevels; spliced = true }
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
  | Resolved _ ->
    raise_s [%message "Module_scope: a resolved path is not looked up"]
  | Root _ -> from_splice path
  | Path names ->
    let names = (names :> string list) in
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
          Generated.find
            (body modules)
            ~path:(generated.path @ modules)
            namespace
            names
        with
        | Found name -> Some name
        | Through_alias -> from_splice path
        | Unbound -> None
        | Absent -> within (depth - 1))
    in
    (match names with
     | [ name ] when Set.mem locals name -> None
     | _ -> within (List.length modules))
;;

let path_from_splice splice toplevels namespace ~modules ~locals path =
  let resolve =
    resolve_in_expansion splice toplevels namespace ~modules ~locals
  in
  let%bind.Option name, through_view =
    match (path : Decl_path.t) with
    | Resolved decl ->
      Some
        ( Decl_name.canonical_string decl
        , Option.map (Decl_name.through_view decl) ~f:Canonical_name.to_segments
        )
    | Path _ | Root _ -> Option.map (resolve path) ~f:(fun name -> name, None)
  in
  let resolves path =
    Option.some_if (Option.equal String.equal (resolve path) (Some name)) path
  in
  (* Through a view, the path names the view, which sees it through it. *)
  let names, shortest =
    match through_view with
    | Some names ->
      let view_depth =
        match path with
        | Resolved { views = view :: _; _ } ->
          List.length names
          - List.length (Module_path.to_segments view.path)
          + 1
        | Resolved { views = []; _ } | Path _ | Root _ -> 1
      in
      names, view_depth
    | None -> String.split name ~on:'.', 1
  in
  List.init
    (List.length names - shortest + 1)
    ~f:(fun i ->
      Decl_path.Path
        (Path.of_list_exn (List.drop names (List.length names - shortest - i))))
  |> List.find_map ~f:resolves
  |> function
  | Some path -> Some path
  | None ->
    resolves
      (Root
         (Path.of_string
            (Prelude_path.root_path (String.concat ~sep:"." names))))
;;

let without t namespace name =
  { t with hidden = Some (Member_kind.Member namespace, name) }
;;

let module_type_scope t name =
  snd (Hashtbl.find_exn t.module_.module_types name)
;;

let resolve_alias t name =
  let module_ = Hashtbl.find_exn t.module_.modules name in
  match module_.alias with
  | None -> Ok None
  | Some alias ->
    (match alias_target module_ alias, alias.state with
     | Ok target, _ -> Ok (Some (at_end target))
     | Error _, Unresolvable error -> Error error
     | Error error, (Unresolved | Resolving | Resolved _) -> Error error)
;;

let underlying t name =
  let rec go (module_ : module_) =
    match module_.alias with
    | None -> Ok (at_end module_)
    | Some alias -> Result.bind (alias_target module_ alias) ~f:go
  in
  go (Hashtbl.find_exn t.module_.modules name)
;;

let view_exceptions t name =
  let module_ = Hashtbl.find_exn t.module_.modules name in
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

let is_view t name = is_view (Hashtbl.find_exn t.module_.modules name)

let is_described_view t name =
  let module_ = Hashtbl.find_exn t.module_.modules name in
  Option.is_some module_.alias
  && Option.is_none module_.seal
  && Option.is_some (implied_items module_)
;;

let rec scopes_out t =
  t
  ::
  (match t.module_.enclosing with
   | Some enclosing -> scopes_out (at_end enclosing.module_)
   | None -> [])
;;

let checked_as_target t name ~viewpoint =
  seen_as_target (Hashtbl.find_exn t.module_.modules name) ~viewpoint
;;

let printable_items t ~name items =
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
  let unresolve levels (path : Decl_path.t Located.t) =
    let declared_within inner names =
      List.exists inner ~f:(fun (_, types, modules) ->
        match names with
        | [ name ] -> Set.mem types name
        | first :: _ -> Set.mem modules first
        | [] -> false)
    in
    match path.txt with
    | Resolved decl ->
      let canonical = Decl_name.canonical_string decl in
      let shown =
        match Prelude_path.relative canonical with
        | Some _ ->
          Prelude_path.to_string_hum canonical ~shadowed:(fun relative ->
            Prelude_path.shadowed relative ~has:(fun kind name ->
              List.exists levels ~f:(fun (_, types, modules) ->
                match kind with
                | `Type -> Set.mem types name
                | `Module -> Set.mem modules name)))
        | None ->
          let names = String.split canonical ~on:'.' in
          let rec relative inner = function
            | [] -> canonical
            | ((self, _, _) as level) :: outer ->
              (match
                 if List.is_prefix names ~prefix:self ~equal:String.equal
                 then List.drop names (List.length self)
                 else []
               with
               | _ :: _ as rest when not (declared_within inner rest) ->
                 String.concat rest ~sep:"."
               | _ -> relative (inner @ [ level ]) outer)
          in
          relative [] (levels @ Lazy.force modules_out)
      in
      { path with txt = Decl_path.Path (Path.of_string shown) }
    | Path _ | Root _ -> path
  in
  let rec items_ levels items =
    let levels = levels items in
    List.map items ~f:(item levels)
  and item levels (item : Module_type.Item.t) =
    let unresolve = unresolve levels in
    let nested name (sub : Module_type.Item.t list) =
      let self, _, _ = List.hd_exn levels in
      items_ (fun sub -> level (self @ [ name ]) sub :: levels) sub
    in
    let txt : Module_type.Item.desc =
      match item.txt with
      | Type decl -> Type (map_decl_paths decl ~f:unresolve)
      | Val { name; mut_; ty } ->
        Val { name; mut_; ty = map_type_paths ty ~f:unresolve }
      | Exception (name, tys) ->
        Exception (name, List.map tys ~f:(map_type_paths ~f:unresolve))
      | Module (name, ({ txt = Sig sub; _ } as mty)) ->
        Module (name, { mty with txt = Sig (nested name.txt sub) })
      | Module_type (name, ({ txt = Sig sub; _ } as mty)) ->
        Module_type (name, { mty with txt = Sig (nested name.txt sub) })
      | Module_alias (name, target) -> Module_alias (name, unresolve target)
      | (Module _ | Module_type _ | Include _) as txt -> txt
    in
    { item with txt }
  in
  items_ (fun items -> [ level (t.module_.path @ [ name ]) items ]) items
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
        (match alias_target module_ alias with
         | Ok target -> view t target.path
         | Error _ -> Hidden)
      | [], None -> Members (at_end module_))
;;

let root_path t name =
  let root = (root t).module_ in
  let names = String.split name ~on:'.' in
  if List.is_prefix names ~prefix:root.path ~equal:String.equal
  then (
    match List.drop names (List.length root.path) with
    | [] -> None
    | names -> Some (Decl_path.Root (Path.of_list_exn names)))
  else None
;;

let member_path (path : Decl_path.t) name : Decl_path.t =
  match path with
  | Path names | Root names ->
    with_names path ((names :> string list) @ [ name ])
  | Resolved prefix ->
    Resolved
      { prefix with
        name =
          Canonical_name.create
            (Module_path.child prefix.name.module_ prefix.name.name)
            name
      }
;;

let alias_source t name =
  Option.bind (Hashtbl.find t.module_.modules name) ~f:(fun module_ ->
    Option.map module_.alias ~f:(fun alias -> alias.from, alias.target.txt))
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

let followed_path t name =
  Option.map
    (module_at t (String.split name ~on:'.'))
    ~f:(fun module_ -> (followed module_).path)
;;
