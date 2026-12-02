open! Import

(* The ids of each unit start at a multiple of this, those of a program at 0. *)
let id_block = 100_000_000
let work = Work.create "typecheck.prelude_units"

module Unit = struct
  type t =
    { name : string
    ; members : string list
    ; deps : t list
    (** The units it uses, transitively, each after those it uses. *)
    ; toplevels : (string * Toplevel_binding.t) list
    ; types : Type_env.Slice.t
    ; type_decls : (string * Signature.Type_decl.t) list
    ; ident_info : Typed.Ident_info.t Typed.Ident.Map.t
    ; sccs : (Typed.Scc.t * Typed.Allocation.t list) list
    ; mutable_idents : Typed.Ident.t list
    ; errors : (Typecheck_error.t * Typed.Ident.t option) list
    ; uses : (Typed.Ident.t * Typed.Ident.t list) list
    }
end

module State = struct
  type t =
    | Checking
    | Checked of Unit.t
end

type t =
  { scope : Module_scope.t
  ; builtins : Module_scope.t
  ; const_toplevels : bool
  ; items : (Module_scope.t * Syntax.Toplevel.t) Queue.t String.Table.t
  ; index : int String.Table.t (** Of each unit, in order of declaration. *)
  ; group : string String.Table.t
  (** Of each unit using another that uses it, the first unit of their group,
      checked as one. *)
  ; externals : (string * Loc.t) Queue.t
  ; errors : Typecheck_error.t Queue.t
  ; states : State.t String.Table.t
  ; deps : Unit.t Queue.t String.Table.t
  (** Of the units being checked, those added so far. *)
  }

type check =
  t
  -> name:string
  -> first_id:int
  -> on_type_decl:(name:string -> decl:Signature.Type_decl.t -> unit)
  -> (Module_scope.t * Syntax.Toplevel.t) list
  -> Program_env.t

let scope t = t.scope
let const_toplevels t = t.const_toplevels

let no_splices splice : (_, Module_scope.Force_error.t) Result.t =
  Error
    (Failed
       (Typecheck_error.create
          ~loc:(Module_scope.Splice.loc splice)
          (Declaration_splice_failed
             (Error.of_string "the prelude cannot have declaration splices"))))
;;

let unit_of_path = function
  | _root :: "Core" :: module_ :: _ -> "Core." ^ module_
  | _ -> "prelude"
;;

let unit_of_name name =
  Option.map (Prelude_path.relative name) ~f:(fun relative ->
    match String.split relative ~on:'.' with
    | "Core" :: module_ :: _ :: _ -> "Core." ^ module_
    | _ -> "prelude")
;;

let create toplevels ~const_toplevels =
  let builtins =
    Module_scope.create_root
      ~types:(Set.to_list Type_env.builtin_names)
      ~declare:(fun _ _ ~generated_by:_ -> ())
      ~force:no_splices
      ~report:(fun error ->
        raise_s
          [%message "The builtins are invalid" (error : Typecheck_error.t)])
      ()
  in
  let items = String.Table.create () in
  let index = String.Table.create () in
  let externals = Queue.create () in
  let errors = Queue.create () in
  let declare module_ (toplevel : Syntax.Toplevel.t) ~generated_by:_ =
    let unit = unit_of_path (Module_scope.path module_) in
    if not (Hashtbl.mem index unit)
    then Hashtbl.set index ~key:unit ~data:(Hashtbl.length index);
    Queue.enqueue
      (Hashtbl.find_or_add items unit ~default:Queue.create)
      (module_, toplevel);
    match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
    | External { symbol; _ } -> Queue.enqueue externals (symbol.txt, symbol.loc)
    | _ -> ()
  in
  let scope =
    Module_scope.create_root
      ~enclosing:builtins
      ~path:[ Prelude_path.root ]
      ~warnings:Warning.Settings.off
      ~types:[]
      ~declare
      ~force:no_splices
      ~report:(Queue.enqueue errors)
      ()
  in
  Timings.record Module_scope (fun () -> Module_scope.add scope toplevels);
  { scope
  ; builtins
  ; const_toplevels
  ; items
  ; index
  ; externals
  ; errors
  ; states = String.Table.create ()
  ; deps = String.Table.create ()
  ; group = String.Table.create ()
  }
;;

let group t unit = Hashtbl.find t.group unit |> Option.value ~default:unit

let members t name =
  Hashtbl.keys t.index
  |> List.filter ~f:(fun unit -> String.equal (group t unit) name)
  |> List.sort
       ~compare:(Comparable.lift Int.compare ~f:(Hashtbl.find_exn t.index))
;;

let rec add (env : Program_env.t) (unit : Unit.t) ~added =
  if not (Hash_set.mem env.units unit.name)
  then (
    List.iter unit.members ~f:(Hash_set.add env.units);
    List.iter unit.deps ~f:(add env ~added);
    Program_env.add_unit
      env
      ~name:unit.name
      ~toplevels:unit.toplevels
      ~types:unit.types
      ~type_decls:unit.type_decls
      ~ident_info:unit.ident_info
      ~sccs:unit.sccs
      ~mutable_idents:unit.mutable_idents
      ~errors:unit.errors
      ~uses:unit.uses;
    Queue.enqueue added unit)
;;

(* What of [env], which checked the unit [name] with ids from [first_id], is the
   unit's own. *)
let finish t (env : Program_env.t) ~name ~first_id ~type_decls =
  let own_name key =
    Option.exists (unit_of_name key) ~f:(fun unit ->
      String.equal (group t unit) name)
  in
  let own_ident (ident : Typed.Ident.t) =
    ident.stamp >= first_id && ident.stamp < first_id + id_block
  in
  let deps = Queue.to_list (Hashtbl.find_exn t.deps name) in
  Hashtbl.remove t.deps name;
  let dep_errors =
    List.concat_map deps ~f:(fun dep -> List.map dep.errors ~f:fst)
  in
  let types = Type_env.slice env.type_env ~own:own_name in
  { Unit.name
  ; members = members t name
  ; deps
  ; toplevels =
      Hashtbl.filteri env.toplevels ~f:(fun ~key ~data:_ -> own_name key)
      |> Hashtbl.to_alist
      |> List.map ~f:(fun (key, toplevel) -> key, force toplevel)
  ; types
  ; type_decls
  ; ident_info = Map.filter_keys env.ident_info ~f:own_ident
  ; sccs =
      Queue.to_list env.sccs
      |> List.filter ~f:(fun ((scc : Typed.Scc.t), _) ->
        List.exists scc.members ~f:(fun member -> own_ident member.ident))
  ; mutable_idents =
      Hash_set.to_list env.mutable_idents |> List.filter ~f:own_ident
  ; errors =
      Program_env.attributed_errors env
      |> List.filter ~f:(fun (error, _) ->
        not (List.mem dep_errors error ~equal:phys_equal))
  ; uses = Program_env.uses env
  }
;;

(* Raised by checking a unit that uses [target], being checked, through
   [through], being checked too. *)
exception
  Cycle of
    { target : string
    ; mutable through : string list
    }

let rec checked t unit ~(check : check) =
  let name = group t unit in
  match Hashtbl.find t.states name with
  | Some (Checked unit) -> unit
  | Some Checking -> raise (Cycle { target = name; through = [] })
  | None ->
    Hashtbl.set t.states ~key:name ~data:Checking;
    Work.incr work;
    let own = members t name in
    let first_id = (Hashtbl.find_exn t.index name + 1) * id_block in
    (match
       Undo.isolated (fun () ->
         let type_decls = Queue.create () in
         let env =
           check
             t
             ~name
             ~first_id
             ~on_type_decl:(fun ~name ~decl ->
               if Option.is_some (unit_of_name name)
               then Queue.enqueue type_decls (name, decl))
             (List.concat_map own ~f:(fun member ->
                Queue.to_list (Hashtbl.find_exn t.items member)))
         in
         finish t env ~name ~first_id ~type_decls:(Queue.to_list type_decls))
     with
     | unit ->
       Hashtbl.set t.states ~key:name ~data:(Checked unit);
       unit
     | exception Cycle cycle ->
       Hashtbl.remove t.states name;
       Hashtbl.remove t.deps name;
       if not (String.equal cycle.target name)
       then (
         cycle.through <- name :: cycle.through;
         raise (Cycle cycle))
       else (
         let merged =
           List.concat_map (name :: cycle.through) ~f:(fun group ->
             members t group)
           |> List.sort
                ~compare:
                  (Comparable.lift Int.compare ~f:(Hashtbl.find_exn t.index))
         in
         let first = List.hd_exn merged in
         List.iter merged ~f:(fun member ->
           Hashtbl.set t.group ~key:member ~data:first);
         checked t first ~check))
;;

let prepare t (env : Program_env.t) ?own ~check () =
  List.iter Type_env.builtins ~f:(Type_env.declare env.type_env t.builtins);
  Queue.iter t.externals ~f:(fun (symbol, loc) ->
    if not (Hashtbl.mem env.externals symbol)
    then Hashtbl.set env.externals ~key:symbol ~data:loc);
  if Option.is_none own then Queue.iter t.errors ~f:(Program_env.report env);
  let added = Queue.create () in
  Option.iter own ~f:(fun own ->
    List.iter (members t own) ~f:(Hash_set.add env.units);
    Hashtbl.set t.deps ~key:own ~data:added);
  Program_env.set_import env (fun name ->
    match unit_of_name name with
    | Some unit
      when (not (Hash_set.mem env.units unit)) && Hashtbl.mem t.items unit ->
      add env (checked t unit ~check) ~added;
      true
    | Some _ | None -> false)
;;

module Bucket = Stdlib.Ephemeron.K1.Bucket

let sharing = ref true

(* By [const_toplevels]. *)
let shared
  : (Syntax.Toplevel.t list, t) Bucket.t * (Syntax.Toplevel.t list, t) Bucket.t
  =
  Bucket.make (), Bucket.make ()
;;

let set_sharing on = sharing := on

let clear_shared () =
  Bucket.clear (fst shared);
  Bucket.clear (snd shared)
;;

let find toplevels ~const_toplevels =
  if not !sharing
  then create toplevels ~const_toplevels
  else (
    let bucket = if const_toplevels then fst shared else snd shared in
    match Bucket.find bucket toplevels with
    | Some units -> units
    | None ->
      let units = create toplevels ~const_toplevels in
      Bucket.add bucket toplevels units;
      units)
;;
