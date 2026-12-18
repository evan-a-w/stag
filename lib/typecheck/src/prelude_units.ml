open! Import

let work = Work.create "typecheck.prelude_units"

(* Ids, of type and mode variables, layouts, idents and allocations, are below
   this ([Id_pair]'s bound). A program's start at 0, and each unit's at a
   multiple of [id_block]. *)
let max_id = 1 lsl 31

module Settings = struct
  type t =
    { shared : bool
    ; id_block : int option
    }
  [@@deriving sexp_of]

  let default = { shared = true; id_block = None }
end

(* Of the prelude's compile-time code. *)
let limits =
  { Stag_common.Limits.fuel = Some 1_000_000_000
  ; max_depth = Some 100_000
  ; time_limit = Some (Time_ns.Span.of_int_sec 60)
  }
;;

module Checked_unit = struct
  type t =
    { name : string
    ; members : string list
    ; shared : bool
    (** Whether checks share it: unless it has toplevels that a check may
        change, [let mut]s and those whose types are not generalized, or uses a
        unit that isn't shared. *)
    ; deps : t list
    (** The units it uses, transitively, each after those it uses. *)
    ; toplevels : (Canonical_name.t * Toplevel_binding.t) list
    ; types : Type_env.Slice.t
    ; implicits : Implicit_entry.Slice.t
    ; replay : Program_env.Replay_slice.t
    ; made : Module_scope.Made.t
    (** The instances its check made in its modules, which [types] declares. *)
    ; type_decls : (Canonical_name.t * Signature.Type_decl.t) list
    ; sccs : (Typed.Scc.t * Typed.Allocation.t list) list
    ; mutable_idents : Typed.Ident.t list
    ; uses : Imports.Uses.t (** With its errors. *)
    }
end

module State = struct
  type t =
    | Checking
    | Checked of Checked_unit.t
end

module Session = struct
  type t = State.t String.Table.t

  let create () = String.Table.create ()
end

type t =
  { scope : Module_scope.t
  ; builtins : Module_scope.t
  ; const_toplevels : bool
  ; interpreter : stamps:Stamp_counter.t -> Interpreter.t
  ; items : (Module_scope.t * Syntax.Toplevel.t) Queue.t String.Table.t
  ; index : int String.Table.t (** Of each unit, in order of declaration. *)
  ; id_block : int
  ; group : string String.Table.t
  (** Of each unit using another that uses it, the first unit of their group,
      checked as one. *)
  ; externals : (string * Loc.t) Queue.t
  ; errors : Typecheck_error.t Queue.t
  (** Of declaring its names: reported by the check of the whole prelude. *)
  ; shared : Checked_unit.t String.Table.t
  ; deps : Checked_unit.t Queue.t String.Table.t
  (** Of the units being checked, those added so far. *)
  }

type check =
  t
  -> session:Session.t
  -> name:string
  -> made:Module_scope.Made.t
  -> first_id:int
  -> stamps:Stamp_counter.t
  -> interpreter:Interpreter.t
  -> on_type_decl:(name:Canonical_name.t -> decl:Signature.Type_decl.t -> unit)
  -> (Module_scope.t * Syntax.Toplevel.t) list
  -> Program_env.t * Fresh.t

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

let unit_of_path (path : Module_path.t) =
  match path.segments with
  | Name "Core" :: segment :: _ -> "Core." ^ Module_path.Segment.name segment
  | Name "Stag" :: _ -> "Stag"
  | _ -> "prelude"
;;

let unit_of_declaration module_ (toplevel : Syntax.Toplevel.t) =
  match
    Module_scope.path module_, (fst (Syntax.Toplevel.unattributed toplevel)).txt
  with
  | ( { Module_path.root = Prelude; segments = [ Name "Core" ] }
    , ( Module (name, _)
      | Sealed_module (name, _, _)
      | Module_alias (name, _, _)
      | Module_apply { name; _ }
      | Functor { name; _ }
      | Implicit_module { name; _ }
      | Module_type (name, _) ) ) -> "Core." ^ name.txt
  | ( { Module_path.root = Prelude; segments = [] }
    , ( Module (name, _)
      | Sealed_module (name, _, _)
      | Module_alias (name, _, _)
      | Module_apply { name; _ }
      | Functor { name; _ }
      | Implicit_module { name; _ }
      | Module_type (name, _) ) )
    when String.equal name.txt "Stag" -> "Stag"
  | path, _ -> unit_of_path path
;;

(* The unit of the prelude's module [path] and its members. *)
let unit_of_module (path : Module_path.t) =
  match path.root with
  | Prelude -> Some (unit_of_path path)
  | Program | Self _ | Local _ -> None
;;

let create toplevels ~const_toplevels ~interpreter ~id_block:id_block_override =
  let builtins =
    Module_scope.create_root
      ~types:(List.map Type_env.builtins ~f:(fun decl -> decl.name.txt))
      ~declare:(fun _ _ ~generated_by:_ () -> ())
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
    let unit = unit_of_declaration module_ toplevel in
    if not (Hashtbl.mem index unit)
    then Hashtbl.set index ~key:unit ~data:(Hashtbl.length index);
    Queue.enqueue
      (Hashtbl.find_or_add items unit ~default:Queue.create)
      (module_, toplevel);
    (let inner, attrs = Syntax.Toplevel.unattributed toplevel in
     match inner.txt with
     | External { symbol; _ }
       when not
              (List.exists attrs ~f:(fun (attr : Syntax.Attribute.t) ->
                 String.equal attr.name.txt "js")) ->
       Queue.enqueue externals (symbol.txt, symbol.loc)
     | _ -> ());
    fun () -> ()
  in
  let scope =
    Module_scope.create_root
      ~enclosing:builtins
      ~path:(Module_path.prelude [])
      ~warnings:Warning.Settings.off
      ~types:[]
      ~declare
      ~force:no_splices
      ~report:(fun error ->
        Queue.enqueue errors error;
        Error_sink.Reported.assume Prelude_check)
      ~shared:true
      ()
  in
  Timings.record Module_scope (fun () -> Module_scope.add scope toplevels);
  let id_block = max_id / (Hashtbl.length index + 1) in
  let id_block =
    Option.value_map id_block_override ~default:id_block ~f:(Int.min id_block)
  in
  if id_block < 1_000_000 && Option.is_none id_block_override
  then
    raise_s
      [%message
        "The prelude has too many modules, each checked with ids of its own"
          ~modules:(Hashtbl.length index : int)];
  { scope
  ; builtins
  ; const_toplevels
  ; interpreter
  ; items
  ; index
  ; id_block
  ; group = String.Table.create ()
  ; externals
  ; errors
  ; shared = String.Table.create ()
  ; deps = String.Table.create ()
  }
;;

let group t unit = Hashtbl.find t.group unit |> Option.value ~default:unit
let owns t ~name path = String.equal (group t (unit_of_path path)) name

let members t name =
  Hashtbl.keys t.index
  |> List.filter ~f:(fun unit -> String.equal (group t unit) name)
  |> List.sort
       ~compare:(Comparable.lift Int.compare ~f:(Hashtbl.find_exn t.index))
;;

let rec add (env : Program_env.t) (unit : Checked_unit.t) ~made ~added =
  if not (Hash_set.mem (Imports.units env.imports) unit.name)
  then (
    List.iter unit.deps ~f:(add env ~made ~added);
    Module_scope.Made.adopt made unit.made;
    Program_env.add_unit
      env
      ~name:unit.name
      ~members:unit.members
      ~shared:unit.shared
      ~toplevels:unit.toplevels
      ~types:unit.types
      ~implicits:unit.implicits
      ~replay:unit.replay
      ~type_decls:unit.type_decls
      ~sccs:unit.sccs
      ~mutable_idents:unit.mutable_idents
      ~uses:unit.uses;
    Queue.enqueue added unit)
;;

(* Raises unless the ids [env] (checked with [fresh]) took are below [limit]. *)
let check_ids (env : Program_env.t) ~fresh ~limit ~what =
  List.iter
    [ "type variables", Fresh.peek_id fresh
    ; "mode variables", Mode.Id_source.peek env.modes
    ; "idents", Stamp_counter.peek env.stamps
    ; "layouts", Var_layout.peek_id (Type_env.layouts env.type_env)
    ; "allocations", env.allocation_ids + 1
    ]
    ~f:(fun (ids, next) ->
      if next > limit
      then
        raise_s
          [%message
            (sprintf "%s takes more %s than it can be given" what ids)
              (limit : int)])
;;

let check_program_ids t env ~fresh =
  check_ids env ~fresh ~limit:t.id_block ~what:"The program"
;;

(* What of [env], which checked the unit [name] with ids from [first_id], is the
   unit's own. *)
let finish t (env : Program_env.t) ~fresh ~name ~made ~first_id ~type_decls =
  check_ids
    env
    ~fresh
    ~limit:(first_id + t.id_block)
    ~what:(sprintf "The prelude unit %s" name);
  (* The instances it made are kept with their declarations. *)
  let own_path (path : Module_path.t) =
    match path.root with
    | Prelude -> String.equal (group t (unit_of_path path)) name
    | Program | Self _ | Local _ -> false
  in
  let own_name (name : Canonical_name.t) = own_path name.module_ in
  let own_ident (ident : Typed.Ident.t) =
    ident.stamp >= first_id && ident.stamp < first_id + t.id_block
  in
  let deps = Queue.to_list (Hashtbl.find_exn t.deps name) in
  Hashtbl.remove t.deps name;
  let dep_errors =
    List.concat_map deps ~f:(fun dep ->
      List.map (Imports.Uses.reports dep.uses) ~f:(fun report -> report.error))
  in
  let types = Type_env.slice env.type_env ~own:own_name in
  let implicits = Implicit_entry.Store.slice env.implicit_store ~own:own_path in
  let toplevels =
    Hashtbl.filteri env.toplevels ~f:(fun ~key ~data:_ -> own_name key)
    |> Hashtbl.to_alist
    |> List.sort ~compare:(fun (a, _) (b, _) -> Canonical_name.compare a b)
    |> List.map ~f:(fun (key, toplevel) -> key, force toplevel)
  in
  let changeable (toplevel : Toplevel_binding.t) =
    Toplevel_binding.is_mut toplevel
    ||
    match toplevel.state with
    | Done { entry; _ } -> Scheme.generalizes ~rank:(-1) entry.scheme
    | Unchecked | In_progress _ -> true
  in
  Type_env.freeze env.type_env types;
  { Checked_unit.name
  ; members = members t name
  ; shared =
      List.for_all deps ~f:(fun dep -> dep.shared)
      && not
           (List.exists toplevels ~f:(fun (_, toplevel) -> changeable toplevel))
  ; deps
  ; toplevels
  ; types
  ; implicits
  ; replay = Program_env.replay_slice env ~own:own_path
  ; made = Module_scope.Made.owned made ~own:own_path
  ; type_decls
  ; sccs =
      Queue.to_list env.sccs
      |> List.filter ~f:(fun ((scc : Typed.Scc.t), _) ->
        List.exists scc.members ~f:(fun member ->
          own_ident (Typed.Toplevel_ident.to_ident member.ident)))
  ; mutable_idents =
      Hash_set.to_list env.mutable_idents |> List.filter ~f:own_ident
  ; uses =
      Program_env.imported_uses env ~drop:(fun error ->
        List.mem dep_errors error ~equal:phys_equal)
  }
;;

(* Raised by checking a unit that uses [target], being checked, through
   [through], being checked too. *)
exception
  Cycle of
    { target : string
    ; mutable through : string list
    }

let rec checked t unit ~session ~(check : check) =
  let name = group t unit in
  match Hashtbl.find t.shared name, Hashtbl.find session name with
  | Some unit, _ | None, Some (State.Checked unit) -> unit
  | None, Some Checking -> raise (Cycle { target = name; through = [] })
  | None, None ->
    Hashtbl.set session ~key:name ~data:Checking;
    Work.incr work;
    let own = members t name in
    let first_id = (Hashtbl.find_exn t.index name + 1) * t.id_block in
    (match
       Exn.protect
         ~finally:(fun () ->
           Hashtbl.remove session name;
           Hashtbl.remove t.deps name)
         ~f:(fun () ->
           Undo.isolated (fun () ->
             let type_decls = Queue.create () in
             let stamps = Stamp_counter.create ~first:first_id () in
             let interpreter = t.interpreter ~stamps in
             let made = Module_scope.Made.create () in
             Interpreter.set_limits interpreter limits;
             Interpreter.set_output interpreter ignore;
             let env, fresh =
               check
                 t
                 ~session
                 ~name
                 ~made
                 ~first_id
                 ~stamps
                 ~interpreter
                 ~on_type_decl:(fun ~name ~decl ->
                   if Module_path.Root.equal name.module_.root Prelude
                   then Queue.enqueue type_decls (name, decl))
                 (List.concat_map own ~f:(fun member ->
                    Queue.to_list (Hashtbl.find_exn t.items member)))
             in
             finish
               t
               env
               ~fresh
               ~name
               ~made
               ~first_id
               ~type_decls:(Queue.to_list type_decls)))
     with
     | unit ->
       if unit.shared
       then Hashtbl.set t.shared ~key:name ~data:unit
       else Hashtbl.set session ~key:name ~data:(Checked unit);
       unit
     | exception Cycle cycle ->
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
         checked t first ~session ~check))
;;

let prepare t (env : Program_env.t) ~session ?own ~made ~check () =
  List.iter Type_env.builtins ~f:(Type_env.declare env.type_env t.builtins);
  Queue.iter t.externals ~f:(fun (symbol, loc) ->
    if not (Hashtbl.mem env.externals symbol)
    then Hashtbl.set env.externals ~key:symbol ~data:loc);
  let units = Imports.units env.imports in
  let added = Queue.create () in
  (match own with
   | None ->
     Queue.iter t.errors ~f:(fun error ->
       ignore (Program_env.report env error : Error_sink.Reported.t))
   | Some own ->
     List.iter (members t own) ~f:(Hash_set.add units);
     Hashtbl.set t.deps ~key:own ~data:added;
     Type_env.set_attribute
       env.type_env
       { within = (fun name f -> Imports.within env.imports (Decl name) ~f) });
  Program_env.set_import env (fun module_ ->
    match unit_of_module module_ with
    | Some unit when (not (Hash_set.mem units unit)) && Hashtbl.mem t.items unit
      ->
      add env (checked t unit ~session ~check) ~made ~added;
      true
    | Some _ | None -> false)
;;

module Shared = struct
  module Key = struct
    type t =
      { const_toplevels : bool
      ; interpreter : Type_equal.Id.Uid.t
      ; id_block : int option
      }
    [@@deriving equal]
  end

  module Table = Stdlib.Ephemeron.K1.Make (struct
      type t = Syntax.Toplevel.t list

      let equal = phys_equal

      let hash = function
        | [] -> 0
        | (first : Syntax.Toplevel.t) :: _ -> Hashtbl.hash first.loc
      ;;
    end)

  (* Each dropped once its prelude is unreachable. *)
  type nonrec t = (Key.t * t) list Table.t
end

let shared : Shared.t = Shared.Table.create 4
let clear_shared () = Shared.Table.clear shared

let find toplevels ~const_toplevels ~interpreter ~(settings : Settings.t) =
  let create () =
    create
      toplevels
      ~const_toplevels
      ~interpreter:(Interpreter.creator interpreter)
      ~id_block:settings.id_block
  in
  if (not settings.shared) || List.is_empty toplevels
  then create ()
  else (
    let key =
      { Shared.Key.const_toplevels
      ; interpreter = Interpreter.kind interpreter
      ; id_block = settings.id_block
      }
    in
    let existing =
      Shared.Table.find_opt shared toplevels |> Option.value ~default:[]
    in
    match List.Assoc.find existing ~equal:Shared.Key.equal key with
    | Some units -> units
    | None ->
      let units = create () in
      Shared.Table.replace shared toplevels ((key, units) :: existing);
      units)
;;

module Private = struct
  let instance_count t = Module_scope.instance_count t.scope
end
