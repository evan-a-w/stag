open! Import

module Error = struct
  type t =
    | Source of Source_file.Error.t
    | Typecheck of Typecheck_error.t
  [@@deriving sexp_of]

  let loc = function
    | Source error -> Source_file.Error.loc error
    | Typecheck error -> error.loc
  ;;
end

type t =
  { checked : Typecheck.Checked.t
  ; interpreter : Interpreter.t
  ; eval_order : Typed.Toplevel_ident.t list
  }
[@@deriving fields ~getters]

let toplevels items = List.concat_map items ~f:Typed.Program.Item.toplevels

let create_typecheck
  ?(interpreter = Stag_runtime_eval.interpreter)
  ?compile_time_c_calls
  ?record_references
  ?warnings
  ~limits
  ~output
  ?prelude
  ?prelude_checking
  ()
  =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create interpreter ~stamps in
  Option.iter output ~f:(Interpreter.set_output interpreter);
  Interpreter.set_limits interpreter limits;
  ( Typecheck.create
      ~stamps
      ~interpreter
      ?compile_time_c_calls
      ?record_references
      ?warnings
      ?prelude
      ?prelude_checking
      ()
  , interpreter )
;;

let check
  ?interpreter
  ?compile_time_c_calls
  ?warnings
  ?(limits = Limits.unlimited)
  ?output
  ?prelude
  ?prelude_checking
  program
  =
  let typecheck, interpreter =
    create_typecheck
      ?interpreter
      ?compile_time_c_calls
      ?warnings
      ~limits
      ~output
      ?prelude
      ?prelude_checking
      ()
  in
  let%map.Result checked = Typecheck.typecheck typecheck ~program in
  { checked; interpreter; eval_order = toplevels checked.program.items }
;;

module Module_group = struct
  type t =
    | File of Syntax.Toplevel.t
    | Group of Syntax.Name.t * Syntax.Module_type.t option * t list

  let rec name = function
    | File { txt = Module (name, _) | Sealed_module (name, _, _); _ }
    | Group (name, _, _) -> name.txt
    | File { txt = Attributed (toplevel, _); _ } -> name (File toplevel)
    | File
        { txt =
            ( Let _
            | Let_nonrec _
            | Let_mut _
            | Type _
            | Exception _
            | External _
            | Malformed_exception _
            | Module_splice _
            | Module_alias _
            | Module_type _
            | Functor _
            | Module_apply _
            | Implicit_module _
            | Include _
            | Expect_test _
            | Bench _
            | Attribute _
            | Apply _
            | Include_apply _
            | Default_apply _
            | Apply_rest _ )
        ; _
        } -> raise_s [%message "Driver.check_modules: a file is not a module"]
  ;;

  let stub name mty = File (Interface_stub.declare name mty)

  let against_interfaces t =
    match t with
    | Group (name, Some mty, _) -> stub name mty, [ name.txt ]
    | Group (name, None, members) ->
      let members, stubbed =
        List.map members ~f:(fun member ->
          match member with
          | File { txt = Sealed_module (name, mty, _); _ } ->
            stub name mty, Some name.txt
          | File _ | Group _ -> member, None)
        |> List.unzip
      in
      Group (name, None, members), List.filter_opt stubbed
    | File _ -> t, []
  ;;

  let rec to_toplevel = function
    | File toplevel -> toplevel
    | Group (name, interface, members) ->
      let members = List.map members ~f:to_toplevel in
      Located.create
        ~loc:name.loc
        (match interface with
         | None -> Syntax.Toplevel.Module (name, members)
         | Some mty -> Syntax.Toplevel.Sealed_module (name, mty, Struct members))
  ;;

  (* The paths of the groups, whose members are a library's units. *)
  let unit_paths groups =
    let rec walk ~prefix acc = function
      | File _ -> acc
      | Group (name, _, members) ->
        let prefix = prefix @ [ Module_path.Segment.Name name.txt ] in
        List.fold
          members
          ~init:(Module_path.program prefix :: acc)
          ~f:(walk ~prefix)
    in
    List.fold groups ~init:[] ~f:(walk ~prefix:[])
  ;;

  let interface_paths groups =
    let rec walk ~prefix acc = function
      | File toplevel ->
        (match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
         | Sealed_module (name, mty, _) ->
           Map.set acc ~key:(Loc.file_name mty.loc) ~data:(prefix @ [ name.txt ])
         | _ -> acc)
      | Group (name, interface, members) ->
        let prefix = prefix @ [ name.txt ] in
        let acc =
          match interface with
          | None -> acc
          | Some mty -> Map.set acc ~key:(Loc.file_name mty.loc) ~data:prefix
        in
        List.fold members ~init:acc ~f:(walk ~prefix)
    in
    List.fold groups ~init:String.Map.empty ~f:(walk ~prefix:[])
  ;;
end

(* The toplevels each toplevel refers to. *)
let references (program : Typed.Program.t) =
  let references = Typed.Toplevel_ident.Table.create () in
  List.iter program.sccs ~f:(fun scc ->
    List.iter scc.members ~f:(fun member ->
      let to_ = Queue.create () in
      ignore
        (Typed.Expr.refers_to member.body ~f:(function
           | Toplevel ident ->
             Queue.enqueue to_ ident;
             false
           | Local _ -> false)
         : bool);
      Hashtbl.set references ~key:member.ident ~data:(Queue.to_list to_)));
  references
;;

(* The members of a group depend on those their toplevels refer to. Components
   of members come after those they depend on, and otherwise in [members] order,
   as do members within a component. *)
let rec group_order
  ~references
  (items : Typed.Program.Item.t list)
  (members : Module_group.t list)
  =
  let members = Array.of_list members in
  let member_items =
    Array.map members ~f:(fun member ->
      let name = Module_group.name member in
      List.find_map items ~f:(function
        | Module (name', items) when String.equal name name' -> Some items
        | Module _ | Toplevel _ -> None)
      |> Option.value ~default:[])
  in
  let member_toplevels = Array.map member_items ~f:toplevels in
  let member_of = Typed.Toplevel_ident.Table.create () in
  Array.iteri member_toplevels ~f:(fun i toplevels ->
    List.iter toplevels ~f:(fun ident ->
      Hashtbl.set member_of ~key:ident ~data:i));
  let deps =
    Array.mapi member_toplevels ~f:(fun i toplevels ->
      List.concat_map toplevels ~f:(fun ident ->
        Hashtbl.find references ident |> Option.value ~default:[])
      |> List.filter_map ~f:(Hashtbl.find member_of)
      |> List.filter ~f:(fun j -> j <> i)
      |> Int.Set.of_list
      |> Set.to_list)
  in
  Scc.topological_components ~successors:deps
  |> List.concat
  |> List.concat_map ~f:(fun i ->
    match members.(i) with
    | File _ -> member_toplevels.(i)
    | Group (_, _, members) -> group_order ~references member_items.(i) members)
;;

let check_modules
  ?interpreter
  ?compile_time_c_calls
  ?record_references
  ?warnings
  ?(limits = Limits.unlimited)
  ?output
  ?prelude
  ?prelude_checking
  groups
  =
  let typecheck, interpreter =
    create_typecheck
      ?interpreter
      ?compile_time_c_calls
      ?record_references
      ?warnings
      ~limits
      ~output
      ?prelude
      ?prelude_checking
      ()
  in
  let%map.Result checked =
    Typecheck.typecheck
      typecheck
      ~units:(Module_group.unit_paths groups)
      ~program:(List.map groups ~f:Module_group.to_toplevel)
  in
  let eval_order =
    group_order
      ~references:(references checked.program)
      checked.program.items
      groups
  in
  { checked; interpreter; eval_order }
;;

let eval ?(limits = Limits.unlimited) ?(argv = []) t =
  Timings.record Eval
  @@ fun () ->
  Interpreter.set_limits t.interpreter limits;
  Interpreter.set_argv t.interpreter argv;
  List.fold_result t.eval_order ~init:() ~f:(fun () ident ->
    Interpreter.eval_toplevel t.interpreter ~ident)
;;

let check_files
  ?interpreter
  ?compile_time_c_calls
  ?warnings
  ?limits
  ?output
  ?prelude
  ?prelude_checking
  files
  =
  let parsed = Source_file.parse_all_recovering files in
  let source_errors =
    parsed.errors @ List.map parsed.orphans ~f:Source_file.no_implementation
    |> List.map ~f:(fun error -> Error.Source error)
  in
  match Option.all parsed.modules with
  | None -> Result.Error (Loc.sort_by source_errors ~f:Error.loc)
  | Some modules ->
    (match
       check_modules
         ?interpreter
         ?compile_time_c_calls
         ?warnings
         ?limits
         ?output
         ?prelude
         ?prelude_checking
         (List.map modules ~f:(fun file -> Module_group.File file))
     with
     | Ok t when List.is_empty source_errors -> Ok t
     | Ok _ -> Error (Loc.sort_by source_errors ~f:Error.loc)
     | Error { errors; partial = _ } ->
       Error
         (Loc.sort_by
            (source_errors
             @ List.map errors ~f:(fun error -> Error.Typecheck error))
            ~f:Error.loc))
;;

let check_prelude
  ?interpreter
  ?record_references
  ?warnings
  ?(limits = Limits.unlimited)
  ?output
  prelude
  =
  let typecheck, interpreter =
    create_typecheck
      ?interpreter
      ?record_references
      ?warnings
      ~limits
      ~output
      ~prelude
      ()
  in
  let%map.Result checked = Typecheck.check_prelude typecheck in
  { checked; interpreter; eval_order = toplevels checked.program.items }
;;
