open! Import

module Attribution = struct
  module T = struct
    type t =
      | Toplevel of Typed.Toplevel_ident.t
      | Decl of Canonical_name.t
      | Seal of Seal_check.t
    [@@deriving sexp_of, compare, hash]
  end

  include T
  include Hashable.Make_plain (T)
  include Comparable.Make_plain (T)
end

module Reported = struct
  type t = Attribution.Set.t
end

module Report = struct
  type t =
    { error : Typecheck_error.t
    ; component : Component.t option
    ; once : Once_key.t option
    ; fallback : bool
    }
end

module Item = struct
  type t =
    | Report of Report.t
    | Use of Attribution.t
end

module Uses = struct
  type t =
    { by : (Attribution.t * Item.t list) list
    ; unattributed : Item.t list
    }

  let reports t =
    List.concat_map (t.unattributed :: List.map t.by ~f:snd) ~f:(fun items ->
      List.filter_map items ~f:(function
        | Item.Report report -> Some report
        | Use _ -> None))
  ;;
end

(* What was reported or first used while checking one attribution, latest first:
   an error by its [seq]. *)
module Recorded = struct
  module Event = struct
    type t =
      | Error of int
      | Use of Attribution.t
  end

  type t =
    { used : Attribution.Hash_set.t
    ; mutable events : Event.t list
    }

  let create () = { used = Attribution.Hash_set.create (); events = [] }
end

type t =
  { units : String.Hash_set.t
  ; toplevels : bool Typed.Toplevel_ident.Table.t
  (** Whether of a unit shared. *)
  ; entries : Env.Entry.t Typed.Toplevel_ident.Table.t
  ; mutable import : Module_path.t -> bool
  ; mutable within : Attribution.t list
  ; recorded : Recorded.t Attribution.Table.t
  ; unattributed : Recorded.t
  ; items : Item.t list Attribution.Table.t
  ; mutable attributed_errors : bool
  ; mutable reported : Attribution.Set.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Typed.Toplevel_ident.Table.t
  ; sccs_taken : Typed.Toplevel_ident.Hash_set.t
  ; seals : Seal_check.Hash_set.t
  }

let create () =
  { units = String.Hash_set.create ()
  ; toplevels = Typed.Toplevel_ident.Table.create ()
  ; entries = Typed.Toplevel_ident.Table.create ()
  ; import = (fun _ -> false)
  ; within = []
  ; recorded = Attribution.Table.create ()
  ; unattributed = Recorded.create ()
  ; items = Attribution.Table.create ()
  ; attributed_errors = false
  ; reported = Attribution.Set.empty
  ; sccs = Typed.Toplevel_ident.Table.create ()
  ; sccs_taken = Typed.Toplevel_ident.Hash_set.create ()
  ; seals = Seal_check.Hash_set.create ()
  }
;;

let units t = t.units
let import t module_ = t.import module_
let set_import t import = t.import <- import

let within t attribution ~f =
  (match attribution with
   | Attribution.Seal check -> Hash_set.add t.seals check
   | Toplevel _ | Decl _ -> ());
  t.within <- attribution :: t.within;
  Exn.protect ~f ~finally:(fun () -> t.within <- List.tl_exn t.within)
;;

let recorded t =
  match t.within with
  | user :: _ -> Hashtbl.find_or_add t.recorded user ~default:Recorded.create
  | [] -> t.unattributed
;;

let record_use t used =
  let recorded = recorded t in
  if Hash_set.strict_add recorded.used used |> Hash_set.Ok_or_duplicate.is_ok
  then recorded.events <- Use used :: recorded.events
;;

let record_error t ~seq =
  let recorded = recorded t in
  recorded.events <- Error seq :: recorded.events
;;

let uses t ~report =
  let items (recorded : Recorded.t) =
    List.rev recorded.events
    |> List.filter_map ~f:(function
      | Recorded.Event.Use used -> Some (Item.Use used)
      | Error seq ->
        Option.map (report seq) ~f:(fun report -> Item.Report report))
  in
  { Uses.by =
      Hashtbl.to_alist t.recorded
      |> List.map ~f:(fun (user, recorded) -> user, items recorded)
  ; unattributed = items t.unattributed
  }
;;

let add t ~name ~members ~shared ~toplevels ~sccs ~(uses : Uses.t) =
  List.iter sccs ~f:(fun (((scc : Typed.Scc.t), _) as entry) ->
    List.iter scc.members ~f:(fun member ->
      Hashtbl.set t.sccs ~key:member.ident ~data:entry));
  Hash_set.add t.units name;
  List.iter members ~f:(Hash_set.add t.units);
  List.iter toplevels ~f:(fun ident ->
    Hashtbl.set t.toplevels ~key:ident ~data:shared);
  List.iter uses.by ~f:(fun (user, items) ->
    (match user with
     | Seal check -> Hash_set.add t.seals check
     | Toplevel _ | Decl _ -> ());
    if List.exists items ~f:(function
         | Item.Report _ -> true
         | Use _ -> false)
    then t.attributed_errors <- true;
    Hashtbl.set t.items ~key:user ~data:items);
  uses.unattributed
;;

let has_attributed_errors t = t.attributed_errors

let seals t checks =
  if Hash_set.is_empty t.seals
  then []
  else List.filter (force checks) ~f:(Hash_set.mem t.seals)
;;

let rec report_items t items ~report ~add_scc =
  List.iter items ~f:(function
    | Item.Report error -> report error
    | Use used -> report_used t used ~report ~add_scc)

and report_used t attribution ~report ~add_scc =
  (match attribution with
   | Attribution.Toplevel ident ->
     Option.iter
       (Hashtbl.find t.sccs ident)
       ~f:(fun (((scc : Typed.Scc.t), _) as entry) ->
         if not (Hash_set.mem t.sccs_taken ident)
         then (
           List.iter scc.members ~f:(fun member ->
             Hash_set.add t.sccs_taken member.ident);
           add_scc entry))
   | Decl _ | Seal _ -> ());
  if not (Set.mem t.reported attribution)
  then (
    t.reported <- Set.add t.reported attribution;
    (match attribution with
     | Toplevel ident ->
       List.iter
         (seals
            t
            (lazy (Seal_check.enclosing (Typed.Toplevel_ident.name ident))))
         ~f:(fun seal -> report_used t (Seal seal) ~report ~add_scc)
     | Decl name ->
       List.iter
         (seals t (lazy (Seal_check.enclosing name)))
         ~f:(fun seal -> report_used t (Seal seal) ~report ~add_scc)
     | Seal _ -> ());
    report_items
      t
      (Hashtbl.find t.items attribution |> Option.value ~default:[])
      ~report
      ~add_scc)
;;

(* Recorded whether or not a seal yet: a unit may use one of its own seals
   before checking it. *)
let use_seals t check ~report ~add_scc =
  List.iter (Seal_check.with_enclosing check) ~f:(fun seal ->
    record_use t (Seal seal);
    if t.attributed_errors && Hash_set.mem t.seals seal
    then report_used t (Seal seal) ~report ~add_scc)
;;

(* A shared unit has no [let mut] toplevels, nor ones whose types are not
   generalized ([Prelude_units]): what a check does with those must change the
   unit, which is then the check's own. *)
let entry
  t
  (toplevel : Toplevel_binding.t)
  (entry : Env.Entry.t)
  ~modes
  ~report
  ~add_scc
  =
  match Hashtbl.find t.toplevels toplevel.ident with
  | None -> entry
  | Some shared ->
    report_used t (Toplevel toplevel.ident) ~report ~add_scc;
    if not shared
    then entry
    else (
      assert (not (Toplevel_binding.is_mut toplevel));
      Hashtbl.find_or_add t.entries toplevel.ident ~default:(fun () ->
        { entry with
          mode = Mode_rules.Binding.snapshot modes entry.mode
        ; held = Option.map entry.held ~f:(Mode_rules.Binding.snapshot modes)
        }))
;;

let reported t = t.reported
let restore_reported t reported = t.reported <- reported
