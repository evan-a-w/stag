open! Import

module Attribution = struct
  module T = struct
    type t =
      | Toplevel of Typed.Ident.t
      | Decl of string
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
    ; once : string option
    ; fallback : bool
    }
end

module Uses = struct
  type t =
    { by : (Attribution.t * Attribution.t list) list
    ; unattributed : Attribution.t list
    }
end

type t =
  { units : String.Hash_set.t
  ; toplevels : bool Typed.Ident.Table.t (** Whether of a unit shared. *)
  ; entries : Env.Entry.t Typed.Ident.Table.t
  ; mutable import : string -> bool
  ; mutable within : Attribution.t list
  ; uses_of : Attribution.Hash_set.t Attribution.Table.t
  ; unattributed_uses : Attribution.Hash_set.t
  ; errors : Report.t list Attribution.Table.t
  ; used : Attribution.t list Attribution.Table.t
  ; mutable attributed_errors : bool
  ; mutable reported : Attribution.Set.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Typed.Ident.Table.t
  ; sccs_taken : Typed.Ident.Hash_set.t
  }

let create () =
  { units = String.Hash_set.create ()
  ; toplevels = Typed.Ident.Table.create ()
  ; entries = Typed.Ident.Table.create ()
  ; import = (fun _ -> false)
  ; within = []
  ; uses_of = Attribution.Table.create ()
  ; unattributed_uses = Attribution.Hash_set.create ()
  ; errors = Attribution.Table.create ()
  ; used = Attribution.Table.create ()
  ; attributed_errors = false
  ; reported = Attribution.Set.empty
  ; sccs = Typed.Ident.Table.create ()
  ; sccs_taken = Typed.Ident.Hash_set.create ()
  }
;;

let units t = t.units
let import t name = t.import name
let set_import t import = t.import <- import

let within t attribution ~f =
  t.within <- attribution :: t.within;
  Exn.protect ~f ~finally:(fun () -> t.within <- List.tl_exn t.within)
;;

let attribution t = List.hd t.within

let record_use t used =
  match t.within with
  | user :: _ ->
    Hash_set.add
      (Hashtbl.find_or_add t.uses_of user ~default:Attribution.Hash_set.create)
      used
  | [] -> Hash_set.add t.unattributed_uses used
;;

let uses t =
  { Uses.by =
      Hashtbl.to_alist t.uses_of
      |> List.map ~f:(fun (user, used) -> user, Hash_set.to_list used)
  ; unattributed = Hash_set.to_list t.unattributed_uses
  }
;;

let add t ~name ~members ~shared ~toplevels ~sccs ~(uses : Uses.t) ~errors =
  List.iter sccs ~f:(fun (((scc : Typed.Scc.t), _) as entry) ->
    List.iter scc.members ~f:(fun member ->
      Hashtbl.set t.sccs ~key:member.ident ~data:entry));
  Hash_set.add t.units name;
  List.iter members ~f:(Hash_set.add t.units);
  List.iter toplevels ~f:(fun ident ->
    Hashtbl.set t.toplevels ~key:ident ~data:shared);
  List.iter uses.by ~f:(fun (user, used) ->
    Hashtbl.set t.used ~key:user ~data:used);
  let unattributed =
    List.filter_map errors ~f:(fun (error, attribution) ->
      match attribution with
      | None -> Some error
      | Some attribution ->
        t.attributed_errors <- true;
        Hashtbl.add_multi t.errors ~key:attribution ~data:error;
        None)
  in
  unattributed, uses.unattributed
;;

let has_attributed_errors t = t.attributed_errors

let rec report_used t attribution ~report ~add_scc =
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
   | Decl _ -> ());
  if not (Set.mem t.reported attribution)
  then (
    t.reported <- Set.add t.reported attribution;
    List.iter (List.rev (Hashtbl.find_multi t.errors attribution)) ~f:report;
    List.iter
      (Hashtbl.find t.used attribution |> Option.value ~default:[])
      ~f:(report_used t ~report ~add_scc))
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
