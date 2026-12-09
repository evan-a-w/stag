open! Import

module Site = struct
  type t =
    { splice : Loc.t
    ; binds : string -> bool
    }
end

let key : Site.t list Type_equal.Id.t =
  Type_equal.Id.create ~name:"splice_seal" sexp_of_opaque
;;

let rec watcher sites =
  Watcher.create
    key
    sites
    ~bind:(fun sites row -> check sites row)
    ~instantiate:(fun _ ~at:_ -> None)
    ~generalize:(fun _ -> Ok ())

and check sites (row : Type.row) : (unit, Type.unification_error) Result.t =
  match Type.canonical_row row with
  | REmpty -> Ok ()
  | RExtend (name, presence, _, _, _, rest) ->
    (match
       ( Type.canonical_presence presence
       , List.find sites ~f:(fun (site : Site.t) -> site.binds name) )
     with
     | (Present | PVar _), Some site ->
       Error (Captured_late { name; splice = site.splice })
     | Absent, _ | _, None -> check sites rest)
  | RVar var ->
    let others, kept =
      List.partition_map var.watchers ~f:(fun watcher ->
        match Watcher.find [ watcher ] key with
        | Some kept -> Second kept
        | None -> First watcher)
    in
    Type.Var.set_watchers var (watcher (sites @ List.concat kept) :: others);
    Ok ()
;;

let seal row site = check [ site ] row
