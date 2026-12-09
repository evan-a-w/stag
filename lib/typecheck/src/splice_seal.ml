open! Import

module Site = struct
  type t =
    { splice : Loc.t
    ; binds : string -> bool
    ; report : Typecheck_error.t -> unit
    ; reported : String.Hash_set.t
    }

  let create ~splice ~binds ~report =
    { splice; binds; report; reported = String.Hash_set.create () }
  ;;
end

module Late = struct
  module Check = struct
    type t =
      { presence : Type.presence
      ; check : unit -> unit
      }
  end

  type t = { mutable checks : Check.t list }

  let create () = { checks = [] }

  let add t presence ~check =
    let checks = t.checks in
    Undo.change
      ~undo:(fun () -> t.checks <- checks)
      (fun () -> t.checks <- { presence; check } :: checks)
  ;;

  let report t =
    let checks = List.rev t.checks in
    t.checks <- [];
    List.iter checks ~f:(fun { Check.presence; check } ->
      match Type.canonical_presence presence with
      | Absent -> ()
      | Present | PVar _ -> check ())
  ;;
end

let key : (Late.t * Site.t list) Type_equal.Id.t =
  Type_equal.Id.create ~name:"splice_seal" sexp_of_opaque
;;

let rec watcher late sites =
  Watcher.create
    key
    (late, sites)
    ~bind:(fun (late, sites) row ->
      record late sites row;
      Ok ())
    ~instantiate:(fun _ ~at:_ -> None)
    ~generalize:(fun _ -> Ok ())

and record late sites (row : Type.row) =
  match Type.canonical_row row with
  | REmpty -> ()
  | RExtend (name, presence, _, _, _, rest) ->
    List.iter sites ~f:(fun (site : Site.t) ->
      Late.add late presence ~check:(fun () ->
        if site.binds name
           && Hash_set.strict_add site.reported name
              |> Hash_set.Ok_or_duplicate.is_ok
        then
          site.report
            (Typecheck_error.create ~loc:site.splice (Captured_late name))));
    record late sites rest
  | RVar var ->
    let others, kept =
      List.partition_map var.watchers ~f:(fun watcher ->
        match Watcher.find [ watcher ] key with
        | Some (_, kept) -> Second kept
        | None -> First watcher)
    in
    Type.Var.set_watchers var (watcher late (sites @ List.concat kept) :: others)
;;

let seal late row site = record late [ site ] row
