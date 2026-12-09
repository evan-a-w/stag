open! Import

module Late = struct
  module Judging = struct
    (* Compared by identity: one per [within] that judges its entries. *)
    type t = unit ref
  end

  module Check = struct
    type t =
      { presence : Type.presence
      ; check : Judging.t -> unit
      }
  end

  module Frame = struct
    type t = { mutable checks : Check.t list }
  end

  type t = { mutable frames : Frame.t list }

  let create () = { frames = [] }

  let add_judged t presence ~check =
    match t.frames with
    | [] ->
      raise_s [%message "Splice_seal.Late.add: an entry arrived outside checks"]
    | frame :: _ ->
      let checks = frame.checks in
      Undo.change
        ~undo:(fun () -> frame.checks <- checks)
        (fun () -> frame.checks <- { presence; check } :: checks)
  ;;

  let add t presence ~check = add_judged t presence ~check:(fun _ -> check ())

  let within t ~f =
    let frame = { Frame.checks = [] } in
    t.frames <- frame :: t.frames;
    let result =
      Exn.protect ~f ~finally:(fun () -> t.frames <- List.tl_exn t.frames)
    in
    let checks = List.rev frame.checks in
    (match t.frames with
     | _ :: _ ->
       List.iter checks ~f:(fun { Check.presence; check } ->
         add_judged t presence ~check)
     | [] ->
       let judging = ref () in
       List.iter checks ~f:(fun { Check.presence; check } ->
         match Type.canonical_presence presence with
         | Absent -> ()
         | Present | PVar _ -> check judging));
    result
  ;;
end

module Site = struct
  type t =
    { error : string -> Typecheck_error.t option
    ; report : Typecheck_error.t -> unit
    ; mutable reported : (Late.Judging.t * String.Hash_set.t) option
    }

  let create ~error ~report = { error; report; reported = None }

  (* Each name once per judging: a later check judges it anew. *)
  let first t judging name =
    let reported =
      match t.reported with
      | Some (judged, reported) when phys_equal judged judging -> reported
      | Some _ | None ->
        let reported = String.Hash_set.create () in
        t.reported <- Some (judging, reported);
        reported
    in
    Hash_set.strict_add reported name |> Hash_set.Ok_or_duplicate.is_ok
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
      Late.add_judged late presence ~check:(fun judging ->
        if Site.first site judging name
        then Option.iter (site.error name) ~f:site.report));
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
