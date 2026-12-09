open! Import
module Site_id = Unique_id.Int ()

module Report_key = struct
  module T = struct
    type t = Site_id.t * string [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Late = struct
  module Check = struct
    type t =
      { presence : Type.presence
      ; key : Report_key.t option
      ; check : unit -> unit
      }
  end

  module Frame = struct
    type t = { mutable checks : Check.t list }
  end

  type t = { mutable frames : Frame.t list }

  let create () = { frames = [] }

  let add_check t (check : Check.t) =
    match t.frames with
    | [] ->
      raise_s [%message "Splice_seal.Late.add: an entry arrived outside checks"]
    | frame :: _ ->
      let checks = frame.checks in
      Undo.change
        ~undo:(fun () -> frame.checks <- checks)
        (fun () -> frame.checks <- check :: checks)
  ;;

  let add t presence ~check = add_check t { presence; key = None; check }

  let within t ~f =
    let frame = { Frame.checks = [] } in
    t.frames <- frame :: t.frames;
    let result =
      Exn.protect ~f ~finally:(fun () -> t.frames <- List.tl_exn t.frames)
    in
    let checks = List.rev frame.checks in
    (match t.frames with
     | _ :: _ -> List.iter checks ~f:(add_check t)
     | [] ->
       let judged = Report_key.Hash_set.create () in
       List.iter checks ~f:(fun { Check.presence; key; check } ->
         match Type.canonical_presence presence with
         | Absent -> ()
         | Present | PVar _ ->
           let first =
             match key with
             | None -> true
             | Some key ->
               Hash_set.strict_add judged key |> Hash_set.Ok_or_duplicate.is_ok
           in
           if first then check ()));
    result
  ;;
end

module Site = struct
  type t =
    { id : Site_id.t
    ; error : string -> Typecheck_error.t option
    ; report : Typecheck_error.t -> unit
    }

  let create ~error ~report = { id = Site_id.create (); error; report }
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
      Late.add_check
        late
        { presence
        ; key = Some (site.id, name)
        ; check = (fun () -> Option.iter (site.error name) ~f:site.report)
        });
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
