open! Import

module Site = struct
  type t =
    { bytes : int
    ; static : Static_id.t
    }
  [@@deriving sexp_of]
end

type t =
  { mutable sites : Site.t Int.Map.t
  ; mutable known : bool
  (** A lowering has finished: no other call site may be added. *)
  }
[@@deriving sexp_of]

let create () = { sites = Int.Map.empty; known = false }
let is_empty t = Map.is_empty t.sites

module Lowering = struct
  type static_bufs = t

  type t =
    { static_bufs : static_bufs
    ; reached : Int.Hash_set.t
    }

  let create static_bufs = { static_bufs; reached = Int.Hash_set.create () }

  let find_or_add t ~site ~bytes ~add =
    Hash_set.add t.reached site;
    match Map.find t.static_bufs.sites site with
    | Some (existing : Site.t) ->
      if existing.bytes <> bytes
      then
        raise_s
          [%message
            "Static_bufs: a call site lowered again has another size"
              (site : int)
              (existing : Site.t)
              (bytes : int)];
      existing.static
    | None ->
      if t.static_bufs.known
      then
        raise_s
          [%message
            "Static_bufs: the code lowered again reached a call site it did \
             not have"
              (site : int)
              (bytes : int)];
      let static = add () in
      t.static_bufs.sites
      <- Map.add_exn t.static_bufs.sites ~key:site ~data:{ Site.bytes; static };
      static
  ;;

  let finish t =
    let missing =
      Map.keys t.static_bufs.sites
      |> List.filter ~f:(fun site -> not (Hash_set.mem t.reached site))
    in
    if not (List.is_empty missing)
    then
      raise_s
        [%message
          "Static_bufs: the code lowered again did not reach call sites it had"
            (missing : int list)];
    t.static_bufs.known <- true
  ;;
end
