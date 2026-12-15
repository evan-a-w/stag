open! Import

type t =
  { stage : Mode.Stage.t
  ; provenance : Mode.Provenance.t
  ; access : Mode.Access.t
  }
[@@deriving sexp_of, equal, compare]

let default = { stage = Nonportable; provenance = Gc; access = Writable }
let const = { stage = Const; provenance = Static; access = Writable }

let atoms { stage; provenance; access } =
  let stage_atom =
    match stage with
    | Const | Portable -> [ Mode.Stage.to_string stage ]
    | Nonportable -> []
  in
  let default_provenance : Mode.Provenance.t =
    match stage with
    | Const -> Static
    | Portable | Nonportable -> Gc
  in
  let provenance_atom =
    if Mode.Provenance.equal provenance default_provenance
    then []
    else [ Mode.Provenance.to_string provenance ]
  in
  let access_atom =
    match access with
    | Writable -> []
    | Read_only -> [ Mode.Access.to_string access ]
  in
  stage_atom @ provenance_atom @ access_atom
;;

module Of_val = struct
  type nonrec t =
    { modality : t
    ; crosses_access : bool
    }
end

let reads_as (val_ : Of_val.t) ~default =
  equal val_.modality default
  || (val_.crosses_access
      && equal { val_.modality with access = default.access } default)
;;

let written (val_ : Of_val.t) ~default =
  if reads_as val_ ~default
  then []
  else (
    match atoms val_.modality with
    | [] -> [ Mode.Stage.to_string Nonportable ]
    | atoms -> atoms)
;;

let block_default vals ~base =
  let cost default =
    List.count vals ~f:(fun val_ -> not (reads_as val_ ~default))
  in
  let base_cost = cost base in
  List.map vals ~f:(fun (val_ : Of_val.t) -> val_.modality)
  |> List.filter ~f:(fun m -> not (equal m base))
  |> List.fold ~init:None ~f:(fun best m ->
    let cost = 1 + cost m in
    match best with
    | Some (_, best_cost) when best_cost <= cost -> best
    | _ when cost < base_cost -> Some (m, cost)
    | _ -> best)
  |> Option.map ~f:fst
;;
