open! Import

module Shown = struct
  type t =
    | Always
    | Once
    | If_alone
  [@@deriving compare, equal, hash]
end

module T = struct
  type t =
    { loc : Loc.t
    ; what : string
    ; shown : Shown.t [@compare.ignore] [@equal.ignore] [@hash.ignore]
    }
  [@@deriving compare, equal, hash]

  let sexp_of_t { loc; what; shown = _ } =
    if Loc.is_none loc
    then Sexp.Atom what
    else List [ Atom what; Loc.sexp_of_t loc ]
  ;;
end

include T
include Hashable.Make_plain (T)

let create ?(loc = Loc.none) ?(shown = Shown.Always) what = { loc; what; shown }
let layout ?loc what = create ?loc ~shown:Once what

let most_specific chains =
  let specific reasons =
    List.exists reasons ~f:(fun reason ->
      (not (Loc.is_none reason.loc)) && not (Shown.equal reason.shown If_alone))
  in
  match List.find chains ~f:specific with
  | Some _ as chain -> chain
  | None -> List.hd chains
;;
