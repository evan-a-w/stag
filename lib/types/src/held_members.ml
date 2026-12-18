open! Import

module Param = struct
  type t =
    { name : string
    ; loc : Loc.t
    }
  [@@deriving equal, sexp_of]
end

module Member = struct
  type t = Param.t * string list [@@deriving equal, sexp_of]
end

type t = (Param.t * string list list) list [@@deriving equal, sexp_of]

let find_exn t param =
  match List.Assoc.find t param ~equal:Param.equal with
  | Some members -> members
  | None ->
    raise_s
      [%message
        "Held_members: a parameter the generic check did not decide"
          (param : Param.t)
          (t : t)]
;;

let mem t (param, path) =
  List.mem (find_exn t param) path ~equal:[%equal: string list]
;;
