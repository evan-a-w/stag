open! Import

module T = struct
  type t =
    | Literal of Coroutine_id.t
    | Sealed of
        { value : Canonical_name.t
        ; index : int
        ; ability : Frame_ability.t
        }
  [@@deriving compare, equal, hash, sexp_of]
end

include T
include Comparable.Make_plain (T)
include Hashable.Make_plain (T)

let map_value t ~f =
  match t with
  | Literal _ -> t
  | Sealed ({ value; _ } as sealed) ->
    let value' = f value in
    if phys_equal value' value then t else Sealed { sealed with value = value' }
;;
