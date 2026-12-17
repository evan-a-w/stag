open! Import

module Policy = struct
  type t =
    | Allowed
    | Denied of
        { external_ : Canonical_name.t
        ; library : string option
        }
  [@@deriving sexp_of, equal, compare, hash]

  let denial ~external_ ~library =
    match library with
    | Some library ->
      sprintf
        "The external %s can't be called at compile time: its library %s \
         doesn't allow C calls at compile time (add (compile_time_c_calls) to \
         its stanza)"
        (Canonical_name.to_string external_)
        library
    | None ->
      sprintf
        "The external %s can't be called at compile time: C calls at compile \
         time are only allowed in libraries that allow them"
        (Canonical_name.to_string external_)
  ;;
end

module Library = struct
  type t =
    { name : string
    ; allowed : bool
    }
end

type t =
  | All
  | Libraries of Library.t String.Map.t

let none = Libraries String.Map.empty
let all = All
let of_libraries libraries = Libraries libraries

let policy t ~external_ : Policy.t =
  match t with
  | All -> Allowed
  | Libraries libraries ->
    (match external_.Canonical_name.module_ with
     | { root = Prelude; _ } -> Allowed
     | { root = Program; segments = Name root :: _ } ->
       (match Map.find libraries root with
        | Some { allowed = true; _ } -> Allowed
        | Some { name; allowed = false } ->
          Denied { external_; library = Some name }
        | None -> Denied { external_; library = None })
     | { root = Program | Self _ | Local _; segments = _ } ->
       Denied { external_; library = None })
;;
