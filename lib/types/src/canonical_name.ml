open! Import

type t =
  { module_ : Module_path.t
  ; name : string
  }
[@@deriving compare, equal, hash]

let create module_ name = { module_; name }

let of_string s =
  match Prelude_path.relative s with
  | Some rel ->
    let parts = String.split rel ~on:'.' in
    { module_ = Module_path.prelude (List.drop_last_exn parts)
    ; name = List.last_exn parts
    }
  | None ->
    let parts = String.split s ~on:'.' in
    { module_ = Module_path.program (List.drop_last_exn parts)
    ; name = List.last_exn parts
    }
;;

let to_segments { module_; name } = Module_path.to_segments module_ @ [ name ]
let to_string t = String.concat ~sep:"." (to_segments t)
let to_string_hum t = Prelude_path.to_string_hum (to_string t)
let sexp_of_t t = Sexp.Atom (to_string t)
let within t ~module_ = Module_path.is_prefix t.module_ ~prefix:module_

let root_path { module_; name } =
  match module_.root, module_.segments with
  | Prelude, "Prim" :: rest -> `Prelude (rest @ [ name ])
  | Prelude, segments -> `Prelude (segments @ [ name ])
  | Program, [] -> `Prelude [ name ]
  | Program, segments -> `Program (segments @ [ name ])
;;
