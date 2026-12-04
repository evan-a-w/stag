open! Import

module Root = struct
  type t =
    | Prelude
    | Program
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  { root : Root.t
  ; segments : string list
  }
[@@deriving compare, equal, hash]

let program segments = { root = Program; segments }
let prelude segments = { root = Prelude; segments }

let of_segments = function
  | first :: rest when String.equal first Prelude_path.root -> prelude rest
  | segments -> program segments
;;

let to_segments { root; segments } =
  match root with
  | Prelude -> Prelude_path.root :: segments
  | Program -> segments
;;

let to_string t = String.concat ~sep:"." (to_segments t)
let to_string_hum t = Prelude_path.to_string_hum (to_string t)
let sexp_of_t t = Sexp.Atom (to_string t)

let is_prefix t ~prefix =
  Root.equal t.root prefix.root
  && List.is_prefix t.segments ~prefix:prefix.segments ~equal:String.equal
;;

let chop_prefix t ~prefix =
  if not (Root.equal t.root prefix.root)
  then None
  else (
    let rec go xs ys =
      match xs, ys with
      | rest, [] -> Some rest
      | x :: xs, y :: ys when String.equal x y -> go xs ys
      | _ -> None
    in
    go t.segments prefix.segments)
;;

let append t segments = { t with segments = t.segments @ segments }
let child t name = { t with segments = t.segments @ [ name ] }
