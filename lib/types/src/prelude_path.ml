open! Import

let root = "prelude"
let prefix = root ^ "."
let canonical path = prefix ^ path
let relative name = String.chop_prefix name ~prefix

let first_module kind relative =
  match kind, Dotted.split relative with
  | `Module, first :: _ | `Type, first :: _ :: _ ->
    Some (Dotted.unapplied first)
  | `Type, ([ _ ] | []) | `Module, [] -> None
;;

let shadowed kind relative ~has =
  match first_module kind relative, Dotted.split relative with
  | Some first, _ -> has `Module first
  | None, [ name ] -> has `Type name
  | None, _ -> false
;;

let rec to_string_hum
  ?(shadowed = fun _ _ -> false)
  ?(root_modules = String.Set.empty)
  ?(kind = `Type)
  name
  =
  let name =
    match relative name with
    | Some relative when not (shadowed kind relative) -> relative
    | Some relative
      when not
             (Option.exists
                (first_module kind relative)
                ~f:(Set.mem root_modules)) -> "." ^ relative
    | Some _ | None -> name
  in
  Dotted.map_args name ~f:(to_string_hum ~shadowed ~root_modules ~kind:`Module)
;;

let prim_prefix = "Prim."

let root_path name =
  match relative name with
  | None -> name
  | Some relative ->
    Option.value
      (String.chop_prefix relative ~prefix:prim_prefix)
      ~default:relative
;;

let short_name name =
  Option.value_map (String.rsplit2 name ~on:'.') ~default:name ~f:snd
;;
