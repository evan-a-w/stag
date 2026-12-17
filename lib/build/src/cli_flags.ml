open! Import

module Value_flag = struct
  type t =
    { name : string
    ; aliases : string list
    ; allow_equals : bool
    }
end

let normalize_subcommand_flags
  ~subcommand
  ~(value_flags : Value_flag.t list)
  argv
  =
  let all_names =
    List.concat_map value_flags ~f:(fun f -> f.name :: f.aliases)
    |> String.Set.of_list
  in
  let eq_prefixes =
    List.concat_map value_flags ~f:(fun f ->
      if not f.allow_equals
      then []
      else
        List.map (f.name :: f.aliases) ~f:(fun spelling ->
          spelling ^ "=", f.name))
  in
  let split_eq arg =
    List.find_map eq_prefixes ~f:(fun (prefix, canonical) ->
      Option.map (String.chop_prefix arg ~prefix) ~f:(fun value ->
        canonical, value))
  in
  let rec loop acc = function
    | [] -> List.rev acc
    | "--" :: rest -> List.rev_append acc ("--" :: rest)
    | flag :: value :: rest when Set.mem all_names flag ->
      loop (value :: flag :: acc) rest
    | arg :: rest ->
      (match split_eq arg with
       | Some (flag, value) -> loop (value :: flag :: acc) rest
       | None -> loop (arg :: acc) rest)
  in
  match argv with
  | prog :: cmd :: rest when String.equal cmd subcommand ->
    prog :: cmd :: loop [] rest
  | _ -> argv
;;

let shared_compile_value_flags : Value_flag.t list =
  [ { name = "-o"; aliases = []; allow_equals = false }
  ; { name = "--target"; aliases = [ "-target" ]; allow_equals = true }
  ; { name = "--js-extern"; aliases = [ "-js-extern" ]; allow_equals = true }
  ; { name = "-fuel"; aliases = []; allow_equals = false }
  ; { name = "-max-depth"; aliases = []; allow_equals = false }
  ; { name = "-time-limit"; aliases = []; allow_equals = false }
  ]
;;
