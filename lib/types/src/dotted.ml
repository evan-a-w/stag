open! Import

let split string =
  if not (String.mem string '(')
  then String.split string ~on:'.'
  else (
    let parts = ref [] in
    let depth = ref 0 in
    let start = ref 0 in
    String.iteri string ~f:(fun i c ->
      match c with
      | '(' -> incr depth
      | ')' -> decr depth
      | '.' when !depth = 0 ->
        parts := String.sub string ~pos:!start ~len:(i - !start) :: !parts;
        start := i + 1
      | _ -> ());
    List.rev
      (String.sub string ~pos:!start ~len:(String.length string - !start)
       :: !parts))
;;

let apply name args =
  name ^ String.concat (List.map args ~f:(fun arg -> "(" ^ arg ^ ")"))
;;

let application name =
  match String.index name '(' with
  | None -> None
  | Some open_ ->
    let rec groups i ~depth ~start args =
      if i = String.length name
      then Option.some_if (depth = 0) (List.rev args)
      else (
        match name.[i], depth with
        | '(', 0 -> groups (i + 1) ~depth:1 ~start:(i + 1) args
        | _, 0 -> None
        | '(', _ -> groups (i + 1) ~depth:(depth + 1) ~start args
        | ')', 1 ->
          groups
            (i + 1)
            ~depth:0
            ~start
            (String.sub name ~pos:start ~len:(i - start) :: args)
        | ')', _ -> groups (i + 1) ~depth:(depth - 1) ~start args
        | _, _ -> groups (i + 1) ~depth ~start args)
    in
    (match groups open_ ~depth:0 ~start:open_ [] with
     | Some (_ :: _ as args) -> Some (String.prefix name open_, args)
     | Some [] | None -> None)
;;

let split_last name =
  match List.rev (split name) with
  | [] | [ _ ] -> None
  | last :: rest -> Some (String.concat ~sep:"." (List.rev rest), last)
;;

let unapplied name = Option.value_map (application name) ~default:name ~f:fst

let map_args name ~f =
  if not (String.mem name '(')
  then name
  else
    split name
    |> List.map ~f:(fun part ->
      match application part with
      | None -> part
      | Some (base, args) -> apply base (List.map args ~f))
    |> String.concat ~sep:"."
;;
