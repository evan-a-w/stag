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
    let args = ref [] in
    let depth = ref 0 in
    let start = ref 0 in
    String.iteri name ~f:(fun i c ->
      if i >= open_
      then (
        match c with
        | '(' ->
          if !depth = 0 then start := i + 1;
          incr depth
        | ')' ->
          decr depth;
          if !depth = 0
          then args := String.sub name ~pos:!start ~len:(i - !start) :: !args
        | _ -> ()));
    Some (String.prefix name open_, List.rev !args)
;;

let split_last name =
  match List.rev (split name) with
  | [] | [ _ ] -> None
  | last :: rest -> Some (String.concat ~sep:"." (List.rev rest), last)
;;
