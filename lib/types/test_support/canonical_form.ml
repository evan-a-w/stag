open! Core
open Stag_types

(* A recursive descent over [string] from [pos]: segments separated by [.], each
   a name, then [#k] or [#sigk], then parenthesized paths. A name is all up to
   one of [.()#]. *)
let module_path_opt string =
  let exception Malformed in
  let length = String.length string in
  let fail () = raise Malformed in
  let rec path pos ~closing =
    let rec segments pos acc =
      let segment, pos = segment pos in
      let acc = segment :: acc in
      if pos < length && Char.equal string.[pos] '.'
      then segments (pos + 1) acc
      else List.rev acc, pos
    in
    if pos < length
       && Char.equal string.[pos] '#'
       && String.is_substring_at string ~pos:(pos + 1) ~substring:"self"
    then (
      let id, pos = number (pos + 5) in
      let segments, pos =
        if pos < length && Char.equal string.[pos] '.'
        then segments (pos + 1) []
        else [], pos
      in
      Module_path.self id segments, pos)
    else (
      let segments, pos = segments pos [] in
      let path =
        match segments with
        | Module_path.Name root :: segments
          when String.equal root Prelude_path.root ->
          Module_path.prelude segments
        | [ Name "" ] when not closing -> Module_path.program []
        | segments -> Module_path.program segments
      in
      path, pos)
  and name pos =
    let stop =
      Option.value
        (String.lfindi string ~pos ~f:(fun _ c ->
           match c with
           | '.' | '(' | ')' | '#' -> true
           | _ -> false))
        ~default:length
    in
    String.sub string ~pos ~len:(stop - pos), stop
  and number pos =
    let stop =
      Option.value
        (String.lfindi string ~pos ~f:(fun _ c -> not (Char.is_digit c)))
        ~default:length
    in
    match Int.of_string_opt (String.sub string ~pos ~len:(stop - pos)) with
    | Some i -> i, stop
    | None -> fail ()
  and segment pos : Module_path.segment * int =
    let base_name, pos = name pos in
    let (base : Module_path.segment), pos =
      if pos < length && Char.equal string.[pos] '#'
      then
        if String.is_substring_at string ~pos:(pos + 1) ~substring:"sig"
        then (
          let i, pos = number (pos + 4) in
          Sig_stub (base_name, i), pos)
        else (
          let i, pos = number (pos + 1) in
          if i < 1 then fail ();
          Struct_arg (base_name, i - 1), pos)
      else Name base_name, pos
    in
    let rec args pos acc =
      if pos < length && Char.equal string.[pos] '('
      then (
        let arg, pos = path (pos + 1) ~closing:true in
        if pos < length && Char.equal string.[pos] ')'
        then args (pos + 1) (arg :: acc)
        else fail ())
      else List.rev acc, pos
    in
    match args pos [] with
    | [], pos -> base, pos
    | args, pos ->
      (match base with
       | Name _ | Sig_stub _ -> Apply (base, args), pos
       | Struct_arg _ | Apply _ -> fail ())
  in
  match path 0 ~closing:false with
  | t, pos when pos = length -> Some t
  | _ -> None
  | exception Malformed -> None
;;

let module_path string =
  match module_path_opt string with
  | Some t -> t
  | None -> raise_s [%message "Canonical_form.module_path" string]
;;

let canonical_name string =
  match Canonical_name.of_path (module_path string) with
  | Some t -> t
  | None -> raise_s [%message "Canonical_form.canonical_name" string]
;;
