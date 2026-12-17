open! Import

let normalize_abs path =
  String.split path ~on:'/'
  |> List.fold ~init:[] ~f:(fun acc seg ->
    match seg with
    | "" | "." -> acc
    | ".." ->
      (match acc with
       | [] -> []
       | _ :: rest -> rest)
    | seg -> seg :: acc)
  |> List.rev
;;

let segments_to_abs segs = "/" ^ String.concat ~sep:"/" segs

let encode_segment seg =
  let buf = Buffer.create (String.length seg) in
  String.iter seg ~f:(fun c ->
    let code = Char.to_int c in
    match c with
    | '%' | '#' | '?' | '\\' -> Buffer.add_string buf (sprintf "%%%02X" code)
    | _ when code < 0x20 || code >= 0x7F ->
      Buffer.add_string buf (sprintf "%%%02X" code)
    | _ -> Buffer.add_char buf c);
  Buffer.contents buf
;;

let relative_specifier ~from_dir ~target =
  let from_segs = normalize_abs from_dir in
  let target_segs = normalize_abs target in
  let rec drop_common a b =
    match a, b with
    | x :: xs, y :: ys when String.equal x y -> drop_common xs ys
    | _ -> a, b
  in
  let up, down = drop_common from_segs target_segs in
  let down = List.map down ~f:encode_segment in
  match up, down with
  | [], [] -> "./"
  | [], down -> "./" ^ String.concat ~sep:"/" down
  | up, down -> String.concat ~sep:"/" (List.map up ~f:(Fn.const "..") @ down)
;;

let canonicalize_existing_dir abs_dir =
  let rec walk p suffix =
    match Filename_unix.realpath p with
    | real ->
      let combined =
        List.fold suffix ~init:real ~f:(fun acc seg ->
          if String.equal acc "/" then "/" ^ seg else acc ^ "/" ^ seg)
      in
      segments_to_abs (normalize_abs combined)
    | exception _ ->
      let parent = Filename.dirname p in
      if String.equal parent p
      then segments_to_abs (normalize_abs abs_dir)
      else walk parent (Filename.basename p :: suffix)
  in
  walk abs_dir []
;;

let url_schemes = [ "file:"; "node:"; "data:"; "http:"; "https:" ]

let has_url_scheme s =
  List.exists url_schemes ~f:(fun prefix -> String.is_prefix s ~prefix)
;;

let is_explicit_path s =
  String.is_prefix s ~prefix:"/"
  || String.is_prefix s ~prefix:"./"
  || String.is_prefix s ~prefix:"../"
  || String.equal s "."
  || String.equal s ".."
  || String.is_suffix s ~suffix:".mjs"
  || String.is_suffix s ~suffix:".js"
  || String.is_suffix s ~suffix:".cjs"
;;

let to_abs ~base_dir path =
  if Filename.is_absolute path then path else Filename.concat base_dir path
;;

let resolve ?(canonicalize = true) ~base_dir ~output_dir specifier =
  if has_url_scheme specifier
  then specifier
  else (
    match String.chop_prefix specifier ~prefix:"pkg:" with
    | Some bare -> bare
    | None ->
      let abs_target = to_abs ~base_dir specifier in
      let is_file_path =
        is_explicit_path specifier
        ||
        match Sys_unix.file_exists abs_target with
        | `Yes -> true
        | `No | `Unknown -> false
      in
      if not is_file_path
      then specifier
      else (
        let from_dir =
          if canonicalize
          then canonicalize_existing_dir output_dir
          else output_dir
        in
        let target =
          if canonicalize
          then (
            let dir = canonicalize_existing_dir (Filename.dirname abs_target) in
            let base = Filename.basename abs_target in
            if String.equal dir "/" then "/" ^ base else dir ^ "/" ^ base)
          else abs_target
        in
        relative_specifier ~from_dir ~target))
;;

let resolve_for_output
  ?(cwd = Sys_unix.getcwd ())
  ?canonicalize
  ~base_dir
  ~output
  specifier
  =
  let abs_base = to_abs ~base_dir:cwd base_dir in
  let abs_output = to_abs ~base_dir:cwd output in
  let output_dir = Filename.dirname abs_output in
  resolve ?canonicalize ~base_dir:abs_base ~output_dir specifier
;;
