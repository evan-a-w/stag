open! Import

module Mode = struct
  type t =
    | Interpreted
    | Compiled of
        { runtime : string
        ; opt_level : int
        }
  [@@deriving sexp, equal]

  let to_string = function
    | Interpreted -> "interpreted"
    | Compiled { runtime; opt_level } ->
      sprintf "compiled (-runtime %s -O %d)" runtime opt_level
  ;;
end

module Serialized = struct
  type t =
    { version : int
    ; mode : Mode.t [@default Interpreted]
    ; benches : (string * float array) list
    }
  [@@deriving sexp]
end

type t =
  { mode : Mode.t
  ; benches : float array String.Map.t
  }

(* Version 1 had no mode: its benches were all interpreted. *)
let version = 2

let sexp_of_t { mode; benches } =
  Serialized.sexp_of_t { version; mode; benches = Map.to_alist benches }
;;

let t_of_sexp sexp =
  let { Serialized.version = v; mode; benches } = Serialized.t_of_sexp sexp in
  if v < 1 || v > version
  then raise_s [%message "unsupported baseline version" ~version:(v : int)];
  { mode; benches = String.Map.of_alist_exn benches }
;;

let empty ~mode = { mode; benches = String.Map.empty }
let mode t = t.mode
let find t name = Map.find t.benches name

let update t results =
  { t with
    benches =
      List.fold
        results
        ~init:t.benches
        ~f:(fun benches (result : Bench_result.t) ->
          Map.set
            benches
            ~key:result.name
            ~data:(Bench_result.per_iteration_ns result))
  }
;;

let validate_name name =
  let valid_char c =
    Char.is_alphanum c || List.mem [ '-'; '_'; '.' ] c ~equal:Char.equal
  in
  if String.is_empty name
  then Or_error.error_string "baseline name is empty"
  else if Char.equal name.[0] '.'
  then Or_error.error_s [%message "baseline name starts with '.'" name]
  else if not (String.for_all name ~f:valid_char)
  then
    Or_error.error_s
      [%message
        "baseline name may only contain letters, digits, '-', '_' and '.'" name]
  else Ok ()
;;

let path ~dir ~name = Filename.concat dir (name ^ ".sexp")

let load ~path =
  if not (Stdlib.Sys.file_exists path)
  then Ok None
  else (
    match Sexp.load_sexp_conv_exn path t_of_sexp with
    | t -> Ok (Some t)
    | exception exn ->
      Or_error.error_s [%message "malformed baseline" path (exn : exn)])
;;

let rec mkdir_p dir =
  if not (Stdlib.Sys.file_exists dir)
  then (
    mkdir_p (Filename.dirname dir);
    try Stdlib.Sys.mkdir dir 0o755 with
    | Sys_error _ when Stdlib.Sys.is_directory dir -> ())
;;

let save t ~path =
  Or_error.try_with (fun () ->
    mkdir_p (Filename.dirname path);
    let tmp =
      Filename_unix.temp_file
        ~in_dir:(Filename.dirname path)
        (Filename.basename path)
        ".tmp"
    in
    match
      Out_channel.write_all tmp ~data:(Sexp.to_string_hum (sexp_of_t t) ^ "\n");
      Stdlib.Sys.rename tmp path
    with
    | () -> ()
    | exception exn ->
      (try Stdlib.Sys.remove tmp with
       | Sys_error _ -> ());
      raise exn)
;;
