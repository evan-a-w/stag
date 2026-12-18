open! Import

type t =
  { path : string
  ; mutable fd : Core_unix.File_descr.t option
  }

let create path = { path; fd = None }
let path t = t.path

let size t =
  match Core_unix.stat t.path with
  | { st_size; _ } -> Int64.to_int_exn st_size
  | exception Core_unix.Unix_error (ENOENT, _, _) -> 0
;;

let fd t =
  match t.fd with
  | Some fd -> fd
  | None ->
    let fd = Core_unix.openfile t.path ~mode:[ O_RDONLY; O_CLOEXEC ] in
    t.fd <- Some fd;
    fd
;;

let slice t ~pos ~stop =
  let fd = fd t in
  let length = Int64.to_int_exn (Core_unix.fstat fd).st_size in
  let stop = Option.value_map stop ~default:length ~f:(Int.min length) in
  if stop <= pos
  then ""
  else (
    let buf = Bytes.create (stop - pos) in
    ignore (Core_unix.lseek fd (Int64.of_int pos) ~mode:SEEK_SET : int64);
    let rec fill off =
      if off < Bytes.length buf
      then (
        let n =
          Core_unix.read fd ~buf ~pos:off ~len:(Bytes.length buf - off)
        in
        if n > 0 then fill (off + n) else off)
      else off
    in
    Bytes.To_string.sub buf ~pos:0 ~len:(fill 0))
;;

let close t =
  Option.iter t.fd ~f:Core_unix.close;
  t.fd <- None;
  try Core_unix.unlink t.path with
  | Core_unix.Unix_error _ -> ()
;;
