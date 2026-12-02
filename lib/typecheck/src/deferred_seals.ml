open! Import

type t =
  { pending : (unit -> unit) list String.Table.t
  ; used : (unit -> unit) Queue.t
  }

let create () = { pending = String.Table.create (); used = Queue.create () }
let add t name check = Hashtbl.add_multi t.pending ~key:name ~data:check

let use t name =
  if not (Hashtbl.is_empty t.pending)
  then (
    let names = String.split name ~on:'.' in
    List.iteri names ~f:(fun index _ ->
      let prefix = String.concat ~sep:"." (List.take names (index + 1)) in
      Option.iter (Hashtbl.find_and_remove t.pending prefix) ~f:(fun checks ->
        Queue.enqueue_all t.used (List.rev checks))))
;;

let rec run_used t =
  match Queue.dequeue t.used with
  | None -> ()
  | Some check ->
    check ();
    run_used t
;;
