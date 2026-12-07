open! Import

type t =
  { pending : (unit -> unit) list Seal_check.Table.t
  ; used : (unit -> unit) Queue.t
  }

let create () = { pending = Seal_check.Table.create (); used = Queue.create () }
let add t check run = Hashtbl.add_multi t.pending ~key:check ~data:run

let use t checks =
  if not (Hashtbl.is_empty t.pending)
  then
    List.iter checks ~f:(fun check ->
      Option.iter (Hashtbl.find_and_remove t.pending check) ~f:(fun runs ->
        Queue.enqueue_all t.used (List.rev runs)))
;;

let run_used t =
  let ran = ref false in
  let rec loop () =
    match Queue.dequeue t.used with
    | None -> !ran
    | Some run ->
      ran := true;
      run ();
      loop ()
  in
  loop ()
;;
