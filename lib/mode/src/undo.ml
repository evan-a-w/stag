open! Import

module State = struct
  type t =
    { mutable log : (unit -> unit) list
    ; mutable depth : int
    ; mutable suspended : int
    ; settled_queue : (unit -> unit) Queue.t
    ; mutable scoped : Univ_map.t
    }

  let create () =
    { log = []
    ; depth = 0
    ; suspended = 0
    ; settled_queue = Queue.create ()
    ; scoped = Univ_map.empty
    }
  ;;
end

let current : State.t ref = ref (State.create ())
let legacy_scoped : (unit -> unit -> unit) list ref = ref []
let register_scoped ~set_aside = legacy_scoped := set_aside :: !legacy_scoped

module Scoped = struct
  type 'a t =
    { key : 'a Univ_map.Key.t
    ; default : 'a
    }

  let create ~name ~default =
    { key = Univ_map.Key.create ~name sexp_of_opaque; default }
  ;;

  let get t =
    match Univ_map.find !current.scoped t.key with
    | Some value -> value
    | None -> t.default
  ;;

  let with_value t value f =
    let state = !current in
    let saved = state.scoped in
    state.scoped <- Univ_map.set state.scoped ~key:t.key ~data:value;
    Exn.protect ~f ~finally:(fun () -> state.scoped <- saved)
  ;;
end

let with_state next f =
  let outer = !current in
  let restores = ref [] in
  current := next;
  Exn.protect
    ~f:(fun () ->
      List.iter !legacy_scoped ~f:(fun set_aside ->
        restores := set_aside () :: !restores);
      f ())
    ~finally:(fun () ->
      List.iter !restores ~f:(fun restore -> restore ());
      current := outer)
;;

module Session = struct
  type t = State.t

  let create = State.create
  let with_session t f = with_state t f
end

let record undo =
  let state = !current in
  assert (state.depth > 0);
  state.log <- undo :: state.log
;;

let change ~undo f =
  f ();
  let state = !current in
  if state.depth > 0 then state.log <- undo :: state.log
;;

let rollback (state : State.t) ~saved =
  while not (phys_equal state.log saved) do
    match state.log with
    | [] -> assert false
    | undo :: rest ->
      undo ();
      state.log <- rest
  done
;;

let settled (state : State.t) = state.depth = 0 && state.suspended = 0

let drain (state : State.t) =
  let rec drain first_exn =
    match Queue.dequeue state.settled_queue with
    | None ->
      Option.iter first_exn ~f:(fun (exn, backtrace) ->
        Exn.raise_with_original_backtrace exn backtrace)
    | Some f ->
      drain
        (match f () with
         | () -> first_exn
         | exception exn ->
           Some
             (Option.value
                first_exn
                ~default:(exn, Backtrace.Exn.most_recent ())))
  in
  drain None
;;

let finish (state : State.t) =
  state.depth <- state.depth - 1;
  if state.depth = 0 then state.log <- [];
  if settled state then drain state
;;

let atomically f =
  let state = !current in
  let saved = state.log in
  state.depth <- state.depth + 1;
  match f () with
  | Ok _ as result ->
    finish state;
    result
  | Error _ as result ->
    Exn.protect
      ~f:(fun () -> rollback state ~saved)
      ~finally:(fun () -> finish state);
    result
  | exception exn ->
    Exn.protect
      ~f:(fun () -> rollback state ~saved)
      ~finally:(fun () -> finish state);
    raise exn
;;

let permanent f =
  let outer = !current in
  let inner =
    { State.log = []
    ; depth = 0
    ; suspended = outer.suspended + outer.depth
    ; settled_queue = outer.settled_queue
    ; scoped = Univ_map.empty
    }
  in
  with_state inner f
;;

let isolated f = with_state (State.create ()) f
let cacheable () = !current.suspended = 0

let when_settled f =
  let state = !current in
  if settled state then f () else Queue.enqueue state.settled_queue f
;;

let assert_not_atomic what =
  if !current.depth > 0
  then
    raise_s [%message "cannot be undone, so not allowed under atomically" what]
;;

let atomically_exn f =
  match atomically (fun () -> Ok (f ())) with
  | Ok result -> result
  | Error (_ : Nothing.t) -> .
;;
