open! Import

module Cons = struct
  type t =
    { value_parameters : Value_layout.parameters
    ; variances : Variance.of_con
    ; crossing : ?viewpoint:Module_path.t option -> Type.ty -> Mode.Crossing.t
    ; current_viewpoint : unit -> Module_path.t option
    ; seen_through : Canonical_name.t -> Type.arg list -> Type.ty option
    }

  let conservative =
    { value_parameters = (fun _ -> None)
    ; variances = (fun _ -> None)
    ; crossing = (fun ?viewpoint:_ _ -> Mode.Crossing.none)
    ; current_viewpoint = (fun () -> None)
    ; seen_through = (fun _ _ -> None)
    }
  ;;
end

type t =
  { mutable next_id : int
  ; mutable cons : Cons.t option
  ; modes : Mode.Id_source.t
  ; mutable ignoring_modes : bool
  }

let make ?(first_id = 0) cons =
  { next_id = first_id
  ; cons
  ; modes = Mode.Id_source.create ~first:first_id ()
  ; ignoring_modes = false
  }
;;

let create ?first_id () = make ?first_id None
let conservative () = make (Some Cons.conservative)
let modes t = t.modes
let set_cons t cons = t.cons <- Some cons

let cons t =
  match t.cons with
  | Some cons -> cons
  | None ->
    raise_s
      [%message
        "Fresh.cons: no type env was created with it (without one, make it \
         with [Fresh.conservative])"]
;;

let next_id t = t.next_id

(* What the outermost [settle] runs, of all [t]s: one drain at a time. *)
let settling
  : (unit -> (unit, Unification_error.t) Result.t) Queue.t option
      Mode.Private.Undo.Scoped.t
  =
  Mode.Private.Undo.Scoped.create ~name:"types.fresh.settling" ~default:None
;;

let settle f =
  match Mode.Private.Undo.Scoped.get settling with
  | Some queue ->
    Queue.enqueue queue f;
    Ok ()
  | None ->
    let queue = Queue.create () in
    Queue.enqueue queue f;
    Mode.Private.Undo.Scoped.with_value settling (Some queue) (fun () ->
      let rec drain first_error first_exn =
        match Queue.dequeue queue with
        | None ->
          Option.iter first_exn ~f:(fun (exn, backtrace) ->
            Exn.raise_with_original_backtrace exn backtrace);
          first_error
        | Some f ->
          (match f () with
           | result ->
             drain
               (match first_error, result with
                | (Error _ as error), _ | Ok (), error -> error)
               first_exn
           | exception exn ->
             drain
               first_error
               (Some
                  (Option.value
                     first_exn
                     ~default:(exn, Backtrace.Exn.most_recent ()))))
      in
      drain (Ok ()) None)
;;

let id t =
  let id = t.next_id in
  t.next_id <- id + 1;
  id
;;

let var t ~rank = Type.Var.create (id t) (Unbound rank)

let mark_in_record row =
  Option.iter (Type.tail_var row) ~f:(fun (var : _ Type.Var.t) ->
    Type.Var.mark_in_record var)
;;

let coroutine_id t ~loc = { Coroutine_id.id = id t; loc }

let record t row =
  mark_in_record row;
  Type.TRecord { id = id t; row }
;;

let variant t row =
  mark_in_record row;
  Type.TVariant { id = id t; row }
;;

let abbreviation t abbreviation ~target =
  Type.TVar (Type.Var.abbreviation (id t) abbreviation ~target)
;;

let peek_id t = t.next_id
let is_ignoring_modes t = t.ignoring_modes

let ignoring_modes t f =
  let prev = t.ignoring_modes in
  t.ignoring_modes <- true;
  Exn.protect ~f ~finally:(fun () -> t.ignoring_modes <- prev)
;;
