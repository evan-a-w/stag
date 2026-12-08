open! Import

module Reported = struct
  module Assume = struct
    type t =
      | Syntax_error
      | Error_type
      | Reached_error
      | Seal_check
      | Seal_match
      | Splice_error
      | Cut_instance
      | Instance_code
      | Prelude_check
      | Imported_unit
      | Alias_check
      | Signature_check
    [@@deriving sexp_of]
  end

  module Sink = struct
    type t = unit ref

    let sexp_of_t (_ : t) = Sexp.Atom "<sink>"
  end

  type t =
    | Report of
        { sink : Sink.t
        ; id : int
        }
    | Assumed of Assume.t

  let sexp_of_t = function
    | Report { sink = _; id } -> [%sexp Report (id : int)]
    | Assumed reason -> [%sexp Assumed (reason : Assume.t)]
  ;;

  let assume reason = Assumed reason
end

type 'a t =
  { sink : Reported.Sink.t
  ; mutable entries : (int * 'a) list
  ; mutable count : int
  ; dropped : Int.Hash_set.t
  ; replaced : int Int.Table.t
  }

let create () =
  { sink = ref ()
  ; entries = []
  ; count = 0
  ; dropped = Int.Hash_set.create ()
  ; replaced = Int.Table.create ()
  }
;;

let witness t id = Reported.Report { sink = t.sink; id }

let id t (reported : Reported.t) =
  match reported with
  | Report { sink; id } when phys_equal sink t.sink -> Some id
  | Report _ | Assumed _ -> None
;;

let owns t reported = Option.is_some (id t reported)

let report t entry =
  t.count <- t.count + 1;
  t.entries <- (t.count, entry) :: t.entries;
  witness t t.count
;;

module Mark = struct
  type t = int
end

let mark t = t.count

let since t ~since =
  List.take_while t.entries ~f:(fun (id, _) -> id > since)
  |> List.map ~f:(fun (id, entry) -> witness t id, entry)
;;

let to_list t = List.map t.entries ~f:(fun (id, entry) -> witness t id, entry)

let retain t ~since ~f =
  t.entries
  <- List.filter t.entries ~f:(fun (id, entry) ->
       id <= since
       || f entry
       ||
       (Hash_set.add t.dropped id;
        false))
;;

let rec resolve t reported =
  match Option.bind (id t reported) ~f:(Hashtbl.find t.replaced) with
  | Some by -> resolve t (witness t by)
  | None -> reported
;;

(* Each maps to one not replaced, so none forms a cycle. *)
let replace t ~old ~by =
  match id t old, id t (resolve t by) with
  | Some old, Some by when old <> by -> Hashtbl.set t.replaced ~key:old ~data:by
  | _ -> ()
;;

let dropped t reported =
  Option.exists (id t (resolve t reported)) ~f:(Hash_set.mem t.dropped)
;;

let foreign t (reported : Reported.t) =
  match reported with
  | Report { sink; id = _ } -> not (phys_equal sink t.sink)
  | Assumed _ -> false
;;
