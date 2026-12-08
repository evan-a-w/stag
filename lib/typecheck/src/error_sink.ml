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
      | Alias_check
      | Signature_check
    [@@deriving sexp_of]
  end

  type t =
    | Report of int
    | Assumed of Assume.t
  [@@deriving sexp_of]

  let assume reason = Assumed reason

  let id = function
    | Report id -> Some id
    | Assumed _ -> None
  ;;
end

type 'a t =
  { mutable entries : (int * 'a) list
  ; mutable count : int
  ; dropped : Int.Hash_set.t
  }

let create () = { entries = []; count = 0; dropped = Int.Hash_set.create () }

let report t entry =
  t.count <- t.count + 1;
  t.entries <- (t.count, entry) :: t.entries;
  Reported.Report t.count
;;

module Mark = struct
  type t = int
end

let mark t = t.count

let reported_since t ~since =
  match t.entries with
  | (id, _) :: _ when id > since -> Some (Reported.Report id)
  | _ -> None
;;

let to_list t =
  List.map t.entries ~f:(fun (id, entry) -> Reported.Report id, entry)
;;

let retain t ~since ~f =
  t.entries
  <- List.filter t.entries ~f:(fun (id, entry) ->
       id <= since
       || f entry
       ||
       (Hash_set.add t.dropped id;
        false))
;;

let dropped t (reported : Reported.t) =
  match reported with
  | Report id -> Hash_set.mem t.dropped id
  | Assumed _ -> false
;;

let since t ~since =
  List.take_while t.entries ~f:(fun (id, _) -> id > since)
  |> List.map ~f:(fun (id, entry) -> Reported.Report id, entry)
;;
