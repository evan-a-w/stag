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
      | Signature_check
    [@@deriving sexp_of]
  end

  type t =
    | Reported
    | Assumed of Assume.t
  [@@deriving sexp_of]

  let assume reason = Assumed reason
end

module Speculation = struct
  type t =
    | Report
    | Trial
end

type 'a t =
  { mutable reports : 'a list
  ; mutable count : int
  }

let create () = { reports = []; count = 0 }

let report t report =
  t.reports <- report :: t.reports;
  t.count <- t.count + 1;
  Reported.Reported
;;

let count t = t.count
let reported_since t ~since = Option.some_if (t.count > since) Reported.Reported
let to_list t = t.reports
let filter_inplace t ~f = t.reports <- List.filter t.reports ~f
let explained_by reason _ = ignore (Reported.assume reason : Reported.t)
