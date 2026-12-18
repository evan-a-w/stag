open! Import

module Uncaught = struct
  module Payload = struct
    type t =
      | Empty
      | Text of string
      | Integer of int64
      | Unreported
    [@@deriving bin_io, compare, equal, sexp_of]
  end

  type t =
    { name : Canonical_name.t option
    ; payload : Payload.t
    ; diagnostic : string
    }
  [@@deriving bin_io, compare, equal, sexp_of]

  let compatible a b =
    match a.name, b.name with
    | Some x, Some y ->
      Canonical_name.equal x y
      &&
        (match a.payload, b.payload with
        | Unreported, _ | _, Unreported -> true
        | x, y -> Payload.equal x y)
    | _ -> false
  ;;
end

module Raised = struct
  module Kind = struct
    type 'value t =
      { id : 'value Type_equal.Id.t
      ; describe : 'value -> Uncaught.t
      }

    let create ~name ~sexp_of ~describe =
      { id = Type_equal.Id.create ~name sexp_of; describe }
    ;;
  end

  type t = T : 'value Kind.t * 'value -> t

  let create kind value = T (kind, value)
  let sexp_of_t (T (kind, value)) = Type_equal.Id.to_sexp kind.id value
  let describe (T (kind, value)) = kind.describe value
  let to_string_for_message t = (describe t).diagnostic

  let value (type value) (T (kind', value)) (kind : value Kind.t) : value option
    =
    match Type_equal.Id.same_witness kind'.id kind.id with
    | Some T -> Some value
    | None -> None
  ;;
end

module Limit = struct
  type t =
    | Fuel of int
    | Depth of int
    | Time of Time_ns.Span.t
  [@@deriving bin_io, compare, equal, sexp_of]

  let exceeded_message = function
    | Fuel fuel ->
      sprintf "Out of fuel: evaluation took more than %d steps" fuel
    | Depth depth ->
      sprintf
        "Stack depth exceeded: evaluation nested more than %d steps deep"
        depth
    | Time span ->
      sprintf
        "Time limit exceeded: evaluation took more than %s"
        (Time_ns.Span.to_string_hum span)
  ;;
end

module Kind = struct
  type t =
    | Message of string
    | Raised of Raised.t
    | Reached_error
    | Exited of int
    | Abstract_type of
        { name : Canonical_name.t
        ; detail : Sexp.t
        }
    | Exceeded of Limit.t
  [@@deriving sexp_of]
end

type t =
  { loc : Loc.t
  ; kind : Kind.t
  }
[@@deriving sexp_of]

let create ~loc message = { loc; kind = Message message }
let raise_exn ~loc exn = { loc; kind = Raised exn }

module Report = struct
  module Status = struct
    type t =
      | Exit_code of int
      | Signal of Signal.t
    [@@deriving bin_io, compare, equal, sexp_of]
  end

  module Kind = struct
    type t =
      | Message of string
      | Uncaught of Uncaught.t
      | Reached_error
      | Exited of int
      | Abstract_type of Sexp.t
      | Exceeded of Limit.t
      | Crashed of
          { status : Status.t
          ; stderr : string
          }
    [@@deriving bin_io, compare, equal, sexp_of]

    let message = function
      | Message message -> message
      | Crashed { status; stderr } ->
        (match String.strip stderr, status with
         | "", Exit_code code -> sprintf "Exited with code %d" code
         | "", Signal signal ->
           sprintf "Crashed: killed by %s" (Signal.to_string signal)
         | stderr, Exit_code code ->
           sprintf "%s (exited with code %d)" stderr code
         | stderr, Signal signal ->
           sprintf "%s (killed by %s)" stderr (Signal.to_string signal))
      | Uncaught exn -> "Uncaught exception " ^ exn.diagnostic
      | Reached_error -> "Reached code that did not check"
      | Exited code -> sprintf "Exited with code %d" code
      | Abstract_type detail -> Sexp.to_string_hum detail
      | Exceeded limit -> Limit.exceeded_message limit
    ;;
  end

  type t =
    { loc : Loc.t
    ; kind : Kind.t
    }
  [@@deriving bin_io, compare, equal, sexp_of]

  let message t = Kind.message t.kind
end

let report { loc; kind } : Report.t =
  { loc
  ; kind =
      (match kind with
       | Message message -> Message message
       | Raised exn -> Uncaught (Raised.describe exn)
       | Reached_error -> Reached_error
       | Exited code -> Exited code
       | Abstract_type { name = _; detail } -> Abstract_type detail
       | Exceeded limit -> Exceeded limit)
  }
;;

let message t = Report.message (report t)

exception Runtime_error of t

let () =
  Sexplib0.Sexp_conv.Exn_converter.add
    [%extension_constructor Runtime_error]
    (Basement.Stdlib_shim.Obj.magic_portable (function
      | Runtime_error t ->
        Sexp.List [ Atom (message t); Atom "@"; Loc.sexp_of_t t.loc ]
      | _ -> assert false))
;;

let to_error t = Error.of_exn (Runtime_error t)

let of_error error =
  match Error.to_exn error with
  | Runtime_error t -> Some t
  | _ -> None
;;

let report_of_error error : Report.t =
  match of_error error with
  | Some t -> report t
  | None -> { loc = Loc.none; kind = Message (Error.to_string_hum error) }
;;

let raised error =
  match of_error error with
  | Some { kind = Raised exn; loc = _ } -> Some exn
  | Some
      { kind =
          Message _ | Reached_error | Exited _ | Abstract_type _ | Exceeded _
      ; loc = _
      }
  | None -> None
;;

let exit_code error =
  match of_error error with
  | Some { kind = Exited code; loc = _ } -> Some code
  | Some
      { kind =
          Message _ | Raised _ | Reached_error | Abstract_type _ | Exceeded _
      ; loc = _
      }
  | None -> None
;;
