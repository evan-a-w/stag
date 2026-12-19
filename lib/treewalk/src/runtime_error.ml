open! Import
include Stag_eval.Runtime_error

let kind =
  Raised.Kind.create
    ~name:"Treewalk.Value.t"
    ~sexp_of:Value.sexp_of_t
    ~describe:(fun value ->
      let name, args =
        match value with
        | Value.Construct ({ name; _ }, args) -> Some name, args
        | Dynamic_exn { name; args; _ } -> Some name, args
        | _ -> None, []
      in
      let payload : Uncaught.Payload.t =
        match args with
        | [] -> Empty
        | [ Value.String s ] -> Text s
        | [ Int i ] -> Integer i
        | _ -> Unreported
      in
      { name; payload; diagnostic = Value.to_string_for_message value })
;;

let raise_exn ~loc exn = raise_exn ~loc (Raised.create kind exn)

let raised error =
  Option.bind (raised error) ~f:(fun raised -> Raised.value raised kind)
;;
