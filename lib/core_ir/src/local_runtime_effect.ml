open! Import

type source =
  | Value of int
  | Contents of int
  | Capture_payloads of int
[@@deriving sexp_of]

type t =
  { result : source list
  ; retained : source list
  ; writes : (int * source list) list
  }
[@@deriving sexp_of]

let of_runtime_fn fn =
  let result = ref [] in
  let retained = ref [] in
  let output = ref [] in
  let destination = ref None in
  let add src (flow : Runtime_fn.Param.Flow.t) =
    match flow with
    | Result -> result := src :: !result
    | Retained -> retained := src :: !retained
    | Output -> output := src :: !output
    | Result_and_output ->
      result := src :: !result;
      output := src :: !output
  in
  List.iteri (Runtime_fn.parameters fn) ~f:(fun i -> function
    | Borrow _ -> ()
    | Bits (_, flow) -> add (Value i) flow
    | Pointee (_, flow) -> add (Contents i) flow
    | Capture_vector -> add (Capture_payloads i) Retained
    | Destination ->
      if Option.is_some !destination
      then
        raise_s
          [%message "Multiple runtime output destinations" (fn : Runtime_fn.t)];
      destination := Some i);
  let writes =
    match !destination, !output with
    | None, [] -> []
    | None, _ ->
      raise_s
        [%message "Missing runtime output destination" (fn : Runtime_fn.t)]
    | Some i, xs -> [ i, List.rev xs ]
  in
  { result = List.rev !result; retained = List.rev !retained; writes }
;;
