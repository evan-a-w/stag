open! Import

type t = Shared_c_call.t

let create = Shared_c_call.create

module Call_error = Shared_c_call.Call_error

let bad_value value =
  raise_s [%message "C_call: an argument of the wrong type" (value : Value.t)]
;;

let of_c_value : Shared_c_call.Value.t -> Value.t = function
  | Int n -> Int n
  | Bool b -> Bool b
  | Char c -> Char c
  | Unit -> Unit
  | Raw_ptr addr -> Raw_ptr addr
;;

let call
  t
  ~symbol
  ~signature
  ~at_compile_time
  ~is_compile_time
  (args : Value.t list)
  =
  let args = Array.of_list args in
  let src : Shared_c_call.Arg_source.t =
    { count = Array.length args
    ; get_unit =
        (fun i ->
          match args.(i) with
          | Unit -> ()
          | value -> bad_value value)
    ; get_int =
        (fun i ->
          match args.(i) with
          | Int n -> n
          | value -> bad_value value)
    ; get_bool =
        (fun i ->
          match args.(i) with
          | Bool b -> b
          | value -> bad_value value)
    ; get_char =
        (fun i ->
          match args.(i) with
          | Char c -> c
          | value -> bad_value value)
    ; get_string =
        (fun i ->
          match args.(i) with
          | String s -> s
          | value -> bad_value value)
    ; get_raw_ptr =
        (fun i ->
          match args.(i) with
          | Raw_ptr addr -> addr
          | value -> bad_value value)
    }
  in
  Shared_c_call.call t ~symbol ~signature ~at_compile_time ~is_compile_time src
  |> Result.map ~f:of_c_value
;;
