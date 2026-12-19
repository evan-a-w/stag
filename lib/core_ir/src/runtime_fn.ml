open! Import

type t =
  | Int_div
  | Int_rem
  | Int_compare
  | String_alloc
  | String_len
  | String_data
  | String_append
  | String_sub
  | String_concat
  | String_equal
  | String_compare
  | String_get
  | String_of_int
  | String_of_char
  | String_of_bool
  | Int_of_string
  | Char_of_code
  | Print_string
  | Print_endline
  | Print_int
  | Print_char
  | Print_newline
  | Flush
  | Flush_stdout
  | Prerr_string
  | Prerr_endline
  | Read_line
  | Read_all_stdin
  | Read_file
  | Write_file
  | File_exists
  | Remove_file
  | Rename_file
  | Mkdir
  | Readdir
  | Getenv
  | Argv
  | Exit
  | Alloc_exn_unit
  | Alloc_exn_string
  | Alloc_exn_string_len
  | Exn_id
  | Exn_fresh_id
  | Test_exn_fresh_id
  | Test_exn_field
  | Take_pending_exn
  | Match_failure
  | Reached_error
  | Runtime_error
  | Quote_build
  | Quote_build_captured
  | Quote_deserialize
  | Code_erase
  | Code_erase_run
  | Jit_run
  | Data_stack_contains
  | Test_init
  | Test_next_index
  | Test_marker
  | Test_marker_exn
  | Bench_next_session
  | Bench_next_run
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Bench_exn
[@@deriving sexp_of, compare, equal, hash, enumerate]

let c_name = function
  | Int_div -> "stag_int_div"
  | Int_rem -> "stag_int_rem"
  | Int_compare -> "stag_int_compare"
  | String_alloc -> "stag_string_alloc"
  | String_len -> "stag_string_len"
  | String_data -> "stag_string_data"
  | String_append -> "stag_string_append"
  | String_sub -> "stag_string_sub"
  | String_concat -> "stag_string_concat"
  | String_equal -> "stag_string_equal"
  | String_compare -> "stag_string_compare"
  | String_get -> "stag_string_get"
  | String_of_int -> "stag_string_of_int"
  | String_of_char -> "stag_string_of_char"
  | String_of_bool -> "stag_string_of_bool"
  | Int_of_string -> "stag_int_of_string"
  | Char_of_code -> "stag_char_of_code"
  | Print_string -> "stag_print_string"
  | Print_endline -> "stag_print_endline"
  | Print_int -> "stag_print_int"
  | Print_char -> "stag_print_char"
  | Print_newline -> "stag_print_newline"
  | Flush -> "stag_flush"
  | Flush_stdout -> "stag_flush_stdout"
  | Prerr_string -> "stag_prerr_string"
  | Prerr_endline -> "stag_prerr_endline"
  | Read_line -> "stag_read_line"
  | Read_all_stdin -> "stag_read_all_stdin"
  | Read_file -> "stag_read_file"
  | Write_file -> "stag_write_file"
  | File_exists -> "stag_file_exists"
  | Remove_file -> "stag_remove_file"
  | Rename_file -> "stag_rename_file"
  | Mkdir -> "stag_mkdir"
  | Readdir -> "stag_readdir"
  | Getenv -> "stag_getenv"
  | Argv -> "stag_argv"
  | Exit -> "stag_exit"
  | Alloc_exn_unit -> "stag_alloc_exn_unit"
  | Alloc_exn_string -> "stag_alloc_exn_string"
  | Alloc_exn_string_len -> "stag_alloc_exn_string_len"
  | Exn_id -> "stag_exn_id"
  | Exn_fresh_id -> "stag_exn_fresh_id"
  | Test_exn_fresh_id -> "stag_test_exn_fresh_id"
  | Test_exn_field -> "stag_test_exn_field"
  | Take_pending_exn -> "stag_take_pending_exn"
  | Match_failure -> "stag_match_failure"
  | Reached_error -> "stag_reached_error"
  | Runtime_error -> "stag_runtime_error"
  | Quote_build -> "stag_quote_build"
  | Quote_build_captured -> "stag_quote_build_captured"
  | Quote_deserialize -> "stag_quote_deserialize"
  | Code_erase -> "stag_code_erase"
  | Code_erase_run -> "stag_code_erase_run"
  | Jit_run -> "stag_jit_run"
  | Data_stack_contains -> "stag_data_stack_contains"
  | Test_init -> "stag_test_init"
  | Test_next_index -> "stag_test_next_index"
  | Test_marker -> "stag_test_marker"
  | Test_marker_exn -> "stag_test_marker_exn"
  | Bench_next_session -> "stag_bench_next_session"
  | Bench_next_run -> "stag_bench_next_run"
  | Bench_ready -> "stag_bench_ready"
  | Bench_start -> "stag_bench_start"
  | Bench_stop -> "stag_bench_stop"
  | Bench_exn -> "stag_bench_exn"
;;

module Param = struct
  module Flow = struct
    type t =
      | Result
      | Retained
      | Output
      | Result_and_output
  end

  type t =
    | Borrow of Ty.t
    | Bits of Ty.t * Flow.t
    | Pointee of Addr_space.t * Flow.t
    | Capture_vector
    | Destination

  let ty : t -> Ty.t = function
    | Borrow ty | Bits (ty, _) -> ty
    | Pointee (space, _) -> Ptr space
    | Capture_vector | Destination -> Ptr Raw
  ;;
end

let parameters : t -> Param.t list =
  let quote_template : Param.t list =
    [ Pointee (Gc, Retained); Borrow I64; Pointee (Gc, Retained) ]
  in
  let quote_build : Param.t list =
    quote_template @ [ Pointee (Raw, Retained); Borrow I64; Borrow I64 ]
  in
  let quote_captured : Param.t list =
    quote_build @ [ Capture_vector; Borrow I64 ]
  in
  function
  | Int_div | Int_rem | Int_compare ->
    [ Bits (I64, Result); Bits (I64, Result) ]
  | String_alloc -> [ Pointee (Raw, Retained); Borrow I64 ]
  | String_len | Int_of_string | File_exists | Exn_id ->
    [ Pointee (Gc, Result) ]
  | String_data | Data_stack_contains -> [ Bits (Ptr Gc, Result) ]
  | Print_string
  | Print_endline
  | Prerr_string
  | Prerr_endline
  | Read_file
  | Remove_file
  | Readdir
  | Getenv
  | Bench_exn -> [ Borrow (Ptr Gc) ]
  | String_append | String_concat ->
    [ Pointee (Gc, Retained); Pointee (Gc, Retained) ]
  | String_equal | String_compare ->
    [ Pointee (Gc, Result); Pointee (Gc, Result) ]
  | Write_file | Rename_file -> [ Borrow (Ptr Gc); Borrow (Ptr Gc) ]
  | String_sub -> [ Pointee (Gc, Retained); Borrow I64; Borrow I64 ]
  | String_get -> [ Pointee (Gc, Result); Bits (I64, Result) ]
  | Mkdir -> [ Borrow (Ptr Gc); Borrow I64 ]
  | String_of_int | Alloc_exn_unit -> [ Bits (I64, Retained) ]
  | Char_of_code -> [ Bits (I64, Result) ]
  | Print_int | Exit -> [ Borrow I64 ]
  | String_of_char | String_of_bool -> [ Bits (I8, Retained) ]
  | Print_char -> [ Borrow I8 ]
  | Print_newline
  | Flush
  | Flush_stdout
  | Read_line
  | Read_all_stdin
  | Argv
  | Test_init
  | Test_next_index
  | Bench_next_session
  | Bench_next_run
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Take_pending_exn -> []
  | Alloc_exn_string -> [ Bits (I64, Retained); Pointee (Raw, Retained) ]
  | Alloc_exn_string_len ->
    [ Bits (I64, Retained); Pointee (Raw, Retained); Borrow I64 ]
  | Exn_fresh_id -> [ Pointee (Raw, Retained) ]
  | Test_exn_field -> [ Borrow I64; Borrow I64 ]
  | Test_exn_fresh_id -> [ Pointee (Raw, Retained); Borrow I64 ]
  | Match_failure | Reached_error | Test_marker -> [ Borrow (Ptr Raw) ]
  | Test_marker_exn -> [ Borrow (Ptr Raw); Borrow (Ptr Gc) ]
  | Runtime_error -> [ Borrow (Ptr Raw); Borrow (Ptr Raw) ]
  | Quote_build -> quote_build
  | Quote_build_captured -> quote_captured
  | Quote_deserialize -> quote_template
  | Code_erase ->
    [ Pointee (Gc, Output)
    ; Borrow (Ptr Gc)
    ; Borrow I64
    ; Pointee (Gc, Output)
      (* The default annotation is lifted from the static table. *)
    ; Borrow (Ptr Raw)
    ; Destination
    ; Borrow (Ptr Gc)
    ; Borrow I64
    ; Borrow I64
    ]
  | Code_erase_run ->
    [ Pointee (Gc, Result_and_output); Borrow (Ptr Raw); Destination ]
  | Jit_run ->
    [ Borrow (Ptr Raw)
    ; Borrow (Ptr Raw)
    ; Borrow I64
    ; Pointee (Gc, Output)
    ; Pointee (Gc, Output)
    ; Destination
    ]
;;

let param_tys fn = List.map (parameters fn) ~f:Param.ty

let ret_ty : t -> Ty.t option = function
  | Int_div
  | Int_rem
  | Int_compare
  | String_len
  | String_compare
  | Int_of_string
  | Test_next_index
  | Bench_next_session
  | Bench_next_run
  | Exn_id
  | Exn_fresh_id
  | Test_exn_fresh_id -> Some I64
  | String_equal | String_get | Char_of_code | File_exists | Data_stack_contains
    -> Some I8
  | String_alloc
  | String_append
  | String_sub
  | String_concat
  | String_of_int
  | String_of_char
  | String_of_bool
  | Read_line
  | Read_all_stdin
  | Read_file
  | Readdir
  | Getenv
  | Argv
  | Alloc_exn_unit
  | Alloc_exn_string
  | Alloc_exn_string_len
  | Take_pending_exn
  | Quote_build
  | Quote_build_captured
  | Code_erase_run
  | Quote_deserialize -> Some (Ptr Gc)
  | String_data -> Some (Ptr Raw)
  | Jit_run
  | Print_string
  | Print_endline
  | Print_int
  | Print_char
  | Print_newline
  | Flush
  | Flush_stdout
  | Prerr_string
  | Prerr_endline
  | Write_file
  | Remove_file
  | Rename_file
  | Mkdir
  | Exit
  | Match_failure
  | Reached_error
  | Runtime_error
  | Code_erase
  | Test_exn_field
  | Test_init
  | Test_marker
  | Test_marker_exn
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Bench_exn -> None
;;

let is_noreturn = function
  | Exit | Match_failure | Reached_error | Runtime_error -> true
  | _ -> false
;;
