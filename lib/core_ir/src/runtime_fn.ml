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
  | Take_pending_exn
  | Match_failure
  | Reached_error
  | Runtime_error
  | Quote_build
  | Quote_build_captured
  | Quote_deserialize
  | Code_wrap_viewpoint
  | Code_erase
  | Code_erase_run
  | Jit_run
  | Clear_dead_region_ptrs
  | Data_stack_contains
  | Test_start_index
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
  | Take_pending_exn -> "stag_take_pending_exn"
  | Match_failure -> "stag_match_failure"
  | Reached_error -> "stag_reached_error"
  | Runtime_error -> "stag_runtime_error"
  | Quote_build -> "stag_quote_build"
  | Quote_build_captured -> "stag_quote_build_captured"
  | Quote_deserialize -> "stag_quote_deserialize"
  | Code_wrap_viewpoint -> "stag_code_wrap_viewpoint"
  | Code_erase -> "stag_code_erase"
  | Code_erase_run -> "stag_code_erase_run"
  | Jit_run -> "stag_jit_run"
  | Clear_dead_region_ptrs -> "stag_clear_dead_region_ptrs"
  | Data_stack_contains -> "stag_data_stack_contains"
  | Test_start_index -> "stag_test_start_index"
  | Test_marker -> "stag_test_marker"
  | Test_marker_exn -> "stag_test_marker_exn"
  | Bench_next_session -> "stag_bench_next_session"
  | Bench_next_run -> "stag_bench_next_run"
  | Bench_ready -> "stag_bench_ready"
  | Bench_start -> "stag_bench_start"
  | Bench_stop -> "stag_bench_stop"
  | Bench_exn -> "stag_bench_exn"
;;

let param_tys : t -> Ty.t list = function
  | Int_div | Int_rem | Int_compare -> [ I64; I64 ]
  | String_alloc -> [ Ptr Raw; I64 ]
  | String_len
  | String_data
  | Int_of_string
  | Print_string
  | Print_endline
  | Prerr_string
  | Prerr_endline
  | Read_file
  | File_exists
  | Remove_file
  | Readdir
  | Getenv
  | Exn_id
  | Bench_exn
  | Data_stack_contains -> [ Ptr Gc ]
  | String_append
  | String_concat
  | String_equal
  | String_compare
  | Write_file
  | Rename_file -> [ Ptr Gc; Ptr Gc ]
  | String_sub -> [ Ptr Gc; I64; I64 ]
  | String_get | Mkdir -> [ Ptr Gc; I64 ]
  | String_of_int | Char_of_code | Print_int | Exit | Alloc_exn_unit -> [ I64 ]
  | String_of_char | String_of_bool | Print_char -> [ I8 ]
  | Print_newline
  | Flush
  | Flush_stdout
  | Read_line
  | Read_all_stdin
  | Argv
  | Test_start_index
  | Bench_next_session
  | Bench_next_run
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Take_pending_exn -> []
  | Alloc_exn_string -> [ I64; Ptr Raw ]
  | Alloc_exn_string_len -> [ I64; Ptr Raw; I64 ]
  | Match_failure | Reached_error | Test_marker -> [ Ptr Raw ]
  | Test_marker_exn -> [ Ptr Raw; Ptr Gc ]
  | Runtime_error -> [ Ptr Raw; Ptr Raw ]
  | Quote_build -> [ Ptr Gc; I64; Ptr Gc; Ptr Raw; I64; I64 ]
  | Quote_build_captured ->
    [ Ptr Gc; I64; Ptr Gc; Ptr Raw; I64; I64; Ptr Gc; Ptr Raw; I64 ]
  | Quote_deserialize -> [ Ptr Gc; I64; Ptr Gc ]
  | Code_wrap_viewpoint -> [ Ptr Gc; I64 ]
  | Code_erase -> [ Ptr Gc; Ptr Gc; I64; Ptr Gc; Ptr Raw; Ptr Raw; Ptr Raw ]
  | Code_erase_run -> [ Ptr Gc; Ptr Raw; Ptr Raw ]
  | Jit_run -> [ Ptr Raw; Ptr Raw; I64; Ptr Gc; Ptr Gc ]
  | Clear_dead_region_ptrs -> [ Ptr Raw; I64 ]
;;

let ret_ty : t -> Ty.t option = function
  | Int_div
  | Int_rem
  | Int_compare
  | String_len
  | String_compare
  | Int_of_string
  | Test_start_index
  | Bench_next_session
  | Bench_next_run
  | Exn_id -> Some I64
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
  | Code_wrap_viewpoint
  | Code_erase_run
  | Quote_deserialize -> Some (Ptr Gc)
  | String_data | Jit_run -> Some (Ptr Raw)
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
  | Test_marker
  | Test_marker_exn
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Bench_exn
  | Clear_dead_region_ptrs -> None
;;

let is_noreturn = function
  | Exit | Match_failure | Reached_error | Runtime_error -> true
  | _ -> false
;;
