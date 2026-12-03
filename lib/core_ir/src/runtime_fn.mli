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

val c_name : t -> string
val param_tys : t -> Ty.t list
val ret_ty : t -> Ty.t option
val is_noreturn : t -> bool
