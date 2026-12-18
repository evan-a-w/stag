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

val c_name : t -> string

module Param : sig
  module Flow : sig
    type t =
      | Result
      | Retained
      | Output
      | Result_and_output
  end

  (** [Bits] describes the argument itself; [Pointee] the bytes it addresses.
      [Capture_vector] borrows both the vector and its entries, but retains the
      payloads addressed by those entries. [Destination] is the ABI's borrowed
      output pointer. *)
  type t =
    | Borrow of Ty.t
    | Bits of Ty.t * Flow.t
    | Pointee of Addr_space.t * Flow.t
    | Capture_vector
    | Destination
end

val parameters : t -> Param.t list
val param_tys : t -> Ty.t list
val ret_ty : t -> Ty.t option
val is_noreturn : t -> bool
