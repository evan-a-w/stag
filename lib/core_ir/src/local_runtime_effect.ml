open! Import

type source =
  | Value of int
  | Contents of int

type t =
  { result : source list
  ; retained : source list
  ; writes : (int * source list) list
  }

let of_runtime_fn (fn : Runtime_fn.t) =
  let effect ?(result = []) ?(retained = []) ?(writes = []) () =
    { result; retained; writes }
  in
  match fn with
  | Int_div | Int_rem | Int_compare -> effect ~result:[ Value 0; Value 1 ] ()
  | Char_of_code | String_data | Data_stack_contains ->
    effect ~result:[ Value 0 ] ()
  | String_get -> effect ~result:[ Contents 0; Value 1 ] ()
  | String_len | Int_of_string | File_exists | Exn_id ->
    effect ~result:[ Contents 0 ] ()
  | String_equal | String_compare ->
    effect ~result:[ Contents 0; Contents 1 ] ()
  | String_of_int | String_of_char | String_of_bool | Alloc_exn_unit ->
    effect ~retained:[ Value 0 ] ()
  | Alloc_exn_string | Alloc_exn_string_len ->
    effect ~retained:[ Value 0; Contents 1 ] ()
  | String_append | String_concat ->
    effect ~retained:[ Contents 0; Contents 1 ] ()
  | String_alloc | String_sub -> effect ~retained:[ Contents 0 ] ()
  | Quote_build | Quote_build_captured ->
    (* The capture-source vector is borrowed, not copied into the code handle.
       Its entries point to the values to be boxed, not to retained slots. *)
    effect ~retained:[ Contents 0; Contents 2; Contents 3 ] ()
  | Quote_deserialize -> effect ~retained:[ Contents 0; Contents 2 ] ()
  | Code_erase -> effect ~writes:[ 5, [ Contents 0 ] ] ()
  | Code_erase_run ->
    effect ~writes:[ 2, [ Contents 0 ] ] ~result:[ Contents 0 ] ()
  | Jit_run -> effect ~writes:[ 5, [ Contents 3; Contents 4 ] ] ()
  | Exn_fresh_id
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
  | Remove_file
  | Rename_file
  | Mkdir
  | Readdir
  | Getenv
  | Argv
  | Exit
  | Take_pending_exn
  | Match_failure
  | Reached_error
  | Runtime_error
  | Test_start_index
  | Test_marker
  | Test_marker_exn
  | Bench_next_session
  | Bench_next_run
  | Bench_ready
  | Bench_start
  | Bench_stop
  | Bench_exn -> effect ()
;;
