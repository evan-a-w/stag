open! Import

module File = struct
  type t =
    { path : string
    ; contents : string
    }
  [@@deriving sexp]

  let of_source_file ({ path; contents } : Source_file.t) = { path; contents }
  let to_source_file { path; contents } = { Source_file.path; contents }
end

module Prelude_sources = struct
  type t =
    { prelude : File.t
    ; core : File.t list
    }
  [@@deriving sexp]
end

type t =
  { prelude : Prelude_sources.t option
  ; files : File.t list
  ; expect_tests : bool [@sexp.bool]
  }
[@@deriving sexp]

let create ?prelude ?(expect_tests = false) files =
  { prelude =
      Option.map prelude ~f:(fun ({ prelude; core } : Prelude.Sources.t) ->
        { Prelude_sources.prelude = File.of_source_file prelude
        ; core = List.map core ~f:File.of_source_file
        })
  ; files = List.map files ~f:File.of_source_file
  ; expect_tests
  }
;;

let to_string t = Sexp.to_string (sexp_of_t t)
let of_string string = t_of_sexp (Sexp.of_string string)

let check t =
  let diagnostics_error diagnostics =
    Error.of_string
      (String.concat
         ~sep:"\n"
         (List.map
            diagnostics
            ~f:(Diagnostic.to_string_hum ~contents:(Fn.const None))))
  in
  let%bind.Or_error prelude =
    match t.prelude with
    | None -> Ok None
    | Some { prelude; core } ->
      Prelude.parse
        { prelude = File.to_source_file prelude
        ; core = List.map core ~f:File.to_source_file
        }
      |> Result.map ~f:Option.some
      |> Result.map_error ~f:(fun error ->
        diagnostics_error [ Diagnostic.of_source_file_error error ])
  in
  let%bind.Or_error modules =
    List.map t.files ~f:(fun file ->
      Source_file.parse (File.to_source_file file)
      |> Result.map ~f:(fun toplevel -> Driver.Module_group.File toplevel)
      |> Result.map_error ~f:(fun error ->
        diagnostics_error [ Diagnostic.of_source_file_error error ]))
    |> Result.all
  in
  Driver.check_modules
    ~interpreter:Runtime_eval.interpreter
    ~output:ignore
    ?prelude
    modules
  |> Result.map_error ~f:(fun ({ errors; _ } : Typecheck.Failed.t) ->
    diagnostics_error (List.map errors ~f:Diagnostic.of_typecheck_error))
;;

let extra_exprs t driver =
  if t.expect_tests
  then
    List.mapi (Driver.checked driver).program.expect_tests ~f:(fun i test ->
      sprintf "expect_%d" i, test.body)
  else []
;;
