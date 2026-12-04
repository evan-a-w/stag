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
    ; interfaces : File.t list [@sexp.list]
    }
  [@@deriving sexp]
end

module Module = struct
  type t =
    | File of File.t
    | Group of string * t list
  [@@deriving sexp]
end

module C_calls_library = struct
  type t =
    { module_ : string
    ; library : string
    ; allowed : bool
    }
  [@@deriving sexp]
end

module Harness = struct
  type t =
    | Expect_tests of string list
    | Benches of string list option
  [@@deriving sexp]

  let lower t driver : Core_ir.Lower.Harness.t =
    match t with
    | Expect_tests files ->
      Expect_tests
        (Expect_test_runner.tests ~files:(String.Set.of_list files) driver
         |> List.map ~f:(fun (test : Typed.Expect_test.t) -> test.body))
    | Benches files ->
      let files = Option.map files ~f:String.Set.of_list in
      Bench_server
        (List.concat_map
           (Driver.checked driver).program.benches
           ~f:(fun (bench : Typed.Bench.t) ->
             if not
                  (Option.for_all files ~f:(fun files ->
                     Set.mem files (Loc.file_name bench.name.loc)))
             then []
             else (
               match bench.param with
               | None ->
                 [ { Core_ir.Lower.Harness.Bench_session.param = None
                   ; body = bench.body
                   }
                 ]
               | Some (ident, args) ->
                 List.map args ~f:(fun arg ->
                   { Core_ir.Lower.Harness.Bench_session.param =
                       Some (ident, arg)
                   ; body = bench.body
                   }))))
  ;;
end

type t =
  { prelude : Prelude_sources.t option
  ; modules : Module.t list
  ; compile_time_c_calls : C_calls_library.t list option [@sexp.option]
  ; expect_tests : bool [@sexp.bool]
  ; harness : Harness.t option [@sexp.option]
  }
[@@deriving sexp]

let of_modules ?prelude ?compile_time_c_calls ?(expect_tests = false) modules =
  { prelude =
      Option.map
        prelude
        ~f:(fun ({ prelude; core; interfaces } : Prelude.Sources.t) ->
          { Prelude_sources.prelude = File.of_source_file prelude
          ; core = List.map core ~f:File.of_source_file
          ; interfaces = List.map interfaces ~f:File.of_source_file
          })
  ; modules
  ; compile_time_c_calls
  ; expect_tests
  ; harness = None
  }
;;

let create ?prelude ?expect_tests files =
  of_modules
    ?prelude
    ?expect_tests
    (List.map files ~f:(fun file -> Module.File (File.of_source_file file)))
;;

let with_harness t harness = { t with harness = Some harness }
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
    | Some { prelude; core; interfaces } ->
      Prelude.parse
        { prelude = File.to_source_file prelude
        ; core = List.map core ~f:File.to_source_file
        ; interfaces = List.map interfaces ~f:File.to_source_file
        }
      |> Result.map ~f:Option.some
      |> Result.map_error ~f:(fun error ->
        diagnostics_error [ Diagnostic.of_source_file_error error ])
  in
  (* Each file sealed by its interface, and a group by the interface of its name
     without an implementation, as [Stag_build.Pipeline.parse_library]. *)
  let rec parse ?library (modules : Module.t list) =
    let files =
      List.filter_map modules ~f:(function
        | File file -> Some (File.to_source_file file)
        | Group _ -> None)
    in
    let parsed = Source_file.parse_all_recovering files in
    let interface, orphans =
      List.partition_tf parsed.orphans ~f:(fun (file, _) ->
        Option.exists library ~f:(fun library ->
          match Source_file.module_name file.path with
          | Ok name -> String.equal name library
          | Error _ -> false))
    in
    let errors =
      parsed.errors @ List.map orphans ~f:Source_file.no_implementation
    in
    let%bind.Or_error () =
      if List.is_empty errors
      then Ok ()
      else
        Error
          (diagnostics_error
             (List.map errors ~f:Diagnostic.of_source_file_error))
    in
    let files = ref (List.filter_opt parsed.modules) in
    let%map.Or_error members =
      List.filter_map modules ~f:(function
        | File file when Source_file.is_interface file.path -> None
        | File _ ->
          (match !files with
           | toplevel :: rest ->
             files := rest;
             Some (Ok (Driver.Module_group.File toplevel))
           | [] -> None)
        | Group (name, members) ->
          Some
            (let%map.Or_error interface, members =
               parse ~library:name members
             in
             Driver.Module_group.Group
               (Located.create ~loc:Loc.none name, interface, members)))
      |> Or_error.all
    in
    ( List.hd interface
      |> Option.map ~f:(fun ((file : Source_file.t), interface) ->
        Interface.module_type interface ~file:file.path)
    , members )
  in
  let%bind.Or_error (_ : Syntax.Module_type.t option), modules =
    parse t.modules
  in
  let compile_time_c_calls =
    Option.map t.compile_time_c_calls ~f:(fun libraries ->
      List.map
        libraries
        ~f:(fun { C_calls_library.module_; library; allowed } ->
          module_, { Compile_time_c_calls.Library.name = library; allowed })
      |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
      |> Compile_time_c_calls.of_libraries)
  in
  Driver.check_modules
    ~interpreter:Runtime_eval.interpreter
    ?compile_time_c_calls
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

let harness t driver =
  Option.map t.harness ~f:(fun harness -> Harness.lower harness driver)
;;
