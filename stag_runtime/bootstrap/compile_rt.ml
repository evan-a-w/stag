open Core
module Source_file = Stag_syntax.Source_file
module Driver = Stag_driver.Driver
module Diagnostic = Stag_driver.Diagnostic
module Runtime_eval = Stag_runtime_eval
module Core_ir = Stag_core_ir
module Llvm = Stag_llvm

let usage () =
  eprintf "usage: compile_rt [-o OUTPUT.o] [--emit-llvm PATH] FILE.stag ...\n%!";
  exit 2
;;

let parse_args argv =
  let output = ref None in
  let emit_llvm = ref None in
  let inputs = ref [] in
  let n = Array.length argv in
  let rec loop i =
    if i >= n
    then ()
    else (
      match argv.(i) with
      | "-o" when i + 1 < n ->
        output := Some argv.(i + 1);
        loop (i + 2)
      | "--emit-llvm" when i + 1 < n ->
        emit_llvm := Some argv.(i + 1);
        loop (i + 2)
      | arg when String.is_prefix arg ~prefix:"-" -> usage ()
      | path ->
        inputs := path :: !inputs;
        loop (i + 1))
  in
  loop 1;
  match !output, List.rev !inputs with
  | Some out, (_ :: _ as files) -> out, !emit_llvm, files
  | _ -> usage ()
;;

let () =
  let output, emit_llvm, paths = parse_args (Sys.get_argv ()) in
  let files =
    List.map paths ~f:(fun path ->
      { Source_file.path; contents = In_channel.read_all path })
  in
  let contents path =
    List.find_map files ~f:(fun (f : Source_file.t) ->
      Option.some_if (String.equal f.path path) f.contents)
  in
  let driver =
    match Driver.check_files ~interpreter:Runtime_eval.interpreter files with
    | Ok d -> d
    | Error errors ->
      let diags = List.map errors ~f:Diagnostic.of_driver_error in
      eprintf "%s%!" (Diagnostic.list_to_string_hum ~contents diags);
      exit 1
  in
  let checked = Driver.checked driver in
  if not (List.is_empty checked.warnings)
  then (
    let diags =
      List.map checked.warnings ~f:(Diagnostic.of_typecheck_error ~warning:true)
    in
    eprintf "%s%!" (Diagnostic.list_to_string_hum ~contents diags);
    eprintf "compile_rt: failing due to Stag compiler warnings\n%!";
    exit 1);
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let program =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~freestanding:true
          ~toplevels:(Driver.eval_order driver)
          ())
    |> Or_error.ok_exn
  in
  Or_error.ok_exn (Core_ir.Verify.check_freestanding program);
  Or_error.ok_exn
    (Llvm.Compile.compile_to_object
       ~opt_level:Llvm.Opt_level.O2
       ~freestanding:true
       ?emit_llvm
       program
       ~output)
;;
