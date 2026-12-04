open! Import
module Jit = Core_ir.Lower.Jit

external dlsym_default : string -> Nativeint.t = "stag_jit_dlsym_default"
external dlopen : string -> string -> Nativeint.t = "stag_jit_dlopen"
external read_cstring : Nativeint.t -> string = "stag_jit_read_cstring"
external read_int : Nativeint.t -> int = "stag_jit_read_int"

type t =
  { rt : Runtime_eval.t
  ; jit : Jit.t
  ; mutable broken : bool
  ; entries : Nativeint.t String.Table.t
  ; mutable refs : Stag_syntax.Decl_ref.t Nativeint.Map.t
  }

let static_refs jit =
  Jit.decl_refs jit
  |> List.filter_map ~f:(fun (sid, decl_ref) ->
    match dlsym_default (Llvm.Linking.static_symbol sid) with
    | 0n -> None
    | addr -> Some (Nativeint.(addr + 8n), decl_ref))
  |> Nativeint.Map.of_alist_reduce ~f:(fun first _ -> first)
;;

let create ~program ~lib =
  let%bind.Or_error source =
    Or_error.try_with (fun () -> Program_source.of_string program)
  in
  let%bind.Or_error driver = Program_source.check source in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  let%bind.Or_error jit =
    Jit.create
      (Runtime_eval.lower rt)
      ~state:(Runtime_eval.runtime_state rt)
      ~toplevels:(Driver.eval_order driver)
      ~extra_exprs:(Program_source.extra_exprs source driver)
      ?harness:(Program_source.harness source driver)
      { program; lib }
  in
  let host_digest =
    match dlsym_default Llvm.Linking.digest_symbol with
    | 0n -> None
    | addr -> Some (read_cstring addr)
  in
  let digest = Llvm.Linking.program_digest (Jit.program jit) in
  if Option.equal String.equal host_digest (Some digest)
  then
    Ok
      { rt
      ; jit
      ; broken = false
      ; entries = String.Table.create ()
      ; refs = static_refs jit
      }
  else
    Or_error.error_s
      [%message
        "The program checked again from its sources lowers differently"
          (host_digest : string option)
          (digest : string)]
;;

let expr_ty = Type.TCon (Prelude_path.canonical "Stag.Expr.t", [])

let decode t ~expr_s ~expr_p =
  let refs = t.refs in
  let lower = Runtime_eval.lower t.rt in
  let runtime_types = Runtime_eval.Lower.runtime_types lower in
  Syntax_decode.decode
    ~decl_ref:(fun addr ->
      Map.find refs (Type_layout_util.addr_to_nativeint addr))
    ~state:(Runtime_eval.runtime_state t.rt)
    ~runtime_types
    ~format_value:(fun ~ty:_ ~layout:_ ~src_s:_ ~src_p:_ -> "a value")
    ~loc:Loc.none
    Expr
    ~ty:expr_ty
    ~layout:(Type_layout_util.layout_of_ty_exn runtime_types expr_ty)
    ~src_s:(Type_layout_util.addr_of_nativeint expr_s)
    ~src_p:(Type_layout_util.addr_of_nativeint expr_p)
;;

let load (m : Jit.Module.t) =
  let dir = Filename_unix.temp_dir "stag_jit" "" in
  let path = dir ^/ "module.so" in
  Exn.protect
    ~finally:(fun () ->
      (try Sys_unix.remove path with
       | Sys_error _ -> ());
      try Core_unix.rmdir dir with
      | Core_unix.Unix_error _ -> ())
    ~f:(fun () ->
      let%bind.Or_error () = Llvm.Compile.compile_jit_module m ~output:path in
      Or_error.try_with (fun () -> dlopen path (Llvm.Linking.entry_symbol m)))
;;

let debug = Option.is_some (Sys.getenv "STAG_JIT_DEBUG")

let compile_unprotected t ~site ~expr_s ~expr_p ~captures =
  let open Or_error.Let_syntax in
  let%bind () =
    if t.broken
    then Or_error.error_string "an earlier compilation failed midway"
    else Ok ()
  in
  let%bind ty =
    match Jit.run_site_ty t.jit site with
    | Some ty -> Ok ty
    | None -> Or_error.error_s [%message "Unknown run site" (site : int)]
  in
  let%bind expr = decode t ~expr_s ~expr_p in
  let capture_type_ids =
    List.init (read_int captures) ~f:(fun i ->
      read_int (Nativeint.( + ) captures (Nativeint.of_int ((1 + i) * 8))))
  in
  let key =
    [%sexp (site : int), (expr : Syntax.Expr.t), (capture_type_ids : int list)]
    |> Sexp.to_string
    |> Md5.digest_string
    |> Md5.to_binary
  in
  match Hashtbl.find t.entries key with
  | Some entry -> Ok entry
  | None ->
    let%bind embedded =
      List.mapi capture_type_ids ~f:(fun i type_id ->
        match Jit.capture_ty t.jit type_id with
        | None -> Or_error.error_s [%message "Unknown capture" (type_id : int)]
        | Some ty ->
          Ok
            ( Runtime_eval.add_embedded
                t.rt
                ~name:(sprintf "stag_capture__%d" i)
                ~ty
            , ty ))
      |> Or_error.all
    in
    let%bind typed =
      Runtime_eval.check_run_code
        t.rt
        { expr = Syntax expr; embedded }
        ~ty
        ~level:0
    in
    let%bind unit_ =
      Runtime_eval.Lower.compile_expr
        (Runtime_eval.lower t.rt)
        ~bindings:embedded
        ~level:1
        typed
    in
    let%bind m =
      match Or_error.try_with_join (fun () -> Jit.add t.jit unit_) with
      | Ok m -> Ok m
      | Error _ as error ->
        t.broken <- true;
        error
    in
    if debug then eprintf "stag_jit: compiling the code of run site %d\n%!" site;
    (match load m with
     | Ok entry ->
       Hashtbl.set t.entries ~key ~data:entry;
       t.refs <- static_refs t.jit;
       Ok entry
     | Error _ as error ->
       t.broken <- true;
       error)
;;

let compile t ~site ~expr_s ~expr_p ~captures =
  Or_error.try_with_join (fun () ->
    compile_unprotected t ~site ~expr_s ~expr_p ~captures)
;;
