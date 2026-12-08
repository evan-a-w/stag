open! Import
module Jit = Core_ir.Lower.Jit

external dlsym_default : string -> Nativeint.t = "stag_jit_dlsym_default"
external dlopen : string -> string -> Nativeint.t = "stag_jit_dlopen"
external read_cstring : Nativeint.t -> string = "stag_jit_read_cstring"
external read_int : Nativeint.t -> int = "stag_jit_read_int"
external register_seals : string -> unit = "stag_jit_register_seals"

module Entry_key = struct
  module T = struct
    type t =
      { site : int
      ; ast_bytes : string
      ; capture_type_ids : int list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

type t =
  { rt : Runtime_eval.t
  ; jit : Jit.t
  ; mutable broken : bool
  ; entries : Nativeint.t Entry_key.Table.t
  ; mutable refs : Decl_ref.t Nativeint.Map.t
  ; mutable annots : Syntax.Annot.t Nativeint.Map.t
  ; mutable type_vals : Syntax.Type_expr.t Nativeint.Map.t
  }

let static_map items =
  items
  |> List.filter_map ~f:(fun (sid, item) ->
    match dlsym_default (Llvm.Linking.static_symbol sid) with
    | 0n -> None
    | addr -> Some (Nativeint.(addr + 8n), item))
  |> Nativeint.Map.of_alist_reduce ~f:(fun first _ -> first)
;;

let refresh_statics t =
  t.refs <- static_map (Jit.decl_refs t.jit);
  t.annots <- static_map (Jit.annots t.jit);
  t.type_vals <- static_map (Jit.type_vals t.jit)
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
  then (
    let t =
      { rt
      ; jit
      ; broken = false
      ; entries = Entry_key.Table.create ()
      ; refs = Nativeint.Map.empty
      ; annots = Nativeint.Map.empty
      ; type_vals = Nativeint.Map.empty
      }
    in
    refresh_statics t;
    Ok t)
  else
    Or_error.error_s
      [%message
        "The program checked again from its sources lowers differently"
          (host_digest : string option)
          (digest : string)]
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

let compile_unprotected t ~site ~ast_bytes ~captures =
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
  let capture_type_ids =
    List.init (read_int captures) ~f:(fun i ->
      read_int (Nativeint.( + ) captures (Nativeint.of_int ((1 + i) * 8))))
  in
  let key = { Entry_key.site; ast_bytes; capture_type_ids } in
  match Hashtbl.find t.entries key with
  | Some entry -> Ok entry
  | None ->
    let%bind capture_tys =
      List.map capture_type_ids ~f:(fun type_id ->
        match Jit.capture_ty t.jit type_id with
        | None -> Or_error.error_s [%message "Unknown capture" (type_id : int)]
        | Some ty -> Ok ty)
      |> Or_error.all
    in
    let embedded =
      List.mapi capture_tys ~f:(fun i ty ->
        ( Runtime_eval.add_embedded t.rt ~name:(sprintf "stag_capture__%d" i) ~ty
        , ty ))
    in
    let capture_idents = Array.of_list_map embedded ~f:fst in
    let%bind typed =
      let%bind expr =
        Ast_decode.decode
          ~stamps:(Runtime_eval.stamps t.rt)
          ~add_ident_info:(fun ~ident ~info ->
            Runtime_eval.add_ident_info t.rt ~ident ~info)
          ~refs:t.refs
          ~annots:t.annots
          ~type_vals:t.type_vals
          ~vp_path:(Jit.vp_path t.jit)
          ~sealed_ty:(Jit.sealed_ty t.jit)
          ~captures:capture_idents
          ast_bytes
      in
      Runtime_eval.check_run_code
        t.rt
        { Run_code.expr = Decoded expr
        ; captures =
            Captures.of_list
              (List.map embedded ~f:(fun (ident, ty) ->
                 { Captures.Capture.ident; ty; kind = Bound }))
        }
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
       if not (String.is_empty m.seal_delta) then register_seals m.seal_delta;
       Hashtbl.set t.entries ~key ~data:entry;
       refresh_statics t;
       Ok entry
     | Error _ as error ->
       t.broken <- true;
       error)
;;

let compile t ~site ~ast_bytes ~captures =
  Or_error.try_with_join (fun () ->
    compile_unprotected t ~site ~ast_bytes ~captures)
;;
