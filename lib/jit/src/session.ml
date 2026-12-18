open! Import
module Jit = Core_ir.Lower.Jit

external dlsym_default : string -> Nativeint.t = "stag_jit_dlsym_default"
external dlopen : string -> global:bool -> Nativeint.t = "stag_jit_dlopen"
external dlsym : Nativeint.t -> string -> Nativeint.t = "stag_jit_dlsym"
external dlclose : Nativeint.t -> unit = "stag_jit_dlclose"
external call_void : Nativeint.t -> unit = "stag_jit_call_void"

module Owner = struct
  (** A [stag_jit_owner_t]. *)
  type t = Nativeint.t

  external create : cell:Nativeint.t -> t = "stag_jit_owner_create"
  external is_held : t -> bool = "stag_jit_owner_is_held"
  external free : t -> unit = "stag_jit_owner_free"
end

external read_cstring : Nativeint.t -> string = "stag_jit_read_cstring"
external read_int : Nativeint.t -> int = "stag_jit_read_int"
external register_seals : string -> unit = "stag_jit_register_seals"

module Entry_key = struct
  module T = struct
    type t =
      { site : int
      ; ast_bytes : string
      ; refs : Nativeint.t list
      (** The addresses of the statics [ast_bytes] refers to by index. *)
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* A compilation whose run object is loaded. *)
module Loaded = struct
  type t =
    { run : Jit.Run.t
    ; run_object : Nativeint.t
    ; entry : Nativeint.t
    ; owner : Owner.t
    ; mutable last_used : int
    }
end

type t =
  { rt : Runtime_eval.t
  ; jit : Jit.t
  ; mutable broken : bool
  ; entries : Loaded.t Entry_key.Table.t
  ; static_bufs : Jit.Static_bufs.t Entry_key.Table.t
  (** Of each compilation that has static buffers, also once unloaded: they live
      as long as the program. *)
  ; mutable clock : int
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
      ; static_bufs = Entry_key.Table.create ()
      ; clock = 0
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

let with_object_file m ~object_ ~f =
  let dir = Filename_unix.temp_dir "stag_jit" "" in
  let path = dir ^/ "module.so" in
  Exn.protect
    ~finally:(fun () ->
      (try Sys_unix.remove path with
       | Sys_error _ -> ());
      try Core_unix.rmdir dir with
      | Core_unix.Unix_error _ -> ())
    ~f:(fun () ->
      let%bind.Or_error () =
        Llvm.Compile.compile_jit_object m ~object_ ~output:path
      in
      Or_error.try_with (fun () -> f path))
;;

(* Loads [m]'s program object for good, then its run object; returns the run
   object's handle. *)
let load (m : Jit.Module.t) =
  let%bind.Or_error () =
    match m.program_object with
    | None -> Ok ()
    | Some (_ : Jit.Object.t) ->
      with_object_file m ~object_:`Program ~f:(fun path ->
        let handle = dlopen path ~global:true in
        call_void (dlsym handle (Llvm.Linking.program_init_symbol m)))
  in
  with_object_file m ~object_:`Run ~f:(fun path -> dlopen path ~global:false)
;;

(* At most this many compilations are kept loaded once nothing they made is
   reachable, to run again without compiling; the least recently used beyond it
   are unloaded. *)
let max_unheld = 16
let debug = Option.is_some (Sys.getenv "STAG_JIT_DEBUG")

module Lifecycle = struct
  type t =
    | Loaded of
        { site : int
        ; module_id : int
        }
    | Finalized of int
    | Unloaded of int
  [@@deriving sexp]

  let env_var = "STAG_JIT_LIFECYCLE"
  let path = Sys.getenv env_var

  let emit event =
    Option.iter path ~f:(fun path ->
      (* A failed trace write must not interrupt fini -> dlclose -> free. *)
      try
        Out_channel.with_file ~append:true path ~f:(fun out ->
          Out_channel.output_line out (Sexp.to_string_mach (sexp_of_t event)))
      with
      | Sys_error message -> eprintf "stag_jit: %s: %s\n%!" env_var message)
  ;;
end

(* The run binds each plain capture from the box the code was built with: the
   run must lay it out as that box is. *)
let captures_boxed_as_built
  (captures : Run_code.Decoded.Capture.t list)
  (unit_ : Runtime_eval.Compiled.Expr_unit.t)
  =
  let plain =
    List.filter_map captures ~f:(fun { ident; kind; _ } ->
      match kind with
      | Plain { box; _ } -> Some (ident, box)
      | Poly _ -> None)
  in
  match List.zip plain (Array.to_list unit_.bindings) with
  | Unequal_lengths ->
    Or_error.error_s [%message "Stag.Code.run: a capture the run doesn't bind"]
  | Ok pairs ->
    List.map pairs ~f:(fun ((ident, box), (bound, slot)) ->
      let laid_out : Run_code.Capture_box.t =
        { bytes = Layout.bytes slot.layout
        ; ptr_bitmap = Bitmap.to_words (Layout.ptr_bitmap slot.layout)
        }
      in
      if not (Typed.Ident.equal ident bound)
      then
        Or_error.error_s
          [%message
            "Stag.Code.run: captures bound out of order"
              (ident : Typed.Ident.t)
              (bound : Typed.Ident.t)]
      else if not (Run_code.Capture_box.equal box laid_out)
      then
        Or_error.error_s
          [%message
            "Stag.Code.run: the code boxes a capture other than the run lays \
             it out"
              (ident : Typed.Ident.t)
              (box : Run_code.Capture_box.t)
              (laid_out : Run_code.Capture_box.t)]
      else Ok ())
    |> Or_error.all_unit
;;

let resolve_poly_captures t (captures : Run_code.Decoded.Capture.t list) =
  let open Or_error.Let_syntax in
  let cap_array = Array.of_list captures in
  let fresh_id = Runtime_eval.Lower.fresh_type_id (Runtime_eval.lower t.rt) in
  let%map poly_map, poly_bindings_rev =
    List.fold_result
      captures
      ~init:(Int.Map.empty, [])
      ~f:(fun (poly_map, bindings) { ident; direct = _; kind } ->
        match kind with
        | Plain _ -> Ok (poly_map, bindings)
        | Poly { poly_id; sub_captures } ->
          let%bind poly =
            match Jit.poly_capture t.jit poly_id with
            | Some poly -> Ok poly
            | None ->
              Or_error.error_s
                [%message
                  "Stag.Code.run: unknown polymorphic capture" (poly_id : int)]
          in
          let%map sub_pairs =
            match List.zip poly.sub_idents sub_captures with
            | Ok pairs ->
              Ok
                (List.map pairs ~f:(fun (orig_ident, idx) ->
                   orig_ident, cap_array.(idx).ident))
            | Unequal_lengths ->
              Or_error.error_s
                [%message
                  "Stag.Code.run: polymorphic capture sub-capture count \
                   mismatch"
                    (poly_id : int)
                    ~expected:(List.length poly.sub_idents : int)
                    ~got:(List.length sub_captures : int)]
          in
          let poly_map =
            if Map.mem poly_map poly_id
            then poly_map
            else (
              let ty =
                Runtime_eval.Mono_type.Subst.instantiate
                  poly.parent_subst
                  ~fresh_id
                  poly.scheme
              in
              let modes : Captures.Modes.t =
                { binding = poly.mode
                ; fixed =
                    Mode_instance.fixed
                      (Runtime_eval.Mono_type.Subst.modes poly.parent_subst)
                      ty
                      ~polymorphic:true
                ; bounds =
                    Mode_instance.bounds_fixed
                      (Runtime_eval.Mono_type.Subst.modes poly.parent_subst)
                      ty
                }
              in
              Map.set poly_map ~key:poly_id ~data:(ty, modes))
          in
          let binding : Runtime_eval.Lower.Poly_binding.t =
            { ident
            ; kind = poly.kind
            ; scheme = poly.scheme
            ; mode = poly.mode
            ; owner = poly.owner
            ; viewpoint = poly.viewpoint
            ; parent_subst = poly.parent_subst
            ; parent_default_poly = poly.parent_default_poly
            ; sub_captures = sub_pairs
            }
          in
          poly_map, binding :: bindings)
  in
  poly_map, List.rev poly_bindings_rev
;;

(* The entry stays until the object is gone, so a failure leaves it (and the
   session, broken) describing what is loaded. *)
let unload t key (loaded : Loaded.t) =
  let m = Jit.Run.module_ loaded.run in
  (try
     call_void (dlsym loaded.run_object (Llvm.Linking.run_fini_symbol m));
     Lifecycle.emit (Finalized m.id);
     dlclose loaded.run_object;
     Lifecycle.emit (Unloaded m.id);
     Hashtbl.remove t.entries key;
     Owner.free loaded.owner;
     Jit.free t.jit loaded.run
   with
   | exn ->
     t.broken <- true;
     raise exn);
  if debug
  then
    eprintf "stag_jit: unloading the code of run site %d\n%!" key.Entry_key.site
;;

let unload_unheld t =
  let unheld =
    Hashtbl.to_alist t.entries
    |> List.filter ~f:(fun (_, (loaded : Loaded.t)) ->
      not (Owner.is_held loaded.owner))
  in
  List.sort unheld ~compare:(fun (_, (a : Loaded.t)) (_, b) ->
    Int.compare b.last_used a.last_used)
  |> (fun l -> List.drop l max_unheld)
  |> List.iter ~f:(fun (key, loaded) -> unload t key loaded)
;;

let use t (loaded : Loaded.t) =
  t.clock <- t.clock + 1;
  loaded.last_used <- t.clock;
  loaded.entry, loaded.owner
;;

let compile_unprotected t ~site ~ast_bytes ~captures =
  let open Or_error.Let_syntax in
  let%bind () =
    if t.broken || Jit.is_broken t.jit
    then Or_error.error_string "an earlier compilation failed midway"
    else Ok ()
  in
  let%bind ty =
    match Jit.run_site_ty t.jit site with
    | Some ty -> Ok ty
    | None -> Or_error.error_s [%message "Unknown run site" (site : int)]
  in
  let refs =
    List.init (read_int captures) ~f:(fun i ->
      Nativeint.of_int
        (read_int (Nativeint.( + ) captures (Nativeint.of_int ((1 + i) * 8)))))
  in
  let key = { Entry_key.site; ast_bytes; refs } in
  match Hashtbl.find t.entries key with
  | Some loaded -> Ok (use t loaded)
  | None ->
    unload_unheld t;
    let type_table_entries = Jit.type_table_entries t.jit in
    let owner = Typed.Ident.Owner.create () in
    let%bind code =
      let refs = Array.of_list refs in
      let static map index =
        if index < Array.length refs then Map.find map refs.(index) else None
      in
      Code_wire.Reader.read
        ~statics:
          { decl_ref = static t.refs
          ; annot = static t.annots
          ; type_expr = static t.type_vals
          ; viewpoint = Jit.vp_path t.jit
          ; sealed_ty = Jit.sealed_ty t.jit
          }
        ~stamps:(Runtime_eval.stamps t.rt)
        ~owner
        ast_bytes
    in
    let%bind poly_captures, poly_bindings =
      resolve_poly_captures t code.captures
    in
    let%bind typed =
      Runtime_eval.check_run_code
        t.rt
        { Run_code.expr = Decoded { code; poly_captures }; owner }
        ~ty
        ~level:0
    in
    let static_bufs =
      match Hashtbl.find t.static_bufs key with
      | Some static_bufs -> static_bufs
      | None -> Jit.Static_bufs.create ()
    in
    let load_run (m : Jit.Module.t) =
      if debug
      then
        eprintf
          "stag_jit: compiling the code of run site %d (%d items emitted) (%d \
           loaded)\n\
           %!"
          site
          (Map.length m.run_object.program.functions
           + Map.length m.run_object.program.globals
           + Map.length m.run_object.program.statics)
          (Hashtbl.length t.entries + 1);
      if debug
      then (
        let statics, exn_names =
          match m.program_object with
          | None -> 0, 0
          | Some o -> Set.length o.statics, Array.length o.exn_names
        in
        eprintf
          "stag_jit: the program gained %d statics, %d exception names and %d \
           type table entries\n\
           %!"
          statics
          exn_names
          (Jit.type_table_entries t.jit - type_table_entries));
      let%bind run_object = load m in
      (* Entry has not run, so there are no run globals to unregister. *)
      try
        let entry = dlsym run_object (Llvm.Linking.entry_symbol m) in
        let cell = dlsym run_object (Llvm.Linking.owner_cell_symbol m) in
        if not (String.is_empty m.seal_delta) then register_seals m.seal_delta;
        refresh_statics t;
        Ok (run_object, entry, Owner.create ~cell)
      with
      | exn ->
        dlclose run_object;
        raise exn
    in
    (match
       Jit.add
         t.jit
         typed
         ~bindings:
           (List.filter_map code.captures ~f:(fun { ident; kind; _ } ->
              match kind with
              | Plain _ -> Some (ident, (ok_exn (Typed.Ident.info ident)).ty)
              | Poly _ -> None))
         ~poly_bindings
         ~level:1
         ~check:(captures_boxed_as_built code.captures)
         ~num_refs:(List.length refs)
         ~static_bufs
         ~load:load_run
     with
     | Ok (run, (run_object, entry, owner)) ->
       let loaded = { Loaded.run; run_object; entry; owner; last_used = 0 } in
       (try
          if not (Jit.Static_bufs.is_empty static_bufs)
          then Hashtbl.set t.static_bufs ~key ~data:static_bufs;
          Hashtbl.set t.entries ~key ~data:loaded;
          Lifecycle.emit (Loaded { site; module_id = (Jit.Run.module_ run).id });
          Ok (use t loaded)
        with
        | exn ->
          Hashtbl.remove t.entries key;
          (try
             dlclose run_object;
             Owner.free owner;
             Jit.free t.jit run
           with
           | _ -> t.broken <- true);
          raise exn)
     | Error _ as error -> error)
;;

let compile t ~site ~ast_bytes ~captures =
  Or_error.try_with_join (fun () ->
    compile_unprotected t ~site ~ast_bytes ~captures)
;;
