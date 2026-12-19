open! Import

(* Wrapper interpreter that delegates compile-time evaluation to [Treewalk]
   while feeding [add_type_decl] and [add_scc] into a [Lower.t]. *)
module Lowering_interpreter = struct
  module Value = Treewalk.Value

  type t =
    { inner : Treewalk.t
    ; lower : Lower.t
    }

  let type_id : t Type_equal.Id.t =
    Type_equal.Id.create ~name:"Lowering_interpreter" sexp_of_opaque
  ;;

  let create ~stamps () =
    { inner = Treewalk.create ~stamps (); lower = Lower.create ~stamps () }
  ;;

  let set_output t output = Treewalk.set_output t.inner output
  let set_argv t argv = Treewalk.set_argv t.inner argv
  let with_input t input ~f = Treewalk.with_input t.inner input ~f
  let with_output t output ~f = Treewalk.with_output t.inner output ~f
  let set_limits t limits = Treewalk.set_limits t.inner limits
  let set_check_code t = Treewalk.set_check_code t.inner

  let set_viewpoint_seal t seal =
    Lower.set_viewpoint_seal t.lower seal;
    Treewalk.set_viewpoint_seal t.inner seal
  ;;

  let set_fresh_type_id t fresh_id =
    Lower.set_fresh_type_id t.lower fresh_id;
    Treewalk.set_fresh_type_id t.inner fresh_id
  ;;

  let set_frames t frames =
    Lower.set_frames t.lower frames;
    Treewalk.set_frames t.inner frames
  ;;

  let add_type_decl t ~name ~decl =
    Lower.add_type_decl t.lower ~name ~decl;
    Treewalk.add_type_decl t.inner ~name ~decl
  ;;

  let add_scc t scc ~allocations =
    Lower.add_scc t.lower scc ~allocations;
    Treewalk.add_scc t.inner scc ~allocations
  ;;

  let splice t ~code ~owner ~level ~viewpoint ~entry ~reflect =
    Treewalk.splice t.inner ~code ~owner ~level ~viewpoint ~entry ~reflect
  ;;

  let run t ?viewpoint expr ~level ~reflect =
    Treewalk.run t.inner ?viewpoint expr ~level ~reflect
  ;;

  let apply_syntax t ?viewpoint fn ~input_kind ~input ~output_kind ~loc ~reflect
    =
    Treewalk.apply_syntax
      t.inner
      ?viewpoint
      fn
      ~input_kind
      ~input
      ~output_kind
      ~loc
      ~reflect
  ;;

  let run_expect_test t test ~on_expect =
    Treewalk.run_expect_test t.inner test ~on_expect
  ;;

  let eval_expr ?bindings t expr = Treewalk.eval_expr ?bindings t.inner expr
  let eval_toplevel t ~ident = Treewalk.eval_toplevel t.inner ~ident
  let find t ~ident = Treewalk.find t.inner ~ident
end

let lowering_interpreter = (module Lowering_interpreter : Interpreter_intf.S)

let check_and_lower source =
  let program =
    match Parser.program ~file:"t.stag" source with
    | Ok p -> p
    | Error error -> raise_s [%message "Parse failed" (error : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:lowering_interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message "Typecheck failed" (failed.errors : Typecheck_error.t list)]
  in
  let state =
    Interpreter.state (Driver.interpreter driver) Lowering_interpreter.type_id
    |> Option.value_exn
  in
  let checked = Driver.checked driver in
  let find_top name =
    List.find_map_exn checked.program.sccs ~f:(fun scc ->
      List.find_map scc.members ~f:(fun top ->
        Option.some_if
          (Canonical_name.equal
             (Typed.Toplevel_ident.name top.ident)
             (Canonical_name.toplevel name))
          top.ident))
  in
  state.lower, find_top, checked
;;

(* Compact, deterministic sexp rendering for [Compiled] structures so expect
   tests stay readable while exposing every layout offset, discriminant, write
   plan, placement, capture, and tail flag. *)
module Pretty = struct
  let layout_size (l : Layout.t) =
    [%sexp { bytes : int = Layout.bytes l; ptrdata : int = Layout.ptrdata l }]
  ;;

  let slot ({ Slot.offset; layout } : Slot.t) =
    Sexp.List
      [ Atom "slot"
      ; Atom (sprintf "@%d+%d" offset (Layout.bytes layout))
      ; Atom (sprintf "pd%d" (Layout.ptrdata layout))
      ]
  ;;

  let place ({ Layout.Place.offset; layout } : Layout.Place.t) =
    Sexp.List
      [ Atom "place"
      ; Atom (sprintf "@%d+%d" offset (Layout.bytes layout))
      ; Atom (sprintf "pd%d" (Layout.ptrdata layout))
      ]
  ;;

  let capture_src : Compiled.Capture_src.t -> Sexp.t = function
    | Local s -> List [ Atom "Local"; slot s ]
    | Outer_capture p -> List [ Atom "Outer_capture"; place p ]
    | Self_closure -> Atom "Self_closure"
  ;;

  let capture ({ Compiled.Capture.src; dst } : Compiled.Capture.t) =
    [%sexp { src : Sexp.t = capture_src src; dst : Sexp.t = place dst }]
  ;;

  let rec quote_capture
    ({ Compiled.Quote_capture.ident; kind } : Compiled.Quote_capture.t)
    =
    let kind_sexp =
      match kind with
      | Value { src; is_cell; ty; capture_ty = _ } ->
        [%sexp
          Value
            { src : Sexp.t = capture_src src
            ; is_cell : bool
            ; ty : Mono_type.Mono_ty.t
            }]
      | Fn { fn_id; ty; capture_ty = _ } ->
        [%sexp Fn { fn_id : Compiled.Fn_id.t; ty : Mono_type.Mono_ty.t }]
      | Generic_fn
          { params
          ; body = _
          ; partials = _
          ; made = _
          ; scheme
          ; captures
          ; parent_subst = _
          ; parent_default_poly = _
          } ->
        [%sexp
          Generic_fn
            { params : Value_name.t list = List.map params ~f:(fun p -> p.name)
            ; scheme : Mono_type.Mono_ty.t
            ; captures : Sexp.t array = Array.map captures ~f:quote_capture
            }]
      | Generic_value
          { body = _
          ; scheme
          ; captures
          ; parent_subst = _
          ; parent_default_poly = _
          } ->
        [%sexp
          Generic_value
            { scheme : Mono_type.Mono_ty.t
            ; captures : Sexp.t array = Array.map captures ~f:quote_capture
            }]
      | Persistent_value { persistent_ident; global = _; capture_ty = _ } ->
        [%sexp Persistent_value (persistent_ident.name : Value_name.t)]
    in
    [%sexp { name : Value_name.t = ident.name; kind : Sexp.t = kind_sexp }]
  ;;

  let rec pattern : Compiled.Pattern.t -> Sexp.t = function
    | Any -> Atom "Any"
    | Never -> Atom "Never"
    | Bind s -> List [ Atom "Bind"; slot s ]
    | Bind_variant_narrow { slot = s; src_discriminant; cases } ->
      [%sexp
        Bind_variant_narrow
          { slot : Sexp.t = slot s
          ; src_discriminant : Layout.Discriminant.t
          ; cases : Sexp.t array =
              Array.map
                cases
                ~f:
                  (fun
                    { Compiled.Pattern.Variant_remap.src_case
                    ; src_payload
                    ; dst_write_plan
                    ; dst_payload
                    }
                  ->
                  [%sexp
                    { src_case : int
                    ; src_payload : Sexp.t = place src_payload
                    ; dst_write_plan : Layout.Write_plan.t option
                    ; dst_payload : Sexp.t = place dst_payload
                    }])
          }]
    | Lit l -> [%sexp Lit (l : Syntax.Lit.t)]
    | Tuple ps ->
      List
        (Atom "Tuple"
         :: Array.to_list
              (Array.map ps ~f:(fun (p, pat) ->
                 Sexp.List [ place p; pattern pat ])))
    | Array { elem_layout; items; open_ } ->
      [%sexp
        Array
          { elem : Sexp.t = layout_size elem_layout
          ; open_ : bool
          ; items : Sexp.t array = Array.map items ~f:pattern
          }]
    | Deref { content_layout; inner } ->
      [%sexp
        Deref
          { content : Sexp.t = layout_size content_layout
          ; inner : Sexp.t = pattern inner
          }]
    | Construct { discriminant; case; args } ->
      [%sexp
        Construct
          { case : int
          ; discriminant : Layout.Discriminant.t
          ; args : Sexp.t array =
              Array.map args ~f:(fun (p, pat) ->
                Sexp.List [ place p; pattern pat ])
          }]
    | Construct_exn { name; payload_layout; args } ->
      [%sexp
        Construct_exn
          { name : Canonical_name.t
          ; payload : Sexp.t = layout_size payload_layout
          ; args : Sexp.t array =
              Array.map args ~f:(fun (p, pat) ->
                Sexp.List [ place p; pattern pat ])
          }]
    | Dynamic_exception { tag; payload_layout; args } ->
      let tag_sexp =
        match tag with
        | Local r -> [%sexp Local (r : Compiled.Pkg_ref.t)]
        | Package_slot { pkg; place = slot_place } ->
          [%sexp
            Package_slot
              { pkg : Compiled.Pkg_ref.t; place : Sexp.t = place slot_place }]
      in
      [%sexp
        Dynamic_exception
          { tag : Sexp.t = tag_sexp
          ; payload : Sexp.t = layout_size payload_layout
          ; args : Sexp.t array =
              Array.map args ~f:(fun (p, pat) ->
                Sexp.List [ place p; pattern pat ])
          }]
    | Record fs ->
      List
        (Atom "Record"
         :: Array.to_list
              (Array.map fs ~f:(fun (p, pat) ->
                 Sexp.List [ place p; pattern pat ])))
    | Poly_record_rest { fields; rest_slot; rest_copy } ->
      [%sexp
        Poly_record_rest
          { fields : Sexp.t array =
              Array.map fields ~f:(fun (p, pat) ->
                Sexp.List [ place p; pattern pat ])
          ; rest_slot : Sexp.t = slot rest_slot
          ; rest_copy : Sexp.t array =
              Array.map rest_copy ~f:(fun (src, dst) ->
                Sexp.List [ place src; Atom "->"; place dst ])
          }]
    | Or (l, r) -> List [ Atom "Or"; pattern l; pattern r ]
    | Error _ -> Atom "Error"
  ;;

  let rec expr : Compiled.Expr.t -> Sexp.t = function
    | Lit l -> [%sexp Lit (l : Syntax.Lit.t)]
    | Local s -> List [ Atom "Local"; slot s ]
    | Capture p -> List [ Atom "Capture"; place p ]
    | Self_closure -> Atom "Self_closure"
    | Global { id; loc = _ } -> [%sexp Global (id : Compiled.Global_id.t)]
    | Free_var { name; loc = _ } -> [%sexp Free_var (name : string)]
    | Make_closure { fn; placement; env_layout; captures } ->
      [%sexp
        Make_closure
          { fn : Compiled.Fn_id.t
          ; placement : Compiled.Placement.t
          ; env : Sexp.t = layout_size env_layout
          ; captures : Sexp.t array = Array.map captures ~f:capture
          }]
    | Call_direct { fn; args; arg_slots; tail; loc = _ } ->
      [%sexp
        Call_direct
          { fn : Compiled.Fn_id.t
          ; tail : bool
          ; arg_slots : Sexp.t array = Array.map arg_slots ~f:slot
          ; args : Sexp.t array = Array.map args ~f:expr
          }]
    | Call_indirect { fn; fn_slot; arg; arg_slot; tail; loc = _ } ->
      [%sexp
        Call_indirect
          { fn_slot : Sexp.t = slot fn_slot
          ; fn : Sexp.t = expr fn
          ; arg_slot : Sexp.t = slot arg_slot
          ; arg : Sexp.t = expr arg
          ; tail : bool
          }]
    | Prim_op { op; args; arg_slots; loc = _ } ->
      [%sexp
        Prim_op
          { op : Compiled.Prim_op.t
          ; arg_slots : Sexp.t array = Array.map arg_slots ~f:slot
          ; args : Sexp.t array = Array.map args ~f:expr
          }]
    | Prim_call { prim; args; arg_slots = _; loc = _ } ->
      [%sexp
        Prim_call
          { prim : Prim.t; args : Sexp.t array = Array.map args ~f:expr }]
    | Prim_partial { prim; args; arg_slots = _; placement; loc = _ } ->
      [%sexp
        Prim_partial
          { prim : Prim.t
          ; placement : Compiled.Placement.t
          ; args : Sexp.t array = Array.map args ~f:expr
          }]
    | Prim_val { prim; placement } ->
      [%sexp Prim_val { prim : Prim.t; placement : Compiled.Placement.t }]
    | Ptr_make
        { value; value_slot = _; content_layout; content_ty = _; placement } ->
      [%sexp
        Ptr_make
          { placement : Compiled.Placement.t
          ; content : Sexp.t = layout_size content_layout
          ; value : Sexp.t = expr value
          }]
    | Box_make
        { value; value_slot = _; content_layout; content_ty = _; placement } ->
      [%sexp
        Box_make
          { placement : Compiled.Placement.t
          ; content : Sexp.t = layout_size content_layout
          ; value : Sexp.t = expr value
          }]
    | Intrinsic_call
        { intrinsic
        ; args
        ; arg_slots = _
        ; intrinsic_info = _
        ; placement = _
        ; loc = _
        } ->
      (match args with
       | [| arg |] ->
         [%sexp
           Intrinsic_call { intrinsic : Intrinsic.t; arg : Sexp.t = expr arg }]
       | _ ->
         [%sexp
           Intrinsic_call
             { intrinsic : Intrinsic.t
             ; args : Sexp.t array = Array.map args ~f:expr
             }])
    | Intrinsic_partial
        { intrinsic
        ; args
        ; arg_slots = _
        ; intrinsic_info = _
        ; param_layouts = _
        ; result_layout = _
        ; placement
        ; loc = _
        } ->
      [%sexp
        Intrinsic_partial
          { intrinsic : Intrinsic.t
          ; placement : Compiled.Placement.t
          ; args : Sexp.t array = Array.map args ~f:expr
          }]
    | Intrinsic_val
        { intrinsic
        ; intrinsic_info = _
        ; param_layouts = _
        ; result_layout = _
        ; placement
        ; loc = _
        } ->
      [%sexp
        Intrinsic_val
          { intrinsic : Intrinsic.t; placement : Compiled.Placement.t }]
    | External_call { symbol; kind = _; args; arg_slots = _; loc = _ } ->
      [%sexp
        External_call
          { symbol : string; args : Sexp.t array = Array.map args ~f:expr }]
    | External_val { symbol; kind = _; loc = _ } ->
      [%sexp External_val (symbol : string)]
    | Tuple elems ->
      List
        (Atom "Tuple"
         :: Array.to_list
              (Array.map elems ~f:(fun (p, e) -> Sexp.List [ place p; expr e ]))
        )
    | Array { elem_layout; items; item_slots = _; placement; loc = _ } ->
      [%sexp
        Array
          { placement : Compiled.Placement.t
          ; elem : Sexp.t = layout_size elem_layout
          ; items : Sexp.t array = Array.map items ~f:expr
          }]
    | Array_index { arr; arr_slot = _; idx; idx_slot = _; elem_layout; loc = _ }
      ->
      [%sexp
        Array_index
          { elem : Sexp.t = layout_size elem_layout
          ; arr : Sexp.t = expr arr
          ; idx : Sexp.t = expr idx
          }]
    | Element_addr
        { arr; arr_slot = _; idx; idx_slot = _; elem_layout; loc = _ } ->
      [%sexp
        Element_addr
          { elem : Sexp.t = layout_size elem_layout
          ; arr : Sexp.t = expr arr
          ; idx : Sexp.t = expr idx
          }]
    | Interior { base; base_slot = _; offset } ->
      [%sexp Interior { base : Sexp.t = expr base; offset : int }]
    | Interior_at { base; base_slot = _; offset; offset_slot = _ } ->
      [%sexp
        Interior_at { base : Sexp.t = expr base; offset : Sexp.t = expr offset }]
    | Array_index_set
        { arr
        ; arr_slot = _
        ; idx
        ; idx_slot = _
        ; value
        ; value_slot = _
        ; elem_layout
        ; loc = _
        } ->
      [%sexp
        Array_index_set
          { elem : Sexp.t = layout_size elem_layout
          ; arr : Sexp.t = expr arr
          ; idx : Sexp.t = expr idx
          ; value : Sexp.t = expr value
          }]
    | Record fields ->
      List
        (Atom "Record"
         :: Array.to_list
              (Array.map fields ~f:(fun (p, e) -> Sexp.List [ place p; expr e ]))
        )
    | Record_update { base; base_slot; copy_fields; updates } ->
      [%sexp
        Record_update
          { base_slot : Sexp.t = slot base_slot
          ; base : Sexp.t = expr base
          ; copy_fields : Sexp.t array =
              Array.map copy_fields ~f:(fun (src, dst) ->
                Sexp.List [ place src; Atom "->"; place dst ])
          ; updates : Sexp.t array =
              Array.map updates ~f:(fun (p, e) -> Sexp.List [ place p; expr e ])
          }]
    | Poly_extend { added; base; base_slot = _; copy_fields } ->
      [%sexp
        Poly_extend
          { added : Sexp.t array =
              Array.map added ~f:(fun (p, _, e) ->
                Sexp.List [ place p; expr e ])
          ; base : Sexp.t = expr base
          ; copy_fields : Sexp.t array =
              Array.map copy_fields ~f:(fun (src, dst) ->
                Sexp.List [ place src; Atom "->"; place dst ])
          }]
    | Poly_restrict { base; base_slot = _; copy_fields } ->
      [%sexp
        Poly_restrict
          { base : Sexp.t = expr base
          ; copy_fields : Sexp.t array =
              Array.map copy_fields ~f:(fun (src, dst) ->
                Sexp.List [ place src; Atom "->"; place dst ])
          }]
    | Field { expr = e; expr_slot = _; place = p } ->
      [%sexp Field { expr : Sexp.t = expr e; place : Sexp.t = place p }]
    | Construct { case; write_plan; args } ->
      [%sexp
        Construct
          { case : int
          ; write_plan : Layout.Write_plan.t option
          ; args : Sexp.t array =
              Array.map args ~f:(fun (p, _, e) -> Sexp.List [ place p; expr e ])
          }]
    | Construct_exn { name; payload_layout; args; arg_tys } ->
      [%sexp
        Construct_exn
          { name : Canonical_name.t
          ; payload : Sexp.t = layout_size payload_layout
          ; arg_tys : Mono_type.Mono_ty.t array
          ; args : Sexp.t array =
              Array.map args ~f:(fun (p, _, e) -> Sexp.List [ place p; expr e ])
          }]
    | Deref { ptr; ptr_slot = _; content_layout } ->
      [%sexp
        Deref
          { content : Sexp.t = layout_size content_layout
          ; ptr : Sexp.t = expr ptr
          }]
    | Store { ptr; ptr_slot = _; place = p; value; value_slot = _ } ->
      [%sexp
        Store
          { ptr : Sexp.t = expr ptr
          ; place : Sexp.t = place p
          ; value : Sexp.t = expr value
          }]
    | Let { slot = s; body; in_ } ->
      [%sexp
        Let
          { slot : Sexp.t = slot s
          ; body : Sexp.t = expr body
          ; in_ : Sexp.t = expr in_
          }]
    | Let_mut { slot = s; body; in_ } ->
      [%sexp
        Let_mut
          { slot : Sexp.t = slot s
          ; body : Sexp.t = expr body
          ; in_ : Sexp.t = expr in_
          }]
    | Empty_cell { content_layout; _ } ->
      [%sexp Empty_cell (layout_size content_layout : Sexp.t)]
    | Let_mut_cell
        { slot = s
        ; value_slot = _
        ; content_layout
        ; content_ty = _
        ; placement
        ; body
        ; in_
        } ->
      [%sexp
        Let_mut_cell
          { slot : Sexp.t = slot s
          ; content : Sexp.t = layout_size content_layout
          ; placement : Compiled.Placement.t
          ; body : Sexp.t = expr body
          ; in_ : Sexp.t = expr in_
          }]
    | Assign_local { slot = s; value; value_slot = _ } ->
      [%sexp
        Assign_local { slot : Sexp.t = slot s; value : Sexp.t = expr value }]
    | Assign_global { global; value; value_slot = _; loc = _ } ->
      [%sexp
        Assign_global
          { global : Compiled.Global_id.t; value : Sexp.t = expr value }]
    | Seq { first; first_slot = _; second } ->
      [%sexp Seq { first : Sexp.t = expr first; second : Sexp.t = expr second }]
    | Region { body; clear_words } ->
      [%sexp Region { clear_words : int * int; body : Sexp.t = expr body }]
    | Exclave e -> List [ Atom "Exclave"; expr e ]
    | Machine { entry; blocks } ->
      [%sexp
        Machine
          { entry : Sexp.t = expr entry
          ; blocks : Sexp.t array = Array.map blocks ~f:expr
          }]
    | Goto block -> [%sexp Goto (block : int)]
    | Match
        { scrutinee
        ; scrutinee_slot
        ; scrutinee_ty
        ; cases
        ; exception_cases
        ; loc = _
        } ->
      [%sexp
        Match
          { scrutinee_slot : Sexp.t = slot scrutinee_slot
          ; scrutinee_ty : Mono_type.Mono_ty.t
          ; scrutinee : Sexp.t = expr scrutinee
          ; cases : Sexp.t array =
              Array.map
                cases
                ~f:(fun { Compiled.Match_case.pattern = p; body } ->
                  Sexp.List [ pattern p; Atom "=>"; expr body ])
          ; exception_cases : Sexp.t array =
              Array.map
                exception_cases
                ~f:(fun { Compiled.Match_case.pattern = p; body } ->
                  Sexp.List [ pattern p; Atom "=>"; expr body ])
          }]
    | Quote { body = _; viewpoint = _; splices; captures; placement; level } ->
      [%sexp
        Quote
          { placement : Compiled.Placement.t
          ; level : int
          ; splices : Sexp.t array =
              Array.map splices ~f:(fun (e, s, _) ->
                Sexp.List [ slot s; expr e ])
          ; captures : Sexp.t array = Array.map captures ~f:quote_capture
          }]
    | Type_val ty -> [%sexp Type_val (ty : Syntax.Type_expr.t)]
    | Expect s -> [%sexp Expect (s.txt : string)]
    | Error _ -> Atom "Error"
    | Pack { placement; pkg_layout; slots; meta = _ } ->
      [%sexp
        Pack
          { placement : Compiled.Placement.t
          ; pkg_layout : Sexp.t = layout_size pkg_layout
          ; slots : Sexp.t array =
              Array.map slots ~f:(fun (p, s) ->
                let s =
                  match s with
                  | Compiled.Expr.Val { expr = e; slot = sl } ->
                    [%sexp
                      Val { slot : Sexp.t = slot sl; expr : Sexp.t = expr e }]
                  | Unsized_val_inline
                      { expr = e; slot = sl; trail_place; trail_addr_offset } ->
                    [%sexp
                      Unsized_val_inline
                        { slot : Sexp.t = slot sl
                        ; trail_place : Sexp.t = place trail_place
                        ; trail_addr_offset : int
                        ; expr : Sexp.t = expr e
                        }]
                  | Unsized_val_pkg_slot { pkg; pkg_slot; place = sp } ->
                    [%sexp
                      Unsized_val_pkg_slot
                        { pkg_slot : Sexp.t = slot pkg_slot
                        ; place : Sexp.t = place sp
                        ; pkg : Sexp.t = expr pkg
                        }]
                  | Mut_local sl -> [%sexp Mut_local (slot sl : Sexp.t)]
                  | Mut_local_inline
                      { slot = sl; trail_place; trail_addr_offset } ->
                    [%sexp
                      Mut_local_inline
                        { slot : Sexp.t = slot sl
                        ; trail_place : Sexp.t = place trail_place
                        ; trail_addr_offset : int
                        }]
                  | Mut_capture cp -> [%sexp Mut_capture (place cp : Sexp.t)]
                  | Mut_global { global; loc = _ } ->
                    [%sexp Mut_global (global : Compiled.Global_id.t)]
                  | Mut_pkg_slot { pkg; pkg_slot; place = sp } ->
                    [%sexp
                      Mut_pkg_slot
                        { pkg_slot : Sexp.t = slot pkg_slot
                        ; place : Sexp.t = place sp
                        ; pkg : Sexp.t = expr pkg
                        }]
                  | Exn_static cn -> [%sexp Exn_static (cn : Canonical_name.t)]
                  | Exn_tag_expr { expr = e; slot = s } ->
                    [%sexp
                      Exn_tag_expr
                        { slot : Sexp.t = slot s; expr : Sexp.t = expr e }]
                  | Exn_pkg_slot { pkg; pkg_slot; place = sp } ->
                    [%sexp
                      Exn_pkg_slot
                        { pkg_slot : Sexp.t = slot pkg_slot
                        ; place : Sexp.t = place sp
                        ; pkg : Sexp.t = expr pkg
                        }]
                in
                Sexp.List [ place p; s ])
          }]
    | Package_get { pkg; pkg_slot; place = p } ->
      [%sexp
        Package_get
          { pkg_slot : Sexp.t = slot pkg_slot
          ; place : Sexp.t = place p
          ; pkg : Sexp.t = expr pkg
          }]
    | Package_get_mut { pkg; pkg_slot; place = p; content_layout } ->
      [%sexp
        Package_get_mut
          { pkg_slot : Sexp.t = slot pkg_slot
          ; place : Sexp.t = place p
          ; content : Sexp.t = layout_size content_layout
          ; pkg : Sexp.t = expr pkg
          }]
    | Package_set_mut
        { pkg; pkg_slot; place = p; content_layout; value; value_slot } ->
      [%sexp
        Package_set_mut
          { pkg_slot : Sexp.t = slot pkg_slot
          ; place : Sexp.t = place p
          ; content : Sexp.t = layout_size content_layout
          ; value_slot : Sexp.t = slot value_slot
          ; pkg : Sexp.t = expr pkg
          ; value : Sexp.t = expr value
          }]
    | Package_addr_inline { pkg; pkg_slot; offset } ->
      [%sexp
        Package_addr_inline
          { pkg_slot : Sexp.t = slot pkg_slot
          ; offset : int
          ; pkg : Sexp.t = expr pkg
          }]
    | Package_addr_ptr { pkg; pkg_slot; place = p } ->
      [%sexp
        Package_addr_ptr
          { pkg_slot : Sexp.t = slot pkg_slot
          ; place : Sexp.t = place p
          ; pkg : Sexp.t = expr pkg
          }]
    | Fresh_exn { name } -> [%sexp Fresh_exn (name : Canonical_name.t)]
    | Dynamic_exn_construct { source; payload_layout; args; arg_tys } ->
      let source_sexp =
        match source with
        | Static cn -> [%sexp Static (cn : Canonical_name.t)]
        | Tag_expr { expr = e; slot = s } ->
          [%sexp Tag_expr { slot : Sexp.t = slot s; expr : Sexp.t = expr e }]
        | Pkg_slot { pkg; pkg_slot; place = p } ->
          [%sexp
            Pkg_slot
              { pkg_slot : Sexp.t = slot pkg_slot
              ; place : Sexp.t = place p
              ; pkg : Sexp.t = expr pkg
              }]
      in
      [%sexp
        Dynamic_exn_construct
          { source : Sexp.t = source_sexp
          ; payload : Sexp.t = layout_size payload_layout
          ; arg_tys : Mono_type.Mono_ty.t array
          ; args : Sexp.t array =
              Array.map args ~f:(fun (ap, s, e) ->
                Sexp.List [ place ap; slot s; expr e ])
          }]
  ;;

  let fn (fn : Compiled.Fn.t) =
    [%sexp
      { id : Compiled.Fn_id.t = fn.id
      ; name : string = fn.name
      ; params : Sexp.t array = Array.map fn.params ~f:slot
      ; frame : Frame_layout.t = fn.frame
      ; env : Sexp.t = layout_size fn.env_layout
      ; partials : Compiled.Placement.t array = fn.partials
      ; result : Sexp.t = layout_size fn.result_layout
      ; result_ty : Mono_type.Mono_ty.t = fn.result_ty
      ; body : Sexp.t = expr fn.body
      }]
  ;;

  let global (g : Compiled.Global.t) =
    let kind =
      match g.kind with
      | Function fn_id -> [%sexp Function (fn_id : Compiled.Fn_id.t)]
      | Value { init; frame; mutable_; loc = _ } ->
        [%sexp
          Value
            { mutable_ : bool
            ; frame : Frame_layout.t
            ; init : Sexp.t = expr init
            }]
      | Persistent persistent_ident ->
        [%sexp Persistent (persistent_ident.name : Value_name.t)]
    in
    [%sexp
      { id : Compiled.Global_id.t = g.id
      ; name : string = g.name
      ; layout : Sexp.t = layout_size g.layout
      ; ty : Mono_type.Mono_ty.t = g.ty
      ; kind : Sexp.t
      }]
  ;;
end

let print_lower lower =
  print_s
    [%message "fns" ~_:(List.map (Lower.fns lower) ~f:Pretty.fn : Sexp.t list)];
  print_s
    [%message
      "globals"
        ~_:(List.map (Lower.globals lower) ~f:Pretty.global : Sexp.t list)]
;;

let%expect_test "fib: direct recursion, saturated prim ops, zero pointer slots" =
  let lower, find_top, _ =
    check_and_lower
      {|
let fib (n : int) : int =
  match Int.lt n 2 with
  | true -> n
  | false -> Int.add (fib (Int.sub n 1)) (fib (Int.sub n 2))

let fib_tail (n : int) (a : int) (b : int) : int =
  match Int.equal n 0 with
  | true -> a
  | false -> fib_tail (Int.sub n 1) b (Int.add a b)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "fib") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "fib_tail") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name fib) (params ((slot @8+8 pd0)))
       (frame ((bytes 104) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_lt) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 2)))))))
          (cases
           (((Lit (Bool true)) => (Local (slot @8+8 pd0)))
            ((Lit (Bool false)) =>
             (Prim_op
              ((op Int_add) (arg_slots ((slot @40+8 pd0) (slot @72+8 pd0)))
               (args
                ((Call_direct
                  ((fn 0) (tail false) (arg_slots ((slot @48+8 pd0)))
                   (args
                    ((Prim_op
                      ((op Int_sub)
                       (arg_slots ((slot @56+8 pd0) (slot @64+8 pd0)))
                       (args ((Local (slot @8+8 pd0)) (Lit (Int 1))))))))))
                 (Call_direct
                  ((fn 0) (tail false) (arg_slots ((slot @80+8 pd0)))
                   (args
                    ((Prim_op
                      ((op Int_sub)
                       (arg_slots ((slot @88+8 pd0) (slot @96+8 pd0)))
                       (args ((Local (slot @8+8 pd0)) (Lit (Int 2)))))))))))))))))
          (exception_cases ())))))
      ((id 1) (name fib_tail)
       (params ((slot @8+8 pd0) (slot @16+8 pd0) (slot @24+8 pd0)))
       (frame ((bytes 112) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Heap Heap)) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @32+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_equal) (arg_slots ((slot @40+8 pd0) (slot @48+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Local (slot @16+8 pd0)))
            ((Lit (Bool false)) =>
             (Call_direct
              ((fn 1) (tail true)
               (arg_slots ((slot @56+8 pd0) (slot @80+8 pd0) (slot @88+8 pd0)))
               (args
                ((Prim_op
                  ((op Int_sub) (arg_slots ((slot @64+8 pd0) (slot @72+8 pd0)))
                   (args ((Local (slot @8+8 pd0)) (Lit (Int 1))))))
                 (Local (slot @24+8 pd0))
                 (Prim_op
                  ((op Int_add) (arg_slots ((slot @96+8 pd0) (slot @104+8 pd0)))
                   (args ((Local (slot @16+8 pd0)) (Local (slot @24+8 pd0)))))))))))))
          (exception_cases ())))))))
    (globals
     (((id 0) (name fib) (layout ((bytes 8) (ptrdata 8))) (ty "int -> int")
       (kind (Function 0)))
      ((id 1) (name fib_tail) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> int -> int -> int") (kind (Function 1)))))
    |}]
;;

let%expect_test "polymorphic list functions: distinct specializations, \
                 caching, niche layout"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let rev_append xs acc =
  match xs with
  | Nil -> acc
  | Cons cell ->
    match cell.* with
    | (x, rest) -> rev_append rest (Cons (Box.make (x, acc)))

let length xs =
  match xs with
  | Nil -> 0
  | Cons cell ->
    match cell.* with
    | (_, rest) -> Int.add 1 (length rest)

let test_lists =
  let ints = [1; 2] in
  let strs = ["a"; "b"] in
  let _ = rev_append ints Nil in
  let _ = rev_append ints Nil in
  let _ = rev_append strs Nil in
  (length ints, length ints, length strs)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_lists") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name rev_append) (params ((slot @8+8 pd8) (slot @16+8 pd8)))
       (frame ((bytes 120) (ptr_bitmap (0 1 2 3 4 6 7 9 10 11 12 14))))
       (env ((bytes 0) (ptrdata 0))) (partials (Caller_region))
       (result ((bytes 8) (ptrdata 8))) (result_ty list[int])
       (body
        (Match
         ((scrutinee_slot (slot @24+8 pd8)) (scrutinee_ty list[int])
          (scrutinee (Local (slot @8+8 pd8)))
          (cases
           (((Construct
              ((case 0)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args ())))
             => (Local (slot @16+8 pd8)))
            ((Construct
              ((case 1)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @0+8 pd8) (Bind (slot @32+8 pd8)))))))
             =>
             (Match
              ((scrutinee_slot (slot @40+16 pd16))
               (scrutinee_ty "int * list[int]")
               (scrutinee
                (Deref
                 ((content ((bytes 16) (ptrdata 16)))
                  (ptr (Local (slot @32+8 pd8))))))
               (cases
                (((Tuple ((place @0+8 pd0) (Bind (slot @64+8 pd0)))
                   ((place @8+8 pd8) (Bind (slot @72+8 pd8))))
                  =>
                  (Call_direct
                   ((fn 0) (tail true)
                    (arg_slots ((slot @80+8 pd8) (slot @88+8 pd8)))
                    (args
                     ((Local (slot @72+8 pd8))
                      (Construct
                       ((case 1)
                        (write_plan (((ptr_offsets (0)) (discriminant ()))))
                        (args
                         (((place @0+8 pd8)
                           (Box_make
                            ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                             (value
                              (Tuple ((place @0+8 pd0) (Local (slot @64+8 pd0)))
                               ((place @8+8 pd8) (Local (slot @16+8 pd8)))))))))))))))))))
               (exception_cases ()))))))
          (exception_cases ())))))
      ((id 1) (name rev_append) (params ((slot @8+8 pd8) (slot @16+8 pd8)))
       (frame ((bytes 120) (ptr_bitmap (0 1 2 3 4 5 6 7 8 9 10 11 12 13 14))))
       (env ((bytes 0) (ptrdata 0))) (partials (Caller_region))
       (result ((bytes 8) (ptrdata 8))) (result_ty list[string])
       (body
        (Match
         ((scrutinee_slot (slot @24+8 pd8)) (scrutinee_ty list[string])
          (scrutinee (Local (slot @8+8 pd8)))
          (cases
           (((Construct
              ((case 0)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args ())))
             => (Local (slot @16+8 pd8)))
            ((Construct
              ((case 1)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @0+8 pd8) (Bind (slot @32+8 pd8)))))))
             =>
             (Match
              ((scrutinee_slot (slot @40+16 pd16))
               (scrutinee_ty "string * list[string]")
               (scrutinee
                (Deref
                 ((content ((bytes 16) (ptrdata 16)))
                  (ptr (Local (slot @32+8 pd8))))))
               (cases
                (((Tuple ((place @0+8 pd8) (Bind (slot @64+8 pd8)))
                   ((place @8+8 pd8) (Bind (slot @72+8 pd8))))
                  =>
                  (Call_direct
                   ((fn 1) (tail true)
                    (arg_slots ((slot @80+8 pd8) (slot @88+8 pd8)))
                    (args
                     ((Local (slot @72+8 pd8))
                      (Construct
                       ((case 1)
                        (write_plan (((ptr_offsets (0)) (discriminant ()))))
                        (args
                         (((place @0+8 pd8)
                           (Box_make
                            ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                             (value
                              (Tuple ((place @0+8 pd8) (Local (slot @64+8 pd8)))
                               ((place @8+8 pd8) (Local (slot @16+8 pd8)))))))))))))))))))
               (exception_cases ()))))))
          (exception_cases ())))))
      ((id 2) (name length) (params ((slot @8+8 pd8)))
       (frame ((bytes 88) (ptr_bitmap (0 1 2 3 5 6 7 10))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+8 pd8)) (scrutinee_ty list[int])
          (scrutinee (Local (slot @8+8 pd8)))
          (cases
           (((Construct
              ((case 0)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args ())))
             => (Lit (Int 0)))
            ((Construct
              ((case 1)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @0+8 pd8) (Bind (slot @24+8 pd8)))))))
             =>
             (Match
              ((scrutinee_slot (slot @32+16 pd16))
               (scrutinee_ty "int * list[int]")
               (scrutinee
                (Deref
                 ((content ((bytes 16) (ptrdata 16)))
                  (ptr (Local (slot @24+8 pd8))))))
               (cases
                (((Tuple ((place @0+8 pd0) Any)
                   ((place @8+8 pd8) (Bind (slot @56+8 pd8))))
                  =>
                  (Prim_op
                   ((op Int_add) (arg_slots ((slot @64+8 pd0) (slot @72+8 pd0)))
                    (args
                     ((Lit (Int 1))
                      (Call_direct
                       ((fn 2) (tail false) (arg_slots ((slot @80+8 pd8)))
                        (args ((Local (slot @56+8 pd8)))))))))))))
               (exception_cases ()))))))
          (exception_cases ())))))
      ((id 3) (name length) (params ((slot @8+8 pd8)))
       (frame ((bytes 88) (ptr_bitmap (0 1 2 3 4 5 6 7 10))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+8 pd8)) (scrutinee_ty list[string])
          (scrutinee (Local (slot @8+8 pd8)))
          (cases
           (((Construct
              ((case 0)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args ())))
             => (Lit (Int 0)))
            ((Construct
              ((case 1)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @0+8 pd8) (Bind (slot @24+8 pd8)))))))
             =>
             (Match
              ((scrutinee_slot (slot @32+16 pd16))
               (scrutinee_ty "string * list[string]")
               (scrutinee
                (Deref
                 ((content ((bytes 16) (ptrdata 16)))
                  (ptr (Local (slot @24+8 pd8))))))
               (cases
                (((Tuple ((place @0+8 pd8) Any)
                   ((place @8+8 pd8) (Bind (slot @56+8 pd8))))
                  =>
                  (Prim_op
                   ((op Int_add) (arg_slots ((slot @64+8 pd0) (slot @72+8 pd0)))
                    (args
                     ((Lit (Int 1))
                      (Call_direct
                       ((fn 3) (tail false) (arg_slots ((slot @80+8 pd8)))
                        (args ((Local (slot @56+8 pd8)))))))))))))
               (exception_cases ()))))))
          (exception_cases ())))))))
    (globals
     (((id 0) (name test_lists) (layout ((bytes 24) (ptrdata 0)))
       (ty "int * int * int")
       (kind
        (Value
         ((mutable_ false)
          (frame
           ((bytes 208)
            (ptr_bitmap
             (0 1 3 4 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25))))
          (init
           (Let
            ((slot (slot @0+8 pd8))
             (body
              (Construct
               ((case 1) (write_plan (((ptr_offsets (0)) (discriminant ()))))
                (args
                 (((place @0+8 pd8)
                   (Box_make
                    ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                     (value
                      (Tuple ((place @0+8 pd0) (Lit (Int 1)))
                       ((place @8+8 pd8)
                        (Construct
                         ((case 1)
                          (write_plan (((ptr_offsets (0)) (discriminant ()))))
                          (args
                           (((place @0+8 pd8)
                             (Box_make
                              ((placement Heap)
                               (content ((bytes 16) (ptrdata 16)))
                               (value
                                (Tuple ((place @0+8 pd0) (Lit (Int 2)))
                                 ((place @8+8 pd8)
                                  (Construct
                                   ((case 0)
                                    (write_plan
                                     (((ptr_offsets (0))
                                       (discriminant (((Ptr (offset 0)) 0))))))
                                    (args ()))))))))))))))))))))))))
             (in_
              (Let
               ((slot (slot @56+8 pd8))
                (body
                 (Construct
                  ((case 1) (write_plan (((ptr_offsets (0)) (discriminant ()))))
                   (args
                    (((place @0+8 pd8)
                      (Box_make
                       ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                        (value
                         (Tuple ((place @0+8 pd8) (Lit (String a)))
                          ((place @8+8 pd8)
                           (Construct
                            ((case 1)
                             (write_plan (((ptr_offsets (0)) (discriminant ()))))
                             (args
                              (((place @0+8 pd8)
                                (Box_make
                                 ((placement Heap)
                                  (content ((bytes 16) (ptrdata 16)))
                                  (value
                                   (Tuple ((place @0+8 pd8) (Lit (String b)))
                                    ((place @8+8 pd8)
                                     (Construct
                                      ((case 0)
                                       (write_plan
                                        (((ptr_offsets (0))
                                          (discriminant (((Ptr (offset 0)) 0))))))
                                       (args ()))))))))))))))))))))))))
                (in_
                 (Let
                  ((slot (slot @112+8 pd8))
                   (body
                    (Call_direct
                     ((fn 0) (tail false)
                      (arg_slots ((slot @120+8 pd8) (slot @128+8 pd8)))
                      (args
                       ((Local (slot @0+8 pd8))
                        (Construct
                         ((case 0)
                          (write_plan
                           (((ptr_offsets (0))
                             (discriminant (((Ptr (offset 0)) 0))))))
                          (args ()))))))))
                   (in_
                    (Let
                     ((slot (slot @136+8 pd8))
                      (body
                       (Call_direct
                        ((fn 0) (tail false)
                         (arg_slots ((slot @144+8 pd8) (slot @152+8 pd8)))
                         (args
                          ((Local (slot @0+8 pd8))
                           (Construct
                            ((case 0)
                             (write_plan
                              (((ptr_offsets (0))
                                (discriminant (((Ptr (offset 0)) 0))))))
                             (args ()))))))))
                      (in_
                       (Let
                        ((slot (slot @160+8 pd8))
                         (body
                          (Call_direct
                           ((fn 1) (tail false)
                            (arg_slots ((slot @168+8 pd8) (slot @176+8 pd8)))
                            (args
                             ((Local (slot @56+8 pd8))
                              (Construct
                               ((case 0)
                                (write_plan
                                 (((ptr_offsets (0))
                                   (discriminant (((Ptr (offset 0)) 0))))))
                                (args ()))))))))
                         (in_
                          (Tuple
                           ((place @0+8 pd0)
                            (Call_direct
                             ((fn 2) (tail false) (arg_slots ((slot @184+8 pd8)))
                              (args ((Local (slot @0+8 pd8)))))))
                           ((place @8+8 pd0)
                            (Call_direct
                             ((fn 2) (tail false) (arg_slots ((slot @192+8 pd8)))
                              (args ((Local (slot @0+8 pd8)))))))
                           ((place @16+8 pd0)
                            (Call_direct
                             ((fn 3) (tail false) (arg_slots ((slot @200+8 pd8)))
                              (args ((Local (slot @56+8 pd8))))))))))))))))))))))))))))))
    |}]
;;

let%expect_test "polymorphic records, variants, aliases, and rest patterns" =
  let lower, find_top, _ =
    check_and_lower
      {|
type pt = {`x : int; `y : int}

let poly_rec_ops =
  let r = {`a = 1; `b = "x"} in
  let r2 = {r with `a = 2} in
  let r3 = {`c = true | r2} in
  let r4 = r3 \ `a in
  match r3 with
  | {`a = a; ..rest} -> (a, rest.`b, r4.`c)

let open_variant_handler v =
  match v with
  | `A n -> n
  | `B s -> String.length s
  | _ -> 0

let test_variants =
  let only_a = open_variant_handler (`A 42) in
  let both =
    match true with
    | true -> open_variant_handler (`A 1)
    | false -> open_variant_handler (`B "hi")
  in
  let narrow v k =
    match v with
    | `A -> 1
    | other -> k other
  in
  let narrowed =
    narrow (`B 10) (fun o -> match o with `B n -> n)
  in
  let p : pt = {`x = 10; `y = 20} in
  (only_a, both, narrowed, p.`x)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "poly_rec_ops") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_variants") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name open_variant_handler) (params ((slot @8+16 pd8)))
       (frame ((bytes 64) (ptr_bitmap (0 1 3 6 7))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @24+16 pd8))
          (scrutinee_ty "[`A of int | `B of string]")
          (scrutinee (Local (slot @8+16 pd8)))
          (cases
           (((Construct
              ((case 0)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @8+8 pd0) (Bind (slot @40+8 pd0)))))))
             => (Local (slot @40+8 pd0)))
            ((Construct
              ((case 1)
               (discriminant
                (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                 (start 0)))
               (args (((place @0+8 pd8) (Bind (slot @48+8 pd8)))))))
             =>
             (Prim_op
              ((op String_length) (arg_slots ((slot @56+8 pd8)))
               (args ((Local (slot @48+8 pd8)))))))
            (Any => (Lit (Int 0)))))
          (exception_cases ())))))
      ((id 1) (name narrow) (params ((slot @8+16 pd0) (slot @24+8 pd8)))
       (frame ((bytes 72) (ptr_bitmap (0 3 7)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Caller_region)) (result ((bytes 8) (ptrdata 0)))
       (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @32+16 pd0)) (scrutinee_ty "[`A | `B of int]")
          (scrutinee (Local (slot @8+16 pd0)))
          (cases
           (((Construct
              ((case 0) (discriminant (Tag (Scalar (offset 0) (scalar I8))))
               (args ())))
             => (Lit (Int 1)))
            ((Bind_variant_narrow
              ((slot (slot @48+8 pd0))
               (src_discriminant (Tag (Scalar (offset 0) (scalar I8))))
               (cases
                (((src_case 1) (src_payload (place @8+8 pd0))
                  (dst_write_plan (((ptr_offsets ()) (discriminant ()))))
                  (dst_payload (place @0+8 pd0)))))))
             =>
             (Call_indirect
              ((fn_slot (slot @56+8 pd8)) (fn (Local (slot @24+8 pd8)))
               (arg_slot (slot @64+8 pd0)) (arg (Local (slot @48+8 pd0)))
               (tail true))))))
          (exception_cases ())))))
      ((id 2) (name <fun>) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+8 pd0)) (scrutinee_ty "[`B of int]")
          (scrutinee (Local (slot @8+8 pd0)))
          (cases
           (((Construct
              ((case 0) (discriminant (Single (case 0)))
               (args (((place @0+8 pd0) (Bind (slot @24+8 pd0)))))))
             => (Local (slot @24+8 pd0)))))
          (exception_cases ())))))))
    (globals
     (((id 0) (name poly_rec_ops) (layout ((bytes 24) (ptrdata 16)))
       (ty "int * string * bool")
       (kind
        (Value
         ((mutable_ false)
          (frame ((bytes 216) (ptr_bitmap (1 3 5 7 11 12 15 18 20 23 25))))
          (init
           (Let
            ((slot (slot @0+16 pd16))
             (body
              (Record ((place @0+8 pd0) (Lit (Int 1)))
               ((place @8+8 pd8) (Lit (String x)))))
             (in_
              (Let
               ((slot (slot @16+16 pd16))
                (body
                 (Record_update
                  ((base_slot (slot @32+16 pd16))
                   (base (Local (slot @0+16 pd16)))
                   (copy_fields (((place @8+8 pd8) -> (place @8+8 pd8))))
                   (updates (((place @0+8 pd0) (Lit (Int 2))))))))
                (in_
                 (Let
                  ((slot (slot @48+24 pd16))
                   (body
                    (Poly_extend
                     ((added (((place @16+1 pd0) (Lit (Bool true)))))
                      (base (Local (slot @16+16 pd16)))
                      (copy_fields
                       (((place @0+8 pd0) -> (place @0+8 pd0))
                        ((place @8+8 pd8) -> (place @8+8 pd8)))))))
                   (in_
                    (Let
                     ((slot (slot @96+16 pd8))
                      (body
                       (Poly_restrict
                        ((base (Local (slot @48+24 pd16)))
                         (copy_fields
                          (((place @8+8 pd8) -> (place @0+8 pd8))
                           ((place @16+1 pd0) -> (place @8+1 pd0)))))))
                      (in_
                       (Match
                        ((scrutinee_slot (slot @136+24 pd16))
                         (scrutinee_ty "{`a : int; `b : string; `c : bool}")
                         (scrutinee (Local (slot @48+24 pd16)))
                         (cases
                          (((Poly_record_rest
                             ((fields
                               (((place @0+8 pd0) (Bind (slot @176+8 pd0)))))
                              (rest_slot (slot @160+16 pd8))
                              (rest_copy
                               (((place @8+8 pd8) -> (place @0+8 pd8))
                                ((place @16+1 pd0) -> (place @8+1 pd0))))))
                            =>
                            (Tuple ((place @0+8 pd0) (Local (slot @176+8 pd0)))
                             ((place @8+8 pd8)
                              (Field
                               ((expr (Local (slot @160+16 pd8)))
                                (place (place @0+8 pd8)))))
                             ((place @16+1 pd0)
                              (Field
                               ((expr (Local (slot @96+16 pd8)))
                                (place (place @8+1 pd0)))))))))
                         (exception_cases ()))))))))))))))))))))
      ((id 1) (name test_variants) (layout ((bytes 32) (ptrdata 0)))
       (ty "int * int * int * int")
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 168) (ptr_bitmap (1 6 9 11 16))))
          (init
           (Let
            ((slot (slot @0+8 pd0))
             (body
              (Call_direct
               ((fn 0) (tail false) (arg_slots ((slot @8+16 pd8)))
                (args
                 ((Construct
                   ((case 0)
                    (write_plan
                     (((ptr_offsets (0)) (discriminant (((Ptr (offset 0)) 0))))))
                    (args (((place @8+8 pd0) (Lit (Int 42))))))))))))
             (in_
              (Let
               ((slot (slot @32+8 pd0))
                (body
                 (Match
                  ((scrutinee_slot (slot @40+1 pd0)) (scrutinee_ty bool)
                   (scrutinee (Lit (Bool true)))
                   (cases
                    (((Lit (Bool true)) =>
                      (Call_direct
                       ((fn 0) (tail false) (arg_slots ((slot @48+16 pd8)))
                        (args
                         ((Construct
                           ((case 0)
                            (write_plan
                             (((ptr_offsets (0))
                               (discriminant (((Ptr (offset 0)) 0))))))
                            (args (((place @8+8 pd0) (Lit (Int 1))))))))))))
                     ((Lit (Bool false)) =>
                      (Call_direct
                       ((fn 0) (tail false) (arg_slots ((slot @72+16 pd8)))
                        (args
                         ((Construct
                           ((case 1)
                            (write_plan (((ptr_offsets (0)) (discriminant ()))))
                            (args (((place @0+8 pd8) (Lit (String hi))))))))))))))
                   (exception_cases ()))))
                (in_
                 (Let
                  ((slot (slot @96+8 pd0))
                   (body
                    (Call_direct
                     ((fn 1) (tail false)
                      (arg_slots ((slot @104+16 pd0) (slot @128+8 pd8)))
                      (args
                       ((Construct
                         ((case 1)
                          (write_plan
                           (((ptr_offsets ())
                             (discriminant (((Scalar (offset 0) (scalar I8)) 1))))))
                          (args (((place @8+8 pd0) (Lit (Int 10)))))))
                        (Make_closure
                         ((fn 2) (placement Region) (env ((bytes 0) (ptrdata 0)))
                          (captures ()))))))))
                   (in_
                    (Let
                     ((slot (slot @136+16 pd0))
                      (body
                       (Record ((place @0+8 pd0) (Lit (Int 10)))
                        ((place @8+8 pd0) (Lit (Int 20)))))
                      (in_
                       (Tuple ((place @0+8 pd0) (Local (slot @0+8 pd0)))
                        ((place @8+8 pd0) (Local (slot @32+8 pd0)))
                        ((place @16+8 pd0) (Local (slot @96+8 pd0)))
                        ((place @24+8 pd0)
                         (Field
                          ((expr (Local (slot @136+16 pd0)))
                           (place (place @0+8 pd0)))))))))))))))))))))))))
    |}]
;;

let%expect_test "Store nested field paths and let mut (uncaptured vs captured)" =
  let lower, find_top, _ =
    check_and_lower
      {|
type inner = { pad_inner : int; b : int; c : string }
type outer = { pad_outer : int; a : inner; d : bool }

let test_store (p : ptr[outer]) (q : ptr[int]) =
  q.* <- 7;
  p.*.a.b <- 42

let test_let_mut =
  let mut uncaptured = 0 in
  uncaptured <- Int.add uncaptured 1;
  let mut captured = 10 in
  let inc (u : unit) =
    captured <- Int.add captured 1;
    captured
  in
  (uncaptured, inc ())
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_store") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_let_mut") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name test_store) (params ((slot @8+8 pd8) (slot @16+8 pd8)))
       (frame ((bytes 56) (ptr_bitmap (0 1 2 3 5))))
       (env ((bytes 0) (ptrdata 0))) (partials (Heap))
       (result ((bytes 0) (ptrdata 0))) (result_ty unit)
       (body
        (Seq
         ((first
           (Store
            ((ptr (Local (slot @16+8 pd8))) (place (place @0+8 pd0))
             (value (Lit (Int 7))))))
          (second
           (Store
            ((ptr (Local (slot @8+8 pd8))) (place (place @16+8 pd0))
             (value (Lit (Int 42))))))))))
      ((id 1) (name inc) (params ((slot @0+0 pd0)))
       (frame ((bytes 56) (ptr_bitmap (0 3 5 6)))) (env ((bytes 8) (ptrdata 8)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Seq
         ((first
           (Store
            ((ptr (Capture (place @0+8 pd8))) (place (place @0+8 pd0))
             (value
              (Prim_op
               ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @32+8 pd0)))
                (args
                 ((Deref
                   ((content ((bytes 8) (ptrdata 0)))
                    (ptr (Capture (place @0+8 pd8)))))
                  (Lit (Int 1))))))))))
          (second
           (Deref
            ((content ((bytes 8) (ptrdata 0))) (ptr (Capture (place @0+8 pd8))))))))))))
    (globals
     (((id 0) (name test_store) (layout ((bytes 8) (ptrdata 8)))
       (ty "ptr[outer] -> ptr[int] -> unit") (kind (Function 0)))
      ((id 1) (name test_let_mut) (layout ((bytes 16) (ptrdata 0)))
       (ty "int * int")
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 56) (ptr_bitmap (4 6))))
          (init
           (Let_mut
            ((slot (slot @0+8 pd0)) (body (Lit (Int 0)))
             (in_
              (Seq
               ((first
                 (Assign_local
                  ((slot (slot @0+8 pd0))
                   (value
                    (Prim_op
                     ((op Int_add)
                      (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
                      (args ((Local (slot @0+8 pd0)) (Lit (Int 1))))))))))
                (second
                 (Let_mut_cell
                  ((slot (slot @32+8 pd8)) (content ((bytes 8) (ptrdata 0)))
                   (placement Region) (body (Lit (Int 10)))
                   (in_
                    (Tuple ((place @0+8 pd0) (Local (slot @0+8 pd0)))
                     ((place @8+8 pd0)
                      (Call_indirect
                       ((fn_slot (slot @48+8 pd8))
                        (fn
                         (Make_closure
                          ((fn 1) (placement Region)
                           (env ((bytes 8) (ptrdata 8)))
                           (captures
                            (((src (Local (slot @32+8 pd8)))
                              (dst (place @0+8 pd8))))))))
                        (arg_slot (slot @0+0 pd0)) (arg (Lit Unit)) (tail false)))))))))))))))))))))
    |}]
;;

let%expect_test "mode-polymorphic Allocation.Follows, region_, exclave_, \
                 stack_, and nontail"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let mk (n : int) = Box.make n
let sum (b : box[int] @ local) = b.*
let f (n : int) : int = Int.add n 1

let test_modes =
  let g = mk 1 in
  let r =
    region_ (
      let l @ local = mk 2 in
      Int.add (sum l) (f 3 [@nontail])
    )
  in
  (g, r)

let make_in_caller (n : int) =
  exclave_ stack_ (Box.make n)

let call_tail (n : int) = f n
let call_nontail (n : int) = f n [@nontail]
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_modes") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "make_in_caller") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "call_tail") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "call_nontail") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name mk) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Box_make
         ((placement Heap) (content ((bytes 8) (ptrdata 0)))
          (value (Local (slot @8+8 pd0)))))))
      ((id 1) (name mk) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Box_make
         ((placement Heap) (content ((bytes 8) (ptrdata 0)))
          (value (Local (slot @8+8 pd0)))))))
      ((id 2) (name sum) (params ((slot @8+8 pd8)))
       (frame ((bytes 24) (ptr_bitmap (0 1 2)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Deref ((content ((bytes 8) (ptrdata 0))) (ptr (Local (slot @8+8 pd8)))))))
      ((id 3) (name f) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
          (args ((Local (slot @8+8 pd0)) (Lit (Int 1))))))))
      ((id 4) (name make_in_caller) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Exclave
         (Box_make
          ((placement Caller_region) (content ((bytes 8) (ptrdata 0)))
           (value (Local (slot @8+8 pd0))))))))
      ((id 5) (name call_tail) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_direct
         ((fn 3) (tail true) (arg_slots ((slot @16+8 pd0)))
          (args ((Local (slot @8+8 pd0))))))))
      ((id 6) (name call_nontail) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_direct
         ((fn 3) (tail false) (arg_slots ((slot @16+8 pd0)))
          (args ((Local (slot @8+8 pd0))))))))))
    (globals
     (((id 0) (name test_modes) (layout ((bytes 16) (ptrdata 8)))
       (ty "box[int] * int")
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 72) (ptr_bitmap (0 3 6))))
          (init
           (Let
            ((slot (slot @0+8 pd8))
             (body
              (Call_direct
               ((fn 0) (tail false) (arg_slots ((slot @8+8 pd0)))
                (args ((Lit (Int 1)))))))
             (in_
              (Let
               ((slot (slot @16+8 pd0))
                (body
                 (Region
                  ((clear_words (3 6))
                   (body
                    (Let
                     ((slot (slot @24+8 pd8))
                      (body
                       (Call_direct
                        ((fn 1) (tail false) (arg_slots ((slot @32+8 pd0)))
                         (args ((Lit (Int 2)))))))
                      (in_
                       (Prim_op
                        ((op Int_add)
                         (arg_slots ((slot @40+8 pd0) (slot @56+8 pd0)))
                         (args
                          ((Call_direct
                            ((fn 2) (tail false) (arg_slots ((slot @48+8 pd8)))
                             (args ((Local (slot @24+8 pd8))))))
                           (Call_direct
                            ((fn 3) (tail false) (arg_slots ((slot @64+8 pd0)))
                             (args ((Lit (Int 3)))))))))))))))))
                (in_
                 (Tuple ((place @0+8 pd8) (Local (slot @0+8 pd8)))
                  ((place @8+8 pd0) (Local (slot @16+8 pd0)))))))))))))))
      ((id 1) (name make_in_caller) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> box[int] @ local") (kind (Function 4)))
      ((id 2) (name call_tail) (layout ((bytes 8) (ptrdata 8))) (ty "int -> int")
       (kind (Function 5)))
      ((id 3) (name call_nontail) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> int") (kind (Function 6)))))
    |}]
;;

let%expect_test "generalized polymorphic values, unconstrained None, \
                 exceptions, mutual recursion"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
exception Boom of int * string

let empty = Nil

let even n =
  match Int.equal n 0 with
  | true -> true
  | false -> odd (Int.sub n 1)

let odd n =
  match Int.equal n 0 with
  | true -> false
  | false -> even (Int.sub n 1)

let test_misc =
  let local_empty = Nil in
  let a = Cons (Box.make (1, empty)) in
  let b = Cons (Box.make ("x", empty)) in
  let c = Cons (Box.make (true, local_empty)) in
  let d = None in
  let e =
    match raise (Boom (1, "err")) with
    | x -> x
    | exception Boom (code, msg) -> Int.add code (String.length msg)
  in
  (a, b, c, d, e, even 4)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_misc") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name even) (params ((slot @8+8 pd0)))
       (frame ((bytes 64) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 1) (ptrdata 0))) (result_ty bool)
       (body
        (Match
         ((scrutinee_slot (slot @16+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_equal) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Lit (Bool true)))
            ((Lit (Bool false)) =>
             (Call_direct
              ((fn 1) (tail true) (arg_slots ((slot @40+8 pd0)))
               (args
                ((Prim_op
                  ((op Int_sub) (arg_slots ((slot @48+8 pd0) (slot @56+8 pd0)))
                   (args ((Local (slot @8+8 pd0)) (Lit (Int 1)))))))))))))
          (exception_cases ())))))
      ((id 1) (name odd) (params ((slot @8+8 pd0)))
       (frame ((bytes 64) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 1) (ptrdata 0))) (result_ty bool)
       (body
        (Match
         ((scrutinee_slot (slot @16+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_equal) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Lit (Bool false)))
            ((Lit (Bool false)) =>
             (Call_direct
              ((fn 0) (tail true) (arg_slots ((slot @40+8 pd0)))
               (args
                ((Prim_op
                  ((op Int_sub) (arg_slots ((slot @48+8 pd0) (slot @56+8 pd0)))
                   (args ((Local (slot @8+8 pd0)) (Lit (Int 1)))))))))))))
          (exception_cases ())))))))
    (globals
     (((id 0) (name test_misc) (layout ((bytes 48) (ptrdata 24)))
       (ty "list[int] * list[string] * list[bool] * option[unit] * int * bool")
       (kind
        (Value
         ((mutable_ false)
          (frame ((bytes 192) (ptr_bitmap (0 1 3 4 5 6 7 8 9 11 14 16 19 22))))
          (init
           (Let
            ((slot (slot @0+8 pd8))
             (body
              (Construct
               ((case 1) (write_plan (((ptr_offsets (0)) (discriminant ()))))
                (args
                 (((place @0+8 pd8)
                   (Box_make
                    ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                     (value
                      (Tuple ((place @0+8 pd0) (Lit (Int 1)))
                       ((place @8+8 pd8) (Global 1))))))))))))
             (in_
              (Let
               ((slot (slot @32+8 pd8))
                (body
                 (Construct
                  ((case 1) (write_plan (((ptr_offsets (0)) (discriminant ()))))
                   (args
                    (((place @0+8 pd8)
                      (Box_make
                       ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                        (value
                         (Tuple ((place @0+8 pd8) (Lit (String x)))
                          ((place @8+8 pd8) (Global 2))))))))))))
                (in_
                 (Let
                  ((slot (slot @64+8 pd8))
                   (body
                    (Construct
                     ((case 1)
                      (write_plan (((ptr_offsets (0)) (discriminant ()))))
                      (args
                       (((place @0+8 pd8)
                         (Box_make
                          ((placement Heap) (content ((bytes 16) (ptrdata 16)))
                           (value
                            (Tuple ((place @0+1 pd0) (Lit (Bool true)))
                             ((place @8+8 pd8)
                              (Construct
                               ((case 0)
                                (write_plan
                                 (((ptr_offsets (0))
                                   (discriminant (((Ptr (offset 0)) 0))))))
                                (args ()))))))))))))))
                   (in_
                    (Let
                     ((slot (slot @96+8 pd0))
                      (body
                       (Match
                        ((scrutinee_slot (slot @104+8 pd0)) (scrutinee_ty int)
                         (scrutinee
                          (Intrinsic_call
                           ((intrinsic Raise)
                            (arg
                             (Construct_exn
                              ((name Boom) (payload ((bytes 16) (ptrdata 16)))
                               (arg_tys (int string))
                               (args
                                (((place @0+8 pd0) (Lit (Int 1)))
                                 ((place @8+8 pd8) (Lit (String err)))))))))))
                         (cases
                          (((Bind (slot @136+8 pd0)) =>
                            (Local (slot @136+8 pd0)))))
                         (exception_cases
                          (((Construct_exn
                             ((name Boom) (payload ((bytes 16) (ptrdata 16)))
                              (args
                               (((place @0+8 pd0) (Bind (slot @144+8 pd0)))
                                ((place @8+8 pd8) (Bind (slot @152+8 pd8)))))))
                            =>
                            (Prim_op
                             ((op Int_add)
                              (arg_slots ((slot @160+8 pd0) (slot @168+8 pd0)))
                              (args
                               ((Local (slot @144+8 pd0))
                                (Prim_op
                                 ((op String_length)
                                  (arg_slots ((slot @176+8 pd8)))
                                  (args ((Local (slot @152+8 pd8))))))))))))))))
                      (in_
                       (Tuple ((place @0+8 pd8) (Local (slot @0+8 pd8)))
                        ((place @8+8 pd8) (Local (slot @32+8 pd8)))
                        ((place @16+8 pd8) (Local (slot @64+8 pd8)))
                        ((place @24+1 pd0)
                         (Construct
                          ((case 0)
                           (write_plan
                            (((ptr_offsets ())
                              (discriminant
                               (((Scalar (offset 0) (scalar I8)) 0))))))
                           (args ()))))
                        ((place @32+8 pd0) (Local (slot @96+8 pd0)))
                        ((place @40+1 pd0)
                         (Call_direct
                          ((fn 0) (tail false) (arg_slots ((slot @184+8 pd0)))
                           (args ((Lit (Int 4)))))))))))))))))))))))))
      ((id 1) (name empty) (layout ((bytes 8) (ptrdata 8))) (ty list[int])
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 0) (ptr_bitmap ())))
          (init
           (Construct
            ((case 0)
             (write_plan
              (((ptr_offsets (0)) (discriminant (((Ptr (offset 0)) 0))))))
             (args ()))))))))
      ((id 2) (name empty) (layout ((bytes 8) (ptrdata 8))) (ty list[string])
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 0) (ptr_bitmap ())))
          (init
           (Construct
            ((case 0)
             (write_plan
              (((ptr_offsets (0)) (discriminant (((Ptr (offset 0)) 0))))))
             (args ()))))))))))
    |}]
;;

let%expect_test "closures with direct, transitive, self-recursive, and \
                 polymorphic captures"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let nested_captures (a : int) (b : string) =
  let f x =
    let g y = Int.add (Int.add a x) (Int.add y (String.length b)) in
    g 1
  in
  f 2

let rec_local_with_capture (k : int) =
  let loop n =
    match Int.equal n 0 with
    | true -> k
    | false -> loop (Int.sub n 1)
  in
  loop 5

let poly_outer (a : 'a @ global) =
  let poly_inner x =
    let _ = a in
    x
  in
  (poly_inner 1, poly_inner 2, poly_inner "hi")

let test_closures =
  (nested_captures 1 "a", rec_local_with_capture 3, poly_outer 10, poly_outer "z")
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_closures") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name nested_captures) (params ((slot @8+8 pd0) (slot @16+8 pd8)))
       (frame ((bytes 40) (ptr_bitmap (0 2 3)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Caller_region)) (result ((bytes 8) (ptrdata 0)))
       (result_ty int)
       (body
        (Call_indirect
         ((fn_slot (slot @24+8 pd8))
          (fn
           (Make_closure
            ((fn 1) (placement Heap) (env ((bytes 16) (ptrdata 16)))
             (captures
              (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0)))
               ((src (Local (slot @16+8 pd8))) (dst (place @8+8 pd8))))))))
          (arg_slot (slot @32+8 pd0)) (arg (Lit (Int 2))) (tail true)))))
      ((id 1) (name f) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0 2)))) (env ((bytes 16) (ptrdata 16)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_indirect
         ((fn_slot (slot @16+8 pd8))
          (fn
           (Make_closure
            ((fn 2) (placement Heap) (env ((bytes 24) (ptrdata 24)))
             (captures
              (((src (Outer_capture (place @0+8 pd0))) (dst (place @0+8 pd0)))
               ((src (Local (slot @8+8 pd0))) (dst (place @8+8 pd0)))
               ((src (Outer_capture (place @8+8 pd8))) (dst (place @16+8 pd8))))))))
          (arg_slot (slot @24+8 pd0)) (arg (Lit (Int 1))) (tail true)))))
      ((id 2) (name g) (params ((slot @8+8 pd0)))
       (frame ((bytes 72) (ptr_bitmap (0 8)))) (env ((bytes 24) (ptrdata 24)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @40+8 pd0)))
          (args
           ((Prim_op
             ((op Int_add) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
              (args ((Capture (place @0+8 pd0)) (Capture (place @8+8 pd0))))))
            (Prim_op
             ((op Int_add) (arg_slots ((slot @48+8 pd0) (slot @56+8 pd0)))
              (args
               ((Local (slot @8+8 pd0))
                (Prim_op
                 ((op String_length) (arg_slots ((slot @64+8 pd8)))
                  (args ((Capture (place @16+8 pd8))))))))))))))))
      ((id 3) (name rec_local_with_capture) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0 2)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_indirect
         ((fn_slot (slot @16+8 pd8))
          (fn
           (Make_closure
            ((fn 4) (placement Heap) (env ((bytes 8) (ptrdata 0)))
             (captures (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
          (arg_slot (slot @24+8 pd0)) (arg (Lit (Int 5))) (tail true)))))
      ((id 4) (name loop) (params ((slot @8+8 pd0)))
       (frame ((bytes 72) (ptr_bitmap (0 5)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_equal) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Capture (place @0+8 pd0)))
            ((Lit (Bool false)) =>
             (Call_indirect
              ((fn_slot (slot @40+8 pd8)) (fn Self_closure)
               (arg_slot (slot @48+8 pd0))
               (arg
                (Prim_op
                 ((op Int_sub) (arg_slots ((slot @56+8 pd0) (slot @64+8 pd0)))
                  (args ((Local (slot @8+8 pd0)) (Lit (Int 1)))))))
               (tail true))))))
          (exception_cases ())))))
      ((id 5) (name poly_outer) (params ((slot @8+8 pd0)))
       (frame ((bytes 64) (ptr_bitmap (0 2 4 6 7))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 24) (ptrdata 24))) (result_ty "int * int * string")
       (body
        (Tuple
         ((place @0+8 pd0)
          (Call_indirect
           ((fn_slot (slot @16+8 pd8))
            (fn
             (Make_closure
              ((fn 6) (placement Region) (env ((bytes 8) (ptrdata 0)))
               (captures
                (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
            (arg_slot (slot @24+8 pd0)) (arg (Lit (Int 1))) (tail false))))
         ((place @8+8 pd0)
          (Call_indirect
           ((fn_slot (slot @32+8 pd8))
            (fn
             (Make_closure
              ((fn 6) (placement Region) (env ((bytes 8) (ptrdata 0)))
               (captures
                (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
            (arg_slot (slot @40+8 pd0)) (arg (Lit (Int 2))) (tail false))))
         ((place @16+8 pd8)
          (Call_indirect
           ((fn_slot (slot @48+8 pd8))
            (fn
             (Make_closure
              ((fn 7) (placement Region) (env ((bytes 8) (ptrdata 0)))
               (captures
                (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
            (arg_slot (slot @56+8 pd8)) (arg (Lit (String hi))) (tail false)))))))
      ((id 6) (name poly_inner) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Let
         ((slot (slot @16+8 pd0)) (body (Capture (place @0+8 pd0)))
          (in_ (Local (slot @8+8 pd0)))))))
      ((id 7) (name poly_inner) (params ((slot @8+8 pd8)))
       (frame ((bytes 24) (ptr_bitmap (0 1)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty string)
       (body
        (Let
         ((slot (slot @16+8 pd0)) (body (Capture (place @0+8 pd0)))
          (in_ (Local (slot @8+8 pd8)))))))
      ((id 8) (name poly_outer) (params ((slot @8+8 pd8)))
       (frame ((bytes 64) (ptr_bitmap (0 1 2 4 6 7))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 24) (ptrdata 24))) (result_ty "int * int * string")
       (body
        (Tuple
         ((place @0+8 pd0)
          (Call_indirect
           ((fn_slot (slot @16+8 pd8))
            (fn
             (Make_closure
              ((fn 9) (placement Region) (env ((bytes 8) (ptrdata 8)))
               (captures
                (((src (Local (slot @8+8 pd8))) (dst (place @0+8 pd8))))))))
            (arg_slot (slot @24+8 pd0)) (arg (Lit (Int 1))) (tail false))))
         ((place @8+8 pd0)
          (Call_indirect
           ((fn_slot (slot @32+8 pd8))
            (fn
             (Make_closure
              ((fn 9) (placement Region) (env ((bytes 8) (ptrdata 8)))
               (captures
                (((src (Local (slot @8+8 pd8))) (dst (place @0+8 pd8))))))))
            (arg_slot (slot @40+8 pd0)) (arg (Lit (Int 2))) (tail false))))
         ((place @16+8 pd8)
          (Call_indirect
           ((fn_slot (slot @48+8 pd8))
            (fn
             (Make_closure
              ((fn 10) (placement Region) (env ((bytes 8) (ptrdata 8)))
               (captures
                (((src (Local (slot @8+8 pd8))) (dst (place @0+8 pd8))))))))
            (arg_slot (slot @56+8 pd8)) (arg (Lit (String hi))) (tail false)))))))
      ((id 9) (name poly_inner) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0 2)))) (env ((bytes 8) (ptrdata 8)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Let
         ((slot (slot @16+8 pd8)) (body (Capture (place @0+8 pd8)))
          (in_ (Local (slot @8+8 pd0)))))))
      ((id 10) (name poly_inner) (params ((slot @8+8 pd8)))
       (frame ((bytes 24) (ptr_bitmap (0 1 2)))) (env ((bytes 8) (ptrdata 8)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty string)
       (body
        (Let
         ((slot (slot @16+8 pd8)) (body (Capture (place @0+8 pd8)))
          (in_ (Local (slot @8+8 pd8)))))))))
    (globals
     (((id 0) (name test_closures) (layout ((bytes 64) (ptrdata 64)))
       (ty "int * int * (int * int * string) * (int * int * string)")
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 40) (ptr_bitmap (1 4))))
          (init
           (Tuple
            ((place @0+8 pd0)
             (Call_direct
              ((fn 0) (tail false) (arg_slots ((slot @0+8 pd0) (slot @8+8 pd8)))
               (args ((Lit (Int 1)) (Lit (String a)))))))
            ((place @8+8 pd0)
             (Call_direct
              ((fn 3) (tail false) (arg_slots ((slot @16+8 pd0)))
               (args ((Lit (Int 3)))))))
            ((place @16+24 pd24)
             (Call_direct
              ((fn 5) (tail false) (arg_slots ((slot @24+8 pd0)))
               (args ((Lit (Int 10)))))))
            ((place @40+24 pd24)
             (Call_direct
              ((fn 8) (tail false) (arg_slots ((slot @32+8 pd8)))
               (args ((Lit (String z)))))))))))))))
    |}]
;;

let%expect_test "Quote with persistent local captures and depth-1 splices" =
  let lower, find_top, _ =
    check_and_lower
      {|
let power (n : int) (x : <int>{}) : <int>{} =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.

let quote_capture (n : int) =
  .< Int.add n 1 >.
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "power") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "quote_capture") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name power) (params ((slot @8+8 pd0) (slot @16+8 pd8)))
       (frame ((bytes 96) (ptr_bitmap (0 2 6 10 11))))
       (env ((bytes 0) (ptrdata 0))) (partials (Heap))
       (result ((bytes 8) (ptrdata 8))) (result_ty <int>{})
       (body
        (Match
         ((scrutinee_slot (slot @24+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_equal) (arg_slots ((slot @32+8 pd0) (slot @40+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) =>
             (Quote ((placement Heap) (level 0) (splices ()) (captures ()))))
            ((Lit (Bool false)) =>
             (Quote
              ((placement Heap) (level 0)
               (splices
                (((slot @48+8 pd8) (Local (slot @16+8 pd8)))
                 ((slot @88+8 pd8)
                  (Call_direct
                   ((fn 0) (tail false)
                    (arg_slots ((slot @56+8 pd0) (slot @80+8 pd8)))
                    (args
                     ((Prim_op
                       ((op Int_sub)
                        (arg_slots ((slot @64+8 pd0) (slot @72+8 pd0)))
                        (args ((Local (slot @8+8 pd0)) (Lit (Int 1))))))
                      (Local (slot @16+8 pd8)))))))))
               (captures ()))))))
          (exception_cases ())))))
      ((id 1) (name quote_capture) (params ((slot @8+8 pd0)))
       (frame ((bytes 16) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty <int>{})
       (body
        (Quote
         ((placement Heap) (level 0) (splices ())
          (captures
           (((name n)
             (kind
              (Value ((src (Local (slot @8+8 pd0))) (is_cell false) (ty int)))))))))))))
    (globals
     (((id 0) (name power) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> <int>{} -> <int>{}") (kind (Function 0)))
      ((id 1) (name quote_capture) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> <int>{}") (kind (Function 1)))))
    |}]
;;

let%expect_test "partial application, over-application, and compile_expr with \
                 bindings"
  =
  let lower, find_top, checked =
    check_and_lower
      {|
let add2 (x : int) (y : int) : int = Int.add x y
let make_adder (x : int) =
  print_int x;
  fun (y : int) -> Int.add x y

let test_apps =
  let p = add2 1 in
  (p 2, make_adder 3 4)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_apps") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  (* Also test [compile_expr] on a toplevel's body with explicit bindings. *)
  let add2_top =
    List.find_map_exn checked.program.sccs ~f:(fun scc ->
      List.find scc.members ~f:(fun top ->
        Canonical_name.equal
          (Typed.Toplevel_ident.name top.ident)
          (Canonical_name.toplevel "add2")))
  in
  let params =
    match add2_top.kind with
    | Function args -> Nonempty_list.to_list args
    | Value | Mut -> assert false
  in
  let bindings = List.map params ~f:(fun ident -> ident, Type.int) in
  let unit =
    Lower.compile_expr lower ~bindings add2_top.body |> Or_error.ok_exn
  in
  print_s
    [%message
      "compile_expr"
        ~bindings:
          (Array.map unit.bindings ~f:(fun (id, s) -> id.name, Pretty.slot s)
           : (Value_name.t * Sexp.t) array)
        ~frame:(unit.frame : Frame_layout.t)
        ~result:(Pretty.layout_size unit.result_layout : Sexp.t)
        ~body:(Pretty.expr unit.body : Sexp.t)];
  [%expect
    {|
    (fns
     (((id 0) (name add2) (params ((slot @8+8 pd0) (slot @16+8 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Caller_region)) (result ((bytes 8) (ptrdata 0)))
       (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
          (args ((Local (slot @8+8 pd0)) (Local (slot @16+8 pd0))))))))
      ((id 1) (name make_adder) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty "int -> int")
       (body
        (Seq
         ((first (Prim_call ((prim print_int) (args ((Local (slot @8+8 pd0)))))))
          (second
           (Make_closure
            ((fn 2) (placement Heap) (env ((bytes 8) (ptrdata 0)))
             (captures (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))))))
      ((id 2) (name <fun>) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
          (args ((Capture (place @0+8 pd0)) (Local (slot @8+8 pd0))))))))))
    (globals
     (((id 0) (name test_apps) (layout ((bytes 16) (ptrdata 0))) (ty "int * int")
       (kind
        (Value
         ((mutable_ false) (frame ((bytes 64) (ptr_bitmap (0 1 3 6))))
          (init
           (Let
            ((slot (slot @0+8 pd8))
             (body
              (Call_indirect
               ((fn_slot (slot @8+8 pd8)) (fn (Global 1))
                (arg_slot (slot @16+8 pd0)) (arg (Lit (Int 1))) (tail false))))
             (in_
              (Tuple
               ((place @0+8 pd0)
                (Call_indirect
                 ((fn_slot (slot @24+8 pd8)) (fn (Local (slot @0+8 pd8)))
                  (arg_slot (slot @32+8 pd0)) (arg (Lit (Int 2))) (tail false))))
               ((place @8+8 pd0)
                (Call_indirect
                 ((fn_slot (slot @48+8 pd8))
                  (fn
                   (Call_direct
                    ((fn 1) (tail false) (arg_slots ((slot @40+8 pd0)))
                     (args ((Lit (Int 3)))))))
                  (arg_slot (slot @56+8 pd0)) (arg (Lit (Int 4))) (tail false)))))))))))))
      ((id 1) (name add2) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> int -> int") (kind (Function 0)))))
    (compile_expr (bindings ((x (slot @0+8 pd0)) (y (slot @8+8 pd0))))
     (frame ((bytes 32) (ptr_bitmap ()))) (result ((bytes 8) (ptrdata 0)))
     (body
      (Prim_op
       ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
        (args ((Local (slot @0+8 pd0)) (Local (slot @8+8 pd0))))))))
    |}]
;;

let%expect_test "polymorphic insertion sort at list[int] and list[string]" =
  let lower, find_top, _ =
    check_and_lower
      {|
let insert cmp x xs =
  match xs with
  | Nil -> [x]
  | Cons cell ->
    match cell.* with
    | (y, ys) ->
      match Int.le (cmp x y) 0 with
      | true -> Cons (Box.make (x, xs))
      | false -> Cons (Box.make (y, insert cmp x ys))

let sort cmp xs =
  match xs with
  | Nil -> Nil
  | Cons cell ->
    match cell.* with
    | (x, xs) -> insert cmp x (sort cmp xs)

let test_sort =
  let a = sort Int.compare [3; 1; 2] in
  let b = sort Int.compare [5; 4] in
  let c = sort String.compare ["b"; "a"] in
  (a, b, c)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_sort") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  let summary =
    List.map (Lower.fns lower) ~f:(fun fn ->
      fn.id, fn.name, fn.frame, fn.result_ty)
  in
  print_s
    [%sexp
      (summary
       : (Compiled.Fn_id.t * string * Frame_layout.t * Mono_type.Mono_ty.t) list)];
  [%expect
    {|
    ((0 sort ((bytes 120) (ptr_bitmap (0 1 2 3 4 6 7 9 10 12 13 14))) list[int])
     (1 insert
      ((bytes 240) (ptr_bitmap (0 1 3 4 5 7 8 10 11 13 16 18 21 23 24 26 27 29)))
      list[int])
     (2 sort ((bytes 120) (ptr_bitmap (0 1 2 3 4 5 6 7 8 9 10 11 12 13 14)))
      list[string])
     (3 insert
      ((bytes 240)
       (ptr_bitmap
        (0 1 2 3 4 5 6 7 8 9 10 11 12 13 16 17 18 19 21 22 23 24 25 26 27 28 29)))
      list[string]))
    |}]
;;

let%expect_test "Mono_type.Key handles equi-recursive cycles canonically" =
  (* Two structurally identical cyclic records with different ids must produce
     the exact same [Mono_type.Key.t]. *)
  let make_cyclic id1 id2 =
    let r = Type.Var.create id1 (Unbound 1) in
    let rec_ty =
      Type.TRecord
        { id = id2
        ; row =
            Type.RExtend
              ( "next"
              , Type.Present
              , Type.Absent
              , None
              , Type.ptr (Type.TVar r)
              , Type.RExtend
                  ("v", Type.Present, Type.Absent, None, Type.int, Type.REmpty)
              )
        }
    in
    Type.Var.set_state r (Link rec_ty);
    rec_ty
  in
  let next_id = ref (-1000) in
  let fresh_id () =
    decr next_id;
    !next_id
  in
  let t1 = make_cyclic 100 101 in
  let t2 = make_cyclic 200 201 in
  let k1 = Mono_type.Subst.key_of_ty Mono_type.Subst.empty ~fresh_id t1 in
  let k2 = Mono_type.Subst.key_of_ty Mono_type.Subst.empty ~fresh_id t2 in
  print_s
    [%message
      "cyclic keys"
        (k1 : Mono_type.Key.t)
        ~equal:(Mono_type.Key.equal k1 k2 : bool)
        ~same_hash:
          (Int.equal (Mono_type.Key.hash k1) (Mono_type.Key.hash k2) : bool)];
  [%expect
    {|
    ("cyclic keys"
     (k1
      (Cyclic
       ((Record 1) (Row (((Field next) 2) ((Field v) 3))) (Con ptr ((Ty 0)))
        (Con int ()))))
     (equal true) (same_hash true))
    |}]
;;

let%expect_test "Mono_type.Key minimizes constructor-only, row, weak, and \
                 shared-DAG cycles canonically"
  =
  let next_id = ref (-2000) in
  let fresh_id () =
    decr next_id;
    !next_id
  in
  let list_name = Canonical_name.create (Module_path.prelude []) "list" in
  let wrap_row_name =
    Canonical_name.create (Module_path.program [ Name "M" ]) "wrap_row"
  in
  let key ty = Mono_type.Subst.key_of_concrete_ty ty in
  let weak_key ty =
    Mono_type.Subst.weak_key Mono_type.Subst.empty ~fresh_id ty
  in
  (* 1. Equivalent unrollings of [list['a] as 'a]. *)
  let a1 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let l1 = Type.TCon (list_name, [ ATy (TVar a1) ]) in
  Type.Var.set_state a1 (Link l1);
  let l1_unrolled = Type.TCon (list_name, [ ATy (TVar a1) ]) in
  let a2 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let b2 = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state a2 (Link (Type.TCon (list_name, [ ATy (TVar b2) ])));
  Type.Var.set_state b2 (Link (Type.TCon (list_name, [ ATy (TVar a2) ])));
  let k_l1 = key (TVar a1) in
  let k_l1_unrolled = key l1_unrolled in
  let k_l2 = key (TVar a2) in
  (* 2. Distinct constructor-only cycles stay distinct. *)
  let p = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state p (Link (Type.ptr (TVar p)));
  let bx = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state bx (Link (Type.box (TVar bx)));
  let arr = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state arr (Link (Type.array (TVar arr)));
  let fn = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state fn (Link (Type.arrow Type.int (Type.box (TVar fn))));
  let k_ptr = key (TVar p) in
  let k_box = key (TVar bx) in
  let k_arr = key (TVar arr) in
  let k_fn = key (TVar fn) in
  (* 3. RVar-only cycle via [wrap_row[..'r]] and its unrolling. *)
  let r1 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let wr1 = Type.TCon (wrap_row_name, [ ARow (RVar r1) ]) in
  Type.Var.set_state
    r1
    (Link (Type.RExtend ("x", Present, Absent, None, wr1, REmpty)));
  let wr1_unrolled =
    Type.TCon
      ( wrap_row_name
      , [ ARow (Type.RExtend ("x", Present, Absent, None, wr1, REmpty)) ] )
  in
  let k_wr1 = key wr1 in
  let k_wr1_unrolled = key wr1_unrolled in
  (* 4. Weak variables inside equivalent and distinct cyclic unrollings. *)
  let w1 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let w2 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let c1 = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state
    c1
    (Link (Type.TCon (list_name, [ ATy (TTuple [ TVar w1; TVar c1 ]) ])));
  let c1_unrolled =
    Type.TCon (list_name, [ ATy (TTuple [ TVar w1; TVar c1 ]) ])
  in
  let c2 = Type.Var.create (fresh_id ()) (Unbound 1) in
  let c2_inner = Type.Var.create (fresh_id ()) (Unbound 1) in
  Type.Var.set_state
    c2
    (Link (Type.TCon (list_name, [ ATy (TTuple [ TVar w1; TVar c2_inner ]) ])));
  Type.Var.set_state
    c2_inner
    (Link (Type.TCon (list_name, [ ATy (TTuple [ TVar w2; TVar c2 ]) ])));
  let wk1 = weak_key (TVar c1) |> Option.value_exn in
  let wk1_unrolled = weak_key c1_unrolled |> Option.value_exn in
  let wk2 = weak_key (TVar c2) |> Option.value_exn in
  (* 5. Shared cyclic DAG of depth 20: must not blow up exponentially. *)
  let dag_root = Type.Var.create (fresh_id ()) (Unbound 1) in
  let rec build_dag n next =
    if n = 0
    then next
    else (
      let v = Type.Var.create (fresh_id ()) (Unbound 1) in
      Type.Var.set_state v (Link (Type.TTuple [ next; next ]));
      build_dag (n - 1) (Type.TVar v))
  in
  let chain = build_dag 20 (Type.TTuple [ Type.TVar dag_root; Type.int ]) in
  Type.Var.set_state dag_root (Link chain);
  let k_dag = key (Type.TVar dag_root) in
  print_s
    [%message
      "canonical cyclic keys"
        (k_l1 : Mono_type.Key.t)
        ~list_unrolled_eq:(Mono_type.Key.equal k_l1 k_l1_unrolled : bool)
        ~list_2step_eq:(Mono_type.Key.equal k_l1 k_l2 : bool)
        ~list_hashes_eq:
          (Int.equal
             (Mono_type.Key.hash k_l1)
             (Mono_type.Key.hash k_l1_unrolled)
           && Int.equal (Mono_type.Key.hash k_l1) (Mono_type.Key.hash k_l2)
           : bool)
        ~all_constructors_distinct:
          (List.length
             (List.dedup_and_sort
                ~compare:Mono_type.Key.compare
                [ k_l1; k_ptr; k_box; k_arr; k_fn; k_wr1 ])
           = 6
           : bool)
        (k_wr1 : Mono_type.Key.t)
        ~row_cycle_unrolled_eq:(Mono_type.Key.equal k_wr1 k_wr1_unrolled : bool)
        ~row_cycle_hash_eq:
          (Int.equal
             (Mono_type.Key.hash k_wr1)
             (Mono_type.Key.hash k_wr1_unrolled)
           : bool)
        ~weak_unrolled_eq:(Mono_type.Key.equal wk1 wk1_unrolled : bool)
        ~weak_distinct_vars_neq:(not (Mono_type.Key.equal wk1 wk2) : bool)
        ~dag_ok:(Mono_type.Key.equal k_dag k_dag : bool)];
  [%expect
    {|
    ("canonical cyclic keys" (k_l1 (Cyclic ((Con prelude.list ((Ty 0))))))
     (list_unrolled_eq true) (list_2step_eq true) (list_hashes_eq true)
     (all_constructors_distinct true)
     (k_wr1 (Cyclic ((Con M.wrap_row ((Row 1))) (Row (((Field x) 0))))))
     (row_cycle_unrolled_eq true) (row_cycle_hash_eq true)
     (weak_unrolled_eq true) (weak_distinct_vars_neq true) (dag_ok true))
    |}]
;;

let%expect_test "A1: type-changing Record_update and Poly_update copy \
                 unchanged fields into result layout"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
type bx['a] = { v : 'a; n : int }

let update_nominal (b : bx[int]) : bx[string] =
  { b with v = "s" }

let update_poly (r : { `x : int; `y : int }) : { `x : string; `y : int } =
  { r with `x = "s" }
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "update_nominal") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "update_poly") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name update_nominal) (params ((slot @8+16 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 16) (ptrdata 8))) (result_ty bx[string])
       (body
        (Record_update
         ((base_slot (slot @24+16 pd0)) (base (Local (slot @8+16 pd0)))
          (copy_fields (((place @8+8 pd0) -> (place @8+8 pd0))))
          (updates (((place @0+8 pd8) (Lit (String s)))))))))
      ((id 1) (name update_poly) (params ((slot @8+16 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 16) (ptrdata 8)))
       (result_ty "{`x : string; `y : int}")
       (body
        (Record_update
         ((base_slot (slot @24+16 pd0)) (base (Local (slot @8+16 pd0)))
          (copy_fields (((place @8+8 pd0) -> (place @8+8 pd0))))
          (updates (((place @0+8 pd8) (Lit (String s)))))))))))
    (globals
     (((id 0) (name update_nominal) (layout ((bytes 8) (ptrdata 8)))
       (ty "bx[int] -> bx[string]") (kind (Function 0)))
      ((id 1) (name update_poly) (layout ((bytes 8) (ptrdata 8)))
       (ty "{`x : int; `y : int} -> {`x : string; `y : int}")
       (kind (Function 1)))))
    |}]
;;

let%expect_test "A2: captureless local recursive fn called from inside a \
                 nested closure (mono and generic)"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let test_self_in_closure (x : int) : int =
  let rec_mono (n : int) : int =
    match Int.le n 0 with
    | true -> 0
    | false -> (fun (u : unit) -> rec_mono (Int.sub n 1)) ()
  in
  let rec_poly n v =
    match Int.le n 0 with
    | true -> v
    | false -> (fun (u : unit) -> rec_poly (Int.sub n 1) v) ()
  in
  Int.add (rec_mono x) (Int.add (rec_poly x 1) (String.length (rec_poly x "hi")))
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_self_in_closure") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name test_self_in_closure) (params ((slot @8+8 pd0)))
       (frame ((bytes 96) (ptr_bitmap (0 9 11)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @32+8 pd0)))
          (args
           ((Call_direct
             ((fn 1) (tail false) (arg_slots ((slot @24+8 pd0)))
              (args ((Local (slot @8+8 pd0))))))
            (Prim_op
             ((op Int_add) (arg_slots ((slot @40+8 pd0) (slot @64+8 pd0)))
              (args
               ((Call_direct
                 ((fn 3) (tail false)
                  (arg_slots ((slot @48+8 pd0) (slot @56+8 pd0)))
                  (args ((Local (slot @8+8 pd0)) (Lit (Int 1))))))
                (Prim_op
                 ((op String_length) (arg_slots ((slot @72+8 pd8)))
                  (args
                   ((Call_direct
                     ((fn 5) (tail false)
                      (arg_slots ((slot @80+8 pd0) (slot @88+8 pd8)))
                      (args ((Local (slot @8+8 pd0)) (Lit (String hi))))))))))))))))))))
      ((id 1) (name rec_mono) (params ((slot @8+8 pd0)))
       (frame ((bytes 48) (ptr_bitmap (0 5)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @16+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_le) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Lit (Int 0)))
            ((Lit (Bool false)) =>
             (Call_indirect
              ((fn_slot (slot @40+8 pd8))
               (fn
                (Make_closure
                 ((fn 2) (placement Heap) (env ((bytes 8) (ptrdata 0)))
                  (captures
                   (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
               (arg_slot (slot @0+0 pd0)) (arg (Lit Unit)) (tail true))))))
          (exception_cases ())))))
      ((id 2) (name <fun>) (params ((slot @0+0 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_direct
         ((fn 1) (tail true) (arg_slots ((slot @8+8 pd0)))
          (args
           ((Prim_op
             ((op Int_sub) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
              (args ((Capture (place @0+8 pd0)) (Lit (Int 1))))))))))))
      ((id 3) (name rec_poly) (params ((slot @8+8 pd0) (slot @16+8 pd0)))
       (frame ((bytes 56) (ptr_bitmap (0 6)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Caller_region)) (result ((bytes 8) (ptrdata 0)))
       (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @24+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_le) (arg_slots ((slot @32+8 pd0) (slot @40+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Local (slot @16+8 pd0)))
            ((Lit (Bool false)) =>
             (Call_indirect
              ((fn_slot (slot @48+8 pd8))
               (fn
                (Make_closure
                 ((fn 4) (placement Heap) (env ((bytes 16) (ptrdata 0)))
                  (captures
                   (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0)))
                    ((src (Local (slot @16+8 pd0))) (dst (place @8+8 pd0))))))))
               (arg_slot (slot @0+0 pd0)) (arg (Lit Unit)) (tail true))))))
          (exception_cases ())))))
      ((id 4) (name <fun>) (params ((slot @0+0 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 16) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_direct
         ((fn 3) (tail true) (arg_slots ((slot @8+8 pd0) (slot @32+8 pd0)))
          (args
           ((Prim_op
             ((op Int_sub) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
              (args ((Capture (place @0+8 pd0)) (Lit (Int 1))))))
            (Capture (place @8+8 pd0))))))))
      ((id 5) (name rec_poly) (params ((slot @8+8 pd0) (slot @16+8 pd8)))
       (frame ((bytes 56) (ptr_bitmap (0 2 6)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Caller_region)) (result ((bytes 8) (ptrdata 8)))
       (result_ty string)
       (body
        (Match
         ((scrutinee_slot (slot @24+1 pd0)) (scrutinee_ty bool)
          (scrutinee
           (Prim_op
            ((op Int_le) (arg_slots ((slot @32+8 pd0) (slot @40+8 pd0)))
             (args ((Local (slot @8+8 pd0)) (Lit (Int 0)))))))
          (cases
           (((Lit (Bool true)) => (Local (slot @16+8 pd8)))
            ((Lit (Bool false)) =>
             (Call_indirect
              ((fn_slot (slot @48+8 pd8))
               (fn
                (Make_closure
                 ((fn 6) (placement Heap) (env ((bytes 16) (ptrdata 16)))
                  (captures
                   (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0)))
                    ((src (Local (slot @16+8 pd8))) (dst (place @8+8 pd8))))))))
               (arg_slot (slot @0+0 pd0)) (arg (Lit Unit)) (tail true))))))
          (exception_cases ())))))
      ((id 6) (name <fun>) (params ((slot @0+0 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0 4)))) (env ((bytes 16) (ptrdata 16)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty string)
       (body
        (Call_direct
         ((fn 5) (tail true) (arg_slots ((slot @8+8 pd0) (slot @32+8 pd8)))
          (args
           ((Prim_op
             ((op Int_sub) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
              (args ((Capture (place @0+8 pd0)) (Lit (Int 1))))))
            (Capture (place @8+8 pd8))))))))))
    (globals
     (((id 0) (name test_self_in_closure) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> int") (kind (Function 0)))))
    |}]
;;

let%expect_test "A3: generic function inside inlined generalized value gets \
                 distinct specializations per instance"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let test_gen_val_fn (u : unit) : int =
  let v =
    match None with
    | z ->
      let h x = (z, x) in
      h
  in
  let a : option[int] * int = v 1 in
  let b : option[string] * string = v "hi" in
  match (a, b) with
  | ((None, n), (None, s)) -> Int.add n (String.length s)
  | _ -> 0
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_gen_val_fn") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  let h_fns =
    List.filter (Lower.fns lower) ~f:(fun fn -> String.equal fn.name "h")
    |> List.map ~f:(fun fn -> fn.id, fn.env_layout, fn.result_ty)
  in
  print_s
    [%message
      "h specializations"
        ~_:(h_fns : (Compiled.Fn_id.t * Layout.t * Mono_type.Mono_ty.t) list)];
  [%expect
    {|
    ("h specializations"
     ((1
       ((bytes 16) (align 8) (ptr_bitmap ()) (inhabited true)
        (niche
         ((leaf (Scalar (offset 0) (scalar I8))) (start 2) (available 254)))
        (desc
         (Struct (repr Default)
          (places
           (((offset 0)
             (layout
              ((bytes 16) (align 8) (ptr_bitmap ()) (inhabited true)
               (niche
                ((leaf (Scalar (offset 0) (scalar I8))) (start 2)
                 (available 254)))
               (desc
                (Union
                 (cases
                  (((offset 0)
                    (layout
                     ((bytes 0) (align 1) (ptr_bitmap ()) (inhabited true)
                      (desc (Struct (repr Default) (places ()))))))
                   ((offset 8)
                    (layout
                     ((bytes 8) (align 8) (ptr_bitmap ()) (inhabited true)
                      (desc
                       (Struct (repr Default)
                        (places
                         (((offset 0)
                           (layout
                            ((bytes 8) (align 8) (ptr_bitmap ()) (inhabited true)
                             (desc (Scalar I64))))))))))))))
                 (discriminant (Tag (Scalar (offset 0) (scalar I8))))))))))))))
       "option[int] * int")
      (2
       ((bytes 8) (align 8) (ptr_bitmap (0)) (inhabited true)
        (niche ((leaf (Ptr (offset 0))) (start 1) (available 4095)))
        (desc
         (Struct (repr Default)
          (places
           (((offset 0)
             (layout
              ((bytes 8) (align 8) (ptr_bitmap (0)) (inhabited true)
               (niche ((leaf (Ptr (offset 0))) (start 1) (available 4095)))
               (desc
                (Union
                 (cases
                  (((offset 0)
                    (layout
                     ((bytes 0) (align 1) (ptr_bitmap ()) (inhabited true)
                      (desc (Struct (repr Default) (places ()))))))
                   ((offset 0)
                    (layout
                     ((bytes 8) (align 8) (ptr_bitmap (0)) (inhabited true)
                      (niche
                       ((leaf (Ptr (offset 0))) (start 0) (available 4096)))
                      (desc
                       (Struct (repr Default)
                        (places
                         (((offset 0)
                           (layout
                            ((bytes 8) (align 8) (ptr_bitmap (0))
                             (inhabited true)
                             (niche
                              ((leaf (Ptr (offset 0))) (start 0)
                               (available 4096)))
                             (desc Ptr)))))))))))))
                 (discriminant
                  (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                   (start 0)))))))))))))
       "option[string] * string")))
    |}]
;;

let%expect_test "A4: Quote captures Known_fn, Generic_fn, Generic_value, \
                 Outer_capture, nested quotes, Explicit and Implicit subs"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let test_quote_captures (n : int) =
  let known_mono (x : int @ global) : int @ global = Int.add x 1 in
  let rec_fn (k : int) : int =
    match Int.le k 0 with
    | true -> 0
    | false -> rec_fn (Int.sub k 1)
  in
  let poly x = (n, x) in
  let gval = None in
  let base_code = .< known_mono (rec_fn (fst (poly 1))) >. in
  let q_splice = .< .~(base_code) >. in
  let q_gval = .< (gval : option[int]) >. in
  let open_code = .< Int.add x 1 >. in
  let q_implicit = .< let x = 1 in .~(open_code) >. in
  let q_explicit_sub = .< .~(open_code).{x = Int.add n 2} >. in
  let q_nested = .< let y = 1 in .< Int.add n y >. >. in
  let q_in_closure = (fun (u : unit) -> .< Int.add n 3 >.) () in
  (q_splice, q_gval, q_implicit, q_explicit_sub, q_nested, q_in_closure)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "test_quote_captures") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name test_quote_captures) (params ((slot @8+8 pd0)))
       (frame ((bytes 88) (ptr_bitmap (0 2 3 4 5 6 7 8 9 10))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 48) (ptrdata 48)))
       (result_ty
        "<int>{fst : immut int * int -> int} * <option[int]>{} * <int>{} * <int>{} * <<int>{}>{} * <int>{}")
       (body
        (Let
         ((slot (slot @16+8 pd8))
          (body
           (Quote
            ((placement Heap) (level 0) (splices ())
             (captures
              (((name known_mono)
                (kind
                 (Generic_fn ((params (x)) (scheme "int -> int") (captures ())))))
               ((name rec_fn)
                (kind
                 (Generic_fn ((params (k)) (scheme "int -> int") (captures ())))))
               ((name poly)
                (kind
                 (Generic_fn
                  ((params (x)) (scheme "'a -> int * 'a")
                   (captures
                    (((name n)
                      (kind
                       (Value
                        ((src (Local (slot @8+8 pd0))) (is_cell false) (ty int))))))))))))))))
          (in_
           (Let
            ((slot (slot @24+8 pd8))
             (body
              (Quote
               ((placement Heap) (level 0)
                (splices (((slot @32+8 pd8) (Local (slot @16+8 pd8)))))
                (captures ()))))
             (in_
              (Let
               ((slot (slot @40+8 pd8))
                (body
                 (Quote
                  ((placement Heap) (level 0)
                   (splices
                    (((slot @48+8 pd8)
                      (Quote
                       ((placement Heap) (level 0) (splices ()) (captures ()))))))
                   (captures
                    (((name n)
                      (kind
                       (Value
                        ((src (Local (slot @8+8 pd0))) (is_cell false) (ty int))))))))))
                (in_
                 (Let
                  ((slot (slot @56+8 pd8))
                   (body
                    (Quote
                     ((placement Heap) (level 0) (splices ())
                      (captures
                       (((name n)
                         (kind
                          (Value
                           ((src (Local (slot @8+8 pd0))) (is_cell false)
                            (ty int))))))))))
                   (in_
                    (Let
                     ((slot (slot @64+8 pd8))
                      (body
                       (Call_indirect
                        ((fn_slot (slot @72+8 pd8))
                         (fn
                          (Make_closure
                           ((fn 1) (placement Region)
                            (env ((bytes 8) (ptrdata 0)))
                            (captures
                             (((src (Local (slot @8+8 pd0)))
                               (dst (place @0+8 pd0))))))))
                         (arg_slot (slot @0+0 pd0)) (arg (Lit Unit))
                         (tail false))))
                      (in_
                       (Tuple ((place @0+8 pd8) (Local (slot @24+8 pd8)))
                        ((place @8+8 pd8)
                         (Quote
                          ((placement Heap) (level 0) (splices ())
                           (captures
                            (((name gval)
                              (kind
                               (Generic_value
                                ((scheme option['a]) (captures ()))))))))))
                        ((place @16+8 pd8)
                         (Quote
                          ((placement Heap) (level 0)
                           (splices
                            (((slot @80+8 pd8)
                              (Quote
                               ((placement Heap) (level 0) (splices ())
                                (captures ()))))))
                           (captures ()))))
                        ((place @24+8 pd8) (Local (slot @40+8 pd8)))
                        ((place @32+8 pd8) (Local (slot @56+8 pd8)))
                        ((place @40+8 pd8) (Local (slot @64+8 pd8)))))))))))))))))))))
      ((id 1) (name <fun>) (params ((slot @0+0 pd0)))
       (frame ((bytes 8) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty <int>{})
       (body
        (Quote
         ((placement Heap) (level 0) (splices ())
          (captures
           (((name n)
             (kind
              (Value
               ((src (Outer_capture (place @0+8 pd0))) (is_cell false) (ty int)))))))))))))
    (globals
     (((id 0) (name test_quote_captures) (layout ((bytes 8) (ptrdata 8)))
       (ty
        "int -> <int>{fst : immut int * int -> int} * <option[int]>{} * <int>{} * <int>{} * <<int>{}>{} * <int>{}")
       (kind (Function 0)))))
    |}]
;;

let%expect_test "A5 & B2: mode-polymorphic fn with nested generalized let \
                 creates distinct mode-pinned instances"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
let outer (x : int) =
  let inner (y : int) = Box.make (Int.add x y) in
  inner x

let use_global (n : int) : box[int] = outer n

let use_local (n : int) : int =
  region_ (
    let b @ local = outer n in
    b.*
  )
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "use_global") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "use_local") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name use_global) (params ((slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Call_direct
         ((fn 1) (tail true) (arg_slots ((slot @16+8 pd0)))
          (args ((Local (slot @8+8 pd0))))))))
      ((id 1) (name outer) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0 2)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Call_indirect
         ((fn_slot (slot @16+8 pd8))
          (fn
           (Make_closure
            ((fn 2) (placement Heap) (env ((bytes 8) (ptrdata 0)))
             (captures (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
          (arg_slot (slot @24+8 pd0)) (arg (Local (slot @8+8 pd0))) (tail true)))))
      ((id 2) (name inner) (params ((slot @8+8 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Box_make
         ((placement Heap) (content ((bytes 8) (ptrdata 0)))
          (value
           (Prim_op
            ((op Int_add) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Capture (place @0+8 pd0)) (Local (slot @8+8 pd0)))))))))))
      ((id 3) (name use_local) (params ((slot @8+8 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0 2 4)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Region
         ((clear_words (2 3))
          (body
           (Let
            ((slot (slot @16+8 pd8))
             (body
              (Call_direct
               ((fn 4) (tail false) (arg_slots ((slot @24+8 pd0)))
                (args ((Local (slot @8+8 pd0)))))))
             (in_
              (Deref
               ((content ((bytes 8) (ptrdata 0))) (ptr (Local (slot @16+8 pd8)))))))))))))
      ((id 4) (name outer) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0 2)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Call_indirect
         ((fn_slot (slot @16+8 pd8))
          (fn
           (Make_closure
            ((fn 5) (placement Heap) (env ((bytes 8) (ptrdata 0)))
             (captures (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))
          (arg_slot (slot @24+8 pd0)) (arg (Local (slot @8+8 pd0))) (tail true)))))
      ((id 5) (name inner) (params ((slot @8+8 pd0)))
       (frame ((bytes 40) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8))) (result_ty box[int])
       (body
        (Box_make
         ((placement Heap) (content ((bytes 8) (ptrdata 0)))
          (value
           (Prim_op
            ((op Int_add) (arg_slots ((slot @24+8 pd0) (slot @32+8 pd0)))
             (args ((Capture (place @0+8 pd0)) (Local (slot @8+8 pd0)))))))))))))
    (globals
     (((id 0) (name use_global) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> box[int]") (kind (Function 0)))
      ((id 1) (name use_local) (layout ((bytes 8) (ptrdata 8))) (ty "int -> int")
       (kind (Function 3)))))
    |}]
;;

let%expect_test "B1: transactional rollback leaves Lower clean after error" =
  let lower, find_top, checked =
    check_and_lower
      {|
let good (x : int) : int = Int.add x 1
let calls_good (x : int) : int = good x
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "good") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  let fns_before = List.length (Lower.fns lower) in
  let globals_before = List.length (Lower.globals lower) in
  (* Build a standalone expression that first specializes [calls_good] (adding
     new fn/global entries during lowering) and then references an unbound local
     ident so lowering fails mid-flight. *)
  let calls_good_ident = find_top "calls_good" in
  let calls_good_top =
    List.find_map_exn checked.program.sccs ~f:(fun scc ->
      List.find scc.members ~f:(fun top ->
        Typed.Toplevel_ident.equal top.ident calls_good_ident))
  in
  let bogus_ident =
    Typed.Ident.create ~name:"unbound_bogus" ~stamp:999_999 ()
  in
  let dummy_loc = Loc.none in
  let mk desc ty : Typed.Expr.t =
    { desc; ty; loc = dummy_loc; made = Typed.Expr.Made.none }
  in
  let call_expr =
    mk
      (App
         ( mk (Var (Bound (Toplevel calls_good_ident), [])) calls_good_top.scheme
         , mk (Lit (Int 1L)) Type.int ))
      Type.int
  in
  let bad_expr =
    mk
      (Seq (call_expr, mk (Var (Bound (Local bogus_ident), [])) Type.int))
      Type.int
  in
  let result = Lower.compile_expr lower bad_expr in
  let fns_after = List.length (Lower.fns lower) in
  let globals_after = List.length (Lower.globals lower) in
  (* Subsequent valid specialization still works cleanly with contiguous ids. *)
  let gid =
    Lower.specialize_toplevel lower ~ident:calls_good_ident ()
    |> Or_error.ok_exn
  in
  let all_fns_valid =
    List.for_all (Lower.fns lower) ~f:(fun f ->
      Compiled.Fn_id.equal (Lower.fn lower f.id).id f.id)
  in
  print_s
    [%message
      "rollback"
        ~failed:(Result.is_error result : bool)
        (fns_before : int)
        (fns_after : int)
        (globals_before : int)
        (globals_after : int)
        ~subsequent_gid:(gid : Compiled.Global_id.t)
        ~fns_final:(List.length (Lower.fns lower) : int)
        (all_fns_valid : bool)];
  [%expect
    {|
    (rollback (failed true) (fns_before 1) (fns_after 1) (globals_before 1)
     (globals_after 1) (subsequent_gid 1) (fns_final 3) (all_fns_valid true))
    |}]
;;

let%expect_test "Or patterns share exact frame slots across branches" =
  let lower, find_top, _ =
    check_and_lower
      {|
type choice =
  | Left of int * string
  | Right of string * int

let extract (c : choice) : int =
  match c with
  | Left (n, s) | Right (s, n) -> Int.add n (String.length s)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "extract") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name extract) (params ((slot @8+24 pd24)))
       (frame ((bytes 96) (ptr_bitmap (0 1 3 4 6 8 11))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Match
         ((scrutinee_slot (slot @32+24 pd24)) (scrutinee_ty choice)
          (scrutinee (Local (slot @8+24 pd24)))
          (cases
           (((Or
              (Construct
               ((case 0)
                (discriminant
                 (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                  (start 0)))
                (args
                 (((place @8+8 pd0) (Bind (slot @56+8 pd0)))
                  ((place @16+8 pd8) (Bind (slot @64+8 pd8)))))))
              (Construct
               ((case 1)
                (discriminant
                 (Niche (leaf (Ptr (offset 0))) (untagged 1) (first 0) (last 0)
                  (start 0)))
                (args
                 (((place @0+8 pd8) (Bind (slot @64+8 pd8)))
                  ((place @8+8 pd0) (Bind (slot @56+8 pd0))))))))
             =>
             (Prim_op
              ((op Int_add) (arg_slots ((slot @72+8 pd0) (slot @80+8 pd0)))
               (args
                ((Local (slot @56+8 pd0))
                 (Prim_op
                  ((op String_length) (arg_slots ((slot @88+8 pd8)))
                   (args ((Local (slot @64+8 pd8)))))))))))))
          (exception_cases ())))))))
    (globals
     (((id 0) (name extract) (layout ((bytes 8) (ptrdata 8)))
       (ty "choice -> int") (kind (Function 0)))))
    |}]
;;

let%expect_test "Indirect over-application stays binary Call_indirect" =
  let lower, find_top, _ =
    check_and_lower
      {|
let make_f (u : unit) : int -> int -> int =
  fun (a : int) ->
    let _ = print_int a in
    fun (b : int) -> Int.add a b

let indirect_over (f : int -> int -> int) : int =
  f (let _ = print_int 1 in 10) (let _ = print_int 2 in 20)

let dynamic_over (u : unit) : int =
  (make_f ()) (let _ = print_int 1 in 10) (let _ = print_int 2 in 20)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "indirect_over") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "dynamic_over") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name indirect_over) (params ((slot @8+8 pd8)))
       (frame ((bytes 64) (ptr_bitmap (0 1 2 5)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_indirect
         ((fn_slot (slot @40+8 pd8))
          (fn
           (Call_indirect
            ((fn_slot (slot @16+8 pd8)) (fn (Local (slot @8+8 pd8)))
             (arg_slot (slot @24+8 pd0))
             (arg
              (Let
               ((slot (slot @0+0 pd0))
                (body (Prim_call ((prim print_int) (args ((Lit (Int 1)))))))
                (in_ (Lit (Int 10))))))
             (tail false))))
          (arg_slot (slot @48+8 pd0))
          (arg
           (Let
            ((slot (slot @0+0 pd0))
             (body (Prim_call ((prim print_int) (args ((Lit (Int 2)))))))
             (in_ (Lit (Int 20))))))
          (tail true)))))
      ((id 1) (name dynamic_over) (params ((slot @0+0 pd0)))
       (frame ((bytes 48) (ptr_bitmap (0 3)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Call_indirect
         ((fn_slot (slot @24+8 pd8))
          (fn
           (Call_direct
            ((fn 2) (tail false) (arg_slots ((slot @0+0 pd0) (slot @8+8 pd0)))
             (args
              ((Lit Unit)
               (Let
                ((slot (slot @0+0 pd0))
                 (body (Prim_call ((prim print_int) (args ((Lit (Int 1)))))))
                 (in_ (Lit (Int 10))))))))))
          (arg_slot (slot @32+8 pd0))
          (arg
           (Let
            ((slot (slot @0+0 pd0))
             (body (Prim_call ((prim print_int) (args ((Lit (Int 2)))))))
             (in_ (Lit (Int 20))))))
          (tail true)))))
      ((id 2) (name make_f) (params ((slot @0+0 pd0) (slot @8+8 pd0)))
       (frame ((bytes 24) (ptr_bitmap (0)))) (env ((bytes 0) (ptrdata 0)))
       (partials (Heap)) (result ((bytes 8) (ptrdata 8)))
       (result_ty "int -> int")
       (body
        (Let
         ((slot (slot @0+0 pd0))
          (body (Prim_call ((prim print_int) (args ((Local (slot @8+8 pd0)))))))
          (in_
           (Make_closure
            ((fn 3) (placement Heap) (env ((bytes 8) (ptrdata 0)))
             (captures (((src (Local (slot @8+8 pd0))) (dst (place @0+8 pd0))))))))))))
      ((id 3) (name <fun>) (params ((slot @8+8 pd0)))
       (frame ((bytes 32) (ptr_bitmap (0)))) (env ((bytes 8) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Prim_op
         ((op Int_add) (arg_slots ((slot @16+8 pd0) (slot @24+8 pd0)))
          (args ((Capture (place @0+8 pd0)) (Local (slot @8+8 pd0))))))))))
    (globals
     (((id 0) (name indirect_over) (layout ((bytes 8) (ptrdata 8)))
       (ty "(int -> int -> int) -> int") (kind (Function 0)))
      ((id 1) (name dynamic_over) (layout ((bytes 8) (ptrdata 8)))
       (ty "unit -> int") (kind (Function 1)))))
    |}]
;;

let%expect_test "Region records contiguous clear_words excluding outer locals" =
  let lower, find_top, _ =
    check_and_lower
      {|
let region_clear (s : string) : int =
  let outer_box = Box.make s in
  let n =
    region_ (
      let r1 = stack_ (Box.make "temp1") in
      let r2 = stack_ (Box.make "temp2") in
      Int.add (String.length r1.*) (String.length r2.*)
    )
  in
  Int.add n (String.length outer_box.*)
|}
  in
  ignore
    (Lower.specialize_toplevel lower ~ident:(find_top "region_clear") ()
     |> Or_error.ok_exn
     : Compiled.Global_id.t);
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name region_clear) (params ((slot @8+8 pd8)))
       (frame ((bytes 152) (ptr_bitmap (0 1 2 3 5 6 7 8 10 11 13 14 17 18))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Let
         ((slot (slot @16+8 pd8))
          (body
           (Box_make
            ((placement Region) (content ((bytes 8) (ptrdata 8)))
             (value (Local (slot @8+8 pd8))))))
          (in_
           (Let
            ((slot (slot @32+8 pd0))
             (body
              (Region
               ((clear_words (5 10))
                (body
                 (Let
                  ((slot (slot @40+8 pd8))
                   (body
                    (Box_make
                     ((placement Region) (content ((bytes 8) (ptrdata 8)))
                      (value (Lit (String temp1))))))
                   (in_
                    (Let
                     ((slot (slot @56+8 pd8))
                      (body
                       (Box_make
                        ((placement Region) (content ((bytes 8) (ptrdata 8)))
                         (value (Lit (String temp2))))))
                      (in_
                       (Prim_op
                        ((op Int_add)
                         (arg_slots ((slot @72+8 pd0) (slot @96+8 pd0)))
                         (args
                          ((Prim_op
                            ((op String_length) (arg_slots ((slot @80+8 pd8)))
                             (args
                              ((Deref
                                ((content ((bytes 8) (ptrdata 8)))
                                 (ptr (Local (slot @40+8 pd8)))))))))
                           (Prim_op
                            ((op String_length) (arg_slots ((slot @104+8 pd8)))
                             (args
                              ((Deref
                                ((content ((bytes 8) (ptrdata 8)))
                                 (ptr (Local (slot @56+8 pd8)))))))))))))))))))))))
             (in_
              (Prim_op
               ((op Int_add) (arg_slots ((slot @120+8 pd0) (slot @128+8 pd0)))
                (args
                 ((Local (slot @32+8 pd0))
                  (Prim_op
                   ((op String_length) (arg_slots ((slot @136+8 pd8)))
                    (args
                     ((Deref
                       ((content ((bytes 8) (ptrdata 8)))
                        (ptr (Local (slot @16+8 pd8)))))))))))))))))))))))
    (globals
     (((id 0) (name region_clear) (layout ((bytes 8) (ptrdata 8)))
       (ty "string -> int") (kind (Function 0)))))
    |}]
;;

let%expect_test "unsized package lowering: inline val/mut, zero-sized offset \
                 0, repack forwarding, and Package_addr"
  =
  let lower, find_top, _ =
    check_and_lower
      {|
module type PAIR_UNSIZED = sig
  type t : unsized
  val mut state : t
  val fresh : t
  val tag : int
  val read : ptr[t] @ read_only -> int
end

module type SUB_UNSIZED = sig
  type t : unsized
  val fresh : t
  val read : ptr[t] @ read_only -> int
end

type rec_s = { a : int; b : string }

let make_pair n : (module PAIR_UNSIZED) =
  (module struct
    type t = rec_s
    let mut state = { a = n; b = "st" }
    let fresh = { a = Int.add n 1; b = "fr" }
    let tag = n
    let read (p : ptr[t] @ read_only) = p.*.a
  end : PAIR_UNSIZED)

let make_unit (_ : unit) : (module SUB_UNSIZED) =
  (module struct
    type t = unit
    let fresh = ()
    let read (_ : ptr[t] @ read_only) = 7
  end : SUB_UNSIZED)

let repack_sub (p : (module PAIR_UNSIZED)) : (module SUB_UNSIZED) =
  let module M = (val p) in
  (module M : SUB_UNSIZED)

let use_addrs (p : (module PAIR_UNSIZED)) =
  let module M = (val p) in
  let ps = &M.state in
  let pf = &M.fresh in
  let pt = &M.tag in
  Int.add (M.read ps) (Int.add (M.read pf) pt.*)
|}
  in
  List.iter
    [ "make_pair"; "make_unit"; "repack_sub"; "use_addrs" ]
    ~f:(fun name ->
      ignore
        (Lower.specialize_toplevel lower ~ident:(find_top name) ()
         |> Or_error.ok_exn
         : Compiled.Global_id.t));
  print_lower lower;
  [%expect
    {|
    (fns
     (((id 0) (name make_pair) (params ((slot @8+8 pd0)))
       (frame ((bytes 104) (ptr_bitmap (0 3 5 10 12))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 8))) (result_ty "(module PAIR_UNSIZED)")
       (body
        (Let_mut
         ((slot (slot @16+16 pd16))
          (body
           (Record ((place @0+8 pd0) (Local (slot @8+8 pd0)))
            ((place @8+8 pd8) (Lit (String st)))))
          (in_
           (Let
            ((slot (slot @32+16 pd16))
             (body
              (Record
               ((place @0+8 pd0)
                (Prim_op
                 ((op Int_add) (arg_slots ((slot @48+8 pd0) (slot @56+8 pd0)))
                  (args ((Local (slot @8+8 pd0)) (Lit (Int 1)))))))
               ((place @8+8 pd8) (Lit (String fr)))))
             (in_
              (Let
               ((slot (slot @64+8 pd0)) (body (Local (slot @8+8 pd0)))
                (in_
                 (Pack
                  ((placement Heap) (pkg_layout ((bytes 64) (ptrdata 64)))
                   (slots
                    (((place @0+8 pd8)
                      (Mut_local_inline
                       ((slot (slot @16+16 pd16))
                        (trail_place (place @32+16 pd16)) (trail_addr_offset 32))))
                     ((place @8+8 pd8)
                      (Unsized_val_inline
                       ((slot (slot @72+16 pd16))
                        (trail_place (place @48+16 pd16)) (trail_addr_offset 48)
                        (expr (Local (slot @32+16 pd16))))))
                     ((place @16+8 pd0)
                      (Val
                       ((slot (slot @88+8 pd0)) (expr (Local (slot @64+8 pd0))))))
                     ((place @24+8 pd8)
                      (Val
                       ((slot (slot @96+8 pd8))
                        (expr
                         (Make_closure
                          ((fn 1) (placement Heap) (env ((bytes 0) (ptrdata 0)))
                           (captures ()))))))))))))))))))))))
      ((id 1) (name read) (params ((slot @8+8 pd8)))
       (frame ((bytes 40) (ptr_bitmap (0 1 3 4)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Field
         ((expr
           (Deref
            ((content ((bytes 16) (ptrdata 16))) (ptr (Local (slot @8+8 pd8))))))
          (place (place @0+8 pd0))))))
      ((id 2) (name make_unit) (params ((slot @0+0 pd0)))
       (frame ((bytes 16) (ptr_bitmap (0 1)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 8)))
       (result_ty "(module SUB_UNSIZED)")
       (body
        (Let
         ((slot (slot @0+0 pd0)) (body (Lit Unit))
          (in_
           (Pack
            ((placement Heap) (pkg_layout ((bytes 16) (ptrdata 16)))
             (slots
              (((place @0+8 pd8)
                (Unsized_val_inline
                 ((slot (slot @0+0 pd0)) (trail_place (place @16+0 pd0))
                  (trail_addr_offset 0) (expr (Local (slot @0+0 pd0))))))
               ((place @8+8 pd8)
                (Val
                 ((slot (slot @8+8 pd8))
                  (expr
                   (Make_closure
                    ((fn 3) (placement Heap) (env ((bytes 0) (ptrdata 0)))
                     (captures ()))))))))))))))))
      ((id 3) (name read) (params ((slot @8+8 pd8)))
       (frame ((bytes 16) (ptr_bitmap (0 1)))) (env ((bytes 0) (ptrdata 0)))
       (partials ()) (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body (Lit (Int 7))))
      ((id 4) (name repack_sub) (params ((slot @8+8 pd8)))
       (frame ((bytes 48) (ptr_bitmap (0 1 2 3 4 5))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 8))) (result_ty "(module SUB_UNSIZED)")
       (body
        (Let
         ((slot (slot @16+8 pd8)) (body (Local (slot @8+8 pd8)))
          (in_
           (Pack
            ((placement Heap) (pkg_layout ((bytes 16) (ptrdata 16)))
             (slots
              (((place @0+8 pd8)
                (Unsized_val_pkg_slot
                 ((pkg_slot (slot @24+8 pd8)) (place (place @8+8 pd8))
                  (pkg (Local (slot @16+8 pd8))))))
               ((place @8+8 pd8)
                (Val
                 ((slot (slot @32+8 pd8))
                  (expr
                   (Package_get
                    ((pkg_slot (slot @40+8 pd8)) (place (place @24+8 pd8))
                     (pkg (Local (slot @16+8 pd8))))))))))))))))))
      ((id 5) (name use_addrs) (params ((slot @8+8 pd8)))
       (frame
        ((bytes 160) (ptr_bitmap (0 1 2 3 4 5 6 7 8 10 11 12 15 16 17 19))))
       (env ((bytes 0) (ptrdata 0))) (partials ())
       (result ((bytes 8) (ptrdata 0))) (result_ty int)
       (body
        (Let
         ((slot (slot @16+8 pd8)) (body (Local (slot @8+8 pd8)))
          (in_
           (Let
            ((slot (slot @24+8 pd8))
             (body
              (Package_addr_ptr
               ((pkg_slot (slot @32+8 pd8)) (place (place @0+8 pd8))
                (pkg (Local (slot @16+8 pd8))))))
             (in_
              (Let
               ((slot (slot @40+8 pd8))
                (body
                 (Package_addr_ptr
                  ((pkg_slot (slot @48+8 pd8)) (place (place @8+8 pd8))
                   (pkg (Local (slot @16+8 pd8))))))
                (in_
                 (Let
                  ((slot (slot @56+8 pd8))
                   (body
                    (Package_addr_inline
                     ((pkg_slot (slot @64+8 pd8)) (offset 16)
                      (pkg (Local (slot @16+8 pd8))))))
                   (in_
                    (Prim_op
                     ((op Int_add)
                      (arg_slots ((slot @72+8 pd0) (slot @104+8 pd0)))
                      (args
                       ((Call_indirect
                         ((fn_slot (slot @88+8 pd8))
                          (fn
                           (Package_get
                            ((pkg_slot (slot @80+8 pd8))
                             (place (place @24+8 pd8))
                             (pkg (Local (slot @16+8 pd8))))))
                          (arg_slot (slot @96+8 pd8))
                          (arg (Local (slot @24+8 pd8))) (tail false)))
                        (Prim_op
                         ((op Int_add)
                          (arg_slots ((slot @112+8 pd0) (slot @144+8 pd0)))
                          (args
                           ((Call_indirect
                             ((fn_slot (slot @128+8 pd8))
                              (fn
                               (Package_get
                                ((pkg_slot (slot @120+8 pd8))
                                 (place (place @24+8 pd8))
                                 (pkg (Local (slot @16+8 pd8))))))
                              (arg_slot (slot @136+8 pd8))
                              (arg (Local (slot @40+8 pd8))) (tail false)))
                            (Deref
                             ((content ((bytes 8) (ptrdata 0)))
                              (ptr (Local (slot @56+8 pd8)))))))))))))))))))))))))))))
    (globals
     (((id 0) (name make_pair) (layout ((bytes 8) (ptrdata 8)))
       (ty "int -> (module PAIR_UNSIZED)") (kind (Function 0)))
      ((id 1) (name make_unit) (layout ((bytes 8) (ptrdata 8)))
       (ty "unit -> (module SUB_UNSIZED)") (kind (Function 2)))
      ((id 2) (name repack_sub) (layout ((bytes 8) (ptrdata 8)))
       (ty "(module PAIR_UNSIZED) -> (module SUB_UNSIZED)") (kind (Function 4)))
      ((id 3) (name use_addrs) (layout ((bytes 8) (ptrdata 8)))
       (ty "(module PAIR_UNSIZED) -> int") (kind (Function 5)))))
    |}]
;;

(* A literal's resume function: of [(ptr[frame], arg)], the frame its literal's. *)
let is_literal_resume (fn : Compiled.Fn.t) =
  match fn.param_tys with
  | [| TTuple [ TCon (ptr, ATy frame :: _); _ ] |]
    when Canonical_name.equal ptr Type.ptr_name ->
    (match Type.canonical_ty frame with
     | TCoroutine { frame; _ } ->
       (match Type.canonical_ty frame with
        | TFrame { id = Literal _; _ } -> true
        | _ -> false)
     | _ -> false)
  | _ -> false
;;

(* Of each function that resumes a frame, its resumes in order: [direct] calls
   of a literal's resume function (numbered among them), [indirect] calls of
   what a frame's first word holds. Then the resume functions. *)
let print_resumes lower =
  let fns = Lower.fns lower in
  let resumes = List.filter fns ~f:is_literal_resume in
  let resume_index id =
    List.find_mapi resumes ~f:(fun i (fn : Compiled.Fn.t) ->
      Option.some_if (Compiled.Fn_id.equal fn.id id) i)
  in
  let name (fn : Compiled.Fn.t) =
    match resume_index fn.id with
    | Some i -> sprintf "resume#%d" i
    | None -> fn.name
  in
  let ids =
    List.map fns ~f:(fun (fn : Compiled.Fn.t) ->
      [%sexp (fn.id : Compiled.Fn_id.t)], fn)
  in
  let rec calls (sexp : Sexp.t) =
    match sexp with
    | Atom _ -> []
    | List (Atom "Call_direct" :: (List fields :: _ as rest)) ->
      let here =
        List.find_map fields ~f:(function
          | List [ Atom "fn"; id ] ->
            List.Assoc.find ids id ~equal:Sexp.equal
            |> Option.bind ~f:(fun (fn : Compiled.Fn.t) ->
              Option.map (resume_index fn.id) ~f:(fun i ->
                Sexp.List [ Atom "direct"; Atom (sprintf "resume#%d" i) ]))
          | _ -> None)
      in
      Option.to_list here @ List.concat_map rest ~f:calls
    | List (Atom "Call_indirect" :: (List fields :: _ as rest)) ->
      let here =
        List.find_map fields ~f:(function
          | List [ Atom "fn"; List (Atom "Deref" :: _) ] ->
            Some (Sexp.Atom "indirect")
          | _ -> None)
      in
      Option.to_list here @ List.concat_map rest ~f:calls
    | List items -> List.concat_map items ~f:calls
  in
  List.iter fns ~f:(fun (fn : Compiled.Fn.t) ->
    match calls (Pretty.expr fn.body) with
    | [] -> ()
    | calls -> print_s [%sexp (name fn : string), (calls : Sexp.t list)]);
  List.iteri resumes ~f:(fun i (fn : Compiled.Fn.t) ->
    print_s
      [%sexp
        (sprintf "resume#%d" i : string)
        , (fn.param_tys : Mono_type.Mono_ty.t array)])
;;

let lower_resumes source ~mains =
  let lower, find_top, _ = check_and_lower source in
  List.iter mains ~f:(fun main ->
    ignore
      (Lower.specialize_toplevel lower ~ident:(find_top main) ()
       |> Or_error.ok_exn
       : Compiled.Global_id.t));
  print_resumes lower
;;

let%expect_test "a frame of a known literal is resumed by a direct call" =
  lower_resumes
    ~mains:[ "main" ]
    {|
let mk (n : int) = fun (x : int) =>
  let y = yield (Int.add x n) in
  Int.add y n

let main _ =
  let mut c = mk 1 in
  let _ = c 2 in
  let r = resume (&c) 3 in
  r
|};
  [%expect
    {|
    (prelude.resume_frame ((direct resume#0)))
    (resume#0 ("ptr[(int =[int]=> int)[<coroutine at t.stag:2:19-4:13>]] * int"))
    |}]
;;

let%expect_test "a resume lowered before its literal is a direct call" =
  (* [resume_first]'s resume, in [step], is lowered before [mk]'s literal, which
     it assigns after. *)
  lower_resumes
    ~mains:[ "resume_first" ]
    {|
let step c = resume c 1

let mk (n : int) = fun (x : int) =>
  let y = yield (Int.add x n) in
  Int.add y n

let resume_first c =
  let r = step c in
  (match false with
   | true -> c.* <- mk 1
   | false -> ());
  r
|};
  [%expect
    {|
    (prelude.resume_frame ((direct resume#0)))
    (resume#0 ("ptr[(int =[int]=> int)[<coroutine at t.stag:4:19-6:13>]] * int"))
    |}]
;;

let%expect_test "a sealed frame is resumed by a direct call" =
  lower_resumes
    ~mains:[ "main" ]
    {|
module M : sig
  val mk : int -> (int =[int]=> int)[_]
end = struct
  let mk (n : int) = fun (x : int) => yield (Int.add x n); n
end

let main _ =
  let mut c = M.mk 1 in
  let _ = c 2 in
  c 3
|};
  [%expect
    {|
    (prelude.resume_frame ((direct resume#0)))
    (resume#0 ("ptr[(int =[int]=> int)[<coroutine at t.stag:5:21-60>]] * int"))
    |}]
;;

let%expect_test "yield_from and a user combinator resume by direct calls" =
  lower_resumes
    ~mains:[ "main" ]
    {|
type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

implicit module Fuse_co
  ['a, 'b]
  {A : Coroutine with type t = 'a}
  {B : Coroutine with type t = 'b with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse['a, 'b]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse['a, 'b]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    match c.*.in_second with
    | false ->
      (match A.resume (&c.*.a) x with
       | Yield y -> Yield y
       | Return _ ->
         c.*.in_second <- true;
         B.resume (&c.*.b) x)
    | true -> B.resume (&c.*.b) x
end

let count (from : int) (upto : int) = fun (_ : unit) =>
  let loop i =
    match Int.lt i upto with
    | true -> yield i; loop (Int.add i 1)
    | false -> "end"
  in
  loop from

let outer = fun (_ : unit) =>
  let mut f = { a = count 0 2; b = count 10 12; in_second = false } in
  let r = yield_from (&f) () in
  let s = yield_from (count 3 4) () in
  String.append r s

let main _ =
  let mut o = outer in
  o ()
|};
  [%expect
    {|
    (resume#0 ((direct resume#1)))
    (prelude.resume_frame ((direct resume#1)))
    (prelude.resume_frame ((direct resume#0)))
    (resume#0
     ("ptr[(unit =[int]=> string)[<coroutine at t.stag:37:12-41:19>]] * unit"))
    (resume#1
     ("ptr[(unit =[int]=> string)[<coroutine at t.stag:29:38-35:11>]] * unit"))
    |}]
;;

let%expect_test "an erased frame is resumed through its first word" =
  lower_resumes
    ~mains:[ "main" ]
    {|
module type Gen = sig
  type k : unsized
  val co : ptr[(unit =[int]=> unit)[k]]
end

let pack (n : int) : (module Gen) =
  (module struct
    let co = Ptr.make (fun (_ : unit) => yield n; yield (Int.add n 1); ())
  end : Gen)

let main _ =
  let module G = (val pack 5) in
  let _ = G.co () in
  resume G.co ()
|};
  [%expect
    {|
    (prelude.resume_frame (indirect))
    (resume#0
     ("ptr[(unit =[int]=> unit)[<coroutine at t.stag:9:22-74>]] * unit"))
    |}]
;;

let%expect_test "a frame resuming a frame of its own literal" =
  (* [a]'s literal resumes [child] at the modes of [a]'s result, which [a]'s
     [let] generalises and its frame does not take: it is resumed through its
     frame. [b]'s literal holds only what its frame takes. *)
  lower_resumes
    ~mains:[ "main" ]
    {|
let a (n : int) = fun (_ : unit) =>
  let child = Box.make (a (Int.sub n 1)) in
  match Int.equal n 0 with
  | true -> 0
  | false -> yield n; yield_from (Ptr.make child.*) ()

let b (n : int) = fun (_ : unit) =>
  let mut inner = fun (_ : unit) => yield n; n in
  let _ = inner () in
  yield_from (&inner) ()

let main _ =
  let mut c = a 2 in
  let mut d = b 3 in
  let _ = d () in
  c ()
|};
  [%expect
    {|
    (resume#0 (indirect))
    (resume#1 ((direct resume#2)))
    (prelude.resume_frame ((direct resume#2)))
    (prelude.resume_frame ((direct resume#1)))
    (prelude.resume_frame (indirect))
    (resume#0
     ("ptr[(unit =[int]=> int)[<coroutine at t.stag:2:18-6:54>]] * unit"))
    (resume#1
     ("ptr[(unit =[int]=> int)[<coroutine at t.stag:8:18-11:24>]] * unit"))
    (resume#2 ("ptr[(unit =[int]=> int)[<coroutine at t.stag:9:18-46>]] * unit"))
    |}]
;;

let%expect_test "literals that do not resume by type" =
  (* [make]'s literal captures a polymorphic local, instantiated where its frame
     is made; [sized]'s code depends on ['a], which its frame does not take. *)
  lower_resumes
    ~mains:[ "main" ]
    {|
let make (v : 'a) (k : int) =
  let tag (y : 'b) = (y, v, k) in
  fun (_ : unit) =>
    yield k;
    match tag 0 with
    | (_, w, k2) -> (w, k2)

let sized (x : 'a) =
  fun (_ : unit) => yield (Stag.Layout.size_of (type 'a : Stag.Type.t['a])); 0

let main _ =
  let mut a = make "first" 5 in
  let mut i = sized 1 in
  let mut s = sized "s" in
  let _ = a () in
  let _ = i () in
  s ()
|};
  [%expect
    {|
    (prelude.resume_frame (indirect))
    (prelude.resume_frame (indirect))
    (resume#0
     ("ptr[(unit =[int]=> string * int)[<coroutine at t.stag:4:2-7:27>]] * unit"))
    (resume#1 ("ptr[(unit =[int]=> int)[<coroutine at t.stag:10:2-78>]] * unit"))
    (resume#2 ("ptr[(unit =[int]=> int)[<coroutine at t.stag:10:2-78>]] * unit"))
    |}]
;;

let%expect_test "a frame of a sized abstract type is resumed by a direct call" =
  lower_resumes
    ~mains:[ "main" ]
    {|
module M : sig
  type k
  val mk : unit -> (unit =[int]=> int)[k]
end = struct
  let mk (_ : unit) = fun (_ : unit) => yield 1; 2
end

let main _ =
  let mut c = M.mk () in
  let _ = c () in
  c ()
|};
  [%expect
    {|
    (prelude.resume_frame ((direct resume#0)))
    (resume#0 ("ptr[(unit =[int]=> int)[<coroutine at t.stag:6:22-50>]] * unit"))
    |}]
;;
