open! Import

let empty_program fn : Core_ir.Program.t =
  let entry_fn =
    { Core_ir.Fn.id = Core_ir.Fn_id.of_int 1
    ; name = "entry"
    ; params = []
    ; ret = None
    ; scalar_slots = [||]
    ; frame = None
    ; exn_slots = 0
    ; export = None
    ; entry = Core_ir.Block_id.of_int 0
    ; blocks =
        [| { id = Core_ir.Block_id.of_int 0
           ; params = []
           ; instrs = [||]
           ; term = Return None
           }
        |]
    }
  in
  Core_ir.Program.of_arrays
    ~statics:[||]
    ~globals:[||]
    ~exn_names:[||]
    ~externs:[||]
    ~functions:[| fn; entry_fn |]
    ~init_fns:[]
    ~entry_fn:(Some (Core_ir.Fn_id.of_int 1))
;;

let v i = Core_ir.Vreg.of_int i
let bb i = Core_ir.Block_id.of_int i

let check_err label prog =
  match Core_ir.Verify.check_program prog with
  | Ok () -> printf "%s: UNEXPECTED OK\n" label
  | Error err ->
    let first_line =
      Error.to_string_hum err |> String.split_lines |> List.hd_exn
    in
    printf "%s: ERR %s\n" label first_line
;;

let%expect_test "Verify rejects malformed SSA, dominators, types, bounds, and \
                 terminators"
  =
  (* 1. Use before def in same block *)
  check_err
    "use_before_def"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = Some I64
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 1, I64); op = Neg (v 0) }
                   ; { dst = Some (v 0, I64); op = Const_i64 1L }
                  |]
              ; term = Return (Some (v 1))
              }
           |]
       });
  (* 2. Non-dominating def across diamond CFG *)
  check_err
    "non_dominating_def"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I8 ]
       ; ret = Some I64
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term =
                  Branch
                    { cond = v 0
                    ; then_ = bb 1
                    ; then_args = []
                    ; else_ = bb 2
                    ; else_args = []
                    }
              }
            ; { id = bb 1
              ; params = []
              ; instrs = [| { dst = Some (v 1, I64); op = Const_i64 10L } |]
              ; term = Jump { target = bb 3; args = [] }
              }
            ; { id = bb 2
              ; params = []
              ; instrs = [||]
              ; term = Jump { target = bb 3; args = [] }
              }
            ; { id = bb 3
              ; params = []
              ; instrs = [||]
              ; term = Return (Some (v 1))
              }
           |]
       });
  (* 3. Duplicate VReg definition *)
  check_err
    "duplicate_vreg"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 0, I64); op = Const_i64 1L }
                   ; { dst = Some (v 0, I64); op = Const_i64 2L }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 4. Type mismatch on Binop *)
  check_err
    "binop_type_mismatch"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = Some I64
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 0, I64); op = Const_i64 1L }
                   ; { dst = Some (v 1, I8); op = Const_i8 2 }
                   ; { dst = Some (v 2, I64)
                     ; op = Binop { op = Add; lhs = v 0; rhs = v 1 }
                     }
                  |]
              ; term = Return (Some (v 2))
              }
           |]
       });
  (* 5. Type mismatch on Store *)
  check_err
    "store_type_mismatch"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, Ptr Raw; v 1, I8 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = None
                     ; op =
                         Store { ptr = v 0; offset = 0; value = v 1; ty = I64 }
                     }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 6. Type mismatch on Branch cond *)
  check_err
    "branch_cond_type"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I64 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term =
                  Branch
                    { cond = v 0
                    ; then_ = bb 0
                    ; then_args = []
                    ; else_ = bb 0
                    ; else_args = []
                    }
              }
           |]
       });
  (* 7. Block arg count mismatch *)
  check_err
    "block_arg_count"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term = Jump { target = bb 1; args = [] }
              }
            ; { id = bb 1
              ; params = [ v 0, I64 ]
              ; instrs = [||]
              ; term = Return None
              }
           |]
       });
  (* 8. Block arg type mismatch *)
  check_err
    "block_arg_type"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I8 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term = Jump { target = bb 1; args = [ v 0 ] }
              }
            ; { id = bb 1
              ; params = [ v 1, I64 ]
              ; instrs = [||]
              ; term = Return None
              }
           |]
       });
  (* 9. Frame_addr in function without frame *)
  check_err
    "frame_addr_without_frame"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [| { dst = Some (v 0, Ptr Raw); op = Frame_addr } |]
              ; term = Return None
              }
           |]
       });
  (* 10. Out-of-bounds Scalar_slot *)
  check_err
    "oob_scalar_slot"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 0, Ptr Raw)
                     ; op = Scalar_slot_addr (Core_ir.Scalar_slot.of_int 0)
                     }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 11. Mismatched Return type *)
  check_err
    "return_type_mismatch"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I8 ]
       ; ret = Some I64
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term = Return (Some (v 0))
              }
           |]
       });
  (* 12. Missing Return value *)
  check_err
    "missing_return_val"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = Some I64
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
       });
  (* 13. Out-of-bounds Clear_region_ptrs *)
  check_err
    "oob_clear_region_ptrs"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = Some { bytes = 16; ptr_bitmap = Bitmap.all_ones 2 }
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = None
                     ; op = Clear_region_ptrs { first_word = 1; count = 2 }
                     }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 14. Duplicate Switch case *)
  check_err
    "dup_switch_case"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I64 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term =
                  Switch
                    { scrutinee = v 0
                    ; cases = [ 1L, bb 1, []; 1L, bb 1, [] ]
                    ; default = bb 1
                    ; default_args = []
                    }
              }
            ; { id = bb 1; params = []; instrs = [||]; term = Return None }
           |]
       });
  (* 15. Non-empty entry block params *)
  check_err
    "entry_block_params"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = [ v 0, I64 ]
              ; instrs = [||]
              ; term = Return None
              }
           |]
       });
  (* 16. Same-block use-before-def in unreachable block *)
  check_err
    "unreachable_use_before_def"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0; params = []; instrs = [||]; term = Return None }
            ; { id = bb 1
              ; params = []
              ; instrs =
                  [| { dst = Some (v 1, I64); op = Neg (v 0) }
                   ; { dst = Some (v 0, I64); op = Const_i64 1L }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 17. Global_addr on global with 0 bytes *)
  check_err
    "global_addr_zero"
    (let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; frame = None
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Global_addr (Core_ir.Global_id.of_int 0)
                       }
                    |]
                ; term = Return None
                }
             |]
         }
     in
     { base with
       globals =
         Core_ir.Global_id.Map.singleton
           (Core_ir.Global_id.of_int 0)
           { Core_ir.Global.id = Core_ir.Global_id.of_int 0
           ; name = "empty"
           ; bytes = 0
           ; align = 1
           ; ptr_bitmap = Bitmap.empty
           ; mutable_ = false
           ; init = Zero
           }
     });
  (* 18. Scanned static referencing non-Type_desc header_desc *)
  check_err
    "bad_header_desc"
    (let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; frame = None
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
         }
     in
     let s0 = Core_ir.Static_id.of_int 0 in
     let s1 = Core_ir.Static_id.of_int 1 in
     { base with
       statics =
         Core_ir.Static_id.Map.of_alist_exn
           [ s0, { Core_ir.Static_data.id = s0; kind = Bytes "not a desc" }
           ; ( s1
             , { Core_ir.Static_data.id = s1
               ; kind =
                   Scanned
                     { words =
                         Array.create
                           ~len:52
                           (Core_ir.Static_data.Word.Int64 0L)
                     ; ptr_bitmap = Bitmap.single 0
                     ; header_desc = Some s0
                     }
               } )
           ]
     });
  (* 19. No-op Addr_space_cast *)
  check_err
    "noop_addrspace_cast"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, Ptr Raw ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 1, Ptr Raw)
                     ; op = Addr_space_cast { value = v 0; to_ = Raw }
                     }
                  |]
              ; term = Return None
              }
           |]
       });
  (* 20. Switch case out of range for I8 *)
  check_err
    "switch_i8_oob"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I8 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term =
                  Switch
                    { scrutinee = v 0
                    ; cases = [ 256L, bb 1, [] ]
                    ; default = bb 1
                    ; default_args = []
                    }
              }
            ; { id = bb 1; params = []; instrs = [||]; term = Return None }
           |]
       });
  (* 21. Switch duplicate modulo I8 width (-1L == 255L mod 256) *)
  check_err
    "switch_i8_dup_mod"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = [ v 0, I8 ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs = [||]
              ; term =
                  Switch
                    { scrutinee = v 0
                    ; cases = [ -1L, bb 1, []; 255L, bb 1, [] ]
                    ; default = bb 1
                    ; default_args = []
                    }
              }
            ; { id = bb 1; params = []; instrs = [||]; term = Return None }
           |]
       });
  (* 22. Tail_call passing a VReg derived from Scalar_slot_addr via Ptr_add *)
  check_err
    "tail_call_escapes_scalar_slot"
    (let callee : Core_ir.Fn.t =
       { id = Core_ir.Fn_id.of_int 2
       ; name = "callee"
       ; params = [ v 0, Ptr Raw ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
       }
     in
     let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [| { bytes = 16; align = 8 } |]
         ; frame = None
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Scalar_slot_addr (Core_ir.Scalar_slot.of_int 0)
                       }
                     ; { dst = Some (v 1, I64); op = Const_i64 8L }
                     ; { dst = Some (v 2, Ptr Raw)
                       ; op = Ptr_add { ptr = v 0; offset = v 1 }
                       }
                    |]
                ; term =
                    Tail_call
                      { callee = Direct (Core_ir.Fn_id.of_int 2)
                      ; args = [ v 2 ]
                      }
                }
             |]
         }
     in
     { base with
       functions = Map.add_exn base.functions ~key:callee.id ~data:callee
     });
  (* 23. Tail_call passing a VReg derived from Frame_addr via Addr_space_cast *)
  check_err
    "tail_call_escapes_frame_addr"
    (let callee : Core_ir.Fn.t =
       { id = Core_ir.Fn_id.of_int 2
       ; name = "callee"
       ; params = [ v 0, Ptr Gc ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
       }
     in
     let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; frame = Some { bytes = 8; ptr_bitmap = Bitmap.single 0 }
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw); op = Frame_addr }
                     ; { dst = Some (v 1, Ptr Gc)
                       ; op = Addr_space_cast { value = v 0; to_ = Gc }
                       }
                    |]
                ; term =
                    Tail_call
                      { callee = Direct (Core_ir.Fn_id.of_int 2)
                      ; args = [ v 1 ]
                      }
                }
             |]
         }
     in
     { base with
       functions = Map.add_exn base.functions ~key:callee.id ~data:callee
     });
  (* 24. Tail_call passing a VReg derived from Exn_slot_addr *)
  check_err
    "tail_call_escapes_exn_slot"
    (let callee : Core_ir.Fn.t =
       { id = Core_ir.Fn_id.of_int 2
       ; name = "callee"
       ; params = [ v 0, Ptr Raw ]
       ; ret = None
       ; scalar_slots = [||]
       ; frame = None
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
       }
     in
     let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; frame = None
         ; exn_slots = 1
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Exn_slot_addr (Core_ir.Exn_slot.of_int 0)
                       }
                    |]
                ; term =
                    Tail_call
                      { callee = Direct (Core_ir.Fn_id.of_int 2)
                      ; args = [ v 0 ]
                      }
                }
             |]
         }
     in
     { base with
       functions = Map.add_exn base.functions ~key:callee.id ~data:callee
     });
  [%expect
    {|
    use_before_def: ERR ("Core_ir.Verify: Vreg use not dominated by definition" (fn_ctx "fn f (fn0)")
    non_dominating_def: ERR ("Core_ir.Verify: Vreg use not dominated by definition" (fn_ctx "fn f (fn0)")
    duplicate_vreg: ERR ("Core_ir.Verify: duplicate Vreg definition" (fn_ctx "fn f (fn0)") (v 0))
    binop_type_mismatch: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0#2") (expected I64)
    store_type_mismatch: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0#0") (expected I64)
    branch_cond_type: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0 term") (expected I8)
    block_arg_count: ERR ("Core_ir.Verify: argument count mismatch" (ctx "fn f (fn0) bb0 term")
    block_arg_type: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0 term") (expected I64)
    frame_addr_without_frame: ERR ("Core_ir.Verify: frame_addr in function without frame"
    oob_scalar_slot: ERR ("Core_ir.Verify: out of bounds" (what "fn f (fn0) bb0#0") (idx 0) (len 0))
    return_type_mismatch: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0 term") (expected I64)
    missing_return_val: ERR ("Core_ir.Verify: missing return value" (ctx "fn f (fn0) bb0 term")
    oob_clear_region_ptrs: ERR ("Core_ir.Verify: clear_region_ptrs out of bounds" (ctx "fn f (fn0) bb0#0")
    dup_switch_case: ERR ("Core_ir.Verify: duplicate switch case" (ctx "fn f (fn0) bb0 term")
    entry_block_params: ERR ("Core_ir.Verify: entry block must not have parameters" (fn_ctx "fn f (fn0)")
    unreachable_use_before_def: ERR ("Core_ir.Verify: Vreg use not dominated by definition" (fn_ctx "fn f (fn0)")
    global_addr_zero: ERR ("Core_ir.Verify: global_addr on global with 0 bytes"
    bad_header_desc: ERR ("Core_ir.Verify: type_desc mismatch" (what "static s1") (sid 0)
    noop_addrspace_cast: ERR ("Core_ir.Verify: no-op addrspace_cast" (ctx "fn f (fn0) bb0#0")
    switch_i8_oob: ERR ("Core_ir.Verify: switch case out of range for scrutinee type"
    switch_i8_dup_mod: ERR ("Core_ir.Verify: duplicate switch case" (ctx "fn f (fn0) bb0 term")
    tail_call_escapes_scalar_slot: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    tail_call_escapes_frame_addr: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    tail_call_escapes_exn_slot: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    |}]
;;

let%expect_test "tail transfers preserve local address provenance through \
                 integers"
  =
  let id = Core_ir.Fn_id.of_int 0 in
  let instr i ty op : Core_ir.Instr.t = { dst = Some (v i, ty); op } in
  let program ?(callee = Core_ir.Instr.Callee.Direct id) ptr word =
    empty_program
      { id
      ; name = "f"
      ; params = [ v 0, Ptr Raw; v 1, I64 ]
      ; ret = None
      ; scalar_slots = [||]
      ; frame = Some { bytes = 16; ptr_bitmap = Bitmap.single 0 }
      ; exn_slots = 0
      ; export = None
      ; entry = bb 0
      ; blocks =
          [| { id = bb 0
             ; params = []
             ; instrs =
                 [| instr 2 (Ptr Raw) Frame_addr
                  ; instr 3 I64 (Ptr_to_int (v 2))
                  ; instr
                      4
                      (Ptr Raw)
                      (Int_to_ptr { value = v 3; addr_space = Raw })
                  ; instr 5 I64 (Const_i64 8L)
                  ; instr 6 I64 (Binop { op = Add; lhs = v 5; rhs = v 3 })
                 |]
             ; term = Jump { target = bb 1; args = [ v 6 ] }
             }
           ; { id = bb 1
             ; params = [ v 7, I64 ]
             ; instrs =
                 [| instr 8 (Ptr Raw) (Null_ptr Raw)
                  ; instr 9 (Ptr Raw) (Ptr_add { ptr = v 8; offset = v 7 })
                  ; instr 10 I32 (Trunc { value = v 7; to_ = I32 })
                  ; instr 11 I64 (Zext { value = v 10; to_ = I64 })
                  ; instr 12 I64 (Ptr_to_int (v 0))
                  ; instr
                      13
                      (Ptr Raw)
                      (Int_to_ptr { value = v 12; addr_space = Raw })
                  ; { dst = None
                    ; op =
                        Store { ptr = v 2; offset = 8; value = v 1; ty = I64 }
                    }
                  ; instr 14 I64 (Load { ptr = v 2; offset = 8; ty = I64 })
                 |]
             ; term = Tail_call { callee; args = [ v ptr; v word ] }
             }
          |]
      }
  in
  check_err "roundtrip" (program 4 1);
  check_err "integer_arg" (program 0 3);
  check_err "block_and_offset" (program 9 1);
  check_err "narrow_and_extend" (program 0 11);
  check_err
    "indirect_target"
    (program ~callee:(Indirect { fn_ptr = v 4; ret_ty = None }) 0 1);
  Core_ir.Verify.check_program (program 13 14) |> Or_error.ok_exn;
  print_endline "nonlocal roundtrip and frame contents: OK";
  [%expect
    {|
    roundtrip: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    integer_arg: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    block_and_offset: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    narrow_and_extend: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    indirect_target: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    nonlocal roundtrip and frame contents: OK
    |}]
;;

let%expect_test "local addresses cannot escape via returns or spilled words" =
  let id = Core_ir.Fn_id.of_int 0 in
  let instr i ty op : Core_ir.Instr.t = { dst = Some (v i, ty); op } in
  let void op : Core_ir.Instr.t = { dst = None; op } in
  let slot = Core_ir.Scalar_slot.of_int 0 in
  let store ptr offset value =
    void (Store { ptr = v ptr; offset; value = v value; ty = I64 })
  in
  let copy dst = void (Memcpy { dst = v dst; src = v 7; bytes = v 5 }) in
  let load ptr offset = instr 8 I64 (Load { ptr = v ptr; offset; ty = I64 }) in
  let tail : Core_ir.Terminator.t =
    Tail_call { callee = Direct id; args = [ v 0; v 8 ] }
  in
  let program ops term =
    empty_program
      { id
      ; name = "f"
      ; params = [ v 0, Ptr Raw; v 1, I64 ]
      ; ret = Some (Ptr Raw)
      ; scalar_slots = [| { bytes = 16; align = 8 } |]
      ; frame = Some { bytes = 16; ptr_bitmap = Bitmap.single 0 }
      ; exn_slots = 0
      ; export = None
      ; entry = bb 0
      ; blocks =
          [| { id = bb 0
             ; params = []
             ; instrs =
                 [| instr 2 (Ptr Raw) Frame_addr
                  ; instr 3 I64 (Ptr_to_int (v 2))
                  ; instr 4 (Ptr Raw) (Scalar_slot_addr slot)
                  ; instr 5 I64 (Const_i64 8L)
                  ; instr 6 (Ptr Raw) (Ptr_add { ptr = v 4; offset = v 5 })
                  ; store 4 0 1
                  ; store 6 0 3
                 |]
             ; term = Jump { target = bb 1; args = [] }
             }
           ; { id = bb 1
             ; params = []
             ; instrs =
                 Array.of_list
                   (instr 7 (Ptr Raw) (Ptr_add { ptr = v 4; offset = v 5 })
                    :: ops)
             ; term
             }
          |]
      }
  in
  check_err "return_frame" (program [] (Return (Some (v 2))));
  check_err "spill_reload_tail" (program [ load 4 8 ] tail);
  let ret : Core_ir.Terminator.t = Return (Some (v 0)) in
  check_err "write_to_caller" (program [ store 0 0 3 ] ret);
  check_err "copy_to_caller" (program [ copy 0 ] ret);
  check_err
    "copy_reload_return"
    (program
       [ copy 2
       ; load 2 0
       ; instr 9 (Ptr Raw) (Int_to_ptr { value = v 8; addr_space = Raw })
       ]
       (Return (Some (v 9))));
  check_err
    "partial_overwrite"
    (program
       [ instr 9 I32 (Const_i32 0l)
       ; void (Store { ptr = v 7; offset = 0; value = v 9; ty = I32 })
       ; load 4 8
       ]
       tail);
  List.iter
    [ [ load 4 0 ]
    ; [ store 4 8 1; load 7 0 ]
    ; [ copy 2; store 2 8 1; load 2 8 ]
    ; [ void (Memzero { dst = v 7; bytes = v 5 }); load 4 8 ]
    ; [ void (Memcpy { dst = v 7; src = v 4; bytes = v 5 }); load 4 8 ]
    ]
    ~f:(fun ops ->
      Core_ir.Verify.check_program (program ops tail) |> Or_error.ok_exn);
  print_endline "disjoint and overwritten fields: OK";
  [%expect
    {|
    return_frame: ERR ("Core_ir.Verify: local address escapes function" (ctx "fn f (fn0) bb1 term")
    spill_reload_tail: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    write_to_caller: ERR ("Core_ir.Verify: local address may escape via write to untracked memory"
    copy_to_caller: ERR ("Core_ir.Verify: local address may escape via write to untracked memory"
    copy_reload_return: ERR ("Core_ir.Verify: local address escapes function" (ctx "fn f (fn0) bb1 term")
    partial_overwrite: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    disjoint and overwritten fields: OK
    |}]
;;

let%expect_test "check_freestanding rejects managed statics, exn_names, and GC \
                 pointer ops"
  =
  let freestanding_prog
    ?(statics = [||])
    ?(globals = [||])
    ?(exn_names = [||])
    fn
    : Core_ir.Program.t
    =
    Core_ir.Program.of_arrays
      ~statics
      ~globals
      ~exn_names
      ~externs:[||]
      ~functions:[| fn |]
      ~init_fns:[]
      ~entry_fn:None
  in
  let simple_fn ?(params = []) ?frame instrs : Core_ir.Fn.t =
    { id = Core_ir.Fn_id.of_int 0
    ; name = "f"
    ; params
    ; ret = None
    ; scalar_slots = [||]
    ; frame
    ; exn_slots = 0
    ; export = None
    ; entry = bb 0
    ; blocks = [| { id = bb 0; params = []; instrs; term = Return None } |]
    }
  in
  let check_fs label prog =
    Or_error.ok_exn (Core_ir.Verify.check_program prog);
    match Core_ir.Verify.check_freestanding prog with
    | Ok () -> printf "%s: OK\n" label
    | Error err ->
      let first_line =
        Error.to_string_hum err |> String.split_lines |> List.hd_exn
      in
      printf "%s: ERR %s\n" label first_line
  in
  (* Valid freestanding program with C_string, Zero_buf, Null_ptr Raw,
     Int_to_ptr Raw *)
  check_fs
    "valid_freestanding"
    (freestanding_prog
       ~statics:
         [| { id = Core_ir.Static_id.of_int 0; kind = C_string "ok" }
          ; { id = Core_ir.Static_id.of_int 1; kind = Zero_buf 16 }
         |]
       (simple_fn
          ~params:[ v 0, I64 ]
          [| { dst = Some (v 1, Ptr Raw); op = Null_ptr Raw }
           ; { dst = Some (v 2, Ptr Raw)
             ; op = Int_to_ptr { value = v 0; addr_space = Raw }
             }
          |]));
  check_fs
    "static_bytes"
    (freestanding_prog
       ~statics:[| { id = Core_ir.Static_id.of_int 0; kind = Bytes "hi" } |]
       (simple_fn [||]));
  check_fs
    "static_scanned"
    (freestanding_prog
       ~statics:
         [| { id = Core_ir.Static_id.of_int 0
            ; kind =
                Scanned
                  { words = [| Int64 0L |]
                  ; ptr_bitmap = Bitmap.empty
                  ; header_desc = None
                  }
            }
         |]
       (simple_fn [||]));
  check_fs
    "exn_names"
    (freestanding_prog ~exn_names:[| "Division_by_zero" |] (simple_fn [||]));
  check_fs
    "global_with_ptrs"
    (freestanding_prog
       ~globals:
         [| { id = Core_ir.Global_id.of_int 0
            ; name = "g"
            ; bytes = 8
            ; align = 8
            ; ptr_bitmap = Bitmap.single 0
            ; mutable_ = false
            ; init = Zero
            }
         |]
       (simple_fn
          [| { dst = Some (v 0, Ptr Raw)
             ; op = Global_addr (Core_ir.Global_id.of_int 0)
             }
          |]));
  check_fs
    "frame_with_ptrs"
    (freestanding_prog
       (simple_fn
          ~frame:{ bytes = 8; ptr_bitmap = Bitmap.single 0 }
          [| { dst = Some (v 0, Ptr Raw); op = Frame_addr } |]));
  check_fs
    "addr_space_cast"
    (freestanding_prog
       (simple_fn
          ~params:[ v 0, Ptr Raw ]
          [| { dst = Some (v 1, Ptr Gc)
             ; op = Addr_space_cast { value = v 0; to_ = Gc }
             }
          |]));
  check_fs
    "null_ptr_gc"
    (freestanding_prog
       (simple_fn [| { dst = Some (v 0, Ptr Gc); op = Null_ptr Gc } |]));
  check_fs
    "int_to_ptr_gc"
    (freestanding_prog
       (simple_fn
          ~params:[ v 0, I64 ]
          [| { dst = Some (v 1, Ptr Gc)
             ; op = Int_to_ptr { value = v 0; addr_space = Gc }
             }
          |]));
  [%expect
    {|
    valid_freestanding: OK
    static_bytes: ERR ("Freestanding verification failed: managed static data not allowed" (id 0))
    static_scanned: ERR ("Freestanding verification failed: managed static data not allowed" (id 0))
    exn_names: ERR ("Freestanding verification failed: exception names table not allowed"
    global_with_ptrs: ERR ("Freestanding verification failed: global contains traced GC pointers"
    frame_with_ptrs: ERR ("Freestanding verification failed: function uses shadow stack" (fn f)
    addr_space_cast: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    null_ptr_gc: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    int_to_ptr_gc: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    |}]
;;

let%expect_test "Verify.Incremental includes live summaries, drops removed \
                 runs, and skips unchanged functions"
  =
  let module B = Core_ir.Builder in
  let module Inc = Core_ir.Verify.Incremental in
  let saved_global : Core_ir.Global.t =
    { id = Core_ir.Global_id.of_int 0
    ; name = "saved"
    ; bytes = 8
    ; align = 8
    ; ptr_bitmap = Bitmap.empty
    ; mutable_ = true
    ; init = Zero
    }
  in
  let make_noop id name =
    let b = B.create ~id:(Core_ir.Fn_id.of_int id) ~name ~ret:None in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let host0 = make_noop 0 "host0" in
  let host1 = make_noop 1 "host1" in
  let retainer =
    let b = B.create ~id:(Core_ir.Fn_id.of_int 2) ~name:"retainer" ~ret:None in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    ignore (B.add_param b (Ptr Gc) : Core_ir.Vreg.t);
    let borrowed = B.add_param b (Ptr Raw) in
    let dst = B.emit_val b (Ptr Raw) (Global_addr saved_global.id) in
    B.store b ~ptr:dst ~offset:0 ~value:borrowed (Ptr Raw);
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let caller =
    let b = B.create ~id:(Core_ir.Fn_id.of_int 3) ~name:"caller" ~ret:None in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    let fn_ptr = B.add_param b (Ptr Raw) in
    let slot_id = B.alloc_scalar_slot b ~bytes:8 ~align:8 in
    let local = B.emit_val b (Ptr Raw) (Scalar_slot_addr slot_id) in
    B.emit_void
      b
      (Indirect_call
         { fn_ptr; args = [ B.null_ptr b Gc; local ]; ret_ty = None });
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let prog functions =
    Core_ir.Program.of_arrays
      ~statics:[||]
      ~globals:[| saved_global |]
      ~exn_names:[||]
      ~externs:[||]
      ~functions
      ~init_fns:[]
      ~entry_fn:None
  in
  let inc = Or_error.ok_exn (Inc.create (prog [| host0; host1 |])) in
  let after_create = Inc.For_testing.analyses_performed inc in
  let add_retainer =
    Inc.add
      inc
      (prog [| host0; host1; retainer |])
      ~new_fns:(Core_ir.Fn_id.Set.singleton retainer.id)
      ~new_statics:Core_ir.Static_id.Set.empty
      ~new_globals:Core_ir.Global_id.Set.empty
  in
  let after_retainer = Inc.For_testing.analyses_performed inc in
  let while_live =
    Inc.add
      inc
      (prog [| host0; host1; retainer; caller |])
      ~new_fns:(Core_ir.Fn_id.Set.singleton caller.id)
      ~new_statics:Core_ir.Static_id.Set.empty
      ~new_globals:Core_ir.Global_id.Set.empty
  in
  let after_rejected = Inc.For_testing.analyses_performed inc in
  Inc.remove
    inc
    (prog [| host0; host1 |])
    ~removed_fns:(Core_ir.Fn_id.Set.singleton retainer.id);
  let after_remove =
    Inc.add
      inc
      (prog [| host0; host1; caller |])
      ~new_fns:(Core_ir.Fn_id.Set.singleton caller.id)
      ~new_statics:Core_ir.Static_id.Set.empty
      ~new_globals:Core_ir.Global_id.Set.empty
  in
  let after_accepted = Inc.For_testing.analyses_performed inc in
  let status = function
    | Ok () -> "ok"
    | Error err ->
      (match Error.sexp_of_t err with
       | List (Atom msg :: _) -> msg
       | sexp -> Sexp.to_string sexp)
  in
  print_s
    [%message
      (after_create : int)
        ~add_retainer:(status add_retainer : string)
        (after_retainer : int)
        ~while_live:(status while_live : string)
        (after_rejected : int)
        ~after_remove:(status after_remove : string)
        (after_accepted : int)];
  [%expect
    {|
    ((after_create 2) (add_retainer ok) (after_retainer 3)
     (while_live "Core_ir.Verify: callee may retain a local address")
     (after_rejected 3) (after_remove ok) (after_accepted 4))
    |}]
;;

let%expect_test "Verify.Incremental rejects duplicate live fns and shrinks \
                 surviving caller summaries on remove"
  =
  let module B = Core_ir.Builder in
  let module Inc = Core_ir.Verify.Incremental in
  let saved_global : Core_ir.Global.t =
    { id = Core_ir.Global_id.of_int 0
    ; name = "saved"
    ; bytes = 8
    ; align = 8
    ; ptr_bitmap = Bitmap.empty
    ; mutable_ = true
    ; init = Zero
    }
  in
  let retainer =
    let b = B.create ~id:(Core_ir.Fn_id.of_int 0) ~name:"retainer" ~ret:None in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    ignore (B.add_param b (Ptr Gc) : Core_ir.Vreg.t);
    let borrowed = B.add_param b (Ptr Raw) in
    let dst = B.emit_val b (Ptr Raw) (Global_addr saved_global.id) in
    B.store b ~ptr:dst ~offset:0 ~value:borrowed (Ptr Raw);
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let proxy =
    let b = B.create ~id:(Core_ir.Fn_id.of_int 1) ~name:"proxy" ~ret:None in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    let fn_ptr = B.add_param b (Ptr Raw) in
    let arg = B.add_param b (Ptr Raw) in
    B.emit_void
      b
      (Indirect_call { fn_ptr; args = [ B.null_ptr b Gc; arg ]; ret_ty = None });
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let self_proxy =
    let b =
      B.create ~id:(Core_ir.Fn_id.of_int 2) ~name:"self_proxy" ~ret:None
    in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    let clo = B.add_param b (Ptr Gc) in
    let arg = B.add_param b (Ptr Raw) in
    let fn_ptr = B.load b ~ptr:clo ~offset:0 (Ptr Raw) in
    B.emit_void b (Indirect_call { fn_ptr; args = [ clo; arg ]; ret_ty = None });
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let local_caller =
    let b =
      B.create ~id:(Core_ir.Fn_id.of_int 3) ~name:"local_caller" ~ret:None
    in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    let fn_ptr = B.add_param b (Ptr Raw) in
    let slot_id = B.alloc_scalar_slot b ~bytes:8 ~align:8 in
    let local = B.emit_val b (Ptr Raw) (Scalar_slot_addr slot_id) in
    B.store b ~ptr:local ~offset:0 ~value:(B.const_i64 b 0L) I64;
    B.emit_void b (Direct_call { callee = proxy.id; args = [ fn_ptr; local ] });
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let self_local_caller =
    let b =
      B.create ~id:(Core_ir.Fn_id.of_int 4) ~name:"self_local_caller" ~ret:None
    in
    let entry, _ = B.new_block b () in
    B.switch_to b entry;
    let slot_id = B.alloc_scalar_slot b ~bytes:8 ~align:8 in
    let local = B.emit_val b (Ptr Raw) (Scalar_slot_addr slot_id) in
    B.store b ~ptr:local ~offset:0 ~value:(B.const_i64 b 0L) I64;
    B.emit_void
      b
      (Direct_call { callee = self_proxy.id; args = [ B.null_ptr b Gc; local ] });
    B.terminate b (Return None);
    B.finalize b ~entry
  in
  let prog functions =
    Core_ir.Program.of_arrays
      ~statics:[||]
      ~globals:[| saved_global |]
      ~exn_names:[||]
      ~externs:[||]
      ~functions
      ~init_fns:[]
      ~entry_fn:None
  in
  let status = function
    | Ok () -> "ok"
    | Error err ->
      (match Error.sexp_of_t err with
       | List (Atom msg :: _) -> msg
       | sexp -> Sexp.to_string sexp)
  in
  let add inc functions (fn : Core_ir.Fn.t) =
    Inc.add
      inc
      (prog functions)
      ~new_fns:(Core_ir.Fn_id.Set.singleton fn.id)
      ~new_statics:Core_ir.Static_id.Set.empty
      ~new_globals:Core_ir.Global_id.Set.empty
  in
  let inc = Or_error.ok_exn (Inc.create (prog [| retainer |])) in
  let dup = add inc [| retainer |] retainer in
  let add_proxy = add inc [| retainer; proxy |] proxy in
  let add_self_proxy = add inc [| retainer; proxy; self_proxy |] self_proxy in
  let local_while_live =
    add inc [| retainer; proxy; self_proxy; local_caller |] local_caller
  in
  let self_local_while_live =
    add
      inc
      [| retainer; proxy; self_proxy; self_local_caller |]
      self_local_caller
  in
  Inc.remove
    inc
    (prog [| proxy; self_proxy |])
    ~removed_fns:(Core_ir.Fn_id.Set.singleton retainer.id);
  let local_after_remove =
    add inc [| proxy; self_proxy; local_caller |] local_caller
  in
  let self_local_after_remove =
    add
      inc
      [| proxy; self_proxy; local_caller; self_local_caller |]
      self_local_caller
  in
  let full_check =
    Core_ir.Verify.check_program
      (prog [| proxy; self_proxy; local_caller; self_local_caller |])
  in
  printf "dup: %s\n" (status dup);
  printf "add_proxy: %s\n" (status add_proxy);
  printf "add_self_proxy: %s\n" (status add_self_proxy);
  printf "local_while_live: %s\n" (status local_while_live);
  printf "self_local_while_live: %s\n" (status self_local_while_live);
  printf "local_after_remove: %s\n" (status local_after_remove);
  printf "self_local_after_remove: %s\n" (status self_local_after_remove);
  printf "full_check: %s\n" (status full_check);
  [%expect
    {|
    dup: Core_ir.Verify: function already live in incremental verifier
    add_proxy: ok
    add_self_proxy: ok
    local_while_live: Core_ir.Verify: callee may retain a local address
    self_local_while_live: Core_ir.Verify: callee may retain a local address
    local_after_remove: ok
    self_local_after_remove: ok
    full_check: ok
    |}]
;;

let%expect_test "Verify rejects out-of-bounds and invalid \
                 Static_data.Word.Reloc"
  =
  let sid = Core_ir.Static_id.of_int in
  let with_statics (statics : Core_ir.Static_data.t list) : Core_ir.Program.t =
    let base =
      empty_program
        { id = Core_ir.Fn_id.of_int 0
        ; name = "f"
        ; params = []
        ; ret = None
        ; scalar_slots = [||]
        ; frame = None
        ; exn_slots = 0
        ; export = None
        ; entry = bb 0
        ; blocks =
            [| { id = bb 0; params = []; instrs = [||]; term = Return None } |]
        }
    in
    { base with
      statics =
        List.fold statics ~init:Core_ir.Static_id.Map.empty ~f:(fun acc s ->
          Map.set acc ~key:s.id ~data:s)
    }
  in
  let target_2w : Core_ir.Static_data.t =
    { id = sid 0
    ; kind =
        Scanned
          { words = [| Int64 1L; Int64 2L |]
          ; ptr_bitmap = Bitmap.empty
          ; header_desc = None
          }
    }
  in
  let target_0w : Core_ir.Static_data.t =
    { id = sid 2
    ; kind =
        Scanned { words = [||]; ptr_bitmap = Bitmap.empty; header_desc = None }
    }
  in
  let target_raw : Core_ir.Static_data.t =
    { id = sid 3; kind = C_string "raw" }
  in
  let ptr_reloc target_id offset : Core_ir.Static_data.t =
    { id = sid 1
    ; kind =
        Scanned
          { words = [| Reloc { static_id = target_id; offset } |]
          ; ptr_bitmap = Bitmap.single 0
          ; header_desc = None
          }
    }
  in
  let non_ptr_reloc target_id offset : Core_ir.Static_data.t =
    { id = sid 1
    ; kind =
        Scanned
          { words = [| Reloc { static_id = target_id; offset } |]
          ; ptr_bitmap = Bitmap.empty
          ; header_desc = None
          }
    }
  in
  let check_ok label prog =
    match Core_ir.Verify.check_program prog with
    | Ok () -> printf "%s: ok\n" label
    | Error err ->
      printf "%s: UNEXPECTED ERROR %s\n" label (Error.to_string_hum err)
  in
  check_ok
    "ptr_reloc_in_bounds"
    (with_statics [ target_2w; ptr_reloc (sid 0) 8 ]);
  check_ok
    "ptr_reloc_zero_on_empty"
    (with_statics [ target_0w; ptr_reloc (sid 2) 0 ]);
  check_err
    "ptr_reloc_oob_exact"
    (with_statics [ target_2w; ptr_reloc (sid 0) 16 ]);
  check_err
    "ptr_reloc_oob_empty"
    (with_statics [ target_0w; ptr_reloc (sid 2) 1 ]);
  check_err
    "ptr_reloc_negative"
    (with_statics [ target_2w; ptr_reloc (sid 0) (-8) ]);
  check_err "ptr_reloc_raw" (with_statics [ target_raw; ptr_reloc (sid 3) 0 ]);
  check_err
    "non_ptr_reloc_negative"
    (with_statics [ target_2w; non_ptr_reloc (sid 0) (-1) ]);
  check_err
    "non_ptr_reloc_missing"
    (with_statics [ target_2w; non_ptr_reloc (sid 99) 0 ]);
  [%expect
    {|
    ptr_reloc_in_bounds: ok
    ptr_reloc_zero_on_empty: ok
    ptr_reloc_oob_exact: ERR ("Core_ir.Verify: Reloc offset out of bounds" (i 1) (wi 0) (sid 0)
    ptr_reloc_oob_empty: ERR ("Core_ir.Verify: Reloc offset out of bounds" (i 1) (wi 0) (sid 2) (offset 1)
    ptr_reloc_negative: ERR ("Core_ir.Verify: negative Reloc offset" (i 1) (wi 0) (offset -8))
    ptr_reloc_raw: ERR ("Core_ir.Verify: static scanned ptr word points to Raw static" (i 1)
    non_ptr_reloc_negative: ERR ("Core_ir.Verify: negative Reloc offset" (i 1) (wi 0) (offset -1))
    non_ptr_reloc_missing: ERR ("Core_ir.Verify: undefined" (what static) (undefined ((Static 99))))
    |}]
;;
