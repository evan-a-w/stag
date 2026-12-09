open! Import

let empty_program fn : Core_ir.Program.t =
  let entry_fn =
    { Core_ir.Fn.id = Core_ir.Fn_id.of_int 1
    ; name = "entry"
    ; params = []
    ; ret = None
    ; scalar_slots = [||]
    ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
  (* 9. Out-of-bounds Shadow_slot *)
  check_err
    "oob_shadow_slot"
    (empty_program
       { id = Core_ir.Fn_id.of_int 0
       ; name = "f"
       ; params = []
       ; ret = None
       ; scalar_slots = [||]
       ; shadow_slots = 1
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = Some (v 0, Ptr Gc)
                     ; op = Shadow_load (Core_ir.Shadow_slot.of_int 1)
                     }
                  |]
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 2
       ; exn_slots = 0
       ; export = None
       ; entry = bb 0
       ; blocks =
           [| { id = bb 0
              ; params = []
              ; instrs =
                  [| { dst = None
                     ; op =
                         Clear_region_ptrs
                           { first = Core_ir.Shadow_slot.of_int 1; count = 2 }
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
  (* 17. Global_scalar_addr on global with 0 scalar_bytes *)
  check_err
    "global_scalar_addr_zero"
    (let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; shadow_slots = 0
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Global_scalar_addr (Core_ir.Global_id.of_int 0)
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
           ; name = "ptr_only"
           ; scalar_bytes = 0
           ; scalar_align = 1
           ; ptr_words = 1
           ; mutable_ = false
           ; init = Zero
           }
     });
  (* 18. Global_ptr_addr on global with 0 ptr_words *)
  check_err
    "global_ptr_addr_zero"
    (let base =
       empty_program
         { id = Core_ir.Fn_id.of_int 0
         ; name = "f"
         ; params = []
         ; ret = None
         ; scalar_slots = [||]
         ; shadow_slots = 0
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Global_ptr_addr (Core_ir.Global_id.of_int 0)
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
           ; name = "scalar_only"
           ; scalar_bytes = 8
           ; scalar_align = 8
           ; ptr_words = 0
           ; mutable_ = false
           ; init = Zero
           }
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
       ; shadow_slots = 0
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
         ; shadow_slots = 0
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
  (* 23. Tail_call passing a VReg derived from Shadow_slot_addr via
     Addr_space_cast *)
  check_err
    "tail_call_escapes_shadow_slot"
    (let callee : Core_ir.Fn.t =
       { id = Core_ir.Fn_id.of_int 2
       ; name = "callee"
       ; params = [ v 0, Ptr Gc ]
       ; ret = None
       ; scalar_slots = [||]
       ; shadow_slots = 0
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
         ; shadow_slots = 1
         ; exn_slots = 0
         ; export = None
         ; entry = bb 0
         ; blocks =
             [| { id = bb 0
                ; params = []
                ; instrs =
                    [| { dst = Some (v 0, Ptr Raw)
                       ; op = Shadow_slot_addr (Core_ir.Shadow_slot.of_int 0)
                       }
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
       ; shadow_slots = 0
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
         ; shadow_slots = 0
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
    oob_shadow_slot: ERR ("Core_ir.Verify: out of bounds" (what "fn f (fn0) bb0#0") (idx 1) (len 1))
    oob_scalar_slot: ERR ("Core_ir.Verify: out of bounds" (what "fn f (fn0) bb0#0") (idx 0) (len 0))
    return_type_mismatch: ERR ("Core_ir.Verify: type mismatch" (ctx "fn f (fn0) bb0 term") (expected I64)
    missing_return_val: ERR ("Core_ir.Verify: missing return value" (ctx "fn f (fn0) bb0 term")
    oob_clear_region_ptrs: ERR ("Core_ir.Verify: clear_region_ptrs out of bounds" (ctx "fn f (fn0) bb0#0")
    dup_switch_case: ERR ("Core_ir.Verify: duplicate switch case" (ctx "fn f (fn0) bb0 term")
    entry_block_params: ERR ("Core_ir.Verify: entry block must not have parameters" (fn_ctx "fn f (fn0)")
    unreachable_use_before_def: ERR ("Core_ir.Verify: Vreg use not dominated by definition" (fn_ctx "fn f (fn0)")
    global_scalar_addr_zero: ERR ("Core_ir.Verify: global_scalar_addr on global with 0 scalar_bytes"
    global_ptr_addr_zero: ERR ("Core_ir.Verify: global_ptr_addr on global with 0 ptr_words"
    noop_addrspace_cast: ERR ("Core_ir.Verify: no-op addrspace_cast" (ctx "fn f (fn0) bb0#0")
    switch_i8_oob: ERR ("Core_ir.Verify: switch case out of range for scrutinee type"
    switch_i8_dup_mod: ERR ("Core_ir.Verify: duplicate switch case" (ctx "fn f (fn0) bb0 term")
    tail_call_escapes_scalar_slot: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    tail_call_escapes_shadow_slot: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
    tail_call_escapes_exn_slot: ERR ("Core_ir.Verify: tail_call argument escapes local stack slot"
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
  let simple_fn ?(params = []) instrs : Core_ir.Fn.t =
    { id = Core_ir.Fn_id.of_int 0
    ; name = "f"
    ; params
    ; ret = None
    ; scalar_slots = [||]
    ; shadow_slots = 0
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
            ; kind = Scanned { scalar_words = [| Int64 0L |]; ptr_words = [||] }
            }
         |]
       (simple_fn [||]));
  check_fs
    "exn_names"
    (freestanding_prog ~exn_names:[| "Division_by_zero" |] (simple_fn [||]));
  check_fs
    "global_ptr_addr"
    (freestanding_prog
       ~globals:
         [| { id = Core_ir.Global_id.of_int 0
            ; name = "g"
            ; scalar_bytes = 0
            ; scalar_align = 1
            ; ptr_words = 1
            ; mutable_ = false
            ; init = Zero
            }
         |]
       (simple_fn
          [| { dst = Some (v 0, Ptr Raw)
             ; op = Global_ptr_addr (Core_ir.Global_id.of_int 0)
             }
          |]));
  check_fs
    "memzero_ptrs"
    (freestanding_prog
       (simple_fn
          ~params:[ v 0, Ptr Raw; v 1, I64 ]
          [| { dst = None; op = Memzero_ptrs { dst = v 0; count = v 1 } } |]));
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
    global_ptr_addr: ERR ("Freestanding verification failed: global contains traced GC pointers"
    memzero_ptrs: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    addr_space_cast: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    null_ptr_gc: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    int_to_ptr_gc: ERR ("Freestanding verification failed: GC pointer operation not allowed"
    |}]
;;
