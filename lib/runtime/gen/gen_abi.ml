let sprintf = Printf.sprintf

let mask bits =
  assert (bits >= 0 && bits <= 62);
  (1 lsl bits) - 1
;;

let color_bits = 2
let upper_shift = 8
let inline_size_bits = 6
let bitmap_shift = upper_shift + inline_size_bits
let size_shift = 32
let upper_bits = 64 - upper_shift
let inline_words = 64 - bitmap_shift

let constants =
  [ "non_pointer_limit", 4096
  ; "color_unmarked", 0
  ; "color_marked", 1
  ; "color_immortal", 2
  ; "kind_ptr_only", 0
  ; "kind_bytes", 1
  ; "kind_free", 2
  ; "kind_handle", 3
  ; "kind_inline_bitmap", 4
  ; "kind_desc_fixed", 5
  ; "kind_desc_array", 6
  ; "header_kind_shift", color_bits
  ; "header_color_mask", mask color_bits
  ; "header_kind_mask", mask (upper_shift - color_bits)
  ; "header_upper_shift", upper_shift
  ; "header_upper_bits", upper_bits
  ; "header_size_shift", size_shift
  ; "header_low_mask", mask (size_shift - upper_shift)
  ; "header_bitmap_shift", bitmap_shift
  ; "header_inline_size_mask", mask inline_size_bits
  ; "header_max_size_words", mask (64 - size_shift)
  ; "header_max_length", mask upper_bits
  ; "header_max_ptr_only_words", mask upper_bits
  ; "header_max_inline_words", inline_words
  ; "header_inline_bitmap_mask", mask inline_words
  ; "desc_ptrdata_offset", 4
  ; "desc_bitmap_offset", 8
  ; "array_capacity_bytes", 8
  ]
;;

(* Structs shared with compiled code or the Stag runtime, with each field's
   offset a constant [<prefix>_off_<field>] and the struct's size
   [<prefix>_bytes] (or, for one ending in a flexible array member, the size
   before it, [<prefix>_header_bytes]). *)
module Abi_struct = struct
  module Field = struct
    type t =
      { name : string
      ; c_type : string
      ; bytes : int
      }

    let word name c_type = { name; c_type; bytes = 8 }

    (* [bytes] reserved for a C type whose size varies by platform, eg.
       [jmp_buf]. *)
    let reserved name c_type ~bytes = { name; c_type; bytes }
  end

  module Trailer = struct
    type t =
      { name : string
      ; c_elem_type : string
      }
  end

  type t =
    { c_name : string
    ; prefix : string
    ; fields : Field.t list
    ; trailer : Trailer.t option
    ; align : int (* at least its C alignment *)
    }

  let offsets t =
    let _, offsets =
      List.fold_left_map
        (fun off (field : Field.t) -> off + field.bytes, (field, off))
        0
        t.fields
    in
    offsets
  ;;

  let size t =
    List.fold_left (fun acc (f : Field.t) -> acc + f.bytes) 0 t.fields
  ;;

  let size_name t =
    match t.trailer with
    | Some _ -> t.prefix ^ "_header_bytes"
    | None -> t.prefix ^ "_bytes"
  ;;

  let constants t =
    List.map
      (fun ((field : Field.t), off) -> t.prefix ^ "_off_" ^ field.name, off)
      (offsets t)
    @ [ size_name t, size t; t.prefix ^ "_align", t.align ]
  ;;

  let print_c t =
    Printf.printf "struct %s {\n" t.c_name;
    List.iter
      (fun (field : Field.t) ->
        if field.bytes = 8
        then Printf.printf "  %s %s;\n" field.c_type field.name
        else
          Printf.printf
            "  union {\n    %s %s;\n    uint8_t %s_reserved[%d];\n  };\n"
            field.c_type
            field.name
            field.name
            field.bytes)
      t.fields;
    Option.iter
      (fun (trailer : Trailer.t) ->
        Printf.printf "  %s %s[];\n" trailer.c_elem_type trailer.name)
      t.trailer;
    print_endline "};";
    let assert_ cond =
      Printf.printf "_Static_assert(%s, \"%s\");\n" cond cond
    in
    List.iter
      (fun ((field : Field.t), off) ->
        let field_size =
          if field.bytes = 8
          then sprintf "sizeof(%s) == 8" field.c_type
          else sprintf "sizeof(%s) <= %d" field.c_type field.bytes
        in
        assert_ field_size;
        assert_
          (sprintf "offsetof(struct %s, %s) == %d" t.c_name field.name off))
      (offsets t);
    assert_ (sprintf "sizeof(struct %s) == %d" t.c_name (size t));
    assert_ (sprintf "_Alignof(struct %s) <= %d" t.c_name t.align);
    Option.iter
      (fun (trailer : Trailer.t) ->
        assert_
          (sprintf
             "offsetof(struct %s, %s) == %d"
             t.c_name
             trailer.name
             (size t)))
      t.trailer
  ;;
end

(* A shadow stack frame: its link and descriptor, then its data. *)
let shadow_frame =
  { Abi_struct.c_name = "stag_shadow_frame"
  ; prefix = "shadow_frame"
  ; fields =
      [ Abi_struct.Field.word "prev" "struct stag_shadow_frame *"
      ; Abi_struct.Field.word "desc" "uint64_t"
      ]
  ; trailer = Some { name = "data"; c_elem_type = "uint64_t" }
  ; align = 8
  }
;;

(* The part of a shadow stack compiled code pushes and pops frames on inline
   (see docs/perf-calls.md). [chunk_start] is the first frame of the current
   chunk, or NULL in the bottom chunk: popping it leaves the chunk. *)
let shadow_stack =
  { Abi_struct.c_name = "stag_shadow_stack_abi"
  ; prefix = "shadow_stack"
  ; fields =
      [ Abi_struct.Field.word "top" "char *"
      ; Abi_struct.Field.word "limit" "char *"
      ; Abi_struct.Field.word "frame" "struct stag_shadow_frame *"
      ; Abi_struct.Field.word "chunk_start" "char *"
      ]
  ; trailer = None
  ; align = 8
  }
;;

(* Shadow stack frames live in a chain of chunks, each recording the state of
   the previous one to restore when its first frame is popped. *)
let ss_chunk =
  { Abi_struct.c_name = "stag_ss_chunk"
  ; prefix = "ss_chunk"
  ; fields =
      [ Abi_struct.Field.word "prev" "struct stag_ss_chunk *"
      ; Abi_struct.Field.word
          "next"
          "struct stag_ss_chunk *" (* kept for reuse *)
      ; Abi_struct.Field.word "limit" "char *"
      ; Abi_struct.Field.word "saved_top" "char *"
      ; Abi_struct.Field.word "saved_limit" "char *"
      ; Abi_struct.Field.word "saved_chunk_start" "char *"
      ]
  ; trailer = Some { name = "frames"; c_elem_type = "char" }
  ; align = 8
  }
;;

(* An exception handler's frame, allocated by compiled code (its [Exn_slot]). *)
let exn_frame =
  { Abi_struct.c_name = "stag_exn_frame"
  ; prefix = "exn_frame"
  ; fields =
      [ Abi_struct.Field.reserved "env" "jmp_buf" ~bytes:472
      ; (* the innermost shadow frame at the handler *)
        Abi_struct.Field.word "shadow_frame" "void *"
      ; Abi_struct.Field.word "region_mark" "uint64_t"
      ; Abi_struct.Field.word "region_depth" "size_t"
      ; Abi_struct.Field.word "region_pos" "uint64_t"
      ; Abi_struct.Field.word "prev" "struct stag_exn_frame *"
      ]
  ; trailer = None
  ; align = 16
  }
;;

let structs = [ shadow_frame; shadow_stack; ss_chunk; exn_frame ]

(* Opt-in checks for testing, enabled by setting the environment variable
   [gc_debug_env_var] (see lib/llvm/src/gc_debug.mli): junk is
   [gc_debug_junk_byte]s. *)
let constants =
  constants
  @ [ "gc_debug_junk_byte", 0xA5
    ; (* The room for frames in a shadow stack chunk, unless a frame needs more. *)
      "shadow_chunk_bytes", 65536
    ]
  @ List.concat_map Abi_struct.constants structs
;;

(* Printed between double quotes as they are, valid OCaml, Stag and C: so only
   printable ASCII, without quotes or backslashes. *)
let strings =
  let strings = [ "gc_debug_env_var", "STAG_GC_DEBUG" ] in
  List.iter
    (fun (name, value) ->
      String.iter
        (fun c ->
          if c < ' ' || c > '~' || c = '"' || c = '\\'
          then invalid_arg (sprintf "gen_abi: %s would need escaping" name))
        value)
    strings;
  strings
;;

let emit_ml () =
  List.iter
    (fun (name, value) -> Printf.printf "let %s = %d\n" name value)
    constants;
  List.iter
    (fun (name, value) -> Printf.printf "let %s = \"%s\"\n" name value)
    strings
;;

let () =
  match Sys.argv with
  | [| _; "ml" | "stag" |] -> emit_ml ()
  | [| _; "mli" |] ->
    List.iter (fun (name, _) -> Printf.printf "val %s : int\n" name) constants;
    List.iter (fun (name, _) -> Printf.printf "val %s : string\n" name) strings
  | [| _; "c" |] ->
    print_endline "/* Generated by lib/runtime/gen/gen_abi.ml; do not edit. */";
    print_endline "#ifndef STAG_ABI_H";
    print_endline "#define STAG_ABI_H";
    print_endline "#if !defined(__STDC_VERSION__) || __STDC_VERSION__ < 201112L";
    print_endline
      "#error \"stag_abi.h needs C11 (anonymous unions, _Static_assert, \
       _Alignof)\"";
    print_endline "#endif";
    print_endline "#include <setjmp.h>";
    print_endline "#include <stddef.h>";
    print_endline "#include <stdint.h>";
    List.iter
      (fun (name, value) ->
        Printf.printf
          "#define STAG_%s UINT64_C(%d)\n"
          (String.uppercase_ascii name)
          value)
      constants;
    List.iter
      (fun (name, value) ->
        Printf.printf
          "#define STAG_%s \"%s\"\n"
          (String.uppercase_ascii name)
          value)
      strings;
    List.iter Abi_struct.print_c structs;
    print_endline "#endif"
  | _ -> invalid_arg "expected ml, mli, stag or c"
;;
