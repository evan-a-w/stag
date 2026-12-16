#ifndef STAG_QUOTE_H
#define STAG_QUOTE_H

#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

/* =========================================================================
 * Stag Runtime Quote / Splice / Erase Binary Wire Protocol
 *
 * All multi-byte integers (u32, i32, u64, i64) are little-endian.
 * All strings are encoded as:
 *   u32 len, u8 bytes[len]
 * (raw bytes without NUL terminator; embedded NULs are preserved).
 *
 * Pre-lifted immortal static blocks (Decl_ref, Stag.Annot.t, Stag.Type_expr.t)
 * are passed out-of-band in `static_ptrs` (`void *const *`) and referenced by
 * `u32 ptr_idx`.
 * ========================================================================= */

/* The code wire format's tags (and STAG_STATIC_PTR_NONE,
 * STAG_INITIAL_QUOTE_STAMP), generated from lib/code_wire/tags: see
 * docs/plans.md, "Code wire format". */
#include "stag_code_wire.h"

/* Reserved indices into `layout_static_ptrs` passed to `stag_rt_code_erase`. */
#define STAG_LAYOUT_STATIC_ANNOT_NONE ((uint32_t)0U)

/* =========================================================================
 * 2. Layout Descriptor Wire Format (for `stag_rt_code_erase`)
 *
 * Header:
 *   u32 num_types
 *   u32 root_expr_ty_id       (< num_types, describes Stag.Expr.t)
 *   u32 root_bytes            (total byte size of Stag.Expr.t)
 *   u32 root_bitmap_words, u64 root_bitmap[root_bitmap_words]
 *
 * Followed by `num_types` sequential type descriptors (ty_id = 0..num_types-1):
 *   u8 kind (stag_lift_ty_kind_t)
 *   payload by kind:
 *     UNIT, INT, BOOL, CHAR, STRING, RAW_PTR, SEALED_EXPR:
 *       (no payload)
 *     STATIC_COPY:
 *       u32 bytes
 *     BOX, PTR:
 *       u32 elem_ty_id, u32 elem_bytes,
 *       u32 elem_bitmap_words, u64 elem_bitmap[elem_bitmap_words]
 *     PRODUCT:
 *       u32 num_fields, { u32 byte_offset, u32 ty_id }[num_fields]
 *     VARIANT:
 *       u32 num_cases,
 *       { u32 num_zero_ptr_offsets, u32 zero_ptr_offsets[num_zero_ptr_offsets],
 *         u8  disc_kind (stag_lift_disc_kind_t),
 *         u32 disc_offset,
 *         u64 disc_val,
 *         u32 num_fields,
 *         { u32 byte_offset, u32 ty_id }[num_fields]
 *       }[num_cases]
 * ========================================================================= */

typedef enum stag_lift_ty_kind {
  STAG_LIFT_TY_UNIT        = 0,
  STAG_LIFT_TY_INT         = 1,
  STAG_LIFT_TY_BOOL        = 2,
  STAG_LIFT_TY_CHAR        = 3,
  STAG_LIFT_TY_STRING      = 4,
  STAG_LIFT_TY_RAW_PTR     = 5,
  STAG_LIFT_TY_STATIC_COPY = 6,
  STAG_LIFT_TY_BOX         = 7,
  STAG_LIFT_TY_PTR         = 8,
  STAG_LIFT_TY_PRODUCT     = 9,
  STAG_LIFT_TY_VARIANT     = 10,
  STAG_LIFT_TY_SEALED_EXPR = 11
} stag_lift_ty_kind_t;

typedef enum stag_lift_disc_kind {
  STAG_LIFT_DISC_NONE = 0,
  STAG_LIFT_DISC_U8   = 1,
  STAG_LIFT_DISC_U16  = 2,
  STAG_LIFT_DISC_U32  = 3,
  STAG_LIFT_DISC_U64  = 4,
  STAG_LIFT_DISC_PTR  = 5
} stag_lift_disc_kind_t;

/* =========================================================================
 * 3. Prelude Variant Case Indices (matching stdlib/prelude/prelude.stag)
 * ========================================================================= */

typedef enum stag_lift_list_case {
  STAG_LIFT_LIST_NIL  = 0,
  STAG_LIFT_LIST_CONS = 1
} stag_lift_list_case_t;

typedef enum stag_lift_option_case {
  STAG_LIFT_OPTION_NONE = 0,
  STAG_LIFT_OPTION_SOME = 1
} stag_lift_option_case_t;

typedef enum stag_lift_path_case {
  STAG_LIFT_PATH_NAME = 0,
  STAG_LIFT_PATH_REF  = 1
} stag_lift_path_case_t;

typedef enum stag_lift_lit_case {
  STAG_LIFT_LIT_INT    = 0,
  STAG_LIFT_LIT_BOOL   = 1,
  STAG_LIFT_LIT_STRING = 2,
  STAG_LIFT_LIT_CHAR   = 3,
  STAG_LIFT_LIT_UNIT   = 4
} stag_lift_lit_case_t;

typedef enum stag_lift_offset_step_case {
  STAG_LIFT_OFFSET_STEP_FIELD      = 0,
  STAG_LIFT_OFFSET_STEP_POLY_FIELD = 1
} stag_lift_offset_step_case_t;

typedef enum stag_lift_pat_rest_case {
  STAG_LIFT_PAT_REST_CLOSED = 0,
  STAG_LIFT_PAT_REST_OPEN   = 1,
  STAG_LIFT_PAT_REST_BIND   = 2
} stag_lift_pat_rest_case_t;

typedef enum stag_lift_pat_case {
  STAG_LIFT_PAT_ANY          = 0,
  STAG_LIFT_PAT_VAR          = 1,
  STAG_LIFT_PAT_LIT          = 2,
  STAG_LIFT_PAT_TUPLE        = 3,
  STAG_LIFT_PAT_ARRAY        = 4,
  STAG_LIFT_PAT_CONSTRUCT    = 5,
  STAG_LIFT_PAT_RECORD       = 6,
  STAG_LIFT_PAT_DEREF        = 7,
  STAG_LIFT_PAT_POLY_VARIANT = 8,
  STAG_LIFT_PAT_POLY_RECORD  = 9,
  STAG_LIFT_PAT_EXCEPTION    = 10,
  STAG_LIFT_PAT_OR           = 11
} stag_lift_pat_case_t;

typedef enum stag_lift_expr_case {
  STAG_LIFT_EXPR_LIT           = 0,
  STAG_LIFT_EXPR_VAR           = 1,
  STAG_LIFT_EXPR_APP           = 2,
  STAG_LIFT_EXPR_IMPLICIT_APP  = 3,
  STAG_LIFT_EXPR_LET           = 4,
  STAG_LIFT_EXPR_LET_NONREC    = 5,
  STAG_LIFT_EXPR_SEQ           = 6,
  STAG_LIFT_EXPR_LET_MUT       = 7,
  STAG_LIFT_EXPR_ASSIGN        = 8,
  STAG_LIFT_EXPR_STORE         = 9,
  STAG_LIFT_EXPR_FUN           = 10,
  STAG_LIFT_EXPR_SPLICE        = 11,
  STAG_LIFT_EXPR_QUOTE         = 12,
  STAG_LIFT_EXPR_TUPLE         = 13,
  STAG_LIFT_EXPR_ARRAY         = 14,
  STAG_LIFT_EXPR_INDEX         = 15,
  STAG_LIFT_EXPR_INDEX_SET     = 16,
  STAG_LIFT_EXPR_DEREF         = 17,
  STAG_LIFT_EXPR_CONSTRUCT     = 18,
  STAG_LIFT_EXPR_RECORD        = 19,
  STAG_LIFT_EXPR_FIELD         = 20,
  STAG_LIFT_EXPR_RECORD_UPDATE = 21,
  STAG_LIFT_EXPR_TYPE          = 22,
  STAG_LIFT_EXPR_MATCH         = 23,
  STAG_LIFT_EXPR_POLY_RECORD   = 24,
  STAG_LIFT_EXPR_POLY_FIELD    = 25,
  STAG_LIFT_EXPR_POLY_EXTEND   = 26,
  STAG_LIFT_EXPR_POLY_RESTRICT = 27,
  STAG_LIFT_EXPR_POLY_UPDATE   = 28,
  STAG_LIFT_EXPR_POLY_VARIANT  = 29,
  STAG_LIFT_EXPR_EXPECT        = 30,
  STAG_LIFT_EXPR_STRUCT_QUOTE  = 31,
  STAG_LIFT_EXPR_STACK         = 32,
  STAG_LIFT_EXPR_EXCLAVE       = 33,
  STAG_LIFT_EXPR_REGION        = 34,
  STAG_LIFT_EXPR_NONTAIL       = 35,
  STAG_LIFT_EXPR_ANNOTATED     = 36,
  STAG_LIFT_EXPR_FORGET        = 37,
  STAG_LIFT_EXPR_ATTRIBUTED    = 38,
  STAG_LIFT_EXPR_ADDR          = 39,
  STAG_LIFT_EXPR_OFFSET        = 40,
  STAG_LIFT_EXPR_AT_OFFSET     = 41,
  STAG_LIFT_EXPR_LET_MODULE    = 42,
  STAG_LIFT_EXPR_SEALED        = 43,
  STAG_LIFT_EXPR_APPLY_MACRO   = 44,
  STAG_LIFT_EXPR_COROUTINE     = 45,
  STAG_LIFT_EXPR_YIELD         = 46,
  STAG_LIFT_EXPR_YIELD_FROM    = 47
} stag_lift_expr_case_t;

/* Diagnostic helper (for unit tests): total live refcounted C AST nodes. */
uint64_t stag_quote_live_ast_count(void);

#ifdef __cplusplus
}
#endif

#endif /* STAG_QUOTE_H */
