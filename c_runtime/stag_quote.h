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

/* Sentinel static_ptr_idx indicating `Stag.Annot.none` (resolved via
 * `layout_static_ptrs[STAG_LAYOUT_STATIC_ANNOT_NONE]` during erase). */
#define STAG_STATIC_PTR_NONE ((uint32_t)0xFFFFFFFFU)

/* Reserved indices into `layout_static_ptrs` passed to `stag_rt_code_erase`. */
#define STAG_LAYOUT_STATIC_ANNOT_NONE ((uint32_t)0U)

/* =========================================================================
 * 1. Quote AST Template Wire Format
 *
 * Primitive encodings:
 *   ident   := u64 stamp, string name, i32 level
 *   annot   := u32 static_ptr_idx, u8 is_none
 *              (static_ptr_idx == STAG_STATIC_PTR_NONE means Annot.none;
 *               otherwise static_ptrs[static_ptr_idx] points to an immortal
 *               Static_data block holding Stag.Annot.t)
 *   lit     := u8 stag_lit_tag_t, payload
 *   var_ref := u8 stag_var_ref_tag_t, payload
 *   label   := u8 0, string local_name
 *            | u8 1, string key, u32 decl_ref_ptr_idx
 *              (a code's free variable: a local's name as written, or a
 *               toplevel's canonical name, [key] identifying it and the
 *               static Decl_ref, without views, naming it)
 *   marker  := u8 stag_marker_tag_t
 *   pattern := u8 stag_pat_tag_t, payload
 *   subs    := u8 stag_subs_tag_t, payload
 *   expr    := u8 stag_expr_tag_t, payload
 * ========================================================================= */

typedef enum stag_lit_tag {
  STAG_LIT_INT    = 0, /* i64 value */
  STAG_LIT_BOOL   = 1, /* u8 value (0 or 1) */
  STAG_LIT_STRING = 2, /* string value */
  STAG_LIT_CHAR   = 3, /* u8 value */
  STAG_LIT_UNIT   = 4  /* (no payload) */
} stag_lit_tag_t;

typedef enum stag_var_ref_tag {
  STAG_VAR_BOUND_LOCAL             = 0, /* ident */
  STAG_VAR_PERSISTENT_LOCAL        = 1, /* ident */
  STAG_VAR_TOPLEVEL                = 2, /* u32 ref_ptr_idx (Bound/Persistent Toplevel) */
  STAG_VAR_FREE                    = 3, /* label */
  STAG_VAR_RESOLVED                = 4, /* u32 ref_ptr_idx (Prim / expressible Intrinsic) */
  STAG_VAR_INEXPRESSIBLE_INTRINSIC = 5  /* string intrinsic_name */
} stag_var_ref_tag_t;

typedef enum stag_marker_tag {
  STAG_MARKER_STACK   = 0,
  STAG_MARKER_EXCLAVE = 1,
  STAG_MARKER_REGION  = 2,
  STAG_MARKER_NONTAIL = 3
} stag_marker_tag_t;

typedef enum stag_pat_rest_tag {
  STAG_PAT_REST_CLOSED = 0, /* (no payload) */
  STAG_PAT_REST_OPEN   = 1, /* (no payload) */
  STAG_PAT_REST_BIND   = 2  /* ident */
} stag_pat_rest_tag_t;

typedef enum stag_pat_tag {
  STAG_PAT_ANY          = 0,  /* (no payload) */
  STAG_PAT_VAR          = 1,  /* ident */
  STAG_PAT_LIT          = 2,  /* lit */
  STAG_PAT_TUPLE        = 3,  /* u32 count, pattern[count] */
  STAG_PAT_ARRAY        = 4,  /* u8 open_, u32 count, pattern[count] */
  STAG_PAT_DEREF        = 5,  /* pattern */
  STAG_PAT_CONSTRUCT    = 6,  /* u32 ctor_ref_ptr_idx, u32 count, pattern[count] */
  STAG_PAT_RECORD       = 7,  /* u32 count, { u32 field_ref_ptr_idx, pattern }[count] */
  STAG_PAT_POLY_VARIANT = 8,  /* string tag, u8 has_arg, [pattern if has_arg != 0] */
  STAG_PAT_POLY_RECORD  = 9,  /* u32 count, { string label, pattern }[count], pat_rest */
  STAG_PAT_OR           = 10, /* pattern left, pattern right */
  STAG_PAT_ERROR        = 11  /* u32 count, pattern[count] */
} stag_pat_tag_t;

typedef enum stag_provider_tag {
  STAG_PROVIDER_TOPLEVEL      = 0, /* u32 ref_ptr_idx */
  STAG_PROVIDER_LOCAL         = 1, /* ident */
  STAG_PROVIDER_OUTSIDE_QUOTE = 2  /* (no payload) */
} stag_provider_tag_t;

typedef enum stag_subs_tag {
  STAG_SUBS_EXPLICIT = 0, /* u32 count, { label name, expr }[count] */
  /* Entries MUST be sorted by key: locals' before toplevels', each in
   * ascending bytewise order of the label's string:
   *   u32 count, { label key, u8 stag_provider_tag_t,
   *                (TOPLEVEL: u32 ref_ptr_idx
   *                 LOCAL: ident
   *                 OUTSIDE_QUOTE: no payload) }[count] */
  STAG_SUBS_IMPLICIT = 1
} stag_subs_tag_t;

/* Covers all Typed.Expr.Desc.t constructors except Toplevel_splice (which the
 * compiler flattens to its expansion before emitting a template). */
typedef enum stag_expr_tag {
  STAG_EXPR_LIT           = 0,  /* lit */
  STAG_EXPR_VAR           = 1,  /* var_ref */
  STAG_EXPR_APP           = 2,  /* expr fn, expr arg */
  STAG_EXPR_LET           = 3,  /* ident, u32 nargs, ident[nargs],
                                   u32 nannots, { ident, annot }[nannots],
                                   annot result_annot, expr body, expr in_ */
  STAG_EXPR_SEQ           = 4,  /* expr first, expr second */
  STAG_EXPR_LET_MUT       = 5,  /* ident, annot, expr body, expr in_ */
  STAG_EXPR_ASSIGN        = 6,  /* var_ref, expr value */
  STAG_EXPR_FUN           = 7,  /* u32 nargs (>=1), ident[nargs],
                                   u32 nannots, { ident, annot }[nannots],
                                   expr body */
  STAG_EXPR_ANNOTATED     = 8,  /* expr inner, annot */
  STAG_EXPR_MARKED        = 9,  /* u8 marker, expr inner */
  STAG_EXPR_SPLICE        = 10, /* u8 has_code,
                                   (if has_code == 0: u32 splice_idx, u32 splice_ty_id
                                    else: expr code),
                                   subs */
  STAG_EXPR_QUOTE         = 11, /* u32 vp_id, expr body */
  STAG_EXPR_TUPLE         = 12, /* u32 count, expr[count] */
  STAG_EXPR_ARRAY         = 13, /* u32 count, expr[count] */
  STAG_EXPR_INDEX         = 14, /* expr arr, expr idx */
  STAG_EXPR_INDEX_SET     = 15, /* expr arr, expr idx, expr value */
  STAG_EXPR_DEREF         = 16, /* expr inner */
  STAG_EXPR_CONSTRUCT     = 17, /* u32 ctor_ref_ptr_idx, u32 count, expr[count] */
  STAG_EXPR_RECORD        = 18, /* u32 count, { u32 field_ref_ptr_idx, expr }[count] */
  STAG_EXPR_FIELD         = 19, /* expr inner, u32 field_ref_ptr_idx */
  STAG_EXPR_RECORD_UPDATE = 20, /* expr inner, u32 count, { u32 field_ref_ptr_idx, expr }[count] */
  STAG_EXPR_STORE         = 21, /* expr target, expr value */
  STAG_EXPR_MATCH         = 22, /* expr scrutinee,
                                   u32 ncases, { pattern, expr }[ncases],
                                   u32 nexn, { pattern, expr }[nexn] */
  STAG_EXPR_POLY_RECORD   = 23, /* u32 count, { string label, expr }[count] */
  STAG_EXPR_POLY_FIELD    = 24, /* expr inner, string label */
  STAG_EXPR_POLY_EXTEND   = 25, /* u32 count, { string label, expr }[count], expr base */
  STAG_EXPR_POLY_RESTRICT = 26, /* expr inner, string label */
  STAG_EXPR_POLY_UPDATE   = 27, /* expr inner, u32 count, { string label, expr }[count] */
  STAG_EXPR_POLY_VARIANT  = 28, /* string tag, u8 has_arg, [expr arg if has_arg != 0] */
  STAG_EXPR_EXPECT        = 29, /* string expected */
  STAG_EXPR_EXTERNAL      = 30, /* string symbol */
  STAG_EXPR_TYPE          = 31, /* u32 type_expr_ptr_idx */
  STAG_EXPR_ERROR         = 32, /* u32 count, expr[count] */
  STAG_EXPR_ADDR            = 33, /* expr place */
  STAG_EXPR_OFFSET          = 34, /* u32 count, { u8 kind, kind 0: u32 field_ref_ptr_idx,
                                     kind 1: string label }[count] */
  STAG_EXPR_PLACE_AT_OFFSET = 35, /* expr place, expr offset */
  STAG_EXPR_VIEWPOINT       = 36, /* u32 vp_id, u32 ty_id, expr body */
  STAG_EXPR_AT_OFFSET       = 37  /* expr pointer, expr offset */
} stag_expr_tag_t;

/* =========================================================================
 * 2. Layout Descriptor Wire Format (for `stag_rt_code_erase`)
 *
 * Header:
 *   u32 num_types
 *   u32 root_expr_ty_id       (< num_types, describes Stag.Expr.t)
 *   u32 root_scalar_bytes     (scalar size of Stag.Expr.t)
 *   u32 root_ptr_words        (pointer word count of Stag.Expr.t)
 *
 * Followed by `num_types` sequential type descriptors (ty_id = 0..num_types-1):
 *   u8 kind (stag_lift_ty_kind_t)
 *   payload by kind:
 *     UNIT, INT, BOOL, CHAR, STRING, RAW_PTR:
 *       (no payload)
 *     STATIC_COPY:
 *       u32 scalar_bytes, u32 ptr_words
 *     BOX, PTR:
 *       u32 elem_ty_id, u32 elem_scalar_bytes, u32 elem_ptr_words
 *     PRODUCT:
 *       u32 num_fields, { u32 scalar_offset, u32 ptr_index, u32 ty_id }[num_fields]
 *     VARIANT:
 *       u32 num_cases,
 *       { u32 zero_ptr_index, u32 zero_ptr_words,
 *         u8  disc_kind (stag_lift_disc_kind_t),
 *         u32 disc_pos,
 *         u64 disc_val,
 *         u32 num_fields,
 *         { u32 scalar_offset, u32 ptr_index, u32 ty_id }[num_fields]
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
  STAG_LIFT_EXPR_LET           = 3,
  STAG_LIFT_EXPR_LET_NONREC    = 4,
  STAG_LIFT_EXPR_SEQ           = 5,
  STAG_LIFT_EXPR_LET_MUT       = 6,
  STAG_LIFT_EXPR_ASSIGN        = 7,
  STAG_LIFT_EXPR_STORE         = 8,
  STAG_LIFT_EXPR_FUN           = 9,
  STAG_LIFT_EXPR_SPLICE        = 10,
  STAG_LIFT_EXPR_QUOTE         = 11,
  STAG_LIFT_EXPR_TUPLE         = 12,
  STAG_LIFT_EXPR_ARRAY         = 13,
  STAG_LIFT_EXPR_INDEX         = 14,
  STAG_LIFT_EXPR_INDEX_SET     = 15,
  STAG_LIFT_EXPR_DEREF         = 16,
  STAG_LIFT_EXPR_CONSTRUCT     = 17,
  STAG_LIFT_EXPR_RECORD        = 18,
  STAG_LIFT_EXPR_FIELD         = 19,
  STAG_LIFT_EXPR_RECORD_UPDATE = 20,
  STAG_LIFT_EXPR_TYPE          = 21,
  STAG_LIFT_EXPR_MATCH         = 22,
  STAG_LIFT_EXPR_POLY_RECORD   = 23,
  STAG_LIFT_EXPR_POLY_FIELD    = 24,
  STAG_LIFT_EXPR_POLY_EXTEND   = 25,
  STAG_LIFT_EXPR_POLY_RESTRICT = 26,
  STAG_LIFT_EXPR_POLY_UPDATE   = 27,
  STAG_LIFT_EXPR_POLY_VARIANT  = 28,
  STAG_LIFT_EXPR_EXPECT        = 29,
  STAG_LIFT_EXPR_STRUCT_QUOTE  = 30,
  STAG_LIFT_EXPR_STACK         = 31,
  STAG_LIFT_EXPR_EXCLAVE       = 32,
  STAG_LIFT_EXPR_REGION        = 33,
  STAG_LIFT_EXPR_NONTAIL       = 34,
  STAG_LIFT_EXPR_ANNOTATED     = 35,
  STAG_LIFT_EXPR_FORGET        = 36,
  STAG_LIFT_EXPR_ATTRIBUTED    = 37,
  STAG_LIFT_EXPR_ADDR          = 38,
  STAG_LIFT_EXPR_OFFSET        = 39,
  STAG_LIFT_EXPR_AT_OFFSET     = 40,
  STAG_LIFT_EXPR_SEALED        = 41
} stag_lift_expr_case_t;

/* Diagnostic helper (for unit tests): total live refcounted C AST nodes. */
uint64_t stag_quote_live_ast_count(void);

#ifdef __cplusplus
}
#endif

#endif /* STAG_QUOTE_H */
