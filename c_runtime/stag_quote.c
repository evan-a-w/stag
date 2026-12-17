#define _POSIX_C_SOURCE 200809L

#include "stag_quote.h"
#ifdef STAG_QUOTE_STANDALONE
#include "stag_desc_pool.h"
#else
#include "stag_rt_internal.h"
#endif

#include <inttypes.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef STAG_QUOTE_STANDALONE
#define STAG_CAPTURE_CHUNK_SLOTS ((size_t)64U)

typedef struct stag_capture_chunk {
  struct stag_capture_chunk *next;
  void *slots[STAG_CAPTURE_CHUNK_SLOTS];
} stag_capture_chunk_t;

typedef struct {
  stag_capture_chunk_t *chunks;
  size_t current_used;
  void ***free_slots;
  size_t free_len;
  size_t free_cap;
} stag_capture_pool_t;

extern void stag_set_handle_finalizer_if_null(stag_handle_finalizer_fn fn,
                                              void *userdata);

static uint64_t g_standalone_quote_stamp = STAG_INITIAL_QUOTE_STAMP;
static stag_capture_pool_t g_standalone_capture_pool = {0};

static STAG_NORETURN void stag_rt_fatal(const char *fmt, ...) {
  va_list ap;
  fflush(stdout);
  fprintf(stderr, "stag runtime fatal error: ");
  va_start(ap, fmt);
  vfprintf(stderr, fmt, ap);
  va_end(ap);
  fputc('\n', stderr);
  fflush(stderr);
  abort();
}

static inline stag_rt_t *stag_rt_require_default(const char *fn_name) {
  (void)fn_name;
  return NULL;
}

static inline void stag_rt_require(const stag_rt_t *rt, const char *fn_name) {
  (void)rt;
  (void)fn_name;
}

#define stag_rt_gc_alloc(rt, hdr) ((void)(rt), stag_gc_alloc((hdr)))
#define stag_rt_shadow_push(rt, n) ((void)(rt), stag_shadow_push((n)))
#define stag_rt_shadow_pop(rt, n) ((void)(rt), stag_shadow_pop((n)))
#define stag_rt_shadow_push_frame(rt, d) \
  ((void)(rt), stag_shadow_push_frame((d)))
#define stag_rt_shadow_pop_frame(rt) ((void)(rt), stag_shadow_pop_frame())
#define stag_rt_register_global_roots(rt, p, n) \
  ((void)(rt), stag_register_global_roots((p), (n)))
#define stag_rt_string_alloc(rt, b, l) \
  ((void)(rt), stag_string_alloc((b), (l)))
#define stag_rt_reached_error(rt, loc) ((void)(rt), stag_reached_error((loc)))
#define stag_rt_runtime_error(rt, loc, msg) \
  ((void)(rt), stag_runtime_error((loc), (msg)))

static stag_desc_pool_t g_standalone_desc_pool = {0};
#endif

/* =========================================================================
 * Allocation Helpers & Diagnostics
 * ========================================================================= */

static uint64_t g_live_ast_count = 0;

uint64_t stag_quote_live_ast_count(void) {
  return g_live_ast_count;
}

static void *xmalloc(size_t bytes) {
  void *p = malloc(bytes == 0 ? 1U : bytes);
  if (p == NULL) {
    stag_rt_fatal("stag_quote: out of memory (malloc %zu bytes)", bytes);
  }
  return p;
}

static void *xcalloc(size_t n, size_t size) {
  void *p = calloc(n == 0 ? 1U : n, size == 0 ? 1U : size);
  if (p == NULL) {
    stag_rt_fatal("stag_quote: out of memory (calloc %zu * %zu bytes)", n, size);
  }
  return p;
}

static void *xrealloc(void *ptr, size_t bytes) {
  void *p = realloc(ptr, bytes == 0 ? 1U : bytes);
  if (p == NULL) {
    stag_rt_fatal("stag_quote: out of memory (realloc %zu bytes)", bytes);
  }
  return p;
}

static const stag_type_desc_t *quote_intern_type_desc(stag_rt_t *rt,
                                                      uint32_t size_words,
                                                      uint32_t ptrdata_words,
                                                      const uint64_t *bitmap) {
#ifdef STAG_QUOTE_STANDALONE
  (void)rt;
  return stag_desc_pool_intern_type(&g_standalone_desc_pool, size_words,
                                    ptrdata_words, bitmap, __func__);
#else
  return stag_rt_intern_type_desc(rt, size_words, ptrdata_words, bitmap);
#endif
}

static uint64_t bitmap_ptrdata_words(const uint64_t *bitmap,
                                     uint32_t bitmap_words) {
  for (uint32_t i = bitmap_words; i > 0U; i--) {
    uint64_t w = bitmap[i - 1U];
    if (w != 0ULL) {
      uint32_t bit = 63U;
      while ((w & (UINT64_C(1) << bit)) == 0ULL) {
        bit--;
      }
      return ((uint64_t)(i - 1U) * 64ULL) + (uint64_t)bit + 1ULL;
    }
  }
  return 0ULL;
}

static bool bitmap_is_all_ones(const uint64_t *bitmap,
                               uint32_t bitmap_words,
                               uint32_t size_words) {
  if (size_words == 0U) {
    return false;
  }
  uint32_t full = size_words / 64U;
  uint32_t rem = size_words % 64U;
  uint32_t needed = full + (rem > 0U ? 1U : 0U);
  if (bitmap_words < needed) {
    return false;
  }
  for (uint32_t i = 0U; i < full; i++) {
    if (bitmap[i] != ~UINT64_C(0)) {
      return false;
    }
  }
  if (rem > 0U) {
    uint64_t mask = (UINT64_C(1) << rem) - 1ULL;
    if (bitmap[full] != mask) {
      return false;
    }
  }
  for (uint32_t i = needed; i < bitmap_words; i++) {
    if (bitmap[i] != 0ULL) {
      return false;
    }
  }
  return true;
}

static uint64_t quote_make_fixed_header(stag_rt_t *rt,
                                        uint32_t bytes,
                                        const uint64_t *bitmap,
                                        uint32_t bitmap_words,
                                        const char *where) {
  uint64_t size_words_u64 = ((uint64_t)bytes + 7ULL) / 8ULL;
  if (size_words_u64 > STAG_HEADER_MAX_SIZE_WORDS) {
    stag_rt_fatal("%s: block too large (%" PRIu32 " bytes)", where, bytes);
  }
  uint32_t size_words = (uint32_t)size_words_u64;
  uint64_t ptrdata_u64 = bitmap_ptrdata_words(bitmap, bitmap_words);
  if (ptrdata_u64 > (uint64_t)size_words) {
    stag_rt_fatal("%s: pointer bitmap exceeds block size (ptrdata=%" PRIu64
                  ", size_words=%" PRIu32 ")",
                  where, ptrdata_u64, size_words);
  }
  if (ptrdata_u64 > 0ULL && (bytes % 8U) != 0U) {
    stag_rt_fatal("%s: pointer-bearing block size %" PRIu32
                  " is not a multiple of 8",
                  where, bytes);
  }
  uint32_t ptrdata = (uint32_t)ptrdata_u64;
  if (ptrdata == 0U) {
    return stag_header_bytes((uint64_t)bytes, STAG_COLOR_UNMARKED);
  }
  if (bitmap_is_all_ones(bitmap, bitmap_words, size_words)) {
    return stag_header_ptr_only((uint64_t)size_words, STAG_COLOR_UNMARKED);
  }
  if (size_words <= STAG_HEADER_MAX_INLINE_WORDS) {
    return stag_header_inline_bitmap(
        size_words, bitmap_words > 0U ? bitmap[0] : 0ULL, STAG_COLOR_UNMARKED);
  }
  const stag_type_desc_t *desc =
      quote_intern_type_desc(rt, size_words, ptrdata, bitmap);
  return stag_header_desc_fixed(desc, STAG_COLOR_UNMARKED);
}

/* =========================================================================
 * Length-Prefixed Strings & Typed Identifiers
 * ========================================================================= */

typedef struct {
  char *data;
  uint32_t len;
} stag_str_t;

typedef struct {
  uint64_t stamp;
  stag_str_t name;
  int32_t level;
} stag_ident_t;

static stag_str_t str_make(const char *bytes, uint32_t len) {
  stag_str_t s;
  s.len = len;
  s.data = (char *)xmalloc((size_t)len + 1U);
  if (len > 0U) {
    memcpy(s.data, bytes, (size_t)len);
  }
  s.data[len] = '\0';
  return s;
}

static stag_str_t str_clone(stag_str_t s) {
  return str_make(s.data, s.len);
}

static void str_free(stag_str_t *s) {
  free(s->data);
  s->data = NULL;
  s->len = 0;
}

static bool str_equal(stag_str_t a, stag_str_t b) {
  if (a.len != b.len) {
    return false;
  }
  if (a.len == 0U) {
    return true;
  }
  return memcmp(a.data, b.data, (size_t)a.len) == 0;
}

static uint64_t str_hash(stag_str_t s) {
  uint64_t h = UINT64_C(14695981039346656037);
  for (uint32_t i = 0; i < s.len; i++) {
    h ^= (uint64_t)(unsigned char)s.data[i];
    h *= UINT64_C(1099511628211);
  }
  return h;
}

static stag_ident_t ident_clone(const stag_ident_t *id) {
  stag_ident_t out;
  out.stamp = id->stamp;
  out.name = str_clone(id->name);
  out.level = id->level;
  return out;
}

static void ident_free(stag_ident_t *id) {
  str_free(&id->name);
  id->stamp = 0;
  id->level = 0;
}

static bool ident_equal(const stag_ident_t *a, const stag_ident_t *b) {
  return a->stamp == b->stamp && str_equal(a->name, b->name);
}

static uint64_t ident_hash(const stag_ident_t *id) {
  uint64_t z = id->stamp + UINT64_C(0x9E3779B97F4A7C15);
  z = (z ^ (z >> 30)) * UINT64_C(0xBF58476D1CE4E5B9);
  z = (z ^ (z >> 27)) * UINT64_C(0x94D049BB133111EB);
  return z ^ (z >> 31);
}

/* =========================================================================
 * Refcounted C AST Representation
 * ========================================================================= */

/* One instance's types, as the code wire has them ([u32 length][table]):
 * shared by the nodes of the code that instance made, which each name an
 * entry (docs/plans.md, "Code wire format"). Only the OCaml side reads the
 * tables; the runtime copies them through. */
typedef struct {
  uint64_t refcount;
  uint32_t num_entries;
  size_t len;
  uint8_t *bytes;
} stag_tys_t;

typedef struct {
  stag_tys_t *tys;
  uint32_t entry;
} stag_ty_ref_t;

static stag_ty_ref_t ty_ref_clone(const stag_ty_ref_t *ty) {
  if (ty->tys != NULL) {
    ty->tys->refcount++;
  }
  return *ty;
}

static void tys_unref(stag_tys_t *tys) {
  if (tys != NULL && --tys->refcount == 0ULL) {
    free(tys->bytes);
    free(tys);
  }
}

static void ty_ref_free(stag_ty_ref_t *ty) {
  tys_unref(ty->tys);
  ty->tys = NULL;
}

typedef struct stag_ast stag_ast_t;
typedef struct stag_pat stag_pat_t;

typedef struct {
  void *ptr; /* NULL means Stag.Annot.none */
} stag_annot_t;

typedef struct {
  stag_lit_tag_t tag;
  union {
    int64_t i64;
    uint8_t u8;
    stag_str_t str;
  } u;
} stag_lit_t;

/* A value or polymorphic local of the running program that code embeds (a
 * captured local). Plain captures are boxed as a cell's block:
 * [scalar words][pointer words], held in a GC root slot while the capture
 * lives. Poly captures reference their definition by poly_id and retain their
 * sub-captures; if built in a JIT run object, their slot roots the run's owner
 * handle so the run isn't unloaded while the code lives. */
typedef struct stag_capture {
  uint64_t refcount;
  stag_capture_kind_tag_t kind;
  stag_capture_pool_t *pool;
  void **slot;
  /* The binder the code's nodes refer to it by (stamp the runtime's). */
  stag_ident_t ident;
  union {
    struct {
      stag_ty_ref_t ty;
      uint8_t binding[STAG_MODE_AXES];
      uint32_t bytes;
      uint32_t bitmap_words;
      uint64_t *ptr_bitmap;
    } plain;
    struct {
      uint32_t poly_id;
      uint32_t num_subs;
      struct stag_capture **subs;
    } poly;
  } u;
} stag_capture_t;

typedef struct {
  stag_var_ref_tag_t tag;
  union {
    stag_ident_t ident;
    void *ref_ptr;
    stag_str_t name;
    uint32_t intrinsic; /* Of INEXPRESSIBLE_INTRINSIC: in stag_intrinsic_names. */
    stag_capture_t *capture; /* Of CAPTURE: it is the variable. */
  } u;
} stag_var_ref_t;

/* The ident of a local the var ref is (of a capture, the capture's), or NULL. */
static const stag_ident_t *var_ref_local(const stag_var_ref_t *vr) {
  switch (vr->tag) {
    case STAG_VAR_BOUND_LOCAL:
    case STAG_VAR_PERSISTENT_LOCAL:
      return &vr->u.ident;
    case STAG_VAR_CAPTURE:
      return &vr->u.capture->ident;
    case STAG_VAR_FREE:
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      return NULL;
  }
  return NULL;
}

typedef struct {
  stag_ident_t ident;
  stag_annot_t annot;
} stag_arg_annot_t;

typedef struct {
  stag_str_t key;
  stag_provider_tag_t provider;
  stag_ident_t ident;
  void *ref_ptr;
} stag_implicit_entry_t;

typedef struct {
  stag_subs_tag_t tag;
  union {
    struct {
      stag_str_t *names;
      stag_ast_t **exprs;
      uint32_t count;
    } expl;
    struct {
      stag_implicit_entry_t *entries;
      uint32_t count;
    } impl;
  } u;
} stag_subs_t;

typedef struct {
  stag_str_t *path;
  uint32_t path_len;
  stag_package_slot_kind_tag_t kind;
  stag_ty_ref_t ty; /* for STAG_PKG_SLOT_{VAL,UNSIZED_VAL,MUT,UNSIZED_MUT} */
} stag_pkg_slot_desc_t;

typedef struct {
  stag_pkg_slot_desc_t *items;
  uint32_t count;
} stag_pkg_slots_t;

typedef struct {
  stag_pack_slot_tag_t tag;
  union {
    stag_ast_t *val;
    stag_ident_t mut_local;
    void *ref_ptr; /* STAG_PACK_SLOT_MUT_TOPLEVEL, STAG_PACK_SLOT_EXN_STATIC */
    stag_var_ref_t exn_local; /* STAG_PACK_SLOT_EXN_LOCAL */
    struct {
      stag_ast_t *pkg;
      uint32_t index;
      stag_pkg_slots_t slot_kinds;
      stag_ty_ref_t content_ty; /* STAG_PACK_SLOT_MUT_PACKAGE_SLOT only */
    } pkg_slot;
  } u;
} stag_pack_slot_t;

typedef struct {
  stag_pat_t *pat;
  stag_ast_t *body;
} stag_match_case_t;

typedef struct {
  uint8_t tag;
  uint8_t mode[STAG_MODE_AXES]; /* STAG_MEMBER_MODALITY_MEET */
  uint32_t param;  /* STAG_MEMBER_MODALITY_PARAM */
} stag_member_modality_t;

struct stag_pat {
  stag_pat_tag_t tag;
  stag_ty_ref_t ty;
  union {
    stag_ident_t var;
    stag_lit_t lit;
    struct {
      stag_pat_t **items;
      uint32_t count;
    } list; /* TUPLE, ERROR */
    struct {
      stag_pat_t **items;
      uint32_t count;
      bool open_;
    } array;
    stag_pat_t *deref;
    struct {
      void *ctor_ref;
      stag_pat_t **args;
      uint32_t count;
    } construct;
    struct {
      void **field_refs;
      stag_pat_t **pats;
      uint32_t count;
    } record;
    struct {
      stag_str_t tag;
      stag_pat_t *arg; /* NULL if None */
    } poly_variant;
    struct {
      stag_str_t *labels;
      stag_pat_t **pats;
      uint32_t count;
      stag_pat_rest_tag_t rest_tag;
      stag_ident_t rest_ident;
    } poly_record;
    struct {
      stag_pat_t *left;
      stag_pat_t *right;
    } or_;
    struct {
      stag_exn_tag_ref_tag_t tag_kind;
      stag_var_ref_t var; /* Local tag or Package_slot pkg */
      uint32_t index; /* Package_slot only */
      stag_pkg_slots_t slot_kinds; /* Package_slot only */
      stag_ty_ref_t *arg_tys;
      uint32_t arg_ty_count;
      stag_member_modality_t *modalities;
      uint32_t modality_count;
      stag_pat_t **args;
      uint32_t count;
    } dyn_exn;
  } u;
};

struct stag_ast {
  stag_expr_tag_t tag;
  stag_ty_ref_t ty;
  uint64_t refcount;
  union {
    stag_lit_t lit;
    stag_var_ref_t var;
    struct {
      stag_ast_t *a;
      stag_ast_t *b;
    } bin; /* APP, SEQ, INDEX, STORE, AT_OFFSET, YIELD_FROM */
    struct {
      stag_ast_t *a;
      stag_ast_t *b;
      stag_ast_t *c;
    } tern; /* INDEX_SET */
    stag_ast_t *unary; /* DEREF, ADDR, YIELD */
    struct {
      uint32_t vp_id;
      uint32_t ty_id;
      stag_ast_t *body;
    } viewpoint; /* QUOTE, VIEWPOINT */
    struct {
      stag_ident_t ident;
      stag_ident_t *args;
      uint32_t num_args;
      stag_arg_annot_t *annots;
      uint32_t num_annots;
      stag_annot_t result_annot;
      stag_ast_t *body;
      stag_ast_t *in_;
    } let_;
    struct {
      stag_ident_t ident;
      stag_annot_t annot;
      stag_ast_t *body;
      stag_ast_t *in_;
    } let_mut;
    struct {
      stag_var_ref_t target;
      stag_ast_t *value;
    } assign;
    struct {
      stag_ident_t *args;
      uint32_t num_args;
      stag_arg_annot_t *annots;
      uint32_t num_annots;
      stag_ast_t *body;
    } fun_;
    struct {
      /* The literal it is a copy of (its Coroutine_id), kept as written. */
      int64_t literal_id;
      struct code_loc *literal_loc;
      stag_pat_t *arg;
      stag_annot_t arg_annot;
      void *ret_ty_ptr; /* NULL if None */
      bool unboxed_closure;
      stag_ast_t *body;
    } coroutine;
    struct {
      stag_ast_t *inner;
      stag_annot_t annot;
    } annotated;
    struct {
      stag_marker_tag_t marker;
      stag_ast_t *inner;
    } marked;
    struct {
      stag_ast_t *code;
      stag_subs_t subs;
    } splice;
    struct {
      stag_ast_t **items;
      uint32_t count;
    } list; /* TUPLE, ARRAY, ERROR */
    struct {
      void *ctor_ref;
      stag_ast_t **args;
      uint32_t count;
    } construct;
    struct {
      void **field_refs;
      stag_ast_t **exprs;
      uint32_t count;
    } record;
    struct {
      stag_ast_t *inner;
      void *field_ref;
    } field;
    struct {
      stag_ast_t *inner;
      void **field_refs;
      stag_ast_t **exprs;
      uint32_t count;
    } record_update;
    struct {
      stag_ast_t *scrutinee;
      stag_match_case_t *cases;
      uint32_t num_cases;
      stag_match_case_t *exn_cases;
      uint32_t num_exn_cases;
    } match_;
    struct {
      stag_str_t *labels;
      stag_ast_t **exprs;
      uint32_t count;
    } poly_record;
    struct {
      stag_ast_t *inner;
      stag_str_t label;
    } poly_label; /* POLY_FIELD, POLY_RESTRICT */
    struct {
      stag_str_t *labels;
      stag_ast_t **exprs;
      uint32_t count;
      stag_ast_t *base;
    } poly_extend;
    struct {
      stag_ast_t *inner;
      stag_str_t *labels;
      stag_ast_t **exprs;
      uint32_t count;
    } poly_update;
    struct {
      stag_str_t tag;
      stag_ast_t *arg; /* NULL if None */
    } poly_variant;
    struct {
      uint8_t *kinds; /* stag_lift_offset_step_case_t */
      void **field_refs; /* for STAG_OFFSET_STEP_FIELD */
      stag_str_t *labels; /* for STAG_OFFSET_STEP_POLY_FIELD */
      uint32_t count;
    } offset;
    stag_str_t str; /* EXPECT, EXTERNAL */
    void *type_expr_ptr; /* TYPE */
    struct {
      stag_pack_slot_t *slots;
      uint32_t count;
      stag_pkg_slots_t slot_kinds;
    } pack;
    struct {
      stag_ast_t *pkg;
      uint32_t index;
      stag_pkg_slots_t slot_kinds;
      stag_ty_ref_t content_ty; /* GET_MUT, SET_MUT, ADDR_MUT */
      stag_ast_t *value; /* SET_MUT */
    } pkg_op;
    void *fresh_exn_ref; /* FRESH_EXN */
    struct {
      stag_exn_source_tag_t src_kind;
      void *static_ref; /* STAG_EXN_SRC_STATIC */
      stag_var_ref_t local_var; /* STAG_EXN_SRC_LOCAL */
      stag_ast_t *pkg; /* STAG_EXN_SRC_PACKAGE_SLOT */
      uint32_t index; /* STAG_EXN_SRC_PACKAGE_SLOT */
      stag_pkg_slots_t slot_kinds; /* STAG_EXN_SRC_PACKAGE_SLOT */
      stag_member_modality_t *modalities;
      uint32_t modality_count;
      stag_ast_t **args;
      uint32_t num_args;
    } dyn_exn_ctor;
  } u;
};

/* The source location of code (a [Loc.t]): shared, immutable. */
typedef struct code_loc {
  uint32_t refcount;
  stag_str_t file;
  uint32_t start_line, start_col, start_offset;
  uint32_t stop_line, stop_col, stop_offset;
} code_loc_t;

static code_loc_t *code_loc_ref(code_loc_t *loc) {
  loc->refcount++;
  return loc;
}

static void code_loc_unref(code_loc_t *loc) {
  if (--loc->refcount == 0U) {
    free(loc->file.data);
    free(loc);
  }
}

/* A code value: its AST, typed as the viewpoint it was built in sees it
 * (STAG_NO_VIEWPOINT: built in none), and its location. Its handle owns it. */
typedef struct {
  stag_handle_target_t handle;
  stag_ast_t *ast;
  uint32_t vp_id;
  code_loc_t *loc;
} stag_code_t;

static void lit_free(stag_lit_t *lit) {
  if (lit->tag == STAG_LIT_STRING) {
    str_free(&lit->u.str);
  }
}

static stag_lit_t lit_clone(const stag_lit_t *lit) {
  stag_lit_t out = *lit;
  if (lit->tag == STAG_LIT_STRING) {
    out.u.str = str_clone(lit->u.str);
  }
  return out;
}

/* Per-runtime pool of GC root slots for captured values, freed on shutdown. */
static stag_capture_pool_t *capture_pool_of_rt(stag_rt_t *rt) {
#ifdef STAG_QUOTE_STANDALONE
  (void)rt;
  return &g_standalone_capture_pool;
#else
  return &rt->capture_pool;
#endif
}

static void **capture_slot_alloc(stag_rt_t *rt, stag_capture_pool_t **out_pool) {
  stag_capture_pool_t *pool = capture_pool_of_rt(rt);
  *out_pool = pool;
  if (pool->free_len > 0U) {
    return pool->free_slots[--pool->free_len];
  }
  if (pool->chunks == NULL || pool->current_used == STAG_CAPTURE_CHUNK_SLOTS) {
    stag_capture_chunk_t *chunk =
        (stag_capture_chunk_t *)calloc(1U, sizeof(stag_capture_chunk_t));
    if (chunk == NULL) {
      stag_rt_fatal("stag_quote: out of memory (capture roots)");
    }
    chunk->next = pool->chunks;
    pool->chunks = chunk;
    pool->current_used = 0U;
    stag_rt_register_global_roots(rt, chunk->slots, STAG_CAPTURE_CHUNK_SLOTS);
  }
  return &pool->chunks->slots[pool->current_used++];
}

static void capture_slot_free(stag_capture_pool_t *pool, void **slot) {
  *slot = NULL;
  if (pool->free_len == pool->free_cap) {
    size_t cap = (pool->free_cap == 0U) ? 16U : (pool->free_cap * 2U);
    void ***grown =
        (void ***)realloc(pool->free_slots, cap * sizeof(void **));
    if (grown == NULL) {
      stag_rt_fatal("stag_quote: out of memory (capture roots)");
    }
    pool->free_slots = grown;
    pool->free_cap = cap;
  }
  pool->free_slots[pool->free_len++] = slot;
}

static void capture_pool_shutdown(stag_capture_pool_t *pool) {
  stag_capture_chunk_t *chunk = pool->chunks;
  while (chunk != NULL) {
    stag_capture_chunk_t *next = chunk->next;
    free(chunk);
    chunk = next;
  }
  free(pool->free_slots);
  memset(pool, 0, sizeof(*pool));
}

typedef struct {
  stag_rt_t *rt;
  int32_t caller_vp_id;
  uint32_t code_vp_id;
  uint32_t ty_id; /* 0 = unconditionally sealed for code_vp_id */
} extra_seal_entry_t;

static extra_seal_entry_t *g_extra_seals = NULL;
static size_t g_extra_seals_len = 0;
static size_t g_extra_seals_cap = 0;

static void extra_seals_shutdown_all(void) {
  free(g_extra_seals);
  g_extra_seals = NULL;
  g_extra_seals_len = 0;
  g_extra_seals_cap = 0;
}

#ifndef STAG_QUOTE_STANDALONE
static void extra_seals_shutdown_rt(stag_rt_t *rt) {
  size_t dst = 0;
  for (size_t i = 0; i < g_extra_seals_len; i++) {
    if (g_extra_seals[i].rt != rt) {
      g_extra_seals[dst++] = g_extra_seals[i];
    }
  }
  g_extra_seals_len = dst;
  if (g_extra_seals_len == 0U) {
    extra_seals_shutdown_all();
  }
}
#endif

#ifdef STAG_QUOTE_STANDALONE
void stag_quote_standalone_shutdown(void) {
  capture_pool_shutdown(&g_standalone_capture_pool);
  g_standalone_quote_stamp = STAG_INITIAL_QUOTE_STAMP;
  extra_seals_shutdown_all();
  stag_desc_pool_clear(&g_standalone_desc_pool);
}
#else
void stag_quote_shutdown_rt(stag_rt_t *rt) {
  capture_pool_shutdown(&rt->capture_pool);
  extra_seals_shutdown_rt(rt);
}
#endif

static stag_capture_t *capture_ref(stag_capture_t *cap) {
  if (cap != NULL) {
    cap->refcount++;
  }
  return cap;
}

static void capture_unref(stag_capture_t *cap) {
  if (cap == NULL) {
    return;
  }
  if (--cap->refcount == 0ULL) {
    if (cap->slot != NULL) {
      capture_slot_free(cap->pool, cap->slot);
    }
    if (cap->kind == STAG_CAPTURE_PLAIN) {
      ty_ref_free(&cap->u.plain.ty);
      free(cap->u.plain.ptr_bitmap);
    } else {
      for (uint32_t i = 0; i < cap->u.poly.num_subs; i++) {
        capture_unref(cap->u.poly.subs[i]);
      }
      free(cap->u.poly.subs);
    }
    ident_free(&cap->ident);
    free(cap);
  }
}

static void var_ref_free(stag_var_ref_t *vr) {
  switch (vr->tag) {
    case STAG_VAR_BOUND_LOCAL:
    case STAG_VAR_PERSISTENT_LOCAL:
      ident_free(&vr->u.ident);
      break;
    case STAG_VAR_CAPTURE:
      capture_unref(vr->u.capture);
      vr->u.capture = NULL;
      break;
    case STAG_VAR_FREE:
      str_free(&vr->u.name);
      break;
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      break;
  }
}

static stag_var_ref_t var_ref_clone(const stag_var_ref_t *vr) {
  stag_var_ref_t out = *vr;
  switch (vr->tag) {
    case STAG_VAR_BOUND_LOCAL:
    case STAG_VAR_PERSISTENT_LOCAL:
      out.u.ident = ident_clone(&vr->u.ident);
      break;
    case STAG_VAR_CAPTURE:
      capture_ref(out.u.capture);
      break;
    case STAG_VAR_FREE:
      out.u.name = str_clone(vr->u.name);
      break;
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      break;
  }
  return out;
}

static void pkg_slots_free(stag_pkg_slots_t *s) {
  for (uint32_t i = 0; i < s->count; i++) {
    for (uint32_t j = 0; j < s->items[i].path_len; j++) {
      str_free(&s->items[i].path[j]);
    }
    free(s->items[i].path);
    if (s->items[i].kind == STAG_PKG_SLOT_VAL ||
        s->items[i].kind == STAG_PKG_SLOT_UNSIZED_VAL ||
        s->items[i].kind == STAG_PKG_SLOT_MUT ||
        s->items[i].kind == STAG_PKG_SLOT_UNSIZED_MUT) {
      ty_ref_free(&s->items[i].ty);
    }
  }
  free(s->items);
  s->items = NULL;
  s->count = 0U;
}

static void stag_pat_free(stag_pat_t *p) {
  if (p == NULL) {
    return;
  }
  switch (p->tag) {
    case STAG_PAT_ANY:
      break;
    case STAG_PAT_VAR:
      ident_free(&p->u.var);
      break;
    case STAG_PAT_LIT:
      lit_free(&p->u.lit);
      break;
    case STAG_PAT_TUPLE:
    case STAG_PAT_ERROR:
      for (uint32_t i = 0; i < p->u.list.count; i++) {
        stag_pat_free(p->u.list.items[i]);
      }
      free(p->u.list.items);
      break;
    case STAG_PAT_ARRAY:
      for (uint32_t i = 0; i < p->u.array.count; i++) {
        stag_pat_free(p->u.array.items[i]);
      }
      free(p->u.array.items);
      break;
    case STAG_PAT_DEREF:
      stag_pat_free(p->u.deref);
      break;
    case STAG_PAT_CONSTRUCT:
      for (uint32_t i = 0; i < p->u.construct.count; i++) {
        stag_pat_free(p->u.construct.args[i]);
      }
      free(p->u.construct.args);
      break;
    case STAG_PAT_RECORD:
      for (uint32_t i = 0; i < p->u.record.count; i++) {
        stag_pat_free(p->u.record.pats[i]);
      }
      free(p->u.record.field_refs);
      free(p->u.record.pats);
      break;
    case STAG_PAT_POLY_VARIANT:
      str_free(&p->u.poly_variant.tag);
      stag_pat_free(p->u.poly_variant.arg);
      break;
    case STAG_PAT_POLY_RECORD:
      for (uint32_t i = 0; i < p->u.poly_record.count; i++) {
        str_free(&p->u.poly_record.labels[i]);
        stag_pat_free(p->u.poly_record.pats[i]);
      }
      free(p->u.poly_record.labels);
      free(p->u.poly_record.pats);
      if (p->u.poly_record.rest_tag == STAG_PAT_REST_BIND) {
        ident_free(&p->u.poly_record.rest_ident);
      }
      break;
    case STAG_PAT_OR:
      stag_pat_free(p->u.or_.left);
      stag_pat_free(p->u.or_.right);
      break;
    case STAG_PAT_DYNAMIC_EXCEPTION:
      var_ref_free(&p->u.dyn_exn.var);
      if (p->u.dyn_exn.tag_kind == STAG_EXN_TAG_PACKAGE_SLOT) {
        pkg_slots_free(&p->u.dyn_exn.slot_kinds);
      }
      for (uint32_t i = 0; i < p->u.dyn_exn.arg_ty_count; i++) {
        ty_ref_free(&p->u.dyn_exn.arg_tys[i]);
      }
      free(p->u.dyn_exn.arg_tys);
      free(p->u.dyn_exn.modalities);
      for (uint32_t i = 0; i < p->u.dyn_exn.count; i++) {
        stag_pat_free(p->u.dyn_exn.args[i]);
      }
      free(p->u.dyn_exn.args);
      break;
  }
  ty_ref_free(&p->ty);
  free(p);
}

static stag_ast_t *stag_ast_alloc(stag_expr_tag_t tag) {
  stag_ast_t *ast = (stag_ast_t *)xcalloc(1U, sizeof(stag_ast_t));
  ast->refcount = 1ULL;
  ast->tag = tag;
  g_live_ast_count++;
  return ast;
}

static stag_ast_t *stag_ast_ref(stag_ast_t *ast) {
  if (ast != NULL) {
    ast->refcount++;
  }
  return ast;
}

static void stag_ast_unref(stag_ast_t *ast);

static void subs_free(stag_subs_t *subs) {
  if (subs->tag == STAG_SUBS_EXPLICIT) {
    for (uint32_t i = 0; i < subs->u.expl.count; i++) {
      str_free(&subs->u.expl.names[i]);
      stag_ast_unref(subs->u.expl.exprs[i]);
    }
    free(subs->u.expl.names);
    free(subs->u.expl.exprs);
  } else {
    for (uint32_t i = 0; i < subs->u.impl.count; i++) {
      str_free(&subs->u.impl.entries[i].key);
      if (subs->u.impl.entries[i].provider == STAG_PROVIDER_LOCAL) {
        ident_free(&subs->u.impl.entries[i].ident);
      }
    }
    free(subs->u.impl.entries);
  }
}

static void stag_ast_unref(stag_ast_t *ast) {
  if (ast == NULL) {
    return;
  }
  if (ast->refcount == 0ULL) {
    stag_rt_fatal("stag_ast_unref: refcount underflow");
  }
  ast->refcount--;
  if (ast->refcount > 0ULL) {
    return;
  }
  switch (ast->tag) {
    case STAG_EXPR_LIT:
      lit_free(&ast->u.lit);
      break;
    case STAG_EXPR_VAR:
      var_ref_free(&ast->u.var);
      break;
    case STAG_EXPR_APP:
    case STAG_EXPR_SEQ:
    case STAG_EXPR_INDEX:
    case STAG_EXPR_STORE:
    case STAG_EXPR_AT_OFFSET:
    case STAG_EXPR_YIELD_FROM:
      stag_ast_unref(ast->u.bin.a);
      stag_ast_unref(ast->u.bin.b);
      break;
    case STAG_EXPR_COROUTINE:
      code_loc_unref(ast->u.coroutine.literal_loc);
      stag_pat_free(ast->u.coroutine.arg);
      stag_ast_unref(ast->u.coroutine.body);
      break;
    case STAG_EXPR_INDEX_SET:
      stag_ast_unref(ast->u.tern.a);
      stag_ast_unref(ast->u.tern.b);
      stag_ast_unref(ast->u.tern.c);
      break;
    case STAG_EXPR_QUOTE:
    case STAG_EXPR_VIEWPOINT:
      stag_ast_unref(ast->u.viewpoint.body);
      break;
    case STAG_EXPR_DEREF:
    case STAG_EXPR_ADDR:
    case STAG_EXPR_YIELD:
      stag_ast_unref(ast->u.unary);
      break;
    case STAG_EXPR_LET:
      ident_free(&ast->u.let_.ident);
      for (uint32_t i = 0; i < ast->u.let_.num_args; i++) {
        ident_free(&ast->u.let_.args[i]);
      }
      free(ast->u.let_.args);
      for (uint32_t i = 0; i < ast->u.let_.num_annots; i++) {
        ident_free(&ast->u.let_.annots[i].ident);
      }
      free(ast->u.let_.annots);
      stag_ast_unref(ast->u.let_.body);
      stag_ast_unref(ast->u.let_.in_);
      break;
    case STAG_EXPR_LET_MUT:
      ident_free(&ast->u.let_mut.ident);
      stag_ast_unref(ast->u.let_mut.body);
      stag_ast_unref(ast->u.let_mut.in_);
      break;
    case STAG_EXPR_ASSIGN:
      var_ref_free(&ast->u.assign.target);
      stag_ast_unref(ast->u.assign.value);
      break;
    case STAG_EXPR_FUN:
      for (uint32_t i = 0; i < ast->u.fun_.num_args; i++) {
        ident_free(&ast->u.fun_.args[i]);
      }
      free(ast->u.fun_.args);
      for (uint32_t i = 0; i < ast->u.fun_.num_annots; i++) {
        ident_free(&ast->u.fun_.annots[i].ident);
      }
      free(ast->u.fun_.annots);
      stag_ast_unref(ast->u.fun_.body);
      break;
    case STAG_EXPR_ANNOTATED:
      stag_ast_unref(ast->u.annotated.inner);
      break;
    case STAG_EXPR_MARKED:
      stag_ast_unref(ast->u.marked.inner);
      break;
    case STAG_EXPR_SPLICE:
      stag_ast_unref(ast->u.splice.code);
      subs_free(&ast->u.splice.subs);
      break;
    case STAG_EXPR_TUPLE:
    case STAG_EXPR_ARRAY:
    case STAG_EXPR_ERROR:
      for (uint32_t i = 0; i < ast->u.list.count; i++) {
        stag_ast_unref(ast->u.list.items[i]);
      }
      free(ast->u.list.items);
      break;
    case STAG_EXPR_CONSTRUCT:
      for (uint32_t i = 0; i < ast->u.construct.count; i++) {
        stag_ast_unref(ast->u.construct.args[i]);
      }
      free(ast->u.construct.args);
      break;
    case STAG_EXPR_RECORD:
      for (uint32_t i = 0; i < ast->u.record.count; i++) {
        stag_ast_unref(ast->u.record.exprs[i]);
      }
      free(ast->u.record.field_refs);
      free(ast->u.record.exprs);
      break;
    case STAG_EXPR_FIELD:
      stag_ast_unref(ast->u.field.inner);
      break;
    case STAG_EXPR_RECORD_UPDATE:
      stag_ast_unref(ast->u.record_update.inner);
      for (uint32_t i = 0; i < ast->u.record_update.count; i++) {
        stag_ast_unref(ast->u.record_update.exprs[i]);
      }
      free(ast->u.record_update.field_refs);
      free(ast->u.record_update.exprs);
      break;
    case STAG_EXPR_MATCH:
      stag_ast_unref(ast->u.match_.scrutinee);
      for (uint32_t i = 0; i < ast->u.match_.num_cases; i++) {
        stag_pat_free(ast->u.match_.cases[i].pat);
        stag_ast_unref(ast->u.match_.cases[i].body);
      }
      free(ast->u.match_.cases);
      for (uint32_t i = 0; i < ast->u.match_.num_exn_cases; i++) {
        stag_pat_free(ast->u.match_.exn_cases[i].pat);
        stag_ast_unref(ast->u.match_.exn_cases[i].body);
      }
      free(ast->u.match_.exn_cases);
      break;
    case STAG_EXPR_POLY_RECORD:
      for (uint32_t i = 0; i < ast->u.poly_record.count; i++) {
        str_free(&ast->u.poly_record.labels[i]);
        stag_ast_unref(ast->u.poly_record.exprs[i]);
      }
      free(ast->u.poly_record.labels);
      free(ast->u.poly_record.exprs);
      break;
    case STAG_EXPR_POLY_FIELD:
    case STAG_EXPR_POLY_RESTRICT:
      stag_ast_unref(ast->u.poly_label.inner);
      str_free(&ast->u.poly_label.label);
      break;
    case STAG_EXPR_POLY_EXTEND:
      for (uint32_t i = 0; i < ast->u.poly_extend.count; i++) {
        str_free(&ast->u.poly_extend.labels[i]);
        stag_ast_unref(ast->u.poly_extend.exprs[i]);
      }
      free(ast->u.poly_extend.labels);
      free(ast->u.poly_extend.exprs);
      stag_ast_unref(ast->u.poly_extend.base);
      break;
    case STAG_EXPR_POLY_UPDATE:
      stag_ast_unref(ast->u.poly_update.inner);
      for (uint32_t i = 0; i < ast->u.poly_update.count; i++) {
        str_free(&ast->u.poly_update.labels[i]);
        stag_ast_unref(ast->u.poly_update.exprs[i]);
      }
      free(ast->u.poly_update.labels);
      free(ast->u.poly_update.exprs);
      break;
    case STAG_EXPR_POLY_VARIANT:
      str_free(&ast->u.poly_variant.tag);
      stag_ast_unref(ast->u.poly_variant.arg);
      break;
    case STAG_EXPR_OFFSET:
      for (uint32_t i = 0; i < ast->u.offset.count; i++) {
        str_free(&ast->u.offset.labels[i]);
      }
      free(ast->u.offset.kinds);
      free(ast->u.offset.field_refs);
      free(ast->u.offset.labels);
      break;
    case STAG_EXPR_EXPECT:
    case STAG_EXPR_EXTERNAL:
      str_free(&ast->u.str);
      break;
    case STAG_EXPR_TYPE:
      break;
    case STAG_EXPR_PACK:
      for (uint32_t i = 0; i < ast->u.pack.count; i++) {
        stag_pack_slot_t *s = &ast->u.pack.slots[i];
        switch (s->tag) {
          case STAG_PACK_SLOT_VAL:
            stag_ast_unref(s->u.val);
            break;
          case STAG_PACK_SLOT_MUT_LOCAL:
            ident_free(&s->u.mut_local);
            break;
          case STAG_PACK_SLOT_MUT_TOPLEVEL:
          case STAG_PACK_SLOT_EXN_STATIC:
            break;
          case STAG_PACK_SLOT_EXN_LOCAL:
            var_ref_free(&s->u.exn_local);
            break;
          case STAG_PACK_SLOT_MUT_PACKAGE_SLOT:
            stag_ast_unref(s->u.pkg_slot.pkg);
            pkg_slots_free(&s->u.pkg_slot.slot_kinds);
            ty_ref_free(&s->u.pkg_slot.content_ty);
            break;
          case STAG_PACK_SLOT_EXN_PACKAGE_SLOT:
            stag_ast_unref(s->u.pkg_slot.pkg);
            pkg_slots_free(&s->u.pkg_slot.slot_kinds);
            break;
        }
      }
      free(ast->u.pack.slots);
      pkg_slots_free(&ast->u.pack.slot_kinds);
      break;
    case STAG_EXPR_PACKAGE_GET:
      stag_ast_unref(ast->u.pkg_op.pkg);
      pkg_slots_free(&ast->u.pkg_op.slot_kinds);
      break;
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT:
      stag_ast_unref(ast->u.pkg_op.pkg);
      pkg_slots_free(&ast->u.pkg_op.slot_kinds);
      ty_ref_free(&ast->u.pkg_op.content_ty);
      break;
    case STAG_EXPR_PACKAGE_SET_MUT:
      stag_ast_unref(ast->u.pkg_op.pkg);
      pkg_slots_free(&ast->u.pkg_op.slot_kinds);
      ty_ref_free(&ast->u.pkg_op.content_ty);
      stag_ast_unref(ast->u.pkg_op.value);
      break;
    case STAG_EXPR_FRESH_EXN:
      break;
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT:
      switch (ast->u.dyn_exn_ctor.src_kind) {
        case STAG_EXN_SRC_STATIC:
          break;
        case STAG_EXN_SRC_LOCAL:
          var_ref_free(&ast->u.dyn_exn_ctor.local_var);
          break;
        case STAG_EXN_SRC_PACKAGE_SLOT:
          stag_ast_unref(ast->u.dyn_exn_ctor.pkg);
          pkg_slots_free(&ast->u.dyn_exn_ctor.slot_kinds);
          break;
      }
      for (uint32_t i = 0; i < ast->u.dyn_exn_ctor.num_args; i++) {
        stag_ast_unref(ast->u.dyn_exn_ctor.args[i]);
      }
      free(ast->u.dyn_exn_ctor.args);
      free(ast->u.dyn_exn_ctor.modalities);
      break;
  }
  ty_ref_free(&ast->ty);
  g_live_ast_count--;
  free(ast);
}

/* =========================================================================
 * Handle Finalizer & Code Handle Wrapping/Unwrapping
 * ========================================================================= */

static void stag_quote_handle_finalizer(void *block, void *userdata) {
  (void)userdata;
  if (block == NULL) {
    return;
  }
  uint64_t id = 0;
  memcpy(&id, block, sizeof(id));
  stag_handle_target_t *target = (stag_handle_target_t *)(uintptr_t)id;
  if (target == NULL) {
    return;
  }
  switch (target->kind) {
    case STAG_HANDLE_CODE: {
      stag_code_t *code = (stag_code_t *)target;
      stag_ast_unref(code->ast);
      code_loc_unref(code->loc);
      free(code);
      return;
    }
    case STAG_HANDLE_JIT_OWNER:
      ((stag_jit_owner_t *)target)->block = NULL;
      return;
  }
  stag_rt_fatal("stag_quote_handle_finalizer: unknown handle kind %d",
                (int)target->kind);
}

static void install_handle_finalizer(stag_rt_t *rt) {
#ifdef STAG_QUOTE_STANDALONE
  (void)rt;
  stag_set_handle_finalizer_if_null(stag_quote_handle_finalizer, NULL);
#else
  if (rt->heap.handle_finalizer == NULL) {
    stag_rt_set_handle_finalizer(rt, stag_quote_handle_finalizer, NULL);
  }
#endif
}

void stag_quote_install_handle_finalizer(void) {
  install_handle_finalizer(
      stag_rt_require_default("stag_quote_install_handle_finalizer"));
}

/* Takes a reference to [ast] and [loc]. */
static void *alloc_code_handle(stag_rt_t *rt, stag_ast_t *ast, uint32_t vp_id,
                               code_loc_t *loc) {
  install_handle_finalizer(rt);
  stag_code_t *code = (stag_code_t *)xmalloc(sizeof(stag_code_t));
  code->handle.kind = STAG_HANDLE_CODE;
  code->ast = ast;
  code->vp_id = vp_id;
  code->loc = loc;
  void *block = stag_rt_gc_alloc(rt, stag_header_handle(0U));
  uint64_t id = (uint64_t)(uintptr_t)&code->handle;
  memcpy(block, &id, sizeof(id));
  return block;
}

static const stag_code_t *unwrap_code_handle(const void *handle,
                                            const char *where) {
  if (handle == NULL || stag_is_non_pointer(handle)) {
    stag_rt_fatal("%s: invalid code handle (%p)", where, handle);
  }
  uint64_t h = stag_header_load(handle);
  if (stag_header_kind(h) != STAG_KIND_HANDLE) {
    stag_rt_fatal("%s: expected handle block, got kind %u",
                  where, (unsigned)stag_header_kind(h));
  }
  uint64_t id = 0;
  memcpy(&id, handle, sizeof(id));
  const stag_code_t *code = (const stag_code_t *)(uintptr_t)id;
  if (code == NULL) {
    stag_rt_fatal("%s: NULL code inside code handle", where);
  }
  if (code->handle.kind != STAG_HANDLE_CODE) {
    stag_rt_fatal("%s: expected a code handle, got kind %d", where,
                  (int)code->handle.kind);
  }
  return code;
}

/* =========================================================================
 * Hash Tables (Ident Rename Map, String->Var_ref Map, Sets, Maps for Erase)
 * ========================================================================= */

enum {
  SLOT_EMPTY     = 0,
  SLOT_OCCUPIED  = 1,
  SLOT_TOMBSTONE = 2
};

/* --- Ident -> Ident map (for Quote_eval build & instantiate) --- */

typedef struct {
  uint8_t state;
  stag_ident_t key;
  stag_ident_t val;
} ident_rename_slot_t;

typedef struct {
  ident_rename_slot_t *slots;
  size_t cap;
  size_t len;
} ident_rename_map_t;

static void ident_rename_map_init(ident_rename_map_t *m) {
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void ident_rename_map_free(ident_rename_map_t *m) {
  for (size_t i = 0; i < m->cap; i++) {
    if (m->slots[i].state == SLOT_OCCUPIED) {
      ident_free(&m->slots[i].key);
      ident_free(&m->slots[i].val);
    }
  }
  free(m->slots);
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void ident_rename_map_grow(ident_rename_map_t *m) {
  size_t old_cap = m->cap;
  ident_rename_slot_t *old = m->slots;
  size_t new_cap = (old_cap == 0U) ? 16U : (old_cap * 2U);
  m->slots = (ident_rename_slot_t *)xcalloc(new_cap, sizeof(ident_rename_slot_t));
  m->cap = new_cap;
  m->len = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(ident_hash(&old[i].key) & mask);
      while (m->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      m->slots[idx] = old[i];
      m->len++;
    }
  }
  free(old);
}

static const stag_ident_t *ident_rename_map_find(const ident_rename_map_t *m,
                                                 const stag_ident_t *key) {
  if (m->cap == 0U) {
    return NULL;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&m->slots[idx].key, key)) {
      return &m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  return NULL;
}

static void ident_rename_map_set(ident_rename_map_t *m,
                                 const stag_ident_t *key,
                                 const stag_ident_t *val) {
  if (m->cap == 0U || (m->len + 1U) * 2U > m->cap) {
    ident_rename_map_grow(m);
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state == SLOT_OCCUPIED) {
    if (ident_equal(&m->slots[idx].key, key)) {
      ident_free(&m->slots[idx].val);
      m->slots[idx].val = ident_clone(val);
      return;
    }
    idx = (idx + 1U) & mask;
  }
  m->slots[idx].state = SLOT_OCCUPIED;
  m->slots[idx].key = ident_clone(key);
  m->slots[idx].val = ident_clone(val);
  m->len++;
}

/* --- String -> Var_ref map (for Explicit splice entries, first wins) --- */

typedef struct {
  uint8_t state;
  stag_str_t key;
  stag_var_ref_t val;
} str_var_slot_t;

typedef struct {
  str_var_slot_t *slots;
  size_t cap;
  size_t len;
} str_var_map_t;

static void str_var_map_init(str_var_map_t *m) {
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void str_var_map_free(str_var_map_t *m) {
  for (size_t i = 0; i < m->cap; i++) {
    if (m->slots[i].state == SLOT_OCCUPIED) {
      str_free(&m->slots[i].key);
      var_ref_free(&m->slots[i].val);
    }
  }
  free(m->slots);
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void str_var_map_grow(str_var_map_t *m) {
  size_t old_cap = m->cap;
  str_var_slot_t *old = m->slots;
  size_t new_cap = (old_cap == 0U) ? 16U : (old_cap * 2U);
  m->slots = (str_var_slot_t *)xcalloc(new_cap, sizeof(str_var_slot_t));
  m->cap = new_cap;
  m->len = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(str_hash(old[i].key) & mask);
      while (m->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      m->slots[idx] = old[i];
      m->len++;
    }
  }
  free(old);
}

static const stag_var_ref_t *str_var_map_find(const str_var_map_t *m,
                                              stag_str_t key) {
  if (m->cap == 0U) {
    return NULL;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        str_equal(m->slots[idx].key, key)) {
      return &m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  return NULL;
}

/* Inserts only if not already present (first duplicate key wins). */
static void str_var_map_insert_first(str_var_map_t *m,
                                     stag_str_t key,
                                     const stag_var_ref_t *val) {
  if (m->cap == 0U || (m->len + 1U) * 2U > m->cap) {
    str_var_map_grow(m);
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (m->slots[idx].state == SLOT_OCCUPIED) {
    if (str_equal(m->slots[idx].key, key)) {
      return; /* First duplicate wins. */
    }
    idx = (idx + 1U) & mask;
  }
  m->slots[idx].state = SLOT_OCCUPIED;
  m->slots[idx].key = str_clone(key);
  m->slots[idx].val = var_ref_clone(val);
  m->len++;
}

/* --- String Hash Set (for Erase taken & Uses.free) --- */

typedef struct {
  uint8_t state;
  stag_str_t key;
} str_set_slot_t;

typedef struct {
  str_set_slot_t *slots;
  size_t cap;
  size_t len;
} str_set_t;

static void str_set_init(str_set_t *s) {
  s->slots = NULL;
  s->cap = 0;
  s->len = 0;
}

static void str_set_free(str_set_t *s) {
  for (size_t i = 0; i < s->cap; i++) {
    if (s->slots[i].state == SLOT_OCCUPIED) {
      str_free(&s->slots[i].key);
    }
  }
  free(s->slots);
  s->slots = NULL;
  s->cap = 0;
  s->len = 0;
}

static void str_set_grow(str_set_t *s) {
  size_t old_cap = s->cap;
  str_set_slot_t *old = s->slots;
  size_t new_cap = (old_cap == 0U) ? 16U : (old_cap * 2U);
  s->slots = (str_set_slot_t *)xcalloc(new_cap, sizeof(str_set_slot_t));
  s->cap = new_cap;
  s->len = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(str_hash(old[i].key) & mask);
      while (s->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      s->slots[idx] = old[i];
      s->len++;
    }
  }
  free(old);
}

static bool str_set_mem(const str_set_t *s, stag_str_t key) {
  if (s->cap == 0U) {
    return false;
  }
  size_t mask = s->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (s->slots[idx].state != SLOT_EMPTY) {
    if (s->slots[idx].state == SLOT_OCCUPIED &&
        str_equal(s->slots[idx].key, key)) {
      return true;
    }
    idx = (idx + 1U) & mask;
  }
  return false;
}

static void str_set_add(str_set_t *s, stag_str_t key) {
  if (s->cap == 0U || (s->len + 1U) * 2U > s->cap) {
    str_set_grow(s);
  }
  size_t mask = s->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (s->slots[idx].state == SLOT_OCCUPIED) {
    if (str_equal(s->slots[idx].key, key)) {
      return;
    }
    idx = (idx + 1U) & mask;
  }
  s->slots[idx].state = SLOT_OCCUPIED;
  s->slots[idx].key = str_clone(key);
  s->len++;
}

static void str_set_union_into(str_set_t *dst, const str_set_t *src) {
  for (size_t i = 0; i < src->cap; i++) {
    if (src->slots[i].state == SLOT_OCCUPIED) {
      str_set_add(dst, src->slots[i].key);
    }
  }
}

/* --- Ident Hash Set (supports add & remove, for Uses.idents & Names.named) --- */

typedef struct {
  uint8_t state;
  stag_ident_t key;
} ident_set_slot_t;

typedef struct {
  ident_set_slot_t *slots;
  size_t cap;
  size_t len;
  size_t tombs;
} ident_set_t;

static void ident_set_init(ident_set_t *s) {
  s->slots = NULL;
  s->cap = 0;
  s->len = 0;
  s->tombs = 0;
}

static void ident_set_free(ident_set_t *s) {
  for (size_t i = 0; i < s->cap; i++) {
    if (s->slots[i].state == SLOT_OCCUPIED) {
      ident_free(&s->slots[i].key);
    }
  }
  free(s->slots);
  s->slots = NULL;
  s->cap = 0;
  s->len = 0;
  s->tombs = 0;
}

static void ident_set_rehash(ident_set_t *s, size_t new_cap) {
  size_t old_cap = s->cap;
  ident_set_slot_t *old = s->slots;
  s->slots = (ident_set_slot_t *)xcalloc(new_cap, sizeof(ident_set_slot_t));
  s->cap = new_cap;
  s->len = 0;
  s->tombs = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(ident_hash(&old[i].key) & mask);
      while (s->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      s->slots[idx] = old[i];
      s->len++;
    }
  }
  free(old);
}

static bool ident_set_mem(const ident_set_t *s, const stag_ident_t *key) {
  if (s->cap == 0U) {
    return false;
  }
  size_t mask = s->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (s->slots[idx].state != SLOT_EMPTY) {
    if (s->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&s->slots[idx].key, key)) {
      return true;
    }
    idx = (idx + 1U) & mask;
  }
  return false;
}

static void ident_set_add(ident_set_t *s, const stag_ident_t *key) {
  if (s->cap == 0U) {
    ident_set_rehash(s, 8U);
  } else if ((s->len + s->tombs + 1U) * 2U > s->cap) {
    size_t new_cap = ((s->len + 1U) * 4U > s->cap) ? (s->cap * 2U) : s->cap;
    ident_set_rehash(s, new_cap);
  }
  size_t mask = s->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  size_t first_tomb = SIZE_MAX;
  while (s->slots[idx].state != SLOT_EMPTY) {
    if (s->slots[idx].state == SLOT_OCCUPIED) {
      if (ident_equal(&s->slots[idx].key, key)) {
        return;
      }
    } else if (first_tomb == SIZE_MAX) {
      first_tomb = idx;
    }
    idx = (idx + 1U) & mask;
  }
  size_t target = (first_tomb != SIZE_MAX) ? first_tomb : idx;
  if (s->slots[target].state == SLOT_TOMBSTONE) {
    s->tombs--;
  }
  s->slots[target].state = SLOT_OCCUPIED;
  s->slots[target].key = ident_clone(key);
  s->len++;
}

static void ident_set_remove(ident_set_t *s, const stag_ident_t *key) {
  if (s->cap == 0U) {
    return;
  }
  size_t mask = s->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (s->slots[idx].state != SLOT_EMPTY) {
    if (s->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&s->slots[idx].key, key)) {
      ident_free(&s->slots[idx].key);
      s->slots[idx].state = SLOT_TOMBSTONE;
      s->len--;
      s->tombs++;
      return;
    }
    idx = (idx + 1U) & mask;
  }
}

static void ident_set_union_into(ident_set_t *dst, const ident_set_t *src) {
  for (size_t i = 0; i < src->cap; i++) {
    if (src->slots[i].state == SLOT_OCCUPIED) {
      ident_set_add(dst, &src->slots[i].key);
    }
  }
}

/* =========================================================================
 * Binary Wire Reader
 * ========================================================================= */

typedef struct {
  const uint8_t *data;
  size_t len;
  size_t pos;
  void *const *static_ptrs;
  size_t num_static_ptrs;
  /* The code's instances. */
  stag_tys_t **instances;
  uint32_t num_instances;
  /* The code's captures, which CAPTURE nodes name by index. */
  stag_capture_t **captures;
  uint64_t num_captures;
  /* A quote's template, whose binders are numbered from 1, below every stamp
     the runtime makes. */
  bool is_template;
} bin_reader_t;

static void bin_need(bin_reader_t *r, size_t n, const char *where) {
  if (n > r->len - r->pos) {
    stag_rt_fatal("%s: unexpected EOF at offset %zu (need %zu, len %zu)",
                  where, r->pos, n, r->len);
  }
}

static uint8_t bin_u8(bin_reader_t *r, const char *where) {
  bin_need(r, 1U, where);
  return r->data[r->pos++];
}

static uint32_t bin_u32(bin_reader_t *r, const char *where) {
  bin_need(r, 4U, where);
  uint32_t v = ((uint32_t)r->data[r->pos + 0]) |
               ((uint32_t)r->data[r->pos + 1] << 8) |
               ((uint32_t)r->data[r->pos + 2] << 16) |
               ((uint32_t)r->data[r->pos + 3] << 24);
  r->pos += 4U;
  return v;
}

static uint32_t bin_count(bin_reader_t *r, const char *where) {
  uint32_t count = bin_u32(r, where);
  if ((size_t)count > r->len - r->pos) {
    stag_rt_fatal("%s: count %" PRIu32 " exceeds remaining %zu bytes at offset %zu",
                  where, count, r->len - r->pos, r->pos);
  }
  return count;
}

static int32_t bin_i32(bin_reader_t *r, const char *where) {
  uint32_t u = bin_u32(r, where);
  int32_t s = 0;
  memcpy(&s, &u, sizeof(s));
  return s;
}

static uint64_t bin_u64(bin_reader_t *r, const char *where) {
  bin_need(r, 8U, where);
  uint64_t v = ((uint64_t)r->data[r->pos + 0]) |
               ((uint64_t)r->data[r->pos + 1] << 8) |
               ((uint64_t)r->data[r->pos + 2] << 16) |
               ((uint64_t)r->data[r->pos + 3] << 24) |
               ((uint64_t)r->data[r->pos + 4] << 32) |
               ((uint64_t)r->data[r->pos + 5] << 40) |
               ((uint64_t)r->data[r->pos + 6] << 48) |
               ((uint64_t)r->data[r->pos + 7] << 56);
  r->pos += 8U;
  return v;
}

static int64_t bin_i64(bin_reader_t *r, const char *where) {
  uint64_t u = bin_u64(r, where);
  int64_t s = 0;
  memcpy(&s, &u, sizeof(s));
  return s;
}

static stag_str_t bin_str(bin_reader_t *r, const char *where) {
  uint32_t len = bin_u32(r, where);
  bin_need(r, (size_t)len, where);
  stag_str_t s = str_make((const char *)(r->data + r->pos), len);
  r->pos += (size_t)len;
  return s;
}

static code_loc_t *bin_code_loc(bin_reader_t *r, const char *where) {
  code_loc_t *loc = (code_loc_t *)xmalloc(sizeof(code_loc_t));
  loc->refcount = 1U;
  loc->file = bin_str(r, where);
  loc->start_line = bin_u32(r, where);
  loc->start_col = bin_u32(r, where);
  loc->start_offset = bin_u32(r, where);
  loc->stop_line = bin_u32(r, where);
  loc->stop_col = bin_u32(r, where);
  loc->stop_offset = bin_u32(r, where);
  return loc;
}

static stag_ident_t bin_ident(bin_reader_t *r, const char *where) {
  stag_ident_t id;
  id.stamp = bin_u64(r, where);
  if (r->is_template && id.stamp >= STAG_INITIAL_QUOTE_STAMP) {
    stag_rt_fatal("%s: template binder stamp %" PRIu64 " is a runtime stamp",
                  where, id.stamp);
  }
  id.name = bin_str(r, where);
  id.level = bin_i32(r, where);
  return id;
}

static void *bin_static_ptr(bin_reader_t *r, const char *where) {
  uint32_t idx = bin_u32(r, where);
  if ((size_t)idx >= r->num_static_ptrs) {
    stag_rt_fatal("%s: reference %" PRIu32 " of %zu", where, idx,
                  r->num_static_ptrs);
  }
  return r->static_ptrs[idx];
}

static stag_annot_t bin_annot(bin_reader_t *r, const char *where) {
  stag_annot_t a;
  uint32_t idx = bin_u32(r, where);
  if (idx == STAG_STATIC_PTR_NONE) {
    a.ptr = NULL;
  } else {
    if ((size_t)idx >= r->num_static_ptrs) {
      stag_rt_fatal("%s: annotation reference %" PRIu32 " of %zu", where, idx,
                    r->num_static_ptrs);
    }
    a.ptr = r->static_ptrs[idx];
  }
  return a;
}

static stag_ty_ref_t bin_ty_ref(bin_reader_t *r, const char *where) {
  uint32_t instance = bin_u32(r, where);
  uint32_t entry = bin_u32(r, where);
  if (instance >= r->num_instances) {
    stag_rt_fatal("%s: a type of instance %" PRIu32 " of %" PRIu32, where,
                  instance, r->num_instances);
  }
  stag_tys_t *tys = r->instances[instance];
  if (entry >= tys->num_entries) {
    stag_rt_fatal("%s: type %" PRIu32 " of %" PRIu32, where, entry,
                  tys->num_entries);
  }
  tys->refcount++;
  stag_ty_ref_t ty = {tys, entry};
  return ty;
}

static stag_lit_t bin_lit(
bin_reader_t *r, const char *where) {
  stag_lit_t lit;
  memset(&lit, 0, sizeof(lit));
  uint8_t tag = bin_u8(r, where);
  switch (tag) {
    case STAG_LIT_INT:
      lit.tag = STAG_LIT_INT;
      lit.u.i64 = bin_i64(r, where);
      break;
    case STAG_LIT_BOOL:
      lit.tag = STAG_LIT_BOOL;
      lit.u.u8 = bin_u8(r, where) ? 1U : 0U;
      break;
    case STAG_LIT_STRING:
      lit.tag = STAG_LIT_STRING;
      lit.u.str = bin_str(r, where);
      break;
    case STAG_LIT_CHAR:
      lit.tag = STAG_LIT_CHAR;
      lit.u.u8 = bin_u8(r, where);
      break;
    case STAG_LIT_UNIT:
      lit.tag = STAG_LIT_UNIT;
      break;
    default:
      stag_rt_fatal("%s: invalid lit tag %u", where, (unsigned)tag);
  }
  return lit;
}

static stag_var_ref_t bin_var_ref(bin_reader_t *r, const char *where) {
  stag_var_ref_t vr;
  memset(&vr, 0, sizeof(vr));
  uint8_t tag = bin_u8(r, where);
  switch (tag) {
    case STAG_VAR_BOUND_LOCAL:
      vr.tag = STAG_VAR_BOUND_LOCAL;
      vr.u.ident = bin_ident(r, where);
      break;
    case STAG_VAR_PERSISTENT_LOCAL:
      vr.tag = STAG_VAR_PERSISTENT_LOCAL;
      vr.u.ident = bin_ident(r, where);
      break;
    case STAG_VAR_CAPTURE: {
      uint32_t index = bin_u32(r, where);
      if ((uint64_t)index >= r->num_captures) {
        stag_rt_fatal("%s: capture %" PRIu32 " of %" PRIu64, where, index,
                      r->num_captures);
      }
      vr.tag = STAG_VAR_CAPTURE;
      vr.u.capture = capture_ref(r->captures[index]);
      break;
    }
    case STAG_VAR_PRIM:
      vr.tag = STAG_VAR_PRIM;
      vr.u.ref_ptr = bin_static_ptr(r, where);
      break;
    case STAG_VAR_TOPLEVEL:
      vr.tag = STAG_VAR_TOPLEVEL;
      vr.u.ref_ptr = bin_static_ptr(r, where);
      break;
    case STAG_VAR_FREE:
      vr.tag = STAG_VAR_FREE;
      vr.u.name = bin_str(r, where);
      break;
    case STAG_VAR_RESOLVED:
      vr.tag = STAG_VAR_RESOLVED;
      vr.u.ref_ptr = bin_static_ptr(r, where);
      break;
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      vr.tag = STAG_VAR_INEXPRESSIBLE_INTRINSIC;
      vr.u.intrinsic = bin_u32(r, where);
      if (vr.u.intrinsic >= STAG_NUM_INTRINSICS) {
        stag_rt_fatal("%s: intrinsic %" PRIu32 " of %u", where,
                      vr.u.intrinsic, STAG_NUM_INTRINSICS);
      }
      break;
    default:
      stag_rt_fatal("%s: invalid var_ref tag %u", where, (unsigned)tag);
  }
  return vr;
}

static stag_pkg_slots_t bin_pkg_slots(bin_reader_t *r, const char *where) {
  stag_pkg_slots_t out;
  memset(&out, 0, sizeof(out));
  uint32_t n = bin_count(r, where);
  out.count = n;
  if (n > 0U) {
    out.items = (stag_pkg_slot_desc_t *)xcalloc(n, sizeof(stag_pkg_slot_desc_t));
    for (uint32_t i = 0; i < n; i++) {
      uint32_t plen = bin_count(r, where);
      out.items[i].path_len = plen;
      if (plen > 0U) {
        out.items[i].path = (stag_str_t *)xcalloc(plen, sizeof(stag_str_t));
        for (uint32_t j = 0; j < plen; j++) {
          out.items[i].path[j] = bin_str(r, where);
        }
      }
      uint8_t ktag = bin_u8(r, where);
      switch (ktag) {
        case STAG_PKG_SLOT_VAL:
        case STAG_PKG_SLOT_UNSIZED_VAL:
        case STAG_PKG_SLOT_MUT:
        case STAG_PKG_SLOT_UNSIZED_MUT:
          out.items[i].kind = (stag_package_slot_kind_tag_t)ktag;
          out.items[i].ty = bin_ty_ref(r, where);
          break;
        case STAG_PKG_SLOT_EXN:
          out.items[i].kind = STAG_PKG_SLOT_EXN;
          break;
        default:
          stag_rt_fatal("%s: invalid package_slot_kind tag %u", where,
                        (unsigned)ktag);
      }
    }
  }
  return out;
}

static stag_ident_t rt_fresh_ident(stag_rt_t *rt, stag_str_t name, int32_t level) {
  stag_ident_t out;
#ifdef STAG_QUOTE_STANDALONE
  (void)rt;
  out.stamp = g_standalone_quote_stamp++;
#else
  out.stamp = rt->next_quote_stamp++;
#endif
  out.name = str_clone(name);
  out.level = level;
  return out;
}

typedef struct {
  bool is_implicit;
  const stag_subs_t *implicit_subs;
  const str_var_map_t *explicit_entries;
} entry_lookup_t;

static bool lookup_entry(const entry_lookup_t *el,
                         stag_str_t name,
                         stag_var_ref_t *out) {
  if (el->is_implicit) {
    /* Implicit entries are sorted in ascending lexicographic key order. */
    const stag_implicit_entry_t *entries = el->implicit_subs->u.impl.entries;
    uint32_t lo = 0;
    uint32_t hi = el->implicit_subs->u.impl.count;
    while (lo < hi) {
      uint32_t mid = lo + (hi - lo) / 2U;
      stag_str_t k = entries[mid].key;
      uint32_t min_len = (name.len < k.len) ? name.len : k.len;
      int cmp = (min_len > 0U) ? memcmp(name.data, k.data, (size_t)min_len) : 0;
      if (cmp == 0) {
        if (name.len < k.len) {
          cmp = -1;
        } else if (name.len > k.len) {
          cmp = 1;
        }
      }
      if (cmp == 0) {
        switch (entries[mid].provider) {
          case STAG_PROVIDER_LOCAL:
            out->tag = STAG_VAR_BOUND_LOCAL;
            out->u.ident = ident_clone(&entries[mid].ident);
            return true;
          case STAG_PROVIDER_TOPLEVEL:
            out->tag = STAG_VAR_TOPLEVEL;
            out->u.ref_ptr = entries[mid].ref_ptr;
            return true;
          case STAG_PROVIDER_OUTSIDE_QUOTE:
          case STAG_PROVIDER_SEALED:
            return false;
        }
        return false;
      } else if (cmp < 0) {
        hi = mid;
      } else {
        lo = mid + 1U;
      }
    }
    return false;
  } else {
    const stag_var_ref_t *found = str_var_map_find(el->explicit_entries, name);
    if (found == NULL) {
      return false;
    }
    *out = var_ref_clone(found);
    return true;
  }
}

typedef struct {
  stag_tys_t *from;
  stag_tys_t *to;
} tys_copy_t;

/* Instantiating a code value where it is spliced. Each splice has the types
 * of the code's instances to itself: a copy of each, shared by the nodes the
 * splice instantiates, so that two splices of one code value (at two types)
 * share no type variables. A capture's type stays its own: a capture has no
 * type variables (docs/plans.md, "Code wire format"). */
typedef struct {
  stag_rt_t *rt;
  ident_rename_map_t renames;
  const entry_lookup_t *entry;
  tys_copy_t *tys_copies;
  size_t num_tys_copies;
  size_t tys_copies_cap;
} inst_ctx_t;

static stag_ty_ref_t inst_ty_ref(inst_ctx_t *ctx, const stag_ty_ref_t *ty) {
  if (ty->tys == NULL) {
    return *ty;
  }
  stag_tys_t *to = NULL;
  for (size_t i = 0; i < ctx->num_tys_copies; i++) {
    if (ctx->tys_copies[i].from == ty->tys) {
      to = ctx->tys_copies[i].to;
      break;
    }
  }
  if (to == NULL) {
    to = (stag_tys_t *)xmalloc(sizeof(stag_tys_t));
    to->refcount = 1ULL;
    to->num_entries = ty->tys->num_entries;
    to->len = ty->tys->len;
    to->bytes = (uint8_t *)xmalloc(to->len);
    memcpy(to->bytes, ty->tys->bytes, to->len);
    if (ctx->num_tys_copies == ctx->tys_copies_cap) {
      ctx->tys_copies_cap =
          ctx->tys_copies_cap == 0U ? 4U : ctx->tys_copies_cap * 2U;
      ctx->tys_copies = (tys_copy_t *)xrealloc(
          ctx->tys_copies, ctx->tys_copies_cap * sizeof(tys_copy_t));
    }
    ctx->tys_copies[ctx->num_tys_copies].from = ty->tys;
    ctx->tys_copies[ctx->num_tys_copies].to = to;
    ctx->num_tys_copies++;
  }
  to->refcount++;
  stag_ty_ref_t out = {to, ty->entry};
  return out;
}

static stag_ident_t inst_fresh(inst_ctx_t *ctx, const stag_ident_t *ident) {
  const stag_ident_t *existing = ident_rename_map_find(&ctx->renames, ident);
  if (existing != NULL) {
    return ident_clone(existing);
  }
  stag_ident_t fresh = rt_fresh_ident(ctx->rt, ident->name, ident->level);
  ident_rename_map_set(&ctx->renames, ident, &fresh);
  return fresh;
}

static stag_ident_t inst_rename_local(inst_ctx_t *ctx,
                                      bool persistent,
                                      const stag_ident_t *ident) {
  const stag_ident_t *existing = ident_rename_map_find(&ctx->renames, ident);
  if (existing != NULL) {
    return ident_clone(existing);
  }
  if (persistent) {
    return ident_clone(ident);
  }
  stag_rt_fatal(
      "Quote_eval.instantiate: a local the code does not bind (%.*s/%" PRIu64 ")",
      (int)ident->name.len, ident->name.data, ident->stamp);
}

static stag_arg_annot_t *inst_rename_annots(inst_ctx_t *ctx,
                                            const stag_arg_annot_t *annots,
                                            uint32_t count) {
  if (count == 0U) {
    return NULL;
  }
  stag_arg_annot_t *out = (stag_arg_annot_t *)xcalloc(count, sizeof(stag_arg_annot_t));
  for (uint32_t i = 0; i < count; i++) {
    const stag_ident_t *renamed =
        ident_rename_map_find(&ctx->renames, &annots[i].ident);
    if (renamed == NULL) {
      stag_rt_fatal(
          "Quote_eval.instantiate: unbound annot ident (%.*s/%" PRIu64 ")",
          (int)annots[i].ident.name.len, annots[i].ident.name.data,
          annots[i].ident.stamp);
    }
    out[i].ident = ident_clone(renamed);
    out[i].annot = annots[i].annot;
  }
  return out;
}

static stag_pkg_slots_t inst_pkg_slots(inst_ctx_t *ctx,
                                       const stag_pkg_slots_t *s) {
  stag_pkg_slots_t out;
  memset(&out, 0, sizeof(out));
  out.count = s->count;
  if (s->count > 0U) {
    out.items =
        (stag_pkg_slot_desc_t *)xcalloc(s->count, sizeof(stag_pkg_slot_desc_t));
    for (uint32_t i = 0; i < s->count; i++) {
      uint32_t plen = s->items[i].path_len;
      out.items[i].path_len = plen;
      if (plen > 0U) {
        out.items[i].path = (stag_str_t *)xcalloc(plen, sizeof(stag_str_t));
        for (uint32_t j = 0; j < plen; j++) {
          out.items[i].path[j] = str_clone(s->items[i].path[j]);
        }
      }
      out.items[i].kind = s->items[i].kind;
      if (s->items[i].kind == STAG_PKG_SLOT_VAL ||
          s->items[i].kind == STAG_PKG_SLOT_UNSIZED_VAL ||
          s->items[i].kind == STAG_PKG_SLOT_MUT ||
          s->items[i].kind == STAG_PKG_SLOT_UNSIZED_MUT) {
        out.items[i].ty = inst_ty_ref(ctx, &s->items[i].ty);
      }
    }
  }
  return out;
}

static stag_var_ref_t inst_var_ref(inst_ctx_t *ctx,
                                   int64_t depth,
                                   const stag_var_ref_t *vr);

static stag_pat_t *inst_pat(inst_ctx_t *ctx, int64_t depth,
                            const stag_pat_t *p) {
  if (p == NULL) {
    return NULL;
  }
  stag_pat_t *out = (stag_pat_t *)xcalloc(1U, sizeof(stag_pat_t));
  out->tag = p->tag;
  out->ty = inst_ty_ref(ctx, &p->ty);
  switch (p->tag) {
    case STAG_PAT_ANY:
      break;
    case STAG_PAT_VAR:
      out->u.var = inst_fresh(ctx, &p->u.var);
      break;
    case STAG_PAT_LIT:
      out->u.lit = lit_clone(&p->u.lit);
      break;
    case STAG_PAT_TUPLE:
    case STAG_PAT_ERROR:
      out->u.list.count = p->u.list.count;
      if (p->u.list.count > 0U) {
        out->u.list.items =
            (stag_pat_t **)xcalloc(p->u.list.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.list.count; i++) {
          out->u.list.items[i] = inst_pat(ctx, depth, p->u.list.items[i]);
        }
      }
      break;
    case STAG_PAT_ARRAY:
      out->u.array.open_ = p->u.array.open_;
      out->u.array.count = p->u.array.count;
      if (p->u.array.count > 0U) {
        out->u.array.items =
            (stag_pat_t **)xcalloc(p->u.array.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.array.count; i++) {
          out->u.array.items[i] = inst_pat(ctx, depth, p->u.array.items[i]);
        }
      }
      break;
    case STAG_PAT_DEREF:
      out->u.deref = inst_pat(ctx, depth, p->u.deref);
      break;
    case STAG_PAT_CONSTRUCT:
      out->u.construct.ctor_ref = p->u.construct.ctor_ref;
      out->u.construct.count = p->u.construct.count;
      if (p->u.construct.count > 0U) {
        out->u.construct.args =
            (stag_pat_t **)xcalloc(p->u.construct.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.construct.count; i++) {
          out->u.construct.args[i] =
              inst_pat(ctx, depth, p->u.construct.args[i]);
        }
      }
      break;
    case STAG_PAT_RECORD:
      out->u.record.count = p->u.record.count;
      if (p->u.record.count > 0U) {
        out->u.record.field_refs =
            (void **)xcalloc(p->u.record.count, sizeof(void *));
        out->u.record.pats =
            (stag_pat_t **)xcalloc(p->u.record.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.record.count; i++) {
          out->u.record.field_refs[i] = p->u.record.field_refs[i];
          out->u.record.pats[i] = inst_pat(ctx, depth, p->u.record.pats[i]);
        }
      }
      break;
    case STAG_PAT_POLY_VARIANT:
      out->u.poly_variant.tag = str_clone(p->u.poly_variant.tag);
      out->u.poly_variant.arg = inst_pat(ctx, depth, p->u.poly_variant.arg);
      break;
    case STAG_PAT_POLY_RECORD:
      out->u.poly_record.count = p->u.poly_record.count;
      if (p->u.poly_record.count > 0U) {
        out->u.poly_record.labels =
            (stag_str_t *)xcalloc(p->u.poly_record.count, sizeof(stag_str_t));
        out->u.poly_record.pats =
            (stag_pat_t **)xcalloc(p->u.poly_record.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.poly_record.count; i++) {
          out->u.poly_record.labels[i] = str_clone(p->u.poly_record.labels[i]);
          out->u.poly_record.pats[i] =
              inst_pat(ctx, depth, p->u.poly_record.pats[i]);
        }
      }
      out->u.poly_record.rest_tag = p->u.poly_record.rest_tag;
      if (p->u.poly_record.rest_tag == STAG_PAT_REST_BIND) {
        out->u.poly_record.rest_ident =
            inst_fresh(ctx, &p->u.poly_record.rest_ident);
      }
      break;
    case STAG_PAT_OR:
      out->u.or_.left = inst_pat(ctx, depth, p->u.or_.left);
      out->u.or_.right = inst_pat(ctx, depth, p->u.or_.right);
      break;
    case STAG_PAT_DYNAMIC_EXCEPTION:
      out->u.dyn_exn.tag_kind = p->u.dyn_exn.tag_kind;
      out->u.dyn_exn.var = inst_var_ref(ctx, depth, &p->u.dyn_exn.var);
      if (p->u.dyn_exn.tag_kind == STAG_EXN_TAG_PACKAGE_SLOT) {
        out->u.dyn_exn.index = p->u.dyn_exn.index;
        out->u.dyn_exn.slot_kinds =
            inst_pkg_slots(ctx, &p->u.dyn_exn.slot_kinds);
      }
      out->u.dyn_exn.arg_ty_count = p->u.dyn_exn.arg_ty_count;
      if (p->u.dyn_exn.arg_ty_count > 0U) {
        out->u.dyn_exn.arg_tys = (stag_ty_ref_t *)xcalloc(
            p->u.dyn_exn.arg_ty_count, sizeof(stag_ty_ref_t));
        for (uint32_t i = 0; i < p->u.dyn_exn.arg_ty_count; i++) {
          out->u.dyn_exn.arg_tys[i] =
              inst_ty_ref(ctx, &p->u.dyn_exn.arg_tys[i]);
        }
      }
      out->u.dyn_exn.modality_count = p->u.dyn_exn.modality_count;
      if (p->u.dyn_exn.modality_count > 0U) {
        out->u.dyn_exn.modalities = (stag_member_modality_t *)xcalloc(
            p->u.dyn_exn.modality_count, sizeof(stag_member_modality_t));
        memcpy(out->u.dyn_exn.modalities,
               p->u.dyn_exn.modalities,
               p->u.dyn_exn.modality_count * sizeof(stag_member_modality_t));
      }
      out->u.dyn_exn.count = p->u.dyn_exn.count;
      if (p->u.dyn_exn.count > 0U) {
        out->u.dyn_exn.args = (stag_pat_t **)xcalloc(
            p->u.dyn_exn.count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < p->u.dyn_exn.count; i++) {
          out->u.dyn_exn.args[i] =
              inst_pat(ctx, depth, p->u.dyn_exn.args[i]);
        }
      }
      break;
  }
  return out;
}

static stag_var_ref_t inst_var_ref(inst_ctx_t *ctx,
                                   int64_t depth,
                                   const stag_var_ref_t *vr) {
  stag_var_ref_t out;
  memset(&out, 0, sizeof(out));
  switch (vr->tag) {
    case STAG_VAR_FREE:
      if (depth == 0 && lookup_entry(ctx->entry, vr->u.name, &out)) {
        return out;
      }
      return var_ref_clone(vr);
    case STAG_VAR_BOUND_LOCAL:
      out.tag = STAG_VAR_BOUND_LOCAL;
      out.u.ident = inst_rename_local(ctx, false, &vr->u.ident);
      return out;
    case STAG_VAR_PERSISTENT_LOCAL:
      out.tag = vr->tag;
      out.u.ident = inst_rename_local(ctx, true, &vr->u.ident);
      return out;
    case STAG_VAR_CAPTURE:
      return var_ref_clone(vr);
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      return var_ref_clone(vr);
  }
  stag_rt_fatal("inst_var_ref: unreachable");
}

static stag_ast_t *inst_expr(inst_ctx_t *ctx,
                             int64_t depth,
                             const stag_ast_t *e) {
  stag_ast_t *out = stag_ast_alloc(e->tag);
  out->ty = inst_ty_ref(ctx, &e->ty);
  switch (e->tag) {
    case STAG_EXPR_LIT:
      out->u.lit = lit_clone(&e->u.lit);
      break;
    case STAG_EXPR_VAR:
      out->u.var = inst_var_ref(ctx, depth, &e->u.var);
      break;
    case STAG_EXPR_APP:
    case STAG_EXPR_SEQ:
    case STAG_EXPR_INDEX:
    case STAG_EXPR_STORE:
    case STAG_EXPR_AT_OFFSET:
    case STAG_EXPR_YIELD_FROM:
      out->u.bin.a = inst_expr(ctx, depth, e->u.bin.a);
      out->u.bin.b = inst_expr(ctx, depth, e->u.bin.b);
      break;
    case STAG_EXPR_COROUTINE:
      out->u.coroutine.literal_id = e->u.coroutine.literal_id;
      out->u.coroutine.literal_loc = code_loc_ref(e->u.coroutine.literal_loc);
      out->u.coroutine.arg = inst_pat(ctx, depth, e->u.coroutine.arg);
      out->u.coroutine.arg_annot = e->u.coroutine.arg_annot;
      out->u.coroutine.ret_ty_ptr = e->u.coroutine.ret_ty_ptr;
      out->u.coroutine.unboxed_closure = e->u.coroutine.unboxed_closure;
      out->u.coroutine.body = inst_expr(ctx, depth, e->u.coroutine.body);
      break;
    case STAG_EXPR_INDEX_SET:
      out->u.tern.a = inst_expr(ctx, depth, e->u.tern.a);
      out->u.tern.b = inst_expr(ctx, depth, e->u.tern.b);
      out->u.tern.c = inst_expr(ctx, depth, e->u.tern.c);
      break;
    case STAG_EXPR_DEREF:
    case STAG_EXPR_ADDR:
    case STAG_EXPR_YIELD:
      out->u.unary = inst_expr(ctx, depth, e->u.unary);
      break;
    case STAG_EXPR_QUOTE:
      out->u.viewpoint.vp_id = e->u.viewpoint.vp_id;
      out->u.viewpoint.body = inst_expr(ctx, depth + 1, e->u.viewpoint.body);
      break;
    case STAG_EXPR_VIEWPOINT:
      out->u.viewpoint.vp_id = e->u.viewpoint.vp_id;
      out->u.viewpoint.ty_id = e->u.viewpoint.ty_id;
      out->u.viewpoint.body = inst_expr(ctx, depth, e->u.viewpoint.body);
      break;
    case STAG_EXPR_LET: {
      out->u.let_.ident = inst_fresh(ctx, &e->u.let_.ident);
      uint32_t na = e->u.let_.num_args;
      out->u.let_.num_args = na;
      if (na > 0U) {
        out->u.let_.args = (stag_ident_t *)xcalloc(na, sizeof(stag_ident_t));
        for (uint32_t i = 0; i < na; i++) {
          out->u.let_.args[i] = inst_fresh(ctx, &e->u.let_.args[i]);
        }
      }
      out->u.let_.num_annots = e->u.let_.num_annots;
      out->u.let_.annots =
          inst_rename_annots(ctx, e->u.let_.annots, e->u.let_.num_annots);
      out->u.let_.result_annot = e->u.let_.result_annot;
      out->u.let_.body = inst_expr(ctx, depth, e->u.let_.body);
      out->u.let_.in_ = inst_expr(ctx, depth, e->u.let_.in_);
      break;
    }
    case STAG_EXPR_LET_MUT:
      out->u.let_mut.ident = inst_fresh(ctx, &e->u.let_mut.ident);
      out->u.let_mut.annot = e->u.let_mut.annot;
      out->u.let_mut.body = inst_expr(ctx, depth, e->u.let_mut.body);
      out->u.let_mut.in_ = inst_expr(ctx, depth, e->u.let_mut.in_);
      break;
    case STAG_EXPR_ASSIGN:
      out->u.assign.target = inst_var_ref(ctx, depth, &e->u.assign.target);
      out->u.assign.value = inst_expr(ctx, depth, e->u.assign.value);
      break;
    case STAG_EXPR_FUN: {
      uint32_t na = e->u.fun_.num_args;
      out->u.fun_.num_args = na;
      if (na > 0U) {
        out->u.fun_.args = (stag_ident_t *)xcalloc(na, sizeof(stag_ident_t));
        for (uint32_t i = 0; i < na; i++) {
          out->u.fun_.args[i] = inst_fresh(ctx, &e->u.fun_.args[i]);
        }
      }
      out->u.fun_.num_annots = e->u.fun_.num_annots;
      out->u.fun_.annots =
          inst_rename_annots(ctx, e->u.fun_.annots, e->u.fun_.num_annots);
      out->u.fun_.body = inst_expr(ctx, depth, e->u.fun_.body);
      break;
    }
    case STAG_EXPR_ANNOTATED:
      out->u.annotated.annot = e->u.annotated.annot;
      out->u.annotated.inner = inst_expr(ctx, depth, e->u.annotated.inner);
      break;
    case STAG_EXPR_MARKED:
      out->u.marked.marker = e->u.marked.marker;
      out->u.marked.inner = inst_expr(ctx, depth, e->u.marked.inner);
      break;
    case STAG_EXPR_SPLICE: {
      if (e->u.splice.subs.tag == STAG_SUBS_IMPLICIT) {
        out->u.splice.subs.tag = STAG_SUBS_IMPLICIT;
        uint32_t n = e->u.splice.subs.u.impl.count;
        out->u.splice.subs.u.impl.count = n;
        if (n > 0U) {
          out->u.splice.subs.u.impl.entries = (stag_implicit_entry_t *)xcalloc(
              n, sizeof(stag_implicit_entry_t));
          for (uint32_t i = 0; i < n; i++) {
            const stag_implicit_entry_t *src = &e->u.splice.subs.u.impl.entries[i];
            stag_implicit_entry_t *dst = &out->u.splice.subs.u.impl.entries[i];
            dst->key = str_clone(src->key);
            dst->provider = src->provider;
            if (src->provider == STAG_PROVIDER_LOCAL) {
              dst->ident = inst_rename_local(ctx, false, &src->ident);
            } else if (src->provider == STAG_PROVIDER_TOPLEVEL) {
              dst->ref_ptr = src->ref_ptr;
            }
          }
        }
        out->u.splice.code = inst_expr(ctx, depth - 1, e->u.splice.code);
      } else {
        out->u.splice.code = inst_expr(ctx, depth - 1, e->u.splice.code);
        out->u.splice.subs.tag = STAG_SUBS_EXPLICIT;
        uint32_t n = e->u.splice.subs.u.expl.count;
        out->u.splice.subs.u.expl.count = n;
        if (n > 0U) {
          out->u.splice.subs.u.expl.names =
              (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
          out->u.splice.subs.u.expl.exprs =
              (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
          for (uint32_t i = 0; i < n; i++) {
            out->u.splice.subs.u.expl.names[i] =
                str_clone(e->u.splice.subs.u.expl.names[i]);
            out->u.splice.subs.u.expl.exprs[i] =
                inst_expr(ctx, depth, e->u.splice.subs.u.expl.exprs[i]);
          }
        }
      }
      break;
    }
    case STAG_EXPR_TUPLE:
    case STAG_EXPR_ARRAY:
    case STAG_EXPR_ERROR: {
      uint32_t n = e->u.list.count;
      out->u.list.count = n;
      if (n > 0U) {
        out->u.list.items = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.list.items[i] = inst_expr(ctx, depth, e->u.list.items[i]);
        }
      }
      break;
    }
    case STAG_EXPR_CONSTRUCT: {
      out->u.construct.ctor_ref = e->u.construct.ctor_ref;
      uint32_t n = e->u.construct.count;
      out->u.construct.count = n;
      if (n > 0U) {
        out->u.construct.args = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.construct.args[i] = inst_expr(ctx, depth, e->u.construct.args[i]);
        }
      }
      break;
    }
    case STAG_EXPR_RECORD: {
      uint32_t n = e->u.record.count;
      out->u.record.count = n;
      if (n > 0U) {
        out->u.record.field_refs = (void **)xcalloc(n, sizeof(void *));
        out->u.record.exprs = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.record.field_refs[i] = e->u.record.field_refs[i];
          out->u.record.exprs[i] = inst_expr(ctx, depth, e->u.record.exprs[i]);
        }
      }
      break;
    }
    case STAG_EXPR_FIELD:
      out->u.field.field_ref = e->u.field.field_ref;
      out->u.field.inner = inst_expr(ctx, depth, e->u.field.inner);
      break;
    case STAG_EXPR_RECORD_UPDATE: {
      out->u.record_update.inner = inst_expr(ctx, depth, e->u.record_update.inner);
      uint32_t n = e->u.record_update.count;
      out->u.record_update.count = n;
      if (n > 0U) {
        out->u.record_update.field_refs = (void **)xcalloc(n, sizeof(void *));
        out->u.record_update.exprs =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.record_update.field_refs[i] = e->u.record_update.field_refs[i];
          out->u.record_update.exprs[i] =
              inst_expr(ctx, depth, e->u.record_update.exprs[i]);
        }
      }
      break;
    }
    case STAG_EXPR_MATCH: {
      /* Rename all patterns first (matching quote_eval.ml go_step), then map_children. */
      uint32_t nc = e->u.match_.num_cases;
      uint32_t ne = e->u.match_.num_exn_cases;
      out->u.match_.num_cases = nc;
      out->u.match_.num_exn_cases = ne;
      if (nc > 0U) {
        out->u.match_.cases =
            (stag_match_case_t *)xcalloc(nc, sizeof(stag_match_case_t));
        for (uint32_t i = 0; i < nc; i++) {
          out->u.match_.cases[i].pat =
              inst_pat(ctx, depth, e->u.match_.cases[i].pat);
        }
      }
      if (ne > 0U) {
        out->u.match_.exn_cases =
            (stag_match_case_t *)xcalloc(ne, sizeof(stag_match_case_t));
        for (uint32_t i = 0; i < ne; i++) {
          out->u.match_.exn_cases[i].pat =
              inst_pat(ctx, depth, e->u.match_.exn_cases[i].pat);
        }
      }
      out->u.match_.scrutinee = inst_expr(ctx, depth, e->u.match_.scrutinee);
      for (uint32_t i = 0; i < nc; i++) {
        out->u.match_.cases[i].body =
            inst_expr(ctx, depth, e->u.match_.cases[i].body);
      }
      for (uint32_t i = 0; i < ne; i++) {
        out->u.match_.exn_cases[i].body =
            inst_expr(ctx, depth, e->u.match_.exn_cases[i].body);
      }
      break;
    }
    case STAG_EXPR_POLY_RECORD: {
      uint32_t n = e->u.poly_record.count;
      out->u.poly_record.count = n;
      if (n > 0U) {
        out->u.poly_record.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        out->u.poly_record.exprs = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.poly_record.labels[i] = str_clone(e->u.poly_record.labels[i]);
          out->u.poly_record.exprs[i] =
              inst_expr(ctx, depth, e->u.poly_record.exprs[i]);
        }
      }
      break;
    }
    case STAG_EXPR_POLY_FIELD:
    case STAG_EXPR_POLY_RESTRICT:
      out->u.poly_label.label = str_clone(e->u.poly_label.label);
      out->u.poly_label.inner = inst_expr(ctx, depth, e->u.poly_label.inner);
      break;
    case STAG_EXPR_POLY_EXTEND: {
      uint32_t n = e->u.poly_extend.count;
      out->u.poly_extend.count = n;
      if (n > 0U) {
        out->u.poly_extend.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        out->u.poly_extend.exprs = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.poly_extend.labels[i] = str_clone(e->u.poly_extend.labels[i]);
          out->u.poly_extend.exprs[i] =
              inst_expr(ctx, depth, e->u.poly_extend.exprs[i]);
        }
      }
      out->u.poly_extend.base = inst_expr(ctx, depth, e->u.poly_extend.base);
      break;
    }
    case STAG_EXPR_POLY_UPDATE: {
      out->u.poly_update.inner = inst_expr(ctx, depth, e->u.poly_update.inner);
      uint32_t n = e->u.poly_update.count;
      out->u.poly_update.count = n;
      if (n > 0U) {
        out->u.poly_update.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        out->u.poly_update.exprs = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.poly_update.labels[i] = str_clone(e->u.poly_update.labels[i]);
          out->u.poly_update.exprs[i] =
              inst_expr(ctx, depth, e->u.poly_update.exprs[i]);
        }
      }
      break;
    }
    case STAG_EXPR_POLY_VARIANT:
      out->u.poly_variant.tag = str_clone(e->u.poly_variant.tag);
      if (e->u.poly_variant.arg != NULL) {
        out->u.poly_variant.arg = inst_expr(ctx, depth, e->u.poly_variant.arg);
      }
      break;
    case STAG_EXPR_OFFSET: {
      uint32_t n = e->u.offset.count;
      out->u.offset.count = n;
      out->u.offset.kinds = (uint8_t *)xcalloc(n, sizeof(uint8_t));
      out->u.offset.field_refs = (void **)xcalloc(n, sizeof(void *));
      out->u.offset.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
      for (uint32_t i = 0; i < n; i++) {
        out->u.offset.kinds[i] = e->u.offset.kinds[i];
        out->u.offset.field_refs[i] = e->u.offset.field_refs[i];
        out->u.offset.labels[i] = str_clone(e->u.offset.labels[i]);
      }
      break;
    }
    case STAG_EXPR_EXPECT:
    case STAG_EXPR_EXTERNAL:
      out->u.str = str_clone(e->u.str);
      break;
    case STAG_EXPR_TYPE:
      out->u.type_expr_ptr = e->u.type_expr_ptr;
      break;
    case STAG_EXPR_PACK: {
      uint32_t n = e->u.pack.count;
      out->u.pack.count = n;
      if (n > 0U) {
        out->u.pack.slots =
            (stag_pack_slot_t *)xcalloc(n, sizeof(stag_pack_slot_t));
        for (uint32_t i = 0; i < n; i++) {
          const stag_pack_slot_t *s = &e->u.pack.slots[i];
          stag_pack_slot_t *d = &out->u.pack.slots[i];
          d->tag = s->tag;
          switch (s->tag) {
            case STAG_PACK_SLOT_VAL:
              d->u.val = inst_expr(ctx, depth, s->u.val);
              break;
            case STAG_PACK_SLOT_MUT_LOCAL:
              d->u.mut_local = inst_rename_local(ctx, false, &s->u.mut_local);
              break;
            case STAG_PACK_SLOT_MUT_TOPLEVEL:
            case STAG_PACK_SLOT_EXN_STATIC:
              d->u.ref_ptr = s->u.ref_ptr;
              break;
            case STAG_PACK_SLOT_EXN_LOCAL:
              d->u.exn_local = inst_var_ref(ctx, depth, &s->u.exn_local);
              break;
            case STAG_PACK_SLOT_MUT_PACKAGE_SLOT:
              d->u.pkg_slot.pkg = inst_expr(ctx, depth, s->u.pkg_slot.pkg);
              d->u.pkg_slot.index = s->u.pkg_slot.index;
              d->u.pkg_slot.slot_kinds =
                  inst_pkg_slots(ctx, &s->u.pkg_slot.slot_kinds);
              d->u.pkg_slot.content_ty =
                  inst_ty_ref(ctx, &s->u.pkg_slot.content_ty);
              break;
            case STAG_PACK_SLOT_EXN_PACKAGE_SLOT:
              d->u.pkg_slot.pkg = inst_expr(ctx, depth, s->u.pkg_slot.pkg);
              d->u.pkg_slot.index = s->u.pkg_slot.index;
              d->u.pkg_slot.slot_kinds =
                  inst_pkg_slots(ctx, &s->u.pkg_slot.slot_kinds);
              break;
          }
        }
      }
      out->u.pack.slot_kinds = inst_pkg_slots(ctx, &e->u.pack.slot_kinds);
      break;
    }
    case STAG_EXPR_PACKAGE_GET:
      out->u.pkg_op.pkg = inst_expr(ctx, depth, e->u.pkg_op.pkg);
      out->u.pkg_op.index = e->u.pkg_op.index;
      out->u.pkg_op.slot_kinds = inst_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      break;
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT:
      out->u.pkg_op.pkg = inst_expr(ctx, depth, e->u.pkg_op.pkg);
      out->u.pkg_op.index = e->u.pkg_op.index;
      out->u.pkg_op.slot_kinds = inst_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      out->u.pkg_op.content_ty = inst_ty_ref(ctx, &e->u.pkg_op.content_ty);
      break;
    case STAG_EXPR_PACKAGE_SET_MUT:
      out->u.pkg_op.pkg = inst_expr(ctx, depth, e->u.pkg_op.pkg);
      out->u.pkg_op.index = e->u.pkg_op.index;
      out->u.pkg_op.slot_kinds = inst_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      out->u.pkg_op.content_ty = inst_ty_ref(ctx, &e->u.pkg_op.content_ty);
      out->u.pkg_op.value = inst_expr(ctx, depth, e->u.pkg_op.value);
      break;
    case STAG_EXPR_FRESH_EXN:
      out->u.fresh_exn_ref = e->u.fresh_exn_ref;
      break;
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT: {
      out->u.dyn_exn_ctor.src_kind = e->u.dyn_exn_ctor.src_kind;
      switch (e->u.dyn_exn_ctor.src_kind) {
        case STAG_EXN_SRC_STATIC:
          out->u.dyn_exn_ctor.static_ref = e->u.dyn_exn_ctor.static_ref;
          break;
        case STAG_EXN_SRC_LOCAL:
          out->u.dyn_exn_ctor.local_var =
              inst_var_ref(ctx, depth, &e->u.dyn_exn_ctor.local_var);
          break;
        case STAG_EXN_SRC_PACKAGE_SLOT:
          out->u.dyn_exn_ctor.pkg =
              inst_expr(ctx, depth, e->u.dyn_exn_ctor.pkg);
          out->u.dyn_exn_ctor.index = e->u.dyn_exn_ctor.index;
          out->u.dyn_exn_ctor.slot_kinds =
              inst_pkg_slots(ctx, &e->u.dyn_exn_ctor.slot_kinds);
          break;
      }
      out->u.dyn_exn_ctor.modality_count = e->u.dyn_exn_ctor.modality_count;
      if (e->u.dyn_exn_ctor.modality_count > 0U) {
        out->u.dyn_exn_ctor.modalities = (stag_member_modality_t *)xcalloc(
            e->u.dyn_exn_ctor.modality_count, sizeof(stag_member_modality_t));
        memcpy(out->u.dyn_exn_ctor.modalities,
               e->u.dyn_exn_ctor.modalities,
               e->u.dyn_exn_ctor.modality_count *
                   sizeof(stag_member_modality_t));
      }
      uint32_t n = e->u.dyn_exn_ctor.num_args;
      out->u.dyn_exn_ctor.num_args = n;
      if (n > 0U) {
        out->u.dyn_exn_ctor.args =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          out->u.dyn_exn_ctor.args[i] =
              inst_expr(ctx, depth, e->u.dyn_exn_ctor.args[i]);
        }
      }
      break;
    }
  }
  return out;
}

static stag_ast_t *instantiate_ast(stag_rt_t *rt,
                                   const stag_ast_t *code,
                                   const entry_lookup_t *entry) {
  inst_ctx_t ctx;
  ctx.rt = rt;
  ident_rename_map_init(&ctx.renames);
  ctx.entry = entry;
  ctx.tys_copies = NULL;
  ctx.num_tys_copies = 0U;
  ctx.tys_copies_cap = 0U;
  stag_ast_t *result = inst_expr(&ctx, 0, code);
  ident_rename_map_free(&ctx.renames);
  for (size_t i = 0; i < ctx.num_tys_copies; i++) {
    tys_unref(ctx.tys_copies[i].to);
  }
  free(ctx.tys_copies);
  return result;
}

typedef struct {
  bool is_let;
  stag_ident_t ident;
  stag_ast_t *sub;
} explicit_sub_info_t;

/* Code [acc] built in viewpoint [vp_id], spliced: in a viewpoint node, sealed
 * by the splice's type and typed as the splice site sees it. */
static stag_ast_t *in_code_viewpoint(stag_ast_t *acc, uint32_t vp_id,
                                     uint32_t splice_ty_id,
                                     const stag_ty_ref_t *site_ty) {
  if (vp_id == STAG_NO_VIEWPOINT) {
    return acc;
  }
  stag_ast_t *vp = stag_ast_alloc(STAG_EXPR_VIEWPOINT);
  vp->ty = ty_ref_clone(site_ty);
  vp->u.viewpoint.vp_id = vp_id;
  vp->u.viewpoint.ty_id = splice_ty_id;
  vp->u.viewpoint.body = acc;
  return vp;
}

static stag_ast_t *splice_code_ast(stag_rt_t *rt,
                                   const stag_code_t *code,
                                   const stag_subs_t *subs,
                                   int64_t level,
                                   uint32_t splice_ty_id,
                                   const stag_ty_ref_t *site_ty) {
  if (subs->tag == STAG_SUBS_IMPLICIT) {
    entry_lookup_t el;
    el.is_implicit = true;
    el.implicit_subs = subs;
    el.explicit_entries = NULL;
    return in_code_viewpoint(instantiate_ast(rt, code->ast, &el), code->vp_id,
                             splice_ty_id, site_ty);
  }

  uint32_t n = subs->u.expl.count;
  explicit_sub_info_t *infos =
      (n > 0U) ? (explicit_sub_info_t *)xcalloc(n, sizeof(explicit_sub_info_t))
               : NULL;
  str_var_map_t entries;
  str_var_map_init(&entries);

  for (uint32_t i = 0; i < n; i++) {
    stag_str_t name = subs->u.expl.names[i];
    stag_ast_t *sub = subs->u.expl.exprs[i];
    if (sub->tag == STAG_EXPR_VAR &&
        (sub->u.var.tag == STAG_VAR_BOUND_LOCAL ||
         sub->u.var.tag == STAG_VAR_PERSISTENT_LOCAL ||
         sub->u.var.tag == STAG_VAR_CAPTURE ||
         sub->u.var.tag == STAG_VAR_TOPLEVEL)) {
      infos[i].is_let = false;
      str_var_map_insert_first(&entries, name, &sub->u.var);
    } else {
      infos[i].is_let = true;
      infos[i].ident = rt_fresh_ident(rt, name, (int32_t)level);
      infos[i].sub = sub;
      stag_var_ref_t vr;
      memset(&vr, 0, sizeof(vr));
      vr.tag = STAG_VAR_BOUND_LOCAL;
      vr.u.ident = infos[i].ident;
      str_var_map_insert_first(&entries, name, &vr);
    }
  }

  entry_lookup_t el;
  el.is_implicit = false;
  el.implicit_subs = NULL;
  el.explicit_entries = &entries;
  stag_ast_t *acc =
      in_code_viewpoint(instantiate_ast(rt, code->ast, &el), code->vp_id,
                        splice_ty_id, site_ty);
  str_var_map_free(&entries);

  for (uint32_t i = n; i > 0U; i--) {
    uint32_t idx = i - 1U;
    if (infos[idx].is_let) {
      stag_ast_t *let_node = stag_ast_alloc(STAG_EXPR_LET);
      let_node->ty = ty_ref_clone(site_ty);
      let_node->u.let_.ident = infos[idx].ident; /* transfers ownership */
      let_node->u.let_.args = NULL;
      let_node->u.let_.num_args = 0;
      let_node->u.let_.annots = NULL;
      let_node->u.let_.num_annots = 0;
      let_node->u.let_.result_annot.ptr = NULL;
      let_node->u.let_.body = stag_ast_ref(infos[idx].sub);
      let_node->u.let_.in_ = acc;
      acc = let_node;
    }
  }
  free(infos);
  return acc;
}

/* --- Combined Template Deserializer / Quote Builder --- */

typedef struct {
  stag_rt_t *rt;
  bin_reader_t r;
  bool is_build;
  void *const *splices;
  uint64_t num_splices;
  int64_t level;
  ident_rename_map_t persist_renames;
} parse_ctx_t;

static void maybe_rename_persistent_var_ref(parse_ctx_t *ctx,
                                            stag_var_ref_t *vr) {
  if (ctx->is_build &&
      vr->tag == STAG_VAR_PERSISTENT_LOCAL &&
      (int64_t)vr->u.ident.level <= ctx->level) {
    const stag_ident_t *existing =
        ident_rename_map_find(&ctx->persist_renames, &vr->u.ident);
    stag_ident_t renamed;
    if (existing != NULL) {
      renamed = ident_clone(existing);
    } else {
      renamed = rt_fresh_ident(ctx->rt,
                               vr->u.ident.name,
                               vr->u.ident.level);
      ident_rename_map_set(&ctx->persist_renames,
                           &vr->u.ident,
                           &renamed);
    }
    ident_free(&vr->u.ident);
    vr->u.ident = renamed;
  }
}

static stag_pat_t *parse_pat(parse_ctx_t *ctx, const char *where) {
  bin_reader_t *r = &ctx->r;
  uint8_t tag = bin_u8(r, where);
  stag_pat_t *p = (stag_pat_t *)xcalloc(1U, sizeof(stag_pat_t));
  p->ty = bin_ty_ref(r, where);
  switch (tag) {
    case STAG_PAT_ANY:
      p->tag = STAG_PAT_ANY;
      break;
    case STAG_PAT_VAR:
      p->tag = STAG_PAT_VAR;
      p->u.var = bin_ident(r, where);
      break;
    case STAG_PAT_LIT:
      p->tag = STAG_PAT_LIT;
      p->u.lit = bin_lit(r, where);
      break;
    case STAG_PAT_TUPLE:
    case STAG_PAT_ERROR: {
      p->tag = (stag_pat_tag_t)tag;
      uint32_t count = bin_count(r, where);
      p->u.list.count = count;
      if (count > 0U) {
        p->u.list.items = (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.list.items[i] = parse_pat(ctx, where);
        }
      }
      break;
    }
    case STAG_PAT_ARRAY: {
      p->tag = STAG_PAT_ARRAY;
      p->u.array.open_ = (bin_u8(r, where) != 0U);
      uint32_t count = bin_count(r, where);
      p->u.array.count = count;
      if (count > 0U) {
        p->u.array.items = (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.array.items[i] = parse_pat(ctx, where);
        }
      }
      break;
    }
    case STAG_PAT_DEREF:
      p->tag = STAG_PAT_DEREF;
      p->u.deref = parse_pat(ctx, where);
      break;
    case STAG_PAT_CONSTRUCT: {
      p->tag = STAG_PAT_CONSTRUCT;
      p->u.construct.ctor_ref = bin_static_ptr(r, where);
      uint32_t count = bin_count(r, where);
      p->u.construct.count = count;
      if (count > 0U) {
        p->u.construct.args = (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.construct.args[i] = parse_pat(ctx, where);
        }
      }
      break;
    }
    case STAG_PAT_RECORD: {
      p->tag = STAG_PAT_RECORD;
      uint32_t count = bin_count(r, where);
      p->u.record.count = count;
      if (count > 0U) {
        p->u.record.field_refs = (void **)xcalloc(count, sizeof(void *));
        p->u.record.pats = (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.record.field_refs[i] = bin_static_ptr(r, where);
          p->u.record.pats[i] = parse_pat(ctx, where);
        }
      }
      break;
    }
    case STAG_PAT_POLY_VARIANT: {
      p->tag = STAG_PAT_POLY_VARIANT;
      p->u.poly_variant.tag = bin_str(r, where);
      uint8_t has_arg = bin_u8(r, where);
      if (has_arg != 0U) {
        p->u.poly_variant.arg = parse_pat(ctx, where);
      }
      break;
    }
    case STAG_PAT_POLY_RECORD: {
      p->tag = STAG_PAT_POLY_RECORD;
      uint32_t count = bin_count(r, where);
      p->u.poly_record.count = count;
      if (count > 0U) {
        p->u.poly_record.labels = (stag_str_t *)xcalloc(count, sizeof(stag_str_t));
        p->u.poly_record.pats = (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.poly_record.labels[i] = bin_str(r, where);
          p->u.poly_record.pats[i] = parse_pat(ctx, where);
        }
      }
      uint8_t rtag = bin_u8(r, where);
      if (rtag == STAG_PAT_REST_CLOSED || rtag == STAG_PAT_REST_OPEN) {
        p->u.poly_record.rest_tag = (stag_pat_rest_tag_t)rtag;
      } else if (rtag == STAG_PAT_REST_BIND) {
        p->u.poly_record.rest_tag = STAG_PAT_REST_BIND;
        p->u.poly_record.rest_ident = bin_ident(r, where);
      } else {
        stag_rt_fatal("%s: invalid pat_rest tag %u", where, (unsigned)rtag);
      }
      break;
    }
    case STAG_PAT_OR:
      p->tag = STAG_PAT_OR;
      p->u.or_.left = parse_pat(ctx, where);
      p->u.or_.right = parse_pat(ctx, where);
      break;
    case STAG_PAT_DYNAMIC_EXCEPTION: {
      p->tag = STAG_PAT_DYNAMIC_EXCEPTION;
      uint8_t tkind = bin_u8(r, where);
      if (tkind == STAG_EXN_TAG_LOCAL) {
        p->u.dyn_exn.tag_kind = STAG_EXN_TAG_LOCAL;
        p->u.dyn_exn.var = bin_var_ref(r, where);
        maybe_rename_persistent_var_ref(ctx, &p->u.dyn_exn.var);
      } else if (tkind == STAG_EXN_TAG_PACKAGE_SLOT) {
        p->u.dyn_exn.tag_kind = STAG_EXN_TAG_PACKAGE_SLOT;
        p->u.dyn_exn.var = bin_var_ref(r, where);
        maybe_rename_persistent_var_ref(ctx, &p->u.dyn_exn.var);
        p->u.dyn_exn.index = bin_u32(r, where);
        p->u.dyn_exn.slot_kinds = bin_pkg_slots(r, where);
      } else {
        stag_rt_fatal("%s: invalid exn_tag_ref tag %u", where, (unsigned)tkind);
      }
      uint32_t ty_count = bin_count(r, where);
      p->u.dyn_exn.arg_ty_count = ty_count;
      if (ty_count > 0U) {
        p->u.dyn_exn.arg_tys =
            (stag_ty_ref_t *)xcalloc(ty_count, sizeof(stag_ty_ref_t));
        for (uint32_t i = 0; i < ty_count; i++) {
          p->u.dyn_exn.arg_tys[i] = bin_ty_ref(r, where);
        }
      }
      uint32_t mod_count = bin_count(r, where);
      p->u.dyn_exn.modality_count = mod_count;
      if (mod_count > 0U) {
        p->u.dyn_exn.modalities = (stag_member_modality_t *)xcalloc(
            mod_count, sizeof(stag_member_modality_t));
        for (uint32_t i = 0; i < mod_count; i++) {
          uint8_t mtag = bin_u8(r, where);
          p->u.dyn_exn.modalities[i].tag = mtag;
          if (mtag == STAG_MEMBER_MODALITY_ID) {
          } else if (mtag == STAG_MEMBER_MODALITY_MEET) {
            for (int k = 0; k < STAG_MODE_AXES; k++) {
              p->u.dyn_exn.modalities[i].mode[k] = bin_u8(r, where);
            }
          } else if (mtag == STAG_MEMBER_MODALITY_PARAM) {
            p->u.dyn_exn.modalities[i].param = bin_u32(r, where);
          } else {
            stag_rt_fatal("%s: invalid member modality tag %u", where,
                          (unsigned)mtag);
          }
        }
      }
      uint32_t count = bin_count(r, where);
      p->u.dyn_exn.count = count;
      if (count > 0U) {
        p->u.dyn_exn.args =
            (stag_pat_t **)xcalloc(count, sizeof(stag_pat_t *));
        for (uint32_t i = 0; i < count; i++) {
          p->u.dyn_exn.args[i] = parse_pat(ctx, where);
        }
      }
      break;
    }
    default:
      stag_rt_fatal("%s: invalid pat tag %u", where, (unsigned)tag);
  }
  return p;
}

static stag_ast_t *parse_expr(parse_ctx_t *ctx, int64_t depth);

static stag_subs_t parse_subs(parse_ctx_t *ctx, int64_t depth, const char *where) {
  stag_subs_t subs;
  memset(&subs, 0, sizeof(subs));
  uint8_t kind = bin_u8(&ctx->r, where);
  if (kind == STAG_SUBS_EXPLICIT) {
    subs.tag = STAG_SUBS_EXPLICIT;
    uint32_t count = bin_count(&ctx->r, where);
    subs.u.expl.count = count;
    if (count > 0U) {
      subs.u.expl.names = (stag_str_t *)xcalloc(count, sizeof(stag_str_t));
      subs.u.expl.exprs = (stag_ast_t **)xcalloc(count, sizeof(stag_ast_t *));
      for (uint32_t i = 0; i < count; i++) {
        subs.u.expl.names[i] = bin_str(&ctx->r, where);
        subs.u.expl.exprs[i] = parse_expr(ctx, depth);
      }
    }
  } else if (kind == STAG_SUBS_IMPLICIT) {
    subs.tag = STAG_SUBS_IMPLICIT;
    uint32_t count = bin_count(&ctx->r, where);
    subs.u.impl.count = count;
    if (count > 0U) {
      subs.u.impl.entries =
          (stag_implicit_entry_t *)xcalloc(count, sizeof(stag_implicit_entry_t));
      for (uint32_t i = 0; i < count; i++) {
        stag_implicit_entry_t *e = &subs.u.impl.entries[i];
        e->key = bin_str(&ctx->r, where);
        uint8_t ptag = bin_u8(&ctx->r, where);
        if (ptag == STAG_PROVIDER_LOCAL) {
          e->provider = STAG_PROVIDER_LOCAL;
          e->ident = bin_ident(&ctx->r, where);
        } else if (ptag == STAG_PROVIDER_TOPLEVEL) {
          e->provider = STAG_PROVIDER_TOPLEVEL;
          e->ref_ptr = bin_static_ptr(&ctx->r, where);
        } else if (ptag == STAG_PROVIDER_OUTSIDE_QUOTE) {
          e->provider = STAG_PROVIDER_OUTSIDE_QUOTE;
        } else if (ptag == STAG_PROVIDER_SEALED) {
          e->provider = STAG_PROVIDER_SEALED;
        } else {
          stag_rt_fatal("%s: invalid implicit provider tag %u", where,
                        (unsigned)ptag);
        }
      }
    }
  } else {
    stag_rt_fatal("%s: invalid subs kind %u", where, (unsigned)kind);
  }
  return subs;
}

static stag_ast_t *parse_expr(parse_ctx_t *ctx, int64_t depth) {
  const char *where = ctx->is_build ? "stag_rt_quote_build"
                                    : "stag_rt_quote_deserialize";
  uint8_t tag = bin_u8(&ctx->r, where);
  stag_ty_ref_t ty = bin_ty_ref(&ctx->r, where);

  if (tag == STAG_EXPR_SPLICE) {
    uint8_t has_code = bin_u8(&ctx->r, where);
    if (has_code == 0U) {
      if (!ctx->is_build || depth != 1) {
        stag_rt_fatal("%s: depth-1 splice placeholder at invalid depth %" PRId64,
                      where, depth);
      }
      uint32_t splice_idx = bin_u32(&ctx->r, where);
      uint32_t splice_ty_id = bin_u32(&ctx->r, where);
      if ((uint64_t)splice_idx >= ctx->num_splices || ctx->splices == NULL) {
        stag_rt_fatal("%s: splice index %" PRIu32 " out of range (%" PRIu64 ")",
                      where, splice_idx, ctx->num_splices);
      }
      const stag_code_t *code =
          unwrap_code_handle(ctx->splices[splice_idx], where);
      stag_subs_t subs = parse_subs(ctx, depth, where);
      stag_ast_t *result =
          splice_code_ast(ctx->rt, code, &subs, ctx->level + 1, splice_ty_id,
                          &ty);
      subs_free(&subs);
      ty_ref_free(&ty);
      return result;
    } else if (has_code == 1U) {
      if (ctx->is_build && depth == 1) {
        stag_rt_fatal("%s: unexpected inline splice code at depth 1", where);
      }
      stag_ast_t *node = stag_ast_alloc(STAG_EXPR_SPLICE);
      node->ty = ty;
      node->u.splice.code = parse_expr(ctx, ctx->is_build ? (depth - 1) : 0);
      node->u.splice.subs = parse_subs(ctx, depth, where);
      return node;
    } else {
      stag_rt_fatal("%s: invalid splice has_code %u", where, (unsigned)has_code);
    }
  }

  stag_ast_t *node = stag_ast_alloc((stag_expr_tag_t)tag);
  node->ty = ty;
  switch (tag) {
    case STAG_EXPR_LIT:
      node->u.lit = bin_lit(&ctx->r, where);
      break;
    case STAG_EXPR_VAR:
      node->u.var = bin_var_ref(&ctx->r, where);
      maybe_rename_persistent_var_ref(ctx, &node->u.var);
      break;
    case STAG_EXPR_APP:
    case STAG_EXPR_SEQ:
    case STAG_EXPR_INDEX:
    case STAG_EXPR_STORE:
    case STAG_EXPR_AT_OFFSET:
    case STAG_EXPR_YIELD_FROM:
      node->u.bin.a = parse_expr(ctx, depth);
      node->u.bin.b = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_COROUTINE: {
      node->u.coroutine.literal_id = bin_i64(&ctx->r, where);
      node->u.coroutine.literal_loc = bin_code_loc(&ctx->r, where);
      node->u.coroutine.arg = parse_pat(ctx, where);
      node->u.coroutine.arg_annot = bin_annot(&ctx->r, where);
      uint8_t has_ret = bin_u8(&ctx->r, where);
      if (has_ret > 1U) {
        stag_rt_fatal("%s: invalid coroutine has_ret %u", where,
                      (unsigned)has_ret);
      }
      node->u.coroutine.ret_ty_ptr =
          has_ret == 1U ? bin_static_ptr(&ctx->r, where) : NULL;
      uint8_t unboxed = bin_u8(&ctx->r, where);
      if (unboxed > 1U) {
        stag_rt_fatal("%s: invalid coroutine unboxed_closure %u", where,
                      (unsigned)unboxed);
      }
      node->u.coroutine.unboxed_closure = unboxed == 1U;
      node->u.coroutine.body = parse_expr(ctx, depth);
      break;
    }
    case STAG_EXPR_INDEX_SET:
      node->u.tern.a = parse_expr(ctx, depth);
      node->u.tern.b = parse_expr(ctx, depth);
      node->u.tern.c = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_DEREF:
    case STAG_EXPR_ADDR:
    case STAG_EXPR_YIELD:
      node->u.unary = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_QUOTE:
      node->u.viewpoint.vp_id = bin_u32(&ctx->r, where);
      node->u.viewpoint.body = parse_expr(ctx, ctx->is_build ? (depth + 1) : 0);
      break;
    case STAG_EXPR_VIEWPOINT:
      node->u.viewpoint.vp_id = bin_u32(&ctx->r, where);
      node->u.viewpoint.ty_id = bin_u32(&ctx->r, where);
      node->u.viewpoint.body = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_LET: {
      node->u.let_.ident = bin_ident(&ctx->r, where);
      uint32_t na = bin_count(&ctx->r, where);
      node->u.let_.num_args = na;
      if (na > 0U) {
        node->u.let_.args = (stag_ident_t *)xcalloc(na, sizeof(stag_ident_t));
        for (uint32_t i = 0; i < na; i++) {
          node->u.let_.args[i] = bin_ident(&ctx->r, where);
        }
      }
      uint32_t nann = bin_count(&ctx->r, where);
      node->u.let_.num_annots = nann;
      if (nann > 0U) {
        node->u.let_.annots =
            (stag_arg_annot_t *)xcalloc(nann, sizeof(stag_arg_annot_t));
        for (uint32_t i = 0; i < nann; i++) {
          node->u.let_.annots[i].ident = bin_ident(&ctx->r, where);
          node->u.let_.annots[i].annot = bin_annot(&ctx->r, where);
        }
      }
      node->u.let_.result_annot = bin_annot(&ctx->r, where);
      node->u.let_.body = parse_expr(ctx, depth);
      node->u.let_.in_ = parse_expr(ctx, depth);
      break;
    }
    case STAG_EXPR_LET_MUT:
      node->u.let_mut.ident = bin_ident(&ctx->r, where);
      node->u.let_mut.annot = bin_annot(&ctx->r, where);
      node->u.let_mut.body = parse_expr(ctx, depth);
      node->u.let_mut.in_ = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_ASSIGN:
      node->u.assign.target = bin_var_ref(&ctx->r, where);
      node->u.assign.value = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_FUN: {
      uint32_t na = bin_count(&ctx->r, where);
      if (na == 0U) {
        stag_rt_fatal("%s: Fun with 0 args", where);
      }
      node->u.fun_.num_args = na;
      node->u.fun_.args = (stag_ident_t *)xcalloc(na, sizeof(stag_ident_t));
      for (uint32_t i = 0; i < na; i++) {
        node->u.fun_.args[i] = bin_ident(&ctx->r, where);
      }
      uint32_t nann = bin_count(&ctx->r, where);
      node->u.fun_.num_annots = nann;
      if (nann > 0U) {
        node->u.fun_.annots =
            (stag_arg_annot_t *)xcalloc(nann, sizeof(stag_arg_annot_t));
        for (uint32_t i = 0; i < nann; i++) {
          node->u.fun_.annots[i].ident = bin_ident(&ctx->r, where);
          node->u.fun_.annots[i].annot = bin_annot(&ctx->r, where);
        }
      }
      node->u.fun_.body = parse_expr(ctx, depth);
      break;
    }
    case STAG_EXPR_ANNOTATED:
      node->u.annotated.inner = parse_expr(ctx, depth);
      node->u.annotated.annot = bin_annot(&ctx->r, where);
      break;
    case STAG_EXPR_MARKED: {
      uint8_t m = bin_u8(&ctx->r, where);
      if (m > STAG_MARKER_NONTAIL) {
        stag_rt_fatal("%s: invalid marker tag %u", where, (unsigned)m);
      }
      node->u.marked.marker = (stag_marker_tag_t)m;
      node->u.marked.inner = parse_expr(ctx, depth);
      break;
    }
    case STAG_EXPR_TUPLE:
    case STAG_EXPR_ARRAY:
    case STAG_EXPR_ERROR: {
      uint32_t n = bin_count(&ctx->r, where);
      node->u.list.count = n;
      if (n > 0U) {
        node->u.list.items = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.list.items[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_CONSTRUCT: {
      node->u.construct.ctor_ref = bin_static_ptr(&ctx->r, where);
      uint32_t n = bin_count(&ctx->r, where);
      node->u.construct.count = n;
      if (n > 0U) {
        node->u.construct.args = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.construct.args[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_RECORD: {
      uint32_t n = bin_count(&ctx->r, where);
      node->u.record.count = n;
      if (n > 0U) {
        node->u.record.field_refs = (void **)xcalloc(n, sizeof(void *));
        node->u.record.exprs = (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.record.field_refs[i] = bin_static_ptr(&ctx->r, where);
          node->u.record.exprs[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_FIELD:
      node->u.field.inner = parse_expr(ctx, depth);
      node->u.field.field_ref = bin_static_ptr(&ctx->r, where);
      break;
    case STAG_EXPR_RECORD_UPDATE: {
      node->u.record_update.inner = parse_expr(ctx, depth);
      uint32_t n = bin_count(&ctx->r, where);
      node->u.record_update.count = n;
      if (n > 0U) {
        node->u.record_update.field_refs = (void **)xcalloc(n, sizeof(void *));
        node->u.record_update.exprs =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.record_update.field_refs[i] = bin_static_ptr(&ctx->r, where);
          node->u.record_update.exprs[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_MATCH: {
      node->u.match_.scrutinee = parse_expr(ctx, depth);
      uint32_t nc = bin_count(&ctx->r, where);
      node->u.match_.num_cases = nc;
      if (nc > 0U) {
        node->u.match_.cases =
            (stag_match_case_t *)xcalloc(nc, sizeof(stag_match_case_t));
        for (uint32_t i = 0; i < nc; i++) {
          node->u.match_.cases[i].pat = parse_pat(ctx, where);
          node->u.match_.cases[i].body = parse_expr(ctx, depth);
        }
      }
      uint32_t ne = bin_count(&ctx->r, where);
      node->u.match_.num_exn_cases = ne;
      if (ne > 0U) {
        node->u.match_.exn_cases =
            (stag_match_case_t *)xcalloc(ne, sizeof(stag_match_case_t));
        for (uint32_t i = 0; i < ne; i++) {
          node->u.match_.exn_cases[i].pat = parse_pat(ctx, where);
          node->u.match_.exn_cases[i].body = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_POLY_RECORD: {
      uint32_t n = bin_count(&ctx->r, where);
      node->u.poly_record.count = n;
      if (n > 0U) {
        node->u.poly_record.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        node->u.poly_record.exprs =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.poly_record.labels[i] = bin_str(&ctx->r, where);
          node->u.poly_record.exprs[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_POLY_FIELD:
    case STAG_EXPR_POLY_RESTRICT:
      node->u.poly_label.inner = parse_expr(ctx, depth);
      node->u.poly_label.label = bin_str(&ctx->r, where);
      break;
    case STAG_EXPR_POLY_EXTEND: {
      uint32_t n = bin_count(&ctx->r, where);
      node->u.poly_extend.count = n;
      if (n > 0U) {
        node->u.poly_extend.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        node->u.poly_extend.exprs =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.poly_extend.labels[i] = bin_str(&ctx->r, where);
          node->u.poly_extend.exprs[i] = parse_expr(ctx, depth);
        }
      }
      node->u.poly_extend.base = parse_expr(ctx, depth);
      break;
    }
    case STAG_EXPR_POLY_UPDATE: {
      node->u.poly_update.inner = parse_expr(ctx, depth);
      uint32_t n = bin_count(&ctx->r, where);
      node->u.poly_update.count = n;
      if (n > 0U) {
        node->u.poly_update.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
        node->u.poly_update.exprs =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.poly_update.labels[i] = bin_str(&ctx->r, where);
          node->u.poly_update.exprs[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    case STAG_EXPR_POLY_VARIANT: {
      node->u.poly_variant.tag = bin_str(&ctx->r, where);
      uint8_t has_arg = bin_u8(&ctx->r, where);
      if (has_arg != 0U) {
        node->u.poly_variant.arg = parse_expr(ctx, depth);
      }
      break;
    }
    case STAG_EXPR_OFFSET: {
      uint32_t n = bin_count(&ctx->r, where);
      if (n == 0U) {
        stag_rt_fatal("%s: empty offset", where);
      }
      node->u.offset.count = n;
      node->u.offset.kinds = (uint8_t *)xcalloc(n, sizeof(uint8_t));
      node->u.offset.field_refs = (void **)xcalloc(n, sizeof(void *));
      node->u.offset.labels = (stag_str_t *)xcalloc(n, sizeof(stag_str_t));
      for (uint32_t i = 0; i < n; i++) {
        uint8_t kind = bin_u8(&ctx->r, where);
        node->u.offset.kinds[i] = kind;
        switch (kind) {
          case STAG_OFFSET_STEP_FIELD:
            node->u.offset.field_refs[i] = bin_static_ptr(&ctx->r, where);
            break;
          case STAG_OFFSET_STEP_POLY_FIELD:
            node->u.offset.labels[i] = bin_str(&ctx->r, where);
            break;
          default:
            stag_rt_fatal("%s: invalid offset step kind %u", where,
                          (unsigned)kind);
        }
      }
      break;
    }
    case STAG_EXPR_EXPECT:
    case STAG_EXPR_EXTERNAL:
      node->u.str = bin_str(&ctx->r, where);
      break;
    case STAG_EXPR_TYPE:
      node->u.type_expr_ptr = bin_static_ptr(&ctx->r, where);
      break;
    case STAG_EXPR_PACK: {
      uint32_t n = bin_count(&ctx->r, where);
      node->u.pack.count = n;
      if (n > 0U) {
        node->u.pack.slots =
            (stag_pack_slot_t *)xcalloc(n, sizeof(stag_pack_slot_t));
        for (uint32_t i = 0; i < n; i++) {
          uint8_t stag = bin_u8(&ctx->r, where);
          stag_pack_slot_t *s = &node->u.pack.slots[i];
          s->tag = (stag_pack_slot_tag_t)stag;
          switch (stag) {
            case STAG_PACK_SLOT_VAL:
              s->u.val = parse_expr(ctx, depth);
              break;
            case STAG_PACK_SLOT_MUT_LOCAL:
              s->u.mut_local = bin_ident(&ctx->r, where);
              break;
            case STAG_PACK_SLOT_MUT_TOPLEVEL:
            case STAG_PACK_SLOT_EXN_STATIC:
              s->u.ref_ptr = bin_static_ptr(&ctx->r, where);
              break;
            case STAG_PACK_SLOT_EXN_LOCAL:
              s->u.exn_local = bin_var_ref(&ctx->r, where);
              maybe_rename_persistent_var_ref(ctx, &s->u.exn_local);
              break;
            case STAG_PACK_SLOT_MUT_PACKAGE_SLOT:
              s->u.pkg_slot.pkg = parse_expr(ctx, depth);
              s->u.pkg_slot.index = bin_u32(&ctx->r, where);
              s->u.pkg_slot.slot_kinds = bin_pkg_slots(&ctx->r, where);
              s->u.pkg_slot.content_ty = bin_ty_ref(&ctx->r, where);
              break;
            case STAG_PACK_SLOT_EXN_PACKAGE_SLOT:
              s->u.pkg_slot.pkg = parse_expr(ctx, depth);
              s->u.pkg_slot.index = bin_u32(&ctx->r, where);
              s->u.pkg_slot.slot_kinds = bin_pkg_slots(&ctx->r, where);
              break;
            default:
              stag_rt_fatal("%s: invalid pack_slot tag %u", where,
                            (unsigned)stag);
          }
        }
      }
      node->u.pack.slot_kinds = bin_pkg_slots(&ctx->r, where);
      break;
    }
    case STAG_EXPR_PACKAGE_GET:
      node->u.pkg_op.pkg = parse_expr(ctx, depth);
      node->u.pkg_op.index = bin_u32(&ctx->r, where);
      node->u.pkg_op.slot_kinds = bin_pkg_slots(&ctx->r, where);
      break;
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT:
      node->u.pkg_op.pkg = parse_expr(ctx, depth);
      node->u.pkg_op.index = bin_u32(&ctx->r, where);
      node->u.pkg_op.slot_kinds = bin_pkg_slots(&ctx->r, where);
      node->u.pkg_op.content_ty = bin_ty_ref(&ctx->r, where);
      break;
    case STAG_EXPR_PACKAGE_SET_MUT:
      node->u.pkg_op.pkg = parse_expr(ctx, depth);
      node->u.pkg_op.index = bin_u32(&ctx->r, where);
      node->u.pkg_op.slot_kinds = bin_pkg_slots(&ctx->r, where);
      node->u.pkg_op.content_ty = bin_ty_ref(&ctx->r, where);
      node->u.pkg_op.value = parse_expr(ctx, depth);
      break;
    case STAG_EXPR_FRESH_EXN:
      node->u.fresh_exn_ref = bin_static_ptr(&ctx->r, where);
      break;
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT: {
      uint8_t skind = bin_u8(&ctx->r, where);
      if (skind == STAG_EXN_SRC_STATIC) {
        node->u.dyn_exn_ctor.src_kind = STAG_EXN_SRC_STATIC;
        node->u.dyn_exn_ctor.static_ref = bin_static_ptr(&ctx->r, where);
      } else if (skind == STAG_EXN_SRC_LOCAL) {
        node->u.dyn_exn_ctor.src_kind = STAG_EXN_SRC_LOCAL;
        node->u.dyn_exn_ctor.local_var = bin_var_ref(&ctx->r, where);
        maybe_rename_persistent_var_ref(ctx, &node->u.dyn_exn_ctor.local_var);
      } else if (skind == STAG_EXN_SRC_PACKAGE_SLOT) {
        node->u.dyn_exn_ctor.src_kind = STAG_EXN_SRC_PACKAGE_SLOT;
        node->u.dyn_exn_ctor.pkg = parse_expr(ctx, depth);
        node->u.dyn_exn_ctor.index = bin_u32(&ctx->r, where);
        node->u.dyn_exn_ctor.slot_kinds = bin_pkg_slots(&ctx->r, where);
      } else {
        stag_rt_fatal("%s: invalid exn_source tag %u", where, (unsigned)skind);
      }
      uint32_t mod_count = bin_count(&ctx->r, where);
      node->u.dyn_exn_ctor.modality_count = mod_count;
      if (mod_count > 0U) {
        node->u.dyn_exn_ctor.modalities = (stag_member_modality_t *)xcalloc(
            mod_count, sizeof(stag_member_modality_t));
        for (uint32_t i = 0; i < mod_count; i++) {
          uint8_t mtag = bin_u8(&ctx->r, where);
          node->u.dyn_exn_ctor.modalities[i].tag = mtag;
          if (mtag == STAG_MEMBER_MODALITY_ID) {
          } else if (mtag == STAG_MEMBER_MODALITY_MEET) {
            for (int k = 0; k < STAG_MODE_AXES; k++) {
              node->u.dyn_exn_ctor.modalities[i].mode[k] =
                  bin_u8(&ctx->r, where);
            }
          } else if (mtag == STAG_MEMBER_MODALITY_PARAM) {
            node->u.dyn_exn_ctor.modalities[i].param = bin_u32(&ctx->r, where);
          } else {
            stag_rt_fatal("%s: invalid member modality tag %u", where,
                          (unsigned)mtag);
          }
        }
      }
      uint32_t n = bin_count(&ctx->r, where);
      node->u.dyn_exn_ctor.num_args = n;
      if (n > 0U) {
        node->u.dyn_exn_ctor.args =
            (stag_ast_t **)xcalloc(n, sizeof(stag_ast_t *));
        for (uint32_t i = 0; i < n; i++) {
          node->u.dyn_exn_ctor.args[i] = parse_expr(ctx, depth);
        }
      }
      break;
    }
    default:
      stag_rt_fatal("%s: invalid expr tag %u", where, (unsigned)tag);
  }
  return node;
}

/* The header of code (see stag_code_wire.h) and its capture table, then the
 * viewpoint it was built in and its location. With [capture_srcs], each capture
 * is boxed from its mixed-layout source; without, the table must be empty. */
static void parse_code_prefix(parse_ctx_t *ctx, const void *static_ptrs,
                              void *const *capture_srcs,
                              uint64_t num_captures, const char *where,
                              uint32_t *vp_id, code_loc_t **loc) {
  bin_reader_t *r = &ctx->r;
  ctx->r.static_ptrs = (void *const *)static_ptrs;
  ctx->r.num_static_ptrs =
      static_ptrs == NULL
          ? 0U
          : (size_t)stag_block_size_words(static_ptrs,
                                          stag_header_load(static_ptrs));
  bin_need(r, STAG_CODE_WIRE_MAGIC_LEN, where);
  if (memcmp(r->data, STAG_CODE_WIRE_MAGIC, STAG_CODE_WIRE_MAGIC_LEN) != 0) {
    stag_rt_fatal("%s: not code (bad magic)", where);
  }
  r->pos = STAG_CODE_WIRE_MAGIC_LEN;
  uint32_t version_and_flags = bin_u32(r, where);
  if ((version_and_flags & 0xFFFFU) != STAG_CODE_WIRE_VERSION ||
      (version_and_flags >> 16) != 0U) {
    stag_rt_fatal("%s: code of version %u (flags %u), expected %u", where,
                  version_and_flags & 0xFFFFU, version_and_flags >> 16,
                  STAG_CODE_WIRE_VERSION);
  }
  uint32_t num_instances = bin_count(r, where);
  r->num_instances = num_instances;
  r->instances = (stag_tys_t **)xcalloc(
      num_instances == 0U ? 1U : (size_t)num_instances, sizeof(stag_tys_t *));
  for (uint32_t i = 0; i < num_instances; i++) {
    size_t start = r->pos;
    uint32_t len = bin_u32(r, where);
    bin_need(r, (size_t)len, where);
    if (len < 4U) {
      stag_rt_fatal("%s: a type table of %" PRIu32 " bytes", where, len);
    }
    uint32_t num_entries = bin_u32(r, where);
    r->pos = start + 4U + (size_t)len;
    stag_tys_t *tys = (stag_tys_t *)xmalloc(sizeof(stag_tys_t));
    tys->refcount = 1ULL;
    tys->num_entries = num_entries;
    tys->len = 4U + (size_t)len;
    tys->bytes = (uint8_t *)xmalloc(tys->len);
    memcpy(tys->bytes, r->data + start, tys->len);
    r->instances[i] = tys;
  }
  uint32_t count = bin_count(r, where);
  if ((uint64_t)count != num_captures) {
    stag_rt_fatal("%s: code of %" PRIu32 " captures given %" PRIu64, where,
                  count, num_captures);
  }
  if (count > 0U && capture_srcs == NULL) {
    stag_rt_fatal("%s: code of %" PRIu32 " captures given NULL capture_srcs",
                  where, count);
  }
  r->num_captures = count;
  r->captures = (stag_capture_t **)xcalloc(
      (size_t)count == 0U ? 1U : (size_t)count, sizeof(stag_capture_t *));
  for (uint32_t i = 0; i < count; i++) {
    uint8_t kind_raw = bin_u8(r, where);
    if (kind_raw != (uint8_t)STAG_CAPTURE_PLAIN &&
        kind_raw != (uint8_t)STAG_CAPTURE_POLY) {
      stag_rt_fatal("%s: invalid capture kind %u", where, (unsigned)kind_raw);
    }
    stag_capture_kind_tag_t kind = (stag_capture_kind_tag_t)kind_raw;
    stag_str_t name = bin_str(r, where);
    int32_t level = bin_i32(r, where);
    stag_capture_t *cap = (stag_capture_t *)xcalloc(1U, sizeof(stag_capture_t));
    cap->refcount = 1ULL;
    cap->kind = kind;
    cap->ident = rt_fresh_ident(ctx->rt, name, level);
    str_free(&name);
    if (kind == STAG_CAPTURE_PLAIN) {
      stag_ty_ref_t ty = bin_ty_ref(r, where);
      uint8_t binding[STAG_MODE_AXES];
      for (size_t a = 0; a < STAG_MODE_AXES; a++) {
        binding[a] = bin_u8(r, where);
      }
      uint32_t bytes = bin_u32(r, where);
      uint32_t bitmap_words = bin_u32(r, where);
      if ((size_t)bitmap_words > (r->len - r->pos) / sizeof(uint64_t)) {
        stag_rt_fatal("%s: capture bitmap count %" PRIu32
                      " exceeds remaining %zu bytes",
                      where, bitmap_words, r->len - r->pos);
      }
      uint64_t *ptr_bitmap = NULL;
      if (bitmap_words > 0U) {
        ptr_bitmap = (uint64_t *)xcalloc(bitmap_words, sizeof(uint64_t));
        for (uint32_t j = 0U; j < bitmap_words; j++) {
          ptr_bitmap[j] = bin_u64(r, where);
        }
        if (ptr_bitmap[bitmap_words - 1U] == 0ULL) {
          stag_rt_fatal("%s: trailing zero capture bitmap word", where);
        }
      }
      cap->u.plain.ty = ty;
      memcpy(cap->u.plain.binding, binding, sizeof(binding));
      cap->u.plain.bytes = bytes;
      cap->u.plain.bitmap_words = bitmap_words;
      cap->u.plain.ptr_bitmap = ptr_bitmap;
      cap->slot = capture_slot_alloc(ctx->rt, &cap->pool);
      if (bytes > 0U && capture_srcs[i] == NULL) {
        stag_rt_fatal("%s: NULL source address for capture %" PRIu32
                      " (%" PRIu32 " bytes)",
                      where, i, bytes);
      }
      uint64_t hdr = quote_make_fixed_header(ctx->rt, bytes, ptr_bitmap,
                                             bitmap_words, where);
      void *box = stag_rt_gc_alloc(ctx->rt, hdr);
      if (bytes > 0U) {
        memcpy(box, capture_srcs[i], (size_t)bytes);
      }
      *cap->slot = box;
    } else {
      cap->u.poly.poly_id = bin_u32(r, where);
      uint32_t num_subs = bin_count(r, where);
      cap->u.poly.num_subs = num_subs;
      if (num_subs > 0U) {
        cap->u.poly.subs = (stag_capture_t **)xcalloc(
            (size_t)num_subs, sizeof(stag_capture_t *));
        for (uint32_t j = 0; j < num_subs; j++) {
          uint32_t sub = bin_u32(r, where);
          if (sub >= i) {
            stag_rt_fatal("%s: polymorphic capture %" PRIu32
                          " refers to %" PRIu32,
                          where, i, sub);
          }
          cap->u.poly.subs[j] = capture_ref(r->captures[sub]);
        }
      }
      if (capture_srcs != NULL && capture_srcs[i] != NULL) {
        cap->slot = capture_slot_alloc(ctx->rt, &cap->pool);
        *cap->slot = *(void *const *)capture_srcs[i];
      }
    }
    r->captures[i] = cap;
  }
  /* Viewpoint ids (here, of QUOTE and of VIEWPOINT) index the program's
   * viewpoint table, which only OCaml has (it grows as the JIT compiles code):
   * the C runtime only compares them with the ids of seal tables, so it can't
   * range-check them. The OCaml reader, which every run of code goes
   * through, rejects an id outside the table. */
  *vp_id = bin_u32(r, where);
  *loc = bin_code_loc(r, where);
}

static void parse_ctx_free_captures(parse_ctx_t *ctx) {
  for (uint32_t i = 0; i < ctx->r.num_instances; i++) {
    tys_unref(ctx->r.instances[i]);
  }
  free(ctx->r.instances);
  for (uint64_t i = 0; i < ctx->r.num_captures; i++) {
    capture_unref(ctx->r.captures[i]);
  }
  free(ctx->r.captures);
}

static void *quote_build_impl(stag_rt_t *rt,
                              const void *tmpl_bytes, uint64_t tmpl_len,
                              const void *static_ptrs,
                              void *const *splices, uint64_t num_splices,
                              int64_t level,
                              void *const *capture_srcs,
                              uint64_t num_captures) {
  stag_rt_require(rt, "stag_rt_quote_build");
  if (tmpl_bytes == NULL || tmpl_len == 0ULL) {
    stag_rt_fatal("stag_rt_quote_build: empty template");
  }
  parse_ctx_t ctx;
  memset(&ctx, 0, sizeof(ctx));
  ctx.rt = rt;
  ctx.r.data = (const uint8_t *)tmpl_bytes;
  ctx.r.len = (size_t)tmpl_len;
  ctx.r.pos = 0;
  ctx.r.is_template = true;
  ctx.is_build = true;
  ctx.splices = splices;
  ctx.num_splices = num_splices;
  ctx.level = level;
  uint32_t vp_id;
  code_loc_t *loc;
  parse_code_prefix(&ctx, static_ptrs, capture_srcs, num_captures,
                    "stag_rt_quote_build", &vp_id, &loc);
  ident_rename_map_init(&ctx.persist_renames);

  stag_ast_t *ast = parse_expr(&ctx, 1);
  if (ctx.r.pos != ctx.r.len) {
    stag_rt_fatal("stag_rt_quote_build: trailing bytes (%zu of %zu)",
                  ctx.r.pos, ctx.r.len);
  }
  ident_rename_map_free(&ctx.persist_renames);
  parse_ctx_free_captures(&ctx);
  return alloc_code_handle(rt, ast, vp_id, loc);
}

#ifndef STAG_QUOTE_STANDALONE
void *stag_rt_quote_build(stag_rt_t *rt,
                          const void *tmpl_bytes, uint64_t tmpl_len,
                          const void *static_ptrs,
                          void *const *splices, uint64_t num_splices,
                          int64_t level) {
  return quote_build_impl(rt, tmpl_bytes, tmpl_len, static_ptrs,
                          splices, num_splices, level, NULL, 0U);
}
#endif

void *stag_quote_build(const void *tmpl_bytes, uint64_t tmpl_len,
                       const void *static_ptrs,
                       void *const *splices, uint64_t num_splices,
                       int64_t level) {
  return quote_build_impl(stag_rt_require_default("stag_quote_build"),
                          tmpl_bytes, tmpl_len, static_ptrs,
                          splices, num_splices, level, NULL, 0U);
}

#ifndef STAG_QUOTE_STANDALONE
void *stag_rt_quote_build_captured(stag_rt_t *rt,
                                   const void *tmpl_bytes, uint64_t tmpl_len,
                                   const void *static_ptrs,
                                   void *const *splices, uint64_t num_splices,
                                   int64_t level,
                                   void *const *capture_srcs,
                                   uint64_t num_captures) {
  return quote_build_impl(rt, tmpl_bytes, tmpl_len, static_ptrs, splices,
                          num_splices, level, capture_srcs, num_captures);
}
#endif

void *stag_quote_build_captured(const void *tmpl_bytes, uint64_t tmpl_len,
                                const void *static_ptrs,
                                void *const *splices, uint64_t num_splices,
                                int64_t level,
                                void *const *capture_srcs,
                                uint64_t num_captures) {
  return quote_build_impl(
      stag_rt_require_default("stag_quote_build_captured"), tmpl_bytes,
      tmpl_len, static_ptrs, splices, num_splices, level, capture_srcs,
      num_captures);
}

static void *quote_deserialize_impl(stag_rt_t *rt,
                                    const void *tmpl_bytes, uint64_t tmpl_len,
                                    const void *static_ptrs) {
  stag_rt_require(rt, "stag_rt_quote_deserialize");
  if (tmpl_bytes == NULL || tmpl_len == 0ULL) {
    stag_rt_fatal("stag_rt_quote_deserialize: empty template");
  }
  parse_ctx_t ctx;
  memset(&ctx, 0, sizeof(ctx));
  ctx.rt = rt;
  ctx.r.data = (const uint8_t *)tmpl_bytes;
  ctx.r.len = (size_t)tmpl_len;
  ctx.r.pos = 0;
  ctx.is_build = false;
  uint32_t vp_id;
  code_loc_t *loc;
  parse_code_prefix(&ctx, static_ptrs, NULL, 0U, "stag_rt_quote_deserialize",
                    &vp_id, &loc);

  stag_ast_t *ast = parse_expr(&ctx, 0);
  if (ctx.r.pos != ctx.r.len) {
    stag_rt_fatal("stag_rt_quote_deserialize: trailing bytes (%zu of %zu)",
                  ctx.r.pos, ctx.r.len);
  }
  parse_ctx_free_captures(&ctx);
  return alloc_code_handle(rt, ast, vp_id, loc);
}

#ifndef STAG_QUOTE_STANDALONE
void *stag_rt_quote_deserialize(stag_rt_t *rt,
                                const void *tmpl_bytes, uint64_t tmpl_len,
                                const void *static_ptrs) {
  return quote_deserialize_impl(rt, tmpl_bytes, tmpl_len, static_ptrs);
}
#endif

void *stag_quote_deserialize(const void *tmpl_bytes, uint64_t tmpl_len,
                             const void *static_ptrs) {
  return quote_deserialize_impl(
      stag_rt_require_default("stag_quote_deserialize"),
      tmpl_bytes, tmpl_len, static_ptrs);
}

/* =========================================================================
 * Pure C Lift Node Tree (built during Erase, zero GC allocations)
 * ========================================================================= */

typedef enum {
  LIFT_NODE_UNIT = 0,
  LIFT_NODE_INT,
  LIFT_NODE_BOOL,
  LIFT_NODE_CHAR,
  LIFT_NODE_STRING,
  LIFT_NODE_RAW_PTR,
  LIFT_NODE_STATIC_COPY,
  LIFT_NODE_BOX,
  LIFT_NODE_PTR,
  LIFT_NODE_PRODUCT,
  LIFT_NODE_VARIANT,
  LIFT_NODE_SEALED_EXPR
} lift_node_kind_t;

typedef struct lift_node lift_node_t;

struct lift_node {
  lift_node_kind_t kind;
  union {
    int64_t i64;
    uint8_t u8;
    stag_str_t str;
    void *ptr;
    struct {
      stag_ast_t *ast;
      uint32_t vp_id;
      code_loc_t *loc;
    } sealed; /* a code value */
    lift_node_t *child;
    struct {
      lift_node_t **elems;
      uint32_t count;
    } prod;
    struct {
      uint32_t case_idx;
      lift_node_t **fields;
      uint32_t num_fields;
      bool var_annot_is_none;
    } var;
  } u;
};

static lift_node_t *lift_alloc(lift_node_kind_t kind) {
  lift_node_t *n = (lift_node_t *)xcalloc(1U, sizeof(lift_node_t));
  n->kind = kind;
  return n;
}

static void lift_node_free(lift_node_t *n) {
  if (n == NULL) {
    return;
  }
  switch (n->kind) {
    case LIFT_NODE_UNIT:
    case LIFT_NODE_INT:
    case LIFT_NODE_BOOL:
    case LIFT_NODE_CHAR:
    case LIFT_NODE_RAW_PTR:
    case LIFT_NODE_STATIC_COPY:
      break;
    case LIFT_NODE_STRING:
      str_free(&n->u.str);
      break;
    case LIFT_NODE_BOX:
    case LIFT_NODE_PTR:
      lift_node_free(n->u.child);
      break;
    case LIFT_NODE_PRODUCT:
      for (uint32_t i = 0; i < n->u.prod.count; i++) {
        lift_node_free(n->u.prod.elems[i]);
      }
      free(n->u.prod.elems);
      break;
    case LIFT_NODE_VARIANT:
      for (uint32_t i = 0; i < n->u.var.num_fields; i++) {
        lift_node_free(n->u.var.fields[i]);
      }
      free(n->u.var.fields);
      break;
    case LIFT_NODE_SEALED_EXPR:
      stag_ast_unref(n->u.sealed.ast);
      code_loc_unref(n->u.sealed.loc);
      break;
  }
  free(n);
}

/* Code [ast], built in viewpoint [vp_id], at [loc]. */
static lift_node_t *lift_sealed_expr(stag_ast_t *ast, uint32_t vp_id,
                                     code_loc_t *loc) {
  lift_node_t *n = lift_alloc(LIFT_NODE_SEALED_EXPR);
  ast->refcount++;
  n->u.sealed.ast = ast;
  n->u.sealed.vp_id = vp_id;
  n->u.sealed.loc = code_loc_ref(loc);
  return n;
}

static lift_node_t *lift_int(int64_t v) {
  lift_node_t *n = lift_alloc(LIFT_NODE_INT);
  n->u.i64 = v;
  return n;
}

static lift_node_t *lift_bool(bool b) {
  lift_node_t *n = lift_alloc(LIFT_NODE_BOOL);
  n->u.u8 = b ? 1U : 0U;
  return n;
}

static lift_node_t *lift_char(uint8_t c) {
  lift_node_t *n = lift_alloc(LIFT_NODE_CHAR);
  n->u.u8 = c;
  return n;
}

static lift_node_t *lift_str(stag_str_t s) {
  lift_node_t *n = lift_alloc(LIFT_NODE_STRING);
  n->u.str = str_clone(s);
  return n;
}

static lift_node_t *lift_raw_ptr(void *p) {
  lift_node_t *n = lift_alloc(LIFT_NODE_RAW_PTR);
  n->u.ptr = p;
  return n;
}

static lift_node_t *lift_static_copy(void *p) {
  lift_node_t *n = lift_alloc(LIFT_NODE_STATIC_COPY);
  n->u.ptr = p;
  return n;
}

static lift_node_t *lift_box(lift_node_t *child) {
  lift_node_t *n = lift_alloc(LIFT_NODE_BOX);
  n->u.child = child;
  return n;
}

static lift_node_t *lift_ptr(lift_node_t *child) {
  lift_node_t *n = lift_alloc(LIFT_NODE_PTR);
  n->u.child = child;
  return n;
}

static lift_node_t *lift_prod2(lift_node_t *a, lift_node_t *b) {
  lift_node_t *n = lift_alloc(LIFT_NODE_PRODUCT);
  n->u.prod.count = 2U;
  n->u.prod.elems = (lift_node_t **)xmalloc(2U * sizeof(lift_node_t *));
  n->u.prod.elems[0] = a;
  n->u.prod.elems[1] = b;
  return n;
}

static lift_node_t *lift_prod3(lift_node_t *a, lift_node_t *b, lift_node_t *c) {
  lift_node_t *n = lift_alloc(LIFT_NODE_PRODUCT);
  n->u.prod.count = 3U;
  n->u.prod.elems = (lift_node_t **)xmalloc(3U * sizeof(lift_node_t *));
  n->u.prod.elems[0] = a;
  n->u.prod.elems[1] = b;
  n->u.prod.elems[2] = c;
  return n;
}

static lift_node_t *lift_prod4(lift_node_t *a, lift_node_t *b,
                               lift_node_t *c, lift_node_t *d) {
  lift_node_t *n = lift_alloc(LIFT_NODE_PRODUCT);
  n->u.prod.count = 4U;
  n->u.prod.elems = (lift_node_t **)xmalloc(4U * sizeof(lift_node_t *));
  n->u.prod.elems[0] = a;
  n->u.prod.elems[1] = b;
  n->u.prod.elems[2] = c;
  n->u.prod.elems[3] = d;
  return n;
}

static lift_node_t *lift_prod6(lift_node_t *a, lift_node_t *b,
                               lift_node_t *c, lift_node_t *d,
                               lift_node_t *e, lift_node_t *f) {
  lift_node_t *n = lift_alloc(LIFT_NODE_PRODUCT);
  n->u.prod.count = 6U;
  n->u.prod.elems = (lift_node_t **)xmalloc(6U * sizeof(lift_node_t *));
  n->u.prod.elems[0] = a;
  n->u.prod.elems[1] = b;
  n->u.prod.elems[2] = c;
  n->u.prod.elems[3] = d;
  n->u.prod.elems[4] = e;
  n->u.prod.elems[5] = f;
  return n;
}

static lift_node_t *lift_var0(uint32_t case_idx) {
  lift_node_t *n = lift_alloc(LIFT_NODE_VARIANT);
  n->u.var.case_idx = case_idx;
  n->u.var.num_fields = 0U;
  return n;
}

static lift_node_t *lift_var1(uint32_t case_idx, lift_node_t *a) {
  lift_node_t *n = lift_alloc(LIFT_NODE_VARIANT);
  n->u.var.case_idx = case_idx;
  n->u.var.num_fields = 1U;
  n->u.var.fields = (lift_node_t **)xmalloc(sizeof(lift_node_t *));
  n->u.var.fields[0] = a;
  return n;
}

static lift_node_t *lift_var2(uint32_t case_idx, lift_node_t *a, lift_node_t *b) {
  lift_node_t *n = lift_alloc(LIFT_NODE_VARIANT);
  n->u.var.case_idx = case_idx;
  n->u.var.num_fields = 2U;
  n->u.var.fields = (lift_node_t **)xmalloc(2U * sizeof(lift_node_t *));
  n->u.var.fields[0] = a;
  n->u.var.fields[1] = b;
  return n;
}

static lift_node_t *lift_list_nil(void) {
  return lift_var0(STAG_LIFT_LIST_NIL);
}

static lift_node_t *lift_list_cons(lift_node_t *hd, lift_node_t *tl) {
  return lift_var1(STAG_LIFT_LIST_CONS, lift_box(lift_prod2(hd, tl)));
}

static lift_node_t *lift_list_from_array(lift_node_t **elems, uint32_t count) {
  lift_node_t *acc = lift_list_nil();
  for (uint32_t i = count; i > 0U; i--) {
    acc = lift_list_cons(elems[i - 1U], acc);
  }
  return acc;
}

static lift_node_t *lift_option_none(void) {
  return lift_var0(STAG_LIFT_OPTION_NONE);
}

static lift_node_t *lift_option_some(lift_node_t *v) {
  return lift_var1(STAG_LIFT_OPTION_SOME, v);
}

static lift_node_t *lift_path_name(stag_str_t name) {
  return lift_var1(STAG_LIFT_PATH_NAME, lift_str(name));
}

static lift_node_t *lift_path_ref(void *ref_ptr) {
  return lift_var1(STAG_LIFT_PATH_REF, lift_raw_ptr(ref_ptr));
}

static lift_node_t *lift_lit(const stag_lit_t *lit) {
  switch (lit->tag) {
    case STAG_LIT_INT:
      return lift_var1(STAG_LIFT_LIT_INT, lift_int(lit->u.i64));
    case STAG_LIT_BOOL:
      return lift_var1(STAG_LIFT_LIT_BOOL, lift_bool(lit->u.u8 != 0U));
    case STAG_LIT_STRING:
      return lift_var1(STAG_LIFT_LIT_STRING, lift_str(lit->u.str));
    case STAG_LIT_CHAR:
      return lift_var1(STAG_LIFT_LIT_CHAR, lift_char(lit->u.u8));
    case STAG_LIT_UNIT:
      return lift_var0(STAG_LIFT_LIT_UNIT);
  }
  stag_rt_fatal("lift_lit: invalid tag");
}

/* =========================================================================
 * Erase Engine (Uses, Names, Pattern.idents, Capture-Avoiding Renaming)
 * Matches lib/eval/src/erase.ml 100%.
 * ========================================================================= */

typedef struct {
  stag_ident_t *items;
  size_t len;
  size_t cap;
} ident_vec_t;

static void ident_vec_init(ident_vec_t *v) {
  v->items = NULL;
  v->len = 0;
  v->cap = 0;
}

static void ident_vec_free(ident_vec_t *v) {
  for (size_t i = 0; i < v->len; i++) {
    ident_free(&v->items[i]);
  }
  free(v->items);
  v->items = NULL;
  v->len = 0;
  v->cap = 0;
}

static void ident_vec_push(ident_vec_t *v, const stag_ident_t *id) {
  if (v->len == v->cap) {
    size_t new_cap = (v->cap == 0U) ? 8U : (v->cap * 2U);
    v->items = (stag_ident_t *)xrealloc(v->items, new_cap * sizeof(stag_ident_t));
    v->cap = new_cap;
  }
  v->items[v->len++] = ident_clone(id);
}

static bool ident_vec_contains(const ident_vec_t *v, const stag_ident_t *id) {
  for (size_t i = 0; i < v->len; i++) {
    if (ident_equal(&v->items[i], id)) {
      return true;
    }
  }
  return false;
}

/* Exact match for Typed.Pattern.idents in lib/ir/src/typed.ml. */
static void pat_collect_idents(const stag_pat_t *p, ident_vec_t *out) {
  if (p == NULL) {
    return;
  }
  switch (p->tag) {
    case STAG_PAT_ANY:
    case STAG_PAT_LIT:
      break;
    case STAG_PAT_VAR:
      ident_vec_push(out, &p->u.var);
      break;
    case STAG_PAT_TUPLE:
    case STAG_PAT_ERROR:
      for (uint32_t i = 0; i < p->u.list.count; i++) {
        pat_collect_idents(p->u.list.items[i], out);
      }
      break;
    case STAG_PAT_ARRAY:
      for (uint32_t i = 0; i < p->u.array.count; i++) {
        pat_collect_idents(p->u.array.items[i], out);
      }
      break;
    case STAG_PAT_DEREF:
      pat_collect_idents(p->u.deref, out);
      break;
    case STAG_PAT_CONSTRUCT:
      for (uint32_t i = 0; i < p->u.construct.count; i++) {
        pat_collect_idents(p->u.construct.args[i], out);
      }
      break;
    case STAG_PAT_RECORD:
      for (uint32_t i = 0; i < p->u.record.count; i++) {
        pat_collect_idents(p->u.record.pats[i], out);
      }
      break;
    case STAG_PAT_POLY_VARIANT:
      if (p->u.poly_variant.arg != NULL) {
        pat_collect_idents(p->u.poly_variant.arg, out);
      }
      break;
    case STAG_PAT_POLY_RECORD:
      /* Rest Bind comes BEFORE fields! */
      if (p->u.poly_record.rest_tag == STAG_PAT_REST_BIND) {
        ident_vec_push(out, &p->u.poly_record.rest_ident);
      }
      for (uint32_t i = 0; i < p->u.poly_record.count; i++) {
        pat_collect_idents(p->u.poly_record.pats[i], out);
      }
      break;
    case STAG_PAT_OR: {
      ident_vec_t left, right;
      ident_vec_init(&left);
      ident_vec_init(&right);
      pat_collect_idents(p->u.or_.left, &left);
      pat_collect_idents(p->u.or_.right, &right);
      for (size_t i = 0; i < left.len; i++) {
        ident_vec_push(out, &left.items[i]);
      }
      for (size_t i = 0; i < right.len; i++) {
        if (!ident_vec_contains(&left, &right.items[i])) {
          ident_vec_push(out, &right.items[i]);
        }
      }
      ident_vec_free(&left);
      ident_vec_free(&right);
      break;
    }
    case STAG_PAT_DYNAMIC_EXCEPTION:
      for (uint32_t i = 0; i < p->u.dyn_exn.count; i++) {
        pat_collect_idents(p->u.dyn_exn.args[i], out);
      }
      break;
  }
}

/* --- Uses & Scope Map --- */

typedef struct {
  ident_set_t idents;
  str_set_t free;
} uses_t;

static void uses_init(uses_t *u) {
  ident_set_init(&u->idents);
  str_set_init(&u->free);
}

static void uses_free(uses_t *u) {
  ident_set_free(&u->idents);
  str_set_free(&u->free);
}

static void uses_union_into(uses_t *dst, const uses_t *src) {
  ident_set_union_into(&dst->idents, &src->idents);
  str_set_union_into(&dst->free, &src->free);
}

typedef struct {
  uint8_t state;
  stag_ident_t key;
  uses_t *val;
} scope_slot_t;

typedef struct {
  scope_slot_t *slots;
  size_t cap;
  size_t len;
} scope_map_t;

static void scope_map_init(scope_map_t *m) {
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void scope_map_free(scope_map_t *m) {
  for (size_t i = 0; i < m->cap; i++) {
    if (m->slots[i].state == SLOT_OCCUPIED) {
      ident_free(&m->slots[i].key);
      uses_free(m->slots[i].val);
      free(m->slots[i].val);
    }
  }
  free(m->slots);
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void scope_map_grow(scope_map_t *m) {
  size_t old_cap = m->cap;
  scope_slot_t *old = m->slots;
  size_t new_cap = (old_cap == 0U) ? 16U : (old_cap * 2U);
  m->slots = (scope_slot_t *)xcalloc(new_cap, sizeof(scope_slot_t));
  m->cap = new_cap;
  m->len = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(ident_hash(&old[i].key) & mask);
      while (m->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      m->slots[idx] = old[i];
      m->len++;
    }
  }
  free(old);
}

static uses_t *scope_map_find(const scope_map_t *m, const stag_ident_t *key) {
  if (m->cap == 0U) {
    return NULL;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&m->slots[idx].key, key)) {
      return m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  return NULL;
}

static void scope_map_union(scope_map_t *m,
                            const stag_ident_t *key,
                            const uses_t *child_uses) {
  if (m->cap == 0U || (m->len + 1U) * 2U > m->cap) {
    scope_map_grow(m);
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state == SLOT_OCCUPIED) {
    if (ident_equal(&m->slots[idx].key, key)) {
      uses_union_into(m->slots[idx].val, child_uses);
      return;
    }
    idx = (idx + 1U) & mask;
  }
  uses_t *u = (uses_t *)xmalloc(sizeof(uses_t));
  uses_init(u);
  uses_union_into(u, child_uses);
  m->slots[idx].state = SLOT_OCCUPIED;
  m->slots[idx].key = ident_clone(key);
  m->slots[idx].val = u;
  m->len++;
}

/* --- Ident -> String map (with remove, for Names.names) --- */

typedef struct {
  uint8_t state;
  stag_ident_t key;
  stag_str_t val;
} ident_str_slot_t;

typedef struct {
  ident_str_slot_t *slots;
  size_t cap;
  size_t len;
  size_t tombs;
} ident_str_map_t;

static void ident_str_map_init(ident_str_map_t *m) {
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
  m->tombs = 0;
}

static void ident_str_map_free(ident_str_map_t *m) {
  for (size_t i = 0; i < m->cap; i++) {
    if (m->slots[i].state == SLOT_OCCUPIED) {
      ident_free(&m->slots[i].key);
      str_free(&m->slots[i].val);
    }
  }
  free(m->slots);
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
  m->tombs = 0;
}

static void ident_str_map_rehash(ident_str_map_t *m, size_t new_cap) {
  size_t old_cap = m->cap;
  ident_str_slot_t *old = m->slots;
  m->slots = (ident_str_slot_t *)xcalloc(new_cap, sizeof(ident_str_slot_t));
  m->cap = new_cap;
  m->len = 0;
  m->tombs = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(ident_hash(&old[i].key) & mask);
      while (m->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      m->slots[idx] = old[i];
      m->len++;
    }
  }
  free(old);
}

static const stag_str_t *ident_str_map_find(const ident_str_map_t *m,
                                            const stag_ident_t *key) {
  if (m->cap == 0U) {
    return NULL;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&m->slots[idx].key, key)) {
      return &m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  return NULL;
}

static void ident_str_map_set(ident_str_map_t *m,
                              const stag_ident_t *key,
                              stag_str_t val) {
  if (m->cap == 0U) {
    ident_str_map_rehash(m, 16U);
  } else if ((m->len + m->tombs + 1U) * 2U > m->cap) {
    size_t new_cap = ((m->len + 1U) * 4U > m->cap) ? (m->cap * 2U) : m->cap;
    ident_str_map_rehash(m, new_cap);
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  size_t first_tomb = SIZE_MAX;
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED) {
      if (ident_equal(&m->slots[idx].key, key)) {
        str_free(&m->slots[idx].val);
        m->slots[idx].val = str_clone(val);
        return;
      }
    } else if (first_tomb == SIZE_MAX) {
      first_tomb = idx;
    }
    idx = (idx + 1U) & mask;
  }
  size_t target = (first_tomb != SIZE_MAX) ? first_tomb : idx;
  if (m->slots[target].state == SLOT_TOMBSTONE) {
    m->tombs--;
  }
  m->slots[target].state = SLOT_OCCUPIED;
  m->slots[target].key = ident_clone(key);
  m->slots[target].val = str_clone(val);
  m->len++;
}

static void ident_str_map_remove(ident_str_map_t *m, const stag_ident_t *key) {
  if (m->cap == 0U) {
    return;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(ident_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        ident_equal(&m->slots[idx].key, key)) {
      ident_free(&m->slots[idx].key);
      str_free(&m->slots[idx].val);
      m->slots[idx].state = SLOT_TOMBSTONE;
      m->len--;
      m->tombs++;
      return;
    }
    idx = (idx + 1U) & mask;
  }
}

/* --- String -> IdentSet map (for Names.named) --- */

typedef struct {
  uint8_t state;
  stag_str_t key;
  ident_set_t *val;
} str_idents_slot_t;

typedef struct {
  str_idents_slot_t *slots;
  size_t cap;
  size_t len;
} str_idents_map_t;

static void str_idents_map_init(str_idents_map_t *m) {
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void str_idents_map_free(str_idents_map_t *m) {
  for (size_t i = 0; i < m->cap; i++) {
    if (m->slots[i].state == SLOT_OCCUPIED) {
      str_free(&m->slots[i].key);
      ident_set_free(m->slots[i].val);
      free(m->slots[i].val);
    }
  }
  free(m->slots);
  m->slots = NULL;
  m->cap = 0;
  m->len = 0;
}

static void str_idents_map_grow(str_idents_map_t *m) {
  size_t old_cap = m->cap;
  str_idents_slot_t *old = m->slots;
  size_t new_cap = (old_cap == 0U) ? 16U : (old_cap * 2U);
  m->slots = (str_idents_slot_t *)xcalloc(new_cap, sizeof(str_idents_slot_t));
  m->cap = new_cap;
  m->len = 0;
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].state == SLOT_OCCUPIED) {
      size_t idx = (size_t)(str_hash(old[i].key) & mask);
      while (m->slots[idx].state == SLOT_OCCUPIED) {
        idx = (idx + 1U) & mask;
      }
      m->slots[idx] = old[i];
      m->len++;
    }
  }
  free(old);
}

static ident_set_t *str_idents_map_find(const str_idents_map_t *m, stag_str_t key) {
  if (m->cap == 0U) {
    return NULL;
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (m->slots[idx].state != SLOT_EMPTY) {
    if (m->slots[idx].state == SLOT_OCCUPIED &&
        str_equal(m->slots[idx].key, key)) {
      return m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  return NULL;
}

static ident_set_t *str_idents_map_get_or_add(str_idents_map_t *m, stag_str_t key) {
  if (m->cap == 0U || (m->len + 1U) * 2U > m->cap) {
    str_idents_map_grow(m);
  }
  size_t mask = m->cap - 1U;
  size_t idx = (size_t)(str_hash(key) & mask);
  while (m->slots[idx].state == SLOT_OCCUPIED) {
    if (str_equal(m->slots[idx].key, key)) {
      return m->slots[idx].val;
    }
    idx = (idx + 1U) & mask;
  }
  ident_set_t *s = (ident_set_t *)xmalloc(sizeof(ident_set_t));
  ident_set_init(s);
  m->slots[idx].state = SLOT_OCCUPIED;
  m->slots[idx].key = str_clone(key);
  m->slots[idx].val = s;
  m->len++;
  return s;
}

/* --- Erase Context & Undo Trail --- */

typedef struct {
  stag_ident_t ident;
  bool had_old;
  stag_str_t old_name;
  stag_str_t new_name;
} bind_trail_entry_t;

typedef enum {
  ERASE_OK = 0,
  ERASE_REACHED_ERROR = 1,
  ERASE_INEXPRESSIBLE = 2
} erase_err_kind_t;

static uint32_t read_u32_le(const uint8_t *p) {
  return (uint32_t)p[0] | ((uint32_t)p[1] << 8) | ((uint32_t)p[2] << 16) |
         ((uint32_t)p[3] << 24);
}

static void quote_register_seals_impl(stag_rt_t *rt,
                                      const void *entries,
                                      uint64_t count) {
  if (entries == NULL || count == 0U) {
    return;
  }
  const uint8_t *p = (const uint8_t *)entries;
  for (uint64_t i = 0; i < count; i++) {
    if (g_extra_seals_len == g_extra_seals_cap) {
      size_t new_cap = (g_extra_seals_cap == 0U) ? 16U : (g_extra_seals_cap * 2U);
      g_extra_seals = (extra_seal_entry_t *)xrealloc(
          g_extra_seals, new_cap * sizeof(extra_seal_entry_t));
      g_extra_seals_cap = new_cap;
    }
    extra_seal_entry_t *e = &g_extra_seals[g_extra_seals_len++];
    e->rt = rt;
    e->caller_vp_id = (int32_t)read_u32_le(p);
    e->code_vp_id = read_u32_le(p + 4U);
    e->ty_id = read_u32_le(p + 8U);
    p += 12U;
  }
}

#ifndef STAG_QUOTE_STANDALONE
void stag_rt_quote_register_seals(stag_rt_t *rt,
                                  const void *entries,
                                  uint64_t count) {
  stag_rt_require(rt, "stag_rt_quote_register_seals");
  quote_register_seals_impl(rt, entries, count);
}
#endif

void stag_quote_register_seals(const void *entries, uint64_t count) {
  quote_register_seals_impl(stag_rt_require_default("stag_quote_register_seals"),
                            entries, count);
}

typedef struct {
  str_set_t taken;
  scope_map_t scopes;
  ident_str_map_t names;
  str_idents_map_t named;
  bind_trail_entry_t *trail;
  size_t trail_len;
  size_t trail_cap;
  void *annot_none_ptr;
  stag_rt_t *rt;
  uint32_t vp_id; /* that of the node erased */
  code_loc_t *loc; /* that of the code erased */
  const void *seal_table;
  int64_t caller_vp_id;
  erase_err_kind_t err_kind;
  char *err_msg;
} erase_ctx_t;

static bool seal_table_contains(const void *table,
                                uint32_t code_vp_id,
                                uint32_t ty_id) {
  if (table == NULL) {
    return false;
  }
  const uint8_t *p = (const uint8_t *)table;
  uint32_t num_vps = read_u32_le(p);
  p += 4U;
  for (uint32_t i = 0; i < num_vps; i++) {
    if (read_u32_le(p) == code_vp_id) {
      return true;
    }
    p += 4U;
  }
  uint32_t num_pairs = read_u32_le(p);
  p += 4U;
  if (ty_id == STAG_NO_SEALED_TY) {
    return false;
  }
  for (uint32_t i = 0; i < num_pairs; i++) {
    uint32_t vp = read_u32_le(p);
    uint32_t ty = read_u32_le(p + 4U);
    if (vp == code_vp_id && ty == ty_id) {
      return true;
    }
    p += 8U;
  }
  return false;
}

static bool extra_seals_contains(stag_rt_t *rt,
                                 int64_t caller_vp_id,
                                 uint32_t code_vp_id,
                                 uint32_t ty_id) {
  for (size_t i = 0; i < g_extra_seals_len; i++) {
    const extra_seal_entry_t *e = &g_extra_seals[i];
    if (e->rt == rt && (int64_t)e->caller_vp_id == caller_vp_id &&
        e->code_vp_id == code_vp_id &&
        (e->ty_id == STAG_NO_SEALED_TY ||
         (ty_id != STAG_NO_SEALED_TY && e->ty_id == ty_id))) {
      return true;
    }
  }
  return false;
}

static bool viewpoint_is_sealed(const erase_ctx_t *ctx,
                                uint32_t code_vp_id,
                                uint32_t ty_id) {
  return seal_table_contains(ctx->seal_table, code_vp_id, ty_id) ||
         extra_seals_contains(ctx->rt, ctx->caller_vp_id, code_vp_id, ty_id);
}

static void erase_set_reached(erase_ctx_t *ctx) {
  if (ctx->err_kind == ERASE_OK) {
    ctx->err_kind = ERASE_REACHED_ERROR;
  }
}

static void erase_set_inexpressible(erase_ctx_t *ctx, const char *fmt, ...) {
  if (ctx->err_kind != ERASE_OK) {
    return;
  }
  ctx->err_kind = ERASE_INEXPRESSIBLE;
  va_list ap, ap2;
  va_start(ap, fmt);
  va_copy(ap2, ap);
  int needed = vsnprintf(NULL, 0, fmt, ap);
  va_end(ap);
  if (needed < 0) {
    va_end(ap2);
    ctx->err_msg = (char *)xmalloc(32U);
    strcpy(ctx->err_msg, "Stag.Code.erase: error");
    return;
  }
  ctx->err_msg = (char *)xmalloc((size_t)needed + 1U);
  vsnprintf(ctx->err_msg, (size_t)needed + 1U, fmt, ap2);
  va_end(ap2);
}

static void collect_own_refs_for_taken_and_uses(const stag_ast_t *e,
                                                str_set_t *taken,
                                                uses_t *uses) {
  const stag_var_ref_t *vr = NULL;
  if (e->tag == STAG_EXPR_VAR) {
    vr = &e->u.var;
  } else if (e->tag == STAG_EXPR_ASSIGN) {
    vr = &e->u.assign.target;
  }
  if (vr != NULL) {
    const stag_ident_t *local = var_ref_local(vr);
    if (local != NULL) {
      if (taken != NULL) {
        str_set_add(taken, local->name);
      }
      if (uses != NULL) {
        ident_set_add(&uses->idents, local);
      }
    } else if (vr->tag == STAG_VAR_FREE) {
      if (taken != NULL) {
        str_set_add(taken, vr->u.name);
      }
      if (uses != NULL) {
        str_set_add(&uses->free, vr->u.name);
      }
    }
    return;
  }
  if (e->tag == STAG_EXPR_SPLICE && e->u.splice.subs.tag == STAG_SUBS_IMPLICIT) {
    for (uint32_t i = 0; i < e->u.splice.subs.u.impl.count; i++) {
      const stag_implicit_entry_t *ent = &e->u.splice.subs.u.impl.entries[i];
      if (ent->provider == STAG_PROVIDER_LOCAL) {
        if (taken != NULL) {
          str_set_add(taken, ent->ident.name);
        }
        if (uses != NULL) {
          ident_set_add(&uses->idents, &ent->ident);
        }
      }
    }
  }
}

/* Single pass computing BOTH `taken` (Names.create) and `scopes` (Uses.scopes). */
static uses_t erase_analyze(erase_ctx_t *ctx, const stag_ast_t *e) {
  uses_t acc;
  uses_init(&acc);
  collect_own_refs_for_taken_and_uses(e, &ctx->taken, &acc);

  switch (e->tag) {
    case STAG_EXPR_LIT:
    case STAG_EXPR_VAR:
    case STAG_EXPR_EXPECT:
    case STAG_EXPR_EXTERNAL:
    case STAG_EXPR_TYPE:
    case STAG_EXPR_OFFSET:
      break;
    case STAG_EXPR_APP:
    case STAG_EXPR_SEQ:
    case STAG_EXPR_INDEX:
    case STAG_EXPR_STORE:
    case STAG_EXPR_AT_OFFSET:
    case STAG_EXPR_YIELD_FROM: {
      uses_t ua = erase_analyze(ctx, e->u.bin.a);
      uses_union_into(&acc, &ua);
      uses_free(&ua);
      uses_t ub = erase_analyze(ctx, e->u.bin.b);
      uses_union_into(&acc, &ub);
      uses_free(&ub);
      break;
    }
    case STAG_EXPR_INDEX_SET: {
      uses_t ua = erase_analyze(ctx, e->u.tern.a);
      uses_union_into(&acc, &ua);
      uses_free(&ua);
      uses_t ub = erase_analyze(ctx, e->u.tern.b);
      uses_union_into(&acc, &ub);
      uses_free(&ub);
      uses_t uc = erase_analyze(ctx, e->u.tern.c);
      uses_union_into(&acc, &uc);
      uses_free(&uc);
      break;
    }
    case STAG_EXPR_QUOTE:
    case STAG_EXPR_VIEWPOINT: {
      uses_t u = erase_analyze(ctx, e->u.viewpoint.body);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_DEREF:
    case STAG_EXPR_ADDR:
    case STAG_EXPR_YIELD: {
      uses_t u = erase_analyze(ctx, e->u.unary);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_COROUTINE: {
      ident_vec_t binds;
      ident_vec_init(&binds);
      pat_collect_idents(e->u.coroutine.arg, &binds);
      for (size_t j = 0; j < binds.len; j++) {
        str_set_add(&ctx->taken, binds.items[j].name);
      }
      uses_t ub = erase_analyze(ctx, e->u.coroutine.body);
      for (size_t j = 0; j < binds.len; j++) {
        scope_map_union(&ctx->scopes, &binds.items[j], &ub);
      }
      uses_union_into(&acc, &ub);
      uses_free(&ub);
      ident_vec_free(&binds);
      break;
    }
    case STAG_EXPR_LET: {
      /* body binds [ident; args...]; in_ binds [ident]. */
      str_set_add(&ctx->taken, e->u.let_.ident.name);
      for (uint32_t i = 0; i < e->u.let_.num_args; i++) {
        str_set_add(&ctx->taken, e->u.let_.args[i].name);
      }
      uses_t ub = erase_analyze(ctx, e->u.let_.body);
      scope_map_union(&ctx->scopes, &e->u.let_.ident, &ub);
      for (uint32_t i = 0; i < e->u.let_.num_args; i++) {
        scope_map_union(&ctx->scopes, &e->u.let_.args[i], &ub);
      }
      uses_union_into(&acc, &ub);
      uses_free(&ub);

      uses_t ui = erase_analyze(ctx, e->u.let_.in_);
      scope_map_union(&ctx->scopes, &e->u.let_.ident, &ui);
      uses_union_into(&acc, &ui);
      uses_free(&ui);
      break;
    }
    case STAG_EXPR_LET_MUT: {
      uses_t ub = erase_analyze(ctx, e->u.let_mut.body);
      uses_union_into(&acc, &ub);
      uses_free(&ub);

      str_set_add(&ctx->taken, e->u.let_mut.ident.name);
      uses_t ui = erase_analyze(ctx, e->u.let_mut.in_);
      scope_map_union(&ctx->scopes, &e->u.let_mut.ident, &ui);
      uses_union_into(&acc, &ui);
      uses_free(&ui);
      break;
    }
    case STAG_EXPR_ASSIGN: {
      uses_t u = erase_analyze(ctx, e->u.assign.value);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_FUN: {
      for (uint32_t i = 0; i < e->u.fun_.num_args; i++) {
        str_set_add(&ctx->taken, e->u.fun_.args[i].name);
      }
      uses_t ub = erase_analyze(ctx, e->u.fun_.body);
      for (uint32_t i = 0; i < e->u.fun_.num_args; i++) {
        scope_map_union(&ctx->scopes, &e->u.fun_.args[i], &ub);
      }
      uses_union_into(&acc, &ub);
      uses_free(&ub);
      break;
    }
    case STAG_EXPR_ANNOTATED: {
      uses_t u = erase_analyze(ctx, e->u.annotated.inner);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_MARKED: {
      uses_t u = erase_analyze(ctx, e->u.marked.inner);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_SPLICE: {
      uses_t uc = erase_analyze(ctx, e->u.splice.code);
      uses_union_into(&acc, &uc);
      uses_free(&uc);
      if (e->u.splice.subs.tag == STAG_SUBS_EXPLICIT) {
        for (uint32_t i = 0; i < e->u.splice.subs.u.expl.count; i++) {
          uses_t us = erase_analyze(ctx, e->u.splice.subs.u.expl.exprs[i]);
          uses_union_into(&acc, &us);
          uses_free(&us);
        }
      }
      break;
    }
    case STAG_EXPR_TUPLE:
    case STAG_EXPR_ARRAY:
    case STAG_EXPR_ERROR:
      for (uint32_t i = 0; i < e->u.list.count; i++) {
        uses_t u = erase_analyze(ctx, e->u.list.items[i]);
        uses_union_into(&acc, &u);
        uses_free(&u);
      }
      break;
    case STAG_EXPR_CONSTRUCT:
      for (uint32_t i = 0; i < e->u.construct.count; i++) {
        uses_t u = erase_analyze(ctx, e->u.construct.args[i]);
        uses_union_into(&acc, &u);
        uses_free(&u);
      }
      break;
    case STAG_EXPR_RECORD:
      for (uint32_t i = 0; i < e->u.record.count; i++) {
        uses_t u = erase_analyze(ctx, e->u.record.exprs[i]);
        uses_union_into(&acc, &u);
        uses_free(&u);
      }
      break;
    case STAG_EXPR_FIELD: {
      uses_t u = erase_analyze(ctx, e->u.field.inner);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_RECORD_UPDATE: {
      uses_t ue = erase_analyze(ctx, e->u.record_update.inner);
      uses_union_into(&acc, &ue);
      uses_free(&ue);
      for (uint32_t i = 0; i < e->u.record_update.count; i++) {
        uses_t uf = erase_analyze(ctx, e->u.record_update.exprs[i]);
        uses_union_into(&acc, &uf);
        uses_free(&uf);
      }
      break;
    }
    case STAG_EXPR_MATCH: {
      uses_t us = erase_analyze(ctx, e->u.match_.scrutinee);
      uses_union_into(&acc, &us);
      uses_free(&us);
      for (uint32_t i = 0; i < e->u.match_.num_cases; i++) {
        ident_vec_t binds;
        ident_vec_init(&binds);
        pat_collect_idents(e->u.match_.cases[i].pat, &binds);
        for (size_t j = 0; j < binds.len; j++) {
          str_set_add(&ctx->taken, binds.items[j].name);
        }
        uses_t ub = erase_analyze(ctx, e->u.match_.cases[i].body);
        for (size_t j = 0; j < binds.len; j++) {
          scope_map_union(&ctx->scopes, &binds.items[j], &ub);
        }
        uses_union_into(&acc, &ub);
        uses_free(&ub);
        ident_vec_free(&binds);
      }
      for (uint32_t i = 0; i < e->u.match_.num_exn_cases; i++) {
        ident_vec_t binds;
        ident_vec_init(&binds);
        pat_collect_idents(e->u.match_.exn_cases[i].pat, &binds);
        for (size_t j = 0; j < binds.len; j++) {
          str_set_add(&ctx->taken, binds.items[j].name);
        }
        uses_t ub = erase_analyze(ctx, e->u.match_.exn_cases[i].body);
        for (size_t j = 0; j < binds.len; j++) {
          scope_map_union(&ctx->scopes, &binds.items[j], &ub);
        }
        uses_union_into(&acc, &ub);
        uses_free(&ub);
        ident_vec_free(&binds);
      }
      break;
    }
    case STAG_EXPR_POLY_RECORD:
      for (uint32_t i = 0; i < e->u.poly_record.count; i++) {
        uses_t u = erase_analyze(ctx, e->u.poly_record.exprs[i]);
        uses_union_into(&acc, &u);
        uses_free(&u);
      }
      break;
    case STAG_EXPR_POLY_FIELD:
    case STAG_EXPR_POLY_RESTRICT: {
      uses_t u = erase_analyze(ctx, e->u.poly_label.inner);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_POLY_EXTEND: {
      for (uint32_t i = 0; i < e->u.poly_extend.count; i++) {
        uses_t uf = erase_analyze(ctx, e->u.poly_extend.exprs[i]);
        uses_union_into(&acc, &uf);
        uses_free(&uf);
      }
      uses_t ub = erase_analyze(ctx, e->u.poly_extend.base);
      uses_union_into(&acc, &ub);
      uses_free(&ub);
      break;
    }
    case STAG_EXPR_POLY_UPDATE: {
      uses_t ue = erase_analyze(ctx, e->u.poly_update.inner);
      uses_union_into(&acc, &ue);
      uses_free(&ue);
      for (uint32_t i = 0; i < e->u.poly_update.count; i++) {
        uses_t uf = erase_analyze(ctx, e->u.poly_update.exprs[i]);
        uses_union_into(&acc, &uf);
        uses_free(&uf);
      }
      break;
    }
    case STAG_EXPR_POLY_VARIANT:
      if (e->u.poly_variant.arg != NULL) {
        uses_t u = erase_analyze(ctx, e->u.poly_variant.arg);
        uses_union_into(&acc, &u);
        uses_free(&u);
      }
      break;
    case STAG_EXPR_PACK:
      for (uint32_t i = 0; i < e->u.pack.count; i++) {
        const stag_pack_slot_t *s = &e->u.pack.slots[i];
        switch (s->tag) {
          case STAG_PACK_SLOT_VAL: {
            uses_t u = erase_analyze(ctx, s->u.val);
            uses_union_into(&acc, &u);
            uses_free(&u);
            break;
          }
          case STAG_PACK_SLOT_MUT_LOCAL:
            ident_set_add(&acc.idents, &s->u.mut_local);
            break;
          case STAG_PACK_SLOT_MUT_TOPLEVEL:
          case STAG_PACK_SLOT_EXN_STATIC:
            break;
          case STAG_PACK_SLOT_EXN_LOCAL:
            if (s->u.exn_local.tag == STAG_VAR_BOUND_LOCAL ||
                s->u.exn_local.tag == STAG_VAR_PERSISTENT_LOCAL) {
              ident_set_add(&acc.idents, &s->u.exn_local.u.ident);
            }
            break;
          case STAG_PACK_SLOT_MUT_PACKAGE_SLOT:
          case STAG_PACK_SLOT_EXN_PACKAGE_SLOT: {
            uses_t u = erase_analyze(ctx, s->u.pkg_slot.pkg);
            uses_union_into(&acc, &u);
            uses_free(&u);
            break;
          }
        }
      }
      break;
    case STAG_EXPR_PACKAGE_GET:
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT: {
      uses_t u = erase_analyze(ctx, e->u.pkg_op.pkg);
      uses_union_into(&acc, &u);
      uses_free(&u);
      break;
    }
    case STAG_EXPR_PACKAGE_SET_MUT: {
      uses_t up = erase_analyze(ctx, e->u.pkg_op.pkg);
      uses_union_into(&acc, &up);
      uses_free(&up);
      uses_t uv = erase_analyze(ctx, e->u.pkg_op.value);
      uses_union_into(&acc, &uv);
      uses_free(&uv);
      break;
    }
    case STAG_EXPR_FRESH_EXN:
      break;
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT: {
      switch (e->u.dyn_exn_ctor.src_kind) {
        case STAG_EXN_SRC_STATIC:
          break;
        case STAG_EXN_SRC_LOCAL:
          if (e->u.dyn_exn_ctor.local_var.tag == STAG_VAR_BOUND_LOCAL ||
              e->u.dyn_exn_ctor.local_var.tag == STAG_VAR_PERSISTENT_LOCAL) {
            ident_set_add(&acc.idents, &e->u.dyn_exn_ctor.local_var.u.ident);
          }
          break;
        case STAG_EXN_SRC_PACKAGE_SLOT: {
          uses_t up = erase_analyze(ctx, e->u.dyn_exn_ctor.pkg);
          uses_union_into(&acc, &up);
          uses_free(&up);
          break;
        }
      }
      for (uint32_t i = 0; i < e->u.dyn_exn_ctor.num_args; i++) {
        uses_t ua = erase_analyze(ctx, e->u.dyn_exn_ctor.args[i]);
        uses_union_into(&acc, &ua);
        uses_free(&ua);
      }
      break;
    }
  }
  return acc;
}

static stag_str_t erase_fresh_name(erase_ctx_t *ctx, stag_str_t base) {
  char num_buf[32];
  for (uint64_t i = 1;; i++) {
    int nlen = snprintf(num_buf, sizeof(num_buf), "_%" PRIu64, i);
    uint32_t total = base.len + (uint32_t)nlen;
    stag_str_t cand;
    cand.len = total;
    cand.data = (char *)xmalloc((size_t)total + 1U);
    if (base.len > 0U) {
      memcpy(cand.data, base.data, (size_t)base.len);
    }
    memcpy(cand.data + base.len, num_buf, (size_t)nlen);
    cand.data[total] = '\0';
    if (!str_set_mem(&ctx->taken, cand)) {
      str_set_add(&ctx->taken, cand);
      return cand;
    }
    str_free(&cand);
  }
}

static bool ident_in_slice(const stag_ident_t *slice,
                           size_t count,
                           const stag_ident_t *target) {
  for (size_t i = 0; i < count; i++) {
    if (ident_equal(&slice[i], target)) {
      return true;
    }
  }
  return false;
}

static size_t erase_bind_idents(erase_ctx_t *ctx,
                                const stag_ident_t *idents,
                                size_t count) {
  size_t mark = ctx->trail_len;
  for (size_t i = 0; i < count; i++) {
    const stag_ident_t *ident = &idents[i];
    const uses_t *scope = scope_map_find(&ctx->scopes, ident);
    if (scope == NULL) {
      stag_rt_fatal("stag_code_erase: missing scope for binder %.*s/%" PRIu64,
                    (int)ident->name.len, ident->name.data, ident->stamp);
    }
    bool captures = str_set_mem(&scope->free, ident->name);
    if (!captures) {
      const ident_set_t *others = str_idents_map_find(&ctx->named, ident->name);
      if (others != NULL) {
        for (size_t k = 0; k < others->cap; k++) {
          if (others->slots[k].state == SLOT_OCCUPIED) {
            const stag_ident_t *other = &others->slots[k].key;
            if (!ident_equal(other, ident) &&
                ident_set_mem(&scope->idents, other) &&
                !ident_in_slice(idents, count, other)) {
              captures = true;
              break;
            }
          }
        }
      }
    }

    stag_str_t new_name = captures ? erase_fresh_name(ctx, ident->name)
                                   : str_clone(ident->name);

    const stag_str_t *existing = ident_str_map_find(&ctx->names, ident);
    bool had_old = (existing != NULL);
    stag_str_t old_name = {NULL, 0};
    if (had_old) {
      old_name = str_clone(*existing);
      ident_set_t *old_set = str_idents_map_find(&ctx->named, old_name);
      if (old_set != NULL) {
        ident_set_remove(old_set, ident);
      }
    }

    ident_str_map_set(&ctx->names, ident, new_name);
    ident_set_t *new_set = str_idents_map_get_or_add(&ctx->named, new_name);
    ident_set_add(new_set, ident);

    if (ctx->trail_len == ctx->trail_cap) {
      size_t new_cap = (ctx->trail_cap == 0U) ? 16U : (ctx->trail_cap * 2U);
      ctx->trail = (bind_trail_entry_t *)xrealloc(
          ctx->trail, new_cap * sizeof(bind_trail_entry_t));
      ctx->trail_cap = new_cap;
    }
    bind_trail_entry_t *te = &ctx->trail[ctx->trail_len++];
    te->ident = ident_clone(ident);
    te->had_old = had_old;
    te->old_name = old_name;
    te->new_name = new_name; /* transfers ownership */
  }
  return mark;
}

static void erase_unbind(erase_ctx_t *ctx, size_t mark) {
  while (ctx->trail_len > mark) {
    bind_trail_entry_t *te = &ctx->trail[--ctx->trail_len];
    ident_set_t *new_set = str_idents_map_find(&ctx->named, te->new_name);
    if (new_set != NULL) {
      ident_set_remove(new_set, &te->ident);
    }
    if (te->had_old) {
      ident_str_map_set(&ctx->names, &te->ident, te->old_name);
      ident_set_t *old_set = str_idents_map_get_or_add(&ctx->named, te->old_name);
      ident_set_add(old_set, &te->ident);
      str_free(&te->old_name);
    } else {
      ident_str_map_remove(&ctx->names, &te->ident);
    }
    str_free(&te->new_name);
    ident_free(&te->ident);
  }
}

static stag_str_t erase_binder_name(const erase_ctx_t *ctx,
                                    const stag_ident_t *ident) {
  const stag_str_t *found = ident_str_map_find(&ctx->names, ident);
  if (found == NULL) {
    stag_rt_fatal("stag_code_erase: unbound binder %.*s/%" PRIu64,
                  (int)ident->name.len, ident->name.data, ident->stamp);
  }
  return *found;
}

static const stag_str_t *erase_local_name(erase_ctx_t *ctx,
                                          const stag_ident_t *ident) {
  const stag_str_t *found = ident_str_map_find(&ctx->names, ident);
  if (found != NULL) {
    return found;
  }
  erase_set_inexpressible(
      ctx,
      "Stag.Code.erase: the code embeds %.*s, a local from outside it, "
      "which nothing names where the code is spliced",
      (int)ident->name.len, ident->name.data);
  return NULL;
}

static lift_node_t *erase_annot_node(const erase_ctx_t *ctx, stag_annot_t annot) {
  void *ptr = (annot.ptr != NULL) ? annot.ptr : ctx->annot_none_ptr;
  return lift_static_copy(ptr);
}

static lift_node_t *erase_binding(const erase_ctx_t *ctx,
                                  const stag_ident_t *ident,
                                  const stag_arg_annot_t *annots,
                                  uint32_t num_annots) {
  stag_str_t name = erase_binder_name(ctx, ident);
  stag_annot_t annot = {NULL};
  for (uint32_t i = 0; i < num_annots; i++) {
    if (ident_equal(&annots[i].ident, ident)) {
      annot = annots[i].annot;
      break;
    }
  }
  return lift_prod2(lift_str(name), erase_annot_node(ctx, annot));
}

static lift_node_t *erase_var_path(erase_ctx_t *ctx, const stag_var_ref_t *vr) {
  switch (vr->tag) {
    case STAG_VAR_BOUND_LOCAL:
    case STAG_VAR_PERSISTENT_LOCAL:
    case STAG_VAR_CAPTURE: {
      const stag_str_t *name = erase_local_name(ctx, var_ref_local(vr));
      if (name == NULL) {
        return NULL;
      }
      return lift_path_name(*name);
    }
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
      return lift_path_ref(vr->u.ref_ptr);
    case STAG_VAR_FREE:
      return lift_path_name(vr->u.name);
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      erase_set_inexpressible(
          ctx,
          "Stag.Code.erase: (\"intrinsics are named only in the prelude, "
          "which quotes none\" (intrinsic %s))",
          stag_intrinsic_names[vr->u.intrinsic]);
      return NULL;
  }
  stag_rt_fatal("erase_var_path: invalid var_ref tag");
}

static lift_node_t *erase_pat(erase_ctx_t *ctx, const stag_pat_t *p) {
  switch (p->tag) {
    case STAG_PAT_ANY:
      return lift_var0(STAG_LIFT_PAT_ANY);
    case STAG_PAT_ERROR:
      erase_set_reached(ctx);
      return NULL;
    case STAG_PAT_VAR:
      return lift_var1(STAG_LIFT_PAT_VAR,
                       lift_str(erase_binder_name(ctx, &p->u.var)));
    case STAG_PAT_LIT:
      return lift_var1(STAG_LIFT_PAT_LIT, lift_lit(&p->u.lit));
    case STAG_PAT_TUPLE: {
      uint32_t n = p->u.list.count;
      lift_node_t **elems =
          (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
      for (uint32_t i = 0; i < n; i++) {
        elems[i] = erase_pat(ctx, p->u.list.items[i]);
        if (elems[i] == NULL) {
          for (uint32_t j = 0; j < i; j++) {
            lift_node_free(elems[j]);
          }
          free(elems);
          return NULL;
        }
      }
      lift_node_t *lst = lift_list_from_array(elems, n);
      free(elems);
      return lift_var1(STAG_LIFT_PAT_TUPLE, lst);
    }
    case STAG_PAT_ARRAY: {
      uint32_t n = p->u.array.count;
      lift_node_t **elems =
          (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
      for (uint32_t i = 0; i < n; i++) {
        elems[i] = erase_pat(ctx, p->u.array.items[i]);
        if (elems[i] == NULL) {
          for (uint32_t j = 0; j < i; j++) {
            lift_node_free(elems[j]);
          }
          free(elems);
          return NULL;
        }
      }
      lift_node_t *lst = lift_list_from_array(elems, n);
      free(elems);
      /* {`items : list[t]; `open_ : bool} -> sorted: items, open_ */
      return lift_var1(STAG_LIFT_PAT_ARRAY,
                       lift_prod2(lst, lift_bool(p->u.array.open_)));
    }
    case STAG_PAT_DEREF: {
      lift_node_t *inner = erase_pat(ctx, p->u.deref);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_PAT_DEREF, lift_ptr(inner));
    }
    case STAG_PAT_CONSTRUCT: {
      uint32_t n = p->u.construct.count;
      lift_node_t **elems =
          (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
      for (uint32_t i = 0; i < n; i++) {
        elems[i] = erase_pat(ctx, p->u.construct.args[i]);
        if (elems[i] == NULL) {
          for (uint32_t j = 0; j < i; j++) {
            lift_node_free(elems[j]);
          }
          free(elems);
          return NULL;
        }
      }
      lift_node_t *lst = lift_list_from_array(elems, n);
      free(elems);
      return lift_var2(STAG_LIFT_PAT_CONSTRUCT,
                       lift_path_ref(p->u.construct.ctor_ref), lst);
    }
    case STAG_PAT_RECORD: {
      uint32_t n = p->u.record.count;
      lift_node_t **elems =
          (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
      for (uint32_t i = 0; i < n; i++) {
        lift_node_t *fp = erase_pat(ctx, p->u.record.pats[i]);
        if (fp == NULL) {
          for (uint32_t j = 0; j < i; j++) {
            lift_node_free(elems[j]);
          }
          free(elems);
          return NULL;
        }
        elems[i] = lift_prod2(lift_path_ref(p->u.record.field_refs[i]), fp);
      }
      lift_node_t *lst = lift_list_from_array(elems, n);
      free(elems);
      return lift_var1(STAG_LIFT_PAT_RECORD, lst);
    }
    case STAG_PAT_POLY_VARIANT: {
      lift_node_t *arg_opt = NULL;
      if (p->u.poly_variant.arg == NULL) {
        arg_opt = lift_option_none();
      } else {
        lift_node_t *arg = erase_pat(ctx, p->u.poly_variant.arg);
        if (arg == NULL) {
          return NULL;
        }
        arg_opt = lift_option_some(arg);
      }
      return lift_var1(STAG_LIFT_PAT_POLY_VARIANT,
                       lift_ptr(lift_prod2(lift_str(p->u.poly_variant.tag),
                                           arg_opt)));
    }
    case STAG_PAT_POLY_RECORD: {
      uint32_t n = p->u.poly_record.count;
      lift_node_t **elems =
          (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
      for (uint32_t i = 0; i < n; i++) {
        lift_node_t *fp = erase_pat(ctx, p->u.poly_record.pats[i]);
        if (fp == NULL) {
          for (uint32_t j = 0; j < i; j++) {
            lift_node_free(elems[j]);
          }
          free(elems);
          return NULL;
        }
        elems[i] = lift_prod2(lift_str(p->u.poly_record.labels[i]), fp);
      }
      lift_node_t *lst = lift_list_from_array(elems, n);
      free(elems);
      lift_node_t *rest = NULL;
      switch (p->u.poly_record.rest_tag) {
        case STAG_PAT_REST_CLOSED:
          rest = lift_var0(STAG_LIFT_PAT_REST_CLOSED);
          break;
        case STAG_PAT_REST_OPEN:
          rest = lift_var0(STAG_LIFT_PAT_REST_OPEN);
          break;
        case STAG_PAT_REST_BIND:
          rest = lift_var1(
              STAG_LIFT_PAT_REST_BIND,
              lift_str(erase_binder_name(ctx, &p->u.poly_record.rest_ident)));
          break;
      }
      /* {`fields : list[string * t]; `rest : Rest.t} -> sorted: fields, rest */
      return lift_var1(STAG_LIFT_PAT_POLY_RECORD, lift_prod2(lst, rest));
    }
    case STAG_PAT_OR: {
      lift_node_t *l = erase_pat(ctx, p->u.or_.left);
      if (l == NULL) {
        return NULL;
      }
      lift_node_t *r = erase_pat(ctx, p->u.or_.right);
      if (r == NULL) {
        lift_node_free(l);
        return NULL;
      }
      return lift_var1(STAG_LIFT_PAT_OR, lift_ptr(lift_prod2(l, r)));
    }
    case STAG_PAT_DYNAMIC_EXCEPTION:
      erase_set_inexpressible(
          ctx,
          "Stag.Code.erase: \"A dynamic exception pattern cannot be erased to "
          "syntax\"");
      return NULL;
  }
  stag_rt_fatal("erase_pat: invalid pat tag");
}

static lift_node_t *erase_expr(erase_ctx_t *ctx, const stag_ast_t *e);

/* [body] in viewpoint [vp_id], sealed by type [ty_id] if the seal table says
 * so: then the code value [sealed], built in viewpoint [sealed_vp_id]. */
static lift_node_t *erase_in_viewpoint(erase_ctx_t *ctx, uint32_t vp_id,
                                       uint32_t ty_id, const stag_ast_t *body,
                                       stag_ast_t *sealed,
                                       uint32_t sealed_vp_id) {
  uint32_t outer = ctx->vp_id;
  ctx->vp_id = vp_id;
  lift_node_t *erased = erase_expr(ctx, body);
  ctx->vp_id = outer;
  if (erased == NULL || !viewpoint_is_sealed(ctx, vp_id, ty_id)) {
    return erased;
  }
  lift_node_free(erased);
  return lift_var1(STAG_LIFT_EXPR_SEALED, lift_sealed_expr(sealed, sealed_vp_id, ctx->loc));
}

static lift_node_t *erase_expr_list(erase_ctx_t *ctx,
                                    stag_ast_t *const *exprs,
                                    uint32_t count) {
  lift_node_t **elems =
      (count > 0U) ? (lift_node_t **)xcalloc(count, sizeof(lift_node_t *))
                   : NULL;
  for (uint32_t i = 0; i < count; i++) {
    elems[i] = erase_expr(ctx, exprs[i]);
    if (elems[i] == NULL) {
      for (uint32_t j = 0; j < i; j++) {
        lift_node_free(elems[j]);
      }
      free(elems);
      return NULL;
    }
  }
  lift_node_t *lst = lift_list_from_array(elems, count);
  free(elems);
  return lst;
}

static lift_node_t *erase_labelled_exprs(erase_ctx_t *ctx,
                                         const stag_str_t *labels,
                                         stag_ast_t *const *exprs,
                                         uint32_t count) {
  lift_node_t **elems =
      (count > 0U) ? (lift_node_t **)xcalloc(count, sizeof(lift_node_t *))
                   : NULL;
  for (uint32_t i = 0; i < count; i++) {
    lift_node_t *val = erase_expr(ctx, exprs[i]);
    if (val == NULL) {
      for (uint32_t j = 0; j < i; j++) {
        lift_node_free(elems[j]);
      }
      free(elems);
      return NULL;
    }
    elems[i] = lift_prod2(lift_str(labels[i]), val);
  }
  lift_node_t *lst = lift_list_from_array(elems, count);
  free(elems);
  return lst;
}

static lift_node_t *erase_field_exprs(erase_ctx_t *ctx,
                                      void *const *field_refs,
                                      stag_ast_t *const *exprs,
                                      uint32_t count) {
  lift_node_t **elems =
      (count > 0U) ? (lift_node_t **)xcalloc(count, sizeof(lift_node_t *))
                   : NULL;
  for (uint32_t i = 0; i < count; i++) {
    lift_node_t *val = erase_expr(ctx, exprs[i]);
    if (val == NULL) {
      for (uint32_t j = 0; j < i; j++) {
        lift_node_free(elems[j]);
      }
      free(elems);
      return NULL;
    }
    elems[i] = lift_prod2(lift_path_ref(field_refs[i]), val);
  }
  lift_node_t *lst = lift_list_from_array(elems, count);
  free(elems);
  return lst;
}

static lift_node_t *erase_expr(erase_ctx_t *ctx, const stag_ast_t *e) {
  switch (e->tag) {
    case STAG_EXPR_LIT:
      return lift_var1(STAG_LIFT_EXPR_LIT, lift_lit(&e->u.lit));

    case STAG_EXPR_VAR: {
      lift_node_t *path = erase_var_path(ctx, &e->u.var);
      if (path == NULL) {
        return NULL;
      }
      stag_annot_t none = {NULL};
      lift_node_t *node =
          lift_var2(STAG_LIFT_EXPR_VAR, path, erase_annot_node(ctx, none));
      node->u.var.var_annot_is_none = true;
      return node;
    }

    case STAG_EXPR_ASSIGN: {
      lift_node_t *path = erase_var_path(ctx, &e->u.assign.target);
      if (path == NULL) {
        return NULL;
      }
      lift_node_t *val = erase_expr(ctx, e->u.assign.value);
      if (val == NULL) {
        lift_node_free(path);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_ASSIGN, lift_ptr(lift_prod2(path, val)));
    }

    case STAG_EXPR_STORE: {
      lift_node_t *a = erase_expr(ctx, e->u.bin.a);
      if (a == NULL) {
        return NULL;
      }
      lift_node_t *b = erase_expr(ctx, e->u.bin.b);
      if (b == NULL) {
        lift_node_free(a);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_STORE, lift_ptr(lift_prod2(a, b)));
    }

    case STAG_EXPR_AT_OFFSET: {
      lift_node_t *pointer = erase_expr(ctx, e->u.bin.a);
      if (pointer == NULL) {
        return NULL;
      }
      lift_node_t *offset = erase_expr(ctx, e->u.bin.b);
      if (offset == NULL) {
        lift_node_free(pointer);
        return NULL;
      }
      lift_node_t *deref = lift_var1(STAG_LIFT_EXPR_DEREF, lift_ptr(pointer));
      lift_node_t *at =
          lift_var1(STAG_LIFT_EXPR_AT_OFFSET, lift_ptr(lift_prod2(deref, offset)));
      return lift_var1(STAG_LIFT_EXPR_ADDR, lift_ptr(at));
    }

    case STAG_EXPR_SEQ: {
      lift_node_t *a = erase_expr(ctx, e->u.bin.a);
      if (a == NULL) {
        return NULL;
      }
      lift_node_t *b = erase_expr(ctx, e->u.bin.b);
      if (b == NULL) {
        lift_node_free(a);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_SEQ, lift_ptr(lift_prod2(a, b)));
    }

    case STAG_EXPR_APP: {
      lift_node_t *a = erase_expr(ctx, e->u.bin.a);
      if (a == NULL) {
        return NULL;
      }
      lift_node_t *b = erase_expr(ctx, e->u.bin.b);
      if (b == NULL) {
        lift_node_free(a);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_APP, lift_ptr(lift_prod2(a, b)));
    }

    case STAG_EXPR_LET_MUT: {
      lift_node_t *body = erase_expr(ctx, e->u.let_mut.body);
      if (body == NULL) {
        return NULL;
      }
      size_t mark = erase_bind_idents(ctx, &e->u.let_mut.ident, 1U);
      lift_node_t *in_ = erase_expr(ctx, e->u.let_mut.in_);
      if (in_ == NULL) {
        erase_unbind(ctx, mark);
        lift_node_free(body);
        return NULL;
      }
      lift_node_t *name_node =
          lift_str(erase_binder_name(ctx, &e->u.let_mut.ident));
      erase_unbind(ctx, mark);
      return lift_var1(
          STAG_LIFT_EXPR_LET_MUT,
          lift_ptr(lift_prod4(name_node,
                              erase_annot_node(ctx, e->u.let_mut.annot),
                              body, in_)));
    }

    case STAG_EXPR_MARKED: {
      lift_node_t *inner = erase_expr(ctx, e->u.marked.inner);
      if (inner == NULL) {
        return NULL;
      }
      uint32_t cidx = STAG_LIFT_EXPR_STACK;
      switch (e->u.marked.marker) {
        case STAG_MARKER_STACK:   cidx = STAG_LIFT_EXPR_STACK;   break;
        case STAG_MARKER_EXCLAVE: cidx = STAG_LIFT_EXPR_EXCLAVE; break;
        case STAG_MARKER_REGION:  cidx = STAG_LIFT_EXPR_REGION;  break;
        case STAG_MARKER_NONTAIL: cidx = STAG_LIFT_EXPR_NONTAIL; break;
      }
      return lift_var1(cidx, lift_ptr(inner));
    }

    case STAG_EXPR_ANNOTATED: {
      lift_node_t *inner = erase_expr(ctx, e->u.annotated.inner);
      if (inner == NULL) {
        return NULL;
      }
      /* Fold (Var (path, none) : annot) -> Var (path, annot). */
      if (inner->kind == LIFT_NODE_VARIANT &&
          inner->u.var.case_idx == STAG_LIFT_EXPR_VAR &&
          inner->u.var.var_annot_is_none) {
        lift_node_free(inner->u.var.fields[1]);
        inner->u.var.fields[1] = erase_annot_node(ctx, e->u.annotated.annot);
        inner->u.var.var_annot_is_none = e->u.annotated.annot.ptr == NULL;
        return inner;
      }
      return lift_var1(
          STAG_LIFT_EXPR_ANNOTATED,
          lift_ptr(lift_prod2(inner,
                              erase_annot_node(ctx, e->u.annotated.annot))));
    }

    case STAG_EXPR_LET: {
      size_t mark_outer = erase_bind_idents(ctx, &e->u.let_.ident, 1U);
      size_t mark_inner =
          erase_bind_idents(ctx, e->u.let_.args, e->u.let_.num_args);

      lift_node_t *body = erase_expr(ctx, e->u.let_.body);
      if (body == NULL) {
        erase_unbind(ctx, mark_outer);
        return NULL;
      }

      uint32_t na = e->u.let_.num_args;
      lift_node_t **arg_nodes =
          (na > 0U) ? (lift_node_t **)xcalloc(na, sizeof(lift_node_t *))
                    : NULL;
      for (uint32_t i = 0; i < na; i++) {
        arg_nodes[i] = erase_binding(ctx, &e->u.let_.args[i],
                                     e->u.let_.annots, e->u.let_.num_annots);
      }
      lift_node_t *args_list = lift_list_from_array(arg_nodes, na);
      free(arg_nodes);

      erase_unbind(ctx, mark_inner);

      lift_node_t *in_ = erase_expr(ctx, e->u.let_.in_);
      if (in_ == NULL) {
        erase_unbind(ctx, mark_outer);
        lift_node_free(body);
        lift_node_free(args_list);
        return NULL;
      }

      lift_node_t *name_node =
          lift_str(erase_binder_name(ctx, &e->u.let_.ident));
      erase_unbind(ctx, mark_outer);

      return lift_var1(
          STAG_LIFT_EXPR_LET,
          lift_ptr(lift_prod6(name_node, lift_list_from_array(NULL, 0U),
                              args_list,
                              erase_annot_node(ctx, e->u.let_.result_annot),
                              body, in_)));
    }

    case STAG_EXPR_FUN: {
      size_t mark = erase_bind_idents(ctx, e->u.fun_.args, e->u.fun_.num_args);
      lift_node_t *body = erase_expr(ctx, e->u.fun_.body);
      if (body == NULL) {
        erase_unbind(ctx, mark);
        return NULL;
      }
      uint32_t na = e->u.fun_.num_args;
      lift_node_t **arg_nodes =
          (na > 0U) ? (lift_node_t **)xcalloc(na, sizeof(lift_node_t *))
                    : NULL;
      for (uint32_t i = 0; i < na; i++) {
        arg_nodes[i] = erase_binding(ctx, &e->u.fun_.args[i],
                                     e->u.fun_.annots, e->u.fun_.num_annots);
      }
      lift_node_t *args_list = lift_list_from_array(arg_nodes, na);
      free(arg_nodes);
      erase_unbind(ctx, mark);

      return lift_var1(STAG_LIFT_EXPR_FUN,
                       lift_ptr(lift_prod3(lift_list_from_array(NULL, 0U),
                                           args_list, body)));
    }

    case STAG_EXPR_SPLICE: {
      lift_node_t *code = erase_expr(ctx, e->u.splice.code);
      if (code == NULL) {
        return NULL;
      }
      lift_node_t *subs_opt = NULL;
      if (e->u.splice.subs.tag == STAG_SUBS_IMPLICIT) {
        uint32_t n = e->u.splice.subs.u.impl.count;
        const stag_str_t **resolved_locals =
            (n > 0U) ? (const stag_str_t **)xcalloc(n, sizeof(const stag_str_t *))
                     : NULL;
        bool renamed = false;
        for (uint32_t i = 0; i < n; i++) {
          const stag_implicit_entry_t *ent = &e->u.splice.subs.u.impl.entries[i];
          if (ent->provider == STAG_PROVIDER_LOCAL) {
            const stag_str_t *nm = erase_local_name(ctx, &ent->ident);
            if (nm == NULL) {
              free(resolved_locals);
              lift_node_free(code);
              return NULL;
            }
            resolved_locals[i] = nm;
            if (!str_equal(*nm, ent->key)) {
              renamed = true;
            }
          }
        }
        if (!renamed) {
          free(resolved_locals);
          subs_opt = lift_option_none();
        } else {
          lift_node_t **items =
              (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *))
                       : NULL;
          uint32_t out_n = 0;
          stag_annot_t none = {NULL};
          for (uint32_t i = 0; i < n; i++) {
            const stag_implicit_entry_t *ent =
                &e->u.splice.subs.u.impl.entries[i];
            lift_node_t *path = NULL;
            if (ent->provider == STAG_PROVIDER_LOCAL) {
              path = lift_path_name(*resolved_locals[i]);
            } else if (ent->provider == STAG_PROVIDER_TOPLEVEL) {
              path = lift_path_ref(ent->ref_ptr);
            } else {
              continue; /* Outside_quote. */
            }
            lift_node_t *var_expr =
                lift_var2(STAG_LIFT_EXPR_VAR, path, erase_annot_node(ctx, none));
            var_expr->u.var.var_annot_is_none = true;
            items[out_n++] =
                lift_prod2(lift_str(ent->key), lift_option_some(var_expr));
          }
          free(resolved_locals);
          lift_node_t *lst = lift_list_from_array(items, out_n);
          free(items);
          subs_opt = lift_option_some(lst);
        }
      } else {
        uint32_t n = e->u.splice.subs.u.expl.count;
        lift_node_t **items =
            (n > 0U) ? (lift_node_t **)xcalloc(n, sizeof(lift_node_t *)) : NULL;
        for (uint32_t i = 0; i < n; i++) {
          lift_node_t *sub_e = erase_expr(ctx, e->u.splice.subs.u.expl.exprs[i]);
          if (sub_e == NULL) {
            for (uint32_t j = 0; j < i; j++) {
              lift_node_free(items[j]);
            }
            free(items);
            lift_node_free(code);
            return NULL;
          }
          items[i] = lift_prod2(lift_str(e->u.splice.subs.u.expl.names[i]),
                                lift_option_some(sub_e));
        }
        lift_node_t *lst = lift_list_from_array(items, n);
        free(items);
        subs_opt = lift_option_some(lst);
      }
      /* {`expr : t; `subs : option[list[string * option[t]]]} -> sorted: expr, subs */
      return lift_var1(STAG_LIFT_EXPR_SPLICE,
                       lift_ptr(lift_prod2(code, subs_opt)));
    }

    case STAG_EXPR_QUOTE: {
      lift_node_t *body = erase_expr(ctx, e->u.viewpoint.body);
      if (body == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_QUOTE, lift_ptr(body));
    }

    case STAG_EXPR_VIEWPOINT:
      return erase_in_viewpoint(ctx, e->u.viewpoint.vp_id, e->u.viewpoint.ty_id,
                                e->u.viewpoint.body, (stag_ast_t *)e,
                                ctx->vp_id);

    case STAG_EXPR_TUPLE: {
      lift_node_t *lst = erase_expr_list(ctx, e->u.list.items, e->u.list.count);
      if (lst == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_TUPLE, lst);
    }

    case STAG_EXPR_ARRAY: {
      lift_node_t *lst = erase_expr_list(ctx, e->u.list.items, e->u.list.count);
      if (lst == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_ARRAY, lst);
    }

    case STAG_EXPR_INDEX: {
      lift_node_t *a = erase_expr(ctx, e->u.bin.a);
      if (a == NULL) {
        return NULL;
      }
      lift_node_t *b = erase_expr(ctx, e->u.bin.b);
      if (b == NULL) {
        lift_node_free(a);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_INDEX, lift_ptr(lift_prod2(a, b)));
    }

    case STAG_EXPR_INDEX_SET: {
      lift_node_t *a = erase_expr(ctx, e->u.tern.a);
      if (a == NULL) {
        return NULL;
      }
      lift_node_t *b = erase_expr(ctx, e->u.tern.b);
      if (b == NULL) {
        lift_node_free(a);
        return NULL;
      }
      lift_node_t *c = erase_expr(ctx, e->u.tern.c);
      if (c == NULL) {
        lift_node_free(a);
        lift_node_free(b);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_INDEX_SET, lift_ptr(lift_prod3(a, b, c)));
    }

    case STAG_EXPR_DEREF: {
      lift_node_t *inner = erase_expr(ctx, e->u.unary);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_DEREF, lift_ptr(inner));
    }

    case STAG_EXPR_YIELD: {
      lift_node_t *inner = erase_expr(ctx, e->u.unary);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_YIELD, lift_ptr(inner));
    }

    case STAG_EXPR_YIELD_FROM: {
      lift_node_t *child = erase_expr(ctx, e->u.bin.a);
      if (child == NULL) {
        return NULL;
      }
      lift_node_t *arg = erase_expr(ctx, e->u.bin.b);
      if (arg == NULL) {
        lift_node_free(child);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_YIELD_FROM,
                       lift_ptr(lift_prod2(child, arg)));
    }

    case STAG_EXPR_COROUTINE: {
      ident_vec_t pids;
      ident_vec_init(&pids);
      pat_collect_idents(e->u.coroutine.arg, &pids);
      size_t mark = erase_bind_idents(ctx, pids.items, pids.len);
      ident_vec_free(&pids);
      lift_node_t *body = erase_expr(ctx, e->u.coroutine.body);
      if (body == NULL) {
        erase_unbind(ctx, mark);
        return NULL;
      }
      lift_node_t *arg = erase_pat(ctx, e->u.coroutine.arg);
      erase_unbind(ctx, mark);
      if (arg == NULL) {
        lift_node_free(body);
        return NULL;
      }
      lift_node_t *ret =
          e->u.coroutine.ret_ty_ptr == NULL
              ? lift_option_none()
              : lift_option_some(lift_static_copy(e->u.coroutine.ret_ty_ptr));
      /* {`arg; `arg_annot; `body; `ret_annot; `unboxed_closure}, sorted. */
      lift_node_t *fields = lift_alloc(LIFT_NODE_PRODUCT);
      fields->u.prod.count = 5U;
      fields->u.prod.elems =
          (lift_node_t **)xmalloc(5U * sizeof(lift_node_t *));
      fields->u.prod.elems[0] = arg;
      fields->u.prod.elems[1] =
          erase_annot_node(ctx, e->u.coroutine.arg_annot);
      fields->u.prod.elems[2] = body;
      fields->u.prod.elems[3] = ret;
      fields->u.prod.elems[4] = lift_bool(e->u.coroutine.unboxed_closure);
      return lift_var1(STAG_LIFT_EXPR_COROUTINE, lift_ptr(fields));
    }

    case STAG_EXPR_ADDR: {
      lift_node_t *inner = erase_expr(ctx, e->u.unary);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_ADDR, lift_ptr(inner));
    }

    case STAG_EXPR_CONSTRUCT: {
      lift_node_t *args =
          erase_expr_list(ctx, e->u.construct.args, e->u.construct.count);
      if (args == NULL) {
        return NULL;
      }
      return lift_var2(STAG_LIFT_EXPR_CONSTRUCT,
                       lift_path_ref(e->u.construct.ctor_ref), args);
    }

    case STAG_EXPR_RECORD: {
      lift_node_t *fs = erase_field_exprs(ctx, e->u.record.field_refs,
                                          e->u.record.exprs, e->u.record.count);
      if (fs == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_RECORD, fs);
    }

    case STAG_EXPR_FIELD: {
      lift_node_t *inner = erase_expr(ctx, e->u.field.inner);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_FIELD,
                       lift_ptr(lift_prod2(inner,
                                           lift_path_ref(e->u.field.field_ref))));
    }

    case STAG_EXPR_RECORD_UPDATE: {
      lift_node_t *inner = erase_expr(ctx, e->u.record_update.inner);
      if (inner == NULL) {
        return NULL;
      }
      lift_node_t *fs = erase_field_exprs(ctx, e->u.record_update.field_refs,
                                          e->u.record_update.exprs,
                                          e->u.record_update.count);
      if (fs == NULL) {
        lift_node_free(inner);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_RECORD_UPDATE,
                       lift_ptr(lift_prod2(inner, fs)));
    }

    case STAG_EXPR_MATCH: {
      lift_node_t *scrut = erase_expr(ctx, e->u.match_.scrutinee);
      if (scrut == NULL) {
        return NULL;
      }
      uint32_t nc = e->u.match_.num_cases;
      uint32_t ne = e->u.match_.num_exn_cases;
      uint32_t total = nc + ne;
      lift_node_t **arms =
          (total > 0U) ? (lift_node_t **)xcalloc(total, sizeof(lift_node_t *))
                       : NULL;
      uint32_t filled = 0;
      for (uint32_t pass = 0; pass < 2U; pass++) {
        bool is_exn = (pass == 1U);
        const stag_match_case_t *src =
            is_exn ? e->u.match_.exn_cases : e->u.match_.cases;
        uint32_t count = is_exn ? ne : nc;
        for (uint32_t i = 0; i < count; i++) {
          ident_vec_t pids;
          ident_vec_init(&pids);
          pat_collect_idents(src[i].pat, &pids);
          size_t mark = erase_bind_idents(ctx, pids.items, pids.len);
          ident_vec_free(&pids);

          lift_node_t *body = erase_expr(ctx, src[i].body);
          if (body == NULL) {
            erase_unbind(ctx, mark);
            for (uint32_t j = 0; j < filled; j++) {
              lift_node_free(arms[j]);
            }
            free(arms);
            lift_node_free(scrut);
            return NULL;
          }
          lift_node_t *pat = erase_pat(ctx, src[i].pat);
          erase_unbind(ctx, mark);
          if (pat == NULL) {
            lift_node_free(body);
            for (uint32_t j = 0; j < filled; j++) {
              lift_node_free(arms[j]);
            }
            free(arms);
            lift_node_free(scrut);
            return NULL;
          }
          if (is_exn) {
            pat = lift_var1(STAG_LIFT_PAT_EXCEPTION, lift_ptr(pat));
          }
          arms[filled++] = lift_prod2(pat, body);
        }
      }
      lift_node_t *arms_list = lift_list_from_array(arms, total);
      free(arms);
      return lift_var1(STAG_LIFT_EXPR_MATCH,
                       lift_ptr(lift_prod2(scrut, arms_list)));
    }

    case STAG_EXPR_POLY_RECORD: {
      lift_node_t *fs = erase_labelled_exprs(ctx, e->u.poly_record.labels,
                                             e->u.poly_record.exprs,
                                             e->u.poly_record.count);
      if (fs == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_RECORD, fs);
    }

    case STAG_EXPR_POLY_FIELD: {
      lift_node_t *inner = erase_expr(ctx, e->u.poly_label.inner);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_FIELD,
                       lift_ptr(lift_prod2(inner,
                                           lift_str(e->u.poly_label.label))));
    }

    case STAG_EXPR_POLY_EXTEND: {
      lift_node_t *fs = erase_labelled_exprs(ctx, e->u.poly_extend.labels,
                                             e->u.poly_extend.exprs,
                                             e->u.poly_extend.count);
      if (fs == NULL) {
        return NULL;
      }
      lift_node_t *base = erase_expr(ctx, e->u.poly_extend.base);
      if (base == NULL) {
        lift_node_free(fs);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_EXTEND,
                       lift_ptr(lift_prod2(fs, base)));
    }

    case STAG_EXPR_POLY_RESTRICT: {
      lift_node_t *inner = erase_expr(ctx, e->u.poly_label.inner);
      if (inner == NULL) {
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_RESTRICT,
                       lift_ptr(lift_prod2(inner,
                                           lift_str(e->u.poly_label.label))));
    }

    case STAG_EXPR_POLY_UPDATE: {
      lift_node_t *inner = erase_expr(ctx, e->u.poly_update.inner);
      if (inner == NULL) {
        return NULL;
      }
      lift_node_t *fs = erase_labelled_exprs(ctx, e->u.poly_update.labels,
                                             e->u.poly_update.exprs,
                                             e->u.poly_update.count);
      if (fs == NULL) {
        lift_node_free(inner);
        return NULL;
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_UPDATE,
                       lift_ptr(lift_prod2(inner, fs)));
    }

    case STAG_EXPR_POLY_VARIANT: {
      lift_node_t *arg_opt = NULL;
      if (e->u.poly_variant.arg == NULL) {
        arg_opt = lift_option_none();
      } else {
        lift_node_t *arg = erase_expr(ctx, e->u.poly_variant.arg);
        if (arg == NULL) {
          return NULL;
        }
        arg_opt = lift_option_some(arg);
      }
      return lift_var1(STAG_LIFT_EXPR_POLY_VARIANT,
                       lift_ptr(lift_prod2(lift_str(e->u.poly_variant.tag),
                                           arg_opt)));
    }

    case STAG_EXPR_OFFSET: {
      uint32_t n = e->u.offset.count;
      lift_node_t **steps = (lift_node_t **)xcalloc(n, sizeof(lift_node_t *));
      for (uint32_t i = 0; i < n; i++) {
        steps[i] =
            e->u.offset.kinds[i] == STAG_OFFSET_STEP_FIELD
                ? lift_var1(STAG_LIFT_OFFSET_STEP_FIELD,
                            lift_path_ref(e->u.offset.field_refs[i]))
                : lift_var1(STAG_LIFT_OFFSET_STEP_POLY_FIELD,
                            lift_str(e->u.offset.labels[i]));
      }
      lift_node_t *list = lift_list_from_array(steps, n);
      free(steps);
      return lift_var1(STAG_LIFT_EXPR_OFFSET, list);
    }

    case STAG_EXPR_EXPECT:
      return lift_var1(STAG_LIFT_EXPR_EXPECT, lift_str(e->u.str));

    case STAG_EXPR_EXTERNAL:
      erase_set_inexpressible(
          ctx,
          "Stag.Code.erase: (\"An external is not code\" (symbol %.*s))",
          (int)e->u.str.len, e->u.str.data);
      return NULL;

    case STAG_EXPR_TYPE:
      return lift_var1(STAG_LIFT_EXPR_TYPE,
                       lift_static_copy(e->u.type_expr_ptr));

    case STAG_EXPR_ERROR:
      erase_set_reached(ctx);
      return NULL;

    case STAG_EXPR_PACK:
    case STAG_EXPR_PACKAGE_GET:
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_SET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT:
    case STAG_EXPR_FRESH_EXN:
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT:
      erase_set_inexpressible(
          ctx,
          "Stag.Code.erase: \"A first-class module operation cannot be erased "
          "to syntax\"");
      return NULL;
  }
  stag_rt_fatal("erase_expr: invalid expr tag");
}

static void erase_ctx_destroy(erase_ctx_t *ctx) {
  erase_unbind(ctx, 0U);
  free(ctx->trail);
  str_set_free(&ctx->taken);
  scope_map_free(&ctx->scopes);
  ident_str_map_free(&ctx->names);
  str_idents_map_free(&ctx->named);
  free(ctx->err_msg);
}

/* =========================================================================
 * Layout Descriptor Parser & GC-Safe Lift Writer
 * ========================================================================= */

typedef struct {
  uint32_t byte_offset;
  uint32_t ty_id;
} lift_field_desc_t;

typedef struct {
  uint32_t num_zero_ptr_offsets;
  uint32_t *zero_ptr_offsets;
  stag_lift_disc_kind_t disc_kind;
  uint32_t disc_offset;
  uint64_t disc_val;
  uint32_t num_fields;
  lift_field_desc_t *fields;
} lift_case_desc_t;

typedef struct {
  stag_lift_ty_kind_t kind;
  union {
    struct {
      uint32_t bytes;
    } static_copy;
    struct {
      uint32_t elem_ty_id;
      uint32_t elem_bytes;
      uint32_t elem_bitmap_words;
      uint64_t *elem_bitmap;
    } indir; /* BOX, PTR */
    struct {
      uint32_t num_fields;
      lift_field_desc_t *fields;
    } prod;
    struct {
      uint32_t num_cases;
      lift_case_desc_t *cases;
    } var;
  } u;
} lift_ty_desc_t;

typedef struct {
  uint32_t num_types;
  uint32_t root_expr_ty_id;
  uint32_t root_bytes;
  uint32_t root_bitmap_words;
  uint64_t *root_bitmap;
  lift_ty_desc_t *types;
} lift_layout_t;

static void lift_layout_free(lift_layout_t *l) {
  free(l->root_bitmap);
  for (uint32_t i = 0; i < l->num_types; i++) {
    if (l->types[i].kind == STAG_LIFT_TY_BOX ||
        l->types[i].kind == STAG_LIFT_TY_PTR) {
      free(l->types[i].u.indir.elem_bitmap);
    } else if (l->types[i].kind == STAG_LIFT_TY_PRODUCT) {
      free(l->types[i].u.prod.fields);
    } else if (l->types[i].kind == STAG_LIFT_TY_VARIANT) {
      for (uint32_t c = 0; c < l->types[i].u.var.num_cases; c++) {
        free(l->types[i].u.var.cases[c].zero_ptr_offsets);
        free(l->types[i].u.var.cases[c].fields);
      }
      free(l->types[i].u.var.cases);
    }
  }
  free(l->types);
  memset(l, 0, sizeof(*l));
}

static uint64_t *bin_bitmap(bin_reader_t *r,
                            const char *where,
                            uint32_t *out_words) {
  uint32_t n = bin_u32(r, where);
  if ((size_t)n > (r->len - r->pos) / sizeof(uint64_t)) {
    stag_rt_fatal("%s: bitmap word count %" PRIu32
                  " exceeds remaining %zu bytes",
                  where, n, r->len - r->pos);
  }
  *out_words = n;
  if (n == 0U) {
    return NULL;
  }
  uint64_t *bm = (uint64_t *)xcalloc(n, sizeof(uint64_t));
  for (uint32_t i = 0U; i < n; i++) {
    bm[i] = bin_u64(r, where);
  }
  return bm;
}

static void parse_layout_desc(const void *bytes,
                              uint64_t len,
                              lift_layout_t *out) {
  const char *where = "stag_rt_code_erase(layout_desc)";
  if (bytes == NULL || len == 0ULL) {
    stag_rt_fatal("%s: empty layout_desc", where);
  }
  bin_reader_t r;
  r.data = (const uint8_t *)bytes;
  r.len = (size_t)len;
  r.pos = 0;
  r.static_ptrs = NULL;
  r.is_template = false;

  memset(out, 0, sizeof(*out));
  out->num_types = bin_u32(&r, where);
  out->root_expr_ty_id = bin_u32(&r, where);
  out->root_bytes = bin_u32(&r, where);
  out->root_bitmap = bin_bitmap(&r, where, &out->root_bitmap_words);
  if (out->num_types == 0U || out->root_expr_ty_id >= out->num_types) {
    stag_rt_fatal("%s: invalid root_expr_ty_id %" PRIu32 " (num_types=%" PRIu32 ")",
                  where, out->root_expr_ty_id, out->num_types);
  }
  if ((size_t)out->num_types > r.len - r.pos) {
    stag_rt_fatal("%s: num_types %" PRIu32 " exceeds remaining %zu bytes",
                  where, out->num_types, r.len - r.pos);
  }
  out->types = (lift_ty_desc_t *)xcalloc(out->num_types, sizeof(lift_ty_desc_t));

  for (uint32_t i = 0; i < out->num_types; i++) {
    uint8_t kind = bin_u8(&r, where);
    lift_ty_desc_t *td = &out->types[i];
    td->kind = (stag_lift_ty_kind_t)kind;
    switch (kind) {
      case STAG_LIFT_TY_UNIT:
      case STAG_LIFT_TY_INT:
      case STAG_LIFT_TY_BOOL:
      case STAG_LIFT_TY_CHAR:
      case STAG_LIFT_TY_STRING:
      case STAG_LIFT_TY_RAW_PTR:
      case STAG_LIFT_TY_SEALED_EXPR:
        break;
      case STAG_LIFT_TY_STATIC_COPY:
        td->u.static_copy.bytes = bin_u32(&r, where);
        break;
      case STAG_LIFT_TY_BOX:
      case STAG_LIFT_TY_PTR: {
        td->u.indir.elem_ty_id = bin_u32(&r, where);
        td->u.indir.elem_bytes = bin_u32(&r, where);
        td->u.indir.elem_bitmap =
            bin_bitmap(&r, where, &td->u.indir.elem_bitmap_words);
        if (td->u.indir.elem_ty_id >= out->num_types) {
          stag_rt_fatal("%s: type %" PRIu32 " invalid elem_ty_id %" PRIu32,
                        where, i, td->u.indir.elem_ty_id);
        }
        uint64_t size_words = ((uint64_t)td->u.indir.elem_bytes + 7ULL) / 8ULL;
        uint64_t ptrdata = bitmap_ptrdata_words(td->u.indir.elem_bitmap,
                                                td->u.indir.elem_bitmap_words);
        if (size_words > STAG_HEADER_MAX_SIZE_WORDS ||
            ptrdata > size_words ||
            (ptrdata > 0ULL && (td->u.indir.elem_bytes % 8U) != 0U)) {
          stag_rt_fatal("%s: type %" PRIu32 " invalid block descriptor "
                        "(bytes=%" PRIu32 ", ptrdata=%" PRIu64 ")",
                        where, i, td->u.indir.elem_bytes, ptrdata);
        }
        break;
      }
      case STAG_LIFT_TY_PRODUCT: {
        uint32_t nf = bin_count(&r, where);
        td->u.prod.num_fields = nf;
        if (nf > 0U) {
          td->u.prod.fields =
              (lift_field_desc_t *)xcalloc(nf, sizeof(lift_field_desc_t));
          for (uint32_t f = 0; f < nf; f++) {
            td->u.prod.fields[f].byte_offset = bin_u32(&r, where);
            td->u.prod.fields[f].ty_id = bin_u32(&r, where);
            if (td->u.prod.fields[f].ty_id >= out->num_types) {
              stag_rt_fatal("%s: product %" PRIu32 " invalid field ty_id %" PRIu32,
                            where, i, td->u.prod.fields[f].ty_id);
            }
          }
        }
        break;
      }
      case STAG_LIFT_TY_VARIANT: {
        uint32_t nc = bin_count(&r, where);
        td->u.var.num_cases = nc;
        if (nc > 0U) {
          td->u.var.cases =
              (lift_case_desc_t *)xcalloc(nc, sizeof(lift_case_desc_t));
          for (uint32_t c = 0; c < nc; c++) {
            lift_case_desc_t *cd = &td->u.var.cases[c];
            uint32_t nz = bin_count(&r, where);
            if ((size_t)nz > (r.len - r.pos) / sizeof(uint32_t)) {
              stag_rt_fatal("%s: variant %" PRIu32 " case %" PRIu32
                            " zero_ptr_offsets count %" PRIu32
                            " exceeds remaining %zu bytes",
                            where, i, c, nz, r.len - r.pos);
            }
            cd->num_zero_ptr_offsets = nz;
            if (nz > 0U) {
              cd->zero_ptr_offsets =
                  (uint32_t *)xcalloc(nz, sizeof(uint32_t));
              for (uint32_t z = 0U; z < nz; z++) {
                cd->zero_ptr_offsets[z] = bin_u32(&r, where);
              }
            }
            uint8_t dk = bin_u8(&r, where);
            if (dk > STAG_LIFT_DISC_PTR) {
              stag_rt_fatal("%s: variant %" PRIu32 " case %" PRIu32 " invalid disc_kind %u",
                            where, i, c, (unsigned)dk);
            }
            cd->disc_kind = (stag_lift_disc_kind_t)dk;
            cd->disc_offset = bin_u32(&r, where);
            cd->disc_val = bin_u64(&r, where);
            uint32_t nf = bin_count(&r, where);
            cd->num_fields = nf;
            if (nf > 0U) {
              cd->fields =
                  (lift_field_desc_t *)xcalloc(nf, sizeof(lift_field_desc_t));
              for (uint32_t f = 0; f < nf; f++) {
                cd->fields[f].byte_offset = bin_u32(&r, where);
                cd->fields[f].ty_id = bin_u32(&r, where);
                if (cd->fields[f].ty_id >= out->num_types) {
                  stag_rt_fatal("%s: variant %" PRIu32 " case %" PRIu32
                                " invalid field ty_id %" PRIu32,
                                where, i, c, cd->fields[f].ty_id);
                }
              }
            }
          }
        }
        break;
      }
      default:
        stag_rt_fatal("%s: invalid type kind %u at ty_id %" PRIu32,
                      where, (unsigned)kind, i);
    }
  }
  if (r.pos != r.len) {
    stag_rt_fatal("%s: trailing bytes (%zu of %zu)", where, r.pos, r.len);
  }
}

static void stag_lift_write(stag_rt_t *rt,
                            const lift_layout_t *layout,
                            uint32_t ty_id,
                            const lift_node_t *node,
                            char *dst) {
  const lift_ty_desc_t *td = &layout->types[ty_id];
  switch (td->kind) {
    case STAG_LIFT_TY_UNIT:
      if (node->kind != LIFT_NODE_UNIT) {
        stag_rt_fatal("stag_lift_write: expected UNIT, got node kind %u",
                      (unsigned)node->kind);
      }
      break;

    case STAG_LIFT_TY_INT:
      if (node->kind != LIFT_NODE_INT) {
        stag_rt_fatal("stag_lift_write: expected INT, got node kind %u",
                      (unsigned)node->kind);
      }
      memcpy(dst, &node->u.i64, sizeof(int64_t));
      break;

    case STAG_LIFT_TY_BOOL:
      if (node->kind != LIFT_NODE_BOOL) {
        stag_rt_fatal("stag_lift_write: expected BOOL, got node kind %u",
                      (unsigned)node->kind);
      }
      memcpy(dst, &node->u.u8, sizeof(uint8_t));
      break;

    case STAG_LIFT_TY_CHAR:
      if (node->kind != LIFT_NODE_CHAR) {
        stag_rt_fatal("stag_lift_write: expected CHAR, got node kind %u",
                      (unsigned)node->kind);
      }
      memcpy(dst, &node->u.u8, sizeof(uint8_t));
      break;

    case STAG_LIFT_TY_STRING: {
      if (node->kind != LIFT_NODE_STRING) {
        stag_rt_fatal("stag_lift_write: expected STRING, got node kind %u",
                      (unsigned)node->kind);
      }
      void *str = stag_rt_string_alloc(rt, node->u.str.data, (size_t)node->u.str.len);
      memcpy(dst, &str, sizeof(void *));
      break;
    }

    case STAG_LIFT_TY_RAW_PTR:
      if (node->kind != LIFT_NODE_RAW_PTR) {
        stag_rt_fatal("stag_lift_write: expected RAW_PTR, got node kind %u",
                      (unsigned)node->kind);
      }
      memcpy(dst, &node->u.ptr, sizeof(void *));
      break;

    case STAG_LIFT_TY_SEALED_EXPR: {
      if (node->kind != LIFT_NODE_SEALED_EXPR) {
        stag_rt_fatal("stag_lift_write: expected SEALED_EXPR, got node kind %u",
                      (unsigned)node->kind);
      }
      stag_ast_t *ast = node->u.sealed.ast;
      ast->refcount++;
      void *h = alloc_code_handle(rt, ast, node->u.sealed.vp_id,
                                  code_loc_ref(node->u.sealed.loc));
      memcpy(dst, &h, sizeof(void *));
      break;
    }

    case STAG_LIFT_TY_STATIC_COPY: {
      if (node->kind != LIFT_NODE_STATIC_COPY) {
        stag_rt_fatal("stag_lift_write: expected STATIC_COPY, got node kind %u",
                      (unsigned)node->kind);
      }
      uint32_t nb = td->u.static_copy.bytes;
      if (nb > 0U && node->u.ptr == NULL) {
        stag_rt_fatal("stag_lift_write: NULL static_copy source");
      }
      if (nb > 0U) {
        memcpy(dst, node->u.ptr, (size_t)nb);
      }
      break;
    }

    case STAG_LIFT_TY_BOX:
    case STAG_LIFT_TY_PTR: {
      lift_node_kind_t expected = (td->kind == STAG_LIFT_TY_BOX)
                                      ? LIFT_NODE_BOX
                                      : LIFT_NODE_PTR;
      if (node->kind != expected) {
        stag_rt_fatal("stag_lift_write: expected %s, got node kind %u",
                      (td->kind == STAG_LIFT_TY_BOX) ? "BOX" : "PTR",
                      (unsigned)node->kind);
      }
      uint64_t hdr = quote_make_fixed_header(
          rt, td->u.indir.elem_bytes, td->u.indir.elem_bitmap,
          td->u.indir.elem_bitmap_words, "stag_lift_write");
      void *blk = stag_rt_gc_alloc(rt, hdr);
      memcpy(dst, &blk, sizeof(void *));
      void **slot = stag_rt_shadow_push(rt, 1U);
      slot[0] = blk;
      stag_lift_write(rt, layout, td->u.indir.elem_ty_id,
                      node->u.child, (char *)blk);
      stag_rt_shadow_pop(rt, 1U);
      break;
    }

    case STAG_LIFT_TY_PRODUCT: {
      if (node->kind != LIFT_NODE_PRODUCT) {
        stag_rt_fatal("stag_lift_write: expected PRODUCT, got node kind %u",
                      (unsigned)node->kind);
      }
      if (node->u.prod.count != td->u.prod.num_fields) {
        stag_rt_fatal("stag_lift_write: product arity mismatch (node %" PRIu32
                      ", layout %" PRIu32 ")",
                      node->u.prod.count, td->u.prod.num_fields);
      }
      for (uint32_t i = 0; i < td->u.prod.num_fields; i++) {
        const lift_field_desc_t *f = &td->u.prod.fields[i];
        char *child = (dst != NULL) ? (dst + f->byte_offset) : NULL;
        stag_lift_write(rt, layout, f->ty_id, node->u.prod.elems[i], child);
      }
      break;
    }

    case STAG_LIFT_TY_VARIANT: {
      if (node->kind != LIFT_NODE_VARIANT) {
        stag_rt_fatal("stag_lift_write: expected VARIANT, got node kind %u",
                      (unsigned)node->kind);
      }
      uint32_t cidx = node->u.var.case_idx;
      if (cidx >= td->u.var.num_cases) {
        stag_rt_fatal("stag_lift_write: variant case %" PRIu32
                      " out of range (num_cases=%" PRIu32 ")",
                      cidx, td->u.var.num_cases);
      }
      const lift_case_desc_t *cd = &td->u.var.cases[cidx];
      if (node->u.var.num_fields != cd->num_fields) {
        stag_rt_fatal("stag_lift_write: variant case %" PRIu32
                      " arity mismatch (node %" PRIu32 ", layout %" PRIu32 ")",
                      cidx, node->u.var.num_fields, cd->num_fields);
      }
      /* Write_plan order: 1. zero ptrs -> 2. fill fields -> 3. write discriminant. */
      for (uint32_t z = 0U; z < cd->num_zero_ptr_offsets; z++) {
        void *null_p = NULL;
        memcpy(dst + cd->zero_ptr_offsets[z], &null_p, sizeof(void *));
      }
      for (uint32_t i = 0; i < cd->num_fields; i++) {
        const lift_field_desc_t *f = &cd->fields[i];
        char *child = (dst != NULL) ? (dst + f->byte_offset) : NULL;
        stag_lift_write(rt, layout, f->ty_id, node->u.var.fields[i], child);
      }
      switch (cd->disc_kind) {
        case STAG_LIFT_DISC_NONE:
          break;
        case STAG_LIFT_DISC_U8: {
          uint8_t v = (uint8_t)cd->disc_val;
          memcpy(dst + cd->disc_offset, &v, sizeof(v));
          break;
        }
        case STAG_LIFT_DISC_U16: {
          uint16_t v = (uint16_t)cd->disc_val;
          memcpy(dst + cd->disc_offset, &v, sizeof(v));
          break;
        }
        case STAG_LIFT_DISC_U32: {
          uint32_t v = (uint32_t)cd->disc_val;
          memcpy(dst + cd->disc_offset, &v, sizeof(v));
          break;
        }
        case STAG_LIFT_DISC_U64: {
          uint64_t v = cd->disc_val;
          memcpy(dst + cd->disc_offset, &v, sizeof(v));
          break;
        }
        case STAG_LIFT_DISC_PTR: {
          void *p = (void *)(uintptr_t)cd->disc_val;
          memcpy(dst + cd->disc_offset, &p, sizeof(void *));
          break;
        }
      }
      break;
    }
  }
}

static void code_erase_impl(stag_rt_t *rt,
                            void *code_handle,
                            const void *layout_desc, uint64_t layout_desc_len,
                            const void *layout_static_ptrs,
                            const char *loc,
                            void *dst,
                            const void *seal_table,
                            int64_t caller_vp_id,
                            uint64_t root_ty_id) {
  stag_rt_require(rt, "stag_rt_code_erase");
  const stag_code_t *code = unwrap_code_handle(code_handle, "stag_rt_code_erase");
  stag_ast_t *ast = code->ast;

  erase_ctx_t ctx;
  memset(&ctx, 0, sizeof(ctx));
  str_set_init(&ctx.taken);
  scope_map_init(&ctx.scopes);
  ident_str_map_init(&ctx.names);
  str_idents_map_init(&ctx.named);
  ctx.rt = rt;
  ctx.vp_id = code->vp_id;
  ctx.loc = code->loc;
  ctx.seal_table = seal_table;
  ctx.caller_vp_id = caller_vp_id;
  if (layout_static_ptrs != NULL) {
    void *const *lsp = (void *const *)layout_static_ptrs;
    ctx.annot_none_ptr = lsp[STAG_LAYOUT_STATIC_ANNOT_NONE];
  }

  /* Pass 1 & 2: collect taken names and binder scopes (no GC allocations). */
  uses_t top_uses = erase_analyze(&ctx, ast);
  uses_free(&top_uses);

  /* Pass 3: capture-avoiding erasure to pure C lift tree (no GC allocations). */
  lift_node_t *root =
      code->vp_id == STAG_NO_VIEWPOINT
          ? erase_expr(&ctx, ast)
          : erase_in_viewpoint(&ctx, code->vp_id, (uint32_t)root_ty_id, ast,
                               ast, code->vp_id);
  if (root == NULL) {
    erase_err_kind_t ek = ctx.err_kind;
    char *msg = ctx.err_msg;
    ctx.err_msg = NULL;
    erase_ctx_destroy(&ctx);
    if (ek == ERASE_REACHED_ERROR) {
      free(msg);
      stag_rt_reached_error(rt, loc);
    }
    stag_rt_runtime_error(rt, loc, msg);
  }
  erase_ctx_destroy(&ctx);

  /* Parse layout_desc and lift into a shadow-rooted staging frame. */
  lift_layout_t layout;
  parse_layout_desc(layout_desc, layout_desc_len, &layout);

  if (layout.root_bytes > 0U && dst == NULL) {
    lift_layout_free(&layout);
    lift_node_free(root);
    stag_rt_fatal("stag_rt_code_erase: dst is NULL");
  }

  if (layout.root_bytes > 0U) {
    uint64_t root_hdr = quote_make_fixed_header(
        rt, layout.root_bytes, layout.root_bitmap, layout.root_bitmap_words,
        "stag_rt_code_erase");
    char *staging = (char *)stag_rt_shadow_push_frame(rt, root_hdr);
    stag_lift_write(rt, &layout, layout.root_expr_ty_id, root, staging);
    memcpy(dst, staging, (size_t)layout.root_bytes);
    stag_rt_shadow_pop_frame(rt);
  } else {
    stag_lift_write(rt, &layout, layout.root_expr_ty_id, root, NULL);
  }
  lift_layout_free(&layout);
  lift_node_free(root);
}

#ifndef STAG_QUOTE_STANDALONE
void stag_rt_code_erase(stag_rt_t *rt,
                        void *code_handle,
                        const void *layout_desc, uint64_t layout_desc_len,
                        const void *layout_static_ptrs,
                        const char *loc,
                        void *dst,
                        const void *seal_table,
                        int64_t caller_vp_id,
                        uint64_t root_ty_id) {
  code_erase_impl(rt, code_handle, layout_desc, layout_desc_len,
                  layout_static_ptrs, loc, dst,
                  seal_table, caller_vp_id, root_ty_id);
}
#endif

void stag_code_erase(void *code_handle,
                     const void *layout_desc, uint64_t layout_desc_len,
                     const void *layout_static_ptrs,
                     const char *loc,
                     void *dst,
                     const void *seal_table,
                     int64_t caller_vp_id,
                     uint64_t root_ty_id) {
  code_erase_impl(stag_rt_require_default("stag_code_erase"),
                  code_handle, layout_desc, layout_desc_len,
                  layout_static_ptrs, loc, dst,
                  seal_table, caller_vp_id, root_ty_id);
}

/* =========================================================================
 * Direct Typed-AST Serialization for Stag.Code.run (JIT)
 * ========================================================================= */

/* Distinct pointers in first-occurrence order, each with its index. */
typedef struct {
  const void **slots;
  uint32_t *slot_idx;
  size_t slots_cap;
  const void **items;
  size_t len;
  size_t items_cap;
} ser_ptr_table_t;

typedef struct {
  uint64_t orig_stamp;
  stag_str_t name;
  uint64_t canon_idx;
  bool occupied;
} ser_ident_slot_t;

typedef struct {
  uint8_t *buf;
  size_t len;
  size_t cap;
  /* The code's reference array. */
  ser_ptr_table_t refs;
  /* The instances whose types the code's nodes have. */
  ser_ptr_table_t tys;
  /* The capture table: each capture with the ident it is written as. */
  ser_ptr_table_t caps;
  ser_ident_slot_t *ident_slots;
  size_t ident_slots_cap;
  size_t idents_len;
  bool reached_error;
} ser_ctx_t;

static void ser_reserve(ser_ctx_t *ctx, size_t extra) {
  if (ctx->len + extra <= ctx->cap) {
    return;
  }
  size_t next = ctx->cap == 0U ? 256U : ctx->cap * 2U;
  while (next < ctx->len + extra) {
    next *= 2U;
  }
  ctx->buf = (uint8_t *)xrealloc(ctx->buf, next);
  ctx->cap = next;
}

static void ser_u8(ser_ctx_t *ctx, uint8_t v) {
  ser_reserve(ctx, 1U);
  ctx->buf[ctx->len++] = v;
}

static void ser_u32(ser_ctx_t *ctx, uint32_t v) {
  ser_reserve(ctx, 4U);
  ctx->buf[ctx->len++] = (uint8_t)(v & 0xFFU);
  ctx->buf[ctx->len++] = (uint8_t)((v >> 8) & 0xFFU);
  ctx->buf[ctx->len++] = (uint8_t)((v >> 16) & 0xFFU);
  ctx->buf[ctx->len++] = (uint8_t)((v >> 24) & 0xFFU);
}

static void ser_i32(ser_ctx_t *ctx, int32_t v) {
  ser_u32(ctx, (uint32_t)v);
}

static void ser_u64(ser_ctx_t *ctx, uint64_t v) {
  ser_reserve(ctx, 8U);
  for (int i = 0; i < 8; i++) {
    ctx->buf[ctx->len++] = (uint8_t)((v >> (i * 8)) & 0xFFU);
  }
}

static void ser_i64(ser_ctx_t *ctx, int64_t v) {
  ser_u64(ctx, (uint64_t)v);
}

/* Serializes the address of an immortal static object (Decl_ref, Annot, or
   Type_expr emitted by Static_lift into the host binary's static data). The
   JIT session decodes these addresses through its static-symbol maps, so
   non-immortal (GC heap or stack) objects must never be serialized here. */
static void ser_ptr_table_free(ser_ptr_table_t *t);
static uint32_t ser_ptr_table_intern(ser_ptr_table_t *t, const void *p,
                                     bool *fresh);

static void ser_ptr(ser_ctx_t *ctx, const void *p) {
  if (p == NULL || ((uintptr_t)p & 1U) != 0U ||
      stag_header_color(stag_header_load(p)) != STAG_COLOR_IMMORTAL) {
    stag_rt_fatal("ser_ptr: expected immortal static object");
  }
  bool fresh = false;
  ser_u32(ctx, ser_ptr_table_intern(&ctx->refs, p, &fresh));
}

static void ser_ty_ref(ser_ctx_t *ctx, const stag_ty_ref_t *ty) {
  if (ty->tys == NULL) {
    stag_rt_fatal("ser_ty_ref: a node without types");
  }
  bool fresh = false;
  ser_u32(ctx, ser_ptr_table_intern(&ctx->tys, ty->tys, &fresh));
  ser_u32(ctx, ty->entry);
}

static void ser_str(ser_ctx_t *ctx, stag_str_t s) {
  ser_u32(ctx, s.len);
  if (s.len > 0U) {
    ser_reserve(ctx, (size_t)s.len);
    memcpy(ctx->buf + ctx->len, s.data, (size_t)s.len);
    ctx->len += (size_t)s.len;
  }
}

static void ser_code_loc(ser_ctx_t *ctx, const code_loc_t *loc) {
  ser_str(ctx, loc->file);
  ser_u32(ctx, loc->start_line);
  ser_u32(ctx, loc->start_col);
  ser_u32(ctx, loc->start_offset);
  ser_u32(ctx, loc->stop_line);
  ser_u32(ctx, loc->stop_col);
  ser_u32(ctx, loc->stop_offset);
}

static uint64_t ser_u64_hash(uint64_t v) {
  uint64_t z = v + UINT64_C(0x9E3779B97F4A7C15);
  z = (z ^ (z >> 30)) * UINT64_C(0xBF58476D1CE4E5B9);
  z = (z ^ (z >> 27)) * UINT64_C(0x94D049BB133111EB);
  return z ^ (z >> 31);
}

static void ser_ptr_table_rehash(ser_ptr_table_t *t, size_t new_cap) {
  const void **slots = (const void **)xcalloc(new_cap, sizeof(void *));
  uint32_t *slot_idx = (uint32_t *)xcalloc(new_cap, sizeof(uint32_t));
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < t->slots_cap; i++) {
    if (t->slots[i] == NULL) continue;
    size_t s = (size_t)(ser_u64_hash((uint64_t)(uintptr_t)t->slots[i]) & mask);
    while (slots[s] != NULL) {
      s = (s + 1U) & mask;
    }
    slots[s] = t->slots[i];
    slot_idx[s] = t->slot_idx[i];
  }
  free(t->slots);
  free(t->slot_idx);
  t->slots = slots;
  t->slot_idx = slot_idx;
  t->slots_cap = new_cap;
}

/* Its index, and whether it is new. */
static uint32_t ser_ptr_table_intern(ser_ptr_table_t *t, const void *p,
                                     bool *fresh) {
  if (t->slots_cap == 0U) {
    ser_ptr_table_rehash(t, 8U);
  } else if ((t->len + 1U) * 2U > t->slots_cap) {
    ser_ptr_table_rehash(t, t->slots_cap * 2U);
  }
  size_t mask = t->slots_cap - 1U;
  size_t s = (size_t)(ser_u64_hash((uint64_t)(uintptr_t)p) & mask);
  while (t->slots[s] != NULL) {
    if (t->slots[s] == p) {
      *fresh = false;
      return t->slot_idx[s];
    }
    s = (s + 1U) & mask;
  }
  if (t->len == t->items_cap) {
    t->items_cap = t->items_cap == 0U ? 4U : t->items_cap * 2U;
    t->items = (const void **)xrealloc(t->items, t->items_cap * sizeof(void *));
  }
  uint32_t index = (uint32_t)t->len;
  t->items[t->len++] = p;
  t->slots[s] = p;
  t->slot_idx[s] = index;
  *fresh = true;
  return index;
}

static bool ser_ptr_table_find(const ser_ptr_table_t *t, const void *p,
                               uint32_t *out_idx) {
  if (t->slots_cap == 0U) {
    return false;
  }
  size_t mask = t->slots_cap - 1U;
  size_t s = (size_t)(ser_u64_hash((uint64_t)(uintptr_t)p) & mask);
  while (t->slots[s] != NULL) {
    if (t->slots[s] == p) {
      *out_idx = t->slot_idx[s];
      return true;
    }
    s = (s + 1U) & mask;
  }
  return false;
}

static void ser_ptr_table_free(ser_ptr_table_t *t) {
  free(t->slots);
  free(t->slot_idx);
  free(t->items);
}

static uint64_t ser_ident_hash(uint64_t stamp, stag_str_t name) {
  return ser_u64_hash(stamp) ^ str_hash(name);
}

static void ser_ident_rehash(ser_ctx_t *ctx, size_t new_cap) {
  ser_ident_slot_t *old = ctx->ident_slots;
  size_t old_cap = ctx->ident_slots_cap;
  ser_ident_slot_t *slots =
      (ser_ident_slot_t *)xcalloc(new_cap, sizeof(ser_ident_slot_t));
  size_t mask = new_cap - 1U;
  for (size_t i = 0; i < old_cap; i++) {
    if (!old[i].occupied) continue;
    size_t idx = (size_t)(ser_ident_hash(old[i].orig_stamp, old[i].name) & mask);
    while (slots[idx].occupied) {
      idx = (idx + 1U) & mask;
    }
    slots[idx] = old[i];
  }
  free(old);
  ctx->ident_slots = slots;
  ctx->ident_slots_cap = new_cap;
}

static uint64_t ser_canon_stamp(ser_ctx_t *ctx, const stag_ident_t *id) {
  if (ctx->ident_slots_cap == 0U) {
    ser_ident_rehash(ctx, 16U);
  } else if ((ctx->idents_len + 1U) * 2U > ctx->ident_slots_cap) {
    ser_ident_rehash(ctx, ctx->ident_slots_cap * 2U);
  }
  size_t mask = ctx->ident_slots_cap - 1U;
  size_t idx = (size_t)(ser_ident_hash(id->stamp, id->name) & mask);
  while (ctx->ident_slots[idx].occupied) {
    if (ctx->ident_slots[idx].orig_stamp == id->stamp &&
        str_equal(ctx->ident_slots[idx].name, id->name)) {
      return ctx->ident_slots[idx].canon_idx;
    }
    idx = (idx + 1U) & mask;
  }
  /* From 1, as Code_wire.Writer numbers. */
  uint64_t canon = (uint64_t)++ctx->idents_len;
  ctx->ident_slots[idx].orig_stamp = id->stamp;
  ctx->ident_slots[idx].name = id->name;
  ctx->ident_slots[idx].canon_idx = canon;
  ctx->ident_slots[idx].occupied = true;
  return canon;
}

static void ser_ident(ser_ctx_t *ctx, const stag_ident_t *id) {
  ser_u64(ctx, ser_canon_stamp(ctx, id));
  ser_str(ctx, id->name);
  ser_i32(ctx, id->level);
}

static void ser_annot(ser_ctx_t *ctx, const stag_annot_t *a) {
  if (a->ptr == NULL) {
    ser_u32(ctx, STAG_STATIC_PTR_NONE);
  } else {
    ser_ptr(ctx, a->ptr);
  }
}

static void ser_lit(ser_ctx_t *ctx, const stag_lit_t *l) {
  ser_u8(ctx, (uint8_t)l->tag);
  switch (l->tag) {
    case STAG_LIT_INT:
      ser_i64(ctx, l->u.i64);
      break;
    case STAG_LIT_BOOL:
    case STAG_LIT_CHAR:
      ser_u8(ctx, l->u.u8);
      break;
    case STAG_LIT_STRING:
      ser_str(ctx, l->u.str);
      break;
    case STAG_LIT_UNIT:
      break;
  }
}

/* A capture is written as an ident of its own, numbered at its first
 * occurrence, whatever ident refers to it: two splices of one template have
 * captures of the same template ident. Sub-captures of a polymorphic capture
 * are interned before it so every sub-capture index points backward. */
static uint32_t ser_intern_capture(ser_ctx_t *ctx, stag_capture_t *cap) {
  uint32_t existing = 0U;
  if (ser_ptr_table_find(&ctx->caps, cap, &existing)) {
    return existing;
  }
  if (cap->kind == STAG_CAPTURE_POLY) {
    for (uint32_t j = 0; j < cap->u.poly.num_subs; j++) {
      (void)ser_intern_capture(ctx, cap->u.poly.subs[j]);
    }
  }
  bool fresh = false;
  return ser_ptr_table_intern(&ctx->caps, cap, &fresh);
}

static void ser_capture(ser_ctx_t *ctx, stag_capture_t *cap) {
  ser_u32(ctx, ser_intern_capture(ctx, cap));
}

static void ser_var_ref(ser_ctx_t *ctx, const stag_var_ref_t *vr) {
  ser_u8(ctx, (uint8_t)vr->tag);
  switch (vr->tag) {
    case STAG_VAR_BOUND_LOCAL:
      ser_ident(ctx, &vr->u.ident);
      break;
    case STAG_VAR_PERSISTENT_LOCAL:
      ser_ident(ctx, &vr->u.ident);
      break;
    case STAG_VAR_CAPTURE:
      ser_capture(ctx, vr->u.capture);
      break;
    case STAG_VAR_TOPLEVEL:
    case STAG_VAR_PRIM:
    case STAG_VAR_RESOLVED:
      ser_ptr(ctx, vr->u.ref_ptr);
      break;
    case STAG_VAR_FREE:
      ser_str(ctx, vr->u.name);
      break;
    case STAG_VAR_INEXPRESSIBLE_INTRINSIC:
      ser_u32(ctx, vr->u.intrinsic);
      break;
  }
}

static void ser_pkg_slots(ser_ctx_t *ctx, const stag_pkg_slots_t *s) {
  ser_u32(ctx, s->count);
  for (uint32_t i = 0; i < s->count; i++) {
    ser_u32(ctx, s->items[i].path_len);
    for (uint32_t j = 0; j < s->items[i].path_len; j++) {
      ser_str(ctx, s->items[i].path[j]);
    }
    ser_u8(ctx, (uint8_t)s->items[i].kind);
    if (s->items[i].kind == STAG_PKG_SLOT_VAL ||
        s->items[i].kind == STAG_PKG_SLOT_UNSIZED_VAL ||
        s->items[i].kind == STAG_PKG_SLOT_MUT ||
        s->items[i].kind == STAG_PKG_SLOT_UNSIZED_MUT) {
      ser_ty_ref(ctx, &s->items[i].ty);
    }
  }
}

static bool ser_pat(ser_ctx_t *ctx, const stag_pat_t *p) {
  if (p->tag == STAG_PAT_ERROR) {
    ctx->reached_error = true;
    return false;
  }
  ser_u8(ctx, (uint8_t)p->tag);
  ser_ty_ref(ctx, &p->ty);
  switch (p->tag) {
    case STAG_PAT_ANY:
      return true;
    case STAG_PAT_VAR:
      ser_ident(ctx, &p->u.var);
      return true;
    case STAG_PAT_LIT:
      ser_lit(ctx, &p->u.lit);
      return true;
    case STAG_PAT_TUPLE:
      ser_u32(ctx, p->u.list.count);
      for (uint32_t i = 0; i < p->u.list.count; i++) {
        if (!ser_pat(ctx, p->u.list.items[i])) return false;
      }
      return true;
    case STAG_PAT_ARRAY:
      ser_u8(ctx, p->u.array.open_ ? 1U : 0U);
      ser_u32(ctx, p->u.array.count);
      for (uint32_t i = 0; i < p->u.array.count; i++) {
        if (!ser_pat(ctx, p->u.array.items[i])) return false;
      }
      return true;
    case STAG_PAT_DEREF:
      return ser_pat(ctx, p->u.deref);
    case STAG_PAT_CONSTRUCT:
      ser_ptr(ctx, p->u.construct.ctor_ref);
      ser_u32(ctx, p->u.construct.count);
      for (uint32_t i = 0; i < p->u.construct.count; i++) {
        if (!ser_pat(ctx, p->u.construct.args[i])) return false;
      }
      return true;
    case STAG_PAT_RECORD:
      ser_u32(ctx, p->u.record.count);
      for (uint32_t i = 0; i < p->u.record.count; i++) {
        ser_ptr(ctx, p->u.record.field_refs[i]);
        if (!ser_pat(ctx, p->u.record.pats[i])) return false;
      }
      return true;
    case STAG_PAT_POLY_VARIANT:
      ser_str(ctx, p->u.poly_variant.tag);
      if (p->u.poly_variant.arg == NULL) {
        ser_u8(ctx, 0U);
        return true;
      }
      ser_u8(ctx, 1U);
      return ser_pat(ctx, p->u.poly_variant.arg);
    case STAG_PAT_POLY_RECORD:
      ser_u32(ctx, p->u.poly_record.count);
      for (uint32_t i = 0; i < p->u.poly_record.count; i++) {
        ser_str(ctx, p->u.poly_record.labels[i]);
        if (!ser_pat(ctx, p->u.poly_record.pats[i])) return false;
      }
      ser_u8(ctx, (uint8_t)p->u.poly_record.rest_tag);
      if (p->u.poly_record.rest_tag == STAG_PAT_REST_BIND) {
        ser_ident(ctx, &p->u.poly_record.rest_ident);
      }
      return true;
    case STAG_PAT_OR:
      return ser_pat(ctx, p->u.or_.left) && ser_pat(ctx, p->u.or_.right);
    case STAG_PAT_DYNAMIC_EXCEPTION:
      ser_u8(ctx, (uint8_t)p->u.dyn_exn.tag_kind);
      ser_var_ref(ctx, &p->u.dyn_exn.var);
      if (p->u.dyn_exn.tag_kind == STAG_EXN_TAG_PACKAGE_SLOT) {
        ser_u32(ctx, p->u.dyn_exn.index);
        ser_pkg_slots(ctx, &p->u.dyn_exn.slot_kinds);
      }
      ser_u32(ctx, p->u.dyn_exn.arg_ty_count);
      for (uint32_t i = 0; i < p->u.dyn_exn.arg_ty_count; i++) {
        ser_ty_ref(ctx, &p->u.dyn_exn.arg_tys[i]);
      }
      ser_u32(ctx, p->u.dyn_exn.modality_count);
      for (uint32_t i = 0; i < p->u.dyn_exn.modality_count; i++) {
        uint8_t mtag = p->u.dyn_exn.modalities[i].tag;
        ser_u8(ctx, mtag);
        if (mtag == STAG_MEMBER_MODALITY_MEET) {
          for (int k = 0; k < STAG_MODE_AXES; k++) {
            ser_u8(ctx, p->u.dyn_exn.modalities[i].mode[k]);
          }
        } else if (mtag == STAG_MEMBER_MODALITY_PARAM) {
          ser_u32(ctx, p->u.dyn_exn.modalities[i].param);
        }
      }
      ser_u32(ctx, p->u.dyn_exn.count);
      for (uint32_t i = 0; i < p->u.dyn_exn.count; i++) {
        if (!ser_pat(ctx, p->u.dyn_exn.args[i])) return false;
      }
      return true;
    case STAG_PAT_ERROR:
      ctx->reached_error = true;
      return false;
  }
  stag_rt_fatal("ser_pat: invalid pattern tag");
}

static bool ser_expr(ser_ctx_t *ctx, const stag_ast_t *e);

static bool ser_subs(ser_ctx_t *ctx, const stag_subs_t *s) {
  ser_u8(ctx, (uint8_t)s->tag);
  switch (s->tag) {
    case STAG_SUBS_EXPLICIT:
      ser_u32(ctx, s->u.expl.count);
      for (uint32_t i = 0; i < s->u.expl.count; i++) {
        ser_str(ctx, s->u.expl.names[i]);
        if (!ser_expr(ctx, s->u.expl.exprs[i])) return false;
      }
      return true;
    case STAG_SUBS_IMPLICIT:
      ser_u32(ctx, s->u.impl.count);
      for (uint32_t i = 0; i < s->u.impl.count; i++) {
        const stag_implicit_entry_t *ent = &s->u.impl.entries[i];
        ser_str(ctx, ent->key);
        switch (ent->provider) {
          case STAG_PROVIDER_LOCAL:
            ser_u8(ctx, (uint8_t)STAG_PROVIDER_LOCAL);
            ser_ident(ctx, &ent->ident);
            break;
          case STAG_PROVIDER_TOPLEVEL:
            ser_u8(ctx, (uint8_t)STAG_PROVIDER_TOPLEVEL);
            ser_ptr(ctx, ent->ref_ptr);
            break;
          case STAG_PROVIDER_OUTSIDE_QUOTE:
            ser_u8(ctx, (uint8_t)STAG_PROVIDER_OUTSIDE_QUOTE);
            break;
          case STAG_PROVIDER_SEALED:
            ser_u8(ctx, (uint8_t)STAG_PROVIDER_SEALED);
            break;
        }
      }
      return true;
  }
  stag_rt_fatal("ser_subs: invalid subs tag");
}

static bool ser_expr(ser_ctx_t *ctx, const stag_ast_t *e) {
  if (e->tag == STAG_EXPR_ERROR) {
    ctx->reached_error = true;
    return false;
  }
  ser_u8(ctx, (uint8_t)e->tag);
  ser_ty_ref(ctx, &e->ty);
  switch (e->tag) {
    case STAG_EXPR_LIT:
      ser_lit(ctx, &e->u.lit);
      return true;
    case STAG_EXPR_VAR:
      ser_var_ref(ctx, &e->u.var);
      return true;
    case STAG_EXPR_APP:
    case STAG_EXPR_SEQ:
    case STAG_EXPR_INDEX:
    case STAG_EXPR_STORE:
    case STAG_EXPR_AT_OFFSET:
    case STAG_EXPR_YIELD_FROM:
      return ser_expr(ctx, e->u.bin.a) && ser_expr(ctx, e->u.bin.b);
    case STAG_EXPR_COROUTINE:
      ser_i64(ctx, e->u.coroutine.literal_id);
      ser_code_loc(ctx, e->u.coroutine.literal_loc);
      if (!ser_pat(ctx, e->u.coroutine.arg)) return false;
      ser_annot(ctx, &e->u.coroutine.arg_annot);
      ser_u8(ctx, e->u.coroutine.ret_ty_ptr == NULL ? 0U : 1U);
      if (e->u.coroutine.ret_ty_ptr != NULL) {
        ser_ptr(ctx, e->u.coroutine.ret_ty_ptr);
      }
      ser_u8(ctx, e->u.coroutine.unboxed_closure ? 1U : 0U);
      return ser_expr(ctx, e->u.coroutine.body);
    case STAG_EXPR_INDEX_SET:
      return ser_expr(ctx, e->u.tern.a) && ser_expr(ctx, e->u.tern.b) &&
             ser_expr(ctx, e->u.tern.c);
    case STAG_EXPR_DEREF:
    case STAG_EXPR_ADDR:
    case STAG_EXPR_YIELD:
      return ser_expr(ctx, e->u.unary);
    case STAG_EXPR_QUOTE:
      ser_u32(ctx, e->u.viewpoint.vp_id);
      return ser_expr(ctx, e->u.viewpoint.body);
    case STAG_EXPR_VIEWPOINT:
      ser_u32(ctx, e->u.viewpoint.vp_id);
      ser_u32(ctx, e->u.viewpoint.ty_id);
      return ser_expr(ctx, e->u.viewpoint.body);
    case STAG_EXPR_LET:
      ser_ident(ctx, &e->u.let_.ident);
      ser_u32(ctx, e->u.let_.num_args);
      for (uint32_t i = 0; i < e->u.let_.num_args; i++) {
        ser_ident(ctx, &e->u.let_.args[i]);
      }
      ser_u32(ctx, e->u.let_.num_annots);
      for (uint32_t i = 0; i < e->u.let_.num_annots; i++) {
        ser_ident(ctx, &e->u.let_.annots[i].ident);
        ser_annot(ctx, &e->u.let_.annots[i].annot);
      }
      ser_annot(ctx, &e->u.let_.result_annot);
      return ser_expr(ctx, e->u.let_.body) && ser_expr(ctx, e->u.let_.in_);
    case STAG_EXPR_LET_MUT:
      ser_ident(ctx, &e->u.let_mut.ident);
      ser_annot(ctx, &e->u.let_mut.annot);
      return ser_expr(ctx, e->u.let_mut.body) &&
             ser_expr(ctx, e->u.let_mut.in_);
    case STAG_EXPR_ASSIGN:
      ser_var_ref(ctx, &e->u.assign.target);
      return ser_expr(ctx, e->u.assign.value);
    case STAG_EXPR_FUN:
      ser_u32(ctx, e->u.fun_.num_args);
      for (uint32_t i = 0; i < e->u.fun_.num_args; i++) {
        ser_ident(ctx, &e->u.fun_.args[i]);
      }
      ser_u32(ctx, e->u.fun_.num_annots);
      for (uint32_t i = 0; i < e->u.fun_.num_annots; i++) {
        ser_ident(ctx, &e->u.fun_.annots[i].ident);
        ser_annot(ctx, &e->u.fun_.annots[i].annot);
      }
      return ser_expr(ctx, e->u.fun_.body);
    case STAG_EXPR_ANNOTATED:
      if (!ser_expr(ctx, e->u.annotated.inner)) return false;
      ser_annot(ctx, &e->u.annotated.annot);
      return true;
    case STAG_EXPR_MARKED:
      ser_u8(ctx, (uint8_t)e->u.marked.marker);
      return ser_expr(ctx, e->u.marked.inner);
    case STAG_EXPR_SPLICE:
      ser_u8(ctx, 1U);
      return ser_expr(ctx, e->u.splice.code) &&
             ser_subs(ctx, &e->u.splice.subs);
    case STAG_EXPR_TUPLE:
    case STAG_EXPR_ARRAY:
      ser_u32(ctx, e->u.list.count);
      for (uint32_t i = 0; i < e->u.list.count; i++) {
        if (!ser_expr(ctx, e->u.list.items[i])) return false;
      }
      return true;
    case STAG_EXPR_CONSTRUCT:
      ser_ptr(ctx, e->u.construct.ctor_ref);
      ser_u32(ctx, e->u.construct.count);
      for (uint32_t i = 0; i < e->u.construct.count; i++) {
        if (!ser_expr(ctx, e->u.construct.args[i])) return false;
      }
      return true;
    case STAG_EXPR_RECORD:
      ser_u32(ctx, e->u.record.count);
      for (uint32_t i = 0; i < e->u.record.count; i++) {
        ser_ptr(ctx, e->u.record.field_refs[i]);
        if (!ser_expr(ctx, e->u.record.exprs[i])) return false;
      }
      return true;
    case STAG_EXPR_FIELD:
      if (!ser_expr(ctx, e->u.field.inner)) return false;
      ser_ptr(ctx, e->u.field.field_ref);
      return true;
    case STAG_EXPR_RECORD_UPDATE:
      if (!ser_expr(ctx, e->u.record_update.inner)) return false;
      ser_u32(ctx, e->u.record_update.count);
      for (uint32_t i = 0; i < e->u.record_update.count; i++) {
        ser_ptr(ctx, e->u.record_update.field_refs[i]);
        if (!ser_expr(ctx, e->u.record_update.exprs[i])) return false;
      }
      return true;
    case STAG_EXPR_MATCH:
      if (!ser_expr(ctx, e->u.match_.scrutinee)) return false;
      ser_u32(ctx, e->u.match_.num_cases);
      for (uint32_t i = 0; i < e->u.match_.num_cases; i++) {
        if (!ser_pat(ctx, e->u.match_.cases[i].pat)) return false;
        if (!ser_expr(ctx, e->u.match_.cases[i].body)) return false;
      }
      ser_u32(ctx, e->u.match_.num_exn_cases);
      for (uint32_t i = 0; i < e->u.match_.num_exn_cases; i++) {
        if (!ser_pat(ctx, e->u.match_.exn_cases[i].pat)) return false;
        if (!ser_expr(ctx, e->u.match_.exn_cases[i].body)) return false;
      }
      return true;
    case STAG_EXPR_POLY_RECORD:
      ser_u32(ctx, e->u.poly_record.count);
      for (uint32_t i = 0; i < e->u.poly_record.count; i++) {
        ser_str(ctx, e->u.poly_record.labels[i]);
        if (!ser_expr(ctx, e->u.poly_record.exprs[i])) return false;
      }
      return true;
    case STAG_EXPR_POLY_FIELD:
    case STAG_EXPR_POLY_RESTRICT:
      if (!ser_expr(ctx, e->u.poly_label.inner)) return false;
      ser_str(ctx, e->u.poly_label.label);
      return true;
    case STAG_EXPR_POLY_EXTEND:
      ser_u32(ctx, e->u.poly_extend.count);
      for (uint32_t i = 0; i < e->u.poly_extend.count; i++) {
        ser_str(ctx, e->u.poly_extend.labels[i]);
        if (!ser_expr(ctx, e->u.poly_extend.exprs[i])) return false;
      }
      return ser_expr(ctx, e->u.poly_extend.base);
    case STAG_EXPR_POLY_UPDATE:
      if (!ser_expr(ctx, e->u.poly_update.inner)) return false;
      ser_u32(ctx, e->u.poly_update.count);
      for (uint32_t i = 0; i < e->u.poly_update.count; i++) {
        ser_str(ctx, e->u.poly_update.labels[i]);
        if (!ser_expr(ctx, e->u.poly_update.exprs[i])) return false;
      }
      return true;
    case STAG_EXPR_POLY_VARIANT:
      ser_str(ctx, e->u.poly_variant.tag);
      if (e->u.poly_variant.arg == NULL) {
        ser_u8(ctx, 0U);
        return true;
      }
      ser_u8(ctx, 1U);
      return ser_expr(ctx, e->u.poly_variant.arg);
    case STAG_EXPR_OFFSET:
      ser_u32(ctx, e->u.offset.count);
      for (uint32_t i = 0; i < e->u.offset.count; i++) {
        ser_u8(ctx, e->u.offset.kinds[i]);
        if (e->u.offset.kinds[i] == STAG_OFFSET_STEP_FIELD) {
          ser_ptr(ctx, e->u.offset.field_refs[i]);
        } else {
          ser_str(ctx, e->u.offset.labels[i]);
        }
      }
      return true;
    case STAG_EXPR_EXPECT:
    case STAG_EXPR_EXTERNAL:
      ser_str(ctx, e->u.str);
      return true;
    case STAG_EXPR_TYPE:
      ser_ptr(ctx, e->u.type_expr_ptr);
      return true;
    case STAG_EXPR_ERROR:
      ctx->reached_error = true;
      return false;
    case STAG_EXPR_PACK:
      ser_u32(ctx, e->u.pack.count);
      for (uint32_t i = 0; i < e->u.pack.count; i++) {
        const stag_pack_slot_t *s = &e->u.pack.slots[i];
        ser_u8(ctx, (uint8_t)s->tag);
        switch (s->tag) {
          case STAG_PACK_SLOT_VAL:
            if (!ser_expr(ctx, s->u.val)) return false;
            break;
          case STAG_PACK_SLOT_MUT_LOCAL:
            ser_ident(ctx, &s->u.mut_local);
            break;
          case STAG_PACK_SLOT_MUT_TOPLEVEL:
          case STAG_PACK_SLOT_EXN_STATIC:
            ser_ptr(ctx, s->u.ref_ptr);
            break;
          case STAG_PACK_SLOT_EXN_LOCAL:
            ser_var_ref(ctx, &s->u.exn_local);
            break;
          case STAG_PACK_SLOT_MUT_PACKAGE_SLOT:
            if (!ser_expr(ctx, s->u.pkg_slot.pkg)) return false;
            ser_u32(ctx, s->u.pkg_slot.index);
            ser_pkg_slots(ctx, &s->u.pkg_slot.slot_kinds);
            ser_ty_ref(ctx, &s->u.pkg_slot.content_ty);
            break;
          case STAG_PACK_SLOT_EXN_PACKAGE_SLOT:
            if (!ser_expr(ctx, s->u.pkg_slot.pkg)) return false;
            ser_u32(ctx, s->u.pkg_slot.index);
            ser_pkg_slots(ctx, &s->u.pkg_slot.slot_kinds);
            break;
        }
      }
      ser_pkg_slots(ctx, &e->u.pack.slot_kinds);
      return true;
    case STAG_EXPR_PACKAGE_GET:
      if (!ser_expr(ctx, e->u.pkg_op.pkg)) return false;
      ser_u32(ctx, e->u.pkg_op.index);
      ser_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      return true;
    case STAG_EXPR_PACKAGE_GET_MUT:
    case STAG_EXPR_PACKAGE_ADDR:
    case STAG_EXPR_PACKAGE_ADDR_MUT:
      if (!ser_expr(ctx, e->u.pkg_op.pkg)) return false;
      ser_u32(ctx, e->u.pkg_op.index);
      ser_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      ser_ty_ref(ctx, &e->u.pkg_op.content_ty);
      return true;
    case STAG_EXPR_PACKAGE_SET_MUT:
      if (!ser_expr(ctx, e->u.pkg_op.pkg)) return false;
      ser_u32(ctx, e->u.pkg_op.index);
      ser_pkg_slots(ctx, &e->u.pkg_op.slot_kinds);
      ser_ty_ref(ctx, &e->u.pkg_op.content_ty);
      return ser_expr(ctx, e->u.pkg_op.value);
    case STAG_EXPR_FRESH_EXN:
      ser_ptr(ctx, e->u.fresh_exn_ref);
      return true;
    case STAG_EXPR_DYNAMIC_EXN_CONSTRUCT:
      ser_u8(ctx, (uint8_t)e->u.dyn_exn_ctor.src_kind);
      switch (e->u.dyn_exn_ctor.src_kind) {
        case STAG_EXN_SRC_STATIC:
          ser_ptr(ctx, e->u.dyn_exn_ctor.static_ref);
          break;
        case STAG_EXN_SRC_LOCAL:
          ser_var_ref(ctx, &e->u.dyn_exn_ctor.local_var);
          break;
        case STAG_EXN_SRC_PACKAGE_SLOT:
          if (!ser_expr(ctx, e->u.dyn_exn_ctor.pkg)) return false;
          ser_u32(ctx, e->u.dyn_exn_ctor.index);
          ser_pkg_slots(ctx, &e->u.dyn_exn_ctor.slot_kinds);
          break;
      }
      ser_u32(ctx, e->u.dyn_exn_ctor.modality_count);
      for (uint32_t i = 0; i < e->u.dyn_exn_ctor.modality_count; i++) {
        uint8_t mtag = e->u.dyn_exn_ctor.modalities[i].tag;
        ser_u8(ctx, mtag);
        if (mtag == STAG_MEMBER_MODALITY_MEET) {
          for (int k = 0; k < STAG_MODE_AXES; k++) {
            ser_u8(ctx, e->u.dyn_exn_ctor.modalities[i].mode[k]);
          }
        } else if (mtag == STAG_MEMBER_MODALITY_PARAM) {
          ser_u32(ctx, e->u.dyn_exn_ctor.modalities[i].param);
        }
      }
      ser_u32(ctx, e->u.dyn_exn_ctor.num_args);
      for (uint32_t i = 0; i < e->u.dyn_exn_ctor.num_args; i++) {
        if (!ser_expr(ctx, e->u.dyn_exn_ctor.args[i])) return false;
      }
      return true;
  }
  stag_rt_fatal("ser_expr: invalid expr tag");
}

/* Writes the code to [*dst_ast_bytes_p]; returns its references and its
 * captures' boxes: a block of scalar words [num_refs][each reference's
 * address] (each an immortal static), then a pointer word for each plain
 * capture, in the order of the code's capture table. */
static void *code_erase_run_impl(stag_rt_t *rt,
                                 void *code_handle,
                                 const char *loc,
                                 void **dst_ast_bytes_p) {
  stag_rt_require(rt, "stag_rt_code_erase_run");
  const stag_code_t *code =
      unwrap_code_handle(code_handle, "stag_code_erase_run");
  stag_ast_t *ast = code->ast;
  ser_ctx_t body;
  memset(&body, 0, sizeof(body));
  bool ok = ser_expr(&body, ast);
  free(body.ident_slots);
  if (!ok) {
    bool reached = body.reached_error;
    free(body.buf);
    ser_ptr_table_free(&body.tys);
    ser_ptr_table_free(&body.refs);
    ser_ptr_table_free(&body.caps);
    if (reached) {
      stag_rt_reached_error(rt, loc);
    }
    stag_rt_fatal("stag_code_erase_run: serialization failed");
  }
  ser_ctx_t out;
  memset(&out, 0, sizeof(out));
  for (size_t i = 0; i < STAG_CODE_WIRE_MAGIC_LEN; i++) {
    ser_u8(&out, (uint8_t)STAG_CODE_WIRE_MAGIC[i]);
  }
  ser_u32(&out, STAG_CODE_WIRE_VERSION);
  size_t num_caps = body.caps.len;
  uint32_t *cap_tys =
      (uint32_t *)xcalloc(num_caps == 0U ? 1U : num_caps, sizeof(uint32_t));
  size_t num_plain = 0U;
  for (size_t i = 0; i < num_caps; i++) {
    const stag_capture_t *cap = (const stag_capture_t *)body.caps.items[i];
    if (cap->kind == STAG_CAPTURE_PLAIN) {
      bool fresh = false;
      cap_tys[i] = ser_ptr_table_intern(&body.tys, cap->u.plain.ty.tys, &fresh);
      num_plain++;
    }
  }
  ser_u32(&out, (uint32_t)body.tys.len);
  for (size_t i = 0; i < body.tys.len; i++) {
    const stag_tys_t *tys = (const stag_tys_t *)body.tys.items[i];
    ser_reserve(&out, tys->len);
    memcpy(out.buf + out.len, tys->bytes, tys->len);
    out.len += tys->len;
  }
  ser_u32(&out, (uint32_t)num_caps);
  for (size_t i = 0; i < num_caps; i++) {
    const stag_capture_t *cap = (const stag_capture_t *)body.caps.items[i];
    ser_u8(&out, (uint8_t)cap->kind);
    ser_str(&out, cap->ident.name);
    ser_i32(&out, cap->ident.level);
    if (cap->kind == STAG_CAPTURE_PLAIN) {
      ser_u32(&out, cap_tys[i]);
      ser_u32(&out, cap->u.plain.ty.entry);
      for (size_t a = 0; a < STAG_MODE_AXES; a++) {
        ser_u8(&out, cap->u.plain.binding[a]);
      }
      ser_u32(&out, cap->u.plain.bytes);
      ser_u32(&out, cap->u.plain.bitmap_words);
      for (uint32_t j = 0U; j < cap->u.plain.bitmap_words; j++) {
        ser_u64(&out, cap->u.plain.ptr_bitmap[j]);
      }
    } else {
      ser_u32(&out, cap->u.poly.poly_id);
      ser_u32(&out, cap->u.poly.num_subs);
      for (uint32_t j = 0; j < cap->u.poly.num_subs; j++) {
        uint32_t sub_idx = 0U;
        if (!ser_ptr_table_find(&body.caps, cap->u.poly.subs[j], &sub_idx)) {
          stag_rt_fatal("stag_code_erase_run: missing sub-capture");
        }
        ser_u32(&out, sub_idx);
      }
    }
  }
  ser_u32(&out, code->vp_id);
  ser_code_loc(&out, code->loc);
  ser_reserve(&out, body.len);
  memcpy(out.buf + out.len, body.buf, body.len);
  out.len += body.len;
  free(body.buf);
  free(cap_tys);
  ser_ptr_table_free(&body.tys);
  *dst_ast_bytes_p = stag_rt_string_alloc(rt, (const char *)out.buf, out.len);
  free(out.buf);

  size_t num_refs = body.refs.len;
  size_t total_words = 1U + num_refs + num_plain;
  if (total_words > (size_t)(UINT32_MAX / 8U)) {
    stag_rt_fatal("stag_code_erase_run: captures block too large (%zu words)",
                  total_words);
  }
  uint32_t bm_words =
      (num_plain == 0U) ? 0U
                        : (uint32_t)stag_bitmap_word_count((uint32_t)total_words);
  uint64_t stack_bm[4];
  uint64_t *bm = NULL;
  if (bm_words > 0U) {
    if (bm_words <= 4U) {
      memset(stack_bm, 0, sizeof(stack_bm));
      bm = stack_bm;
    } else {
      bm = (uint64_t *)xcalloc(bm_words, sizeof(uint64_t));
    }
    for (size_t k = 0U; k < num_plain; k++) {
      size_t w = 1U + num_refs + k;
      bm[w / 64U] |= UINT64_C(1) << (w % 64U);
    }
  }
  uint64_t cap_hdr = quote_make_fixed_header(
      rt, (uint32_t)(total_words * 8U), bm, bm_words, "stag_code_erase_run");
  if (bm != NULL && bm != stack_bm) {
    free(bm);
  }
  void *block = stag_rt_gc_alloc(rt, cap_hdr);
  uint64_t *words = (uint64_t *)block;
  words[0] = (uint64_t)num_refs;
  for (size_t i = 0; i < num_refs; i++) {
    words[1U + i] = (uint64_t)(uintptr_t)body.refs.items[i];
  }
  size_t plain_idx = 0U;
  for (size_t i = 0; i < num_caps; i++) {
    const stag_capture_t *cap = (const stag_capture_t *)body.caps.items[i];
    if (cap->kind == STAG_CAPTURE_PLAIN) {
      ((void **)block)[1U + num_refs + plain_idx] = *cap->slot;
      plain_idx++;
    }
  }
  ser_ptr_table_free(&body.refs);
  ser_ptr_table_free(&body.caps);
  return block;
}

#ifndef STAG_QUOTE_STANDALONE
void *stag_rt_code_erase_run(stag_rt_t *rt,
                             void *code_handle,
                             const char *loc,
                             void **dst_ast_bytes_p) {
  return code_erase_run_impl(rt, code_handle, loc, dst_ast_bytes_p);
}
#endif

void *stag_code_erase_run(void *code_handle,
                          const char *loc,
                          void **dst_ast_bytes_p) {
  return code_erase_run_impl(stag_rt_require_default("stag_code_erase_run"),
                             code_handle, loc, dst_ast_bytes_p);
}
