#ifndef STAG_RT_H
#define STAG_RT_H

#include <setjmp.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <string.h>

#if defined(__cplusplus)
#define STAG_NORETURN [[noreturn]]
#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L
#define STAG_NORETURN _Noreturn
#elif defined(__GNUC__) || defined(__clang__)
#define STAG_NORETURN __attribute__((noreturn))
#else
#define STAG_NORETURN
#endif

#ifdef __cplusplus
extern "C" {
#endif

/* =========================================================================
 * Block Headers, Type Descriptors & Pointer Tagging
 * Matches lib/runtime/src/header.ml, lib/runtime/src/type_desc.ml,
 * lib/runtime/src/memory.ml, and stag_runtime/header.stag.
 *
 * Bit layout of 64-bit header word stored at ((uint64_t *)block)[-1]:
 *   bits [0..1] : color (0 = Unmarked, 1 = Marked, 2 = Immortal)
 *   bits [2..4] : kind  (3 bits; bits [5..7] reserved/0):
 *     0 = Ptr_only      : bits [8..63] = size_words (all words are GC ptrs)
 *     1 = Bytes         : bits [8..63] = exact byte length (no ptrs);
 *                         size_words = (length + 7) / 8
 *     2 = Free          : bits [32..63] = size_words
 *     3 = Handle        : bits [8..31] = 1, bits [32..63] = size_words = refs+1
 *                         (word 0 = OCaml ID, words 1..refs = traced ptrs)
 *     4 = Inline_bitmap : bits [8..13] = size_words (0..50),
 *                         bits [14..63] = 50-bit ptr bitmap
 *     5 = Desc_fixed    : bits [8..63] = 56-bit ptr to static stag_type_desc_t
 *     6 = Desc_array    : bits [8..63] = 56-bit ptr to static stag_array_desc_t
 *                         (payload word 0 = uint64_t capacity; elems at +8)
 * ========================================================================= */

#include "stag_abi.h"

typedef struct stag_type_desc {
  uint32_t size_words;
  uint32_t ptrdata_words;
  uint64_t bitmap[];
} stag_type_desc_t;

typedef struct stag_array_desc {
  uint32_t elem_bytes;
  uint32_t elem_ptrdata_words;
  uint64_t elem_bitmap[];
} stag_array_desc_t;

#ifndef __cplusplus
_Static_assert(sizeof(uint64_t) == STAG_ARRAY_CAPACITY_BYTES, "array prefix");
_Static_assert(sizeof(stag_type_desc_t) == STAG_DESC_BITMAP_OFFSET &&
               offsetof(stag_type_desc_t, size_words) == 0 &&
               offsetof(stag_type_desc_t, ptrdata_words) == STAG_DESC_PTRDATA_OFFSET &&
               offsetof(stag_type_desc_t, bitmap) == STAG_DESC_BITMAP_OFFSET,
               "fixed descriptor ABI");
_Static_assert(sizeof(stag_array_desc_t) == STAG_DESC_BITMAP_OFFSET &&
               offsetof(stag_array_desc_t, elem_bytes) == 0 &&
               offsetof(stag_array_desc_t, elem_ptrdata_words) == STAG_DESC_PTRDATA_OFFSET &&
               offsetof(stag_array_desc_t, elem_bitmap) == STAG_DESC_BITMAP_OFFSET,
               "array descriptor ABI");
#endif

static inline size_t stag_bitmap_word_count(uint32_t ptrdata_words) {
  return (size_t)(((uint64_t)ptrdata_words + 63ULL) >> 6);
}

static inline uint64_t stag_header_tag(uint8_t kind, uint8_t color) {
  return ((uint64_t)kind << STAG_HEADER_KIND_SHIFT) |
         (color & STAG_HEADER_COLOR_MASK);
}

/* Requires size_words <= STAG_HEADER_MAX_PTR_ONLY_WORDS. */
static inline uint64_t stag_header_ptr_only(uint64_t size_words, uint8_t color) {
  return ((size_words & STAG_HEADER_MAX_PTR_ONLY_WORDS) << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_PTR_ONLY, color);
}

/* Requires length <= STAG_HEADER_MAX_LENGTH. */
static inline uint64_t stag_header_bytes(uint64_t length, uint8_t color) {
  return ((length & STAG_HEADER_MAX_LENGTH) << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_BYTES, color);
}

static inline uint64_t stag_header_free(uint32_t size_words) {
  return ((uint64_t)size_words << STAG_HEADER_SIZE_SHIFT) |
         stag_header_tag(STAG_KIND_FREE, STAG_COLOR_UNMARKED);
}

/* Matches lib/runtime/src/header.ml [Header.handle ~refs]:
 *   size_words = refs + 1 (word 0 = scalar handle ID; words 1..refs = traced)
 *   low = 1, kind = Handle, color = Unmarked.
 * Requires refs < STAG_HEADER_MAX_SIZE_WORDS (0xFFFFFFFF). */
static inline uint64_t stag_header_handle(uint32_t refs) {
  return (((uint64_t)refs + 1ULL) << STAG_HEADER_SIZE_SHIFT) |
         (UINT64_C(1) << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_HANDLE, STAG_COLOR_UNMARKED);
}

/* Requires size_words <= STAG_HEADER_MAX_INLINE_WORDS (50) and no bit >= size_words
 * set in bitmap. */
static inline uint64_t stag_header_inline_bitmap(uint32_t size_words,
                                                 uint64_t bitmap,
                                                 uint8_t color) {
  return ((bitmap & STAG_HEADER_INLINE_BITMAP_MASK) << STAG_HEADER_BITMAP_SHIFT) |
         ((size_words & STAG_HEADER_INLINE_SIZE_MASK) << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_INLINE_BITMAP, color);
}

/* Requires desc != NULL and ((uintptr_t)desc >> 56) == 0. */
static inline uint64_t stag_header_desc_fixed(const stag_type_desc_t *desc,
                                              uint8_t color) {
  return ((uint64_t)(uintptr_t)desc << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_DESC_FIXED, color);
}

/* Requires desc != NULL and ((uintptr_t)desc >> 56) == 0. */
static inline uint64_t stag_header_desc_array(const stag_array_desc_t *desc,
                                              uint8_t color) {
  return ((uint64_t)(uintptr_t)desc << STAG_HEADER_UPPER_SHIFT) |
         stag_header_tag(STAG_KIND_DESC_ARRAY, color);
}

static inline uint8_t stag_header_kind(uint64_t header) {
  return (uint8_t)((header >> STAG_HEADER_KIND_SHIFT) & STAG_HEADER_KIND_MASK);
}

static inline uint8_t stag_header_color(uint64_t header) {
  return (uint8_t)(header & STAG_HEADER_COLOR_MASK);
}

static inline uint64_t stag_header_with_color(uint64_t header, uint8_t color) {
  return (header & ~STAG_HEADER_COLOR_MASK) | (color & STAG_HEADER_COLOR_MASK);
}

static inline uint64_t stag_header_bytes_len(uint64_t header) {
  return header >> STAG_HEADER_UPPER_SHIFT;
}

static inline uint32_t stag_header_inline_size_words(uint64_t header) {
  return (uint32_t)((header >> STAG_HEADER_UPPER_SHIFT) & STAG_HEADER_INLINE_SIZE_MASK);
}

static inline uint64_t stag_header_inline_bitmap_bits(uint64_t header) {
  return header >> STAG_HEADER_BITMAP_SHIFT;
}

static inline const stag_type_desc_t *stag_header_type_desc(uint64_t header) {
  return (const stag_type_desc_t *)(uintptr_t)(header >> STAG_HEADER_UPPER_SHIFT);
}

static inline const stag_array_desc_t *stag_header_array_desc(uint64_t header) {
  return (const stag_array_desc_t *)(uintptr_t)(header >> STAG_HEADER_UPPER_SHIFT);
}

/* Payload word count for any non-array header (all kinds except DESC_ARRAY). */
static inline uint64_t stag_fixed_header_size_words(uint64_t header) {
  switch (stag_header_kind(header)) {
    case STAG_KIND_PTR_ONLY:
      return header >> STAG_HEADER_UPPER_SHIFT;
    case STAG_KIND_BYTES: {
      uint64_t len = stag_header_bytes_len(header);
      return (len + 7ULL) >> 3;
    }
    case STAG_KIND_FREE:
    case STAG_KIND_HANDLE:
      return header >> STAG_HEADER_SIZE_SHIFT;
    case STAG_KIND_INLINE_BITMAP:
      return (uint64_t)stag_header_inline_size_words(header);
    case STAG_KIND_DESC_FIXED:
      return (uint64_t)stag_header_type_desc(header)->size_words;
    default:
      return 0ULL;
  }
}

/* Payload word count for any live block, reading payload word 0 (capacity) only
 * for STAG_KIND_DESC_ARRAY. */
static inline uint64_t stag_block_size_words(const void *block, uint64_t header) {
  if (stag_header_kind(header) == STAG_KIND_DESC_ARRAY) {
    const stag_array_desc_t *desc = stag_header_array_desc(header);
    uint64_t capacity = 0;
    memcpy(&capacity, block, sizeof(capacity));
    return 1ULL + (((capacity * (uint64_t)desc->elem_bytes) + 7ULL) >> 3);
  }
  return stag_fixed_header_size_words(header);
}

/* ptrdata_words bounds the bitmap, but it may include trailing zeros.
 * Check the last word first: compiler-generated descriptors end at a pointer. */
static inline bool stag_bitmap_has_ptrs(const uint64_t *bitmap,
                                         uint32_t ptrdata_words) {
  for (size_t n = stag_bitmap_word_count(ptrdata_words); n > 0; n--) {
    if (bitmap[n - 1] != 0ULL) {
      return true;
    }
  }
  return false;
}

static inline bool stag_header_has_ptrs(uint64_t header) {
  switch (stag_header_kind(header)) {
    case STAG_KIND_PTR_ONLY:
      return (header >> STAG_HEADER_UPPER_SHIFT) > 0ULL;
    case STAG_KIND_HANDLE:
      return (header >> STAG_HEADER_SIZE_SHIFT) > 1ULL;
    case STAG_KIND_INLINE_BITMAP:
      return stag_header_inline_bitmap_bits(header) != 0ULL;
    case STAG_KIND_DESC_FIXED: {
      const stag_type_desc_t *td = stag_header_type_desc(header);
      return stag_bitmap_has_ptrs(td->bitmap, td->ptrdata_words);
    }
    case STAG_KIND_DESC_ARRAY: {
      const stag_array_desc_t *ad = stag_header_array_desc(header);
      return stag_bitmap_has_ptrs(ad->elem_bitmap, ad->elem_ptrdata_words);
    }
    case STAG_KIND_BYTES:
    case STAG_KIND_FREE:
    default:
      return false;
  }
}

static inline uint64_t stag_header_load(const void *block) {
  uint64_t header = 0;
  memcpy(&header, (const char *)block - 8, sizeof(header));
  return header;
}

static inline void stag_header_store(void *block, uint64_t header) {
  memcpy((char *)block - 8, &header, sizeof(header));
}

static inline bool stag_is_non_pointer(const void *addr) {
  return (uintptr_t)addr < STAG_NON_POINTER_LIMIT;
}

/* =========================================================================
 * Empty Immortal Atoms
 * ========================================================================= */

void *stag_empty_block(void);
void *stag_empty_bytes(void);

/* =========================================================================
 * Runtime Instance & Types
 * ========================================================================= */

typedef struct stag_rt stag_rt_t;

typedef struct stag_gc_stats {
  uint64_t collections;
  uint64_t marked_blocks;
  uint64_t marked_words;
  uint64_t freed_blocks;
  uint64_t freed_words;
  uint64_t live_words;
} stag_gc_stats_t;

typedef uint64_t stag_region_mark_t;

/* Invoked when a STAG_KIND_HANDLE block is swept by GC (before its header is
 * overwritten or backing freed) and for all live handle blocks during
 * stag_rt_destroy. Must not allocate or reenter GC on the same runtime. */
typedef void (*stag_handle_finalizer_fn)(void *block, void *userdata);

/* Dynamic extra root source (e.g. OCaml Root_table / Globals).
 * Extra roots must not point into the data stack (holds_locals = false). */
typedef void (*stag_root_mark_fn)(void *gc_ctx, void *ptr);
typedef void (*stag_root_visit_fn)(void *userdata,
                                   stag_root_mark_fn mark,
                                   void *gc_ctx);

/* Exception block layout (matching lib/runtime_eval/src/runtime_objects.mli):
 *   word 0 (scalar): int64_t exn_id
 *   bytes [8..]: payload in its mixed layout (for built-in string exceptions,
 *                word 1 is the string pointer) */
#define STAG_EXN_DIVISION_BY_ZERO ((int64_t)0)
#define STAG_EXN_INVALID_ARGUMENT ((int64_t)1)
#define STAG_EXN_FAILURE          ((int64_t)2)
#define STAG_EXN_SYS_ERROR        ((int64_t)3)

/* Exception frame ABI shared with stag_runtime/exn.stag and lib/llvm/src/emit.ml:
 * 512 bytes total, with jmp_buf at offset 0 and metadata at offsets 472..512. */
#define STAG_EXN_FRAME_BYTES            ((size_t)512U)
#define STAG_EXN_FRAME_OFF_SHADOW_FRAME ((size_t)472U)
#define STAG_EXN_FRAME_OFF_REGION_MARK  ((size_t)480U)
#define STAG_EXN_FRAME_OFF_REGION_DEPTH ((size_t)488U)
#define STAG_EXN_FRAME_OFF_REGION_POS   ((size_t)496U)
#define STAG_EXN_FRAME_OFF_PREV         ((size_t)504U)

typedef struct stag_exn_frame {
  jmp_buf env;
  uint8_t env_pad[STAG_EXN_FRAME_OFF_SHADOW_FRAME - sizeof(jmp_buf)];
  void *shadow_frame; /* innermost shadow frame at the handler */
  stag_region_mark_t region_mark;
  size_t region_depth;
  uint64_t region_pos;
  struct stag_exn_frame *prev;
} stag_exn_frame_t;

#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L
_Static_assert(sizeof(jmp_buf) < STAG_EXN_FRAME_OFF_SHADOW_FRAME,
               "jmp_buf must fit before Stag exn frame metadata at offset 472");
_Static_assert(sizeof(stag_exn_frame_t) == STAG_EXN_FRAME_BYTES,
               "stag_exn_frame_t must be 512 bytes");
_Static_assert(offsetof(stag_exn_frame_t, env) == 0U,
               "stag_exn_frame_t.env at offset 0");
_Static_assert(offsetof(stag_exn_frame_t, shadow_frame) ==
                   STAG_EXN_FRAME_OFF_SHADOW_FRAME,
               "stag_exn_frame_t.shadow_frame at offset 472");
_Static_assert(offsetof(stag_exn_frame_t, region_mark) ==
                   STAG_EXN_FRAME_OFF_REGION_MARK,
               "stag_exn_frame_t.region_mark at offset 480");
_Static_assert(offsetof(stag_exn_frame_t, region_depth) ==
                   STAG_EXN_FRAME_OFF_REGION_DEPTH,
               "stag_exn_frame_t.region_depth at offset 488");
_Static_assert(offsetof(stag_exn_frame_t, region_pos) ==
                   STAG_EXN_FRAME_OFF_REGION_POS,
               "stag_exn_frame_t.region_pos at offset 496");
_Static_assert(offsetof(stag_exn_frame_t, prev) == STAG_EXN_FRAME_OFF_PREV,
               "stag_exn_frame_t.prev at offset 504");
#endif

/* =========================================================================
 * Explicit-Instance Runtime API
 *
 * Multiple independent stag_rt_t instances may be alive simultaneously.
 * ========================================================================= */

/* Lifecycle */
stag_rt_t *stag_rt_create(void);
void stag_rt_destroy(stag_rt_t *rt);
stag_rt_t *stag_rt_default(void);
void stag_rt_set_argv(stag_rt_t *rt, int argc, char **argv);

/* Block iteration callback (for diagnostics and testing). */
typedef void (*stag_block_visit_fn)(void *block, void *userdata);

/* GC & Heap */
void stag_rt_set_gc_config(stag_rt_t *rt, size_t space_overhead, size_t min_words);
void *stag_rt_gc_alloc(stag_rt_t *rt, uint64_t header);
void *stag_rt_gc_alloc_array(stag_rt_t *rt,
                             const stag_array_desc_t *desc,
                             uint64_t capacity);
void stag_rt_gc_collect(stag_rt_t *rt);
const char *stag_rt_gc_check_invariants(stag_rt_t *rt);
stag_gc_stats_t stag_rt_gc_stats(const stag_rt_t *rt);
size_t stag_rt_gc_mark_stack_capacity(const stag_rt_t *rt);

/* Runtime-owned descriptor interning (freed on stag_rt_destroy). */
const stag_type_desc_t *stag_rt_intern_type_desc(stag_rt_t *rt,
                                                 uint32_t size_words,
                                                 uint32_t ptrdata_words,
                                                 const uint64_t *bitmap);
const stag_array_desc_t *stag_rt_intern_array_desc(stag_rt_t *rt,
                                                   uint32_t elem_bytes,
                                                   uint32_t elem_ptrdata_words,
                                                   const uint64_t *elem_bitmap);

void *stag_rt_heap_block_start(const stag_rt_t *rt, const void *addr);
bool stag_rt_heap_owns(const stag_rt_t *rt, const void *addr);
uint64_t stag_rt_heap_live_words(const stag_rt_t *rt);
uint64_t stag_rt_heap_live_blocks(const stag_rt_t *rt);
bool stag_rt_heap_is_live(const stag_rt_t *rt, const void *block);
void stag_rt_heap_iter(const stag_rt_t *rt, stag_block_visit_fn fn, void *userdata);

/* Handle finalizer.
 * Note: stag_rt_quote_build and stag_rt_quote_deserialize lazily install the
 * built-in AST handle finalizer only when no custom handle_finalizer is set on
 * [rt]; a single stag_rt_t instance should not mix custom handle finalizers
 * with C quote handles. */
void stag_rt_set_handle_finalizer(stag_rt_t *rt,
                                  stag_handle_finalizer_fn fn,
                                  void *userdata);

/* Static / Immortal data.
 * Blocks have STAG_COLOR_IMMORTAL, are never traced or freed by GC, and are
 * freed on stag_rt_destroy. Pointer-bearing static blocks must not point into
 * the heap or data stack; Bytes static blocks may store mutable globals whose
 * pointer slots are registered as roots. Zero-size allocations return
 * stag_empty_block or stag_empty_bytes (shared atoms not owned by any single
 * instance). */
void *stag_rt_static_alloc(stag_rt_t *rt, uint64_t header);
bool stag_rt_static_owns(const stag_rt_t *rt, const void *addr);
void stag_rt_static_iter(const stag_rt_t *rt, stag_block_visit_fn fn, void *userdata);
void stag_rt_register_static_blocks(stag_rt_t *rt,
                                    const void *const *blocks,
                                    size_t count);

/* Data Stack (LIFO Regions) */
stag_region_mark_t stag_rt_region_enter(stag_rt_t *rt);
void stag_rt_region_exit(stag_rt_t *rt, stag_region_mark_t mark);
bool stag_rt_region_mark_is_live(const stag_rt_t *rt, stag_region_mark_t mark);
void *stag_rt_region_alloc(stag_rt_t *rt, uint64_t header);
void *stag_rt_region_alloc_array(stag_rt_t *rt,
                                 const stag_array_desc_t *desc,
                                 uint64_t capacity);
bool stag_rt_data_stack_contains(const stag_rt_t *rt, const void *addr);
bool stag_rt_data_stack_live_contains(const stag_rt_t *rt, const void *addr);
void stag_rt_clear_dead_region_ptrs(const stag_rt_t *rt, void **slots, size_t count);
void stag_rt_clear_dead_region_ptrs_frame(const stag_rt_t *rt,
                                          void *frame,
                                          uint64_t frame_desc);
size_t stag_rt_data_stack_depth(const stag_rt_t *rt);
size_t stag_rt_data_stack_segment_count(const stag_rt_t *rt);
void stag_rt_data_stack_iter(const stag_rt_t *rt, stag_block_visit_fn fn, void *userdata);

/* Shadow Stack */
void *stag_rt_shadow_push_frame(stag_rt_t *rt, uint64_t frame_desc);
void **stag_rt_shadow_push(stag_rt_t *rt, size_t n_slots);
void stag_rt_shadow_pop(stag_rt_t *rt, size_t n_slots);
void stag_rt_shadow_pop_frame(stag_rt_t *rt);
bool stag_rt_shadow_is_empty(const stag_rt_t *rt);
/* The innermost frame (NULL if none), to unwind to with exceptions. */
void *stag_rt_shadow_top_frame(const stag_rt_t *rt);
/* These walk the frames: for tests and debugging. */
size_t stag_rt_shadow_depth(const stag_rt_t *rt);
size_t stag_rt_shadow_slot_count(const stag_rt_t *rt);
size_t stag_rt_shadow_top_slots(const stag_rt_t *rt);
void *stag_rt_shadow_get(const stag_rt_t *rt, size_t abs_index);
void stag_rt_shadow_set(stag_rt_t *rt, size_t abs_index, void *ptr);

/* Global & Extra Roots. Both unregister APIs remove the most recent
 * registration for that base, preserving the order of all remaining ranges.
 * Null bases and pointer-free ranges do not register; missing bases are a no-op. */
void stag_rt_register_global_roots_desc(stag_rt_t *rt, void *base, uint64_t desc);
void stag_rt_unregister_global_roots_desc(stag_rt_t *rt, void *base);
void stag_rt_register_global_roots(stag_rt_t *rt, void **ptrs, size_t count);
void stag_rt_unregister_global_roots(stag_rt_t *rt, void **ptrs);
void stag_rt_set_extra_roots(stag_rt_t *rt,
                             stag_root_visit_fn visit,
                             void *userdata);

/* Exceptions & String Allocation (explicit-instance) */
void stag_rt_exn_push(stag_rt_t *rt, stag_exn_frame_t *frame);
void stag_rt_exn_pop(stag_rt_t *rt, stag_exn_frame_t *frame);
STAG_NORETURN void stag_rt_raise(stag_rt_t *rt, void *exn_block);
void *stag_rt_take_pending_exn(stag_rt_t *rt);
/* Appends [names[0..count-1]] at exception IDs [first_id..first_id+count-1],
 * growing the table as needed without disturbing other IDs. Each pointed-to
 * C string is borrowed and must remain valid for the lifetime of [rt]. */
void stag_rt_register_exn_names(stag_rt_t *rt,
                                size_t first_id,
                                const char *const *names,
                                size_t count);
int64_t stag_rt_exn_fresh_id(stag_rt_t *rt, const char *name);
void *stag_rt_alloc_exn_unit(stag_rt_t *rt, int64_t exn_id);
void *stag_rt_alloc_exn_string(stag_rt_t *rt, int64_t exn_id, const char *msg);
void *stag_rt_alloc_exn_string_len(stag_rt_t *rt,
                                   int64_t exn_id,
                                   const char *msg,
                                   size_t len);
void *stag_rt_string_alloc(stag_rt_t *rt, const char *bytes, size_t len);
STAG_NORETURN void stag_rt_reached_error(stag_rt_t *rt, const char *loc);
STAG_NORETURN void stag_rt_runtime_error(stag_rt_t *rt,
                                         const char *loc,
                                         const char *msg);

/* Runtime Quotes, Splicing & Code Erasure (explicit-instance).
 * stag_rt_quote_build and stag_rt_quote_deserialize install the built-in AST
 * handle finalizer only when no custom handle_finalizer is set on [rt]; do not
 * mix custom handle finalizers with C quote handles on the same stag_rt_t. */
void *stag_rt_quote_build(stag_rt_t *rt,
                          const void *tmpl_bytes, uint64_t tmpl_len,
                          const void *static_ptrs,
                          void *const *splices, uint64_t num_splices,
                          int64_t level);
void *stag_rt_quote_build_captured(stag_rt_t *rt,
                                   const void *tmpl_bytes, uint64_t tmpl_len,
                                   const void *static_ptrs,
                                   void *const *splices, uint64_t num_splices,
                                   int64_t level,
                                   void *const *capture_srcs,
                                   uint64_t num_captures);
void *stag_rt_quote_deserialize(stag_rt_t *rt,
                                const void *tmpl_bytes, uint64_t tmpl_len,
                                const void *static_ptrs);
void stag_rt_code_erase(stag_rt_t *rt,
                        void *code_handle,
                        const void *layout_desc, uint64_t layout_desc_len,
                        const void *layout_static_ptrs,
                        const char *loc,
                        void *dst,
                        const void *seal_table,
                        int64_t caller_vp_id,
                        uint64_t root_ty_id);
void stag_rt_quote_register_seals(stag_rt_t *rt,
                                  const void *entries,
                                  uint64_t count);
void *stag_rt_code_erase_run(stag_rt_t *rt,
                             void *code_handle,
                             const char *loc,
                             void **dst_ast_bytes_p);

/* =========================================================================
 * Default Global-Instance ABI (for compiled Stag binaries)
 *
 * stag_rt_init accepts C's main(argc, argv); stag_argv() returns argv[1..argc-1]
 * matching `stag run`. stag_rt_shutdown is idempotent.
 * ========================================================================= */

void stag_rt_init(int argc, char **argv);
void stag_rt_shutdown(void);

/* GC & Heap */
void stag_gc_set_config(size_t space_overhead, size_t min_words);
void *stag_gc_alloc(uint64_t header);
void *stag_gc_alloc_array(const stag_array_desc_t *desc, uint64_t capacity);
void stag_gc_collect(void);
const char *stag_gc_check_invariants(void);
stag_gc_stats_t stag_gc_stats(void);

/* Heap words, data stack words allocated and collections, since start-up. */
void stag_alloc_counters(int64_t *out);

/* Prints [Uncaught exception ...] and a newline to the [FILE *] [out]. */
void stag_fprint_uncaught_exn(void *out, void *exn_block);
void *stag_heap_block_start(const void *addr);
bool stag_heap_owns(const void *addr);

/* Data Stack */
stag_region_mark_t stag_region_enter(void);
void stag_region_exit(stag_region_mark_t mark);
void *stag_region_alloc(uint64_t header);
void *stag_region_alloc_array(const stag_array_desc_t *desc, uint64_t capacity);
bool stag_data_stack_contains(const void *addr);
bool stag_data_stack_live_contains(const void *addr);
void stag_clear_dead_region_ptrs(void **slots, size_t count);
void stag_clear_dead_region_ptrs_frame(void *frame, uint64_t frame_desc);

/* Shadow Stack & Global Roots (same registration semantics as stag_rt_*). */
void *stag_shadow_push_frame(uint64_t frame_desc);
void stag_shadow_pop_frame(void);
void **stag_shadow_push(size_t n_slots);
void stag_shadow_pop(size_t n_slots);
size_t stag_shadow_depth(void);
/* The shadow stack compiled code pushes frames on, inline (see
 * docs/perf-calls.md): its fields at STAG_SHADOW_STACK_OFF_*, its frames'
 * at STAG_SHADOW_FRAME_OFF_*. The slow paths move to the next chunk with
 * [bytes] allocated at its start, and back to the previous chunk when its
 * first frame is popped. */
struct stag_shadow_stack;
extern struct stag_shadow_stack *stag_shadow_current;
void *stag_shadow_enter_chunk(uint64_t bytes);
void stag_shadow_leave_chunk(void);
void stag_register_global_roots_desc(void *base, uint64_t desc);
void stag_unregister_global_roots_desc(void *base);
void stag_register_global_roots(void **ptrs, size_t count);
void stag_unregister_global_roots(void **ptrs);
void stag_register_static_blocks(const void *const *blocks, size_t count);

/* Exceptions & Fatal Runtime Errors */
void stag_exn_push(stag_exn_frame_t *frame);
void stag_exn_pop(stag_exn_frame_t *frame);
STAG_NORETURN void stag_raise(void *exn_block);
void *stag_take_pending_exn(void);

/* Registers [names[0..count-1]] at exception IDs [first_id..first_id+count-1],
 * growing the table as needed without disturbing other IDs. Each pointed-to
 * C string is borrowed and must remain valid until runtime shutdown. */
void stag_register_exn_names(size_t first_id,
                             const char *const *names,
                             size_t count);
int64_t stag_exn_fresh_id(const char *name);
void *stag_alloc_exn_unit(int64_t exn_id);
void *stag_alloc_exn_string(int64_t exn_id, const char *msg);
void *stag_alloc_exn_string_len(int64_t exn_id, const char *msg, size_t len);
int64_t stag_exn_id(const void *exn_block);
void *stag_exn_payload_ptr(const void *exn_block, size_t ptr_index);

STAG_NORETURN void stag_match_failure(const char *loc);
STAG_NORETURN void stag_reached_error(const char *loc);
STAG_NORETURN void stag_runtime_error(const char *loc, const char *msg);
STAG_NORETURN void stag_exit(int64_t code);

/* Runtime Quotes, Splicing & Code Erasure (default global-instance) */
void *stag_quote_build(const void *tmpl_bytes, uint64_t tmpl_len,
                       const void *static_ptrs,
                       void *const *splices, uint64_t num_splices,
                       int64_t level);
/* As stag_quote_build, with the values the code captures, for Stag.Code.run:
   the template's capture table describes each, [capture_srcs[i]] holds its
   source address (or for a polymorphic capture, a pointer to its owner handle
   slot, or NULL). */
void *stag_quote_build_captured(const void *tmpl_bytes, uint64_t tmpl_len,
                                const void *static_ptrs,
                                void *const *splices, uint64_t num_splices,
                                int64_t level,
                                void *const *capture_srcs,
                                uint64_t num_captures);
void *stag_quote_deserialize(const void *tmpl_bytes, uint64_t tmpl_len,
                             const void *static_ptrs);
void stag_code_erase(void *code_handle,
                     const void *layout_desc, uint64_t layout_desc_len,
                     const void *layout_static_ptrs,
                     const char *loc,
                     void *dst,
                     const void *seal_table,
                     int64_t caller_vp_id,
                     uint64_t root_ty_id);
void stag_quote_register_seals(const void *entries, uint64_t count);
/* Serializes the typed AST of [code_handle] into a Stag string stored in
   [*dst_ast_bytes_p] (for [stag_jit_run]), and returns a block of
   [count][type id of each], then the boxed value of each captured local. */
void *stag_code_erase_run(void *code_handle,
                          const char *loc,
                          void **dst_ast_bytes_p);

/* What the ID of a handle block made by the quote runtime addresses: every
   such record starts with this, and the handle finaliser dispatches on it. */
typedef enum {
  STAG_HANDLE_CODE = 1, /* a code value's AST (stag_quote.c) */
  STAG_HANDLE_JIT_OWNER = 2 /* a stag_jit_owner_t */
} stag_handle_kind_t;

typedef struct {
  stag_handle_kind_t kind;
} stag_handle_target_t;

/* The owner of the run object of a JIT compilation (lib/jit/src/session.ml):
   a handle block whose ID is the address of this record. The handle
   finaliser clears [block] when the collector sweeps the handle, after which
   the JIT may unload the object. [cell] is the object's untraced
   global the run's code loads its owner from: its closures and partial
   applications carry it in a pointer word, its frames in a shadow slot. */
typedef struct stag_jit_owner {
  stag_handle_target_t handle;
  void *block;
  void **cell;
} stag_jit_owner_t;

/* Installs the handle finaliser of quotes and JIT owners on the default
   runtime, unless one is set already. */
void stag_quote_install_handle_finalizer(void);

/* Compiles the serialized typed AST [ast_bytes] run at [site] of [program] (a
   [Stag_jit.Program_source.t] sexp) with the stag_jit_runner library [lib]
   (or $STAG_JIT_LIB), capturing [captures] (of stag_code_erase_run), and runs
   it, writing its result to [dst]. */
void stag_jit_run(const char *program, const char *lib, int64_t site,
                  void *ast_bytes, void *captures, void *dst);

/* =========================================================================
 * Integer Primitives (64-bit signed, trap-free)
 * ========================================================================= */

int64_t stag_int_div(int64_t a, int64_t b);
int64_t stag_int_rem(int64_t a, int64_t b);
int64_t stag_int_compare(int64_t a, int64_t b);

/* =========================================================================
 * Strings & Characters
 *
 * String layout: Header.bytes (exact byte length in bits [8..63]) followed by
 * raw bytes at offset 0 (not NUL-terminated).
 * list[string] layout: Nil = NULL; Cons = Ptr_only(size=2) {hd, tl}.
 * option[string] layout: None = NULL; Some s = s.
 * ========================================================================= */

void *stag_string_alloc(const char *bytes, size_t len);
size_t stag_string_len(const void *str);
const char *stag_string_data(const void *str);
void *stag_string_append(void *a, void *b);
void *stag_string_sub(void *s, int64_t start, int64_t len);
void *stag_string_concat(void *sep, void *list_ptr);
uint8_t stag_string_equal(const void *a, const void *b);
int64_t stag_string_compare(const void *a, const void *b);
uint8_t stag_string_get(const void *s, int64_t idx);
void *stag_string_of_int(int64_t n);
void *stag_string_of_char(uint8_t c);
void *stag_string_of_bool(uint8_t b);
int64_t stag_int_of_string(const void *s);
uint8_t stag_char_of_code(int64_t n);

/* =========================================================================
 * I/O & System Primitives
 * ========================================================================= */

void stag_print_string(const void *s);
void stag_print_endline(const void *s);
void stag_print_int(int64_t n);
void stag_print_char(uint8_t c);
void stag_print_newline(void);
void stag_flush(void);
void stag_flush_stdout(void);
void stag_prerr_string(const void *s);
void stag_prerr_endline(const void *s);

void *stag_read_line(void);
void *stag_read_all_stdin(void);
void *stag_read_file(const void *path);
void stag_write_file(const void *path, const void *data);

uint8_t stag_file_exists(const void *path);
void stag_remove_file(const void *path);
void stag_rename_file(const void *old_path, const void *new_path);
void stag_mkdir(const void *path, int64_t mode);
void *stag_readdir(const void *path);
void *stag_getenv(const void *name);
void *stag_argv(void);

#ifdef __cplusplus
}
#endif

#endif /* STAG_RT_H */
