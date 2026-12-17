#ifndef STAG_RT_INTERNAL_H
#define STAG_RT_INTERNAL_H

#include "stag_desc_pool.h"
#include "stag_quote.h"
#include "stag_rt.h"

#include <stddef.h>
#include <stdint.h>

/* =========================================================================
 * Internal Constants
 * ========================================================================= */

#define STAG_PAGE_SHIFT       16U
#define STAG_PAGE_BYTES       ((size_t)1U << STAG_PAGE_SHIFT) /* 64 KiB */
#define STAG_ARENA_PAGES      64U
#define STAG_MAX_SMALL_WORDS  1024U
#define STAG_NUM_CLASSES      36U

#define STAG_GC_ERR_BUF_SIZE     ((size_t)512U)
#define STAG_CAPTURE_CHUNK_SLOTS ((size_t)64U)
#define STAG_FRESH_EXN_ID_BASE   ((int64_t)1LL << 62)

/* Compiled code's entry points (stag_gc_alloc, stag_region_alloc,
 * stag_clear_dead_region_ptrs_frame) trust the headers the compiler built; a
 * runtime built with -DSTAG_RT_DEBUG checks them too. The stag_rt_* API
 * always checks. */
#ifdef STAG_RT_DEBUG
#define STAG_RT_CHECK_COMPILED_HEADERS 1
#else
#define STAG_RT_CHECK_COMPILED_HEADERS 0
#endif

/* The default runtime instance (stag_rt_init), or NULL. */
extern stag_rt_t *stag_rt_default_instance;

/* Aborts; out of line, so that its callers stay small. */
_Noreturn void stag_rt_default_uninitialized(const char *fn_name);

/* Strict-aliasing-safe word accessors for runtime blocks. */
static inline void *stag_load_ptr(const void *block, size_t word_index) {
  void *ptr = NULL;
  memcpy(&ptr, (const char *)block + (word_index * sizeof(void *)), sizeof(ptr));
  return ptr;
}

static inline void stag_store_ptr(void *block, size_t word_index, void *ptr) {
  memcpy((char *)block + (word_index * sizeof(void *)), &ptr, sizeof(ptr));
}

/* =========================================================================
 * Subsystem State Structs (embedded inside struct stag_rt)
 * ========================================================================= */

typedef struct {
  uint64_t key;
  uint64_t owner;
} stag_pt_entry_t;

typedef struct {
  stag_pt_entry_t *entries;
  unsigned bits;
  size_t length;
} stag_page_table_t;

typedef struct stag_arena {
  char *base;
  bool free_map[STAG_ARENA_PAGES];
  size_t free_pages;
  size_t hint;
  struct stag_arena *next;
} stag_arena_t;

typedef struct stag_region {
  char *base;
  stag_arena_t *arena; /* NULL if backed by dedicated chunk */
  size_t first_page;
  size_t pages;
  bool is_large;
  unsigned class_index;
  size_t slot_bytes;
  size_t slots;
  struct stag_region *next;
} stag_region_t;

typedef struct {
  uint8_t class_of_words[STAG_MAX_SMALL_WORDS + 1U];
  void *free_lists[STAG_NUM_CLASSES];
  stag_page_table_t page_table;
  stag_arena_t *arenas;   /* oldest first */
  stag_region_t *regions; /* latest first */
  uint64_t live_blocks;
  uint64_t live_words;
  stag_handle_finalizer_fn handle_finalizer;
  void *handle_finalizer_userdata;
} stag_heap_state_t;

typedef struct stag_static_seg {
  char *base;
  size_t cap;
  size_t used;
  struct stag_static_seg *next;
} stag_static_seg_t;

typedef struct {
  stag_static_seg_t *segments;
  stag_static_seg_t *current;
  const void **registered_blocks;
  size_t registered_count;
  size_t registered_cap;
} stag_static_state_t;

typedef struct {
  char *base;
  char *limit;
  char *end; /* used end when this segment is before the current segment */
  size_t capacity;
} stag_ds_segment_t;

typedef struct {
  char *top;
  char *limit;
  size_t cur_seg;
  stag_ds_segment_t *segs;
  size_t seg_count;
  size_t seg_cap;

  size_t depth;
  size_t region_cap;
  uint64_t *positions;
  uint64_t *generations;
} stag_data_stack_t;

/* Shadow stack: the part compiled code pushes and pops on inline, and its
 * frames, are structs generated from lib/runtime/gen/gen_abi.ml (see
 * docs/perf-calls.md). */
typedef struct stag_shadow_frame stag_shadow_frame_t;

/* Frames live in a chain of chunks. A chunk records the state of the
 * previous one to restore when its first frame is popped. */
typedef struct stag_ss_chunk {
  struct stag_ss_chunk *prev;
  struct stag_ss_chunk *next; /* kept for reuse after it is left */
  char *limit;
  char *saved_top;
  char *saved_limit;
  char *saved_chunk_start;
  char frames[];
} stag_ss_chunk_t;

typedef struct {
  struct stag_shadow_stack_abi abi;
  stag_ss_chunk_t *chunk;
  stag_ss_chunk_t *bottom;
} stag_shadow_stack_t;

typedef struct {
  void *base;
  uint64_t desc;
} stag_global_range_t;

typedef struct {
  size_t space_overhead;
  size_t min_words;

  uint64_t live_footprint_words;
  uint64_t allocated_words;
  stag_gc_stats_t stats;
  uint64_t total_heap_words;
  uint64_t total_stack_words;

  void **mark_stack;
  size_t mark_top;
  size_t mark_cap;

  stag_global_range_t *globals;
  size_t globals_count;
  size_t globals_cap;

  stag_root_visit_fn extra_roots_visit;
  void *extra_roots_userdata;

  char err_buf[STAG_GC_ERR_BUF_SIZE];
} stag_gc_state_t;

typedef struct {
  stag_exn_frame_t *top;
  void *pending_exn;
  const char **names;
  size_t names_count;
  size_t names_cap;
  char **fresh_names;
  size_t fresh_names_count;
  size_t fresh_names_cap;
} stag_exn_state_t;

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

/* Opt-in checks for testing, from the environment variable STAG_GC_DEBUG
 * (see lib/llvm/src/gc_debug.mli): a default GC configuration collecting at
 * every allocation (an explicit one replaces it), and freed heap blocks
 * filled with junk so reads through a dangling pointer show. */
typedef struct {
  bool junk_freed;
} stag_rt_debug_t;

#define STAG_RT_DEBUG_JUNK_BYTE 0xA5

struct stag_rt {
  bool initialized;
  stag_rt_debug_t debug;
  stag_heap_state_t heap;
  stag_static_state_t static_data;
  stag_desc_pool_t desc_pool;
  stag_data_stack_t ds;
  stag_shadow_stack_t ss;
  stag_gc_state_t gc;
  stag_exn_state_t exn;
  stag_capture_pool_t capture_pool;
  uint64_t next_quote_stamp;
  int argc;
  char **argv;
};

static inline void stag_rt_require(const stag_rt_t *rt, const char *fn_name) {
  if (rt == NULL || !rt->initialized) {
    stag_rt_fatal("%s: runtime not initialized", fn_name);
  }
}

/* Makes [rt] (or none, if NULL) the default runtime, which compiled code
 * pushes on: the only writer of stag_rt_default_instance and
 * stag_shadow_current. */
void stag_rt_set_default(stag_rt_t *rt);

/* Returns the default runtime instance, or aborts if uninitialized. */
static inline stag_rt_t *stag_rt_require_default(const char *fn_name) {
  stag_rt_t *rt = stag_rt_default_instance;
  if (__builtin_expect(rt == NULL || !rt->initialized, 0)) {
    stag_rt_default_uninitialized(fn_name);
  }
  return rt;
}

/* =========================================================================
 * Heap & Static Data Internals (stag_heap.c)
 * ========================================================================= */

typedef struct stag_sweep_stats {
  uint64_t freed_blocks;
  uint64_t freed_words;
  uint64_t kept_blocks;
  uint64_t kept_words;
  uint64_t kept_footprint_words;
} stag_sweep_stats_t;

typedef void (*stag_block_iter_fn)(void *block, size_t slot_bytes, void *ctx);

void stag_heap_init_rt(stag_rt_t *rt);
void stag_heap_finalize_handles_rt(stag_rt_t *rt);
void stag_heap_shutdown_rt(stag_rt_t *rt);
void *stag_heap_alloc_rt(stag_rt_t *rt, uint64_t header);
/* Without checking [header]. */
void *stag_heap_alloc_trusted_rt(stag_rt_t *rt, uint64_t header);
void *stag_heap_alloc_array_rt(stag_rt_t *rt,
                               const stag_array_desc_t *desc,
                               uint64_t capacity);
uint64_t stag_heap_footprint_words_for_size_rt(const stag_rt_t *rt,
                                               uint64_t words);
uint64_t stag_heap_footprint_words_rt(const stag_rt_t *rt, uint64_t header);
stag_sweep_stats_t stag_heap_sweep_rt(stag_rt_t *rt);
void stag_heap_iter_rt(const stag_rt_t *rt, stag_block_iter_fn fn, void *ctx);

void stag_static_init_rt(stag_rt_t *rt);
void stag_static_shutdown_rt(stag_rt_t *rt);
bool stag_static_is_block_base_rt(const stag_rt_t *rt, const void *addr);

void stag_desc_pool_init_rt(stag_rt_t *rt);
void stag_desc_pool_shutdown_rt(stag_rt_t *rt);

/* =========================================================================
 * Header Validation & Single-Source-of-Truth Pointer Scanning (stag_gc.c)
 * ========================================================================= */

/* Returns NULL if valid, else a static error message string. */
const char *stag_validate_array_desc(const stag_array_desc_t *desc);
const char *stag_validate_fixed_header(uint64_t header,
                                       bool allow_handle,
                                       bool allow_immortal,
                                       bool allow_marked);
const char *stag_validate_block_header(uint64_t header,
                                       bool allow_handle,
                                       bool allow_immortal,
                                       bool allow_marked);

/* Computes total payload words = 1 + (capacity * elem_bytes + 7) / 8 with
 * overflow checking; aborts on invalid desc or overflow. */
uint64_t stag_array_alloc_size_words(const stag_array_desc_t *desc,
                                     uint64_t capacity,
                                     const char *where);

/* Callback receives pointer to the 8-byte pointer slot (in block/frame/global)
 * and its word index relative to the base. Returns false to stop scanning early. */
typedef bool (*stag_ptr_slot_fn)(void *slot_addr, size_t word_index, void *ctx);

/* Single-source-of-truth scanning helpers: zero duplicated bitmap loops! */
bool stag_scan_fixed_desc_ptrs(void *base,
                               uint64_t desc,
                               stag_ptr_slot_fn fn,
                               void *ctx);
bool stag_scan_block_ptrs(void *block,
                          uint64_t header,
                          stag_ptr_slot_fn fn,
                          void *ctx);

/* =========================================================================
 * Data Stack & Shadow Stack Internals (stag_stack.c)
 * ========================================================================= */

void stag_stack_init_rt(stag_rt_t *rt);
void stag_stack_shutdown_rt(stag_rt_t *rt);

/* Data stack state snapshot/unwind for exception handling. */
void stag_data_stack_capture_rt(const stag_rt_t *rt,
                                stag_region_mark_t *out_mark,
                                size_t *out_depth,
                                uint64_t *out_pos);
void stag_data_stack_unwind_rt(stag_rt_t *rt,
                               stag_region_mark_t target_mark,
                               size_t target_depth,
                               uint64_t target_pos);

/* Direct segment walking for GC mark and invariant checking. */
size_t stag_data_stack_live_segments_rt(const stag_rt_t *rt);
char *stag_data_stack_segment_base_rt(const stag_rt_t *rt, size_t seg);
char *stag_data_stack_segment_end_rt(const stag_rt_t *rt, size_t seg);

/* Shadow stack walking & unwinding. */
void stag_shadow_unwind_rt(stag_rt_t *rt, void *target_frame);
void stag_shadow_clear_dead_region_ptrs_rt(stag_rt_t *rt);
bool stag_shadow_iter_roots_rt(const stag_rt_t *rt,
                               stag_ptr_slot_fn fn,
                               void *ctx);

/* =========================================================================
 * GC Internals (stag_gc.c)
 * ========================================================================= */

void stag_gc_init_rt(stag_rt_t *rt);
void stag_gc_shutdown_rt(stag_rt_t *rt);

/* =========================================================================
 * Exception Internals (stag_exn.c)
 * ========================================================================= */

void stag_exn_init_rt(stag_rt_t *rt);
void stag_exn_shutdown_rt(stag_rt_t *rt);

/* =========================================================================
 * Primitives & Quote Internals (stag_prim.c, stag_quote.c)
 * ========================================================================= */

void stag_prim_shutdown_rt(stag_rt_t *rt);
void stag_quote_shutdown_rt(stag_rt_t *rt);

#endif /* STAG_RT_INTERNAL_H */
