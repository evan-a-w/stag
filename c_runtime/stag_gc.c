#define _POSIX_C_SOURCE 200809L

#include "stag_rt_internal.h"

#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define STAG_GC_DEFAULT_OVERHEAD  ((size_t)120U)
#define STAG_GC_DEFAULT_MIN_WORDS ((size_t)32768U)
#define STAG_GC_INIT_MARK_CAP     ((size_t)1024U)

static void *xmalloc(size_t bytes) {
  void *p = malloc(bytes);
  if (p == NULL) {
    stag_rt_fatal("out of memory (malloc %zu bytes)", bytes);
  }
  return p;
}

static void *xrealloc(void *ptr, size_t bytes) {
  void *p = realloc(ptr, bytes);
  if (p == NULL) {
    stag_rt_fatal("out of memory (realloc %zu bytes)", bytes);
  }
  return p;
}

/* =========================================================================
 * Single-Source-of-Truth Header Validation & Pointer Scanning
 * ========================================================================= */

static bool bitmap_tail_is_clean(const uint64_t *bitmap, uint32_t ptrdata_words) {
  uint32_t rem = ptrdata_words % 64U;
  if (rem == 0U) {
    return true;
  }
  uint64_t last = bitmap[ptrdata_words / 64U];
  uint64_t valid_mask = (UINT64_C(1) << rem) - 1ULL;
  return (last & ~valid_mask) == 0ULL;
}

const char *stag_validate_array_desc(const stag_array_desc_t *desc) {
  if (desc == NULL) {
    return "NULL array descriptor";
  }
  if (((uintptr_t)desc & 7U) != 0U) {
    return "unaligned array descriptor";
  }
  if (((uintptr_t)desc >> STAG_HEADER_UPPER_BITS) != 0U) {
    return "array descriptor address exceeds 56 bits";
  }
  if (desc->elem_ptrdata_words > 0U) {
    if ((desc->elem_bytes % 8U) != 0U) {
      return "array descriptor elem_bytes not multiple of 8 with pointers";
    }
    if ((uint64_t)desc->elem_ptrdata_words * 8ULL > (uint64_t)desc->elem_bytes) {
      return "array descriptor elem_ptrdata_words exceeds elem_bytes";
    }
    if (!bitmap_tail_is_clean(desc->elem_bitmap, desc->elem_ptrdata_words)) {
      return "array descriptor elem_bitmap has bits past elem_ptrdata_words";
    }
  }
  return NULL;
}

const char *stag_validate_block_header(uint64_t header,
                                       bool allow_handle,
                                       bool allow_immortal,
                                       bool allow_marked) {
  uint8_t color = stag_header_color(header);
  if (color > STAG_COLOR_IMMORTAL) {
    return "invalid block color";
  }
  if (color == STAG_COLOR_MARKED && !allow_marked) {
    return "unexpected Marked block color";
  }
  if (color == STAG_COLOR_IMMORTAL && !allow_immortal) {
    return "unexpected Immortal block color";
  }

  uint8_t kind = stag_header_kind(header);
  switch (kind) {
    case STAG_KIND_PTR_ONLY:
    case STAG_KIND_BYTES:
      return NULL;

    case STAG_KIND_HANDLE: {
      if (!allow_handle) {
        return "Handle kind not allowed here";
      }
      uint64_t words = header >> STAG_HEADER_SIZE_SHIFT;
      uint64_t low = (header >> STAG_HEADER_UPPER_SHIFT) & STAG_HEADER_LOW_MASK;
      if (words < 1ULL || low != 1ULL) {
        return "invalid handle header";
      }
      return NULL;
    }

    case STAG_KIND_INLINE_BITMAP: {
      uint32_t size_words = stag_header_inline_size_words(header);
      if (size_words > STAG_HEADER_MAX_INLINE_WORDS) {
        return "inline bitmap size_words exceeds 50";
      }
      uint64_t bits = stag_header_inline_bitmap_bits(header);
      uint64_t mask = (size_words == 0U) ? 0ULL : ((UINT64_C(1) << size_words) - 1ULL);
      if ((bits & ~mask) != 0ULL) {
        return "inline bitmap has set bits beyond size_words";
      }
      return NULL;
    }

    case STAG_KIND_DESC_FIXED: {
      const stag_type_desc_t *td = stag_header_type_desc(header);
      if (td == NULL || (((uintptr_t)td & 7U) != 0U)) {
        return "invalid type descriptor pointer";
      }
      if (td->ptrdata_words > td->size_words) {
        return "type descriptor ptrdata_words > size_words";
      }
      if (td->ptrdata_words > 0U &&
          !bitmap_tail_is_clean(td->bitmap, td->ptrdata_words)) {
        return "type descriptor bitmap has bits past ptrdata_words";
      }
      return NULL;
    }

    case STAG_KIND_DESC_ARRAY: {
      const stag_array_desc_t *ad = stag_header_array_desc(header);
      return stag_validate_array_desc(ad);
    }

    case STAG_KIND_FREE:
    default:
      return "invalid block kind";
  }
}

const char *stag_validate_fixed_header(uint64_t header,
                                       bool allow_handle,
                                       bool allow_immortal,
                                       bool allow_marked) {
  if (stag_header_kind(header) == STAG_KIND_DESC_ARRAY) {
    return "Desc_array header requires array allocator";
  }
  return stag_validate_block_header(header, allow_handle, allow_immortal,
                                    allow_marked);
}

uint64_t stag_array_alloc_size_words(const stag_array_desc_t *desc,
                                     uint64_t capacity,
                                     const char *where) {
  const char *err = stag_validate_array_desc(desc);
  if (err != NULL) {
    stag_rt_fatal("%s: %s", where, err);
  }
  uint64_t elem_bytes = (uint64_t)desc->elem_bytes;
  if (elem_bytes > 0ULL && capacity > (UINT64_MAX - 7ULL) / elem_bytes) {
    stag_rt_fatal("%s: array size overflow (capacity=%" PRIu64 ", elem_bytes=%" PRIu64 ")",
                  where, capacity, elem_bytes);
  }
  uint64_t payload_bytes = capacity * elem_bytes;
  uint64_t data_words = (payload_bytes + 7ULL) >> 3;
  if (data_words > ((uint64_t)SIZE_MAX / 8ULL) - 2ULL) {
    stag_rt_fatal("%s: array allocation too large (%" PRIu64 " words)",
                  where, data_words);
  }
  return 1ULL + data_words;
}

static bool scan_bitmap_words(void *base,
                              size_t base_word,
                              const uint64_t *bitmap,
                              uint32_t ptrdata_words,
                              stag_ptr_slot_fn fn,
                              void *ctx) {
  size_t n_words = stag_bitmap_word_count(ptrdata_words);
  for (size_t wi = 0; wi < n_words; wi++) {
    uint64_t bits = bitmap[wi];
    while (bits != 0ULL) {
      unsigned bit = (unsigned)__builtin_ctzll(bits);
      size_t word_idx = base_word + wi * 64U + (size_t)bit;
      if (!fn((char *)base + (word_idx * 8U), word_idx, ctx)) {
        return false;
      }
      bits &= bits - 1ULL;
    }
  }
  return true;
}

bool stag_scan_fixed_desc_ptrs(void *base,
                               uint64_t desc,
                               stag_ptr_slot_fn fn,
                               void *ctx) {
  switch (stag_header_kind(desc)) {
    case STAG_KIND_PTR_ONLY: {
      uint64_t n = desc >> STAG_HEADER_UPPER_SHIFT;
      for (uint64_t i = 0; i < n; i++) {
        if (!fn((char *)base + ((size_t)i * 8U), (size_t)i, ctx)) {
          return false;
        }
      }
      return true;
    }

    case STAG_KIND_HANDLE: {
      uint64_t n = desc >> STAG_HEADER_SIZE_SHIFT;
      for (uint64_t i = 1; i < n; i++) {
        if (!fn((char *)base + ((size_t)i * 8U), (size_t)i, ctx)) {
          return false;
        }
      }
      return true;
    }

    case STAG_KIND_INLINE_BITMAP: {
      uint64_t bits = stag_header_inline_bitmap_bits(desc);
      while (bits != 0ULL) {
        unsigned bit = (unsigned)__builtin_ctzll(bits);
        if (!fn((char *)base + ((size_t)bit * 8U), (size_t)bit, ctx)) {
          return false;
        }
        bits &= bits - 1ULL;
      }
      return true;
    }

    case STAG_KIND_DESC_FIXED: {
      const stag_type_desc_t *td = stag_header_type_desc(desc);
      return scan_bitmap_words(base, 0U, td->bitmap, td->ptrdata_words, fn, ctx);
    }

    case STAG_KIND_BYTES:
    case STAG_KIND_FREE:
    default:
      return true;
  }
}

bool stag_scan_block_ptrs(void *block,
                          uint64_t header,
                          stag_ptr_slot_fn fn,
                          void *ctx) {
  if (stag_header_kind(header) == STAG_KIND_DESC_ARRAY) {
    const stag_array_desc_t *ad = stag_header_array_desc(header);
    if (ad->elem_ptrdata_words == 0U) {
      return true;
    }
    uint64_t capacity = 0;
    memcpy(&capacity, block, sizeof(capacity));
    size_t elem_words = (size_t)(ad->elem_bytes / 8U);
    for (uint64_t i = 0; i < capacity; i++) {
      size_t base_word = STAG_ARRAY_CAPACITY_BYTES / sizeof(uint64_t) +
                         (size_t)i * elem_words;
      if (!scan_bitmap_words(block, base_word, ad->elem_bitmap,
                             ad->elem_ptrdata_words, fn, ctx)) {
        return false;
      }
    }
    return true;
  }
  return stag_scan_fixed_desc_ptrs(block, header, fn, ctx);
}

/* =========================================================================
 * GC Lifecycle & Global Roots
 * ========================================================================= */

void stag_gc_init_rt(stag_rt_t *rt, bool debug) {
  stag_gc_state_t *gc = &rt->gc;
  memset(gc, 0, sizeof(*gc));
  /* Debugging, no threshold: every allocation collects. */
  gc->space_overhead = debug ? 0U : STAG_GC_DEFAULT_OVERHEAD;
  gc->min_words = debug ? 0U : STAG_GC_DEFAULT_MIN_WORDS;
  gc->mark_cap = STAG_GC_INIT_MARK_CAP;
  gc->mark_stack = (void **)xmalloc(gc->mark_cap * sizeof(void *));
}

void stag_gc_shutdown_rt(stag_rt_t *rt) {
  stag_gc_state_t *gc = &rt->gc;
  free(gc->mark_stack);
  free(gc->globals);
  memset(gc, 0, sizeof(*gc));
}

void stag_rt_set_gc_config(stag_rt_t *rt, size_t space_overhead, size_t min_words) {
  stag_rt_require(rt, "stag_rt_set_gc_config");
  rt->gc.space_overhead = space_overhead;
  rt->gc.min_words = min_words;
}

void stag_rt_register_global_roots_desc(stag_rt_t *rt, void *base, uint64_t desc) {
  stag_rt_require(rt, "stag_rt_register_global_roots_desc");
  const char *err = stag_validate_fixed_header(
      desc, /*allow_handle=*/false, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_register_global_roots_desc: %s", err);
  }
  if (base == NULL || !stag_header_has_ptrs(desc)) {
    return;
  }
  stag_gc_state_t *gc = &rt->gc;
  if (gc->globals_count == gc->globals_cap) {
    if (gc->globals_cap > SIZE_MAX / 2U ||
        (gc->globals_cap != 0 &&
         (gc->globals_cap * 2U) > SIZE_MAX / sizeof(stag_global_range_t))) {
      stag_rt_fatal("stag_rt_register_global_roots_desc: table overflow");
    }
    size_t new_cap = (gc->globals_cap == 0) ? 8U : (gc->globals_cap * 2U);
    gc->globals = (stag_global_range_t *)xrealloc(
        gc->globals, new_cap * sizeof(stag_global_range_t));
    gc->globals_cap = new_cap;
  }
  gc->globals[gc->globals_count].base = base;
  gc->globals[gc->globals_count].desc = stag_header_with_color(desc, STAG_COLOR_UNMARKED);
  gc->globals_count++;
}

void stag_rt_unregister_global_roots_desc(stag_rt_t *rt, void *base) {
  stag_rt_require(rt, "stag_rt_unregister_global_roots_desc");
  if (base == NULL) {
    return;
  }
  stag_gc_state_t *gc = &rt->gc;
  for (size_t i = gc->globals_count; i > 0; i--) {
    size_t idx = i - 1U;
    if (gc->globals[idx].base == base) {
      size_t tail = gc->globals_count - 1U - idx;
      if (tail > 0) {
        memmove(&gc->globals[idx],
                &gc->globals[idx + 1U],
                tail * sizeof(stag_global_range_t));
      }
      gc->globals_count--;
      return;
    }
  }
}

void stag_rt_register_global_roots(stag_rt_t *rt, void **ptrs, size_t count) {
  stag_rt_require(rt, "stag_rt_register_global_roots");
  if (ptrs == NULL || count == 0U) {
    return;
  }
  stag_rt_register_global_roots_desc(
      rt, (void *)ptrs, stag_header_ptr_only((uint64_t)count, STAG_COLOR_UNMARKED));
}

void stag_rt_unregister_global_roots(stag_rt_t *rt, void **ptrs) {
  stag_rt_unregister_global_roots_desc(rt, (void *)ptrs);
}

void stag_rt_set_extra_roots(stag_rt_t *rt,
                             stag_root_visit_fn visit,
                             void *userdata) {
  stag_rt_require(rt, "stag_rt_set_extra_roots");
  rt->gc.extra_roots_visit = visit;
  rt->gc.extra_roots_userdata = userdata;
}

/* =========================================================================
 * Mark-Sweep Collector
 * ========================================================================= */

static void mark_push(stag_rt_t *rt, void *block) {
  stag_gc_state_t *gc = &rt->gc;
  if (gc->mark_top == gc->mark_cap) {
    if (gc->mark_cap > SIZE_MAX / 2U ||
        (gc->mark_cap * 2U) > SIZE_MAX / sizeof(void *)) {
      stag_rt_fatal("mark_push: mark stack overflow");
    }
    gc->mark_cap *= 2U;
    gc->mark_stack = (void **)xrealloc(gc->mark_stack, gc->mark_cap * sizeof(void *));
  }
  gc->mark_stack[gc->mark_top++] = block;
}

static inline void visit_word(stag_rt_t *rt, void *word) {
  if (stag_is_non_pointer(word)) {
    return;
  }
  void *block = stag_rt_heap_block_start(rt, word);
  if (block == NULL) {
    return;
  }
  uint64_t h = stag_header_load(block);
  uint8_t color = stag_header_color(h);
  if (color != STAG_COLOR_UNMARKED) {
    return;
  }
  stag_header_store(block, stag_header_with_color(h, STAG_COLOR_MARKED));
  uint64_t size_words = stag_block_size_words(block, h);
  rt->gc.stats.marked_blocks++;
  rt->gc.stats.marked_words += size_words;
  if (stag_header_has_ptrs(h)) {
    mark_push(rt, block);
  }
}

static bool mark_slot_cb(void *slot_addr, size_t word_index, void *ctx) {
  (void)word_index;
  void *word = NULL;
  memcpy(&word, slot_addr, sizeof(word));
  visit_word((stag_rt_t *)ctx, word);
  return true;
}

static void visit_extra_root(void *gc_ctx, void *ptr) {
  visit_word((stag_rt_t *)gc_ctx, ptr);
}

static void gc_mark(stag_rt_t *rt) {
  stag_gc_state_t *gc = &rt->gc;
  gc->mark_top = 0;
  gc->stats.marked_blocks = 0;
  gc->stats.marked_words = 0;

  /* 1. Shadow stack frames */
  stag_shadow_iter_roots_rt(rt, mark_slot_cb, rt);

  /* 2. Registered static globals + pending exception slot */
  for (size_t r = 0; r < gc->globals_count; r++) {
    stag_scan_fixed_desc_ptrs(gc->globals[r].base, gc->globals[r].desc,
                              mark_slot_cb, rt);
  }
  visit_word(rt, rt->exn.pending_exn);

  /* 3. Dynamic extra roots (e.g. OCaml Root_table / Globals) */
  if (gc->extra_roots_visit != NULL) {
    gc->extra_roots_visit(gc->extra_roots_userdata, visit_extra_root, rt);
  }

  /* 4. Live data-stack blocks */
  size_t n_segs = stag_data_stack_live_segments_rt(rt);
  for (size_t s = 0; s < n_segs; s++) {
    char *cur = stag_data_stack_segment_base_rt(rt, s);
    char *end = stag_data_stack_segment_end_rt(rt, s);
    while (cur < end) {
      void *block = cur + 8U;
      uint64_t h = stag_header_load(block);
      uint64_t size_words = stag_block_size_words(block, h);
      stag_scan_block_ptrs(block, h, mark_slot_cb, rt);
      cur += (size_t)((size_words + 1ULL) * 8ULL);
    }
  }

  /* 5. Drain mark stack (traces all pointer-bearing block kinds) */
  while (gc->mark_top > 0) {
    void *block = gc->mark_stack[--gc->mark_top];
    uint64_t h = stag_header_load(block);
    stag_scan_block_ptrs(block, h, mark_slot_cb, rt);
  }
}

void stag_rt_gc_collect(stag_rt_t *rt) {
  stag_rt_require(rt, "stag_rt_gc_collect");
  gc_mark(rt);
  stag_sweep_stats_t sweep = stag_heap_sweep_rt(rt);
  rt->gc.live_footprint_words = sweep.kept_footprint_words;
  rt->gc.allocated_words = 0;
  rt->gc.stats.collections++;
  rt->gc.stats.freed_blocks = sweep.freed_blocks;
  rt->gc.stats.freed_words = sweep.freed_words;
  rt->gc.stats.live_words = sweep.kept_words;
}

static bool should_collect(const stag_gc_state_t *gc, uint64_t words) {
  uint64_t overhead_limit = 0;
  if (gc->space_overhead > 0) {
    uint64_t overhead = (uint64_t)gc->space_overhead;
    uint64_t q_live = gc->live_footprint_words / 100ULL;
    uint64_t r_live = gc->live_footprint_words % 100ULL;
    if (q_live > UINT64_MAX / overhead) {
      overhead_limit = UINT64_MAX;
    } else {
      uint64_t part1 = q_live * overhead;
      uint64_t part2 = r_live * (overhead / 100ULL) +
                       (r_live * (overhead % 100ULL)) / 100ULL;
      overhead_limit = (part1 > UINT64_MAX - part2) ? UINT64_MAX : (part1 + part2);
    }
  }
  uint64_t threshold = ((uint64_t)gc->min_words > overhead_limit)
                           ? (uint64_t)gc->min_words
                           : overhead_limit;
  return words > threshold || gc->allocated_words > (threshold - words);
}

static void *gc_alloc_trusted(stag_rt_t *rt, uint64_t header) {
  uint64_t footprint = stag_heap_footprint_words_rt(rt, header);
  if (should_collect(&rt->gc, footprint)) {
    stag_rt_gc_collect(rt);
  }
  void *block = stag_heap_alloc_trusted_rt(rt, header);
  rt->gc.allocated_words += footprint;
  rt->gc.total_heap_words += footprint;
  return block;
}

void *stag_rt_gc_alloc(stag_rt_t *rt, uint64_t header) {
  stag_rt_require(rt, "stag_rt_gc_alloc");
  const char *err = stag_validate_fixed_header(
      header, /*allow_handle=*/true, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_gc_alloc: %s", err);
  }
  return gc_alloc_trusted(rt, header);
}

void *stag_rt_gc_alloc_array(stag_rt_t *rt,
                             const stag_array_desc_t *desc,
                             uint64_t capacity) {
  stag_rt_require(rt, "stag_rt_gc_alloc_array");
  uint64_t words = stag_array_alloc_size_words(desc, capacity,
                                               "stag_rt_gc_alloc_array");
  uint64_t footprint = stag_heap_footprint_words_for_size_rt(rt, words);
  if (should_collect(&rt->gc, footprint)) {
    stag_rt_gc_collect(rt);
  }
  void *block = stag_heap_alloc_array_rt(rt, desc, capacity);
  rt->gc.allocated_words += footprint;
  rt->gc.total_heap_words += footprint;
  return block;
}

stag_gc_stats_t stag_rt_gc_stats(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    stag_gc_stats_t zero = {0, 0, 0, 0, 0, 0};
    return zero;
  }
  return rt->gc.stats;
}

size_t stag_rt_gc_mark_stack_capacity(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0U;
  }
  return rt->gc.mark_cap;
}

/* =========================================================================
 * Invariant Checker (uses the single-source-of-truth scanning helpers)
 * ========================================================================= */

typedef enum {
  INV_ORIGIN_SHADOW = 0,
  INV_ORIGIN_GLOBAL = 1,
  INV_ORIGIN_HEAP = 2,
  INV_ORIGIN_STATIC = 3,
  INV_ORIGIN_DATA_STACK = 4,
} inv_origin_kind_t;

typedef struct {
  stag_rt_t *rt;
  const char *error;
  size_t index;
  inv_origin_kind_t kind;
  bool owner_is_immortal;
} inv_ctx_t;

static void set_inv_error(inv_ctx_t *ctx, const char *msg) {
  if (ctx->error != NULL) {
    return;
  }
  snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf), "%s", msg);
  ctx->error = ctx->rt->gc.err_buf;
}

static void check_heap_word(inv_ctx_t *ctx,
                            const char *origin,
                            bool owner_is_immortal,
                            void *word) {
  if (ctx->error != NULL || stag_is_non_pointer(word)) {
    return;
  }
  if (stag_rt_heap_owns(ctx->rt, word)) {
    void *target = stag_rt_heap_block_start(ctx->rt, word);
    if (target == NULL) {
      snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
               "%s: pointer into heap (%p) does not point to an allocated block",
               origin, word);
      ctx->error = ctx->rt->gc.err_buf;
      return;
    }
    if (owner_is_immortal &&
        stag_header_color(stag_header_load(target)) != STAG_COLOR_IMMORTAL) {
      snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
               "%s: immortal block points to mortal block (%p)", origin, target);
      ctx->error = ctx->rt->gc.err_buf;
    }
  }
}

static void check_no_data_stack(inv_ctx_t *ctx, const char *origin, void *word) {
  if (ctx->error != NULL || stag_is_non_pointer(word)) {
    return;
  }
  if (stag_rt_data_stack_contains(ctx->rt, word)) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "%s: forbidden pointer into data stack (%p)", origin, word);
    ctx->error = ctx->rt->gc.err_buf;
  }
}

static void check_local_word(inv_ctx_t *ctx, const char *origin, void *word) {
  check_heap_word(ctx, origin, false, word);
  if (ctx->error != NULL || stag_is_non_pointer(word)) {
    return;
  }
  if (stag_rt_data_stack_contains(ctx->rt, word) &&
      !stag_rt_data_stack_live_contains(ctx->rt, word)) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "%s: dangling pointer into data stack past live top (%p)",
             origin, word);
    ctx->error = ctx->rt->gc.err_buf;
  }
}

static bool check_slot_cb(void *slot_addr, size_t word_index, void *vctx) {
  inv_ctx_t *ctx = (inv_ctx_t *)vctx;
  if (ctx->error != NULL) {
    return false;
  }
  void *word = NULL;
  memcpy(&word, slot_addr, sizeof(word));

  char origin[96];
  switch (ctx->kind) {
    case INV_ORIGIN_SHADOW:
      snprintf(origin, sizeof(origin), "shadow_stack[%zu]", ctx->index);
      check_local_word(ctx, origin, word);
      ctx->index++;
      break;
    case INV_ORIGIN_GLOBAL:
      snprintf(origin, sizeof(origin), "global[%zu][%zu]", ctx->index, word_index);
      check_heap_word(ctx, origin, false, word);
      check_no_data_stack(ctx, origin, word);
      break;
    case INV_ORIGIN_HEAP:
      snprintf(origin, sizeof(origin), "heap block[%zu] word[%zu]",
               ctx->index, word_index);
      check_heap_word(ctx, origin, ctx->owner_is_immortal, word);
      check_no_data_stack(ctx, origin, word);
      break;
    case INV_ORIGIN_STATIC:
      snprintf(origin, sizeof(origin), "static block[%zu] word[%zu]",
               ctx->index, word_index);
      if (!stag_is_non_pointer(word) && stag_rt_heap_owns(ctx->rt, word)) {
        snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
                 "%s: static data points into the heap (%p)", origin, word);
        ctx->error = ctx->rt->gc.err_buf;
        return false;
      }
      check_no_data_stack(ctx, origin, word);
      break;
    case INV_ORIGIN_DATA_STACK:
      snprintf(origin, sizeof(origin), "data_stack block[%zu] word[%zu]",
               ctx->index, word_index);
      check_local_word(ctx, origin, word);
      break;
  }
  return ctx->error == NULL;
}

static void check_extra_root(void *vctx, void *ptr) {
  inv_ctx_t *ctx = (inv_ctx_t *)vctx;
  if (ctx->error != NULL) {
    return;
  }
  char origin[64];
  snprintf(origin, sizeof(origin), "extra_root[%zu]", ctx->index);
  check_heap_word(ctx, origin, false, ptr);
  check_no_data_stack(ctx, origin, ptr);
  ctx->index++;
}

/* [available] includes the header and comes from the allocator, not the
 * block. Bound the capacity by division before computing any byte products. */
static bool block_fits(const void *block, uint64_t h, size_t available) {
  size_t words = available / 8U;
  if (stag_header_kind(h) != STAG_KIND_DESC_ARRAY) {
    return stag_fixed_header_size_words(h) < words;
  }
  if (words < 2U) {
    return false;
  }
  uint64_t capacity;
  memcpy(&capacity, block, sizeof(capacity));
  uint32_t stride = stag_header_array_desc(h)->elem_bytes;
  return stride == 0U || capacity <= ((words - 2U) * 8U) / stride;
}

static void check_heap_block(void *block, size_t slot_bytes, void *vctx) {
  inv_ctx_t *ctx = (inv_ctx_t *)vctx;
  if (ctx->error != NULL) {
    return;
  }
  uint64_t h = stag_header_load(block);
  uint8_t color = stag_header_color(h);
  if (color == STAG_COLOR_MARKED) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): left Marked between collections",
             ctx->index, block);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  const char *err = stag_validate_block_header(
      h, /*allow_handle=*/true, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): %s", ctx->index, block, err);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  if (!block_fits(block, h, slot_bytes)) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): overruns heap slot", ctx->index, block);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  ctx->kind = INV_ORIGIN_HEAP;
  ctx->owner_is_immortal = (color == STAG_COLOR_IMMORTAL);
  stag_scan_block_ptrs(block, h, check_slot_cb, ctx);
  ctx->index++;
}

const char *stag_rt_gc_check_invariants(stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return "runtime not initialized";
  }

  inv_ctx_t ctx = {rt, NULL, 0, INV_ORIGIN_SHADOW, false};

  /* 1. Shadow stack roots (may hold live data-stack pointers). */
  for (stag_shadow_frame_t *f = rt->ss.abi.frame; f != NULL; f = f->prev) {
    const char *err = stag_validate_fixed_header(
        f->desc, /*allow_handle=*/false, /*allow_immortal=*/true,
        /*allow_marked=*/false);
    if (err != NULL) {
      snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
               "shadow_stack frame: %s", err);
      return rt->gc.err_buf;
    }
    if (!stag_scan_fixed_desc_ptrs((void *)f->data, f->desc, check_slot_cb, &ctx)) {
      return ctx.error;
    }
  }

  /* 2. Global roots + pending exception (must not point into data stack). */
  ctx.kind = INV_ORIGIN_GLOBAL;
  for (size_t r = 0; r < rt->gc.globals_count; r++) {
    const char *err = stag_validate_fixed_header(
        rt->gc.globals[r].desc, /*allow_handle=*/false, /*allow_immortal=*/true,
        /*allow_marked=*/false);
    if (err != NULL) {
      snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
               "global[%zu]: %s", r, err);
      return rt->gc.err_buf;
    }
    ctx.index = r;
    if (!stag_scan_fixed_desc_ptrs(rt->gc.globals[r].base,
                                   rt->gc.globals[r].desc,
                                   check_slot_cb, &ctx)) {
      return ctx.error;
    }
  }
  {
    void *pending = rt->exn.pending_exn;
    check_heap_word(&ctx, "pending_exn", false, pending);
    check_no_data_stack(&ctx, "pending_exn", pending);
    if (ctx.error != NULL) {
      return ctx.error;
    }
  }

  /* 3. Extra roots (must not point into data stack). */
  if (rt->gc.extra_roots_visit != NULL) {
    ctx.index = 0;
    rt->gc.extra_roots_visit(rt->gc.extra_roots_userdata, check_extra_root, &ctx);
    if (ctx.error != NULL) {
      return ctx.error;
    }
  }

  /* 4. Heap blocks (Unmarked/Immortal, valid ptrs, never pointing into data stack). */
  ctx.index = 0;
  stag_heap_iter_rt(rt, check_heap_block, &ctx);
  if (ctx.error != NULL) {
    return ctx.error;
  }

  /* 5. Static data blocks (Immortal; pointers must not point into heap or data stack). */
  ctx.kind = INV_ORIGIN_STATIC;
  size_t static_idx = 0;
  for (const stag_static_seg_t *seg = rt->static_data.segments;
       seg != NULL;
       seg = seg->next) {
    size_t off = 0;
    while (off < seg->used) {
      if (seg->used - off < 8U) {
        set_inv_error(&ctx, "static_data: truncated block header at segment end");
        return ctx.error;
      }
      void *block = seg->base + off + 8U;
      uint64_t h = stag_header_load(block);
      if (stag_header_color(h) != STAG_COLOR_IMMORTAL) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: expected Immortal, got color %u",
                 static_idx, (unsigned)stag_header_color(h));
        return rt->gc.err_buf;
      }
      const char *err = stag_validate_block_header(
          h, /*allow_handle=*/false, /*allow_immortal=*/true,
          /*allow_marked=*/false);
      if (err != NULL) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: %s", static_idx, err);
        return rt->gc.err_buf;
      }
      size_t rem = seg->used - off;
      if (!block_fits(block, h, rem)) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: overruns segment end", static_idx);
        return rt->gc.err_buf;
      }
      uint64_t block_bytes = (stag_block_size_words(block, h) + 1ULL) * 8ULL;
      ctx.index = static_idx;
      if (!stag_scan_block_ptrs(block, h, check_slot_cb, &ctx)) {
        return ctx.error;
      }
      off += (size_t)block_bytes;
      static_idx++;
    }
  }
  for (size_t i = 0; i < rt->static_data.registered_count; i++) {
    void *block = (void *)rt->static_data.registered_blocks[i];
    if (stag_is_non_pointer(block)) {
      continue;
    }
    uint64_t h = stag_header_load(block);
    if (stag_header_color(h) != STAG_COLOR_IMMORTAL) {
      snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
               "static block[%zu]: expected Immortal, got color %u",
               static_idx, (unsigned)stag_header_color(h));
      return rt->gc.err_buf;
    }
    const char *err = stag_validate_block_header(
        h, /*allow_handle=*/false, /*allow_immortal=*/true,
        /*allow_marked=*/false);
    if (err != NULL) {
      snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
               "static block[%zu]: %s", static_idx, err);
      return rt->gc.err_buf;
    }
    ctx.index = static_idx;
    if (!stag_scan_block_ptrs(block, h, check_slot_cb, &ctx)) {
      return ctx.error;
    }
    static_idx++;
  }

  /* 6. Live data-stack segments & blocks. */
  ctx.kind = INV_ORIGIN_DATA_STACK;
  size_t ds_block_idx = 0;
  size_t n_segs = stag_data_stack_live_segments_rt(rt);
  for (size_t s = 0; s < n_segs; s++) {
    char *cur = stag_data_stack_segment_base_rt(rt, s);
    char *end = stag_data_stack_segment_end_rt(rt, s);
    while (cur < end) {
      if ((size_t)(end - cur) < 8U) {
        set_inv_error(&ctx, "data_stack: truncated block header at segment end");
        return ctx.error;
      }
      void *block = cur + 8U;
      uint64_t h = stag_header_load(block);
      if (stag_header_color(h) != STAG_COLOR_UNMARKED) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack block[%zu]: expected Unmarked, got color %u",
                 ds_block_idx, (unsigned)stag_header_color(h));
        return rt->gc.err_buf;
      }
      const char *err = stag_validate_block_header(
          h, /*allow_handle=*/false, /*allow_immortal=*/false,
          /*allow_marked=*/false);
      if (err != NULL) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack block[%zu]: %s", ds_block_idx, err);
        return rt->gc.err_buf;
      }
      size_t rem = (size_t)(end - cur);
      if (!block_fits(block, h, rem)) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack segment[%zu]: block[%zu] overruns segment end",
                 s, ds_block_idx);
        return rt->gc.err_buf;
      }
      uint64_t block_bytes = (stag_block_size_words(block, h) + 1ULL) * 8ULL;
      ctx.index = ds_block_idx;
      if (!stag_scan_block_ptrs(block, h, check_slot_cb, &ctx)) {
        return ctx.error;
      }
      cur += (size_t)block_bytes;
      ds_block_idx++;
    }
    if (cur != end) {
      snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
               "data_stack segment[%zu]: blocks do not end at segment top", s);
      return rt->gc.err_buf;
    }
  }

  return NULL;
}

/* =========================================================================
 * Default Global-Instance GC Wrappers
 * ========================================================================= */

void stag_gc_set_config(size_t space_overhead, size_t min_words) {
  stag_rt_set_gc_config(stag_rt_require_default("stag_gc_set_config"),
                        space_overhead, min_words);
}

void stag_register_global_roots_desc(void *base, uint64_t desc) {
  stag_rt_register_global_roots_desc(
      stag_rt_require_default("stag_register_global_roots_desc"), base, desc);
}

void stag_unregister_global_roots_desc(void *base) {
  stag_rt_unregister_global_roots_desc(
      stag_rt_require_default("stag_unregister_global_roots_desc"), base);
}

void stag_register_global_roots(void **ptrs, size_t count) {
  stag_rt_register_global_roots(stag_rt_require_default("stag_register_global_roots"),
                                ptrs, count);
}

void stag_unregister_global_roots(void **ptrs) {
  stag_rt_unregister_global_roots(
      stag_rt_require_default("stag_unregister_global_roots"), ptrs);
}

void stag_gc_collect(void) {
  stag_rt_gc_collect(stag_rt_require_default("stag_gc_collect"));
}

void *stag_gc_alloc(uint64_t header) {
  stag_rt_t *rt = stag_rt_require_default("stag_gc_alloc");
  if (STAG_RT_CHECK_COMPILED_HEADERS) {
    return stag_rt_gc_alloc(rt, header);
  }
  return gc_alloc_trusted(rt, header);
}

void *stag_gc_alloc_array(const stag_array_desc_t *desc, uint64_t capacity) {
  return stag_rt_gc_alloc_array(
      stag_rt_require_default("stag_gc_alloc_array"), desc, capacity);
}

stag_gc_stats_t stag_gc_stats(void) {
  return stag_rt_gc_stats(stag_rt_default());
}

const char *stag_gc_check_invariants(void) {
  return stag_rt_gc_check_invariants(stag_rt_default());
}

void stag_alloc_counters(int64_t *out) {
  stag_rt_t *rt = stag_rt_require_default("stag_alloc_counters");
  out[0] = (int64_t)rt->gc.total_heap_words;
  out[1] = (int64_t)rt->gc.total_stack_words;
  out[2] = (int64_t)rt->gc.stats.collections;
}
