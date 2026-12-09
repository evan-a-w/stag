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

void stag_gc_init_rt(stag_rt_t *rt) {
  stag_gc_state_t *gc = &rt->gc;
  memset(gc, 0, sizeof(*gc));
  gc->space_overhead = STAG_GC_DEFAULT_OVERHEAD;
  gc->min_words = STAG_GC_DEFAULT_MIN_WORDS;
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

void stag_rt_register_global_roots(stag_rt_t *rt, void **ptrs, size_t count) {
  stag_rt_require(rt, "stag_rt_register_global_roots");
  if (ptrs == NULL || count == 0) {
    return;
  }
  stag_gc_state_t *gc = &rt->gc;
  if (gc->globals_count == gc->globals_cap) {
    if (gc->globals_cap > SIZE_MAX / 2U ||
        (gc->globals_cap != 0 &&
         (gc->globals_cap * 2U) > SIZE_MAX / sizeof(stag_global_range_t))) {
      stag_rt_fatal("stag_rt_register_global_roots: table overflow");
    }
    size_t new_cap = (gc->globals_cap == 0) ? 8U : (gc->globals_cap * 2U);
    gc->globals = (stag_global_range_t *)xrealloc(
        gc->globals, new_cap * sizeof(stag_global_range_t));
    gc->globals_cap = new_cap;
  }
  gc->globals[gc->globals_count].ptrs = ptrs;
  gc->globals[gc->globals_count].count = count;
  gc->globals_count++;
}

void stag_rt_unregister_global_roots(stag_rt_t *rt, void **ptrs) {
  stag_rt_require(rt, "stag_rt_unregister_global_roots");
  if (ptrs == NULL) {
    return;
  }
  stag_gc_state_t *gc = &rt->gc;
  for (size_t i = gc->globals_count; i > 0; i--) {
    size_t idx = i - 1U;
    if (gc->globals[idx].ptrs == ptrs) {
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
  uint64_t size_words = stag_header_size_words(h);
  rt->gc.stats.marked_blocks++;
  rt->gc.stats.marked_words += size_words;
  if (stag_header_scalar_words(h) < size_words) {
    mark_push(rt, block);
  }
}

static void visit_root_slot(void **slot, void *ctx) {
  visit_word((stag_rt_t *)ctx, *slot);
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
  stag_shadow_iter_roots_rt(rt, visit_root_slot, rt);

  /* 2. Registered static globals + pending exception slot */
  for (size_t r = 0; r < gc->globals_count; r++) {
    void **ptrs = gc->globals[r].ptrs;
    size_t count = gc->globals[r].count;
    for (size_t i = 0; i < count; i++) {
      visit_word(rt, ptrs[i]);
    }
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
      uint64_t size_words = stag_header_size_words(h);
      if (stag_header_kind(h) == STAG_KIND_SCANNED) {
        uint64_t scalar_words = stag_header_scalar_words(h);
        for (uint64_t i = scalar_words; i < size_words; i++) {
          visit_word(rt, stag_load_ptr(block, (size_t)i));
        }
      }
      cur += (size_t)((size_words + 1ULL) * 8ULL);
    }
  }

  /* 5. Drain mark stack (traces both Scanned and Handle blocks) */
  while (gc->mark_top > 0) {
    void *block = gc->mark_stack[--gc->mark_top];
    uint64_t h = stag_header_load(block);
    uint64_t scalar_words = stag_header_scalar_words(h);
    uint64_t size_words = stag_header_size_words(h);
    for (uint64_t i = scalar_words; i < size_words; i++) {
      visit_word(rt, stag_load_ptr(block, (size_t)i));
    }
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

void *stag_rt_gc_alloc(stag_rt_t *rt, uint64_t header) {
  stag_rt_require(rt, "stag_rt_gc_alloc");
  uint8_t kind = stag_header_kind(header);
  uint8_t color = stag_header_color(header);
  if (kind != STAG_KIND_SCANNED &&
      kind != STAG_KIND_BYTES &&
      kind != STAG_KIND_HANDLE) {
    stag_rt_fatal("stag_rt_gc_alloc: invalid block kind %u", (unsigned)kind);
  }
  if (color == STAG_COLOR_MARKED || color > STAG_COLOR_IMMORTAL) {
    stag_rt_fatal("stag_rt_gc_alloc: invalid block color %u", (unsigned)color);
  }
  uint64_t words = stag_header_size_words(header);
  if (kind == STAG_KIND_SCANNED && stag_header_scalar_words(header) > words) {
    stag_rt_fatal("stag_rt_gc_alloc: scalar_words > size_words");
  }
  if (kind == STAG_KIND_HANDLE) {
    uint64_t low = (header >> 8) & STAG_HEADER_MAX_SCALAR_WORDS;
    if (words < 1ULL || low != 1ULL) {
      stag_rt_fatal("stag_rt_gc_alloc: invalid handle header (size=%" PRIu64
                    ", low=%" PRIu64 ")",
                    words, low);
    }
  }
  uint64_t footprint = stag_heap_footprint_words_rt(rt, header);
  if (should_collect(&rt->gc, footprint)) {
    stag_rt_gc_collect(rt);
  }
  void *block = stag_heap_alloc_rt(rt, header);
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
 * Invariant Checker
 * ========================================================================= */

typedef struct {
  stag_rt_t *rt;
  const char *error;
  size_t index;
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

static void check_shadow_slot(void **slot, void *vctx) {
  inv_ctx_t *ctx = (inv_ctx_t *)vctx;
  if (ctx->error != NULL) {
    return;
  }
  char origin[64];
  snprintf(origin, sizeof(origin), "shadow_stack[%zu]", ctx->index);
  check_local_word(ctx, origin, *slot);
  ctx->index++;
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

static void check_heap_block(void *block, void *vctx) {
  inv_ctx_t *ctx = (inv_ctx_t *)vctx;
  if (ctx->error != NULL) {
    return;
  }
  uint64_t h = stag_header_load(block);
  uint8_t color = stag_header_color(h);
  uint8_t kind = stag_header_kind(h);
  if (color == STAG_COLOR_MARKED) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): left Marked between collections",
             ctx->index, block);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  if (color > STAG_COLOR_IMMORTAL) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): invalid color %u",
             ctx->index, block, (unsigned)color);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  if (kind != STAG_KIND_SCANNED &&
      kind != STAG_KIND_BYTES &&
      kind != STAG_KIND_HANDLE) {
    snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
             "heap block[%zu] (%p): invalid kind %u",
             ctx->index, block, (unsigned)kind);
    ctx->error = ctx->rt->gc.err_buf;
    return;
  }
  bool immortal = (color == STAG_COLOR_IMMORTAL);
  if (kind == STAG_KIND_SCANNED || kind == STAG_KIND_HANDLE) {
    uint64_t scalar_words = stag_header_scalar_words(h);
    uint64_t size_words = stag_header_size_words(h);
    if (scalar_words > size_words) {
      snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
               "heap block[%zu] (%p): scalar_words > size_words",
               ctx->index, block);
      ctx->error = ctx->rt->gc.err_buf;
      return;
    }
    if (kind == STAG_KIND_HANDLE) {
      uint64_t low = (h >> 8) & STAG_HEADER_MAX_SCALAR_WORDS;
      if (size_words < 1ULL || low != 1ULL) {
        snprintf(ctx->rt->gc.err_buf, sizeof(ctx->rt->gc.err_buf),
                 "heap block[%zu] (%p): invalid handle header",
                 ctx->index, block);
        ctx->error = ctx->rt->gc.err_buf;
        return;
      }
    }
    for (uint64_t i = scalar_words; i < size_words; i++) {
      char origin[96];
      snprintf(origin, sizeof(origin), "heap block[%zu] word[%" PRIu64 "]",
               ctx->index, i);
      void *word = stag_load_ptr(block, (size_t)i);
      check_heap_word(ctx, origin, immortal, word);
      check_no_data_stack(ctx, origin, word);
      if (ctx->error != NULL) {
        return;
      }
    }
  }
  ctx->index++;
}

const char *stag_rt_gc_check_invariants(stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return "runtime not initialized";
  }

  inv_ctx_t ctx = {rt, NULL, 0};

  /* 1. Shadow stack roots (may hold live data-stack pointers). */
  stag_shadow_iter_roots_rt(rt, check_shadow_slot, &ctx);
  if (ctx.error != NULL) {
    return ctx.error;
  }

  /* 2. Global roots + pending exception (must not point into data stack). */
  for (size_t r = 0; r < rt->gc.globals_count; r++) {
    void **ptrs = rt->gc.globals[r].ptrs;
    size_t count = rt->gc.globals[r].count;
    for (size_t i = 0; i < count; i++) {
      char origin[64];
      snprintf(origin, sizeof(origin), "global[%zu][%zu]", r, i);
      check_heap_word(&ctx, origin, false, ptrs[i]);
      check_no_data_stack(&ctx, origin, ptrs[i]);
      if (ctx.error != NULL) {
        return ctx.error;
      }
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

  /* 5. Static data blocks (Immortal; Scanned must not point into heap or data stack). */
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
      uint8_t kind = stag_header_kind(h);
      uint8_t color = stag_header_color(h);
      if (kind != STAG_KIND_SCANNED && kind != STAG_KIND_BYTES) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: invalid kind %u",
                 static_idx, (unsigned)kind);
        return rt->gc.err_buf;
      }
      if (color != STAG_COLOR_IMMORTAL) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: expected Immortal, got color %u",
                 static_idx, (unsigned)color);
        return rt->gc.err_buf;
      }
      uint64_t size_words = stag_header_size_words(h);
      uint64_t block_bytes = (size_words + 1ULL) * 8ULL;
      if (block_bytes > (uint64_t)(seg->used - off)) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "static block[%zu]: overruns segment end", static_idx);
        return rt->gc.err_buf;
      }
      if (kind == STAG_KIND_SCANNED) {
        uint64_t scalar_words = stag_header_scalar_words(h);
        if (scalar_words > size_words) {
          snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                   "static block[%zu]: scalar_words > size_words", static_idx);
          return rt->gc.err_buf;
        }
        for (uint64_t i = scalar_words; i < size_words; i++) {
          char origin[96];
          snprintf(origin, sizeof(origin), "static block[%zu] word[%" PRIu64 "]",
                   static_idx, i);
          void *word = stag_load_ptr(block, (size_t)i);
          if (!stag_is_non_pointer(word) && stag_rt_heap_owns(rt, word)) {
            snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                     "%s: static data points into the heap (%p)",
                     origin, word);
            return rt->gc.err_buf;
          }
          check_no_data_stack(&ctx, origin, word);
          if (ctx.error != NULL) {
            return ctx.error;
          }
        }
      }
      off += (size_t)block_bytes;
      static_idx++;
    }
  }

  /* 6. Live data-stack segments & blocks. */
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
      uint8_t kind = stag_header_kind(h);
      uint8_t color = stag_header_color(h);
      if (kind != STAG_KIND_SCANNED && kind != STAG_KIND_BYTES) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack block[%zu]: invalid kind %u",
                 ds_block_idx, (unsigned)kind);
        return rt->gc.err_buf;
      }
      if (color != STAG_COLOR_UNMARKED) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack block[%zu]: expected Unmarked, got color %u",
                 ds_block_idx, (unsigned)color);
        return rt->gc.err_buf;
      }
      uint64_t size_words = stag_header_size_words(h);
      uint64_t block_bytes = (size_words + 1ULL) * 8ULL;
      if (block_bytes > (uint64_t)(end - cur)) {
        snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                 "data_stack segment[%zu]: block[%zu] overruns segment end",
                 s, ds_block_idx);
        return rt->gc.err_buf;
      }
      if (kind == STAG_KIND_SCANNED) {
        uint64_t scalar_words = stag_header_scalar_words(h);
        if (scalar_words > size_words) {
          snprintf(rt->gc.err_buf, sizeof(rt->gc.err_buf),
                   "data_stack block[%zu]: scalar_words > size_words",
                   ds_block_idx);
          return rt->gc.err_buf;
        }
        for (uint64_t i = scalar_words; i < size_words; i++) {
          char origin[96];
          snprintf(origin, sizeof(origin), "data_stack block[%zu] word[%" PRIu64 "]",
                   ds_block_idx, i);
          check_local_word(&ctx, origin, stag_load_ptr(block, (size_t)i));
          if (ctx.error != NULL) {
            return ctx.error;
          }
        }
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
  return stag_rt_gc_alloc(stag_rt_require_default("stag_gc_alloc"), header);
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
