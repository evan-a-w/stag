#define _POSIX_C_SOURCE 200809L

#include "stag_rt_internal.h"

#include <inttypes.h>
#include <stdlib.h>
#include <string.h>

#define STAG_DATA_SEG_BYTES   ((size_t)(64U * 1024U))
#define STAG_SHADOW_SEG_BYTES ((size_t)(64U * 1024U))

/* Packed Data_stack position: (segment << 40) | offset */
#define DS_OFFSET_BITS 40U
#define DS_OFFSET_MASK ((UINT64_C(1) << DS_OFFSET_BITS) - 1ULL)

/* Packed Data_stack mark: (generation << 24) | depth (depth >= 1).
 * 38-bit generation + 24-bit depth = 62 bits, matching Rt.Region_mark.t
 * so stag_region_mark_t fits losslessly in a non-negative 63-bit OCaml int. */
#define DS_DEPTH_BITS  24U
#define DS_GEN_BITS    38U
#define DS_DEPTH_MASK  ((UINT64_C(1) << DS_DEPTH_BITS) - 1ULL)
#define DS_GEN_MASK    ((UINT64_C(1) << DS_GEN_BITS) - 1ULL)

static void *xmalloc(size_t bytes) {
  void *p = malloc(bytes);
  if (p == NULL) {
    stag_rt_fatal("out of memory (malloc %zu bytes)", bytes);
  }
  return p;
}

static void *xcalloc(size_t n, size_t size) {
  void *p = calloc(n, size);
  if (p == NULL) {
    stag_rt_fatal("out of memory (calloc %zu * %zu bytes)", n, size);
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

static inline uint64_t ds_pack_pos(size_t seg, size_t offset) {
  return ((uint64_t)seg << DS_OFFSET_BITS) | ((uint64_t)offset & DS_OFFSET_MASK);
}

static inline size_t ds_pos_seg(uint64_t pos) {
  return (size_t)(pos >> DS_OFFSET_BITS);
}

static inline size_t ds_pos_offset(uint64_t pos) {
  return (size_t)(pos & DS_OFFSET_MASK);
}

static inline stag_region_mark_t ds_pack_mark(size_t depth, uint64_t gen) {
  return ((gen & DS_GEN_MASK) << DS_DEPTH_BITS) | ((uint64_t)depth & DS_DEPTH_MASK);
}

static inline size_t ds_mark_depth(stag_region_mark_t mark) {
  return (size_t)(mark & DS_DEPTH_MASK);
}

static inline uint64_t ds_mark_gen(stag_region_mark_t mark) {
  return mark >> DS_DEPTH_BITS;
}

/* =========================================================================
 * Data Stack (LIFO Bump Segments)
 * ========================================================================= */

static void ds_enter_seg(stag_data_stack_t *ds, size_t seg) {
  ds->cur_seg = seg;
  ds->top = ds->segs[seg].base;
  ds->limit = ds->segs[seg].limit;
}

static void ds_init(stag_data_stack_t *ds) {
  memset(ds, 0, sizeof(*ds));
  ds->seg_cap = 4;
  ds->segs = (stag_ds_segment_t *)xcalloc(ds->seg_cap, sizeof(stag_ds_segment_t));
  char *base = (char *)xmalloc(STAG_DATA_SEG_BYTES);
  ds->segs[0].base = base;
  ds->segs[0].limit = base + STAG_DATA_SEG_BYTES;
  ds->segs[0].end = base;
  ds->segs[0].capacity = STAG_DATA_SEG_BYTES;
  ds->seg_count = 1;

  ds->region_cap = 16;
  ds->positions = (uint64_t *)xcalloc(ds->region_cap, sizeof(uint64_t));
  ds->generations = (uint64_t *)xcalloc(ds->region_cap, sizeof(uint64_t));
  ds->depth = 0;

  ds_enter_seg(ds, 0);
}

static void ds_shutdown(stag_data_stack_t *ds) {
  for (size_t i = 0; i < ds->seg_count; i++) {
    free(ds->segs[i].base);
  }
  free(ds->segs);
  free(ds->positions);
  free(ds->generations);
  memset(ds, 0, sizeof(*ds));
}

static void ds_grow(stag_data_stack_t *ds, size_t bytes) {
  ds->segs[ds->cur_seg].end = ds->top;
  size_t next = ds->cur_seg + 1U;
  if (next < ds->seg_count && ds->segs[next].capacity >= bytes) {
    ds_enter_seg(ds, next);
    return;
  }
  size_t cap = (bytes > STAG_DATA_SEG_BYTES) ? bytes : STAG_DATA_SEG_BYTES;
  char *base = (char *)xmalloc(cap);
  if (next < ds->seg_count) {
    free(ds->segs[next].base);
  } else {
    if (next == ds->seg_cap) {
      if (ds->seg_cap > SIZE_MAX / 2U ||
          (ds->seg_cap * 2U) > SIZE_MAX / sizeof(stag_ds_segment_t)) {
        free(base);
        stag_rt_fatal("ds_grow: segment table overflow");
      }
      ds->seg_cap *= 2U;
      ds->segs = (stag_ds_segment_t *)xrealloc(
          ds->segs, ds->seg_cap * sizeof(stag_ds_segment_t));
    }
    ds->seg_count = next + 1U;
  }
  ds->segs[next].base = base;
  ds->segs[next].limit = base + cap;
  ds->segs[next].end = base;
  ds->segs[next].capacity = cap;
  ds_enter_seg(ds, next);
}

stag_region_mark_t stag_rt_region_enter(stag_rt_t *rt) {
  stag_rt_require(rt, "stag_rt_region_enter");
  stag_data_stack_t *ds = &rt->ds;
  if (ds->depth + 1U >= ((size_t)1U << DS_DEPTH_BITS)) {
    stag_rt_fatal("stag_rt_region_enter: region nesting too deep");
  }
  if (ds->depth == ds->region_cap) {
    size_t old_cap = ds->region_cap;
    if (old_cap > SIZE_MAX / 2U ||
        (old_cap * 2U) > SIZE_MAX / sizeof(uint64_t)) {
      stag_rt_fatal("stag_rt_region_enter: region table overflow");
    }
    size_t new_cap = old_cap * 2U;
    ds->positions = (uint64_t *)xrealloc(ds->positions, new_cap * sizeof(uint64_t));
    ds->generations = (uint64_t *)xrealloc(ds->generations, new_cap * sizeof(uint64_t));
    memset(ds->positions + old_cap, 0, (new_cap - old_cap) * sizeof(uint64_t));
    memset(ds->generations + old_cap, 0, (new_cap - old_cap) * sizeof(uint64_t));
    ds->region_cap = new_cap;
  }
  uint64_t gen = (ds->generations[ds->depth] + 1ULL) & DS_GEN_MASK;
  ds->generations[ds->depth] = gen;
  size_t offset = (size_t)(ds->top - ds->segs[ds->cur_seg].base);
  ds->positions[ds->depth] = ds_pack_pos(ds->cur_seg, offset);
  ds->depth++;
  return ds_pack_mark(ds->depth, gen);
}

void stag_rt_region_exit(stag_rt_t *rt, stag_region_mark_t mark) {
  stag_rt_require(rt, "stag_rt_region_exit");
  stag_data_stack_t *ds = &rt->ds;
  size_t depth = ds_mark_depth(mark);
  if (depth < 1U || depth > ds->depth ||
      ds->generations[depth - 1U] != ds_mark_gen(mark)) {
    stag_rt_fatal("stag_rt_region_exit: not a live mark (0x%" PRIx64 ")", mark);
  }
  uint64_t pos = ds->positions[depth - 1U];
  size_t seg = ds_pos_seg(pos);
  size_t off = ds_pos_offset(pos);
  ds_enter_seg(ds, seg);
  ds->top = ds->segs[seg].base + off;
  ds->depth = depth - 1U;
}

void stag_data_stack_capture_rt(const stag_rt_t *rt,
                                stag_region_mark_t *out_mark,
                                size_t *out_depth,
                                uint64_t *out_pos) {
  const stag_data_stack_t *ds = &rt->ds;
  size_t offset = (size_t)(ds->top - ds->segs[ds->cur_seg].base);
  *out_depth = ds->depth;
  *out_pos = ds_pack_pos(ds->cur_seg, offset);
  if (ds->depth > 0) {
    *out_mark = ds_pack_mark(ds->depth, ds->generations[ds->depth - 1U]);
  } else {
    *out_mark = 0;
  }
}

void stag_data_stack_unwind_rt(stag_rt_t *rt,
                               stag_region_mark_t target_mark,
                               size_t target_depth,
                               uint64_t target_pos) {
  if (rt == NULL || !rt->initialized) {
    return;
  }
  stag_data_stack_t *ds = &rt->ds;
  if (target_depth > ds->depth) {
    stag_rt_fatal("stag_data_stack_unwind: invalid target depth %zu > %zu",
                  target_depth, ds->depth);
  }
  if (target_depth > 0 &&
      (ds_mark_depth(target_mark) != target_depth ||
       ds->generations[target_depth - 1U] != ds_mark_gen(target_mark))) {
    stag_rt_fatal("stag_data_stack_unwind: stale region mark (0x%" PRIx64 ")",
                  target_mark);
  }
  size_t seg = ds_pos_seg(target_pos);
  size_t off = ds_pos_offset(target_pos);
  if (seg >= ds->seg_count || off > ds->segs[seg].capacity) {
    stag_rt_fatal("stag_data_stack_unwind: invalid saved position (seg=%zu, off=%zu)",
                  seg, off);
  }
  ds_enter_seg(ds, seg);
  ds->top = ds->segs[seg].base + off;
  ds->depth = target_depth;
}

static void *ds_alloc_raw(stag_rt_t *rt, uint64_t header, uint64_t words) {
  stag_data_stack_t *ds = &rt->ds;
  if (words > ((uint64_t)SIZE_MAX / 8ULL) - 1ULL) {
    stag_rt_fatal("stag_rt_region_alloc: allocation too large (%" PRIu64 " words)",
                  words);
  }
  size_t bytes = (size_t)((words + 1ULL) * 8ULL);
  if ((size_t)(ds->limit - ds->top) < bytes) {
    ds_grow(ds, bytes);
  }
  void *block = ds->top + 8U;
  ds->top += bytes;
  rt->gc.total_stack_words += words + 1ULL;
  stag_header_store(block, stag_header_with_color(header, STAG_COLOR_UNMARKED));
  memset(block, 0, (size_t)(words * 8ULL));
  return block;
}

static void *region_alloc_trusted(stag_rt_t *rt, uint64_t header);

void *stag_rt_region_alloc(stag_rt_t *rt, uint64_t header) {
  stag_rt_require(rt, "stag_rt_region_alloc");
  const char *err = stag_validate_fixed_header(
      header, /*allow_handle=*/false, /*allow_immortal=*/true,
      /*allow_marked=*/true);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_region_alloc: %s", err);
  }
  return region_alloc_trusted(rt, header);
}

static void *region_alloc_trusted(stag_rt_t *rt, uint64_t header) {
  uint8_t kind = stag_header_kind(header);
  uint64_t words = stag_fixed_header_size_words(header);
  if (words == 0) {
    return (kind == STAG_KIND_BYTES) ? stag_empty_bytes() : stag_empty_block();
  }
  return ds_alloc_raw(rt, header, words);
}

void *stag_rt_region_alloc_array(stag_rt_t *rt,
                                 const stag_array_desc_t *desc,
                                 uint64_t capacity) {
  stag_rt_require(rt, "stag_rt_region_alloc_array");
  uint64_t words = stag_array_alloc_size_words(desc, capacity,
                                               "stag_rt_region_alloc_array");
  uint64_t header = stag_header_desc_array(desc, STAG_COLOR_UNMARKED);
  void *block = ds_alloc_raw(rt, header, words);
  memcpy(block, &capacity, sizeof(capacity));
  return block;
}

bool stag_rt_data_stack_contains(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return false;
  }
  const stag_data_stack_t *ds = &rt->ds;
  uintptr_t p = (uintptr_t)addr;
  for (size_t i = 0; i < ds->seg_count; i++) {
    uintptr_t base = (uintptr_t)ds->segs[i].base;
    uintptr_t limit = (uintptr_t)ds->segs[i].limit;
    if (p >= base && p < limit) {
      return true;
    }
  }
  return false;
}

bool stag_rt_data_stack_live_contains(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return false;
  }
  const stag_data_stack_t *ds = &rt->ds;
  uintptr_t p = (uintptr_t)addr;
  for (size_t i = 0; i <= ds->cur_seg; i++) {
    uintptr_t base = (uintptr_t)ds->segs[i].base;
    uintptr_t end = (uintptr_t)((i == ds->cur_seg) ? ds->top : ds->segs[i].end);
    if (p >= base && p < end) {
      return true;
    }
  }
  return false;
}

/* Whether [p] is in the data stack but not its live part: one pass of
 * stag_rt_data_stack_contains && !stag_rt_data_stack_live_contains. */
static bool ds_dead_contains(const stag_data_stack_t *ds, uintptr_t p) {
  for (size_t i = 0; i < ds->seg_count; i++) {
    uintptr_t base = (uintptr_t)ds->segs[i].base;
    if (p >= base && p < (uintptr_t)ds->segs[i].limit) {
      if (i > ds->cur_seg) {
        return true;
      }
      uintptr_t end =
          (uintptr_t)((i == ds->cur_seg) ? ds->top : ds->segs[i].end);
      return p >= end;
    }
  }
  return false;
}

static bool clear_dead_slot_cb(void *slot_addr, size_t word_index, void *ctx) {
  (void)word_index;
  const stag_rt_t *rt = (const stag_rt_t *)ctx;
  void *w = NULL;
  memcpy(&w, slot_addr, sizeof(w));
  if (!stag_is_non_pointer(w) && ds_dead_contains(&rt->ds, (uintptr_t)w)) {
    void *null_ptr = NULL;
    memcpy(slot_addr, &null_ptr, sizeof(null_ptr));
  }
  return true;
}

static void clear_dead_region_ptrs_trusted(const stag_rt_t *rt,
                                           void *frame,
                                           uint64_t frame_desc) {
  stag_scan_fixed_desc_ptrs(frame, frame_desc, clear_dead_slot_cb, (void *)rt);
}

void stag_rt_clear_dead_region_ptrs_frame(const stag_rt_t *rt,
                                          void *frame,
                                          uint64_t frame_desc) {
  if (rt == NULL || !rt->initialized || frame == NULL) {
    return;
  }
  const char *err =
      stag_validate_fixed_header(frame_desc, false, true, false);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_clear_dead_region_ptrs_frame: %s", err);
  }
  clear_dead_region_ptrs_trusted(rt, frame, frame_desc);
}

void stag_rt_clear_dead_region_ptrs(const stag_rt_t *rt,
                                    void **slots,
                                    size_t count) {
  if (rt == NULL || !rt->initialized || slots == NULL || count == 0U) {
    return;
  }
  stag_rt_clear_dead_region_ptrs_frame(
      rt, (void *)slots, stag_header_ptr_only((uint64_t)count, STAG_COLOR_UNMARKED));
}

bool stag_rt_region_mark_is_live(const stag_rt_t *rt, stag_region_mark_t mark) {
  if (rt == NULL || !rt->initialized) {
    return false;
  }
  const stag_data_stack_t *ds = &rt->ds;
  size_t depth = ds_mark_depth(mark);
  return depth >= 1U && depth <= ds->depth &&
         ds->generations[depth - 1U] == ds_mark_gen(mark);
}

size_t stag_rt_data_stack_depth(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0U;
  }
  return rt->ds.depth;
}

size_t stag_rt_data_stack_segment_count(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0U;
  }
  return rt->ds.seg_count;
}

void stag_rt_data_stack_iter(const stag_rt_t *rt,
                             stag_block_visit_fn fn,
                             void *userdata) {
  if (rt == NULL || !rt->initialized || fn == NULL) {
    return;
  }
  size_t n_segs = stag_data_stack_live_segments_rt(rt);
  for (size_t s = 0; s < n_segs; s++) {
    char *cur = stag_data_stack_segment_base_rt(rt, s);
    char *end = stag_data_stack_segment_end_rt(rt, s);
    while (cur < end) {
      void *block = cur + 8U;
      uint64_t h = stag_header_load(block);
      uint64_t size_words = stag_block_size_words(block, h);
      size_t step = (size_t)((size_words + 1ULL) * 8ULL);
      fn(block, userdata);
      cur += step;
    }
  }
}

size_t stag_data_stack_live_segments_rt(const stag_rt_t *rt) {
  return (rt != NULL && rt->initialized) ? (rt->ds.cur_seg + 1U) : 0U;
}

char *stag_data_stack_segment_base_rt(const stag_rt_t *rt, size_t seg) {
  return rt->ds.segs[seg].base;
}

char *stag_data_stack_segment_end_rt(const stag_rt_t *rt, size_t seg) {
  return (seg == rt->ds.cur_seg) ? rt->ds.top : rt->ds.segs[seg].end;
}

/* =========================================================================
 * Shadow Stack (chunked bump allocation; compiled code inlines push and pop,
 * see docs/perf-calls.md)
 * ========================================================================= */

_Static_assert(offsetof(stag_shadow_frame_t, prev) == STAG_SHADOW_FRAME_OFF_PREV,
               "shadow frame prev offset");
_Static_assert(offsetof(stag_shadow_frame_t, desc) == STAG_SHADOW_FRAME_OFF_DESC,
               "shadow frame desc offset");
_Static_assert(offsetof(stag_shadow_frame_t, data) ==
                   STAG_SHADOW_FRAME_HEADER_BYTES,
               "shadow frame header size");
_Static_assert(offsetof(stag_shadow_stack_t, top) == STAG_SHADOW_STACK_OFF_TOP,
               "shadow stack top offset");
_Static_assert(offsetof(stag_shadow_stack_t, limit) ==
                   STAG_SHADOW_STACK_OFF_LIMIT,
               "shadow stack limit offset");
_Static_assert(offsetof(stag_shadow_stack_t, frame) ==
                   STAG_SHADOW_STACK_OFF_FRAME,
               "shadow stack frame offset");
_Static_assert(offsetof(stag_shadow_stack_t, chunk_start) ==
                   STAG_SHADOW_STACK_OFF_CHUNK_START,
               "shadow stack chunk_start offset");

/* Without a default runtime, top = limit = NULL sends compiled code's pushes
 * to the slow path, which fails. */
static stag_shadow_stack_t g_ss_none;

stag_shadow_stack_t *stag_shadow_current = &g_ss_none;

void stag_shadow_set_current_rt(stag_rt_t *rt) {
  stag_shadow_current = (rt != NULL) ? &rt->ss : &g_ss_none;
}

static stag_ss_chunk_t *ss_new_chunk(size_t frame_bytes) {
  size_t cap = (frame_bytes > STAG_SHADOW_SEG_BYTES) ? frame_bytes
                                                     : STAG_SHADOW_SEG_BYTES;
  if (cap > SIZE_MAX - sizeof(stag_ss_chunk_t)) {
    stag_rt_fatal("shadow stack: frame too large (%zu bytes)", frame_bytes);
  }
  stag_ss_chunk_t *c = (stag_ss_chunk_t *)xmalloc(sizeof(stag_ss_chunk_t) + cap);
  c->prev = NULL;
  c->next = NULL;
  c->limit = c->frames + cap;
  c->saved_top = NULL;
  c->saved_limit = NULL;
  c->saved_chunk_start = NULL;
  return c;
}

static void ss_init(stag_shadow_stack_t *ss) {
  stag_ss_chunk_t *c = ss_new_chunk(0U);
  ss->top = c->frames;
  ss->limit = c->limit;
  ss->frame = NULL;
  ss->chunk_start = NULL;
  ss->chunk = c;
  ss->bottom = c;
}

static void ss_shutdown(stag_shadow_stack_t *ss) {
  stag_ss_chunk_t *c = ss->bottom;
  while (c != NULL) {
    stag_ss_chunk_t *next = c->next;
    free(c);
    c = next;
  }
  memset(ss, 0, sizeof(*ss));
}

/* Moves to the next chunk, with room for [bytes] at its start, and allocates
 * them there. */
static char *ss_enter_chunk(stag_shadow_stack_t *ss, size_t bytes) {
  stag_ss_chunk_t *cur = ss->chunk;
  stag_ss_chunk_t *next = cur->next;
  if (next != NULL && (size_t)(next->limit - next->frames) < bytes) {
    cur->next = next->next;
    if (next->next != NULL) {
      next->next->prev = cur;
    }
    free(next);
    next = NULL;
  }
  if (next == NULL) {
    next = ss_new_chunk(bytes);
    next->next = cur->next;
    if (cur->next != NULL) {
      cur->next->prev = next;
    }
    next->prev = cur;
    cur->next = next;
  }
  next->saved_top = ss->top;
  next->saved_limit = ss->limit;
  next->saved_chunk_start = ss->chunk_start;
  ss->chunk = next;
  ss->chunk_start = next->frames;
  ss->limit = next->limit;
  ss->top = next->frames + bytes;
  return next->frames;
}

static void ss_leave_chunk(stag_shadow_stack_t *ss) {
  stag_ss_chunk_t *c = ss->chunk;
  ss->top = c->saved_top;
  ss->limit = c->saved_limit;
  ss->chunk_start = c->saved_chunk_start;
  ss->chunk = c->prev;
}

static inline stag_shadow_frame_t *ss_push(stag_shadow_stack_t *ss,
                                           uint64_t desc,
                                           size_t n_words) {
  size_t bytes = sizeof(stag_shadow_frame_t) + (n_words * sizeof(uint64_t));
  char *f = ss->top;
  if ((size_t)(ss->limit - f) < bytes) {
    f = ss_enter_chunk(ss, bytes);
  } else {
    ss->top = f + bytes;
  }
  stag_shadow_frame_t *frame = (stag_shadow_frame_t *)(void *)f;
  frame->prev = ss->frame;
  frame->desc = desc;
  ss->frame = frame;
  return frame;
}

static inline void ss_pop(stag_shadow_stack_t *ss) {
  stag_shadow_frame_t *frame = ss->frame;
  ss->frame = frame->prev;
  if ((char *)frame == ss->chunk_start) {
    ss_leave_chunk(ss);
  } else {
    ss->top = (char *)frame;
  }
}

void *stag_shadow_enter_chunk(uint64_t bytes) {
  stag_shadow_stack_t *ss = stag_shadow_current;
  if (ss == &g_ss_none) {
    stag_rt_fatal("stag_shadow_enter_chunk: runtime not initialized");
  }
  return ss_enter_chunk(ss, (size_t)bytes);
}

void stag_shadow_leave_chunk(void) {
  stag_shadow_stack_t *ss = stag_shadow_current;
  if (ss == &g_ss_none) {
    stag_rt_fatal("stag_shadow_leave_chunk: runtime not initialized");
  }
  ss_leave_chunk(ss);
}

void *stag_rt_shadow_push_frame(stag_rt_t *rt, uint64_t frame_desc) {
  stag_rt_require(rt, "stag_rt_shadow_push_frame");
  const char *err = stag_validate_fixed_header(
      frame_desc, /*allow_handle=*/false, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_shadow_push_frame: %s", err);
  }
  uint64_t n_words_u64 = stag_fixed_header_size_words(frame_desc);
  if (n_words_u64 > (uint64_t)((SIZE_MAX - sizeof(stag_shadow_frame_t) -
                                sizeof(stag_ss_chunk_t)) / 8U)) {
    stag_rt_fatal("stag_rt_shadow_push_frame: frame too large (%" PRIu64 " words)",
                  n_words_u64);
  }
  size_t n_words = (size_t)n_words_u64;
  stag_shadow_frame_t *frame = ss_push(
      &rt->ss, stag_header_with_color(frame_desc, STAG_COLOR_UNMARKED), n_words);
  memset(frame->data, 0, n_words * sizeof(uint64_t));
  return (void *)frame->data;
}

void **stag_rt_shadow_push(stag_rt_t *rt, size_t n_slots) {
  stag_rt_require(rt, "stag_rt_shadow_push");
  if ((uint64_t)n_slots > STAG_HEADER_MAX_PTR_ONLY_WORDS) {
    stag_rt_fatal("stag_rt_shadow_push: too many slots (%zu)", n_slots);
  }
  return (void **)stag_rt_shadow_push_frame(
      rt, stag_header_ptr_only((uint64_t)n_slots, STAG_COLOR_UNMARKED));
}

static size_t ss_frame_words(const stag_shadow_frame_t *frame) {
  return (size_t)stag_fixed_header_size_words(frame->desc);
}

void stag_rt_shadow_pop(stag_rt_t *rt, size_t n_slots) {
  stag_rt_require(rt, "stag_rt_shadow_pop");
  stag_shadow_stack_t *ss = &rt->ss;
  if (ss->frame == NULL) {
    stag_rt_fatal("stag_rt_shadow_pop: empty shadow stack");
  }
  if (stag_header_kind(ss->frame->desc) != STAG_KIND_PTR_ONLY ||
      ss_frame_words(ss->frame) != n_slots) {
    stag_rt_fatal("stag_rt_shadow_pop: slot count mismatch (expected %zu, got %zu)",
                  ss_frame_words(ss->frame), n_slots);
  }
  ss_pop(ss);
}

void stag_rt_shadow_pop_frame(stag_rt_t *rt) {
  stag_rt_require(rt, "stag_rt_shadow_pop_frame");
  stag_shadow_stack_t *ss = &rt->ss;
  if (ss->frame == NULL) {
    stag_rt_fatal("stag_rt_shadow_pop_frame: empty shadow stack");
  }
  ss_pop(ss);
}

bool stag_rt_shadow_is_empty(const stag_rt_t *rt) {
  return rt == NULL || !rt->initialized || rt->ss.frame == NULL;
}

void *stag_rt_shadow_top_frame(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return NULL;
  }
  return (void *)rt->ss.frame;
}

/* The accessors below walk the frames: they are for tests and debugging. */

size_t stag_rt_shadow_depth(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0U;
  }
  size_t depth = 0U;
  for (const stag_shadow_frame_t *f = rt->ss.frame; f != NULL; f = f->prev) {
    depth++;
  }
  return depth;
}

size_t stag_rt_shadow_slot_count(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0U;
  }
  size_t slots = 0U;
  for (const stag_shadow_frame_t *f = rt->ss.frame; f != NULL; f = f->prev) {
    slots += ss_frame_words(f);
  }
  return slots;
}

size_t stag_rt_shadow_top_slots(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized || rt->ss.frame == NULL) {
    return 0U;
  }
  return ss_frame_words(rt->ss.frame);
}

/* The address of slot [abs_index], counting from the bottom frame's first. */
static uint64_t *ss_slot(const stag_rt_t *rt, size_t abs_index, const char *fn) {
  size_t total = stag_rt_shadow_slot_count(rt);
  if (abs_index >= total) {
    stag_rt_fatal("%s: index %zu out of range (total_slots=%zu)", fn, abs_index,
                  total);
  }
  size_t from_top = total - abs_index;
  for (stag_shadow_frame_t *f = rt->ss.frame;; f = f->prev) {
    size_t n = ss_frame_words(f);
    if (from_top <= n) {
      return &f->data[n - from_top];
    }
    from_top -= n;
  }
}

void *stag_rt_shadow_get(const stag_rt_t *rt, size_t abs_index) {
  stag_rt_require(rt, "stag_rt_shadow_get");
  void *p = NULL;
  memcpy(&p, ss_slot(rt, abs_index, "stag_rt_shadow_get"), sizeof(p));
  return p;
}

void stag_rt_shadow_set(stag_rt_t *rt, size_t abs_index, void *ptr) {
  stag_rt_require(rt, "stag_rt_shadow_set");
  memcpy(ss_slot(rt, abs_index, "stag_rt_shadow_set"), &ptr, sizeof(ptr));
}

void stag_shadow_unwind_rt(stag_rt_t *rt, void *target_frame) {
  stag_shadow_stack_t *ss = &rt->ss;
  while (ss->frame != (stag_shadow_frame_t *)target_frame) {
    if (ss->frame == NULL) {
      stag_rt_fatal("stag_shadow_unwind: target frame is not on the stack");
    }
    ss_pop(ss);
  }
}

void stag_shadow_clear_dead_region_ptrs_rt(stag_rt_t *rt) {
  for (stag_shadow_frame_t *f = rt->ss.frame; f != NULL; f = f->prev) {
    stag_rt_clear_dead_region_ptrs_frame(rt, (void *)f->data, f->desc);
  }
}

/* Compiled code pushes frames without checking their descriptors, so check
 * them here, where they are used. */
static void ss_check_frame_desc(const stag_shadow_frame_t *f) {
  const char *err = stag_validate_fixed_header(
      f->desc, /*allow_handle=*/false, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    stag_rt_fatal("shadow stack frame %p: %s", (const void *)f, err);
  }
}

bool stag_shadow_iter_roots_rt(const stag_rt_t *rt,
                               stag_ptr_slot_fn fn,
                               void *ctx) {
  for (stag_shadow_frame_t *f = rt->ss.frame; f != NULL; f = f->prev) {
    ss_check_frame_desc(f);
    if (!stag_scan_fixed_desc_ptrs((void *)f->data, f->desc, fn, ctx)) {
      return false;
    }
  }
  return true;
}

/* =========================================================================
 * Combined Stack Lifecycle
 * ========================================================================= */

void stag_stack_init_rt(stag_rt_t *rt) {
  ds_init(&rt->ds);
  ss_init(&rt->ss);
}

void stag_stack_shutdown_rt(stag_rt_t *rt) {
  ss_shutdown(&rt->ss);
  ds_shutdown(&rt->ds);
}

/* =========================================================================
 * Default Global-Instance Stack Wrappers
 * ========================================================================= */

stag_region_mark_t stag_region_enter(void) {
  return stag_rt_region_enter(stag_rt_require_default("stag_region_enter"));
}

void stag_region_exit(stag_region_mark_t mark) {
  stag_rt_region_exit(stag_rt_require_default("stag_region_exit"), mark);
}

void *stag_region_alloc(uint64_t header) {
  stag_rt_t *rt = stag_rt_require_default("stag_region_alloc");
  if (STAG_RT_CHECK_COMPILED_HEADERS) {
    return stag_rt_region_alloc(rt, header);
  }
  return region_alloc_trusted(rt, header);
}

void *stag_region_alloc_array(const stag_array_desc_t *desc, uint64_t capacity) {
  return stag_rt_region_alloc_array(
      stag_rt_require_default("stag_region_alloc_array"), desc, capacity);
}

bool stag_data_stack_contains(const void *addr) {
  return stag_rt_data_stack_contains(stag_rt_default_instance, addr);
}

bool stag_data_stack_live_contains(const void *addr) {
  return stag_rt_data_stack_live_contains(stag_rt_default_instance, addr);
}

void stag_clear_dead_region_ptrs(void **slots, size_t count) {
  stag_rt_clear_dead_region_ptrs(stag_rt_default(), slots, count);
}

void stag_clear_dead_region_ptrs_frame(void *frame, uint64_t frame_desc) {
  stag_rt_t *rt = stag_rt_default_instance;
  if (STAG_RT_CHECK_COMPILED_HEADERS || rt == NULL || !rt->initialized ||
      frame == NULL) {
    stag_rt_clear_dead_region_ptrs_frame(rt, frame, frame_desc);
    return;
  }
  clear_dead_region_ptrs_trusted(rt, frame, frame_desc);
}

void *stag_shadow_push_frame(uint64_t frame_desc) {
  return stag_rt_shadow_push_frame(
      stag_rt_require_default("stag_shadow_push_frame"), frame_desc);
}

void stag_shadow_pop_frame(void) {
  stag_rt_shadow_pop_frame(stag_rt_require_default("stag_shadow_pop_frame"));
}

void **stag_shadow_push(size_t n_slots) {
  return stag_rt_shadow_push(stag_rt_require_default("stag_shadow_push"), n_slots);
}

void stag_shadow_pop(size_t n_slots) {
  stag_rt_shadow_pop(stag_rt_require_default("stag_shadow_pop"), n_slots);
}

size_t stag_shadow_depth(void) {
  return stag_rt_shadow_depth(stag_rt_default());
}
