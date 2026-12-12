#define _POSIX_C_SOURCE 200809L

#include "stag_rt_internal.h"

#include <inttypes.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define STAG_DIV_SHIFT       (2U * STAG_PAGE_SHIFT) /* 32 */
#define STAG_ARENA_BYTES     (STAG_ARENA_PAGES * STAG_PAGE_BYTES) /* 4 MiB */
#define STAG_DESC_BYTES      24U
#define STAG_STATIC_SEG_BYTES ((size_t)(64U * 1024U))

#define PT_EMPTY             UINT64_MAX
#define PT_GOLDEN            UINT64_C(0x9E3779B97F4A7C15)
#define PT_INITIAL_BITS      4U

/* =========================================================================
 * Empty Immortal Atoms (exposed as Rt.empty_block / Rt.empty_bytes)
 * Stored as 2-element uint64_t arrays so accessing header at index -1 from
 * &atom[1] stays strictly within the same C11 array object.
 * ========================================================================= */

static uint64_t g_empty_block[2] = {
  ((uint64_t)STAG_KIND_PTR_ONLY << 2) | (uint64_t)STAG_COLOR_IMMORTAL,
  0ULL,
};

static uint64_t g_empty_bytes[2] = {
  ((uint64_t)STAG_KIND_BYTES << 2) | (uint64_t)STAG_COLOR_IMMORTAL,
  0ULL,
};

void *stag_empty_block(void) {
  return &g_empty_block[1];
}

void *stag_empty_bytes(void) {
  return &g_empty_bytes[1];
}

STAG_NORETURN void stag_rt_fatal(const char *fmt, ...) {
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

/* =========================================================================
 * Aligned OS Memory Helpers
 * ========================================================================= */

static void *alloc_aligned(size_t align, size_t bytes) {
  void *ptr = NULL;
  int rc = posix_memalign(&ptr, align, bytes);
  if (rc != 0 || ptr == NULL) {
    stag_rt_fatal("out of memory (posix_memalign %zu bytes, align %zu)", bytes, align);
  }
  memset(ptr, 0, bytes);
  return ptr;
}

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

/* =========================================================================
 * Page Table (open addressing with backward-shift deletion)
 * ========================================================================= */

static inline uint64_t pt_page_num(const void *addr) {
  return (uint64_t)(uintptr_t)addr >> STAG_PAGE_SHIFT;
}

static inline size_t pt_home(unsigned bits, uint64_t key) {
  return (size_t)((key * PT_GOLDEN) >> (64U - bits));
}

static inline size_t pt_probe(const stag_pt_entry_t *entries,
                              unsigned bits,
                              uint64_t key) {
  size_t mask = ((size_t)1U << bits) - 1U;
  size_t i = pt_home(bits, key);
  while (entries[i].key != key && entries[i].key != PT_EMPTY) {
    i = (i + 1U) & mask;
  }
  return i;
}

static void pt_init(stag_page_table_t *pt) {
  size_t cap = (size_t)1U << PT_INITIAL_BITS;
  pt->bits = PT_INITIAL_BITS;
  pt->length = 0;
  pt->entries = (stag_pt_entry_t *)xmalloc(cap * sizeof(stag_pt_entry_t));
  for (size_t i = 0; i < cap; i++) {
    pt->entries[i].key = PT_EMPTY;
    pt->entries[i].owner = 0;
  }
}

static void pt_destroy(stag_page_table_t *pt) {
  free(pt->entries);
  pt->entries = NULL;
  pt->bits = 0;
  pt->length = 0;
}

static void pt_insert_raw(stag_page_table_t *pt, uint64_t key, uint64_t owner) {
  size_t i = pt_probe(pt->entries, pt->bits, key);
  pt->entries[i].key = key;
  pt->entries[i].owner = owner;
  pt->length++;
}

static void pt_grow(stag_page_table_t *pt) {
  stag_pt_entry_t *old = pt->entries;
  size_t old_cap = (size_t)1U << pt->bits;
  pt->bits++;
  size_t new_cap = (size_t)1U << pt->bits;
  pt->entries = (stag_pt_entry_t *)xmalloc(new_cap * sizeof(stag_pt_entry_t));
  for (size_t i = 0; i < new_cap; i++) {
    pt->entries[i].key = PT_EMPTY;
    pt->entries[i].owner = 0;
  }
  pt->length = 0;
  for (size_t i = 0; i < old_cap; i++) {
    if (old[i].key != PT_EMPTY) {
      pt_insert_raw(pt, old[i].key, old[i].owner);
    }
  }
  free(old);
}

static void pt_add(stag_page_table_t *pt, const void *page, const void *owner) {
  uint64_t key = pt_page_num(page);
  uint64_t owner_num = pt_page_num(owner);
  size_t existing = pt_probe(pt->entries, pt->bits, key);
  if (pt->entries[existing].key == key) {
    stag_rt_fatal("page_table add: page already has an owner");
  }
  size_t cap = (size_t)1U << pt->bits;
  if (2U * (pt->length + 1U) > cap) {
    pt_grow(pt);
  }
  pt_insert_raw(pt, key, owner_num);
}

static void pt_remove(stag_page_table_t *pt, const void *page) {
  uint64_t key = pt_page_num(page);
  size_t mask = ((size_t)1U << pt->bits) - 1U;
  size_t hole = pt_probe(pt->entries, pt->bits, key);
  if (pt->entries[hole].key != key) {
    stag_rt_fatal("page_table remove: missing page");
  }
  size_t j = (hole + 1U) & mask;
  while (pt->entries[j].key != PT_EMPTY) {
    size_t home = pt_home(pt->bits, pt->entries[j].key);
    bool stays = (hole <= j) ? (hole < home && home <= j)
                             : (hole < home || home <= j);
    if (!stays) {
      pt->entries[hole] = pt->entries[j];
      hole = j;
    }
    j = (j + 1U) & mask;
  }
  pt->entries[hole].key = PT_EMPTY;
  pt->entries[hole].owner = 0;
  pt->length--;
}

static inline void *pt_find(const stag_page_table_t *pt, const void *addr) {
  if (pt->entries == NULL) {
    return NULL;
  }
  uint64_t key = pt_page_num(addr);
  size_t i = pt_probe(pt->entries, pt->bits, key);
  if (pt->entries[i].key == key) {
    return (void *)(uintptr_t)(pt->entries[i].owner << STAG_PAGE_SHIFT);
  }
  return NULL;
}

/* =========================================================================
 * Heap Structures
 * ========================================================================= */

typedef struct {
  uint64_t slot_bytes;
  uint64_t magic;
  uint64_t slots;
} region_desc_t;

static const uint32_t k_size_classes[STAG_NUM_CLASSES] = {
    1,   2,   3,   4,   5,   6,   7,   8,
    10,  12,  14,  16,  20,  24,  28,  32,
    40,  48,  56,  64,  80,  96,  112, 128,
    160, 192, 224, 256, 320, 384, 448, 512,
    640, 768, 896, 1024,
};

static inline void store_free_next(void *block, void *next) {
  memcpy(block, &next, sizeof(void *));
}

static inline void *load_free_next(const void *block) {
  void *next = NULL;
  memcpy(&next, block, sizeof(void *));
  return next;
}

static inline void *region_block(const stag_region_t *r, size_t i) {
  return r->base + STAG_DESC_BYTES + (i * r->slot_bytes) + 8U;
}

static stag_arena_t *arena_create(void) {
  stag_arena_t *a = (stag_arena_t *)xmalloc(sizeof(stag_arena_t));
  a->base = (char *)alloc_aligned(STAG_PAGE_BYTES, STAG_ARENA_BYTES);
  for (size_t i = 0; i < STAG_ARENA_PAGES; i++) {
    a->free_map[i] = true;
  }
  a->free_pages = STAG_ARENA_PAGES;
  a->hint = 0;
  a->next = NULL;
  return a;
}

static void arena_destroy(stag_arena_t *a) {
  free(a->base);
  free(a);
}

static int arena_take(stag_arena_t *a, size_t pages) {
  if (pages > a->free_pages) {
    return -1;
  }
  size_t run = 0;
  for (size_t p = a->hint; p < STAG_ARENA_PAGES; p++) {
    if (a->free_map[p]) {
      run++;
      if (run == pages) {
        size_t first = p + 1U - pages;
        for (size_t k = 0; k < pages; k++) {
          a->free_map[first + k] = false;
        }
        a->free_pages -= pages;
        if (first == a->hint) {
          a->hint = first + pages;
        }
        return (int)first;
      }
    } else {
      run = 0;
    }
  }
  return -1;
}

static void arena_release(stag_arena_t *a, size_t first, size_t pages) {
  for (size_t k = 0; k < pages; k++) {
    a->free_map[first + k] = true;
  }
  a->free_pages += pages;
  if (first < a->hint) {
    a->hint = first;
  }
}

static stag_region_t *add_region(stag_heap_state_t *heap,
                                 size_t pages,
                                 bool is_large,
                                 unsigned class_index,
                                 size_t slot_bytes,
                                 size_t slots,
                                 uint64_t magic) {
  char *base = NULL;
  stag_arena_t *owner_arena = NULL;
  size_t first_page = 0;

  if (pages <= STAG_ARENA_PAGES) {
    stag_arena_t *prev = NULL;
    stag_arena_t *a = heap->arenas;
    int first = -1;
    while (a != NULL) {
      first = arena_take(a, pages);
      if (first >= 0) {
        owner_arena = a;
        first_page = (size_t)first;
        break;
      }
      prev = a;
      a = a->next;
    }
    if (owner_arena == NULL) {
      stag_arena_t *fresh = arena_create();
      if (prev == NULL) {
        heap->arenas = fresh;
      } else {
        prev->next = fresh;
      }
      first = arena_take(fresh, pages);
      if (first < 0) {
        stag_rt_fatal("fresh arena has no room for %zu pages", pages);
      }
      owner_arena = fresh;
      first_page = (size_t)first;
    }
    base = owner_arena->base + (first_page * STAG_PAGE_BYTES);
  } else {
    base = (char *)alloc_aligned(STAG_PAGE_BYTES, pages * STAG_PAGE_BYTES);
  }

  region_desc_t desc;
  desc.slot_bytes = (uint64_t)slot_bytes;
  desc.magic = magic;
  desc.slots = (uint64_t)slots;
  memcpy(base, &desc, sizeof(desc));

  stag_region_t *r = (stag_region_t *)xmalloc(sizeof(stag_region_t));
  r->base = base;
  r->arena = owner_arena;
  r->first_page = first_page;
  r->pages = pages;
  r->is_large = is_large;
  r->class_index = class_index;
  r->slot_bytes = slot_bytes;
  r->slots = slots;
  r->next = heap->regions;
  heap->regions = r;

  for (size_t i = 0; i < pages; i++) {
    pt_add(&heap->page_table, base + (i * STAG_PAGE_BYTES), base);
  }
  return r;
}

static void release_region_backing(stag_heap_state_t *heap, stag_region_t *r) {
  for (size_t i = 0; i < r->pages; i++) {
    pt_remove(&heap->page_table, r->base + (i * STAG_PAGE_BYTES));
  }
  if (r->arena != NULL) {
    arena_release(r->arena, r->first_page, r->pages);
  } else {
    free(r->base);
  }
  free(r);
}

static void add_page(stag_heap_state_t *heap, unsigned class_index) {
  uint32_t words = k_size_classes[class_index];
  size_t slot_bytes = ((size_t)words + 1U) * 8U;
  size_t slots = (STAG_PAGE_BYTES - STAG_DESC_BYTES) / slot_bytes;
  /* Reciprocal ceil(2^32 / slot_bytes) for fast exact slot division. */
  uint64_t magic = ((UINT64_C(1) << STAG_DIV_SHIFT) + slot_bytes - 1U) / slot_bytes;
  stag_region_t *r = add_region(heap, 1U, false, class_index, slot_bytes, slots, magic);

  for (size_t i = slots; i > 0; i--) {
    void *block = region_block(r, i - 1U);
    stag_header_store(block, stag_header_free(words));
    store_free_next(block, heap->free_lists[class_index]);
    heap->free_lists[class_index] = block;
  }
}

static size_t large_pages(uint64_t words) {
  if (words > ((uint64_t)SIZE_MAX - STAG_DESC_BYTES - STAG_PAGE_BYTES) / 8ULL - 1ULL) {
    stag_rt_fatal("allocation too large (%" PRIu64 " words)", words);
  }
  uint64_t total_bytes = (uint64_t)STAG_DESC_BYTES + ((words + 1ULL) * 8ULL);
  uint64_t pages = (total_bytes + STAG_PAGE_BYTES - 1ULL) / STAG_PAGE_BYTES;
  return (size_t)pages;
}

static void *alloc_large(stag_heap_state_t *heap, uint64_t header, uint64_t words) {
  size_t slot_bytes = (size_t)((words + 1ULL) * 8ULL);
  size_t pages = large_pages(words);
  stag_region_t *r = add_region(heap, pages, true, 0U, slot_bytes, 1U, 0ULL);
  void *block = region_block(r, 0U);
  stag_header_store(block, header);
  memset(block, 0, (size_t)(words * 8ULL));
  return block;
}

void stag_heap_init_rt(stag_rt_t *rt) {
  stag_heap_state_t *heap = &rt->heap;
  memset(heap, 0, sizeof(*heap));
  rt->next_quote_stamp = STAG_INITIAL_QUOTE_STAMP;
  unsigned ci = 0;
  for (unsigned w = 1; w <= STAG_MAX_SMALL_WORDS; w++) {
    if (k_size_classes[ci] < w) {
      ci++;
    }
    heap->class_of_words[w] = (uint8_t)ci;
  }
  pt_init(&heap->page_table);
}

void stag_heap_finalize_handles_rt(stag_rt_t *rt) {
  stag_heap_state_t *heap = &rt->heap;
  stag_handle_finalizer_fn fn = heap->handle_finalizer;
  void *userdata = heap->handle_finalizer_userdata;
  if (fn == NULL) {
    return;
  }
  /* Clear callback first so finalizers cannot trigger double invocation. */
  heap->handle_finalizer = NULL;
  heap->handle_finalizer_userdata = NULL;
  for (stag_region_t *r = heap->regions; r != NULL; r = r->next) {
    for (size_t i = 0; i < r->slots; i++) {
      void *block = region_block(r, i);
      if (stag_header_kind(stag_header_load(block)) == STAG_KIND_HANDLE) {
        fn(block, userdata);
      }
    }
  }
}

void stag_heap_shutdown_rt(stag_rt_t *rt) {
  stag_heap_state_t *heap = &rt->heap;
  stag_region_t *r = heap->regions;
  while (r != NULL) {
    stag_region_t *next = r->next;
    release_region_backing(heap, r);
    r = next;
  }
  heap->regions = NULL;

  stag_arena_t *a = heap->arenas;
  while (a != NULL) {
    stag_arena_t *next = a->next;
    arena_destroy(a);
    a = next;
  }
  heap->arenas = NULL;

  pt_destroy(&heap->page_table);
  memset(heap, 0, sizeof(*heap));
}

uint64_t stag_heap_footprint_words_for_size_rt(const stag_rt_t *rt,
                                               uint64_t words) {
  if (words == 0) {
    return 0;
  }
  if (words > STAG_MAX_SMALL_WORDS) {
    return (uint64_t)large_pages(words) * (STAG_PAGE_BYTES / 8U);
  }
  return (uint64_t)k_size_classes[rt->heap.class_of_words[words]] + 1ULL;
}

uint64_t stag_heap_footprint_words_rt(const stag_rt_t *rt, uint64_t header) {
  return stag_heap_footprint_words_for_size_rt(
      rt, stag_fixed_header_size_words(header));
}

static void *heap_alloc_raw(stag_heap_state_t *heap,
                            uint64_t header,
                            uint64_t words) {
  void *block = NULL;
  if (words > STAG_MAX_SMALL_WORDS) {
    block = alloc_large(heap, header, words);
  } else {
    unsigned ci = heap->class_of_words[words];
    if (heap->free_lists[ci] == NULL) {
      add_page(heap, ci);
    }
    block = heap->free_lists[ci];
    if (block == NULL) {
      stag_rt_fatal("stag_heap_alloc: empty free list after add_page");
    }
    heap->free_lists[ci] = load_free_next(block);
    stag_header_store(block, header);
    memset(block, 0, (size_t)k_size_classes[ci] * 8U);
  }

  heap->live_blocks++;
  heap->live_words += words;
  return block;
}

void *stag_heap_alloc_rt(stag_rt_t *rt, uint64_t header) {
  stag_rt_require(rt, "stag_heap_alloc");
  const char *err = stag_validate_fixed_header(
      header, /*allow_handle=*/true, /*allow_immortal=*/true,
      /*allow_marked=*/false);
  if (err != NULL) {
    stag_rt_fatal("stag_heap_alloc: %s", err);
  }
  uint8_t kind = stag_header_kind(header);
  uint64_t words = stag_fixed_header_size_words(header);
  if (words == 0) {
    return (kind == STAG_KIND_BYTES) ? stag_empty_bytes() : stag_empty_block();
  }
  return heap_alloc_raw(&rt->heap, header, words);
}

void *stag_heap_alloc_array_rt(stag_rt_t *rt,
                               const stag_array_desc_t *desc,
                               uint64_t capacity) {
  stag_rt_require(rt, "stag_heap_alloc_array");
  uint64_t words = stag_array_alloc_size_words(desc, capacity,
                                               "stag_heap_alloc_array");
  uint64_t header = stag_header_desc_array(desc, STAG_COLOR_UNMARKED);
  void *block = heap_alloc_raw(&rt->heap, header, words);
  memcpy(block, &capacity, sizeof(capacity));
  return block;
}

bool stag_rt_heap_owns(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return false;
  }
  return pt_find(&rt->heap.page_table, addr) != NULL;
}

void *stag_rt_heap_block_start(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return NULL;
  }
  char *owner = (char *)pt_find(&rt->heap.page_table, addr);
  if (owner == NULL) {
    return NULL;
  }
  uintptr_t rel = (uintptr_t)addr - (uintptr_t)owner;
  if (rel < STAG_DESC_BYTES) {
    return NULL;
  }
  region_desc_t desc;
  memcpy(&desc, owner, sizeof(desc));

  uint64_t offset = (uint64_t)(rel - STAG_DESC_BYTES);
  uint64_t slot = (offset * desc.magic) >> STAG_DIV_SHIFT;
  if (slot >= desc.slots) {
    return NULL;
  }
  uint64_t slot_offset = slot * desc.slot_bytes;
  if (offset < slot_offset + 8ULL) {
    return NULL;
  }
  uint64_t within = offset - slot_offset - 8ULL;
  void *block = owner + STAG_DESC_BYTES + (size_t)slot_offset + 8U;
  uint64_t header = stag_header_load(block);
  if (stag_header_kind(header) == STAG_KIND_FREE) {
    return NULL;
  }
  if (within < stag_block_size_words(block, header) * 8ULL) {
    return block;
  }
  return NULL;
}

uint64_t stag_rt_heap_live_words(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0ULL;
  }
  return rt->heap.live_words;
}

uint64_t stag_rt_heap_live_blocks(const stag_rt_t *rt) {
  if (rt == NULL || !rt->initialized) {
    return 0ULL;
  }
  return rt->heap.live_blocks;
}

bool stag_rt_heap_is_live(const stag_rt_t *rt, const void *block) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(block)) {
    return false;
  }
  return stag_rt_heap_block_start(rt, block) == block;
}

void stag_rt_set_handle_finalizer(stag_rt_t *rt,
                                  stag_handle_finalizer_fn fn,
                                  void *userdata) {
  stag_rt_require(rt, "stag_rt_set_handle_finalizer");
  rt->heap.handle_finalizer = fn;
  rt->heap.handle_finalizer_userdata = userdata;
}

stag_sweep_stats_t stag_heap_sweep_rt(stag_rt_t *rt) {
  stag_heap_state_t *heap = &rt->heap;
  stag_sweep_stats_t stats = {0, 0, 0, 0, 0};

  for (unsigned i = 0; i < STAG_NUM_CLASSES; i++) {
    heap->free_lists[i] = NULL;
  }

  bool freed_any_region = false;
  stag_region_t **link = &heap->regions;
  while (*link != NULL) {
    stag_region_t *r = *link;
    if (!r->is_large) {
      uint32_t class_words = k_size_classes[r->class_index];
      size_t kept = 0;
      for (size_t i = 0; i < r->slots; i++) {
        void *block = region_block(r, i);
        uint64_t h = stag_header_load(block);
        uint8_t kind = stag_header_kind(h);
        if (kind == STAG_KIND_FREE) {
          continue;
        }
        uint8_t color = stag_header_color(h);
        uint64_t words = stag_block_size_words(block, h);
        if (color == STAG_COLOR_UNMARKED) {
          if (kind == STAG_KIND_HANDLE && heap->handle_finalizer != NULL) {
            heap->handle_finalizer(block, heap->handle_finalizer_userdata);
          }
          stats.freed_blocks++;
          stats.freed_words += words;
          stag_header_store(block, stag_header_free(class_words));
        } else if (color == STAG_COLOR_MARKED) {
          kept++;
          stats.kept_blocks++;
          stats.kept_words += words;
          stats.kept_footprint_words += (uint64_t)class_words + 1ULL;
          stag_header_store(block, stag_header_with_color(h, STAG_COLOR_UNMARKED));
        } else { /* STAG_COLOR_IMMORTAL */
          kept++;
          stats.kept_blocks++;
          stats.kept_words += words;
          stats.kept_footprint_words += (uint64_t)class_words + 1ULL;
        }
      }
      if (kept == 0) {
        *link = r->next;
        release_region_backing(heap, r);
        freed_any_region = true;
      } else {
        for (size_t i = r->slots; i > 0; i--) {
          void *block = region_block(r, i - 1U);
          if (stag_header_kind(stag_header_load(block)) == STAG_KIND_FREE) {
            store_free_next(block, heap->free_lists[r->class_index]);
            heap->free_lists[r->class_index] = block;
          }
        }
        link = &r->next;
      }
    } else {
      void *block = region_block(r, 0U);
      uint64_t h = stag_header_load(block);
      uint8_t kind = stag_header_kind(h);
      uint8_t color = stag_header_color(h);
      uint64_t words = stag_block_size_words(block, h);
      uint64_t footprint = (uint64_t)r->pages * (STAG_PAGE_BYTES / 8U);
      if (color == STAG_COLOR_UNMARKED) {
        if (kind == STAG_KIND_HANDLE && heap->handle_finalizer != NULL) {
          heap->handle_finalizer(block, heap->handle_finalizer_userdata);
        }
        stats.freed_blocks++;
        stats.freed_words += words;
        *link = r->next;
        release_region_backing(heap, r);
        freed_any_region = true;
      } else {
        stats.kept_blocks++;
        stats.kept_words += words;
        stats.kept_footprint_words += footprint;
        if (color == STAG_COLOR_MARKED) {
          stag_header_store(block, stag_header_with_color(h, STAG_COLOR_UNMARKED));
        }
        link = &r->next;
      }
    }
  }

  /* Release wholly empty arenas except the first. */
  if (freed_any_region && heap->arenas != NULL) {
    stag_arena_t **alink = &heap->arenas->next;
    while (*alink != NULL) {
      stag_arena_t *a = *alink;
      if (a->free_pages == STAG_ARENA_PAGES) {
        *alink = a->next;
        arena_destroy(a);
      } else {
        alink = &a->next;
      }
    }
  }

  heap->live_blocks = stats.kept_blocks;
  heap->live_words = stats.kept_words;
  return stats;
}

void stag_heap_iter_rt(const stag_rt_t *rt, stag_block_iter_fn fn, void *ctx) {
  for (const stag_region_t *r = rt->heap.regions; r != NULL; r = r->next) {
    for (size_t i = 0; i < r->slots; i++) {
      void *block = region_block(r, i);
      if (stag_header_kind(stag_header_load(block)) != STAG_KIND_FREE) {
        fn(block, r->slot_bytes, ctx);
      }
    }
  }
}

typedef struct {
  stag_block_visit_fn fn;
  void *userdata;
} heap_visitor_t;

static void visit_heap_block(void *block, size_t slot_bytes, void *ctx) {
  (void)slot_bytes;
  heap_visitor_t *visitor = ctx;
  visitor->fn(block, visitor->userdata);
}

void stag_rt_heap_iter(const stag_rt_t *rt,
                       stag_block_visit_fn fn,
                       void *userdata) {
  if (rt == NULL || !rt->initialized || fn == NULL) {
    return;
  }
  heap_visitor_t visitor = {fn, userdata};
  stag_heap_iter_rt(rt, visit_heap_block, &visitor);
}

/* =========================================================================
 * Static / Immortal Data
 * ========================================================================= */

void stag_static_init_rt(stag_rt_t *rt) {
  memset(&rt->static_data, 0, sizeof(rt->static_data));
}

void stag_static_shutdown_rt(stag_rt_t *rt) {
  stag_static_seg_t *seg = rt->static_data.segments;
  while (seg != NULL) {
    stag_static_seg_t *next = seg->next;
    free(seg->base);
    free(seg);
    seg = next;
  }
  free((void *)rt->static_data.registered_blocks);
  memset(&rt->static_data, 0, sizeof(rt->static_data));
}

void stag_rt_register_static_blocks(stag_rt_t *rt,
                                    const void *const *blocks,
                                    size_t count) {
  stag_rt_require(rt, "stag_rt_register_static_blocks");
  if (blocks == NULL || count == 0U) {
    return;
  }
  stag_static_state_t *sd = &rt->static_data;
  if (count > SIZE_MAX - sd->registered_count) {
    stag_rt_fatal("stag_rt_register_static_blocks: count overflow (%zu)", count);
  }
  size_t needed = sd->registered_count + count;
  if (needed > SIZE_MAX / sizeof(const void *)) {
    stag_rt_fatal("stag_rt_register_static_blocks: count overflow (%zu)",
                  needed);
  }
  if (needed > sd->registered_cap) {
    size_t new_cap = (sd->registered_cap == 0U) ? 8U : sd->registered_cap;
    while (new_cap < needed) {
      if (new_cap > SIZE_MAX / 2U) {
        new_cap = needed;
        break;
      }
      new_cap *= 2U;
    }
    if (new_cap > SIZE_MAX / sizeof(const void *)) {
      new_cap = needed;
    }
    sd->registered_blocks = (const void **)xrealloc(
        (void *)sd->registered_blocks, new_cap * sizeof(const void *));
    sd->registered_cap = new_cap;
  }
  memcpy((void *)(sd->registered_blocks + sd->registered_count),
         blocks,
         count * sizeof(const void *));
  sd->registered_count = needed;
}

void stag_register_static_blocks(const void *const *blocks, size_t count) {
  stag_rt_register_static_blocks(
      stag_rt_require_default("stag_register_static_blocks"), blocks, count);
}

void *stag_rt_static_alloc(stag_rt_t *rt, uint64_t header) {
  stag_rt_require(rt, "stag_rt_static_alloc");

  const char *err = stag_validate_fixed_header(
      header, /*allow_handle=*/false, /*allow_immortal=*/true,
      /*allow_marked=*/true);
  if (err != NULL) {
    stag_rt_fatal("stag_rt_static_alloc: %s", err);
  }
  uint8_t kind = stag_header_kind(header);
  uint64_t words = stag_fixed_header_size_words(header);
  if (words == 0) {
    return (kind == STAG_KIND_BYTES) ? stag_empty_bytes() : stag_empty_block();
  }
  if (words > ((uint64_t)SIZE_MAX / 8ULL) - 1ULL) {
    stag_rt_fatal("stag_rt_static_alloc: allocation too large (%" PRIu64 " words)",
                  words);
  }

  size_t bytes = (size_t)((words + 1ULL) * 8ULL);
  stag_static_state_t *sd = &rt->static_data;
  stag_static_seg_t *seg = sd->current;
  if (seg == NULL || (seg->cap - seg->used) < bytes) {
    size_t cap = (bytes > STAG_STATIC_SEG_BYTES) ? bytes : STAG_STATIC_SEG_BYTES;
    stag_static_seg_t *fresh = (stag_static_seg_t *)xmalloc(sizeof(stag_static_seg_t));
    fresh->base = (char *)xcalloc(1U, cap);
    fresh->cap = cap;
    fresh->used = 0;
    fresh->next = sd->segments;
    sd->segments = fresh;
    if (bytes <= STAG_STATIC_SEG_BYTES) {
      sd->current = fresh;
    }
    seg = fresh;
  }

  char *raw = seg->base + seg->used;
  seg->used += bytes;
  void *block = raw + 8U;
  stag_header_store(block, stag_header_with_color(header, STAG_COLOR_IMMORTAL));
  return block;
}

bool stag_rt_static_owns(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return false;
  }
  uintptr_t p = (uintptr_t)addr;
  for (const stag_static_seg_t *seg = rt->static_data.segments;
       seg != NULL;
       seg = seg->next) {
    uintptr_t base = (uintptr_t)seg->base;
    uintptr_t end = base + seg->used;
    if (p >= base && p < end) {
      return true;
    }
  }
  for (size_t i = 0; i < rt->static_data.registered_count; i++) {
    const void *block = rt->static_data.registered_blocks[i];
    if (stag_is_non_pointer(block)) {
      continue;
    }
    uintptr_t base = (uintptr_t)block;
    uint64_t h = stag_header_load(block);
    uint64_t words = stag_block_size_words(block, h);
    if (words == 0ULL) {
      if (p == base) {
        return true;
      }
    } else if (words <= (UINTPTR_MAX - base) / 8ULL) {
      uintptr_t end = base + (uintptr_t)(words * 8ULL);
      if (p >= base && p < end) {
        return true;
      }
    }
  }
  return false;
}

bool stag_static_is_block_base_rt(const stag_rt_t *rt, const void *addr) {
  if (rt == NULL || !rt->initialized || stag_is_non_pointer(addr)) {
    return false;
  }
  uintptr_t p = (uintptr_t)addr;
  for (const stag_static_seg_t *seg = rt->static_data.segments;
       seg != NULL;
       seg = seg->next) {
    uintptr_t base = (uintptr_t)seg->base;
    uintptr_t end = base + seg->used;
    if (p < base || p >= end) {
      continue;
    }
    size_t off = 0;
    while (off < seg->used) {
      if (seg->used - off < 8U) {
        return false;
      }
      void *block = seg->base + off + 8U;
      uintptr_t baddr = (uintptr_t)block;
      if (baddr == p) {
        return true;
      }
      if (baddr > p) {
        return false;
      }
      uint64_t h = stag_header_load(block);
      uint64_t size_words = stag_block_size_words(block, h);
      if (size_words > ((uint64_t)(seg->used - off) / 8ULL) - 1ULL) {
        return false;
      }
      off += (size_t)((size_words + 1ULL) * 8ULL);
    }
    return false;
  }
  for (size_t i = 0; i < rt->static_data.registered_count; i++) {
    if (rt->static_data.registered_blocks[i] == addr) {
      return true;
    }
  }
  return false;
}

void stag_rt_static_iter(const stag_rt_t *rt,
                         stag_block_visit_fn fn,
                         void *userdata) {
  if (rt == NULL || !rt->initialized || fn == NULL) {
    return;
  }
  size_t count = 0;
  for (const stag_static_seg_t *seg = rt->static_data.segments;
       seg != NULL;
       seg = seg->next) {
    count++;
  }
  if (count == 0U) {
    return;
  }
  const stag_static_seg_t *stack_buf[32];
  const stag_static_seg_t **segs = stack_buf;
  if (count > 32U) {
    if (count > SIZE_MAX / sizeof(const stag_static_seg_t *)) {
      stag_rt_fatal("stag_rt_static_iter: too many segments");
    }
    segs = (const stag_static_seg_t **)xmalloc(
        count * sizeof(const stag_static_seg_t *));
  }
  size_t idx = count;
  for (const stag_static_seg_t *seg = rt->static_data.segments;
       seg != NULL;
       seg = seg->next) {
    segs[--idx] = seg;
  }
  for (size_t i = 0; i < count; i++) {
    const stag_static_seg_t *seg = segs[i];
    size_t off = 0;
    while (off < seg->used) {
      void *block = seg->base + off + 8U;
      uint64_t h = stag_header_load(block);
      uint64_t size_words = stag_block_size_words(block, h);
      size_t step = (size_t)((size_words + 1ULL) * 8ULL);
      fn(block, userdata);
      off += step;
    }
  }
  if (segs != stack_buf) {
    free(segs);
  }
}

/* =========================================================================
 * Runtime-Owned Descriptor Interning Pool
 * ========================================================================= */

void stag_desc_pool_init_rt(stag_rt_t *rt) {
  memset(&rt->desc_pool, 0, sizeof(rt->desc_pool));
}

void stag_desc_pool_shutdown_rt(stag_rt_t *rt) {
  stag_desc_pool_t *p = &rt->desc_pool;
  for (size_t i = 0; i < p->type_count; i++) {
    free(p->type_descs[i]);
  }
  free(p->type_descs);
  for (size_t i = 0; i < p->array_count; i++) {
    free(p->array_descs[i]);
  }
  free(p->array_descs);
  memset(p, 0, sizeof(*p));
}

static void check_bitmap_tail(const uint64_t *bitmap,
                              uint32_t ptrdata_words,
                              const char *where) {
  uint32_t rem = ptrdata_words % 64U;
  if (rem != 0U) {
    uint64_t last = bitmap[ptrdata_words / 64U];
    uint64_t valid_mask = (UINT64_C(1) << rem) - 1ULL;
    if ((last & ~valid_mask) != 0ULL) {
      stag_rt_fatal("%s: bitmap has set bits beyond ptrdata_words (%u)",
                    where, ptrdata_words);
    }
  }
}

const stag_type_desc_t *stag_rt_intern_type_desc(stag_rt_t *rt,
                                                 uint32_t size_words,
                                                 uint32_t ptrdata_words,
                                                 const uint64_t *bitmap) {
  stag_rt_require(rt, "stag_rt_intern_type_desc");
  if (ptrdata_words > size_words) {
    stag_rt_fatal("stag_rt_intern_type_desc: ptrdata_words (%u) > size_words (%u)",
                  ptrdata_words, size_words);
  }
  size_t n_words = stag_bitmap_word_count(ptrdata_words);
  if (n_words > 0U && bitmap == NULL) {
    stag_rt_fatal("stag_rt_intern_type_desc: NULL bitmap with ptrdata_words=%u",
                  ptrdata_words);
  }
  check_bitmap_tail(bitmap, ptrdata_words, "stag_rt_intern_type_desc");

  stag_desc_pool_t *p = &rt->desc_pool;
  for (size_t i = 0; i < p->type_count; i++) {
    stag_type_desc_t *d = p->type_descs[i];
    if (d->size_words == size_words &&
        d->ptrdata_words == ptrdata_words &&
        (n_words == 0U ||
         memcmp(d->bitmap, bitmap, n_words * sizeof(uint64_t)) == 0)) {
      return d;
    }
  }

  size_t alloc_bytes = sizeof(stag_type_desc_t) + n_words * sizeof(uint64_t);
  stag_type_desc_t *desc = (stag_type_desc_t *)xmalloc(alloc_bytes);
  if (((uintptr_t)desc >> 56) != 0U || ((uintptr_t)desc & 7U) != 0U) {
    free(desc);
    stag_rt_fatal("stag_rt_intern_type_desc: invalid descriptor address");
  }
  desc->size_words = size_words;
  desc->ptrdata_words = ptrdata_words;
  if (n_words > 0U) {
    memcpy(desc->bitmap, bitmap, n_words * sizeof(uint64_t));
  }

  if (p->type_count == p->type_cap) {
    size_t new_cap = (p->type_cap == 0U) ? 16U : (p->type_cap * 2U);
    if (new_cap < p->type_cap ||
        new_cap > SIZE_MAX / sizeof(stag_type_desc_t *)) {
      free(desc);
      stag_rt_fatal("stag_rt_intern_type_desc: table overflow");
    }
    p->type_descs = (stag_type_desc_t **)xrealloc(
        p->type_descs, new_cap * sizeof(stag_type_desc_t *));
    p->type_cap = new_cap;
  }
  p->type_descs[p->type_count++] = desc;
  return desc;
}

const stag_array_desc_t *stag_rt_intern_array_desc(stag_rt_t *rt,
                                                   uint32_t elem_bytes,
                                                   uint32_t elem_ptrdata_words,
                                                   const uint64_t *elem_bitmap) {
  stag_rt_require(rt, "stag_rt_intern_array_desc");
  if (elem_ptrdata_words > 0U) {
    if ((elem_bytes % 8U) != 0U ||
        (uint64_t)elem_ptrdata_words * 8ULL > (uint64_t)elem_bytes) {
      stag_rt_fatal("stag_rt_intern_array_desc: invalid elem_bytes=%u for "
                    "elem_ptrdata_words=%u",
                    elem_bytes, elem_ptrdata_words);
    }
  }
  size_t n_words = stag_bitmap_word_count(elem_ptrdata_words);
  if (n_words > 0U && elem_bitmap == NULL) {
    stag_rt_fatal("stag_rt_intern_array_desc: NULL bitmap with elem_ptrdata_words=%u",
                  elem_ptrdata_words);
  }
  check_bitmap_tail(elem_bitmap, elem_ptrdata_words, "stag_rt_intern_array_desc");

  stag_desc_pool_t *p = &rt->desc_pool;
  for (size_t i = 0; i < p->array_count; i++) {
    stag_array_desc_t *d = p->array_descs[i];
    if (d->elem_bytes == elem_bytes &&
        d->elem_ptrdata_words == elem_ptrdata_words &&
        (n_words == 0U ||
         memcmp(d->elem_bitmap, elem_bitmap, n_words * sizeof(uint64_t)) == 0)) {
      return d;
    }
  }

  size_t alloc_bytes = sizeof(stag_array_desc_t) + n_words * sizeof(uint64_t);
  stag_array_desc_t *desc = (stag_array_desc_t *)xmalloc(alloc_bytes);
  if (((uintptr_t)desc >> 56) != 0U || ((uintptr_t)desc & 7U) != 0U) {
    free(desc);
    stag_rt_fatal("stag_rt_intern_array_desc: invalid descriptor address");
  }
  desc->elem_bytes = elem_bytes;
  desc->elem_ptrdata_words = elem_ptrdata_words;
  if (n_words > 0U) {
    memcpy(desc->elem_bitmap, elem_bitmap, n_words * sizeof(uint64_t));
  }

  if (p->array_count == p->array_cap) {
    size_t new_cap = (p->array_cap == 0U) ? 16U : (p->array_cap * 2U);
    if (new_cap < p->array_cap ||
        new_cap > SIZE_MAX / sizeof(stag_array_desc_t *)) {
      free(desc);
      stag_rt_fatal("stag_rt_intern_array_desc: table overflow");
    }
    p->array_descs = (stag_array_desc_t **)xrealloc(
        p->array_descs, new_cap * sizeof(stag_array_desc_t *));
    p->array_cap = new_cap;
  }
  p->array_descs[p->array_count++] = desc;
  return desc;
}

/* =========================================================================
 * Default Global-Instance Heap Wrappers
 * ========================================================================= */

bool stag_heap_owns(const void *addr) {
  return stag_rt_heap_owns(stag_rt_default(), addr);
}

void *stag_heap_block_start(const void *addr) {
  return stag_rt_heap_block_start(stag_rt_default(), addr);
}
