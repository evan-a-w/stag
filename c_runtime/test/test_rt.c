#define _XOPEN_SOURCE 700

#include "stag_rt.h"

#include <inttypes.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#define CHECK(cond)                                                            \
  do {                                                                         \
    if (!(cond)) {                                                             \
      fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond);          \
      exit(1);                                                                 \
    }                                                                          \
  } while (0)

static void check_invariants_ok(const char *where) {
  const char *err = stag_gc_check_invariants();
  if (err != NULL) {
    fprintf(stderr, "INVARIANT VIOLATION (%s): %s\n", where, err);
    exit(1);
  }
}

/* =========================================================================
 * 1. Header Encoding & Decoding
 * ========================================================================= */

static void test_headers(void) {
  uint64_t h1 = stag_header_scanned(10U, 3U, STAG_COLOR_UNMARKED);
  CHECK(stag_header_kind(h1) == STAG_KIND_SCANNED);
  CHECK(stag_header_color(h1) == STAG_COLOR_UNMARKED);
  CHECK(stag_header_size_words(h1) == 10ULL);
  CHECK(stag_header_scalar_words(h1) == 3ULL);

  uint64_t h1m = stag_header_with_color(h1, STAG_COLOR_MARKED);
  CHECK(stag_header_color(h1m) == STAG_COLOR_MARKED);
  CHECK(stag_header_kind(h1m) == STAG_KIND_SCANNED);
  CHECK(stag_header_size_words(h1m) == 10ULL);
  CHECK(stag_header_scalar_words(h1m) == 3ULL);

  uint64_t h2 = stag_header_bytes(0ULL, STAG_COLOR_IMMORTAL);
  CHECK(stag_header_kind(h2) == STAG_KIND_BYTES);
  CHECK(stag_header_color(h2) == STAG_COLOR_IMMORTAL);
  CHECK(stag_header_bytes_len(h2) == 0ULL);
  CHECK(stag_header_size_words(h2) == 0ULL);
  CHECK(stag_header_scalar_words(h2) == 0ULL);

  uint64_t h3 = stag_header_bytes(13ULL, STAG_COLOR_UNMARKED);
  CHECK(stag_header_bytes_len(h3) == 13ULL);
  CHECK(stag_header_size_words(h3) == 2ULL);
  CHECK(stag_header_scalar_words(h3) == 2ULL);

  uint64_t h4 = stag_header_bytes(16ULL, STAG_COLOR_UNMARKED);
  CHECK(stag_header_size_words(h4) == 2ULL);

  uint64_t hf = stag_header_free(64U);
  CHECK(stag_header_kind(hf) == STAG_KIND_FREE);
  CHECK(stag_header_color(hf) == STAG_COLOR_UNMARKED);
  CHECK(stag_header_size_words(hf) == 64ULL);

  uint64_t hh0 = stag_header_handle(0U);
  CHECK(stag_header_kind(hh0) == STAG_KIND_HANDLE);
  CHECK(stag_header_color(hh0) == STAG_COLOR_UNMARKED);
  CHECK(stag_header_size_words(hh0) == 1ULL);
  CHECK(stag_header_scalar_words(hh0) == 1ULL);
  CHECK(hh0 == ((UINT64_C(1) << 32) | (UINT64_C(1) << 8) | (UINT64_C(3) << 2)));

  uint64_t hh5 = stag_header_handle(5U);
  CHECK(stag_header_kind(hh5) == STAG_KIND_HANDLE);
  CHECK(stag_header_color(hh5) == STAG_COLOR_UNMARKED);
  CHECK(stag_header_size_words(hh5) == 6ULL);
  CHECK(stag_header_scalar_words(hh5) == 1ULL);
  CHECK(hh5 == ((UINT64_C(6) << 32) | (UINT64_C(1) << 8) | (UINT64_C(3) << 2)));

  /* Empty immortal atoms */
  void *eb = stag_empty_block();
  void *es = stag_empty_bytes();
  CHECK(eb != es);
  CHECK(!stag_is_non_pointer(eb));
  CHECK(!stag_is_non_pointer(es));
  CHECK(stag_header_kind(stag_header_load(eb)) == STAG_KIND_SCANNED);
  CHECK(stag_header_color(stag_header_load(eb)) == STAG_COLOR_IMMORTAL);
  CHECK(stag_header_size_words(stag_header_load(eb)) == 0ULL);
  CHECK(stag_header_kind(stag_header_load(es)) == STAG_KIND_BYTES);
  CHECK(stag_header_color(stag_header_load(es)) == STAG_COLOR_IMMORTAL);
  CHECK(stag_header_bytes_len(stag_header_load(es)) == 0ULL);

  /* Non-pointer threshold */
  CHECK(stag_is_non_pointer(NULL));
  CHECK(stag_is_non_pointer((void *)(uintptr_t)1U));
  CHECK(stag_is_non_pointer((void *)(uintptr_t)4095U));
  CHECK(!stag_is_non_pointer((void *)(uintptr_t)4096U));

  printf("headers: ok\n");
}

/* =========================================================================
 * 2. Heap Allocation, Reuse, Large Blocks & Interior Pointers
 * ========================================================================= */

static void test_heap_and_interior_ptrs(void) {
  stag_rt_init(0, NULL);

  /* Zero-size allocations return empty immortal atoms. */
  CHECK(stag_gc_alloc(stag_header_scanned(0U, 0U, STAG_COLOR_UNMARKED)) ==
        stag_empty_block());
  CHECK(stag_gc_alloc(stag_header_bytes(0ULL, STAG_COLOR_UNMARKED)) ==
        stag_empty_bytes());

  /* Small block (5 words, rounded up to size class 5; 9 words rounds up to 10). */
  void **roots = stag_shadow_push(3U);
  void *b9 = stag_gc_alloc(stag_header_scanned(9U, 5U, STAG_COLOR_UNMARKED));
  roots[0] = b9;
  CHECK(stag_heap_owns(b9));
  for (int i = 0; i < 9; i++) {
    CHECK(((uint64_t *)b9)[i] == 0ULL);
  }
  /* Interior pointer lookups: every byte in [0, 9*8) maps back to b9. */
  CHECK(stag_heap_block_start(b9) == b9);
  CHECK(stag_heap_block_start((char *)b9 + 1) == b9);
  CHECK(stag_heap_block_start((char *)b9 + 71) == b9);
  /* Header and slot padding past size_words*8 must return NULL. */
  CHECK(stag_heap_block_start((char *)b9 - 8) == NULL);
  CHECK(stag_heap_block_start((char *)b9 - 1) == NULL);
  CHECK(stag_heap_block_start((char *)b9 + 72) == NULL);
  CHECK(stag_heap_block_start(stag_empty_block()) == NULL);
  int stack_var = 42;
  CHECK(stag_heap_block_start(&stack_var) == NULL);

  /* Large block (> 1024 words = > 8 KiB) */
  void *big = stag_gc_alloc(stag_header_bytes(20000ULL, STAG_COLOR_UNMARKED));
  roots[1] = big;
  CHECK(stag_heap_owns(big));
  CHECK(stag_heap_block_start(big) == big);
  CHECK(stag_heap_block_start((char *)big + 19999) == big);
  CHECK(stag_heap_block_start((char *)big - 8) == NULL);

  /* Oversized block (> 4 MiB arena -> dedicated chunk) */
  void *huge = stag_gc_alloc(stag_header_bytes(5U * 1024U * 1024U, STAG_COLOR_UNMARKED));
  roots[2] = huge;
  CHECK(stag_heap_owns(huge));
  CHECK(stag_heap_block_start(huge) == huge);
  CHECK(stag_heap_block_start((char *)huge + (4U * 1024U * 1024U)) == huge);

  /* Interior pointer keeps block alive during GC! */
  roots[0] = (char *)b9 + 24;
  roots[2] = NULL; /* huge becomes dead */
  stag_gc_collect();
  check_invariants_ok("after large+interior GC");
  CHECK(stag_heap_block_start(b9) == b9);
  CHECK(stag_heap_block_start(big) == big);
  CHECK(!stag_heap_owns(huge));

  /* Slot reuse after freeing a dead small block */
  void *dead = stag_gc_alloc(stag_header_scanned(4U, 4U, STAG_COLOR_UNMARKED));
  CHECK(stag_heap_block_start(dead) == dead);
  stag_gc_collect();
  CHECK(stag_heap_block_start(dead) == NULL);
  void *reused = stag_gc_alloc(stag_header_scanned(4U, 4U, STAG_COLOR_UNMARKED));
  CHECK(reused == dead);

  /* Nested structs kept alive solely through interior pointers */
  void *leaf = stag_string_alloc("deep-leaf", 9U);
  roots[2] = leaf;
  void *mid = stag_gc_alloc(stag_header_scanned(6U, 3U, STAG_COLOR_UNMARKED));
  ((uint64_t *)mid)[0] = 0x1111ULL;
  ((uint64_t *)mid)[1] = 0x2222ULL;
  ((uint64_t *)mid)[2] = 0x3333ULL;
  ((void **)mid)[5] = roots[2];
  roots[2] = mid;
  void *outer = stag_gc_alloc(stag_header_scanned(4U, 2U, STAG_COLOR_UNMARKED));
  ((uint64_t *)outer)[0] = 0xAAAAULL;
  ((void **)outer)[2] = (char *)roots[2] + 32; /* interior ptr into mid */
  roots[0] = (char *)outer + 16; /* interior ptr into outer */
  roots[1] = NULL;
  roots[2] = NULL;
  stag_gc_collect();
  check_invariants_ok("nested interior pointers");
  CHECK(stag_heap_block_start(outer) == outer);
  CHECK(stag_heap_block_start(mid) == mid);
  CHECK(stag_heap_block_start(leaf) == leaf);
  CHECK(stag_string_len(leaf) == 9U &&
        memcmp(stag_string_data(leaf), "deep-leaf", 9U) == 0);

  /* Multi-arena heap growth (> 4 MiB of small blocks) and arena reclamation */
  roots[0] = NULL;
  for (int i = 0; i < 1200; i++) {
    void *blk = stag_gc_alloc(stag_header_scanned(600U, 599U, STAG_COLOR_UNMARKED));
    ((uint64_t *)blk)[0] = (uint64_t)i;
    ((void **)blk)[599] = roots[0];
    roots[0] = blk;
  }
  stag_gc_collect();
  check_invariants_ok("multi-arena live");
  CHECK(stag_gc_stats().marked_blocks == 1200ULL);
  roots[0] = NULL;
  stag_gc_collect();
  check_invariants_ok("multi-arena reclaimed");
  CHECK(stag_gc_stats().freed_blocks == 1200ULL);

  stag_shadow_pop(3U);
  check_invariants_ok("heap test end");
  stag_rt_shutdown();
  printf("heap & interior ptrs: ok\n");
}

/* =========================================================================
 * 3. GC Reachability, Cycles, Globals, Immortal Blocks, Stress & Invariants
 * ========================================================================= */

static void *g_test_global_roots[2] = {NULL, NULL};

static void test_gc_and_invariants(void) {
  stag_rt_init(0, NULL);
  g_test_global_roots[0] = NULL;
  g_test_global_roots[1] = NULL;
  stag_register_global_roots(g_test_global_roots, 2U);

  /* Cycle kept alive via global root */
  void **roots = stag_shadow_push(2U);
  void *n1 = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
  roots[0] = n1;
  void *n2 = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
  roots[1] = n2;
  ((uint64_t *)n1)[0] = 111;
  ((void **)n1)[1] = n2;
  ((uint64_t *)n2)[0] = 222;
  ((void **)n2)[1] = n1;
  g_test_global_roots[0] = n1;

  /* Unreachable cycle should be reclaimed */
  void *u1 = stag_gc_alloc(stag_header_scanned(2U, 0U, STAG_COLOR_UNMARKED));
  void *u2 = stag_gc_alloc(stag_header_scanned(2U, 0U, STAG_COLOR_UNMARKED));
  ((void **)u1)[0] = u2;
  ((void **)u2)[0] = u1;

  /* Immortal block stays alive even with zero roots */
  void *imm = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_IMMORTAL));
  ((uint64_t *)imm)[0] = 999;
  ((void **)imm)[1] = (void *)(uintptr_t)7U; /* niche value */

  /* Niche value and non-heap pointer in shadow root */
  int foreign = 123;
  roots[0] = (void *)(uintptr_t)4095U;
  roots[1] = &foreign;

  stag_gc_collect();
  stag_gc_stats_t st = stag_gc_stats();
  CHECK(st.collections == 1ULL);
  CHECK(st.marked_blocks == 2ULL);
  CHECK(st.marked_words == 4ULL);
  CHECK(st.freed_blocks == 2ULL);
  CHECK(st.freed_words == 4ULL);
  CHECK(st.live_words == 6ULL); /* n1(2) + n2(2) + imm(2) */
  CHECK(stag_heap_block_start(imm) == imm);
  CHECK(((uint64_t *)n1)[0] == 111 && ((uint64_t *)n2)[0] == 222);
  check_invariants_ok("after cycle + immortal GC");

  /* ---- Deliberate invariant violation tests ---- */

  /* (a) Heap block pointing into Data_stack (Option A violation) */
  stag_region_mark_t rm = stag_region_enter();
  void *ds_blk = stag_region_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
  ((void **)n1)[1] = ds_blk;
  const char *err = stag_gc_check_invariants();
  CHECK(err != NULL && strstr(err, "data stack") != NULL);
  ((void **)n1)[1] = n2;
  check_invariants_ok("restored after heap->data_stack");

  /* (b) Global root pointing into Data_stack */
  g_test_global_roots[1] = ds_blk;
  err = stag_gc_check_invariants();
  CHECK(err != NULL && strstr(err, "data stack") != NULL);
  g_test_global_roots[1] = NULL;
  check_invariants_ok("restored after global->data_stack");

  /* (c) Shadow stack holding dangling pointer past live Data_stack top */
  roots[0] = ds_blk;
  check_invariants_ok("live data_stack ptr in shadow root is valid");
  stag_region_exit(rm);
  err = stag_gc_check_invariants();
  CHECK(err != NULL && strstr(err, "past live top") != NULL);
  stag_clear_dead_region_ptrs(roots, 2U);
  CHECK(roots[0] == NULL);
  CHECK(roots[1] == &foreign);
  check_invariants_ok("after clear_dead_region_ptrs");

  /* (d) Heap block left Marked between collections */
  uint64_t saved_h = stag_header_load(n2);
  stag_header_store(n2, stag_header_with_color(saved_h, STAG_COLOR_MARKED));
  err = stag_gc_check_invariants();
  CHECK(err != NULL && strstr(err, "Marked") != NULL);
  stag_header_store(n2, saved_h);
  check_invariants_ok("restored after Marked check");

  /* (e) Immortal block pointing to mortal block */
  ((void **)imm)[1] = n1;
  err = stag_gc_check_invariants();
  CHECK(err != NULL && strstr(err, "immortal") != NULL);
  ((void **)imm)[1] = stag_empty_block();
  check_invariants_ok("restored after immortal->mortal check");

  /* (f) Aggressive GC stress test */
  stag_gc_set_config(1U, 16U);
  g_test_global_roots[0] = NULL;
  roots[0] = NULL;
  roots[1] = NULL;
  for (int i = 0; i < 400; i++) {
    void *s = stag_string_of_int(i);
    roots[1] = s;
    void *cell = stag_gc_alloc(stag_header_scanned(2U, 0U, STAG_COLOR_UNMARKED));
    ((void **)cell)[0] = roots[1];
    ((void **)cell)[1] = roots[0];
    roots[0] = cell;
    roots[1] = NULL;
    if ((i % 50) == 0) {
      check_invariants_ok("stress loop");
    }
  }
  /* Verify all 400 strings survived intact in reverse order. */
  void *cur = roots[0];
  for (int i = 399; i >= 0; i--) {
    CHECK(!stag_is_non_pointer(cur));
    void *s = ((void **)cur)[0];
    CHECK(stag_int_of_string(s) == i);
    cur = ((void **)cur)[1];
  }
  CHECK(cur == NULL);
  CHECK(stag_gc_stats().collections > 10ULL);

  /* (g) SIZE_MAX space_overhead must saturate without overflowing (both <100 and >=200 live words). */
  {
    stag_rt_t *ov_rt = stag_rt_create();
    void **ov_roots = stag_rt_shadow_push(ov_rt, 2U);
    /* Case 1: small live footprint (< 100 words). */
    ov_roots[0] = stag_rt_gc_alloc(ov_rt, stag_header_scanned(10U, 10U, STAG_COLOR_UNMARKED));
    stag_rt_gc_collect(ov_rt);
    stag_rt_set_gc_config(ov_rt, SIZE_MAX, 0U);
    uint64_t colls = stag_rt_gc_stats(ov_rt).collections;
    for (int i = 0; i < 64; i++) {
      (void)stag_rt_gc_alloc(ov_rt, stag_header_bytes(64ULL, STAG_COLOR_UNMARKED));
    }
    CHECK(stag_rt_gc_stats(ov_rt).collections == colls);

    /* Case 2: larger live footprint (>= 200 words, where live/100 >= 2). */
    ov_roots[1] = stag_rt_gc_alloc(ov_rt, stag_header_scanned(500U, 500U, STAG_COLOR_UNMARKED));
    stag_rt_gc_collect(ov_rt);
    colls = stag_rt_gc_stats(ov_rt).collections;
    for (int i = 0; i < 64; i++) {
      (void)stag_rt_gc_alloc(ov_rt, stag_header_bytes(256ULL, STAG_COLOR_UNMARKED));
    }
    CHECK(stag_rt_gc_stats(ov_rt).collections == colls);

    /* Zero-size allocation still checks should_collect when allocated_words > threshold. */
    stag_rt_set_gc_config(ov_rt, 0U, 0U);
    (void)stag_rt_gc_alloc(ov_rt, stag_header_bytes(0ULL, STAG_COLOR_UNMARKED));
    CHECK(stag_rt_gc_stats(ov_rt).collections == colls + 1ULL);

    stag_rt_shadow_pop(ov_rt, 2U);
    stag_rt_destroy(ov_rt);
  }

  /* (h) stag_rt_unregister_global_roots cleanly removes individual root arrays. */
  {
    stag_rt_t *gr_rt = stag_rt_create();
    void *arr1[1] = {NULL};
    void *arr2[1] = {NULL};
    void *arr3[1] = {NULL};
    stag_rt_register_global_roots(gr_rt, arr1, 1U);
    stag_rt_register_global_roots(gr_rt, arr2, 1U);
    stag_rt_register_global_roots(gr_rt, arr3, 1U);

    arr1[0] = stag_rt_string_alloc(gr_rt, "g1", 2U);
    arr2[0] = stag_rt_string_alloc(gr_rt, "g2", 2U);
    arr3[0] = stag_rt_string_alloc(gr_rt, "g3", 2U);

    stag_rt_gc_collect(gr_rt);
    CHECK(stag_rt_heap_is_live(gr_rt, arr1[0]));
    CHECK(stag_rt_heap_is_live(gr_rt, arr2[0]));
    CHECK(stag_rt_heap_is_live(gr_rt, arr3[0]));

    /* Unregister middle array; arr2[0] should now be reclaimed while arr1/arr3 survive. */
    stag_rt_unregister_global_roots(gr_rt, arr2);
    /* Redundant & NULL unregistrations are safe no-ops. */
    stag_rt_unregister_global_roots(gr_rt, arr2);
    stag_rt_unregister_global_roots(gr_rt, NULL);

    stag_rt_gc_collect(gr_rt);
    CHECK(stag_rt_heap_is_live(gr_rt, arr1[0]));
    CHECK(!stag_rt_heap_is_live(gr_rt, arr2[0]));
    CHECK(stag_rt_heap_is_live(gr_rt, arr3[0]));
    CHECK(stag_rt_gc_check_invariants(gr_rt) == NULL);

    stag_rt_unregister_global_roots(gr_rt, arr1);
    stag_rt_unregister_global_roots(gr_rt, arr3);
    stag_rt_gc_collect(gr_rt);
    CHECK(stag_rt_heap_live_blocks(gr_rt) == 0ULL);
    CHECK(stag_rt_gc_check_invariants(gr_rt) == NULL);
    stag_rt_destroy(gr_rt);
  }

  stag_shadow_pop(2U);
  check_invariants_ok("gc test end");
  stag_rt_shutdown();
  printf("gc & invariants: ok\n");
}

/* =========================================================================
 * 4. Data Stack Regions & GC Interaction
 * ========================================================================= */

static void test_data_stack(void) {
  stag_rt_init(0, NULL);

  stag_region_mark_t outer = stag_region_enter();
  /* 38-bit generation + 24-bit depth fits in 62 bits (non-negative 63-bit OCaml int). */
  CHECK(outer < (UINT64_C(1) << 62));
  void *outer_blk = stag_region_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
  CHECK(stag_data_stack_contains(outer_blk));
  CHECK(stag_data_stack_live_contains(outer_blk));

  /* Heap block reachable ONLY from live data_stack block must survive GC! */
  void *heap_only_from_ds =
      stag_gc_alloc(stag_header_bytes(16ULL, STAG_COLOR_UNMARKED));
  memcpy(heap_only_from_ds, "kept-by-region!!", 16U);
  ((void **)outer_blk)[1] = heap_only_from_ds;

  stag_gc_collect();
  CHECK(stag_heap_block_start(heap_only_from_ds) == heap_only_from_ds);
  CHECK(memcmp(heap_only_from_ds, "kept-by-region!!", 16U) == 0);

  /* Nested region spanning multiple 64 KiB segments + oversized >64 KiB block */
  stag_region_mark_t inner = stag_region_enter();
  for (int i = 0; i < 120; i++) {
    void *b = stag_region_alloc(stag_header_bytes(1024ULL, STAG_COLOR_UNMARKED));
    CHECK(stag_data_stack_live_contains(b));
  }
  void *oversized =
      stag_region_alloc(stag_header_bytes(90000ULL, STAG_COLOR_UNMARKED));
  CHECK(stag_data_stack_contains(oversized));
  CHECK(stag_data_stack_live_contains(oversized));
  check_invariants_ok("multi-segment data stack");

  /* exclave_ simulation: slots hold heap, outer live, inner (soon dead), niche */
  void **slots = stag_shadow_push(4U);
  slots[0] = heap_only_from_ds;
  slots[1] = outer_blk;
  slots[2] = oversized;
  slots[3] = (void *)(uintptr_t)42U;

  stag_region_exit(inner);
  CHECK(stag_data_stack_contains(oversized));
  CHECK(!stag_data_stack_live_contains(oversized));
  CHECK(stag_data_stack_live_contains(outer_blk));

  stag_clear_dead_region_ptrs(slots, 4U);
  CHECK(slots[0] == heap_only_from_ds);
  CHECK(slots[1] == outer_blk);
  CHECK(slots[2] == NULL);
  CHECK(slots[3] == (void *)(uintptr_t)42U);
  check_invariants_ok("after inner region exit + clear");

  stag_shadow_pop(4U);
  stag_region_exit(outer);
  CHECK(!stag_data_stack_live_contains(outer_blk));

  /* Now heap_only_from_ds has no roots -> reclaimed by GC. */
  stag_gc_collect();
  CHECK(stag_heap_block_start(heap_only_from_ds) == NULL);

  check_invariants_ok("data_stack test end");
  stag_rt_shutdown();
  printf("data stack: ok\n");
}

/* =========================================================================
 * 5. Shadow Stack Growth & Pointer Stability
 * ========================================================================= */

static void test_shadow_stack(void) {
  stag_rt_init(0, NULL);
  CHECK(stag_shadow_depth() == 0U);

  /* Zero-slot frame */
  (void)stag_shadow_push(0U);
  CHECK(stag_shadow_depth() == 1U);
  stag_shadow_pop(0U);
  CHECK(stag_shadow_depth() == 0U);

  /* Push enough frames to cross multiple 64 KiB segments, verify earliest
   * frame's returned slot pointer remains valid and rooted across GC. */
  void **first_frame = stag_shadow_push(2U);
  first_frame[0] = stag_string_alloc("first-frame-root", 16U);
  first_frame[1] = stag_string_alloc("second-slot-root", 16U);

  enum { N_FRAMES = 400 };
  for (int i = 0; i < N_FRAMES; i++) {
    void **f = stag_shadow_push(64U);
    CHECK(f[0] == NULL && f[63] == NULL);
    f[0] = stag_string_of_int(i);
  }
  CHECK(stag_shadow_depth() == (size_t)(N_FRAMES + 1));

  stag_gc_collect();
  check_invariants_ok("deep shadow stack GC");

  /* Verify first_frame pointer never moved and still holds intact strings! */
  CHECK(stag_string_len(first_frame[0]) == 16U);
  CHECK(memcmp(stag_string_data(first_frame[0]), "first-frame-root", 16U) == 0);
  CHECK(memcmp(stag_string_data(first_frame[1]), "second-slot-root", 16U) == 0);

  for (int i = 0; i < N_FRAMES; i++) {
    stag_shadow_pop(64U);
  }
  CHECK(stag_shadow_depth() == 1U);
  stag_shadow_pop(2U);
  CHECK(stag_shadow_depth() == 0U);

  check_invariants_ok("shadow stack end");
  stag_rt_shutdown();
  printf("shadow stack: ok\n");
}

/* =========================================================================
 * 6. Exception Handling & Unwinding
 * ========================================================================= */

static void test_exceptions(void) {
  stag_rt_init(0, NULL);
  stag_gc_set_config(1U, 16U);

  /* Normal path without raising */
  stag_exn_frame_t f_ok;
  stag_exn_push(&f_ok);
  if (_setjmp(f_ok.env) == 0) {
    stag_exn_pop(&f_ok);
  } else {
    CHECK(0 && "should not reach catch");
  }

  /* Unwinding nested shadow frames + nested data stack regions + re-raising */
  volatile int caught_inner = 0;
  volatile int caught_outer = 0;
  volatile int64_t caught_id = -1;

  stag_exn_frame_t outer_exn;
  stag_exn_push(&outer_exn);
  if (_setjmp(outer_exn.env) == 0) {
    (void)stag_shadow_push(3U);
    stag_region_mark_t outer_r = stag_region_enter();
    (void)stag_region_alloc(stag_header_bytes(128ULL, STAG_COLOR_UNMARKED));

    stag_exn_frame_t inner_exn;
    stag_exn_push(&inner_exn);
    if (_setjmp(inner_exn.env) == 0) {
      (void)stag_shadow_push(5U);
      (void)stag_region_enter();
      (void)stag_region_alloc(stag_header_bytes(256ULL, STAG_COLOR_UNMARKED));
      stag_raise(stag_alloc_exn_string(STAG_EXN_FAILURE, "inner boom"));
    } else {
      caught_inner = 1;
      void *exn = stag_take_pending_exn();
      CHECK(stag_exn_id(exn) == STAG_EXN_FAILURE);
      CHECK(stag_shadow_depth() == 1U); /* outer shadow frame still intact */
      void *msg = stag_exn_payload_ptr(exn, 0U);
      CHECK(stag_string_len(msg) == 10U &&
            memcmp(stag_string_data(msg), "inner boom", 10U) == 0);
      /* Re-raise to outer handler! */
      stag_raise(exn);
    }
    stag_region_exit(outer_r);
    stag_shadow_pop(3U);
    stag_exn_pop(&outer_exn);
  } else {
    caught_outer = 1;
    /* Trigger GC while pending_exn is still in the runtime slot! */
    stag_gc_collect();
    void *exn = stag_take_pending_exn();
    caught_id = stag_exn_id(exn);
    void *msg = stag_exn_payload_ptr(exn, 0U);
    CHECK(memcmp(stag_string_data(msg), "inner boom", 10U) == 0);
  }

  CHECK(caught_inner == 1);
  CHECK(caught_outer == 1);
  CHECK(caught_id == STAG_EXN_FAILURE);
  CHECK(stag_shadow_depth() == 0U);
  check_invariants_ok("after exception unwind");

  /* Unwind across multi-segment data stack & shadow stack while outer shadow
   * frame holds a pointer into the unwound inner region: stag_raise must clear
   * the dangling region pointer so invariants hold immediately in catch. */
  void **outer_roots = stag_shadow_push(2U);
  outer_roots[0] = NULL;
  outer_roots[1] = stag_string_alloc("survivor", 8U);
  volatile int caught_multi = 0;

  stag_exn_frame_t multi_exn;
  stag_exn_push(&multi_exn);
  if (_setjmp(multi_exn.env) == 0) {
    (void)stag_region_enter();
    for (int i = 0; i < 80; i++) {
      (void)stag_region_alloc(stag_header_bytes(1024ULL, STAG_COLOR_UNMARKED));
    }
    void *dead_local =
        stag_region_alloc(stag_header_bytes(256ULL, STAG_COLOR_UNMARKED));
    outer_roots[0] = dead_local;
    for (int i = 0; i < 300; i++) {
      (void)stag_shadow_push(64U);
    }
    stag_raise(stag_alloc_exn_string(STAG_EXN_FAILURE, "deep unwind"));
  } else {
    caught_multi = 1;
    CHECK(stag_shadow_depth() == 1U);
    CHECK(outer_roots[0] == NULL);
    CHECK(outer_roots[1] != NULL &&
          memcmp(stag_string_data(outer_roots[1]), "survivor", 8U) == 0);
    check_invariants_ok("immediately after deep unwind");
    void *exn = stag_take_pending_exn();
    CHECK(stag_exn_id(exn) == STAG_EXN_FAILURE);
  }
  CHECK(caught_multi == 1);
  stag_shadow_pop(2U);
  check_invariants_ok("after deep unwind cleanup");

  stag_rt_shutdown();
  printf("exceptions: ok\n");
}

/* =========================================================================
 * 7. Primitives (Ints, Strings, Chars, Files, Env, Argv)
 * ========================================================================= */

static int64_t catch_exn_id(void (*fn)(void *), void *arg, char *msg_buf, size_t msg_cap) {
  stag_exn_frame_t frame;
  stag_exn_push(&frame);
  if (_setjmp(frame.env) == 0) {
    fn(arg);
    stag_exn_pop(&frame);
    return -1;
  } else {
    void *exn = stag_take_pending_exn();
    int64_t id = stag_exn_id(exn);
    if (msg_buf != NULL && msg_cap > 0) {
      uint64_t h = stag_header_load(exn);
      if (stag_header_size_words(h) == 2ULL && stag_header_scalar_words(h) == 1ULL) {
        void *s = stag_exn_payload_ptr(exn, 0U);
        size_t len = stag_string_len(s);
        if (len >= msg_cap) {
          len = msg_cap - 1U;
        }
        memcpy(msg_buf, stag_string_data(s), len);
        msg_buf[len] = '\0';
      } else {
        msg_buf[0] = '\0';
      }
    }
    return id;
  }
}

static void do_div_zero(void *arg) { (void)arg; (void)stag_int_div(10, 0); }
static void do_rem_zero(void *arg) { (void)arg; (void)stag_int_rem(10, 0); }
static void do_bad_sub(void *arg) { (void)stag_string_sub(arg, 2, 2); }
static void do_overflow_sub(void *arg) { (void)stag_string_sub(arg, INT64_MAX, 1); }
static void do_bad_get(void *arg) { (void)stag_string_get(arg, 3); }
static void do_bad_char(void *arg) { (void)arg; (void)stag_char_of_code(256); }
static void do_bad_int_str(void *arg) { (void)stag_int_of_string(arg); }
static void do_read_missing(void *arg) { (void)stag_read_file(arg); }
static void do_write_bad(void *arg) {
  void *empty = stag_empty_bytes();
  stag_write_file(arg, empty);
}

static int cmp_cstr(const void *a, const void *b) {
  const char *const *sa = (const char *const *)a;
  const char *const *sb = (const char *const *)b;
  return strcmp(*sa, *sb);
}

static void test_primitives(void) {
  char arg0[] = "prog";
  char arg1[] = "alpha";
  char arg2[] = "beta gamma";
  char arg3[] = "";
  char *fake_argv[] = {arg0, arg1, arg2, arg3};
  stag_rt_init(4, fake_argv);
  stag_gc_set_config(1U, 32U);

  /* Integer division / remainder / compare */
  CHECK(stag_int_div(7, 2) == 3);
  CHECK(stag_int_div(-7, 2) == -3);
  CHECK(stag_int_rem(-7, 2) == -1);
  CHECK(stag_int_div(INT64_MIN, -1) == INT64_MIN);
  CHECK(stag_int_rem(INT64_MIN, -1) == 0);
  CHECK(stag_int_compare(INT64_MIN, INT64_MAX) == -1);
  CHECK(stag_int_compare(INT64_MAX, INT64_MIN) == 1);
  CHECK(stag_int_compare(42, 42) == 0);
  CHECK(catch_exn_id(do_div_zero, NULL, NULL, 0) == STAG_EXN_DIVISION_BY_ZERO);
  CHECK(catch_exn_id(do_rem_zero, NULL, NULL, 0) == STAG_EXN_DIVISION_BY_ZERO);

  /* Strings */
  void **roots = stag_shadow_push(4U);
  roots[0] = stag_string_alloc("hello", 5U);
  roots[1] = stag_string_alloc(" world", 6U);
  roots[2] = stag_string_append(roots[0], roots[1]);
  CHECK(stag_string_len(roots[2]) == 11U);
  CHECK(memcmp(stag_string_data(roots[2]), "hello world", 11U) == 0);

  /* Embedded NUL bytes in strings */
  void *bin = stag_string_alloc("a\0b\xff", 4U);
  roots[3] = bin;
  CHECK(stag_string_len(roots[3]) == 4U);
  CHECK(stag_string_get(roots[3], 1) == 0U);
  CHECK(stag_string_get(roots[3], 3) == 255U);

  /* Substring */
  void *sub = stag_string_sub(roots[0], 1, 3);
  CHECK(stag_string_len(sub) == 3U && memcmp(stag_string_data(sub), "ell", 3U) == 0);
  CHECK(stag_string_sub(roots[0], 5, 0) == stag_empty_bytes());

  char msg[256];
  void *abc = stag_string_alloc("abc", 3U);
  roots[3] = abc;
  CHECK(catch_exn_id(do_bad_sub, roots[3], msg, sizeof(msg)) == STAG_EXN_INVALID_ARGUMENT);
  CHECK(strcmp(msg, "String.sub: invalid substring (position 2, length 2) of a string of length 3") == 0);
  CHECK(catch_exn_id(do_overflow_sub, roots[3], msg, sizeof(msg)) == STAG_EXN_INVALID_ARGUMENT);
  CHECK(catch_exn_id(do_bad_get, roots[3], msg, sizeof(msg)) == STAG_EXN_INVALID_ARGUMENT);
  CHECK(strcmp(msg, "String.get: index 3 out of bounds of a string of length 3") == 0);

  /* String equal & compare (unsigned byte order!) */
  void *hi = stag_string_alloc("\x80", 1U);
  roots[0] = hi;
  void *lo = stag_string_alloc("\x7f", 1U);
  roots[1] = lo;
  CHECK(stag_string_compare(roots[0], roots[1]) == 1);
  CHECK(stag_string_compare(roots[1], roots[0]) == -1);
  CHECK(sizeof(stag_string_equal(roots[0], roots[0])) == 1U);
  CHECK(stag_string_equal(roots[0], roots[0]) == 1U);
  CHECK(stag_string_equal(roots[0], roots[1]) == 0U);

  /* Conversions (with GC-safe rooting of both operands) */
  CHECK(stag_int_of_string(stag_string_of_int(0)) == 0);
  CHECK(stag_int_of_string(stag_string_of_int(INT64_MAX)) == INT64_MAX);
  CHECK(stag_int_of_string(stag_string_of_int(INT64_MIN)) == INT64_MIN);
  CHECK(stag_int_of_string(stag_string_alloc("-0", 2U)) == 0);
  CHECK(stag_int_of_string(stag_string_alloc("007", 3U)) == 7);
  CHECK(stag_int_of_string(stag_string_alloc("-007", 4U)) == -7);

  roots[0] = stag_string_of_bool(1);
  roots[1] = stag_string_alloc("true", 4U);
  CHECK(stag_string_equal(roots[0], roots[1]) == 1U);
  roots[0] = stag_string_of_bool(0);
  roots[1] = stag_string_alloc("false", 5U);
  CHECK(stag_string_equal(roots[0], roots[1]) == 1U);
  roots[0] = stag_string_of_char((uint8_t)'Z');
  roots[1] = stag_string_alloc("Z", 1U);
  CHECK(stag_string_equal(roots[0], roots[1]) == 1U);
  CHECK(stag_char_of_code(0) == 0U && stag_char_of_code(255) == 255U);
  CHECK(catch_exn_id(do_bad_char, NULL, msg, sizeof(msg)) == STAG_EXN_INVALID_ARGUMENT);
  CHECK(strcmp(msg, "Char.of_code: invalid character code 256") == 0);

  const char *bad_ints[] = {
      "", "-", "+1", " 1", "0x12", "12a",
      "9223372036854775808", "-9223372036854775809",
  };
  for (size_t i = 0; i < sizeof(bad_ints) / sizeof(bad_ints[0]); i++) {
    roots[0] = stag_string_alloc(bad_ints[i], strlen(bad_ints[i]));
    CHECK(catch_exn_id(do_bad_int_str, roots[0], msg, sizeof(msg)) == STAG_EXN_FAILURE);
  }
  /* Verify OCaml %S escaping including \b and embedded NUL in int_of_string error */
  roots[0] = stag_string_alloc("a\b\0z", 4U);
  CHECK(catch_exn_id(do_bad_int_str, roots[0], msg, sizeof(msg)) == STAG_EXN_FAILURE);
  CHECK(strcmp(msg, "Int.of_string_exn: invalid integer \"a\\b\\000z\"") == 0);

  /* Force GC on EVERY single allocation mid-primitive! */
  stag_gc_set_config(0U, 0U);
  uint64_t gc_before = stag_gc_stats().collections;
  roots[0] = stag_string_alloc("prefix-", 7U);
  roots[1] = stag_string_alloc("suffix", 6U);
  roots[2] = stag_string_append(roots[0], roots[1]);
  CHECK(stag_string_len(roots[2]) == 13U &&
        memcmp(stag_string_data(roots[2]), "prefix-suffix", 13U) == 0);
  roots[3] = stag_string_sub(roots[2], 3, 6);
  CHECK(stag_string_len(roots[3]) == 6U &&
        memcmp(stag_string_data(roots[3]), "fix-su", 6U) == 0);
  roots[0] = stag_argv();
  roots[1] = stag_string_alloc(",", 1U);
  roots[2] = stag_string_concat(roots[1], roots[0]);
  CHECK(stag_string_len(roots[2]) == 17U &&
        memcmp(stag_string_data(roots[2]), "alpha,beta gamma,", 17U) == 0);
  roots[3] = stag_alloc_exn_string(STAG_EXN_FAILURE, "gc-mid-alloc");
  CHECK(stag_exn_id(roots[3]) == STAG_EXN_FAILURE);
  void *exn_msg = stag_exn_payload_ptr(roots[3], 0U);
  CHECK(stag_string_len(exn_msg) == 12U &&
        memcmp(stag_string_data(exn_msg), "gc-mid-alloc", 12U) == 0);
  CHECK(stag_gc_stats().collections > gc_before + 8ULL);
  check_invariants_ok("GC every alloc mid-primitive");
  stag_gc_set_config(1U, 32U);

  /* Argv + String.concat */
  roots[0] = stag_argv();
  roots[1] = stag_string_alloc("|", 1U);
  roots[2] = stag_string_concat(roots[1], roots[0]);
  CHECK(stag_string_len(roots[2]) == 17U &&
        memcmp(stag_string_data(roots[2]), "alpha|beta gamma|", 17U) == 0);
  CHECK(stag_string_concat(roots[1], NULL) == stag_empty_bytes());

  /* Files & POSIX ops (portable temp dir in CWD; idempotent cleanup first) */
  (void)unlink("rt_test_tmp/a.bin");
  (void)unlink("rt_test_tmp/b.bin");
  (void)unlink("rt_test_tmp/c.txt");
  (void)rmdir("rt_test_tmp");

  roots[0] = stag_string_alloc("rt_test_tmp", 11U);
  stag_mkdir(roots[0], 0755);
  CHECK(stag_file_exists(roots[0]) == 1U);

  roots[1] = stag_string_alloc("rt_test_tmp/a.bin", 17U);
  roots[2] = stag_string_alloc("hi\0there\n", 9U);
  stag_write_file(roots[1], roots[2]);
  CHECK(stag_file_exists(roots[1]) == 1U);

  roots[3] = stag_read_file(roots[1]);
  CHECK(stag_string_equal(roots[3], roots[2]) == 1U);

  void *renamed = stag_string_alloc("rt_test_tmp/b.bin", 17U);
  roots[2] = renamed;
  stag_rename_file(roots[1], roots[2]);
  CHECK(stag_file_exists(roots[1]) == 0U);
  CHECK(stag_file_exists(roots[2]) == 1U);

  /* Write a second file and verify readdir (sorted for portability) */
  roots[3] = stag_string_alloc("rt_test_tmp/c.txt", 17U);
  stag_write_file(roots[3], stag_empty_bytes());
  void *entries = stag_readdir(roots[0]);
  char *names[8];
  size_t n_names = 0;
  for (void *cur = entries; !stag_is_non_pointer(cur); cur = ((void **)cur)[1]) {
    void *s = ((void **)cur)[0];
    size_t l = stag_string_len(s);
    char *c = (char *)malloc(l + 1U);
    CHECK(c != NULL);
    memcpy(c, stag_string_data(s), l);
    c[l] = '\0';
    CHECK(n_names < 8U);
    names[n_names++] = c;
  }
  qsort(names, n_names, sizeof(char *), cmp_cstr);
  CHECK(n_names == 2U);
  CHECK(strcmp(names[0], "b.bin") == 0);
  CHECK(strcmp(names[1], "c.txt") == 0);
  free(names[0]);
  free(names[1]);

  stag_remove_file(roots[2]);
  stag_remove_file(roots[3]);
  CHECK(rmdir("rt_test_tmp") == 0);

  /* Missing file / invalid dir raise Sys_error */
  roots[0] = stag_string_alloc("rt_does_not_exist.txt", 21U);
  CHECK(catch_exn_id(do_read_missing, roots[0], msg, sizeof(msg)) == STAG_EXN_SYS_ERROR);
  roots[0] = stag_string_alloc("rt_no_such_dir/file.txt", 23U);
  CHECK(catch_exn_id(do_write_bad, roots[0], msg, sizeof(msg)) == STAG_EXN_SYS_ERROR);

  /* getenv */
  roots[0] = stag_string_alloc("STAG_RT_TEST_ENV_MISSING_XYZ", 28U);
  CHECK(stag_getenv(roots[0]) == NULL);
  roots[0] = stag_string_alloc("PATH", 4U);
  CHECK(stag_getenv(roots[0]) != NULL);

  stag_shadow_pop(4U);
  check_invariants_ok("primitives test end");
  stag_rt_shutdown();
  printf("primitives: ok\n");
}

/* =========================================================================
 * 8. Multi-Instance Isolation (simultaneous stag_rt_t instances)
 * ========================================================================= */

static void check_rt_invariants_ok(stag_rt_t *rt, const char *where) {
  const char *err = stag_rt_gc_check_invariants(rt);
  if (err != NULL) {
    fprintf(stderr, "INVARIANT VIOLATION (%s): %s\n", where, err);
    exit(1);
  }
}

static void test_multi_instance(void) {
  /* Shutdown is idempotent and destroy(NULL) is a safe no-op. */
  stag_rt_shutdown();
  stag_rt_shutdown();
  stag_rt_destroy(NULL);

  stag_rt_t *rt1 = stag_rt_create();
  stag_rt_t *rt2 = stag_rt_create();
  CHECK(rt1 != NULL && rt2 != NULL && rt1 != rt2);
  CHECK(stag_rt_default() == NULL);

  stag_rt_set_gc_config(rt1, 100U, 1024U);
  stag_rt_set_gc_config(rt2, 10U, 16U);

  void **r1 = stag_rt_shadow_push(rt1, 2U);
  void **r2 = stag_rt_shadow_push(rt2, 2U);

  void *a1 = stag_rt_gc_alloc(rt1, stag_header_scanned(4U, 2U, STAG_COLOR_UNMARKED));
  void *a2 = stag_rt_string_alloc(rt1, "rt1-string", 10U);
  r1[0] = a1;
  ((void **)a1)[2] = a2;

  void *b1 = stag_rt_gc_alloc(rt2, stag_header_scanned(3U, 1U, STAG_COLOR_UNMARKED));
  void *b2 = stag_rt_string_alloc(rt2, "rt2-string", 10U);
  r2[0] = b1;
  r2[1] = b2;

  /* Ownership and liveness are strictly isolated between instances. */
  CHECK(stag_rt_heap_owns(rt1, a1));
  CHECK(!stag_rt_heap_owns(rt2, a1));
  CHECK(stag_rt_heap_owns(rt2, b1));
  CHECK(!stag_rt_heap_owns(rt1, b1));
  CHECK(stag_rt_heap_is_live(rt1, a1));
  CHECK(!stag_rt_heap_is_live(rt1, (char *)a1 + 8));
  CHECK(!stag_rt_heap_is_live(rt2, a1));
  CHECK(stag_rt_heap_live_blocks(rt1) == 2ULL);
  CHECK(stag_rt_heap_live_words(rt1) == 6ULL); /* 4 + ceil(10/8)=2 */
  CHECK(stag_rt_heap_live_blocks(rt2) == 2ULL);
  CHECK(stag_rt_heap_live_words(rt2) == 5ULL); /* 3 + 2 */

  /* Independent data stack regions. */
  stag_region_mark_t m1 = stag_rt_region_enter(rt1);
  stag_region_mark_t m2 = stag_rt_region_enter(rt2);
  void *ds1 = stag_rt_region_alloc(rt1, stag_header_bytes(64ULL, STAG_COLOR_UNMARKED));
  void *ds2 = stag_rt_region_alloc(rt2, stag_header_bytes(64ULL, STAG_COLOR_UNMARKED));
  CHECK(stag_rt_data_stack_depth(rt1) == 1U);
  CHECK(stag_rt_data_stack_depth(rt2) == 1U);
  CHECK(stag_rt_data_stack_live_contains(rt1, ds1));
  CHECK(!stag_rt_data_stack_contains(rt2, ds1));
  CHECK(stag_rt_data_stack_live_contains(rt2, ds2));
  CHECK(!stag_rt_data_stack_contains(rt1, ds2));

  /* Collect rt2 with all roots dropped; rt1 must remain completely untouched. */
  r2[0] = NULL;
  r2[1] = NULL;
  stag_rt_gc_collect(rt2);
  CHECK(stag_rt_gc_stats(rt2).collections == 1ULL);
  CHECK(stag_rt_gc_stats(rt2).freed_blocks == 2ULL);
  CHECK(stag_rt_heap_live_blocks(rt2) == 0ULL);
  CHECK(stag_rt_heap_live_words(rt2) == 0ULL);
  CHECK(!stag_rt_heap_is_live(rt2, b1));

  CHECK(stag_rt_gc_stats(rt1).collections == 0ULL);
  CHECK(stag_rt_heap_live_blocks(rt1) == 2ULL);
  CHECK(stag_rt_heap_is_live(rt1, a1));
  CHECK(stag_rt_heap_is_live(rt1, a2));
  check_rt_invariants_ok(rt1, "multi-instance rt1");
  check_rt_invariants_ok(rt2, "multi-instance rt2");

  stag_rt_region_exit(rt2, m2);
  stag_rt_shadow_pop(rt2, 2U);
  stag_rt_destroy(rt2);

  /* rt1 continues working after rt2 is destroyed. */
  stag_rt_gc_collect(rt1);
  CHECK(stag_rt_gc_stats(rt1).marked_blocks == 2ULL);
  CHECK(stag_rt_heap_live_blocks(rt1) == 2ULL);
  CHECK(memcmp(stag_string_data(a2), "rt1-string", 10U) == 0);
  stag_rt_region_exit(rt1, m1);
  CHECK(stag_rt_data_stack_depth(rt1) == 0U);
  stag_rt_shadow_pop(rt1, 2U);
  check_rt_invariants_ok(rt1, "multi-instance rt1 end");
  stag_rt_destroy(rt1);

  printf("multi-instance: ok\n");
}

/* =========================================================================
 * 9. Handle Blocks (STAG_KIND_HANDLE) & Finalizer Lifecycle
 * ========================================================================= */

typedef struct {
  uint64_t ids[16];
  void *blocks[16];
  size_t count;
} handle_log_t;

static void record_handle_finalizer(void *block, void *userdata) {
  handle_log_t *log = (handle_log_t *)userdata;
  uint64_t h = stag_header_load(block);
  CHECK(stag_header_kind(h) == STAG_KIND_HANDLE);
  uint64_t id = 0;
  memcpy(&id, block, sizeof(id));
  CHECK(log->count < 16U);
  log->ids[log->count] = id;
  log->blocks[log->count] = block;
  log->count++;
}

static bool handle_log_contains(const handle_log_t *log, uint64_t id, const void *block) {
  for (size_t i = 0; i < log->count; i++) {
    if (log->ids[i] == id && log->blocks[i] == block) {
      return true;
    }
  }
  return false;
}

static void test_handles(void) {
  stag_rt_t *rt = stag_rt_create();
  handle_log_t log;
  memset(&log, 0, sizeof(log));
  stag_rt_set_handle_finalizer(rt, record_handle_finalizer, &log);

  void **roots = stag_rt_shadow_push(rt, 5U);

  /* Heap objects referenced solely through handle h1's traced ref slots. */
  void *ref_str = stag_rt_string_alloc(rt, "owned-by-handle", 15U);
  roots[3] = ref_str;
  void *ref_struct =
      stag_rt_gc_alloc(rt, stag_header_scanned(4U, 4U, STAG_COLOR_UNMARKED));
  ((uint64_t *)ref_struct)[0] = 0xDEADBEEFULL;
  ((uint64_t *)ref_struct)[2] = 0xCAFEBABEULL;
  roots[4] = ref_struct;

  /* Small handle with 2 refs (word 0 = id, words 1..2 = refs). */
  void *h1 = stag_rt_gc_alloc(rt, stag_header_handle(2U));
  ((uint64_t *)h1)[0] = 101ULL;
  ((void **)h1)[1] = roots[3];
  ((void **)h1)[2] = (char *)roots[4] + 16; /* interior ptr into ref_struct */
  roots[0] = h1;
  roots[3] = NULL;
  roots[4] = NULL;

  /* Small handle with 0 refs. */
  void *h2 = stag_rt_gc_alloc(rt, stag_header_handle(0U));
  ((uint64_t *)h2)[0] = 102ULL;
  roots[1] = h2;

  /* Large handle (> 1024 words) with 1200 refs to test large-block sweep. */
  void *h_large = stag_rt_gc_alloc(rt, stag_header_handle(1200U));
  ((uint64_t *)h_large)[0] = 103ULL;
  ((void **)h_large)[1200] = ref_str;
  roots[2] = h_large;

  /* While rooted, all handles and their referenced objects survive GC. */
  stag_rt_gc_collect(rt);
  CHECK(log.count == 0U);
  CHECK(stag_rt_heap_is_live(rt, h1));
  CHECK(stag_rt_heap_is_live(rt, h2));
  CHECK(stag_rt_heap_is_live(rt, h_large));
  CHECK(stag_rt_heap_is_live(rt, ref_str));
  CHECK(stag_rt_heap_is_live(rt, ref_struct));
  check_rt_invariants_ok(rt, "handles all rooted");

  /* Unroot h2 and h_large; keep h1 alive via an interior pointer. */
  roots[0] = (char *)h1 + 8;
  roots[1] = NULL;
  roots[2] = NULL;
  stag_rt_gc_collect(rt);
  CHECK(log.count == 2U);
  CHECK(handle_log_contains(&log, 102ULL, h2));
  CHECK(handle_log_contains(&log, 103ULL, h_large));
  CHECK(!handle_log_contains(&log, 101ULL, h1));
  CHECK(stag_rt_heap_is_live(rt, h1));
  CHECK(!stag_rt_heap_is_live(rt, h2));
  CHECK(!stag_rt_heap_is_live(rt, h_large));
  CHECK(stag_rt_heap_is_live(rt, ref_str));
  CHECK(stag_rt_heap_is_live(rt, ref_struct));
  CHECK(memcmp(stag_string_data(ref_str), "owned-by-handle", 15U) == 0);
  CHECK(((uint64_t *)ref_struct)[2] == 0xCAFEBABEULL);
  check_rt_invariants_ok(rt, "after sweeping h2 and h_large");

  /* Live handle h1 must be finalized during stag_rt_destroy! */
  stag_rt_shadow_pop(rt, 5U);
  stag_rt_destroy(rt);
  CHECK(log.count == 3U);
  CHECK(handle_log_contains(&log, 101ULL, h1));

  printf("handles: ok\n");
}

/* =========================================================================
 * 10. Static / Immortal Data
 * ========================================================================= */

static void test_static_data(void) {
  stag_rt_t *rt = stag_rt_create();

  /* Zero-size static blocks return shared empty immortal atoms. */
  CHECK(stag_rt_static_alloc(rt, stag_header_scanned(0U, 0U, STAG_COLOR_UNMARKED)) ==
        stag_empty_block());
  CHECK(stag_rt_static_alloc(rt, stag_header_bytes(0ULL, STAG_COLOR_UNMARKED)) ==
        stag_empty_bytes());
  CHECK(!stag_rt_static_owns(rt, stag_empty_block()));

  /* Bytes static block (small + oversized > 64 KiB) with forced Immortal color. */
  void *s_str = stag_rt_static_alloc(rt, stag_header_bytes(11ULL, STAG_COLOR_UNMARKED));
  memcpy(s_str, "static-text", 11U);
  CHECK(stag_header_color(stag_header_load(s_str)) == STAG_COLOR_IMMORTAL);
  CHECK(stag_rt_static_owns(rt, s_str));
  CHECK(stag_rt_static_owns(rt, (char *)s_str - 8));
  CHECK(!stag_rt_heap_owns(rt, s_str));

  void *s_big = stag_rt_static_alloc(rt, stag_header_bytes(90000ULL, STAG_COLOR_UNMARKED));
  CHECK(stag_header_color(stag_header_load(s_big)) == STAG_COLOR_IMMORTAL);
  CHECK(stag_rt_static_owns(rt, s_big));
  CHECK(stag_rt_static_owns(rt, (char *)s_big + 89999));

  /* Scanned static block pointing to other static data & niche value. */
  void *s_rec = stag_rt_static_alloc(rt, stag_header_scanned(3U, 1U, STAG_COLOR_UNMARKED));
  CHECK(stag_header_color(stag_header_load(s_rec)) == STAG_COLOR_IMMORTAL);
  ((uint64_t *)s_rec)[0] = 42ULL;
  ((void **)s_rec)[1] = s_str;
  ((void **)s_rec)[2] = (void *)(uintptr_t)7U;

  /* Bytes static block as mutable global storage (matching Static_data.Global). */
  void *s_global = stag_rt_static_alloc(rt, stag_header_bytes(16ULL, STAG_COLOR_IMMORTAL));
  void **global_slot = (void **)(void *)((char *)s_global + 8);
  stag_rt_register_global_roots(rt, global_slot, 1U);

  void *heap_via_global = stag_rt_string_alloc(rt, "global-val", 10U);
  *global_slot = heap_via_global;
  CHECK(!stag_rt_static_owns(rt, heap_via_global));

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, heap_via_global));
  CHECK(memcmp(stag_string_data(s_str), "static-text", 11U) == 0);
  check_rt_invariants_ok(rt, "valid static data + global");

  /* Scanned static blocks are NOT traced by GC and check_invariants forbids
   * them from pointing into the heap or data stack. */
  void *unrooted_heap = stag_rt_string_alloc(rt, "not-traced", 10U);
  ((void **)s_rec)[1] = unrooted_heap;
  const char *err = stag_rt_gc_check_invariants(rt);
  CHECK(err != NULL && strstr(err, "points into the heap") != NULL);

  stag_rt_gc_collect(rt);
  CHECK(!stag_rt_heap_is_live(rt, unrooted_heap));
  ((void **)s_rec)[1] = s_str;
  check_rt_invariants_ok(rt, "restored static->static");

  stag_region_mark_t rm = stag_rt_region_enter(rt);
  void *ds_blk = stag_rt_region_alloc(rt, stag_header_bytes(16ULL, STAG_COLOR_UNMARKED));
  ((void **)s_rec)[1] = ds_blk;
  err = stag_rt_gc_check_invariants(rt);
  CHECK(err != NULL && strstr(err, "data stack") != NULL);
  ((void **)s_rec)[1] = s_str;
  stag_rt_region_exit(rt, rm);
  check_rt_invariants_ok(rt, "static data end");

  /* Externally registered static blocks (e.g. LLVM-emitted static globals). */
  uint64_t reg_a[3] = {0, 0, 0};
  reg_a[0] = stag_header_bytes(11ULL, STAG_COLOR_IMMORTAL);
  memcpy(&reg_a[1], "reg-block-a", 11U);
  const void *reg_a_ptr = &reg_a[1];

  uint64_t reg_empty[2] = {0, 0};
  reg_empty[0] = stag_header_bytes(0ULL, STAG_COLOR_IMMORTAL);
  const void *reg_empty_ptr = &reg_empty[1];

  uint64_t reg_b[2] = {0, 0};
  reg_b[0] = stag_header_bytes(5ULL, STAG_COLOR_IMMORTAL);
  memcpy(&reg_b[1], "reg-b", 5U);
  const void *reg_b_ptr = &reg_b[1];

  CHECK(!stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(!stag_rt_static_owns(rt, reg_empty_ptr));
  CHECK(!stag_rt_static_owns(rt, reg_b_ptr));

  const void *table1[2] = {reg_a_ptr, reg_empty_ptr};
  stag_rt_register_static_blocks(rt, table1, 2U);
  CHECK(stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(stag_rt_static_owns(rt, (const char *)reg_a_ptr + 15));
  CHECK(!stag_rt_static_owns(rt, (const char *)reg_a_ptr + 16));
  CHECK(!stag_rt_static_owns(rt, (const char *)reg_a_ptr - 8));
  CHECK(stag_rt_static_owns(rt, reg_empty_ptr));
  CHECK(!stag_rt_static_owns(rt, (const char *)reg_empty_ptr + 1));
  CHECK(!stag_rt_static_owns(rt, reg_b_ptr));

  /* Re-registration replaces previous table. */
  const void *table2[1] = {reg_b_ptr};
  stag_rt_register_static_blocks(rt, table2, 1U);
  CHECK(!stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(!stag_rt_static_owns(rt, reg_empty_ptr));
  CHECK(stag_rt_static_owns(rt, reg_b_ptr));
  CHECK(stag_rt_static_owns(rt, (const char *)reg_b_ptr + 7));
  CHECK(!stag_rt_static_owns(rt, (const char *)reg_b_ptr + 8));

  /* NULL / 0 clears registered static blocks. */
  stag_rt_register_static_blocks(rt, NULL, 0U);
  CHECK(!stag_rt_static_owns(rt, reg_b_ptr));

  /* Re-register before stag_rt_destroy to exercise cleanup of copied table. */
  stag_rt_register_static_blocks(rt, table1, 2U);
  CHECK(stag_rt_static_owns(rt, reg_a_ptr));

  stag_rt_destroy(rt);
  printf("static data: ok\n");
}

/* =========================================================================
 * 11. Extra Root Visitor Callback (stag_rt_set_extra_roots)
 * ========================================================================= */

typedef struct {
  void *slots[8];
  size_t count;
} extra_root_table_t;

static void visit_extra_table(void *userdata,
                              stag_root_mark_fn mark,
                              void *gc_ctx) {
  extra_root_table_t *tbl = (extra_root_table_t *)userdata;
  for (size_t i = 0; i < tbl->count; i++) {
    mark(gc_ctx, tbl->slots[i]);
  }
}

static void test_extra_roots(void) {
  stag_rt_t *rt = stag_rt_create();
  extra_root_table_t tbl;
  memset(&tbl, 0, sizeof(tbl));
  stag_rt_set_extra_roots(rt, visit_extra_table, &tbl);

  void *leaf = stag_rt_string_alloc(rt, "via-extra-root", 14U);
  tbl.slots[0] = leaf;
  tbl.count = 1U;

  void *box = stag_rt_gc_alloc(rt, stag_header_scanned(4U, 2U, STAG_COLOR_UNMARKED));
  ((uint64_t *)box)[0] = 0x1234ULL;
  ((void **)box)[3] = leaf;

  void *direct = stag_rt_string_alloc(rt, "direct-extra", 12U);
  void *garbage = stag_rt_string_alloc(rt, "unreachable", 11U);

  /* Root box ONLY via an interior pointer (+24) in extra roots, plus direct & niche. */
  tbl.slots[0] = (char *)box + 24;
  tbl.slots[1] = direct;
  tbl.slots[2] = (void *)(uintptr_t)99U;
  tbl.slots[3] = NULL;
  tbl.count = 4U;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, box));
  CHECK(stag_rt_heap_is_live(rt, leaf));
  CHECK(stag_rt_heap_is_live(rt, direct));
  CHECK(!stag_rt_heap_is_live(rt, garbage));
  CHECK(memcmp(stag_string_data(leaf), "via-extra-root", 14U) == 0);
  check_rt_invariants_ok(rt, "extra roots valid");

  /* Extra roots must not point into the data stack. */
  stag_region_mark_t rm = stag_rt_region_enter(rt);
  void *ds_blk = stag_rt_region_alloc(rt, stag_header_bytes(16ULL, STAG_COLOR_UNMARKED));
  tbl.slots[3] = ds_blk;
  const char *err = stag_rt_gc_check_invariants(rt);
  CHECK(err != NULL && strstr(err, "data stack") != NULL);
  tbl.slots[3] = NULL;
  stag_rt_region_exit(rt, rm);
  check_rt_invariants_ok(rt, "extra roots after data stack restore");

  /* Clearing extra roots allows everything to be collected. */
  tbl.count = 0U;
  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_live_blocks(rt) == 0ULL);

  stag_rt_destroy(rt);
  printf("extra roots: ok\n");
}

/* =========================================================================
 * 12. Indexed Shadow Stack Access Across Growth
 * ========================================================================= */

static void test_shadow_indexed_access(void) {
  stag_rt_t *rt = stag_rt_create();
  CHECK(stag_rt_shadow_depth(rt) == 0U);
  CHECK(stag_rt_shadow_slot_count(rt) == 0U);

  size_t base0 = stag_rt_shadow_slot_count(rt);
  CHECK(base0 == 0U);
  void **f0 = stag_rt_shadow_push(rt, 3U);
  CHECK(stag_rt_shadow_slot_count(rt) == 3U);

  void *s0 = stag_rt_string_alloc(rt, "slot-zero", 9U);
  stag_rt_shadow_set(rt, base0 + 0U, s0);
  CHECK(f0[0] == s0);
  CHECK(stag_rt_shadow_get(rt, base0 + 0U) == s0);

  void *s1 = stag_rt_string_alloc(rt, "slot-one", 8U);
  f0[1] = s1;
  CHECK(stag_rt_shadow_get(rt, base0 + 1U) == s1);
  CHECK(stag_rt_shadow_get(rt, base0 + 2U) == NULL);

  /* Push enough frames to cross multiple 64 KiB segments and grow slot_index. */
  enum { N_DEEP = 400, FRAME_SLOTS = 64 };
  for (int i = 0; i < N_DEEP; i++) {
    size_t b = stag_rt_shadow_slot_count(rt);
    (void)stag_rt_shadow_push(rt, FRAME_SLOTS);
    char tmp[32];
    int len = snprintf(tmp, sizeof(tmp), "frame-%d", i);
    void *str = stag_rt_string_alloc(rt, tmp, (size_t)len);
    stag_rt_shadow_set(rt, b + (size_t)(i % FRAME_SLOTS), str);
  }
  CHECK(stag_rt_shadow_depth(rt) == (size_t)(N_DEEP + 1));
  CHECK(stag_rt_shadow_slot_count(rt) == 3U + (size_t)(N_DEEP * FRAME_SLOTS));

  stag_rt_gc_collect(rt);
  check_rt_invariants_ok(rt, "indexed shadow stack deep GC");

  /* Verify earliest frame and every deep frame via stag_rt_shadow_get. */
  CHECK(stag_rt_shadow_get(rt, base0 + 0U) == s0);
  CHECK(stag_rt_shadow_get(rt, base0 + 1U) == s1);
  CHECK(memcmp(stag_string_data(stag_rt_shadow_get(rt, base0 + 0U)), "slot-zero", 9U) == 0);
  for (int i = 0; i < N_DEEP; i++) {
    size_t b = 3U + ((size_t)i * FRAME_SLOTS);
    void *got = stag_rt_shadow_get(rt, b + (size_t)(i % FRAME_SLOTS));
    char expected[32];
    int elen = snprintf(expected, sizeof(expected), "frame-%d", i);
    CHECK(got != NULL);
    CHECK(stag_string_len(got) == (size_t)elen);
    CHECK(memcmp(stag_string_data(got), expected, (size_t)elen) == 0);
  }

  /* Update base0 + 2 via stag_rt_shadow_set while deep, then unwind all frames. */
  void *s2 = stag_rt_string_alloc(rt, "slot-two", 8U);
  stag_rt_shadow_set(rt, base0 + 2U, s2);
  for (int i = 0; i < N_DEEP; i++) {
    stag_rt_shadow_pop(rt, FRAME_SLOTS);
  }
  CHECK(stag_rt_shadow_depth(rt) == 1U);
  CHECK(stag_rt_shadow_slot_count(rt) == 3U);
  CHECK(stag_rt_shadow_get(rt, base0 + 2U) == s2);
  CHECK(f0[2] == s2);

  stag_rt_shadow_pop(rt, 3U);
  CHECK(stag_rt_shadow_depth(rt) == 0U);
  CHECK(stag_rt_shadow_slot_count(rt) == 0U);

  /* stag_rt_shadow_pop_frame pops frames of varying slot counts without n_slots. */
  void **pf0 = stag_rt_shadow_push(rt, 2U);
  pf0[0] = stag_rt_string_alloc(rt, "keep-pop-frame", 14U);
  (void)stag_rt_shadow_push(rt, 0U);
  void **pf2 = stag_rt_shadow_push(rt, 7U);
  pf2[6] = stag_rt_string_alloc(rt, "top-frame", 9U);
  CHECK(stag_rt_shadow_depth(rt) == 3U);
  CHECK(stag_rt_shadow_slot_count(rt) == 9U);
  stag_rt_shadow_pop_frame(rt);
  CHECK(stag_rt_shadow_depth(rt) == 2U);
  CHECK(stag_rt_shadow_slot_count(rt) == 2U);
  stag_rt_shadow_pop_frame(rt);
  CHECK(stag_rt_shadow_depth(rt) == 1U);
  CHECK(stag_rt_shadow_slot_count(rt) == 2U);
  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, pf0[0]));
  CHECK(memcmp(stag_string_data(pf0[0]), "keep-pop-frame", 14U) == 0);
  stag_rt_shadow_pop_frame(rt);
  CHECK(stag_rt_shadow_depth(rt) == 0U);
  CHECK(stag_rt_shadow_slot_count(rt) == 0U);

  check_rt_invariants_ok(rt, "indexed shadow stack end");

  stag_rt_destroy(rt);
  printf("shadow indexed access: ok\n");
}

/* =========================================================================
 * Main & Subcommand Modes (for Cram CLI/IO/Exit Tests)
 * ========================================================================= */

int main(int argc, char **argv) {
  if (argc >= 3 && strcmp(argv[1], "--mode") == 0) {
    const char *mode = argv[2];

    if (strcmp(mode, "argv") == 0) {
      /* Shift past --mode argv so argv[1..] are the user's test args. */
      stag_rt_init(argc - 2, argv + 2);
      void **roots = stag_shadow_push(2U);
      roots[0] = stag_argv();
      roots[1] = stag_string_alloc(",", 1U);
      void *joined = stag_string_concat(roots[1], roots[0]);
      stag_print_endline(joined);
      stag_shadow_pop(2U);
      stag_rt_shutdown();
      return 0;
    }

    stag_rt_init(argc, argv);

    if (strcmp(mode, "readline") == 0) {
      void **roots = stag_shadow_push(2U);
      roots[0] = stag_string_alloc("| ", 2U);
      for (;;) {
        void *line = stag_read_line();
        if (line == NULL) {
          break;
        }
        roots[1] = line;
        void *out = stag_string_append(roots[0], roots[1]);
        stag_print_endline(out);
      }
      stag_shadow_pop(2U);
      stag_rt_shutdown();
      return 0;
    }

    if (strcmp(mode, "readline-escaped") == 0) {
      for (;;) {
        void *line = stag_read_line();
        if (line == NULL) {
          break;
        }
        const char *data = stag_string_data(line);
        size_t len = stag_string_len(line);
        fputs("| ", stdout);
        for (size_t i = 0; i < len; i++) {
          unsigned char c = (unsigned char)data[i];
          switch (c) {
            case '\\': fputs("\\\\", stdout); break;
            case '\r': fputs("\\r", stdout); break;
            case '\n': fputs("\\n", stdout); break;
            case '\t': fputs("\\t", stdout); break;
            default:
              if (c >= 0x20U && c < 0x7FU) {
                fputc((int)c, stdout);
              } else {
                printf("\\x%02x", (unsigned)c);
              }
              break;
          }
        }
        fputc('\n', stdout);
      }
      stag_rt_shutdown();
      return 0;
    }

    if (strcmp(mode, "readall") == 0) {
      void **roots = stag_shadow_push(2U);
      roots[0] = stag_read_line();
      roots[1] = stag_read_all_stdin();
      stag_print_endline(roots[0] != NULL ? roots[0] : stag_empty_bytes());
      stag_print_string(stag_string_alloc("rest: ", 6U));
      stag_print_string(roots[1]);
      stag_shadow_pop(2U);
      stag_rt_shutdown();
      return 0;
    }

    if (strcmp(mode, "prerr") == 0) {
      stag_print_string(stag_string_alloc("out ", 4U));
      stag_prerr_endline(stag_string_alloc("err", 3U));
      stag_print_endline(stag_string_alloc("out again", 9U));
      stag_rt_shutdown();
      return 0;
    }

    if (strcmp(mode, "exit") == 0 && argc >= 4) {
      int64_t code = stag_int_of_string(stag_string_alloc(argv[3], strlen(argv[3])));
      stag_print_string(stag_string_alloc("unterminated", 12U));
      stag_exit(code);
    }

    if (strcmp(mode, "uncaught-unit") == 0) {
      stag_print_string(stag_string_alloc("before:", 7U));
      stag_raise(stag_alloc_exn_unit(STAG_EXN_DIVISION_BY_ZERO));
    }

    if (strcmp(mode, "uncaught-str") == 0) {
      stag_print_string(stag_string_alloc("before:", 7U));
      stag_raise(stag_alloc_exn_string(STAG_EXN_FAILURE, "oops\n\"quoted\""));
    }

    if (strcmp(mode, "uncaught-custom") == 0) {
      static const char *const names[] = {
          "Division_by_zero", "Invalid_argument", "Failure", "Sys_error",
          "My_custom_exn",
      };
      stag_register_exn_names(names, 5U);
      stag_raise(stag_alloc_exn_string(4, "custom payload"));
    }

    if (strcmp(mode, "uncaught-nonstring") == 0) {
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      void *non_str = stag_gc_alloc(stag_header_scanned(2U, 2U, STAG_COLOR_UNMARKED));
      ((void **)exn)[1] = non_str;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-interior-heap") == 0) {
      void **roots = stag_shadow_push(1U);
      roots[0] = stag_gc_alloc(stag_header_bytes(16ULL, STAG_COLOR_UNMARKED));
      uint64_t forged = stag_header_bytes(8ULL, STAG_COLOR_UNMARKED);
      memcpy(roots[0], &forged, sizeof(forged));
      memcpy((char *)roots[0] + 8, "FORGED!!", 8U);
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = (char *)roots[0] + 8;
      stag_shadow_pop(1U);
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-interior-static") == 0) {
      stag_rt_t *rt = stag_rt_default();
      void *s = stag_rt_static_alloc(rt, stag_header_bytes(16ULL, STAG_COLOR_IMMORTAL));
      uint64_t forged = stag_header_bytes(8ULL, STAG_COLOR_IMMORTAL);
      memcpy(s, &forged, sizeof(forged));
      memcpy((char *)s + 8, "FORGED!!", 8U);
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = (char *)s + 8;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-foreign") == 0) {
      uint64_t forged_stack[2];
      forged_stack[0] = stag_header_bytes(8ULL, STAG_COLOR_IMMORTAL);
      memcpy(&forged_stack[1], "FORGED!!", 8U);
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = &forged_stack[1];
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-static-str") == 0) {
      stag_rt_t *rt = stag_rt_default();
      void *s = stag_rt_static_alloc(rt, stag_header_bytes(10ULL, STAG_COLOR_IMMORTAL));
      memcpy(s, "static msg", 10U);
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = s;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-empty-str") == 0) {
      void *exn = stag_gc_alloc(stag_header_scanned(2U, 1U, STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = stag_empty_bytes();
      stag_raise(exn);
    }

    if (strcmp(mode, "catch-prerr") == 0) {
      stag_exn_frame_t frame;
      stag_exn_push(&frame);
      if (_setjmp(frame.env) == 0) {
        stag_prerr_endline(stag_string_alloc("e", 1U));
        stag_exn_pop(&frame);
        stag_rt_shutdown();
        return 0;
      } else {
        void *exn = stag_take_pending_exn();
        CHECK(stag_exn_id(exn) == STAG_EXN_SYS_ERROR);
        stag_print_endline(stag_exn_payload_ptr(exn, 0U));
        stag_exit(5);
      }
    }

    if (strcmp(mode, "match-failure") == 0) {
      stag_match_failure("foo.stag:10");
    }

    if (strcmp(mode, "reached-error") == 0) {
      stag_reached_error("bar.stag:20");
    }

    fprintf(stderr, "unknown mode: %s\n", mode);
    return 1;
  }

  test_headers();
  test_heap_and_interior_ptrs();
  test_gc_and_invariants();
  test_data_stack();
  test_shadow_stack();
  test_exceptions();
  test_primitives();
  test_multi_instance();
  test_handles();
  test_static_data();
  test_extra_roots();
  test_shadow_indexed_access();
  printf("all c_runtime tests passed\n");
  return 0;
}
