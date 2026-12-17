#define _XOPEN_SOURCE 700

#include "stag_rt.h"
#include "stag_quote.h"

#include <inttypes.h>
#include <limits.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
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
  /* Ptr_only */
  uint64_t hp = stag_header_ptr_only(10ULL, STAG_COLOR_UNMARKED);
  CHECK(stag_header_kind(hp) == STAG_KIND_PTR_ONLY);
  CHECK(stag_header_color(hp) == STAG_COLOR_UNMARKED);
  CHECK(stag_fixed_header_size_words(hp) == 10ULL);
  CHECK(stag_header_has_ptrs(hp));
  CHECK(!stag_header_has_ptrs(stag_header_ptr_only(0ULL, STAG_COLOR_UNMARKED)));

  uint64_t hpm = stag_header_with_color(hp, STAG_COLOR_MARKED);
  CHECK(stag_header_color(hpm) == STAG_COLOR_MARKED);
  CHECK(stag_header_kind(hpm) == STAG_KIND_PTR_ONLY);
  CHECK(stag_fixed_header_size_words(hpm) == 10ULL);

  /* Bytes */
  uint64_t h2 = stag_header_bytes(0ULL, STAG_COLOR_IMMORTAL);
  CHECK(stag_header_kind(h2) == STAG_KIND_BYTES);
  CHECK(stag_header_color(h2) == STAG_COLOR_IMMORTAL);
  CHECK(stag_header_bytes_len(h2) == 0ULL);
  CHECK(stag_fixed_header_size_words(h2) == 0ULL);
  CHECK(!stag_header_has_ptrs(h2));

  uint64_t h3 = stag_header_bytes(13ULL, STAG_COLOR_UNMARKED);
  CHECK(stag_header_bytes_len(h3) == 13ULL);
  CHECK(stag_fixed_header_size_words(h3) == 2ULL);
  CHECK(!stag_header_has_ptrs(h3));

  uint64_t h4 = stag_header_bytes(16ULL, STAG_COLOR_UNMARKED);
  CHECK(stag_fixed_header_size_words(h4) == 2ULL);

  /* Free */
  uint64_t hf = stag_header_free(64U);
  CHECK(stag_header_kind(hf) == STAG_KIND_FREE);
  CHECK(stag_header_color(hf) == STAG_COLOR_UNMARKED);
  CHECK(stag_fixed_header_size_words(hf) == 64ULL);
  CHECK(!stag_header_has_ptrs(hf));

  /* Handle */
  uint64_t hh0 = stag_header_handle(0U);
  CHECK(stag_header_kind(hh0) == STAG_KIND_HANDLE);
  CHECK(stag_header_color(hh0) == STAG_COLOR_UNMARKED);
  CHECK(stag_fixed_header_size_words(hh0) == 1ULL);
  CHECK(!stag_header_has_ptrs(hh0));
  CHECK(hh0 == ((UINT64_C(1) << 32) | (UINT64_C(1) << 8) | (UINT64_C(3) << 2)));

  uint64_t hh5 = stag_header_handle(5U);
  CHECK(stag_header_kind(hh5) == STAG_KIND_HANDLE);
  CHECK(stag_header_color(hh5) == STAG_COLOR_UNMARKED);
  CHECK(stag_fixed_header_size_words(hh5) == 6ULL);
  CHECK(stag_header_has_ptrs(hh5));
  CHECK(hh5 == ((UINT64_C(6) << 32) | (UINT64_C(1) << 8) | (UINT64_C(3) << 2)));

  /* Inline_bitmap (up to 50 words) */
  uint64_t hi = stag_header_inline_bitmap(50U, (UINT64_C(1) << 49) | UINT64_C(0x5),
                                          STAG_COLOR_UNMARKED);
  CHECK(stag_header_kind(hi) == STAG_KIND_INLINE_BITMAP);
  CHECK(stag_header_color(hi) == STAG_COLOR_UNMARKED);
  CHECK(stag_header_inline_size_words(hi) == 50U);
  CHECK(stag_fixed_header_size_words(hi) == 50ULL);
  CHECK(stag_header_inline_bitmap_bits(hi) == ((UINT64_C(1) << 49) | UINT64_C(0x5)));
  CHECK(stag_header_has_ptrs(hi));

  uint64_t hi_imm = stag_header_with_color(hi, STAG_COLOR_IMMORTAL);
  CHECK(stag_header_color(hi_imm) == STAG_COLOR_IMMORTAL);
  CHECK(stag_header_inline_size_words(hi_imm) == 50U);
  CHECK(stag_header_inline_bitmap_bits(hi_imm) ==
        ((UINT64_C(1) << 49) | UINT64_C(0x5)));

  /* Desc_fixed & Desc_array */
  static const struct {
    uint32_t size_words;
    uint32_t ptrdata_words;
    uint64_t bitmap[2];
  } td = { 80U, 66U, { UINT64_C(1) << 0, UINT64_C(1) << 1 } };
  uint64_t hd = stag_header_desc_fixed((const stag_type_desc_t *)&td,
                                       STAG_COLOR_UNMARKED);
  CHECK(stag_header_kind(hd) == STAG_KIND_DESC_FIXED);
  CHECK(stag_header_type_desc(hd) == (const stag_type_desc_t *)&td);
  CHECK(stag_fixed_header_size_words(hd) == 80ULL);
  CHECK(stag_header_has_ptrs(hd));

  static const struct {
    uint32_t elem_bytes;
    uint32_t elem_ptrdata_words;
    uint64_t elem_bitmap[1];
  } ad = { 24U, 3U, { UINT64_C(0x5) } };
  uint64_t ha = stag_header_desc_array((const stag_array_desc_t *)&ad,
                                       STAG_COLOR_UNMARKED);
  CHECK(stag_header_kind(ha) == STAG_KIND_DESC_ARRAY);
  CHECK(stag_header_array_desc(ha) == (const stag_array_desc_t *)&ad);
  CHECK(stag_header_has_ptrs(ha));

  /* Empty immortal atoms */
  void *eb = stag_empty_block();
  void *es = stag_empty_bytes();
  CHECK(eb != es);
  CHECK(!stag_is_non_pointer(eb));
  CHECK(!stag_is_non_pointer(es));
  CHECK(stag_header_kind(stag_header_load(eb)) == STAG_KIND_PTR_ONLY);
  CHECK(stag_header_color(stag_header_load(eb)) == STAG_COLOR_IMMORTAL);
  CHECK(stag_fixed_header_size_words(stag_header_load(eb)) == 0ULL);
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
  CHECK(stag_gc_alloc(stag_header_ptr_only(0ULL, STAG_COLOR_UNMARKED)) ==
        stag_empty_block());
  CHECK(stag_gc_alloc(stag_header_bytes(0ULL, STAG_COLOR_UNMARKED)) ==
        stag_empty_bytes());

  /* Small block (5 words, rounded up to size class 5; 9 words rounds up to 10). */
  void **roots = stag_shadow_push(3U);
  void *b9 = stag_gc_alloc(stag_header_inline_bitmap(9U, UINT64_C(0x1E0), STAG_COLOR_UNMARKED));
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
  void *dead = stag_gc_alloc(stag_header_bytes(32ULL, STAG_COLOR_UNMARKED));
  CHECK(stag_heap_block_start(dead) == dead);
  stag_gc_collect();
  CHECK(stag_heap_block_start(dead) == NULL);
  void *reused = stag_gc_alloc(stag_header_bytes(32ULL, STAG_COLOR_UNMARKED));
  CHECK(reused == dead);

  /* Nested structs kept alive solely through interior pointers */
  void *leaf = stag_string_alloc("deep-leaf", 9U);
  roots[2] = leaf;
  void *mid = stag_gc_alloc(stag_header_inline_bitmap(6U, UINT64_C(0x38), STAG_COLOR_UNMARKED));
  ((uint64_t *)mid)[0] = 0x1111ULL;
  ((uint64_t *)mid)[1] = 0x2222ULL;
  ((uint64_t *)mid)[2] = 0x3333ULL;
  ((void **)mid)[5] = roots[2];
  roots[2] = mid;
  void *outer = stag_gc_alloc(stag_header_inline_bitmap(4U, UINT64_C(0xC), STAG_COLOR_UNMARKED));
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
  static const struct {
    uint32_t size_words;
    uint32_t ptrdata_words;
    uint64_t bitmap[10];
  } big_node_desc = {
    600U, 600U,
    { 0, 0, 0, 0, 0, 0, 0, 0, 0, UINT64_C(1) << (599U - 9U * 64U) }
  };
  roots[0] = NULL;
  for (int i = 0; i < 1200; i++) {
    void *blk = stag_gc_alloc(
        stag_header_desc_fixed((const stag_type_desc_t *)&big_node_desc,
                               STAG_COLOR_UNMARKED));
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
  void *n1 = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
  roots[0] = n1;
  void *n2 = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
  roots[1] = n2;
  ((uint64_t *)n1)[0] = 111;
  ((void **)n1)[1] = n2;
  ((uint64_t *)n2)[0] = 222;
  ((void **)n2)[1] = n1;
  g_test_global_roots[0] = n1;

  /* Unreachable cycle should be reclaimed */
  void *u1 = stag_gc_alloc(stag_header_ptr_only(2ULL, STAG_COLOR_UNMARKED));
  void *u2 = stag_gc_alloc(stag_header_ptr_only(2ULL, STAG_COLOR_UNMARKED));
  ((void **)u1)[0] = u2;
  ((void **)u2)[0] = u1;

  /* Immortal block stays alive even with zero roots */
  void *imm = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_IMMORTAL));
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
  void *ds_blk = stag_region_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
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
    void *cell = stag_gc_alloc(stag_header_ptr_only(2ULL, STAG_COLOR_UNMARKED));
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
    ov_roots[0] = stag_rt_gc_alloc(ov_rt, stag_header_bytes(80ULL, STAG_COLOR_UNMARKED));
    stag_rt_gc_collect(ov_rt);
    stag_rt_set_gc_config(ov_rt, SIZE_MAX, 0U);
    uint64_t colls = stag_rt_gc_stats(ov_rt).collections;
    for (int i = 0; i < 64; i++) {
      (void)stag_rt_gc_alloc(ov_rt, stag_header_bytes(64ULL, STAG_COLOR_UNMARKED));
    }
    CHECK(stag_rt_gc_stats(ov_rt).collections == colls);

    /* Case 2: larger live footprint (>= 200 words, where live/100 >= 2). */
    ov_roots[1] = stag_rt_gc_alloc(ov_rt, stag_header_bytes(4000ULL, STAG_COLOR_UNMARKED));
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
  void *outer_blk = stag_region_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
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

/* What compiled code does to push and pop a frame (lib/llvm/src/emit.ml):
 * a bump of the shadow stack's top, calling the runtime only to cross a
 * chunk boundary; only the pointer words are zeroed (here, all of them). */
static char **cc_field(size_t off) {
  return (char **)(void *)((char *)stag_shadow_current + off);
}

static uint64_t *cc_push(size_t n_ptrs) {
  uint64_t bytes = STAG_SHADOW_FRAME_HEADER_BYTES + 8U * (uint64_t)n_ptrs;
  char *top = *cc_field(STAG_SHADOW_STACK_OFF_TOP);
  char *limit = *cc_field(STAG_SHADOW_STACK_OFF_LIMIT);
  char *frame;
  if ((uint64_t)((uintptr_t)limit - (uintptr_t)top) >= bytes) {
    *cc_field(STAG_SHADOW_STACK_OFF_TOP) = top + bytes;
    frame = top;
  } else {
    frame = (char *)stag_shadow_enter_chunk(bytes);
  }
  char **ss_frame = cc_field(STAG_SHADOW_STACK_OFF_FRAME);
  memcpy(frame + STAG_SHADOW_FRAME_OFF_PREV, ss_frame, sizeof(char *));
  uint64_t desc = stag_header_ptr_only((uint64_t)n_ptrs, STAG_COLOR_UNMARKED);
  memcpy(frame + STAG_SHADOW_FRAME_OFF_DESC, &desc, sizeof(desc));
  *ss_frame = frame;
  uint64_t *data = (uint64_t *)(void *)(frame + STAG_SHADOW_FRAME_HEADER_BYTES);
  memset(data, 0, 8U * n_ptrs);
  return data;
}

static void cc_pop(uint64_t *data) {
  char *frame = (char *)data - STAG_SHADOW_FRAME_HEADER_BYTES;
  memcpy(cc_field(STAG_SHADOW_STACK_OFF_FRAME), frame + STAG_SHADOW_FRAME_OFF_PREV,
         sizeof(char *));
  if (frame == *cc_field(STAG_SHADOW_STACK_OFF_CHUNK_START)) {
    stag_shadow_leave_chunk();
  } else {
    *cc_field(STAG_SHADOW_STACK_OFF_TOP) = frame;
  }
}

static void cc_set(uint64_t *data, size_t i, void *p) {
  memcpy(&data[i], &p, sizeof(p));
}

static void *cc_get(const uint64_t *data, size_t i) {
  void *p = NULL;
  memcpy(&p, &data[i], sizeof(p));
  return p;
}

/* Recursion [depth] deep, each frame rooting a string across a GC; returns
 * the number of intact strings. */
static int cc_recurse(int depth, size_t n_ptrs) {
  if (depth == 0) {
    stag_gc_collect();
    return 0;
  }
  uint64_t *f = cc_push(n_ptrs);
  cc_set(f, n_ptrs - 1U, stag_string_of_int(depth));
  int intact = cc_recurse(depth - 1, n_ptrs);
  void *s = cc_get(f, n_ptrs - 1U);
  void *expect = stag_string_of_int(depth);
  if (stag_string_len(s) == stag_string_len(expect) &&
      memcmp(stag_string_data(s), stag_string_data(expect), stag_string_len(s)) == 0) {
    intact++;
  }
  cc_pop(f);
  return intact;
}

/* Pushes [depth] frames, then raises if [raise]. */
static void cc_raise_at(int depth, bool raise) {
  if (depth == 0) {
    if (raise) {
      stag_raise(stag_alloc_exn_string(STAG_EXN_FAILURE, "deep"));
    }
    return;
  }
  uint64_t *f = cc_push(100U);
  cc_set(f, 0U, stag_string_of_int(depth));
  cc_raise_at(depth - 1, raise);
  cc_pop(f);
}

static void test_compiled_shadow_frames(void) {
  stag_rt_init(0, NULL);
  char *top0 = *cc_field(STAG_SHADOW_STACK_OFF_TOP);

  /* Frames crossing many chunks (and one bigger than a chunk) stay rooted. */
  CHECK(cc_recurse(3000, 3U) == 3000);
  CHECK(cc_recurse(5, 20000U) == 5);
  CHECK(stag_shadow_depth() == 0U);
  CHECK(*cc_field(STAG_SHADOW_STACK_OFF_TOP) == top0);
  check_invariants_ok("compiled frames");

  /* Oscillating across a chunk boundary reuses the next chunk. */
  int fill = 0;
  uint64_t *fills[8192];
  for (;;) {
    char *top = *cc_field(STAG_SHADOW_STACK_OFF_TOP);
    char *limit = *cc_field(STAG_SHADOW_STACK_OFF_LIMIT);
    if ((size_t)(limit - top) < STAG_SHADOW_FRAME_HEADER_BYTES + 8U) {
      break;
    }
    CHECK(fill < 8192);
    fills[fill++] = cc_push(1U);
  }
  uint64_t *across = cc_push(1U);
  cc_pop(across);
  for (int i = 0; i < 100; i++) {
    uint64_t *again = cc_push(1U);
    CHECK(again == across);
    cc_pop(again);
  }
  CHECK(stag_shadow_depth() == (size_t)fill);
  while (fill > 0) {
    cc_pop(fills[--fill]);
  }
  CHECK(*cc_field(STAG_SHADOW_STACK_OFF_TOP) == top0);

  /* Raising unwinds frames across chunks back to the handler's. */
  uint64_t *outer = cc_push(1U);
  cc_set(outer, 0U, stag_string_alloc("outer", 5U));
  char *top_at_handler = *cc_field(STAG_SHADOW_STACK_OFF_TOP);
  stag_exn_frame_t h;
  stag_exn_push(&h);
  if (_setjmp(h.env) == 0) {
    cc_raise_at(2000, true);
    CHECK(0 && "should have raised");
  } else {
    void *exn = stag_take_pending_exn();
    CHECK(stag_exn_id(exn) == STAG_EXN_FAILURE);
  }
  CHECK(stag_shadow_depth() == 1U);
  CHECK(*cc_field(STAG_SHADOW_STACK_OFF_TOP) == top_at_handler);
  stag_gc_collect();
  CHECK(memcmp(stag_string_data(cc_get(outer, 0U)), "outer", 5U) == 0);
  CHECK(cc_recurse(1000, 2U) == 1000);
  cc_pop(outer);
  CHECK(*cc_field(STAG_SHADOW_STACK_OFF_TOP) == top0);
  check_invariants_ok("compiled frames end");
  stag_rt_shutdown();
  printf("compiled shadow frames: ok\n");
}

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
      if (stag_header_kind(h) == STAG_KIND_INLINE_BITMAP &&
          stag_header_inline_size_words(h) == 2U &&
          stag_header_inline_bitmap_bits(h) == UINT64_C(0x2)) {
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

  void *a1 = stag_rt_gc_alloc(rt1, stag_header_inline_bitmap(4U, UINT64_C(0xC), STAG_COLOR_UNMARKED));
  void *a2 = stag_rt_string_alloc(rt1, "rt1-string", 10U);
  r1[0] = a1;
  ((void **)a1)[2] = a2;

  void *b1 = stag_rt_gc_alloc(rt2, stag_header_inline_bitmap(3U, UINT64_C(0x6), STAG_COLOR_UNMARKED));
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
      stag_rt_gc_alloc(rt, stag_header_bytes(32ULL, STAG_COLOR_UNMARKED));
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
  CHECK(stag_rt_static_alloc(rt, stag_header_ptr_only(0ULL, STAG_COLOR_UNMARKED)) ==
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

  /* Mixed static block pointing to other static data & niche value. */
  void *s_rec = stag_rt_static_alloc(rt, stag_header_inline_bitmap(3U, UINT64_C(0x6), STAG_COLOR_UNMARKED));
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

  /* Subsequent registration appends without removing earlier blocks. */
  const void *table2[1] = {reg_b_ptr};
  stag_rt_register_static_blocks(rt, table2, 1U);
  CHECK(stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(stag_rt_static_owns(rt, reg_empty_ptr));
  CHECK(stag_rt_static_owns(rt, reg_b_ptr));
  CHECK(stag_rt_static_owns(rt, (const char *)reg_b_ptr + 7));
  CHECK(!stag_rt_static_owns(rt, (const char *)reg_b_ptr + 8));

  /* NULL / 0 is a no-op (does not clear existing registrations). */
  stag_rt_register_static_blocks(rt, NULL, 0U);
  CHECK(stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(stag_rt_static_owns(rt, reg_b_ptr));

  /* Growth beyond initial capacity (8) preserves all registered blocks. */
  uint64_t extra_blocks[10][2];
  const void *extra_ptrs[10];
  for (size_t i = 0; i < 10U; i++) {
    extra_blocks[i][0] = stag_header_bytes(4ULL, STAG_COLOR_IMMORTAL);
    extra_blocks[i][1] = (uint64_t)i;
    extra_ptrs[i] = &extra_blocks[i][1];
  }
  stag_rt_register_static_blocks(rt, extra_ptrs, 10U);
  CHECK(stag_rt_static_owns(rt, reg_a_ptr));
  CHECK(stag_rt_static_owns(rt, reg_b_ptr));
  for (size_t i = 0; i < 10U; i++) {
    CHECK(stag_rt_static_owns(rt, extra_ptrs[i]));
  }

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

  void *box = stag_rt_gc_alloc(rt, stag_header_inline_bitmap(4U, UINT64_C(0xC), STAG_COLOR_UNMARKED));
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
 * 13. Quote / Splice / Erase Engine & GC Stress
 * ========================================================================= */

typedef struct {
  uint8_t *data;
  size_t len;
  size_t cap;
} qbuf_t;

static void qbuf_init(qbuf_t *b) {
  b->data = NULL;
  b->len = 0;
  b->cap = 0;
}

static void qbuf_free(qbuf_t *b) {
  free(b->data);
  b->data = NULL;
  b->len = 0;
  b->cap = 0;
}

static void qbuf_reserve(qbuf_t *b, size_t extra) {
  if (b->len + extra <= b->cap) {
    return;
  }
  size_t cap = (b->cap == 0U) ? 128U : b->cap;
  while (cap < b->len + extra) {
    cap *= 2U;
  }
  b->data = (uint8_t *)realloc(b->data, cap);
  CHECK(b->data != NULL);
  b->cap = cap;
}

static void qbuf_u8(qbuf_t *b, uint8_t v) {
  qbuf_reserve(b, 1U);
  b->data[b->len++] = v;
}

static void qbuf_u32(qbuf_t *b, uint32_t v) {
  qbuf_reserve(b, 4U);
  b->data[b->len++] = (uint8_t)(v & 0xFFU);
  b->data[b->len++] = (uint8_t)((v >> 8) & 0xFFU);
  b->data[b->len++] = (uint8_t)((v >> 16) & 0xFFU);
  b->data[b->len++] = (uint8_t)((v >> 24) & 0xFFU);
}

static void qbuf_i32(qbuf_t *b, int32_t v) {
  uint32_t u = 0;
  memcpy(&u, &v, sizeof(u));
  qbuf_u32(b, u);
}

static void qbuf_u64(qbuf_t *b, uint64_t v) {
  qbuf_u32(b, (uint32_t)(v & 0xFFFFFFFFULL));
  qbuf_u32(b, (uint32_t)(v >> 32));
}

static void qbuf_i64(qbuf_t *b, int64_t v) {
  uint64_t u = 0;
  memcpy(&u, &v, sizeof(u));
  qbuf_u64(b, u);
}

static void qbuf_str_len(qbuf_t *b, const char *s, uint32_t len) {
  qbuf_u32(b, len);
  if (len > 0U) {
    qbuf_reserve(b, (size_t)len);
    memcpy(b->data + b->len, s, (size_t)len);
    b->len += (size_t)len;
  }
}

static void qbuf_str(qbuf_t *b, const char *s) {
  qbuf_str_len(b, s, (uint32_t)strlen(s));
}

static void qbuf_ident(qbuf_t *b, uint64_t stamp, const char *name, int32_t level) {
  qbuf_u64(b, stamp);
  qbuf_str(b, name);
  qbuf_i32(b, level);
}

static void qbuf_annot(qbuf_t *b, uint32_t ptr_idx) { qbuf_u32(b, ptr_idx); }

/* The code wire format's header (stag_code_wire.h) and capture table count:
 * the captures and the code's viewpoint and location ([qbuf_code_origin])
 * follow. */
/* A node's tag and its type: entry 0 of instance 0. */
static void qbuf_node(qbuf_t *b, uint8_t tag) {
  qbuf_u8(b, tag);
  qbuf_u32(b, 0U);
  qbuf_u32(b, 0U);
}

static void qbuf_code_header(qbuf_t *b, uint32_t num_captures) {
  for (size_t i = 0; i < STAG_CODE_WIRE_MAGIC_LEN; i++) {
    qbuf_u8(b, (uint8_t)STAG_CODE_WIRE_MAGIC[i]);
  }
  qbuf_u32(b, STAG_CODE_WIRE_VERSION);
  /* One instance, whose table the runtime copies through unread. */
  qbuf_u32(b, 1U);
  qbuf_u32(b, 4U);
  qbuf_u32(b, 1U);
  qbuf_u32(b, num_captures);
}

/* The test code's location: file "t.stag", 1:0-1:1. */
#define TEST_LOC_BYTES (4U + 6U + 6U * 4U)

static void qbuf_code_origin(qbuf_t *b, uint32_t vp_id) {
  qbuf_u32(b, vp_id);
  qbuf_str(b, "t.stag");
  qbuf_u32(b, 1U);
  qbuf_u32(b, 0U);
  qbuf_u32(b, 0U);
  qbuf_u32(b, 1U);
  qbuf_u32(b, 1U);
  qbuf_u32(b, 1U);
}

/* Code built in no viewpoint, without captures. */
static void qbuf_code_init(qbuf_t *b) {
  qbuf_init(b);
  qbuf_code_header(b, 0U);
  qbuf_code_origin(b, STAG_NO_VIEWPOINT);
}

/* The offset of the body of code [stag_rt_code_erase_run] wrote without
   captures. */
#define RUN_BODY_OF(instances) \
  (STAG_CODE_WIRE_MAGIC_LEN + 16U + TEST_LOC_BYTES + 8U * (instances))
#define RUN_BODY RUN_BODY_OF(1U)

/* The size of a node's tag and type. */
#define NODE 9U

/* A reference array, as programs emit it: a block of the pointers. */
#define STATIC_PTRS(name, ...)                                              \
  void *name##_block[] = { NULL, __VA_ARGS__ };                             \
  name##_block[0] = (void *)(uintptr_t)stag_header_ptr_only(                \
      (uint64_t)(sizeof(name##_block) / sizeof(void *) - 1U),               \
      STAG_COLOR_IMMORTAL);                                                 \
  void **name = name##_block + 1

/* Uniform, self-contained layout_desc covering all Stag.Expr.t / Pattern.t /
 * Lit.t / Path.t / list / option / Annot / Type_expr constructs for testing.
 *
 * Representation used by this test layout:
 *   - Annot.t, Type_expr.t : STATIC_COPY (8 scalar bytes, 1 ptr word)
 *   - Path.t : VARIANT (scalar=8 tag u8@0, ptr=1@0)
 *       case 0 (Name): string@p0
 *       case 1 (Ref):  raw_ptr@p0
 *   - Lit.t : VARIANT (scalar=16: tag u8@0, val@8; ptr=1@0)
 *       case 0 (Int):    int@s8
 *       case 1 (Bool):   bool@s8
 *       case 2 (String): string@p0
 *       case 3 (Char):   char@s8
 *       case 4 (Unit):   (no fields)
 *   - list[T] : VARIANT (scalar=0, ptr=1) using niche pointer discriminant!
 *       case 0 (Nil):  disc=PTR@p0=0
 *       case 1 (Cons): disc=NONE, field 0 = BOX(PRODUCT(T, list[T]))@p0
 *   - option[T] : VARIANT (scalar=8+T.s, ptr=T.p)
 *       case 0 (None): disc=U8@s0=0, zero_ptrs=T.p
 *       case 1 (Some): disc=U8@s0=1, field 0 = T@(s8, p0)
 *   - Binding.t = PRODUCT(string@p0, Annot.t@(s0, p1))  (s=8, p=2)
 *   - Pattern.Rest.t : VARIANT (scalar=8 tag u8@0, ptr=1@0)
 *       case 0 (Closed), case 1 (Open), case 2 (Bind): string@p0
 *   - Pattern.t : VARIANT (scalar=24 tag u8@0, ptr=2)
 *   - Expr.t : VARIANT (scalar=24 tag u64@0, ptr=2)
 */
enum {
  TY_UNIT = 0,
  TY_INT,
  TY_BOOL,
  TY_CHAR,
  TY_STRING,
  TY_RAW_PTR,
  TY_ANNOT,         /* STATIC_COPY (s=8, p=1) */
  TY_TYPE_EXPR,     /* STATIC_COPY (s=8, p=1) */
  TY_PATH,          /* VARIANT (s=8, p=1) */
  TY_LIT,           /* VARIANT (s=16, p=1) */
  TY_BINDING,       /* PRODUCT(string, Annot) (s=8, p=2) */
  TY_LIST_BINDING,  /* list[Binding] (s=0, p=1) */
  TY_CONS_BINDING,  /* PRODUCT(Binding, list[Binding]) (s=8, p=3) */
  TY_BOX_BINDING,   /* BOX(TY_CONS_BINDING) (s=0, p=1) */
  TY_EXPR,          /* VARIANT (s=24, p=2) */
  TY_LIST_EXPR,     /* list[Expr] (s=0, p=1) */
  TY_CONS_EXPR,     /* PRODUCT(Expr, list[Expr]) (s=24, p=3) */
  TY_BOX_EXPR,      /* BOX(TY_CONS_EXPR) (s=0, p=1) */
  TY_OPT_EXPR,      /* option[Expr] (s=32, p=2) */
  TY_PTR_EXPR,      /* PTR(Expr) (s=0, p=1) */
  TY_PROD_EXPR2,    /* PRODUCT(Expr, Expr) (s=48, p=4) */
  TY_PTR_EXPR2,     /* PTR(TY_PROD_EXPR2) */
  TY_PROD_LET,      /* PRODUCT(string, list[Implicit_param], list[Binding], Annot, Expr, Expr) (s=56, p=8) */
  TY_PTR_LET,       /* PTR(TY_PROD_LET) */
  TY_PROD_LETMUT,   /* PRODUCT(string, Annot, Expr, Expr) (s=56, p=6) */
  TY_PTR_LETMUT,    /* PTR(TY_PROD_LETMUT) */
  TY_PROD_ASSIGN,   /* PRODUCT(Path, Expr) (s=32, p=3) */
  TY_PTR_ASSIGN,    /* PTR(TY_PROD_ASSIGN) */
  TY_PROD_FUN,      /* PRODUCT(list[Implicit_param], list[Binding], Expr) (s=24, p=4) */
  TY_PTR_FUN,       /* PTR(TY_PROD_FUN) */
  TY_SUB_PAIR,      /* PRODUCT(string, option[Expr]) (s=32, p=3) */
  TY_LIST_SUB,      /* list[SUB_PAIR] (s=0, p=1) */
  TY_CONS_SUB,      /* PRODUCT(SUB_PAIR, list[SUB_PAIR]) (s=32, p=4) */
  TY_BOX_SUB,       /* BOX(TY_CONS_SUB) */
  TY_OPT_LIST_SUB,  /* option[list[SUB_PAIR]] (s=8, p=1) */
  TY_PROD_SPLICE,   /* PRODUCT(Expr, option[list[SUB_PAIR]]) (s=32, p=3) */
  TY_PTR_SPLICE,    /* PTR(TY_PROD_SPLICE) */
  TY_PROD_ANNOT,    /* PRODUCT(Expr, Annot) (s=32, p=3) */
  TY_PTR_ANNOT,     /* PTR(TY_PROD_ANNOT) */
  TY_PAT_REST,      /* VARIANT (s=8, p=1) */
  TY_PAT,           /* VARIANT (s=24, p=2) */
  TY_LIST_PAT,      /* list[Pat] (s=0, p=1) */
  TY_CONS_PAT,      /* PRODUCT(Pat, list[Pat]) (s=24, p=3) */
  TY_BOX_PAT,       /* BOX(TY_CONS_PAT) */
  TY_PTR_PAT,       /* PTR(Pat) */
  TY_PROD_PAT2,     /* PRODUCT(Pat, Pat) (s=48, p=4) */
  TY_PTR_PAT2,      /* PTR(TY_PROD_PAT2) */
  TY_STR_PAT_PAIR,  /* PRODUCT(string, Pat) (s=24, p=3) */
  TY_LIST_STR_PAT,  /* list[string * Pat] (s=0, p=1) */
  TY_CONS_STR_PAT,  /* PRODUCT(STR_PAT_PAIR, LIST_STR_PAT) (s=24, p=4) */
  TY_BOX_STR_PAT,   /* BOX(TY_CONS_STR_PAT) */
  TY_PROD_POLYREC_PAT, /* PRODUCT(list[string * Pat], Pat_rest) (s=8, p=2) */
  TY_PAT_EXPR_PAIR, /* PRODUCT(Pat, Expr) (s=48, p=4) */
  TY_LIST_ARM,      /* list[Pat * Expr] (s=0, p=1) */
  TY_CONS_ARM,      /* PRODUCT(PAT_EXPR_PAIR, LIST_ARM) (s=48, p=5) */
  TY_BOX_ARM,       /* BOX(TY_CONS_ARM) */
  TY_PROD_MATCH,    /* PRODUCT(Expr, list[Pat * Expr]) (s=24, p=3) */
  TY_PTR_MATCH,     /* PTR(TY_PROD_MATCH) */
  TY_SEALED_EXPR,   /* SEALED_EXPR (s=0, p=1) */
  TY_COUNT
};

static void ldesc_field(qbuf_t *b, uint32_t byte_off, uint32_t ty) {
  qbuf_u32(b, byte_off);
  qbuf_u32(b, ty);
}

static void ldesc_bitmap1(qbuf_t *b, uint64_t mask) {
  if (mask == 0ULL) {
    qbuf_u32(b, 0U);
  } else {
    qbuf_u32(b, 1U);
    qbuf_u64(b, mask);
  }
}

static void ldesc_case_hdr_z(qbuf_t *b,
                             uint32_t nz, const uint32_t *z_offs,
                             uint8_t dk, uint32_t doff, uint64_t dval,
                             uint32_t nf) {
  qbuf_u32(b, nz);
  for (uint32_t i = 0U; i < nz; i++) {
    qbuf_u32(b, z_offs[i]);
  }
  qbuf_u8(b, dk);
  qbuf_u32(b, doff);
  qbuf_u64(b, dval);
  qbuf_u32(b, nf);
}

static void ldesc_case_hdr_z1(qbuf_t *b,
                              uint32_t z0,
                              uint8_t dk, uint32_t doff, uint64_t dval,
                              uint32_t nf) {
  ldesc_case_hdr_z(b, 1U, &z0, dk, doff, dval, nf);
}

static void ldesc_case_hdr_z2(qbuf_t *b,
                              uint32_t z0, uint32_t z1,
                              uint8_t dk, uint32_t doff, uint64_t dval,
                              uint32_t nf) {
  uint32_t offs[2] = { z0, z1 };
  ldesc_case_hdr_z(b, 2U, offs, dk, doff, dval, nf);
}

static void ldesc_list_variant(qbuf_t *b, uint32_t box_ty) {
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 2U);
  /* case 0: Nil (disc PTR@0 = 0) */
  ldesc_case_hdr_z1(b, 0U, STAG_LIFT_DISC_PTR, 0U, 0ULL, 0U);
  /* case 1: Cons (disc NONE, field 0 = box@0) */
  ldesc_case_hdr_z1(b, 0U, STAG_LIFT_DISC_NONE, 0U, 0ULL, 1U);
  ldesc_field(b, 0U, box_ty);
}

/* Interleaved mixed test layout:
 *   TY_ANNOT, TY_TYPE_EXPR: 16B [u64@0, ptr@8], bm=0b10
 *   TY_PATH: 16B [u8@0, ptr@8], bm=0b10
 *   TY_LIT: 24B [u8@0, ptr@8, scalar@16], bm=0b10
 *   TY_BINDING: 24B [string@0, Annot@8], bm=0b101
 *   TY_CONS_BINDING: 32B [Binding@0, list@24], bm=0b1101
 *   TY_EXPR: 40B [u64 tag@0, w1 scalar@8, w2 ptr@16, w3 scalar@24, w4 ptr@32], bm=0b10100 (0x14)
 *   TY_PAT_REST: 16B [u8@0, ptr@8], bm=0b10
 *   TY_PAT: 40B [u8 tag@0, w1 scalar@8, w2 ptr@16, w3 scalar@24, w4 ptr@32], bm=0b10100 (0x14)
 */
static void build_test_layout_desc(qbuf_t *b) {
  qbuf_init(b);
  /* Header: num_types, root_expr_ty_id, root_bytes, root_bitmap */
  qbuf_u32(b, TY_COUNT);
  qbuf_u32(b, TY_EXPR);
  qbuf_u32(b, 40U);
  ldesc_bitmap1(b, 0x14ULL);

  /* TY_UNIT..TY_RAW_PTR */
  qbuf_u8(b, STAG_LIFT_TY_UNIT);
  qbuf_u8(b, STAG_LIFT_TY_INT);
  qbuf_u8(b, STAG_LIFT_TY_BOOL);
  qbuf_u8(b, STAG_LIFT_TY_CHAR);
  qbuf_u8(b, STAG_LIFT_TY_STRING);
  qbuf_u8(b, STAG_LIFT_TY_RAW_PTR);

  /* TY_ANNOT (16B) */
  qbuf_u8(b, STAG_LIFT_TY_STATIC_COPY);
  qbuf_u32(b, 16U);

  /* TY_TYPE_EXPR (16B) */
  qbuf_u8(b, STAG_LIFT_TY_STATIC_COPY);
  qbuf_u32(b, 16U);

  /* TY_PATH (16B: u8@0, ptr@8) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 2U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 0ULL, 1U);
  ldesc_field(b, 8U, TY_STRING);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 1ULL, 1U);
  ldesc_field(b, 8U, TY_RAW_PTR);

  /* TY_LIT (24B: u8@0, ptr@8, scalar@16) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 5U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 0ULL, 1U);
  ldesc_field(b, 16U, TY_INT);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 1ULL, 1U);
  ldesc_field(b, 16U, TY_BOOL);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 2ULL, 1U);
  ldesc_field(b, 8U, TY_STRING);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 3ULL, 1U);
  ldesc_field(b, 16U, TY_CHAR);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 4ULL, 0U);

  /* TY_BINDING: PRODUCT(string@0, Annot@8) -> 24B, bm=0b101 */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_STRING);
  ldesc_field(b, 8U, TY_ANNOT);

  /* TY_LIST_BINDING, TY_CONS_BINDING (32B, bm=0b1101), TY_BOX_BINDING */
  ldesc_list_variant(b, TY_BOX_BINDING);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_BINDING);
  ldesc_field(b, 24U, TY_LIST_BINDING);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_BINDING);
  qbuf_u32(b, 32U);
  ldesc_bitmap1(b, 0xDULL);

  /* TY_EXPR: 48 cases (40B: u64 tag@0, ptrs@16,32, bm=0x14) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 48U);
  for (uint32_t c = 0; c < 48U; c++) {
    switch (c) {
      case STAG_LIFT_EXPR_LIT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 8U, TY_LIT);
        break;
      case STAG_LIFT_EXPR_VAR:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 2U);
        ldesc_field(b, 8U, TY_PATH);
        ldesc_field(b, 24U, TY_ANNOT);
        break;
      case STAG_LIFT_EXPR_APP:
      case STAG_LIFT_EXPR_SEQ:
      case STAG_LIFT_EXPR_STORE:
      case STAG_LIFT_EXPR_INDEX:
      case STAG_LIFT_EXPR_AT_OFFSET:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_EXPR2);
        break;
      case STAG_LIFT_EXPR_LET:
      case STAG_LIFT_EXPR_LET_NONREC:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_LET);
        break;
      case STAG_LIFT_EXPR_LET_MUT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_LETMUT);
        break;
      case STAG_LIFT_EXPR_ASSIGN:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_ASSIGN);
        break;
      case STAG_LIFT_EXPR_FUN:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_FUN);
        break;
      case STAG_LIFT_EXPR_SPLICE:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_SPLICE);
        break;
      case STAG_LIFT_EXPR_QUOTE:
      case STAG_LIFT_EXPR_DEREF:
      case STAG_LIFT_EXPR_ADDR:
      case STAG_LIFT_EXPR_STACK:
      case STAG_LIFT_EXPR_EXCLAVE:
      case STAG_LIFT_EXPR_REGION:
      case STAG_LIFT_EXPR_NONTAIL:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_EXPR);
        break;
      case STAG_LIFT_EXPR_TUPLE:
      case STAG_LIFT_EXPR_ARRAY:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_LIST_EXPR);
        break;
      case STAG_LIFT_EXPR_CONSTRUCT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 2U);
        ldesc_field(b, 8U, TY_PATH);
        ldesc_field(b, 32U, TY_LIST_EXPR);
        break;
      case STAG_LIFT_EXPR_TYPE:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 8U, TY_TYPE_EXPR);
        break;
      case STAG_LIFT_EXPR_MATCH:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_MATCH);
        break;
      case STAG_LIFT_EXPR_EXPECT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_STRING);
        break;
      case STAG_LIFT_EXPR_ANNOTATED:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_ANNOT);
        break;
      case STAG_LIFT_EXPR_SEALED:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 1U);
        ldesc_field(b, 16U, TY_SEALED_EXPR);
        break;
      default:
        /* Unused cases in this test layout. */
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U64, 0U, c, 0U);
        break;
    }
  }

  /* TY_LIST_EXPR, TY_CONS_EXPR (48B: Expr@0 [bm 0x14], list@40 [w5]), TY_BOX_EXPR */
  ldesc_list_variant(b, TY_BOX_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_EXPR);
  ldesc_field(b, 40U, TY_LIST_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_EXPR);
  qbuf_u32(b, 48U);
  ldesc_bitmap1(b, 0x14ULL | (1ULL << 5));

  /* TY_OPT_EXPR (48B: u8@0, Expr@8 [ptrs@24,40 -> w3,w5 -> bm 0x28]) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 2U);
  ldesc_case_hdr_z2(b, 24U, 40U, STAG_LIFT_DISC_U8, 0U, 0ULL, 0U);
  ldesc_case_hdr_z2(b, 24U, 40U, STAG_LIFT_DISC_U8, 0U, 1ULL, 1U);
  ldesc_field(b, 8U, TY_EXPR);

  /* TY_PTR_EXPR */
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_EXPR);
  qbuf_u32(b, 40U);
  ldesc_bitmap1(b, 0x14ULL);

  /* TY_PROD_EXPR2 (80B: Expr@0, Expr@40), TY_PTR_EXPR2 */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_EXPR);
  ldesc_field(b, 40U, TY_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_EXPR2);
  qbuf_u32(b, 80U);
  ldesc_bitmap1(b, 0x14ULL | (0x14ULL << 5));

  /* TY_PROD_LET: (string@0, list[Implicit_param]@8, list[Binding]@16, Annot@24 [w3,w4(p)], Expr@40 [w5..w9, p@7,9], Expr@80 [w10..w14, p@12,14]) -> 120B */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 6U);
  ldesc_field(b, 0U, TY_STRING);
  ldesc_field(b, 8U, TY_LIST_BINDING);
  ldesc_field(b, 16U, TY_LIST_BINDING);
  ldesc_field(b, 24U, TY_ANNOT);
  ldesc_field(b, 40U, TY_EXPR);
  ldesc_field(b, 80U, TY_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_LET);
  qbuf_u32(b, 120U);
  ldesc_bitmap1(b, 0x1ULL | 0x2ULL | 0x4ULL | (0x2ULL << 3) | (0x14ULL << 5) | (0x14ULL << 10));

  /* TY_PROD_LETMUT: (string@0, Annot@8, Expr@24, Expr@64) -> 104B */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 4U);
  ldesc_field(b, 0U, TY_STRING);
  ldesc_field(b, 8U, TY_ANNOT);
  ldesc_field(b, 24U, TY_EXPR);
  ldesc_field(b, 64U, TY_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_LETMUT);
  qbuf_u32(b, 104U);
  ldesc_bitmap1(b, 0x1ULL | (0x2ULL << 1) | (0x14ULL << 3) | (0x14ULL << 8));

  /* TY_PROD_ASSIGN: (Path@0, Expr@16) -> 56B */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_PATH);
  ldesc_field(b, 16U, TY_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_ASSIGN);
  qbuf_u32(b, 56U);
  ldesc_bitmap1(b, 0x2ULL | (0x14ULL << 2));

  /* TY_PROD_FUN: (list[Implicit_param]@0, list[Binding]@8, Expr@16) -> 56B */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 3U);
  ldesc_field(b, 0U, TY_LIST_BINDING);
  ldesc_field(b, 8U, TY_LIST_BINDING);
  ldesc_field(b, 16U, TY_EXPR);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_FUN);
  qbuf_u32(b, 56U);
  ldesc_bitmap1(b, 0x1ULL | 0x2ULL | (0x14ULL << 2));

  /* TY_SUB_PAIR (56B: string@0, opt[Expr]@8 [bm 0x28<<1]), TY_LIST_SUB, TY_CONS_SUB (64B), TY_BOX_SUB, TY_OPT_LIST_SUB (16B: u8@0, ptr@8), TY_PROD_SPLICE (56B), TY_PTR_SPLICE */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_STRING);
  ldesc_field(b, 8U, TY_OPT_EXPR);
  ldesc_list_variant(b, TY_BOX_SUB);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_SUB_PAIR);
  ldesc_field(b, 56U, TY_LIST_SUB);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_SUB);
  qbuf_u32(b, 64U);
  ldesc_bitmap1(b, 0x1ULL | (0x28ULL << 1) | (1ULL << 7));
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 2U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 0ULL, 0U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 1ULL, 1U);
  ldesc_field(b, 8U, TY_LIST_SUB);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_EXPR);
  ldesc_field(b, 40U, TY_OPT_LIST_SUB);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_SPLICE);
  qbuf_u32(b, 56U);
  ldesc_bitmap1(b, 0x14ULL | (0x2ULL << 5));

  /* TY_PROD_ANNOT (56B: Expr@0, Annot@40), TY_PTR_ANNOT */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_EXPR);
  ldesc_field(b, 40U, TY_ANNOT);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_ANNOT);
  qbuf_u32(b, 56U);
  ldesc_bitmap1(b, 0x14ULL | (0x2ULL << 5));

  /* TY_PAT_REST (16B: u8@0, ptr@8) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 3U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 0ULL, 0U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 1ULL, 0U);
  ldesc_case_hdr_z1(b, 8U, STAG_LIFT_DISC_U8, 0U, 2ULL, 1U);
  ldesc_field(b, 8U, TY_STRING);

  /* TY_PAT (12 cases, 40B: u8 tag@0, ptrs@16,32, bm=0x14) */
  qbuf_u8(b, STAG_LIFT_TY_VARIANT);
  qbuf_u32(b, 12U);
  for (uint32_t c = 0; c < 12U; c++) {
    switch (c) {
      case STAG_LIFT_PAT_ANY:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 0U);
        break;
      case STAG_LIFT_PAT_VAR:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 16U, TY_STRING);
        break;
      case STAG_LIFT_PAT_LIT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 8U, TY_LIT);
        break;
      case STAG_LIFT_PAT_TUPLE:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 16U, TY_LIST_PAT);
        break;
      case STAG_LIFT_PAT_CONSTRUCT:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 2U);
        ldesc_field(b, 8U, TY_PATH);
        ldesc_field(b, 32U, TY_LIST_PAT);
        break;
      case STAG_LIFT_PAT_DEREF:
      case STAG_LIFT_PAT_EXCEPTION:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_PAT);
        break;
      case STAG_LIFT_PAT_POLY_RECORD:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PROD_POLYREC_PAT);
        break;
      case STAG_LIFT_PAT_OR:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 1U);
        ldesc_field(b, 16U, TY_PTR_PAT2);
        break;
      default:
        ldesc_case_hdr_z2(b, 16U, 32U, STAG_LIFT_DISC_U8, 0U, c, 0U);
        break;
    }
  }

  /* TY_LIST_PAT, TY_CONS_PAT (48B), TY_BOX_PAT, TY_PTR_PAT (40B), TY_PROD_PAT2 (80B), TY_PTR_PAT2 */
  ldesc_list_variant(b, TY_BOX_PAT);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_PAT);
  ldesc_field(b, 40U, TY_LIST_PAT);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_PAT);
  qbuf_u32(b, 48U);
  ldesc_bitmap1(b, 0x14ULL | (1ULL << 5));
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PAT);
  qbuf_u32(b, 40U);
  ldesc_bitmap1(b, 0x14ULL);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_PAT);
  ldesc_field(b, 40U, TY_PAT);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_PAT2);
  qbuf_u32(b, 80U);
  ldesc_bitmap1(b, 0x14ULL | (0x14ULL << 5));

  /* TY_STR_PAT_PAIR (48B: str@0, Pat@8), TY_LIST_STR_PAT, TY_CONS_STR_PAT (56B), TY_BOX_STR_PAT, TY_PROD_POLYREC_PAT (24B: list@0, Pat_rest@8) */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_STRING);
  ldesc_field(b, 8U, TY_PAT);
  ldesc_list_variant(b, TY_BOX_STR_PAT);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_STR_PAT_PAIR);
  ldesc_field(b, 48U, TY_LIST_STR_PAT);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_STR_PAT);
  qbuf_u32(b, 56U);
  ldesc_bitmap1(b, 0x1ULL | (0x14ULL << 1) | (1ULL << 6));
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_LIST_STR_PAT);
  ldesc_field(b, 8U, TY_PAT_REST);

  /* TY_PAT_EXPR_PAIR (80B: Pat@0, Expr@40), TY_LIST_ARM, TY_CONS_ARM (88B), TY_BOX_ARM, TY_PROD_MATCH (48B: Expr@0, list@40), TY_PTR_MATCH */
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_PAT);
  ldesc_field(b, 40U, TY_EXPR);
  ldesc_list_variant(b, TY_BOX_ARM);
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_PAT_EXPR_PAIR);
  ldesc_field(b, 80U, TY_LIST_ARM);
  qbuf_u8(b, STAG_LIFT_TY_BOX);
  qbuf_u32(b, TY_CONS_ARM);
  qbuf_u32(b, 88U);
  ldesc_bitmap1(b, 0x14ULL | (0x14ULL << 5) | (1ULL << 10));
  qbuf_u8(b, STAG_LIFT_TY_PRODUCT);
  qbuf_u32(b, 2U);
  ldesc_field(b, 0U, TY_EXPR);
  ldesc_field(b, 40U, TY_LIST_ARM);
  qbuf_u8(b, STAG_LIFT_TY_PTR);
  qbuf_u32(b, TY_PROD_MATCH);
  qbuf_u32(b, 48U);
  ldesc_bitmap1(b, 0x14ULL | (1ULL << 5));

  /* TY_SEALED_EXPR */
  qbuf_u8(b, STAG_LIFT_TY_SEALED_EXPR);
}

static bool stag_str_eq(const void *s, const char *lit) {
  size_t len = strlen(lit);
  return stag_string_len(s) == len &&
         (len == 0U || memcmp(stag_string_data(s), lit, len) == 0);
}

static uint64_t read_u64_at(const char *p) {
  uint64_t v = 0;
  memcpy(&v, p, sizeof(v));
  return v;
}

static int64_t read_i64_at(const char *p) {
  int64_t v = 0;
  memcpy(&v, p, sizeof(v));
  return v;
}

static void *read_ptr_at(const char *p) {
  void *v = NULL;
  memcpy(&v, p, sizeof(v));
  return v;
}

static void *make_static_annot(stag_rt_t *rt, uint64_t tag_val, const char *label) {
  void *s = stag_rt_static_alloc(rt, stag_header_bytes(strlen(label), STAG_COLOR_IMMORTAL));
  memcpy(s, label, strlen(label));
  void *blk = stag_rt_static_alloc(rt, stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_IMMORTAL));
  memcpy(blk, &tag_val, sizeof(tag_val));
  ((void **)blk)[1] = s;
  return blk;
}

static void *make_static_ref(stag_rt_t *rt, const char *name) {
  void *blk = stag_rt_static_alloc(rt, stag_header_bytes(strlen(name), STAG_COLOR_IMMORTAL));
  memcpy(blk, name, strlen(name));
  return blk;
}

static void test_quote_build_and_erase(void) {
  CHECK(stag_quote_live_ast_count() == 0ULL);

  stag_rt_t *rt = stag_rt_create();
  qbuf_t ldesc;
  build_test_layout_desc(&ldesc);

  void *annot_none = make_static_annot(rt, 0ULL, "none");
  void *annot_int  = make_static_annot(rt, 1ULL, "int");
  void *annot_str  = make_static_annot(rt, 2ULL, "str");
  void *type_int   = make_static_annot(rt, 77ULL, "type:int");
  void *ref_top    = make_static_ref(rt, "M.top");
  void *ref_prim   = make_static_ref(rt, "Prim.Int.add");
  void *ref_ctor   = make_static_ref(rt, "Some");
  void *ref_g      = make_static_ref(rt, "g");
  void *ref_m_f    = make_static_ref(rt, "M.f");

  STATIC_PTRS(static_ptrs,
      annot_none,
      annot_int,
      annot_str,
      type_int,
      ref_top,
      ref_prim,
      ref_ctor,
      ref_g,
      ref_m_f);
  void *layout_static_ptrs[] = { annot_none };

  void **roots = stag_rt_shadow_push(rt, 12U);
  char *expr = (char *)stag_rt_shadow_push_frame(
      rt, stag_header_inline_bitmap(5U, 0x14ULL, STAG_COLOR_UNMARKED));

  /* 1. Closed quotes: Lit Int, String with embedded NUL, Type (STATIC_COPY). */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_STRING);
    qbuf_str_len(&tmpl, "a\0b", 3U);

    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:1", expr, NULL, -1, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);
    CHECK((uint8_t)expr[8] == STAG_LIFT_LIT_STRING);
    void *s = read_ptr_at(expr + 16);
    CHECK(stag_string_len(s) == 3U);
    CHECK(memcmp(stag_string_data(s), "a\0b", 3U) == 0);
    qbuf_free(&tmpl);

    /* Type expression (STATIC_COPY). */
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_TYPE);
    qbuf_u32(&tmpl, 3U); /* type_int */
    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:2", expr, NULL, -1, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_TYPE);
    CHECK(read_u64_at(expr + 8) == 77ULL);
    CHECK(stag_str_eq(read_ptr_at(expr + 16), "type:int"));
    qbuf_free(&tmpl);
  }

  /* 2. Explicit splice: direct var sub (Bound_local & Toplevel), non-var sub,
   *    Resolved sub (must wrap in Let!), duplicate keys (first wins, inner
   *    duplicate renamed to x_1 by Erase). */
  {
    /* Inner code: Tuple [Free "x"; Free "y"; Free "r"] */
    qbuf_t inner;
    qbuf_code_init(&inner);
    qbuf_node(&inner, STAG_EXPR_TUPLE);
    qbuf_u32(&inner, 3U);
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "x");
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "y");
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "r");
    roots[0] = stag_rt_quote_build(rt, inner.data, inner.len, static_ptrs, NULL, 0U, 0);
    qbuf_free(&inner);

    /* Outer: Splice(idx=0, Explicit [
     *   ("x", Lit 10),
     *   ("x", Lit 20),
     *   ("y", Var(Toplevel ref_top)),
     *   ("r", Var(Resolved ref_prim))
     * ]) */
    qbuf_t outer;
    qbuf_code_init(&outer);
    qbuf_node(&outer, STAG_EXPR_SPLICE);
    qbuf_u8(&outer, 0U); /* depth-1 placeholder */
    qbuf_u32(&outer, 0U); /* splice_idx = 0 */
    qbuf_u32(&outer, 0U); /* splice_ty_id = 0 */
    qbuf_u8(&outer, STAG_SUBS_EXPLICIT);
    qbuf_u32(&outer, 4U);
    qbuf_str(&outer, "x"); qbuf_node(&outer, STAG_EXPR_LIT); qbuf_u8(&outer, STAG_LIT_INT); qbuf_i64(&outer, 10);
    qbuf_str(&outer, "x"); qbuf_node(&outer, STAG_EXPR_LIT); qbuf_u8(&outer, STAG_LIT_INT); qbuf_i64(&outer, 20);
    qbuf_str(&outer, "y"); qbuf_node(&outer, STAG_EXPR_VAR); qbuf_u8(&outer, STAG_VAR_TOPLEVEL); qbuf_u32(&outer, 4U);
    qbuf_str(&outer, "r"); qbuf_node(&outer, STAG_EXPR_VAR); qbuf_u8(&outer, STAG_VAR_RESOLVED); qbuf_u32(&outer, 5U);

    void *splices[] = { roots[0] };
    roots[1] = stag_rt_quote_build(rt, outer.data, outer.len, static_ptrs, splices, 1U, 0);
    qbuf_free(&outer);

    stag_rt_code_erase(rt, roots[1], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:3", expr, NULL, -1, 0U);

    /* Expected: Let "x" = 10 in Let "x_1" = 20 in Let "r" = Ref(ref_prim) in Tuple [Var "x"; Var Ref(ref_top); Var "r"] */
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LET);
    char *let1 = (char *)read_ptr_at(expr + 16);
    CHECK(stag_str_eq(read_ptr_at(let1 + 0), "x"));
    CHECK(read_ptr_at(let1 + 8) == NULL); /* Nil implicit_params */
    CHECK(read_ptr_at(let1 + 16) == NULL); /* Nil args */
    CHECK(read_u64_at(let1 + 24) == 0ULL && stag_str_eq(read_ptr_at(let1 + 32), "none")); /* Annot.none */
    CHECK(read_u64_at(let1 + 40) == STAG_LIFT_EXPR_LIT);
    CHECK(read_i64_at(let1 + 40 + 24) == 10);

    /* Inner Let 2 ("x_1" = 20) */
    CHECK(read_u64_at(let1 + 80) == STAG_LIFT_EXPR_LET);
    char *let2 = (char *)read_ptr_at(let1 + 80 + 16);
    CHECK(stag_str_eq(read_ptr_at(let2 + 0), "x_1")); /* capture-avoiding rename! */
    CHECK(read_i64_at(let2 + 40 + 24) == 20);

    /* Inner Let 3 ("r" = Ref(ref_prim)) */
    CHECK(read_u64_at(let2 + 80) == STAG_LIFT_EXPR_LET);
    char *let3 = (char *)read_ptr_at(let2 + 80 + 16);
    CHECK(stag_str_eq(read_ptr_at(let3 + 0), "r"));
    CHECK(read_u64_at(let3 + 40) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)(let3 + 40)[8] == STAG_LIFT_PATH_REF);
    CHECK(read_ptr_at(let3 + 40 + 16) == ref_prim);

    /* Body: Tuple [Var Name "x"; Var Ref(ref_top); Var Name "r"] */
    CHECK(read_u64_at(let3 + 80) == STAG_LIFT_EXPR_TUPLE);
    char *c0 = (char *)read_ptr_at(let3 + 80 + 16); CHECK(c0 != NULL);
    CHECK(read_u64_at(c0) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)c0[8] == STAG_LIFT_PATH_NAME);
    CHECK(stag_str_eq(read_ptr_at(c0 + 16), "x"));

    char *c1 = (char *)read_ptr_at(c0 + 40); CHECK(c1 != NULL);
    CHECK(read_u64_at(c1) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)c1[8] == STAG_LIFT_PATH_REF);
    CHECK(read_ptr_at(c1 + 16) == ref_top);

    char *c2 = (char *)read_ptr_at(c1 + 40); CHECK(c2 != NULL);
    CHECK(read_u64_at(c2) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)c2[8] == STAG_LIFT_PATH_NAME);
    CHECK(stag_str_eq(read_ptr_at(c2 + 16), "r"));
    CHECK(read_ptr_at(c2 + 40) == NULL); /* Nil */
  }

  /* 3. Depth-1 Implicit splice + Nested Quote at depth 2 preserving free vars */
  {
    /* Code to splice: Tuple [Free "a"; Quote (Free "a"); Free "g"; Free "z"] */
    qbuf_t inner;
    qbuf_code_init(&inner);
    qbuf_node(&inner, STAG_EXPR_TUPLE);
    qbuf_u32(&inner, 4U);
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "a");
    qbuf_node(&inner, STAG_EXPR_QUOTE);
      qbuf_u32(&inner, 0U);
      qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "a");
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "g");
    qbuf_node(&inner, STAG_EXPR_VAR); qbuf_u8(&inner, STAG_VAR_FREE); qbuf_str(&inner, "z");
    roots[0] = stag_rt_quote_build(rt, inner.data, inner.len, static_ptrs, NULL, 0U, 0);
    qbuf_free(&inner);

    /* Outer: Fun [a/10] -> Splice(idx=0, Implicit [("a", Local a/10), ("g", Toplevel ref_g)])
     * Notice inside Quote, Free "a" stays Free "a" -> so Fun's binder `a` captures
     * Free "a" and gets renamed to "a_1"! While the quoted Free "a" stays "a"! */
    qbuf_t outer;
    qbuf_code_init(&outer);
    qbuf_node(&outer, STAG_EXPR_FUN);
    qbuf_u32(&outer, 1U);
    qbuf_ident(&outer, 10ULL, "a", 1);
    qbuf_u32(&outer, 0U);
    qbuf_node(&outer, STAG_EXPR_SPLICE);
    qbuf_u8(&outer, 0U);
    qbuf_u32(&outer, 0U);
    qbuf_u32(&outer, 0U);
    qbuf_u8(&outer, STAG_SUBS_IMPLICIT);
    qbuf_u32(&outer, 2U);
    qbuf_str(&outer, "a"); qbuf_u8(&outer, 1U); qbuf_ident(&outer, 10ULL, "a", 1);
    qbuf_str(&outer, "g"); qbuf_u8(&outer, 0U); qbuf_u32(&outer, 7U);

    void *splices[] = { roots[0] };
    roots[1] = stag_rt_quote_build(rt, outer.data, outer.len, static_ptrs, splices, 1U, 0);
    qbuf_free(&outer);

    stag_rt_code_erase(rt, roots[1], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:4", expr, NULL, -1, 0U);

    /* Expected: Fun [] [("a_1", none)] -> Tuple [Var "a_1"; Quote(Var "a"); Var Ref(g); Var "z"] */
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_FUN);
    char *fun_blk = (char *)read_ptr_at(expr + 16);
    CHECK(read_ptr_at(fun_blk + 0) == NULL); /* Nil implicit_params */
    char *arg0 = (char *)read_ptr_at(fun_blk + 8);
    CHECK(stag_str_eq(read_ptr_at(arg0 + 0), "a_1"));

    CHECK(read_u64_at(fun_blk + 16) == STAG_LIFT_EXPR_TUPLE);
    char *e0 = (char *)read_ptr_at(fun_blk + 16 + 16);
    CHECK(stag_str_eq(read_ptr_at(e0 + 16), "a_1")); /* Bound local was renamed! */

    char *e1 = (char *)read_ptr_at(e0 + 40);
    CHECK(read_u64_at(e1) == STAG_LIFT_EXPR_QUOTE);
    char *qbody = (char *)read_ptr_at(e1 + 16);
    CHECK(read_u64_at(qbody) == STAG_LIFT_EXPR_VAR);
    CHECK(stag_str_eq(read_ptr_at(qbody + 16), "a")); /* Free inside depth-1 Quote stayed "a"! */

    char *e2 = (char *)read_ptr_at(e1 + 40);
    CHECK((uint8_t)e2[8] == STAG_LIFT_PATH_REF && read_ptr_at(e2 + 16) == ref_g);

    char *e3 = (char *)read_ptr_at(e2 + 40);
    CHECK((uint8_t)e3[8] == STAG_LIFT_PATH_NAME && stag_str_eq(read_ptr_at(e3 + 16), "z"));
  }

  /* 4. Annotated + Var folding (is_none=true folds, is_none=false wraps) */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    /* Outer Annotated(annot_str) around Inner Annotated(annot_int) around Var(Free "v") */
    qbuf_node(&tmpl, STAG_EXPR_ANNOTATED);
      qbuf_node(&tmpl, STAG_EXPR_ANNOTATED);
        qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_FREE); qbuf_str(&tmpl, "v");
      qbuf_annot(&tmpl, 1U); /* annot_int */
    qbuf_annot(&tmpl, 2U); /* annot_str */

    roots[0] = stag_rt_quote_deserialize(rt, tmpl.data, tmpl.len, static_ptrs);
    qbuf_free(&tmpl);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:5", expr, NULL, -1, 0U);
    /* Outer must be Annotated(Var("v", annot_int), annot_str) */
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_ANNOTATED);
    char *ann_blk = (char *)read_ptr_at(expr + 16);
    CHECK(read_u64_at(ann_blk) == STAG_LIFT_EXPR_VAR);
    CHECK(stag_str_eq(read_ptr_at(ann_blk + 16), "v"));
    CHECK(read_u64_at(ann_blk + 24) == 1ULL && stag_str_eq(read_ptr_at(ann_blk + 32), "int"));
    CHECK(read_u64_at(ann_blk + 40) == 2ULL && stag_str_eq(read_ptr_at(ann_blk + 48), "str"));
  }

  /* 5. Implicit splice in Erase: unrenamed -> None; renamed -> Some (keeping g & x->x_1) */
  {
    /* Unrenamed: Fun [x/20] -> Splice(has_code=1, Lit 0, Implicit [("g", Toplevel ref_g), ("x", Local x/20)]) */
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_FUN);
    qbuf_u32(&tmpl, 1U); qbuf_ident(&tmpl, 20ULL, "x", 1);
    qbuf_u32(&tmpl, 0U);
    qbuf_node(&tmpl, STAG_EXPR_SPLICE);
    qbuf_u8(&tmpl, 1U);
    qbuf_node(&tmpl, STAG_EXPR_LIT); qbuf_u8(&tmpl, STAG_LIT_INT); qbuf_i64(&tmpl, 0);
    qbuf_u8(&tmpl, STAG_SUBS_IMPLICIT);
    qbuf_u32(&tmpl, 2U);
    qbuf_str(&tmpl, "g");   qbuf_u8(&tmpl, 0U); qbuf_u32(&tmpl, 7U);
    qbuf_str(&tmpl, "x");   qbuf_u8(&tmpl, 1U); qbuf_ident(&tmpl, 20ULL, "x", 1);

    roots[0] = stag_rt_quote_deserialize(rt, tmpl.data, tmpl.len, static_ptrs);
    qbuf_free(&tmpl);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:6", expr, NULL, -1, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_FUN);
    char *fun_blk = (char *)read_ptr_at(expr + 16);
    CHECK(read_u64_at(fun_blk + 16) == STAG_LIFT_EXPR_SPLICE);
    char *sp_blk = (char *)read_ptr_at(fun_blk + 16 + 16);
    CHECK((uint8_t)sp_blk[40] == STAG_LIFT_OPTION_NONE);

    /* Renamed: Fun [x/19] -> Fun [x/20] -> Tuple [Var x/19; Splice(Lit 0, Implicit [("g", Toplevel ref_g), ("x", Local x/20)])] */
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_FUN);
    qbuf_u32(&tmpl, 1U); qbuf_ident(&tmpl, 19ULL, "x", 1);
    qbuf_u32(&tmpl, 0U);
      qbuf_node(&tmpl, STAG_EXPR_FUN);
      qbuf_u32(&tmpl, 1U); qbuf_ident(&tmpl, 20ULL, "x", 1);
      qbuf_u32(&tmpl, 0U);
        qbuf_node(&tmpl, STAG_EXPR_TUPLE); qbuf_u32(&tmpl, 2U);
          qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_BOUND_LOCAL); qbuf_ident(&tmpl, 19ULL, "x", 1);
          qbuf_node(&tmpl, STAG_EXPR_SPLICE);
          qbuf_u8(&tmpl, 1U);
          qbuf_node(&tmpl, STAG_EXPR_LIT); qbuf_u8(&tmpl, STAG_LIT_INT); qbuf_i64(&tmpl, 0);
          qbuf_u8(&tmpl, STAG_SUBS_IMPLICIT);
          qbuf_u32(&tmpl, 2U);
          qbuf_str(&tmpl, "g");   qbuf_u8(&tmpl, 0U); qbuf_u32(&tmpl, 7U);
          qbuf_str(&tmpl, "x");   qbuf_u8(&tmpl, 1U); qbuf_ident(&tmpl, 20ULL, "x", 1);

    roots[0] = stag_rt_quote_deserialize(rt, tmpl.data, tmpl.len, static_ptrs);
    qbuf_free(&tmpl);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:7", expr, NULL, -1, 0U);
    char *f1 = (char *)read_ptr_at(expr + 16);
    char *f2 = (char *)read_ptr_at(f1 + 16 + 16);
    char *t0 = (char *)read_ptr_at(f2 + 16 + 16);
    char *t1 = (char *)read_ptr_at(t0 + 40);
    CHECK(read_u64_at(t1) == STAG_LIFT_EXPR_SPLICE);
    char *sp = (char *)read_ptr_at(t1 + 16);
    CHECK((uint8_t)sp[40] == STAG_LIFT_OPTION_SOME);
    /* Entry 0 must be "g" -> Some (Var (Ref ref_g)) */
    char *s0 = (char *)read_ptr_at(sp + 48);
    CHECK(stag_str_eq(read_ptr_at(s0 + 0), "g"));
    CHECK((uint8_t)s0[8] == STAG_LIFT_OPTION_SOME);
    CHECK(read_u64_at(s0 + 16) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)(s0 + 16)[8] == STAG_LIFT_PATH_REF && read_ptr_at(s0 + 16 + 16) == ref_g);
    /* Entry 1 must be "x" -> Some (Var (Name "x_1")) */
    char *s1 = (char *)read_ptr_at(s0 + 56);
    CHECK(stag_str_eq(read_ptr_at(s1 + 0), "x"));
    CHECK((uint8_t)s1[8] == STAG_LIFT_OPTION_SOME);
    CHECK(read_u64_at(s1 + 16) == STAG_LIFT_EXPR_VAR);
    CHECK((uint8_t)(s1 + 16)[8] == STAG_LIFT_PATH_NAME && stag_str_eq(read_ptr_at(s1 + 16 + 16), "x_1"));
    CHECK(read_ptr_at(s1 + 56) == NULL); /* Nil */
  }

  /* 6. Match: Poly_record Bind before fields order, Or dedup, exception_cases wrapped */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    /* Match (Free "scrut") with
     * | { f = x/31; ..x/30 } -> Tuple [Free "x"; Var x/30; Var x/31]
     * | (a/32 | a/32) -> Var a/32
     * | exception (Some e/33) -> Var e/33
     */
    qbuf_node(&tmpl, STAG_EXPR_MATCH);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_FREE); qbuf_str(&tmpl, "scrut");
    qbuf_u32(&tmpl, 2U); /* 2 regular cases */
    /* Case 0: Poly_record */
    qbuf_node(&tmpl, STAG_PAT_POLY_RECORD);
    qbuf_u32(&tmpl, 1U);
    qbuf_str(&tmpl, "f"); qbuf_node(&tmpl, STAG_PAT_VAR); qbuf_ident(&tmpl, 31ULL, "x", 1);
    qbuf_u8(&tmpl, STAG_PAT_REST_BIND); qbuf_ident(&tmpl, 30ULL, "x", 1);
    qbuf_node(&tmpl, STAG_EXPR_TUPLE); qbuf_u32(&tmpl, 3U);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_FREE); qbuf_str(&tmpl, "x");
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_BOUND_LOCAL); qbuf_ident(&tmpl, 30ULL, "x", 1);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_BOUND_LOCAL); qbuf_ident(&tmpl, 31ULL, "x", 1);
    /* Case 1: Or (Var a/32, Var a/32) */
    qbuf_node(&tmpl, STAG_PAT_OR);
    qbuf_node(&tmpl, STAG_PAT_VAR); qbuf_ident(&tmpl, 32ULL, "a", 1);
    qbuf_node(&tmpl, STAG_PAT_VAR); qbuf_ident(&tmpl, 32ULL, "a", 1);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_BOUND_LOCAL); qbuf_ident(&tmpl, 32ULL, "a", 1);
    /* 1 exception case */
    qbuf_u32(&tmpl, 1U);
    qbuf_node(&tmpl, STAG_PAT_CONSTRUCT); qbuf_u32(&tmpl, 6U); qbuf_u32(&tmpl, 1U);
    qbuf_node(&tmpl, STAG_PAT_VAR); qbuf_ident(&tmpl, 33ULL, "e", 1);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_BOUND_LOCAL); qbuf_ident(&tmpl, 33ULL, "e", 1);

    /* Splice it once to verify instantiate renames Or branches to same fresh stamp! */
    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    qbuf_free(&tmpl);

    qbuf_t wrap;
    qbuf_code_init(&wrap);
    qbuf_node(&wrap, STAG_EXPR_SPLICE);
    qbuf_u8(&wrap, 0U); qbuf_u32(&wrap, 0U); qbuf_u32(&wrap, 0U);
    qbuf_u8(&wrap, STAG_SUBS_EXPLICIT); qbuf_u32(&wrap, 0U);
    void *splices[] = { roots[0] };
    roots[1] = stag_rt_quote_build(rt, wrap.data, wrap.len, static_ptrs, splices, 1U, 0);
    qbuf_free(&wrap);

    stag_rt_code_erase(rt, roots[1], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:8", expr, NULL, -1, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_MATCH);
    char *m = (char *)read_ptr_at(expr + 16);
    /* Arm 0: Poly_record: rest gets x_1, field f gets x_2! */
    char *a0 = (char *)read_ptr_at(m + 40);
    CHECK((uint8_t)a0[0] == STAG_LIFT_PAT_POLY_RECORD);
    CHECK((uint8_t)a0[24] == STAG_LIFT_PAT_REST_BIND);
    CHECK(stag_str_eq(read_ptr_at(a0 + 32), "x_1")); /* Bind came BEFORE fields! */
    char *fp0 = (char *)read_ptr_at(a0 + 16);
    CHECK(stag_str_eq(read_ptr_at(fp0 + 0), "f"));
    CHECK((uint8_t)fp0[8] == STAG_LIFT_PAT_VAR && stag_str_eq(read_ptr_at(fp0 + 8 + 16), "x_2"));

    /* Arm 1: Or (Var "a", Var "a") -> Var "a" */
    char *a1 = (char *)read_ptr_at(a0 + 80);
    CHECK((uint8_t)a1[0] == STAG_LIFT_PAT_OR);
    char *or_blk = (char *)read_ptr_at(a1 + 16);
    CHECK((uint8_t)or_blk[0] == STAG_LIFT_PAT_VAR && stag_str_eq(read_ptr_at(or_blk + 16), "a"));
    CHECK((uint8_t)or_blk[40] == STAG_LIFT_PAT_VAR && stag_str_eq(read_ptr_at(or_blk + 40 + 16), "a"));

    /* Arm 2: Exception (Construct (Ref Some, [Var "e"])) -> Var "e" */
    char *a2 = (char *)read_ptr_at(a1 + 80);
    CHECK((uint8_t)a2[0] == STAG_LIFT_PAT_EXCEPTION);
    char *exc_p = (char *)read_ptr_at(a2 + 16);
    CHECK((uint8_t)exc_p[0] == STAG_LIFT_PAT_CONSTRUCT);
    CHECK((uint8_t)exc_p[8] == STAG_LIFT_PATH_REF && read_ptr_at(exc_p + 16) == ref_ctor);
    CHECK(read_ptr_at(a2 + 80) == NULL); /* Nil */
  }

  /* 7. Outer Persistent_local renaming in quote_build (level <= current level) */
  {
    /* Fun [p/50] -> Tuple [Persistent_local(p/50, lvl=0); Persistent_local(p/50, lvl=0)]
     * Build at level=0: persistent p/50 gets renamed to fresh stamp >= 2^40,
     * which differs from Fun's binder p/50. Let's verify using build at level=-1
     * (no rename -> bound by Fun!) vs build at level=0 (renamed -> unbound!). */
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_FUN);
    qbuf_u32(&tmpl, 1U); qbuf_ident(&tmpl, 50ULL, "p", 0);
    qbuf_u32(&tmpl, 0U);
    qbuf_node(&tmpl, STAG_EXPR_VAR);
    qbuf_u8(&tmpl, STAG_VAR_PERSISTENT_LOCAL);
    qbuf_ident(&tmpl, 50ULL, "p", 0);

    /* At level=-1: ident.level (0) > level (-1), so NOT renamed; matches Fun's p/50! */
    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, -1);
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:9", expr, NULL, -1, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_FUN);

    /* Now build a pair of persistent locals (lvl=0) at level=0 inside a quote:
     * verify both occurrences receive the SAME fresh stamp (>= 2^40) by checking
     * they're memoized (no crash, valid handle). */
    qbuf_free(&tmpl);
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_TUPLE); qbuf_u32(&tmpl, 2U);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_PERSISTENT_LOCAL); qbuf_ident(&tmpl, 50ULL, "p", 0);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_PERSISTENT_LOCAL); qbuf_ident(&tmpl, 50ULL, "p", 0);
    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    CHECK(roots[0] != NULL);
    qbuf_free(&tmpl);
  }

  /* 8. At_offset erases to Addr(At_offset(Deref ptr, off)). */
  {
    qbuf_t tmpl;
    /* Pointer-level: At_offset(Free "ptr", Free "off") */
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_AT_OFFSET);
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_FREE); qbuf_str(&tmpl, "ptr");
    qbuf_node(&tmpl, STAG_EXPR_VAR); qbuf_u8(&tmpl, STAG_VAR_FREE); qbuf_str(&tmpl, "off");

    roots[2] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    stag_rt_code_erase(rt, roots[2], ldesc.data, ldesc.len, layout_static_ptrs,
                       "t.stag:11", expr, NULL, -1, 0U);
    /* Erases to Addr(At_offset(Deref(Var "ptr"), Var "off")) */
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_ADDR);
    char *addr_inner = (char *)read_ptr_at(expr + 16);
    CHECK(read_u64_at(addr_inner) == STAG_LIFT_EXPR_AT_OFFSET);
    char *at_pair = (char *)read_ptr_at(addr_inner + 16);
    CHECK(read_u64_at(at_pair) == STAG_LIFT_EXPR_DEREF);
    char *deref_inner = (char *)read_ptr_at(at_pair + 16);
    CHECK(read_u64_at(deref_inner) == STAG_LIFT_EXPR_VAR);
    CHECK(stag_str_eq(read_ptr_at(deref_inner + 16), "ptr"));
    CHECK(read_u64_at(at_pair + 40) == STAG_LIFT_EXPR_VAR);
    CHECK(stag_str_eq(read_ptr_at(at_pair + 40 + 16), "off"));

    void *ser_ptr = NULL;
    roots[3] = stag_rt_code_erase_run(rt, roots[2], "t.stag:11", &ser_ptr);
    CHECK(stag_string_len(ser_ptr) > 0U);
    CHECK((uint8_t)stag_string_data(ser_ptr)[RUN_BODY + 0U] == STAG_EXPR_AT_OFFSET);
    qbuf_free(&tmpl);

  }

  /* Cleanup & verify GC sweep + stag_rt_destroy free all C ASTs with zero leaks */
  stag_rt_shadow_pop_frame(rt);
  for (int i = 0; i < 12; i++) {
    roots[i] = NULL;
  }
  stag_rt_shadow_pop(rt, 12U);
  stag_rt_gc_collect(rt);
  CHECK(stag_quote_live_ast_count() == 0ULL);
  check_rt_invariants_ok(rt, "quote build & erase after sweep");

  qbuf_free(&ldesc);
  stag_rt_destroy(rt);
  CHECK(stag_quote_live_ast_count() == 0ULL);
  printf("quote build & erase: ok\n");
}

static void test_quote_gc_stress_and_finalizers(void) {
  CHECK(stag_quote_live_ast_count() == 0ULL);

  /* Aggressive GC: collect on every single allocation! */
  stag_rt_t *rt = stag_rt_create();
  stag_rt_set_gc_config(rt, 0U, 0U);

  qbuf_t ldesc;
  build_test_layout_desc(&ldesc);

  void *annot_none = make_static_annot(rt, 0ULL, "none");
  STATIC_PTRS(static_ptrs, annot_none);
  void *layout_static_ptrs[] = { annot_none };

  /* Template 1: Free "x" */
  qbuf_t t_free;
  qbuf_code_init(&t_free);
  qbuf_node(&t_free, STAG_EXPR_VAR);
  qbuf_u8(&t_free, STAG_VAR_FREE);
  qbuf_str(&t_free, "x");

  /* Template 2: App (Splice(0, Explicit [("x", Lit 1)]), Splice(1, Explicit [("x", Lit 2)])) */
  qbuf_t t_app;
  qbuf_code_init(&t_app);
  qbuf_node(&t_app, STAG_EXPR_APP);
  qbuf_node(&t_app, STAG_EXPR_SPLICE); qbuf_u8(&t_app, 0U); qbuf_u32(&t_app, 0U); qbuf_u32(&t_app, 0U);
  qbuf_u8(&t_app, STAG_SUBS_EXPLICIT); qbuf_u32(&t_app, 1U);
  qbuf_str(&t_app, "x"); qbuf_node(&t_app, STAG_EXPR_LIT); qbuf_u8(&t_app, STAG_LIT_INT); qbuf_i64(&t_app, 1);
  qbuf_node(&t_app, STAG_EXPR_SPLICE); qbuf_u8(&t_app, 0U); qbuf_u32(&t_app, 1U); qbuf_u32(&t_app, 0U);
  qbuf_u8(&t_app, STAG_SUBS_EXPLICIT); qbuf_u32(&t_app, 1U);
  qbuf_str(&t_app, "x"); qbuf_node(&t_app, STAG_EXPR_LIT); qbuf_u8(&t_app, STAG_LIT_INT); qbuf_i64(&t_app, 2);

  void **roots = stag_rt_shadow_push(rt, 6U);
  roots[0] = stag_rt_quote_build(rt, t_free.data, t_free.len, static_ptrs, NULL, 0U, 0);

  for (int iter = 0; iter < 5; iter++) {
    void *splices[2] = { roots[0], roots[0] };
    roots[1] = stag_rt_quote_build(rt, t_app.data, t_app.len, static_ptrs, splices, 2U, 0);
    roots[0] = roots[1];
    roots[1] = NULL;
    check_rt_invariants_ok(rt, "quote GC stress build iter");
  }

  /* Erase the nested spliced code while GC runs on every allocation! */
  char *expr = (char *)stag_rt_shadow_push_frame(
      rt, stag_header_inline_bitmap(5U, 0x14ULL, STAG_COLOR_UNMARKED));
  stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                     "stress.stag:1", expr, NULL, -1, 0U);
  CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_APP);
  check_rt_invariants_ok(rt, "quote GC stress after erase");

  /* Keep roots[0] alive across stag_rt_destroy to verify destroy finalizes live handles! */
  CHECK(stag_quote_live_ast_count() > 0ULL);
  stag_rt_shadow_pop_frame(rt);
  stag_rt_shadow_pop(rt, 6U);
  stag_rt_destroy(rt);
  CHECK(stag_quote_live_ast_count() == 0ULL);

  /* Verify pre-registered custom handle finalizer is NOT overwritten! */
  stag_rt_t *rt2 = stag_rt_create();
  handle_log_t custom_log;
  memset(&custom_log, 0, sizeof(custom_log));
  stag_rt_set_handle_finalizer(rt2, record_handle_finalizer, &custom_log);
  void **r2 = stag_rt_shadow_push(rt2, 1U);
  r2[0] = stag_rt_quote_build(rt2, t_free.data, t_free.len, static_ptrs, NULL, 0U, 0);
  CHECK(r2[0] != NULL);
  void *other_h = stag_rt_gc_alloc(rt2, stag_header_handle(0U));
  ((uint64_t *)other_h)[0] = 777ULL;
  stag_rt_gc_collect(rt2);
  /* Custom finalizer was called for other_h (not overwritten by stag_rt_quote_build). */
  CHECK(custom_log.count == 1U);
  CHECK(custom_log.ids[0] == 777ULL && custom_log.blocks[0] == other_h);
  /* Now clear custom finalizer and let a fresh quote_build register the quote
   * finalizer so r2[0]'s AST is cleanly freed on stag_rt_destroy(rt2). */
  stag_rt_set_handle_finalizer(rt2, NULL, NULL);
  (void)stag_rt_quote_build(rt2, t_free.data, t_free.len, static_ptrs, NULL, 0U, 0);
  stag_rt_shadow_pop(rt2, 1U);
  stag_rt_destroy(rt2);
  CHECK(stag_quote_live_ast_count() == 0ULL);

  qbuf_free(&t_free);
  qbuf_free(&t_app);
  qbuf_free(&ldesc);
  printf("quote gc stress & finalizers: ok\n");
}

static void test_quote_viewpoint_erase(void) {
  CHECK(stag_quote_live_ast_count() == 0ULL);

  /* Stress refcount handling on LIFT_NODE_SEALED_EXPR with aggressive GC. */
  stag_rt_t *rt = stag_rt_create();
  stag_rt_set_gc_config(rt, 0U, 0U);

  qbuf_t ldesc;
  build_test_layout_desc(&ldesc);

  void *annot_none = make_static_annot(rt, 0ULL, "none");
  STATIC_PTRS(static_ptrs, annot_none);
  void *layout_static_ptrs[] = { annot_none };

  void **roots = stag_rt_shadow_push(rt, 4U);
  char *expr = (char *)stag_rt_shadow_push_frame(
      rt, stag_header_inline_bitmap(5U, 0x14ULL, STAG_COLOR_UNMARKED));

  /* Seal table: sealed_vps = [10], sealed_pairs = [(11, 5)] */
  qbuf_t seal_tbl;
  qbuf_init(&seal_tbl);
  qbuf_u32(&seal_tbl, 1U);
  qbuf_u32(&seal_tbl, 10U);
  qbuf_u32(&seal_tbl, 1U);
  qbuf_u32(&seal_tbl, 11U);
  qbuf_u32(&seal_tbl, 5U);

  /* Empty seal table (e.g. caller inside the seal) */
  qbuf_t empty_tbl;
  qbuf_init(&empty_tbl);
  qbuf_u32(&empty_tbl, 0U);
  qbuf_u32(&empty_tbl, 0U);

  /* 1. Unsealed VIEWPOINT(vp=12, ty=0) -> transparent */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_VIEWPOINT);
    qbuf_u32(&tmpl, 12U);
    qbuf_u32(&tmpl, 0U);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_INT);
    qbuf_i64(&tmpl, 42);

    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:1", expr, seal_tbl.data, 99, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);
    qbuf_free(&tmpl);
  }

  /* 2. Unconditionally sealed VIEWPOINT(vp=10, ty=0): Sealed with seal_tbl, Lit with empty_tbl */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_VIEWPOINT);
    qbuf_u32(&tmpl, 10U);
    qbuf_u32(&tmpl, 0U);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_INT);
    qbuf_i64(&tmpl, 42);

    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:2a", expr, seal_tbl.data, 99, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_SEALED);
    CHECK(read_ptr_at(expr + 16) != NULL);
    check_rt_invariants_ok(rt, "viewpoint sealed outside");

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:2b", expr, empty_tbl.data, 10, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);

    qbuf_free(&tmpl);
  }

  /* 3. Code built in viewpoint 11, sealed via root_ty_id=5, transparent via
   * root_ty_id=6 */
  {
    qbuf_t tmpl;
    qbuf_init(&tmpl);
    qbuf_code_header(&tmpl, 0U);
    qbuf_code_origin(&tmpl, 11U);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_INT);
    qbuf_i64(&tmpl, 7);

    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:3a", expr, seal_tbl.data, 99, 5U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_SEALED);
    CHECK(read_ptr_at(expr + 16) != NULL);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:3b", expr, seal_tbl.data, 99, 6U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);

    /* 4. A splice puts the code built in viewpoint 11 in VIEWPOINT(vp=11,
     * ty=splice_ty_id 5), inside App(Lit 1, splice) of code built in 12 */
    qbuf_t outer;
    qbuf_init(&outer);
    qbuf_code_header(&outer, 0U);
    qbuf_code_origin(&outer, 12U);
    qbuf_node(&outer, STAG_EXPR_APP);
    qbuf_node(&outer, STAG_EXPR_LIT);
    qbuf_u8(&outer, STAG_LIT_INT);
    qbuf_i64(&outer, 1);
    qbuf_node(&outer, STAG_EXPR_SPLICE);
    qbuf_u8(&outer, 0U);
    qbuf_u32(&outer, 0U); /* splice_idx */
    qbuf_u32(&outer, 5U); /* splice_ty_id */
    qbuf_u8(&outer, STAG_SUBS_EXPLICIT);
    qbuf_u32(&outer, 0U);

    void *splices[] = { roots[0] };
    roots[1] = stag_rt_quote_build(rt, outer.data, outer.len, static_ptrs, splices, 1U, 0);

    /* The outer code (vp=12) is transparent, the spliced leaf (vp=11, ty=5)
     * sealed. */
    stag_rt_code_erase(rt, roots[1], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:4a", expr, seal_tbl.data, 99, 6U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_APP);
    char *pair_blk = (char *)read_ptr_at(expr + 16);
    CHECK(read_u64_at(pair_blk) == STAG_LIFT_EXPR_LIT);
    CHECK(read_u64_at(pair_blk + 40) == STAG_LIFT_EXPR_SEALED);
    CHECK(read_ptr_at(pair_blk + 40 + 16) != NULL);
    check_rt_invariants_ok(rt, "runtime spliced viewpoint sealed");

    /* Written for a run, the code keeps its viewpoint (12), and the splice its
     * VIEWPOINT node (the outer code's instance and the spliced one's). */
    void *ser = NULL;
    roots[2] = stag_rt_code_erase_run(rt, roots[1], "vp.stag:4b", &ser);
    const uint8_t *ser_bytes = (const uint8_t *)stag_string_data(ser);
    uint32_t ser_vp = 0;
    memcpy(&ser_vp, ser_bytes + RUN_BODY_OF(2U) - TEST_LOC_BYTES - 4U,
           sizeof(ser_vp));
    CHECK(ser_vp == 12U);
    CHECK(ser_bytes[RUN_BODY_OF(2U)] == STAG_EXPR_APP);
    CHECK(ser_bytes[RUN_BODY_OF(2U) + NODE + NODE + 1U + 8U] ==
          STAG_EXPR_VIEWPOINT);

    qbuf_free(&outer);
    qbuf_free(&tmpl);
  }

  /* 5. Incremental JIT seal registration (stag_rt_quote_register_seals) */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_VIEWPOINT);
    qbuf_u32(&tmpl, 20U);
    qbuf_u32(&tmpl, 8U);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_INT);
    qbuf_i64(&tmpl, 99);

    roots[0] = stag_rt_quote_build(rt, tmpl.data, tmpl.len, static_ptrs, NULL, 0U, 0);

    /* Before registration: transparent */
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:5a", expr, NULL, 7, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);

    /* Register (caller_vp=7, code_vp=20, ty_id=8) */
    qbuf_t delta;
    qbuf_init(&delta);
    qbuf_u32(&delta, 7U);
    qbuf_u32(&delta, 20U);
    qbuf_u32(&delta, 8U);
    stag_rt_quote_register_seals(rt, delta.data, 1U);

    /* Caller 7 now sees Sealed; caller 9 still sees Lit */
    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:5b", expr, NULL, 7, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_SEALED);
    CHECK(read_ptr_at(expr + 16) != NULL);

    stag_rt_code_erase(rt, roots[0], ldesc.data, ldesc.len, layout_static_ptrs,
                       "vp.stag:5c", expr, NULL, 9, 0U);
    CHECK(read_u64_at(expr) == STAG_LIFT_EXPR_LIT);

    qbuf_free(&delta);
    qbuf_free(&tmpl);
  }

  for (int i = 0; i < 4; i++) {
    roots[i] = NULL;
  }
  stag_rt_shadow_pop_frame(rt);
  stag_rt_shadow_pop(rt, 4U);
  stag_rt_gc_collect(rt);
  CHECK(stag_quote_live_ast_count() == 0ULL);
  check_rt_invariants_ok(rt, "viewpoint erase after sweep");

  qbuf_free(&seal_tbl);
  qbuf_free(&empty_tbl);
  stag_rt_destroy(rt);
  CHECK(stag_quote_live_ast_count() == 0ULL);

  /* 6. Extra seals must be cleared across runtime shutdown/re-init (default rt) */
  {
    qbuf_t tmpl;
    qbuf_code_init(&tmpl);
    qbuf_node(&tmpl, STAG_EXPR_VIEWPOINT);
    qbuf_u32(&tmpl, 20U);
    qbuf_u32(&tmpl, 8U);
    qbuf_node(&tmpl, STAG_EXPR_LIT);
    qbuf_u8(&tmpl, STAG_LIT_INT);
    qbuf_i64(&tmpl, 99);

    qbuf_t delta;
    qbuf_init(&delta);
    qbuf_u32(&delta, 7U);
    qbuf_u32(&delta, 20U);
    qbuf_u32(&delta, 8U);

    stag_rt_init(0, NULL);
    {
      void **r = stag_shadow_push(1U);
      char *e = (char *)stag_shadow_push_frame(
          stag_header_inline_bitmap(5U, 0x14ULL, STAG_COLOR_UNMARKED));
      r[0] = stag_quote_build(tmpl.data, tmpl.len, NULL, NULL, 0U, 0);
      stag_quote_register_seals(delta.data, 1U);
      stag_code_erase(r[0], ldesc.data, ldesc.len, NULL, "vp.stag:6a", e,
                      NULL, 7, 0U);
      CHECK(read_u64_at(e) == STAG_LIFT_EXPR_SEALED);
      stag_shadow_pop_frame();
      stag_shadow_pop(1U);
    }
    stag_rt_shutdown();
    CHECK(stag_quote_live_ast_count() == 0ULL);

    /* Fresh default runtime must NOT inherit stale extra seals from prior run! */
    stag_rt_init(0, NULL);
    {
      void **r = stag_shadow_push(1U);
      char *e = (char *)stag_shadow_push_frame(
          stag_header_inline_bitmap(5U, 0x14ULL, STAG_COLOR_UNMARKED));
      r[0] = stag_quote_build(tmpl.data, tmpl.len, NULL, NULL, 0U, 0);
      stag_code_erase(r[0], ldesc.data, ldesc.len, NULL, "vp.stag:6b", e,
                      NULL, 7, 0U);
      CHECK(read_u64_at(e) == STAG_LIFT_EXPR_LIT);
      stag_shadow_pop_frame();
      stag_shadow_pop(1U);
    }
    stag_rt_shutdown();
    CHECK(stag_quote_live_ast_count() == 0ULL);

    qbuf_free(&delta);
    qbuf_free(&tmpl);
  }

  qbuf_free(&ldesc);
  printf("quote viewpoint erase: ok\n");
}

static void build_capture_var_tmpl(qbuf_t *buf, const char *name) {
  qbuf_init(buf);
  qbuf_code_header(buf, 1U);
  qbuf_u8(buf, STAG_CAPTURE_PLAIN);
  qbuf_str(buf, name);
  qbuf_i32(buf, 0);
  qbuf_u32(buf, 0U); /* type: instance */
  qbuf_u32(buf, 0U); /* and entry */
  qbuf_u32(buf, 0U); /* binding mode */
  qbuf_u32(buf, 8U); /* total bytes (1 ptr) */
  qbuf_u32(buf, 1U); /* bitmap words */
  qbuf_u64(buf, 1ULL); /* bit 0 = ptr */
  qbuf_code_origin(buf, STAG_NO_VIEWPOINT);
  qbuf_node(buf, STAG_EXPR_VAR);
  qbuf_u8(buf, STAG_VAR_CAPTURE);
  qbuf_u32(buf, 0U);
}

static void test_capture_root_pool_and_exn_abi(void) {
  /* Verify stag_exn_frame_t unified 512-byte layout. */
  CHECK(sizeof(stag_exn_frame_t) == 512U);
  CHECK(offsetof(stag_exn_frame_t, env) == 0U);
  CHECK(offsetof(stag_exn_frame_t, shadow_frame) == 472U);
  CHECK(offsetof(stag_exn_frame_t, region_mark) == 480U);
  CHECK(offsetof(stag_exn_frame_t, region_depth) == 488U);
  CHECK(offsetof(stag_exn_frame_t, region_pos) == 496U);
  CHECK(offsetof(stag_exn_frame_t, prev) == 504U);

  qbuf_t tmpl;
  build_capture_var_tmpl(&tmpl, "x");

  /* 1. Default runtime shutdown + re-init must register capture root slots
   *    on the fresh runtime (reused slots must not become unregistered). */
  stag_rt_init(0, NULL);
  {
    void **roots = stag_shadow_push(2U);
    roots[0] = stag_string_alloc("first-rt-capture", 16U);
    void *srcs[1] = {&roots[0]};
    roots[1] = stag_quote_build_captured(tmpl.data, tmpl.len, NULL, NULL, 0U, 0,
                                         srcs, 1U);
    roots[0] = NULL; /* Only reachable via capture root slot now. */
    stag_gc_collect();
    CHECK(stag_gc_check_invariants() == NULL);
    stag_shadow_pop(2U);
    stag_gc_collect(); /* Finalizes handle -> frees capture slot. */
    CHECK(stag_quote_live_ast_count() == 0ULL);
  }
  stag_rt_shutdown();

  stag_rt_init(0, NULL);
  {
    stag_gc_set_config(0U, 0U);
    void **roots = stag_shadow_push(3U);
    roots[0] = stag_string_alloc("second-rt-capture", 17U);
    void *srcs[1] = {&roots[0]};
    roots[1] = stag_quote_build_captured(tmpl.data, tmpl.len, NULL, NULL, 0U, 0,
                                         srcs, 1U);
    /* Drop direct root to the string; capture root slot must keep it alive. */
    roots[0] = NULL;
    for (int i = 0; i < 4; i++) {
      (void)stag_string_alloc("garbage-to-force-sweep", 22U);
      stag_gc_collect();
      CHECK(stag_gc_check_invariants() == NULL);
    }
    void *caps = stag_code_erase_run(roots[1], "test.stag:1", &roots[2]);
    CHECK(caps != NULL);
    void *box = ((void **)caps)[1];
    CHECK(stag_heap_owns(box));
    void *captured_str = ((void **)box)[0];
    CHECK(stag_heap_owns(captured_str));
    CHECK(stag_string_len(captured_str) == 17U);
    CHECK(memcmp(stag_string_data(captured_str), "second-rt-capture", 17U) == 0);
    stag_shadow_pop(3U);
  }
  stag_rt_shutdown();
  CHECK(stag_quote_live_ast_count() == 0ULL);

  /* 2. Two simultaneous stag_rt_t instances with >64 captures (multi-chunk). */
  stag_rt_t *rt1 = stag_rt_create();
  stag_rt_t *rt2 = stag_rt_create();
  enum { N_MULTI = 80 };
  void **r1 = stag_rt_shadow_push(rt1, N_MULTI + 1U);
  void **r2 = stag_rt_shadow_push(rt2, N_MULTI + 2U);
  for (size_t i = 0; i < N_MULTI; i++) {
    char msg1[32], msg2[32];
    int n1 = snprintf(msg1, sizeof(msg1), "rt1-val-%zu", i);
    int n2 = snprintf(msg2, sizeof(msg2), "rt2-val-%zu", i);
    r1[N_MULTI] = stag_rt_string_alloc(rt1, msg1, (size_t)n1);
    r2[N_MULTI] = stag_rt_string_alloc(rt2, msg2, (size_t)n2);
    void *srcs1[1] = {&r1[N_MULTI]};
    void *srcs2[1] = {&r2[N_MULTI]};
    r1[i] = stag_rt_quote_build_captured(rt1, tmpl.data, tmpl.len, NULL, NULL,
                                         0U, 0, srcs1, 1U);
    r2[i] = stag_rt_quote_build_captured(rt2, tmpl.data, tmpl.len, NULL, NULL,
                                         0U, 0, srcs2, 1U);
    r1[N_MULTI] = NULL;
    r2[N_MULTI] = NULL;
  }
  /* Destroy rt1 completely; rt2's capture roots and GC must remain unaffected. */
  stag_rt_shadow_pop(rt1, N_MULTI + 1U);
  stag_rt_destroy(rt1);

  stag_rt_gc_collect(rt2);
  CHECK(stag_rt_gc_check_invariants(rt2) == NULL);
  for (size_t i = 0; i < N_MULTI; i++) {
    char expected[32];
    int n = snprintf(expected, sizeof(expected), "rt2-val-%zu", i);
    void *caps = stag_rt_code_erase_run(rt2, r2[i], "test.stag:2", &r2[N_MULTI + 1U]);
    void *box = ((void **)caps)[1];
    CHECK(stag_rt_heap_is_live(rt2, box));
    void *captured_str = ((void **)box)[0];
    CHECK(stag_rt_heap_is_live(rt2, captured_str));
    uint64_t h = stag_header_load(captured_str);
    CHECK(stag_header_kind(h) == STAG_KIND_BYTES);
    CHECK(stag_header_bytes_len(h) == (uint64_t)n);
    CHECK(memcmp(captured_str, expected, (size_t)n) == 0);
  }
  stag_rt_shadow_pop(rt2, N_MULTI + 2U);
  stag_rt_destroy(rt2);
  CHECK(stag_quote_live_ast_count() == 0ULL);

  qbuf_free(&tmpl);
  printf("capture root pool & exn abi: ok\n");
}

/* =========================================================================
 * Main & Subcommand Modes (for Cram CLI/IO/Exit Tests)
 * ========================================================================= */

/* =========================================================================
 * 17. Mixed Layout GC: Inline_bitmap, Desc_fixed, Desc_array, Mixed Frames,
 *     Mixed Globals, Mixed Data-Stack Blocks, Descriptor Interning
 * ========================================================================= */

static void test_mixed_layout_gc(void) {
  stag_rt_t *rt = stag_rt_create();
  stag_rt_set_gc_config(rt, 100U, 1024U);

  /* 1. Descriptor interning deduplication. */
  uint64_t bm_fixed[2] = { (UINT64_C(1) << 1) | (UINT64_C(1) << 63), UINT64_C(1) << 6 };
  const stag_type_desc_t *td1 = stag_rt_intern_type_desc(rt, 80U, 71U, bm_fixed);
  const stag_type_desc_t *td2 = stag_rt_intern_type_desc(rt, 80U, 71U, bm_fixed);
  CHECK(td1 == td2);
  CHECK(td1->size_words == 80U && td1->ptrdata_words == 71U);

  uint64_t bm_arr[1] = { UINT64_C(0x5) }; /* words 0 and 2 are ptrs; word 1 is scalar */
  const stag_array_desc_t *ad1 = stag_rt_intern_array_desc(rt, 24U, 3U, bm_arr);
  const stag_array_desc_t *ad2 = stag_rt_intern_array_desc(rt, 24U, 3U, bm_arr);
  CHECK(ad1 == ad2);
  CHECK(ad1->elem_bytes == 24U && ad1->elem_ptrdata_words == 3U);

  /* Growing either table must preserve the descriptors already handed out. */
  for (uint32_t i = 1U; i <= 64U; i++) {
    CHECK(stag_rt_intern_type_desc(rt, i, 0U, NULL)->size_words == i);
    CHECK(stag_rt_intern_array_desc(rt, i, 0U, NULL)->elem_bytes == i);
  }
  CHECK(stag_rt_intern_type_desc(rt, 80U, 71U, bm_fixed) == td1);
  CHECK(stag_rt_intern_array_desc(rt, 24U, 3U, bm_arr) == ad1);

  /* 2. Inline_bitmap up to 50 words (max inline size):
   *    words 0, 25, 49 are pointers; all other words hold arbitrary scalars
   *    (including fake addresses pointing into dead memory!). */
  uint64_t bm50 = (UINT64_C(1) << 0) | (UINT64_C(1) << 25) | (UINT64_C(1) << 49);
  uint64_t h50 = stag_header_inline_bitmap(50U, bm50, STAG_COLOR_UNMARKED);
  void *frame50 = stag_rt_shadow_push_frame(rt, h50);
  void *s0 = stag_rt_string_alloc(rt, "w0", 2U);
  ((void **)frame50)[0] = s0;
  void *s25 = stag_rt_string_alloc(rt, "w25", 3U);
  ((void **)frame50)[25] = s25;
  void *s49 = stag_rt_string_alloc(rt, "w49", 3U);
  ((void **)frame50)[49] = s49;

  /* Allocate a 50-word Inline_bitmap heap block and root it in word 0. */
  void *blk50 = stag_rt_gc_alloc(rt, h50);
  ((void **)blk50)[0] = s0;
  ((void **)blk50)[25] = s25;
  ((void **)blk50)[49] = s49;
  /* Fill scalar word 1 with a bit pattern of an unreachable heap block to verify
   * GC does NOT scan scalar words. */
  void *unrooted = stag_rt_string_alloc(rt, "must-be-freed", 13U);
  ((uint64_t *)blk50)[1] = (uint64_t)(uintptr_t)unrooted;
  ((uint64_t *)frame50)[1] = (uint64_t)(uintptr_t)unrooted;
  /* Root blk50 via an interior pointer at byte offset 49*8! */
  ((void **)frame50)[0] = (char *)blk50 + (49U * 8U);
  ((void **)frame50)[25] = NULL;
  ((void **)frame50)[49] = NULL;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, blk50));
  CHECK(stag_rt_heap_is_live(rt, s0));
  CHECK(stag_rt_heap_is_live(rt, s25));
  CHECK(stag_rt_heap_is_live(rt, s49));
  CHECK(!stag_rt_heap_is_live(rt, unrooted));
  CHECK(((uint64_t *)blk50)[1] == (uint64_t)(uintptr_t)unrooted);
  check_rt_invariants_ok(rt, "inline_bitmap 50 words + mixed shadow frame");

  /* 3. Desc_fixed (> 50 words = 80 words, ptrs at words 1, 63, 70). */
  uint64_t h80 = stag_header_desc_fixed(td1, STAG_COLOR_UNMARKED);
  void *frame80 = stag_rt_shadow_push_frame(rt, h80);
  void *d_s1 = stag_rt_string_alloc(rt, "d1", 2U);
  ((void **)frame80)[1] = d_s1;
  void *d_s63 = stag_rt_string_alloc(rt, "d63", 3U);
  ((void **)frame80)[63] = d_s63;
  void *d_s70 = stag_rt_string_alloc(rt, "d70", 3U);
  ((void **)frame80)[70] = d_s70;

  void *blk80 = stag_rt_gc_alloc(rt, h80);
  ((void **)blk80)[1] = d_s1;
  ((void **)blk80)[63] = d_s63;
  ((void **)blk80)[70] = d_s70;
  ((uint64_t *)blk80)[0] = 0xDEADBEEF12345678ULL;
  ((uint64_t *)blk80)[79] = 0xCAFEBABE87654321ULL;
  ((void **)frame80)[1] = (char *)blk80 + (79U * 8U); /* interior ptr at last word */
  ((void **)frame80)[63] = NULL;
  ((void **)frame80)[70] = NULL;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, blk80));
  CHECK(stag_rt_heap_is_live(rt, d_s1));
  CHECK(stag_rt_heap_is_live(rt, d_s63));
  CHECK(stag_rt_heap_is_live(rt, d_s70));
  CHECK(stag_rt_heap_block_start(rt, (char *)blk80 + (79U * 8U)) == blk80);
  CHECK(stag_rt_heap_block_start(rt, (char *)blk80 + (80U * 8U)) == NULL);
  check_rt_invariants_ok(rt, "desc_fixed 80 words + desc_fixed shadow frame");

  /* 4. Desc_array (dynamic mixed array: capacity=5, elem_bytes=24, ptrs at words 0 & 2). */
  void *arr = stag_rt_gc_alloc_array(rt, ad1, 5ULL);
  CHECK(((uint64_t *)arr)[0] == 5ULL);
  CHECK(stag_header_kind(stag_header_load(arr)) == STAG_KIND_DESC_ARRAY);
  CHECK(stag_block_size_words(arr, stag_header_load(arr)) == 1ULL + (5ULL * 3ULL));
  /* Interior pointer at very last byte of array maps back to arr; one past returns NULL. */
  CHECK(stag_rt_heap_block_start(rt, (char *)arr + (16U * 8U) - 1U) == arr);
  CHECK(stag_rt_heap_block_start(rt, (char *)arr + (16U * 8U)) == NULL);

  void *arr_elems[10];
  ((void **)frame80)[63] = arr;
  for (int i = 0; i < 5; i++) {
    char buf[16];
    snprintf(buf, sizeof(buf), "a%d", i);
    void *p0 = stag_rt_string_alloc(rt, buf, strlen(buf));
    void *p2 = stag_rt_string_alloc(rt, buf, strlen(buf));
    arr_elems[i * 2] = p0;
    arr_elems[i * 2 + 1] = p2;
    char *elem = (char *)arr + 8U + (size_t)i * 24U;
    ((void **)elem)[0] = p0;
    ((uint64_t *)elem)[1] = 0x100000ULL + (uint64_t)i; /* untraced scalar word! */
    ((void **)elem)[2] = p2;
  }
  /* Empty Desc_array (capacity=0): 1 word (capacity=0). */
  void *empty_arr = stag_rt_gc_alloc_array(rt, ad1, 0ULL);
  CHECK(((uint64_t *)empty_arr)[0] == 0ULL);
  CHECK(stag_block_size_words(empty_arr, stag_header_load(empty_arr)) == 1ULL);
  ((void **)frame80)[70] = empty_arr;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, arr));
  CHECK(stag_rt_heap_is_live(rt, empty_arr));
  for (int i = 0; i < 10; i++) {
    CHECK(stag_rt_heap_is_live(rt, arr_elems[i]));
  }
  check_rt_invariants_ok(rt, "desc_array live");

  /* 5. Mixed global roots (Inline_bitmap + Desc_fixed). */
  uint64_t g_buf[4] = {0, 0, 0, 0};
  uint64_t g_desc = stag_header_inline_bitmap(4U, UINT64_C(0xA), STAG_COLOR_UNMARKED); /* words 1, 3 */
  stag_rt_register_global_roots_desc(rt, g_buf, g_desc);
  void *g_s1 = stag_rt_string_alloc(rt, "glob1", 5U);
  void *g_s3 = stag_rt_string_alloc(rt, "glob3", 5U);
  void *g_dead = stag_rt_string_alloc(rt, "glob-scalar-not-root", 20U);
  g_buf[0] = (uint64_t)(uintptr_t)g_dead; /* scalar word: NOT traced */
  ((void **)g_buf)[1] = g_s1;
  g_buf[2] = 0x999999ULL;
  ((void **)g_buf)[3] = g_s3;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, g_s1));
  CHECK(stag_rt_heap_is_live(rt, g_s3));
  CHECK(!stag_rt_heap_is_live(rt, g_dead));
  check_rt_invariants_ok(rt, "mixed global roots");

  /* 6. Data-stack mixed blocks (Inline_bitmap + Desc_array) & clear_dead_region_ptrs_frame. */
  stag_region_mark_t rm = stag_rt_region_enter(rt);
  void *ds_mixed = stag_rt_region_alloc(
      rt, stag_header_inline_bitmap(3U, UINT64_C(0x5), STAG_COLOR_UNMARKED));
  void *ds_arr = stag_rt_region_alloc_array(rt, ad1, 2ULL);
  void *heap_via_ds_mixed = stag_rt_string_alloc(rt, "ds-mixed", 8U);
  void *heap_via_ds_arr = stag_rt_string_alloc(rt, "ds-arr", 6U);
  ((void **)ds_mixed)[0] = heap_via_ds_mixed;
  ((uint64_t *)ds_mixed)[1] = 42ULL;
  ((void **)ds_mixed)[2] = ds_arr;
  ((void **)((char *)ds_arr + 8U))[0] = heap_via_ds_arr;
  ((uint64_t *)((char *)ds_arr + 8U))[1] = 777ULL;

  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_is_live(rt, heap_via_ds_mixed));
  CHECK(stag_rt_heap_is_live(rt, heap_via_ds_arr));
  check_rt_invariants_ok(rt, "data stack mixed + desc_array");

  /* Store dead data-stack address in both a pointer word and a scalar word of frame50;
   * clear_dead_region_ptrs_frame must null ONLY the pointer word! */
  ((void **)frame50)[25] = ds_mixed;
  ((uint64_t *)frame50)[2] = (uint64_t)(uintptr_t)ds_mixed;
  stag_rt_region_exit(rt, rm);
  const char *err = stag_rt_gc_check_invariants(rt);
  CHECK(err != NULL && strstr(err, "past live top") != NULL);
  stag_rt_clear_dead_region_ptrs_frame(rt, frame50, h50);
  CHECK(((void **)frame50)[25] == NULL);
  CHECK(((uint64_t *)frame50)[2] == (uint64_t)(uintptr_t)ds_mixed);
  check_rt_invariants_ok(rt, "after clear_dead_region_ptrs_frame");

  /* 7. >50-word Desc_fixed quote capture via stag_rt_quote_build_captured. */
  {
    enum { BIG_WORDS = 56 };
    qbuf_t big_tmpl;
    qbuf_init(&big_tmpl);
    qbuf_code_header(&big_tmpl, 1U);
    qbuf_u8(&big_tmpl, STAG_CAPTURE_PLAIN);
    qbuf_str(&big_tmpl, "big");
    qbuf_i32(&big_tmpl, 0);
    qbuf_u32(&big_tmpl, 0U);
    qbuf_u32(&big_tmpl, 0U);
    qbuf_u32(&big_tmpl, 0U);
    qbuf_u32(&big_tmpl, BIG_WORDS * 8U);
    qbuf_u32(&big_tmpl, 1U);
    uint64_t big_bm = (UINT64_C(1) << 1) | (UINT64_C(1) << 27) | (UINT64_C(1) << 55);
    qbuf_u64(&big_tmpl, big_bm);
    qbuf_code_origin(&big_tmpl, STAG_NO_VIEWPOINT);
    qbuf_node(&big_tmpl, STAG_EXPR_VAR);
    qbuf_u8(&big_tmpl, STAG_VAR_CAPTURE);
    qbuf_u32(&big_tmpl, 0U);

    uint64_t big_src[BIG_WORDS];
    for (int i = 0; i < BIG_WORDS; i++) {
      big_src[i] = 0x1000ULL + (uint64_t)i;
    }
    void **qroots = stag_rt_shadow_push(rt, 5U);
    qroots[0] = stag_rt_string_alloc(rt, "big-cap-1", 9U);
    qroots[1] = stag_rt_string_alloc(rt, "big-cap-27", 10U);
    qroots[2] = stag_rt_string_alloc(rt, "big-cap-55", 10U);
    ((void **)big_src)[1] = qroots[0];
    ((void **)big_src)[27] = qroots[1];
    ((void **)big_src)[55] = qroots[2];
    void *srcs[1] = {big_src};
    qroots[3] = stag_rt_quote_build_captured(rt, big_tmpl.data, big_tmpl.len,
                                             NULL, NULL, 0U, 0, srcs, 1U);
    /* Drop direct roots to the 3 strings; only the Desc_fixed capture box keeps them alive. */
    qroots[0] = NULL;
    qroots[1] = NULL;
    qroots[2] = NULL;
    stag_rt_gc_collect(rt);
    check_rt_invariants_ok(rt, "desc_fixed capture after gc");

    void *caps = stag_rt_code_erase_run(rt, qroots[3], "test.stag:big", &qroots[4]);
    CHECK(caps != NULL);
    void *box = ((void **)caps)[1];
    CHECK(stag_rt_heap_is_live(rt, box));
    CHECK(stag_header_kind(stag_header_load(box)) == STAG_KIND_DESC_FIXED);
    CHECK(((uint64_t *)box)[0] == 0x1000ULL);
    CHECK(((uint64_t *)box)[28] == 0x1000ULL + 28ULL);
    void *c1 = ((void **)box)[1];
    void *c27 = ((void **)box)[27];
    void *c55 = ((void **)box)[55];
    CHECK(stag_rt_heap_is_live(rt, c1) && memcmp(c1, "big-cap-1", 9U) == 0);
    CHECK(stag_rt_heap_is_live(rt, c27) && memcmp(c27, "big-cap-27", 10U) == 0);
    CHECK(stag_rt_heap_is_live(rt, c55) && memcmp(c55, "big-cap-55", 10U) == 0);
    stag_rt_shadow_pop(rt, 5U);
    qbuf_free(&big_tmpl);
    /* First collection sweeps the quote handle (releasing its capture slot);
     * the final collection below then sweeps the Desc_fixed box & strings. */
    stag_rt_gc_collect(rt);
  }

  /* 8. Malformed capture bitmap & NULL capture_srcs rejection (child process). */
  {
    for (int kind = 0; kind < 3; kind++) {
      int pipefd[2];
      CHECK(pipe(pipefd) == 0);
      fflush(stdout);
      fflush(stderr);
      pid_t pid = fork();
      CHECK(pid >= 0);
      if (pid == 0) {
        close(pipefd[0]);
        dup2(pipefd[1], STDERR_FILENO);
        close(pipefd[1]);
        stag_rt_t *crt = stag_rt_create();
        qbuf_t bad_tmpl;
        if (kind == 0) {
          /* Bit 5 set in 16-byte (2-word) capture -> exceeds block size. */
          qbuf_init(&bad_tmpl);
          qbuf_code_header(&bad_tmpl, 1U);
          qbuf_u8(&bad_tmpl, STAG_CAPTURE_PLAIN);
          qbuf_str(&bad_tmpl, "x");
          qbuf_i32(&bad_tmpl, 0);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 16U);
          qbuf_u32(&bad_tmpl, 1U);
          qbuf_u64(&bad_tmpl, UINT64_C(1) << 5);
          qbuf_code_origin(&bad_tmpl, STAG_NO_VIEWPOINT);
          qbuf_node(&bad_tmpl, STAG_EXPR_VAR);
          qbuf_u8(&bad_tmpl, STAG_VAR_CAPTURE);
          qbuf_u32(&bad_tmpl, 0U);
          uint64_t val[2] = {0, 0};
          void *srcs[1] = {val};
          (void)stag_rt_quote_build_captured(crt, bad_tmpl.data, bad_tmpl.len,
                                             NULL, NULL, 0U, 0, srcs, 1U);
        } else if (kind == 1) {
          /* Pointer-bearing capture with non-multiple-of-8 byte size (12). */
          qbuf_init(&bad_tmpl);
          qbuf_code_header(&bad_tmpl, 1U);
          qbuf_u8(&bad_tmpl, STAG_CAPTURE_PLAIN);
          qbuf_str(&bad_tmpl, "x");
          qbuf_i32(&bad_tmpl, 0);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 0U);
          qbuf_u32(&bad_tmpl, 12U);
          qbuf_u32(&bad_tmpl, 1U);
          qbuf_u64(&bad_tmpl, UINT64_C(1));
          qbuf_code_origin(&bad_tmpl, STAG_NO_VIEWPOINT);
          qbuf_node(&bad_tmpl, STAG_EXPR_VAR);
          qbuf_u8(&bad_tmpl, STAG_VAR_CAPTURE);
          qbuf_u32(&bad_tmpl, 0U);
          uint64_t val[2] = {0, 0};
          void *srcs[1] = {val};
          (void)stag_rt_quote_build_captured(crt, bad_tmpl.data, bad_tmpl.len,
                                             NULL, NULL, 0U, 0, srcs, 1U);
        } else {
          /* Non-zero byte capture with NULL capture_srcs[0]. */
          build_capture_var_tmpl(&bad_tmpl, "x");
          void *srcs[1] = {NULL};
          (void)stag_rt_quote_build_captured(crt, bad_tmpl.data, bad_tmpl.len,
                                             NULL, NULL, 0U, 0, srcs, 1U);
        }
        _exit(0);
      }
      close(pipefd[1]);
      char err_out[512];
      size_t got = 0U;
      for (;;) {
        ssize_t r = read(pipefd[0], err_out + got, sizeof(err_out) - 1U - got);
        if (r <= 0) {
          break;
        }
        got += (size_t)r;
        if (got >= sizeof(err_out) - 1U) {
          break;
        }
      }
      err_out[got] = '\0';
      close(pipefd[0]);
      int status = 0;
      CHECK(waitpid(pid, &status, 0) == pid);
      CHECK(WIFSIGNALED(status) && WTERMSIG(status) == SIGABRT);
      if (kind == 0) {
        CHECK(strstr(err_out, "pointer bitmap exceeds block size") != NULL);
      } else if (kind == 1) {
        CHECK(strstr(err_out, "is not a multiple of 8") != NULL);
      } else {
        CHECK(strstr(err_out, "NULL source address") != NULL);
      }
    }
  }

  /* Clean up and verify everything is reclaimed. */
  stag_rt_unregister_global_roots_desc(rt, g_buf);
  stag_rt_shadow_pop_frame(rt);
  stag_rt_shadow_pop_frame(rt);
  stag_rt_gc_collect(rt);
  CHECK(stag_rt_heap_live_blocks(rt) == 0ULL);
  check_rt_invariants_ok(rt, "mixed layout end");

  stag_rt_destroy(rt);
  printf("mixed layout gc: ok\n");
}

int main(int argc, char **argv) {
  if (argc >= 3 && strcmp(argv[1], "--mode") == 0) {
    const char *mode = argv[2];

    /* A frame pushed by compiled code with a corrupt descriptor is caught
     * when the GC scans it. */
    if (strcmp(mode, "bad-compiled-frame") == 0) {
      stag_rt_init(0, NULL);
      uint64_t *f = cc_push(1U);
      uint64_t bad = UINT64_C(0xFC); /* kind 63 */
      memcpy((char *)f - STAG_SHADOW_FRAME_HEADER_BYTES + STAG_SHADOW_FRAME_OFF_DESC,
             &bad, sizeof(bad));
      stag_gc_collect();
      return 0;
    }
    /* Compiled code's allocation entry point checks headers only in a
     * -DSTAG_RT_DEBUG runtime. */
    if (strcmp(mode, "bad-compiled-alloc") == 0) {
      stag_rt_init(0, NULL);
      (void)stag_gc_alloc(UINT64_C(0xFC));
      return 0;
    }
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
      stag_register_exn_names(0U, names, 5U);
      stag_raise(stag_alloc_exn_string(4, "custom payload"));
    }

    if (strcmp(mode, "uncaught-out-of-order") == 0) {
      static const char *const base_names[] = {
          "Division_by_zero", "Invalid_argument", "Failure", "Sys_error",
      };
      static const char *const mod_b_names[] = {
          "Mod_b_exn_0", "Mod_b_exn_1",
      };
      static const char *const mod_a_names[] = {
          "Mod_a_exn_0", "Mod_a_exn_1",
      };
      /* Module B registers [6..7] before Module A registers [4..5]. */
      stag_register_exn_names(0U, base_names, 4U);
      stag_register_exn_names(6U, mod_b_names, 2U);
      stag_register_exn_names(4U, mod_a_names, 2U);
      stag_fprint_uncaught_exn(stdout, stag_alloc_exn_unit(4));
      stag_fprint_uncaught_exn(stdout, stag_alloc_exn_unit(5));
      stag_fprint_uncaught_exn(stdout, stag_alloc_exn_unit(6));
      stag_fprint_uncaught_exn(stdout, stag_alloc_exn_unit(7));
      stag_rt_shutdown();
      return 0;
    }

    if (strcmp(mode, "uncaught-nonstring") == 0) {
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      void *non_str = stag_gc_alloc(stag_header_ptr_only(2ULL, STAG_COLOR_UNMARKED));
      ((void **)exn)[1] = non_str;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-interior-heap") == 0) {
      void **roots = stag_shadow_push(1U);
      roots[0] = stag_gc_alloc(stag_header_bytes(16ULL, STAG_COLOR_UNMARKED));
      uint64_t forged = stag_header_bytes(8ULL, STAG_COLOR_UNMARKED);
      memcpy(roots[0], &forged, sizeof(forged));
      memcpy((char *)roots[0] + 8, "FORGED!!", 8U);
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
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
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = (char *)s + 8;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-foreign") == 0) {
      uint64_t forged_stack[2];
      forged_stack[0] = stag_header_bytes(8ULL, STAG_COLOR_IMMORTAL);
      memcpy(&forged_stack[1], "FORGED!!", 8U);
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = &forged_stack[1];
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-static-str") == 0) {
      stag_rt_t *rt = stag_rt_default();
      void *s = stag_rt_static_alloc(rt, stag_header_bytes(10ULL, STAG_COLOR_IMMORTAL));
      memcpy(s, "static msg", 10U);
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
      int64_t id = STAG_EXN_FAILURE;
      memcpy(exn, &id, sizeof(id));
      ((void **)exn)[1] = s;
      stag_raise(exn);
    }

    if (strcmp(mode, "uncaught-empty-str") == 0) {
      void *exn = stag_gc_alloc(stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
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

    if (strcmp(mode, "runtime-error-loc") == 0) {
      stag_runtime_error("foo.stag:42", "custom failure");
    }

    if (strcmp(mode, "runtime-error-noloc") == 0) {
      stag_runtime_error(NULL, "bare failure");
    }

    if (strcmp(mode, "erase-reached-expr") == 0) {
      qbuf_t tmpl, ldesc;
      qbuf_code_init(&tmpl);
      qbuf_node(&tmpl, STAG_EXPR_ERROR); qbuf_u32(&tmpl, 0U);
      build_test_layout_desc(&ldesc);
      void *h = stag_quote_deserialize(tmpl.data, tmpl.len, NULL);
      char dst[40];
      stag_code_erase(h, ldesc.data, ldesc.len, NULL, "err.stag:1", dst, NULL, -1, 0U);
    }

    if (strcmp(mode, "erase-reached-pat") == 0) {
      qbuf_t tmpl, ldesc;
      qbuf_code_init(&tmpl);
      qbuf_node(&tmpl, STAG_EXPR_MATCH);
      qbuf_node(&tmpl, STAG_EXPR_LIT); qbuf_u8(&tmpl, STAG_LIT_UNIT);
      qbuf_u32(&tmpl, 1U);
      qbuf_node(&tmpl, STAG_PAT_ERROR); qbuf_u32(&tmpl, 0U);
      qbuf_node(&tmpl, STAG_EXPR_LIT); qbuf_u8(&tmpl, STAG_LIT_UNIT);
      qbuf_u32(&tmpl, 0U);
      build_test_layout_desc(&ldesc);
      void *h = stag_quote_deserialize(tmpl.data, tmpl.len, NULL);
      char dst[40];
      stag_code_erase(h, ldesc.data, ldesc.len, NULL, "err.stag:2", dst, NULL, -1, 0U);
    }

    if (strcmp(mode, "erase-unbound-local") == 0) {
      qbuf_t tmpl, ldesc;
      qbuf_code_init(&tmpl);
      qbuf_node(&tmpl, STAG_EXPR_VAR);
      qbuf_u8(&tmpl, STAG_VAR_PERSISTENT_LOCAL);
      qbuf_ident(&tmpl, 99ULL, "k", 0);
      build_test_layout_desc(&ldesc);
      void *h = stag_quote_build(tmpl.data, tmpl.len, NULL, NULL, 0U, 0);
      char dst[40];
      stag_code_erase(h, ldesc.data, ldesc.len, NULL, "err.stag:3", dst, NULL, -1, 0U);
    }

    if (strcmp(mode, "erase-inexpressible-intrinsic") == 0) {
      qbuf_t tmpl, ldesc;
      qbuf_code_init(&tmpl);
      qbuf_node(&tmpl, STAG_EXPR_VAR);
      qbuf_u8(&tmpl, STAG_VAR_INEXPRESSIBLE_INTRINSIC);
      uint32_t raise = 0U;
      while (raise < STAG_NUM_INTRINSICS &&
             strcmp(stag_intrinsic_names[raise], "Raise") != 0) {
        raise++;
      }
      qbuf_u32(&tmpl, raise);
      build_test_layout_desc(&ldesc);
      void *h = stag_quote_deserialize(tmpl.data, tmpl.len, NULL);
      char dst[40];
      stag_code_erase(h, ldesc.data, ldesc.len, NULL, "err.stag:4", dst, NULL, -1, 0U);
    }

    if (strcmp(mode, "erase-external") == 0) {
      qbuf_t tmpl, ldesc;
      qbuf_code_init(&tmpl);
      qbuf_node(&tmpl, STAG_EXPR_EXTERNAL);
      qbuf_str(&tmpl, "strlen");
      build_test_layout_desc(&ldesc);
      void *h = stag_quote_deserialize(tmpl.data, tmpl.len, NULL);
      char dst[40];
      stag_code_erase(h, ldesc.data, ldesc.len, NULL, "err.stag:5", dst, NULL, -1, 0U);
    }

    fprintf(stderr, "unknown mode: %s\n", mode);
    return 1;
  }

  test_headers();
  test_heap_and_interior_ptrs();
  test_gc_and_invariants();
  test_data_stack();
  test_shadow_stack();
  test_compiled_shadow_frames();
  test_exceptions();
  test_primitives();
  test_multi_instance();
  test_handles();
  test_static_data();
  test_extra_roots();
  test_shadow_indexed_access();
  test_quote_build_and_erase();
  test_quote_gc_stress_and_finalizers();
  test_quote_viewpoint_erase();
  test_capture_root_pool_and_exn_abi();
  test_mixed_layout_gc();
  printf("all c_runtime tests passed\n");
  return 0;
}
