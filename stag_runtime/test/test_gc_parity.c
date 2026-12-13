#include "stag_rt.h"

#undef NDEBUG
#include <assert.h>
#include <stdio.h>
#include <stdlib.h>

static void test_global_roots(void) {
  void *a[2] = {NULL, NULL}, *b[2] = {NULL, NULL}, *other = NULL;
  uint64_t first = stag_header_inline_bitmap(2, 1, STAG_COLOR_UNMARKED);
  uint64_t second = stag_header_inline_bitmap(2, 2, STAG_COLOR_UNMARKED);
  stag_register_global_roots_desc(a, first);
  stag_register_global_roots(&other, 1);
  stag_register_global_roots_desc(a, second);
  stag_register_global_roots_desc(b, first);
  stag_register_global_roots_desc(b, second);
  uint64_t h = stag_header_bytes(8, STAG_COLOR_UNMARKED);
  for (size_t i = 0; i < 2; i++) {
    a[i] = stag_gc_alloc(h);
    b[i] = stag_gc_alloc(h);
  }
  other = stag_gc_alloc(h);
  stag_gc_collect();
  for (size_t i = 0; i < 2; i++) {
    assert(stag_heap_block_start(a[i]) == a[i]);
    assert(stag_heap_block_start(b[i]) == b[i]);
  }
  /* Moving the final registration into the removed A slot would reverse B. */
  stag_unregister_global_roots_desc(a);
  stag_unregister_global_roots_desc(b);
  stag_gc_collect();
  assert(stag_heap_block_start(a[0]) == a[0]);
  assert(stag_heap_block_start(a[1]) == NULL);
  assert(stag_heap_block_start(b[0]) == b[0]);
  assert(stag_heap_block_start(b[1]) == NULL);
  assert(stag_heap_block_start(other) == other);
  stag_unregister_global_roots(&other);
  stag_unregister_global_roots_desc(a);
  stag_unregister_global_roots_desc(b);
  stag_gc_collect();
  assert(stag_heap_block_start(a[0]) == NULL);
  assert(stag_heap_block_start(b[0]) == NULL);
  assert(stag_heap_block_start(other) == NULL);
  puts("duplicate roots: most recent removed, other registrations preserved");
}

static void test_mixed_registrations(void) {
  void *slots[65] = {NULL};
  size_t bytes = sizeof(stag_type_desc_t) + 2 * sizeof(uint64_t);
  stag_type_desc_t *empty = calloc(1, bytes), *sparse = calloc(1, bytes);
  assert(empty != NULL && sparse != NULL);
  empty->size_words = empty->ptrdata_words = 65;
  sparse->size_words = sparse->ptrdata_words = 65;
  sparse->bitmap[0] = 2; /* A nonzero first word and a zero last word. */
  uint64_t h = stag_header_bytes(8, STAG_COLOR_UNMARKED);
  stag_register_global_roots(slots, 1);
  stag_register_global_roots_desc(slots, stag_header_desc_fixed(sparse, STAG_COLOR_UNMARKED));
  stag_register_global_roots_desc(slots, stag_header_desc_fixed(empty, STAG_COLOR_UNMARKED));
  stag_register_global_roots_desc(slots, stag_header_inline_bitmap(2, 0, STAG_COLOR_UNMARKED));
  stag_register_global_roots(slots, 0);
  slots[0] = stag_gc_alloc(h);
  slots[1] = stag_gc_alloc(h);
  stag_gc_collect();
  assert(stag_heap_block_start(slots[0]) == slots[0]);
  assert(stag_heap_block_start(slots[1]) == slots[1]);
  stag_unregister_global_roots(slots);
  stag_gc_collect();
  assert(stag_heap_block_start(slots[0]) == slots[0]);
  assert(stag_heap_block_start(slots[1]) == NULL);
  stag_unregister_global_roots_desc(slots);
  stag_gc_collect();
  assert(stag_heap_block_start(slots[0]) == NULL);
  free(sparse);
  free(empty);
  puts("mixed root APIs: pointer-free registrations do not mask earlier roots");
}

static void check_array(void *block, uint64_t capacity, const char *expected) {
  assert(stag_gc_check_invariants() == NULL);
  /* One extra element, and a capacity which wraps the byte count back to
   * the original payload size. Both must be rejected BEFORE scanning. */
  uint64_t bad[] = {capacity + 1, capacity + (UINT64_C(1) << 61)};
  for (size_t i = 0; i < 2; i++) {
    memcpy(block, &bad[i], sizeof(bad[i]));
    const char *err = stag_gc_check_invariants();
    assert(err != NULL && strstr(err, expected) != NULL);
    memcpy(block, &capacity, sizeof(capacity));
    assert(stag_gc_check_invariants() == NULL);
  }
}

static void test_block_bounds(void) {
  stag_array_desc_t *desc = malloc(sizeof(*desc) + sizeof(uint64_t));
  assert(desc != NULL);
  desc->elem_bytes = 16;
  desc->elem_ptrdata_words = 1;
  desc->elem_bitmap[0] = 1;
  check_array(stag_gc_alloc_array(desc, 1), 1, "overruns heap slot");
  check_array(stag_gc_alloc_array(desc, 8192), 8192, "overruns heap slot");
  stag_region_mark_t mark = stag_region_enter();
  check_array(stag_region_alloc_array(desc, 1), 1, "overruns segment end");
  stag_region_exit(mark);
  stag_gc_collect();
  /* One capacity word + one pointer exactly fills the two-word size class.
   * The same +1 corruption now exceeds the physical limit by just one word. */
  desc->elem_bytes = 8;
  check_array(stag_gc_alloc_array(desc, 1), 1, "overruns heap slot");
  check_array(stag_gc_alloc_array(desc, 8192), 8192, "overruns heap slot");
  mark = stag_region_enter();
  check_array(stag_region_alloc_array(desc, 1), 1, "overruns segment end");
  stag_region_exit(mark);
  stag_gc_collect();
  free(desc);

  /* Fixed descriptors must respect the same physical slot limit. */
  uint64_t h = stag_header_bytes(8, STAG_COLOR_UNMARKED);
  void *block = stag_gc_alloc(h);
  stag_header_store(block, stag_header_ptr_only(2, STAG_COLOR_UNMARKED));
  const char *err = stag_gc_check_invariants();
  assert(err != NULL && strstr(err, "overruns heap slot") != NULL);
  stag_header_store(block, h);
  assert(stag_gc_check_invariants() == NULL);

  /* A zero stride does not bound capacity and must not divide by zero. */
  static const stag_array_desc_t zero = {0, 0};
  stag_gc_alloc_array(&zero, UINT64_MAX);
  assert(stag_gc_check_invariants() == NULL);
  puts("small heap, large heap and data stack: overrun and overflow rejected");
}

static void test_immortal_and_static_invariants(void) {
  _Static_assert(STAG_EXN_FRAME_BYTES == 512U,
                 "STAG_EXN_FRAME_BYTES must match Exn_slot.bytes");

  uint64_t h_imm = stag_header_inline_bitmap(2, 2, STAG_COLOR_IMMORTAL);
  void *imm = stag_gc_alloc(h_imm);
  void *mortal = stag_gc_alloc(stag_header_bytes(8, STAG_COLOR_UNMARKED));
  void **imm_words = (void **)imm;

  imm_words[1] = mortal;
  const char *err = stag_gc_check_invariants();
  assert(err != NULL &&
         strstr(err, "immortal block points to mortal block") != NULL);
  imm_words[1] = NULL;
  assert(stag_gc_check_invariants() == NULL);

  stag_region_mark_t mark = stag_region_enter();
  void *ds = stag_region_alloc(stag_header_bytes(8, STAG_COLOR_UNMARKED));
  imm_words[1] = ds;
  err = stag_gc_check_invariants();
  assert(err != NULL &&
         strstr(err, "forbidden pointer into data stack") != NULL);
  imm_words[1] = NULL;
  stag_region_exit(mark);
  assert(stag_gc_check_invariants() == NULL);

  uint64_t h_mortal = stag_header_load(mortal);
  stag_header_store(mortal, stag_header_with_color(h_mortal, STAG_COLOR_MARKED));
  err = stag_gc_check_invariants();
  assert(err != NULL &&
         strstr(err, "left Marked between collections") != NULL);
  stag_header_store(mortal, h_mortal);
  assert(stag_gc_check_invariants() == NULL);

  /* Registered static blocks must remain valid for the runtime's lifetime. */
  static uint64_t s_str[2];
  static uint64_t s_rec[3];
  s_str[0] = stag_header_bytes(6, STAG_COLOR_IMMORTAL);
  s_str[1] = 0;
  memcpy(&s_str[1], "static", 6);
  s_rec[0] = stag_header_inline_bitmap(2, 2, STAG_COLOR_IMMORTAL);
  s_rec[1] = 42;
  s_rec[2] = (uint64_t)(uintptr_t)&s_str[1];
  const void *reg[2] = {&s_str[1], &s_rec[1]};
  stag_register_static_blocks(reg, 2);
  assert(stag_gc_check_invariants() == NULL);

  s_rec[2] = (uint64_t)(uintptr_t)mortal;
  err = stag_gc_check_invariants();
  assert(err != NULL &&
         strstr(err, "static data points into the heap") != NULL);

  mark = stag_region_enter();
  ds = stag_region_alloc(stag_header_bytes(8, STAG_COLOR_UNMARKED));
  s_rec[2] = (uint64_t)(uintptr_t)ds;
  err = stag_gc_check_invariants();
  assert(err != NULL &&
         strstr(err, "forbidden pointer into data stack") != NULL);
  s_rec[2] = (uint64_t)(uintptr_t)&s_str[1];
  stag_region_exit(mark);

  uint64_t s_rec_h = s_rec[0];
  s_rec[0] = stag_header_with_color(s_rec_h, STAG_COLOR_UNMARKED);
  err = stag_gc_check_invariants();
  assert(err != NULL && strstr(err, "expected Immortal") != NULL);
  s_rec[0] = s_rec_h;
  assert(stag_gc_check_invariants() == NULL);

  stag_gc_collect();
  assert(stag_gc_check_invariants() == NULL);
  puts("immortal, marked and registered static invariants: parity ok");
}

int main(int argc, char **argv) {
  stag_rt_init(argc, argv);
  test_global_roots();
  test_mixed_registrations();
  test_block_bounds();
  test_immortal_and_static_invariants();
  stag_rt_shutdown();
  return 0;
}
