#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "stag_quote.h"
#include "stag_rt.h"

typedef struct stag_freed_handle {
  uint64_t id;
  void *block;
} stag_freed_handle_t;

typedef struct stag_rt_ocaml_wrapper {
  stag_rt_t *rt;

  stag_freed_handle_t *freed_handles;
  size_t freed_count;
  size_t freed_cap;

  void **root_slots;
  size_t root_used;
  size_t root_cap;
} stag_rt_ocaml_wrapper_t;

#define Wrapper_val(v) (*(stag_rt_ocaml_wrapper_t **)Data_custom_val(v))

static void on_handle_freed(void *block, void *userdata) {
  stag_rt_ocaml_wrapper_t *w = (stag_rt_ocaml_wrapper_t *)userdata;
  if (w == NULL || block == NULL) {
    return;
  }
  uint64_t id = 0;
  memcpy(&id, block, sizeof(id));
  if (w->freed_count == w->freed_cap) {
    size_t new_cap = (w->freed_cap == 0U) ? 16U : (w->freed_cap * 2U);
    if (new_cap < w->freed_cap ||
        new_cap > SIZE_MAX / sizeof(stag_freed_handle_t)) {
      abort();
    }
    stag_freed_handle_t *next = (stag_freed_handle_t *)realloc(
        w->freed_handles, new_cap * sizeof(stag_freed_handle_t));
    if (next == NULL) {
      abort();
    }
    w->freed_handles = next;
    w->freed_cap = new_cap;
  }
  w->freed_handles[w->freed_count].id = id;
  w->freed_handles[w->freed_count].block = block;
  w->freed_count++;
}

static void visit_extra_roots(void *userdata,
                              stag_root_mark_fn mark,
                              void *gc_ctx) {
  stag_rt_ocaml_wrapper_t *w = (stag_rt_ocaml_wrapper_t *)userdata;
  if (w == NULL) {
    return;
  }
  for (size_t i = 0; i < w->root_used; i++) {
    mark(gc_ctx, w->root_slots[i]);
  }
}

static void wrapper_destroy_inner(stag_rt_ocaml_wrapper_t *w) {
  if (w == NULL) {
    return;
  }
  if (w->rt != NULL) {
    stag_rt_set_handle_finalizer(w->rt, NULL, NULL);
    stag_rt_destroy(w->rt);
    w->rt = NULL;
  }
  free(w->freed_handles);
  w->freed_handles = NULL;
  w->freed_count = 0;
  w->freed_cap = 0;
  free(w->root_slots);
  w->root_slots = NULL;
  w->root_used = 0;
  w->root_cap = 0;
}

static void stag_rt_ocaml_finalize(value v) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v);
  if (w != NULL) {
    wrapper_destroy_inner(w);
    free(w);
    Wrapper_val(v) = NULL;
  }
}

static struct custom_operations stag_rt_custom_ops = {
  "stag.rt",
  stag_rt_ocaml_finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default,
};

/* =========================================================================
 * Lifecycle
 * ========================================================================= */

CAMLprim value stag_rt_ocaml_create(value v_unit) {
  CAMLparam1(v_unit);
  CAMLlocal1(v_res);
  v_res = caml_alloc_custom(&stag_rt_custom_ops,
                            sizeof(stag_rt_ocaml_wrapper_t *),
                            128 * 1024,
                            32 * 1024 * 1024);
  Wrapper_val(v_res) = NULL;
  stag_rt_ocaml_wrapper_t *w =
      (stag_rt_ocaml_wrapper_t *)calloc(1U, sizeof(stag_rt_ocaml_wrapper_t));
  if (w == NULL) {
    caml_failwith("Rt.create: out of memory");
  }
  w->rt = stag_rt_create();
  if (w->rt == NULL) {
    free(w);
    caml_failwith("Rt.create: failed to create runtime");
  }
  stag_rt_set_handle_finalizer(w->rt, on_handle_freed, w);
  stag_rt_set_extra_roots(w->rt, visit_extra_roots, w);
  Wrapper_val(v_res) = w;
  CAMLreturn(v_res);
}

CAMLprim value stag_rt_ocaml_destroy(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  wrapper_destroy_inner(w);
  return Val_unit;
}

/* =========================================================================
 * Empty Immortal Atoms
 * ========================================================================= */

intnat stag_rt_ocaml_empty_block(value v_unit) {
  (void)v_unit;
  return (intnat)(uintptr_t)stag_empty_block();
}

CAMLprim value stag_rt_ocaml_empty_block_bc(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(caml_copy_nativeint(stag_rt_ocaml_empty_block(v_unit)));
}

intnat stag_rt_ocaml_empty_bytes(value v_unit) {
  (void)v_unit;
  return (intnat)(uintptr_t)stag_empty_bytes();
}

CAMLprim value stag_rt_ocaml_empty_bytes_bc(value v_unit) {
  CAMLparam1(v_unit);
  CAMLreturn(caml_copy_nativeint(stag_rt_ocaml_empty_bytes(v_unit)));
}

CAMLprim value stag_rt_ocaml_initial_quote_stamp(value v_unit) {
  (void)v_unit;
  return Val_long(STAG_INITIAL_QUOTE_STAMP);
}

/* =========================================================================
 * GC & Heap
 * ========================================================================= */

CAMLprim value stag_rt_ocaml_set_gc_config(value v_rt,
                                           value v_overhead,
                                           value v_min_words) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_unit;
  }
  stag_rt_set_gc_config(w->rt, (size_t)Long_val(v_overhead), (size_t)Long_val(v_min_words));
  return Val_unit;
}

intnat stag_rt_ocaml_gc_alloc(value v_rt, int64_t header) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *block = stag_rt_gc_alloc(w->rt, (uint64_t)header);
  return (intnat)(uintptr_t)block;
}

CAMLprim value stag_rt_ocaml_gc_alloc_bc(value v_rt, value v_header) {
  CAMLparam2(v_rt, v_header);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_gc_alloc(v_rt, Int64_val(v_header))));
}

intnat stag_rt_ocaml_gc_alloc_array(value v_rt, intnat desc, value v_capacity) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *block = stag_rt_gc_alloc_array(
      w->rt, (const stag_array_desc_t *)(uintptr_t)desc, (uint64_t)Long_val(v_capacity));
  return (intnat)(uintptr_t)block;
}

CAMLprim value stag_rt_ocaml_gc_alloc_array_bc(value v_rt,
                                               value v_desc,
                                               value v_capacity) {
  CAMLparam3(v_rt, v_desc, v_capacity);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_gc_alloc_array(v_rt, Nativeint_val(v_desc), v_capacity)));
}

CAMLprim value stag_rt_ocaml_intern_type_desc(value v_rt,
                                              value v_size_words,
                                              value v_ptrdata_words,
                                              value v_bitmap_arr) {
  CAMLparam4(v_rt, v_size_words, v_ptrdata_words, v_bitmap_arr);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    CAMLreturn(caml_copy_nativeint(0));
  }
  uint32_t size_words = (uint32_t)Long_val(v_size_words);
  uint32_t ptrdata_words = (uint32_t)Long_val(v_ptrdata_words);
  size_t n_words = stag_bitmap_word_count(ptrdata_words);
  size_t arr_len = (size_t)Wosize_val(v_bitmap_arr);
  uint64_t stack_buf[8];
  uint64_t *buf = stack_buf;
  if (n_words > 8U) {
    buf = (uint64_t *)malloc(n_words * sizeof(uint64_t));
    if (buf == NULL) {
      caml_failwith("Rt.alloc_type_desc: out of memory");
    }
  }
  for (size_t i = 0; i < n_words; i++) {
    buf[i] = (i < arr_len) ? (uint64_t)Int64_val(Field(v_bitmap_arr, i)) : 0ULL;
  }
  const stag_type_desc_t *desc =
      stag_rt_intern_type_desc(w->rt, size_words, ptrdata_words,
                               n_words > 0U ? buf : NULL);
  if (buf != stack_buf) {
    free(buf);
  }
  CAMLreturn(caml_copy_nativeint((intnat)(uintptr_t)desc));
}

CAMLprim value stag_rt_ocaml_intern_array_desc(value v_rt,
                                               value v_elem_bytes,
                                               value v_elem_ptrdata_words,
                                               value v_bitmap_arr) {
  CAMLparam4(v_rt, v_elem_bytes, v_elem_ptrdata_words, v_bitmap_arr);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    CAMLreturn(caml_copy_nativeint(0));
  }
  uint32_t elem_bytes = (uint32_t)Long_val(v_elem_bytes);
  uint32_t elem_ptrdata_words = (uint32_t)Long_val(v_elem_ptrdata_words);
  size_t n_words = stag_bitmap_word_count(elem_ptrdata_words);
  size_t arr_len = (size_t)Wosize_val(v_bitmap_arr);
  uint64_t stack_buf[8];
  uint64_t *buf = stack_buf;
  if (n_words > 8U) {
    buf = (uint64_t *)malloc(n_words * sizeof(uint64_t));
    if (buf == NULL) {
      caml_failwith("Rt.alloc_array_desc: out of memory");
    }
  }
  for (size_t i = 0; i < n_words; i++) {
    buf[i] = (i < arr_len) ? (uint64_t)Int64_val(Field(v_bitmap_arr, i)) : 0ULL;
  }
  const stag_array_desc_t *desc =
      stag_rt_intern_array_desc(w->rt, elem_bytes, elem_ptrdata_words,
                                n_words > 0U ? buf : NULL);
  if (buf != stack_buf) {
    free(buf);
  }
  CAMLreturn(caml_copy_nativeint((intnat)(uintptr_t)desc));
}

CAMLprim value stag_rt_ocaml_gc_collect(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_gc_collect(w->rt);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_gc_stats(value v_rt) {
  CAMLparam1(v_rt);
  CAMLlocal1(v_res);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  stag_gc_stats_t s = (w != NULL && w->rt != NULL)
                          ? stag_rt_gc_stats(w->rt)
                          : (stag_gc_stats_t){0, 0, 0, 0, 0, 0};
  v_res = caml_alloc_small(6, 0);
  Field(v_res, 0) = Val_long((intnat)s.collections);
  Field(v_res, 1) = Val_long((intnat)s.marked_blocks);
  Field(v_res, 2) = Val_long((intnat)s.marked_words);
  Field(v_res, 3) = Val_long((intnat)s.freed_blocks);
  Field(v_res, 4) = Val_long((intnat)s.freed_words);
  Field(v_res, 5) = Val_long((intnat)s.live_words);
  CAMLreturn(v_res);
}

CAMLprim value stag_rt_ocaml_gc_collections(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_gc_stats(w->rt).collections);
}

CAMLprim value stag_rt_ocaml_gc_check_invariants(value v_rt) {
  CAMLparam1(v_rt);
  CAMLlocal1(v_msg);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    v_msg = caml_copy_string("runtime destroyed");
    CAMLreturn(caml_alloc_some(v_msg));
  }
  const char *err = stag_rt_gc_check_invariants(w->rt);
  if (err == NULL) {
    CAMLreturn(Val_none);
  }
  v_msg = caml_copy_string(err);
  CAMLreturn(caml_alloc_some(v_msg));
}

intnat stag_rt_ocaml_heap_block_start(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *start = stag_rt_heap_block_start(w->rt, (const void *)(uintptr_t)addr);
  return (intnat)(uintptr_t)start;
}

CAMLprim value stag_rt_ocaml_heap_block_start_bc(value v_rt, value v_addr) {
  CAMLparam2(v_rt, v_addr);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_heap_block_start(v_rt, Nativeint_val(v_addr))));
}

CAMLprim value stag_rt_ocaml_heap_owns(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(stag_rt_heap_owns(w->rt, (const void *)(uintptr_t)addr));
}

CAMLprim value stag_rt_ocaml_heap_owns_bc(value v_rt, value v_addr) {
  return stag_rt_ocaml_heap_owns(v_rt, Nativeint_val(v_addr));
}

CAMLprim value stag_rt_ocaml_heap_is_live(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(stag_rt_heap_is_live(w->rt, (const void *)(uintptr_t)addr));
}

CAMLprim value stag_rt_ocaml_heap_is_live_bc(value v_rt, value v_addr) {
  return stag_rt_ocaml_heap_is_live(v_rt, Nativeint_val(v_addr));
}

CAMLprim value stag_rt_ocaml_heap_live_words(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_heap_live_words(w->rt));
}

CAMLprim value stag_rt_ocaml_heap_live_blocks(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_heap_live_blocks(w->rt));
}

/* =========================================================================
 * Deferred Freed Handle Queue
 * ========================================================================= */

CAMLprim value stag_rt_ocaml_freed_handles_count(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)w->freed_count);
}

CAMLprim value stag_rt_ocaml_drain_freed_handles(value v_rt) {
  CAMLparam1(v_rt);
  CAMLlocal4(v_arr, v_addr, v_pair, v_trimmed);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->freed_handles == NULL || w->freed_count == 0U) {
    CAMLreturn(Atom(0));
  }
  size_t n = w->freed_count;
  v_arr = caml_alloc((mlsize_t)n, 0);
  for (size_t i = 0; i < n; i++) {
    Store_field(v_arr, i, Val_unit);
  }
  /* Re-check after caml_alloc in case an OCaml finaliser destroyed w. */
  w = Wrapper_val(v_rt);
  if (w == NULL || w->freed_handles == NULL || w->freed_count == 0U) {
    CAMLreturn(Atom(0));
  }
  if (w->freed_count < n) {
    n = w->freed_count;
  }
  size_t filled = 0;
  for (size_t i = 0; i < n; i++) {
    w = Wrapper_val(v_rt);
    if (w == NULL || w->freed_handles == NULL || i >= w->freed_count) {
      break;
    }
    uint64_t id = w->freed_handles[i].id;
    void *block = w->freed_handles[i].block;
    v_addr = caml_copy_nativeint((intnat)(uintptr_t)block);
    v_pair = caml_alloc_small(2, 0);
    Field(v_pair, 0) = Val_long((intnat)id);
    Field(v_pair, 1) = v_addr;
    Store_field(v_arr, i, v_pair);
    filled = i + 1U;
  }
  w = Wrapper_val(v_rt);
  if (w != NULL && w->freed_handles != NULL) {
    if (filled >= w->freed_count) {
      w->freed_count = 0;
    } else {
      size_t rem = w->freed_count - filled;
      memmove(w->freed_handles,
              w->freed_handles + filled,
              rem * sizeof(stag_freed_handle_t));
      w->freed_count = rem;
    }
  }
  if (filled == 0U) {
    CAMLreturn(Atom(0));
  }
  if (filled < n) {
    v_trimmed = caml_alloc((mlsize_t)filled, 0);
    for (size_t i = 0; i < filled; i++) {
      Store_field(v_trimmed, i, Field(v_arr, i));
    }
    CAMLreturn(v_trimmed);
  }
  CAMLreturn(v_arr);
}

/* =========================================================================
 * Static Data & Global Roots
 * ========================================================================= */

intnat stag_rt_ocaml_static_alloc(value v_rt, int64_t header) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *block = stag_rt_static_alloc(w->rt, (uint64_t)header);
  return (intnat)(uintptr_t)block;
}

CAMLprim value stag_rt_ocaml_static_alloc_bc(value v_rt, value v_header) {
  CAMLparam2(v_rt, v_header);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_static_alloc(v_rt, Int64_val(v_header))));
}

CAMLprim value stag_rt_ocaml_static_owns(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(stag_rt_static_owns(w->rt, (const void *)(uintptr_t)addr));
}

CAMLprim value stag_rt_ocaml_static_owns_bc(value v_rt, value v_addr) {
  return stag_rt_ocaml_static_owns(v_rt, Nativeint_val(v_addr));
}

CAMLprim value stag_rt_ocaml_register_global_roots_desc(value v_rt,
                                                        intnat base,
                                                        int64_t desc) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_register_global_roots_desc(
        w->rt, (void *)(uintptr_t)base, (uint64_t)desc);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_register_global_roots_desc_bc(value v_rt,
                                                           value v_base,
                                                           value v_desc) {
  return stag_rt_ocaml_register_global_roots_desc(
      v_rt, Nativeint_val(v_base), Int64_val(v_desc));
}

CAMLprim value stag_rt_ocaml_unregister_global_roots_desc(value v_rt,
                                                          intnat base) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_unregister_global_roots_desc(w->rt, (void *)(uintptr_t)base);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_unregister_global_roots_desc_bc(value v_rt,
                                                             value v_base) {
  return stag_rt_ocaml_unregister_global_roots_desc(v_rt, Nativeint_val(v_base));
}

CAMLprim value stag_rt_ocaml_register_global_roots(value v_rt,
                                                   intnat ptrs,
                                                   value v_count) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_register_global_roots(
        w->rt, (void **)(uintptr_t)ptrs, (size_t)Long_val(v_count));
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_register_global_roots_bc(value v_rt,
                                                      value v_ptrs,
                                                      value v_count) {
  return stag_rt_ocaml_register_global_roots(v_rt, Nativeint_val(v_ptrs), v_count);
}

CAMLprim value stag_rt_ocaml_unregister_global_roots(value v_rt, intnat ptrs) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_unregister_global_roots(w->rt, (void **)(uintptr_t)ptrs);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_unregister_global_roots_bc(value v_rt, value v_ptrs) {
  return stag_rt_ocaml_unregister_global_roots(v_rt, Nativeint_val(v_ptrs));
}

/* =========================================================================
 * Data Stack (LIFO Regions)
 * ========================================================================= */

CAMLprim value stag_rt_ocaml_region_enter(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  stag_region_mark_t mark = stag_rt_region_enter(w->rt);
  return Val_long((intnat)mark);
}

CAMLprim value stag_rt_ocaml_region_exit(value v_rt, value v_mark) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_region_exit(w->rt, (stag_region_mark_t)Long_val(v_mark));
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_region_mark_is_live(value v_rt, value v_mark) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(
      stag_rt_region_mark_is_live(w->rt, (stag_region_mark_t)Long_val(v_mark)));
}

intnat stag_rt_ocaml_region_alloc(value v_rt, int64_t header) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *block = stag_rt_region_alloc(w->rt, (uint64_t)header);
  return (intnat)(uintptr_t)block;
}

CAMLprim value stag_rt_ocaml_region_alloc_bc(value v_rt, value v_header) {
  CAMLparam2(v_rt, v_header);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_region_alloc(v_rt, Int64_val(v_header))));
}

intnat stag_rt_ocaml_region_alloc_array(value v_rt, intnat desc, value v_capacity) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *block = stag_rt_region_alloc_array(
      w->rt, (const stag_array_desc_t *)(uintptr_t)desc, (uint64_t)Long_val(v_capacity));
  return (intnat)(uintptr_t)block;
}

CAMLprim value stag_rt_ocaml_region_alloc_array_bc(value v_rt,
                                                   value v_desc,
                                                   value v_capacity) {
  CAMLparam3(v_rt, v_desc, v_capacity);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_region_alloc_array(v_rt, Nativeint_val(v_desc), v_capacity)));
}

CAMLprim value stag_rt_ocaml_data_stack_contains(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(
      stag_rt_data_stack_contains(w->rt, (const void *)(uintptr_t)addr));
}

CAMLprim value stag_rt_ocaml_data_stack_contains_bc(value v_rt, value v_addr) {
  return stag_rt_ocaml_data_stack_contains(v_rt, Nativeint_val(v_addr));
}

CAMLprim value stag_rt_ocaml_data_stack_live_contains(value v_rt, intnat addr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_false;
  }
  return Val_bool(
      stag_rt_data_stack_live_contains(w->rt, (const void *)(uintptr_t)addr));
}

CAMLprim value stag_rt_ocaml_data_stack_live_contains_bc(value v_rt,
                                                         value v_addr) {
  return stag_rt_ocaml_data_stack_live_contains(v_rt, Nativeint_val(v_addr));
}

CAMLprim value stag_rt_ocaml_clear_dead_region_ptrs(value v_rt,
                                                    intnat slots,
                                                    value v_count) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_clear_dead_region_ptrs(
        w->rt, (void **)(uintptr_t)slots, (size_t)Long_val(v_count));
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_clear_dead_region_ptrs_bc(value v_rt,
                                                       value v_slots,
                                                       value v_count) {
  return stag_rt_ocaml_clear_dead_region_ptrs(
      v_rt, Nativeint_val(v_slots), v_count);
}

CAMLprim value stag_rt_ocaml_clear_dead_region_ptrs_frame(value v_rt,
                                                          intnat frame,
                                                          int64_t frame_desc) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_clear_dead_region_ptrs_frame(
        w->rt, (void *)(uintptr_t)frame, (uint64_t)frame_desc);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_clear_dead_region_ptrs_frame_bc(value v_rt,
                                                             value v_frame,
                                                             value v_desc) {
  return stag_rt_ocaml_clear_dead_region_ptrs_frame(
      v_rt, Nativeint_val(v_frame), Int64_val(v_desc));
}

CAMLprim value stag_rt_ocaml_data_stack_depth(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_data_stack_depth(w->rt));
}

CAMLprim value stag_rt_ocaml_data_stack_segment_count(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_data_stack_segment_count(w->rt));
}

/* =========================================================================
 * Shadow Stack
 * ========================================================================= */

intnat stag_rt_ocaml_shadow_push_frame(value v_rt, int64_t frame_desc) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *frame = stag_rt_shadow_push_frame(w->rt, (uint64_t)frame_desc);
  return (intnat)(uintptr_t)frame;
}

CAMLprim value stag_rt_ocaml_shadow_push_frame_bc(value v_rt, value v_desc) {
  CAMLparam2(v_rt, v_desc);
  CAMLreturn(caml_copy_nativeint(
      stag_rt_ocaml_shadow_push_frame(v_rt, Int64_val(v_desc))));
}

intnat stag_rt_ocaml_shadow_push(value v_rt, value v_n_slots) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void **slots = stag_rt_shadow_push(w->rt, (size_t)Long_val(v_n_slots));
  return (intnat)(uintptr_t)slots;
}

CAMLprim value stag_rt_ocaml_shadow_push_bc(value v_rt, value v_n_slots) {
  CAMLparam2(v_rt, v_n_slots);
  CAMLreturn(caml_copy_nativeint(stag_rt_ocaml_shadow_push(v_rt, v_n_slots)));
}

CAMLprim value stag_rt_ocaml_shadow_pop(value v_rt, value v_n_slots) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_shadow_pop(w->rt, (size_t)Long_val(v_n_slots));
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_shadow_pop_frame(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_shadow_pop_frame(w->rt);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_shadow_depth(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_shadow_depth(w->rt));
}

CAMLprim value stag_rt_ocaml_shadow_is_empty(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_true;
  }
  return Val_bool(stag_rt_shadow_is_empty(w->rt));
}

CAMLprim value stag_rt_ocaml_shadow_slot_count(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_shadow_slot_count(w->rt));
}

CAMLprim value stag_rt_ocaml_shadow_top_slots(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_shadow_top_slots(w->rt));
}

intnat stag_rt_ocaml_shadow_get(value v_rt, value v_index) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return 0;
  }
  void *ptr = stag_rt_shadow_get(w->rt, (size_t)Long_val(v_index));
  return (intnat)(uintptr_t)ptr;
}

CAMLprim value stag_rt_ocaml_shadow_get_bc(value v_rt, value v_index) {
  CAMLparam2(v_rt, v_index);
  CAMLreturn(caml_copy_nativeint(stag_rt_ocaml_shadow_get(v_rt, v_index)));
}

CAMLprim value stag_rt_ocaml_shadow_set(value v_rt, value v_index, intnat ptr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->rt != NULL) {
    stag_rt_shadow_set(
        w->rt, (size_t)Long_val(v_index), (void *)(uintptr_t)ptr);
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_shadow_set_bc(value v_rt,
                                           value v_index,
                                           value v_ptr) {
  return stag_rt_ocaml_shadow_set(v_rt, v_index, Nativeint_val(v_ptr));
}

/* =========================================================================
 * C-Backed Extra Root Slots
 * ========================================================================= */

CAMLprim value stag_rt_ocaml_root_slot_push(value v_rt, intnat ptr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(-1);
  }
  if (w->root_used == w->root_cap) {
    size_t new_cap = (w->root_cap == 0U) ? 64U : (w->root_cap * 2U);
    if (new_cap < w->root_cap || new_cap > SIZE_MAX / sizeof(void *)) {
      abort();
    }
    void **next = (void **)realloc(w->root_slots, new_cap * sizeof(void *));
    if (next == NULL) {
      abort();
    }
    w->root_slots = next;
    w->root_cap = new_cap;
  }
  size_t idx = w->root_used++;
  w->root_slots[idx] = (void *)(uintptr_t)ptr;
  return Val_long((intnat)idx);
}

CAMLprim value stag_rt_ocaml_root_slot_push_bc(value v_rt, value v_ptr) {
  return stag_rt_ocaml_root_slot_push(v_rt, Nativeint_val(v_ptr));
}

CAMLprim value stag_rt_ocaml_root_slot_pop(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w != NULL && w->root_used > 0U) {
    w->root_used--;
    w->root_slots[w->root_used] = NULL;
  }
  return Val_unit;
}

intnat stag_rt_ocaml_root_slot_get(value v_rt, value v_index) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL) {
    return 0;
  }
  size_t idx = (size_t)Long_val(v_index);
  if (idx >= w->root_used) {
    return 0;
  }
  return (intnat)(uintptr_t)w->root_slots[idx];
}

CAMLprim value stag_rt_ocaml_root_slot_get_bc(value v_rt, value v_index) {
  CAMLparam2(v_rt, v_index);
  CAMLreturn(caml_copy_nativeint(stag_rt_ocaml_root_slot_get(v_rt, v_index)));
}

CAMLprim value stag_rt_ocaml_root_slot_set(value v_rt,
                                           value v_index,
                                           intnat ptr) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL) {
    return Val_unit;
  }
  size_t idx = (size_t)Long_val(v_index);
  if (idx < w->root_used) {
    w->root_slots[idx] = (void *)(uintptr_t)ptr;
  }
  return Val_unit;
}

CAMLprim value stag_rt_ocaml_root_slot_set_bc(value v_rt,
                                              value v_index,
                                              value v_ptr) {
  return stag_rt_ocaml_root_slot_set(v_rt, v_index, Nativeint_val(v_ptr));
}

CAMLprim value stag_rt_ocaml_root_slot_count(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)w->root_used);
}

/* =========================================================================
 * Testing / Inspection Helpers
 * ========================================================================= */

typedef struct {
  void **items;
  size_t count;
  size_t cap;
} stag_block_vec_t;

static void block_vec_push(void *block, void *userdata) {
  stag_block_vec_t *v = (stag_block_vec_t *)userdata;
  if (v->count == v->cap) {
    size_t new_cap = (v->cap == 0U) ? 64U : (v->cap * 2U);
    if (new_cap < v->cap || new_cap > SIZE_MAX / sizeof(void *)) {
      abort();
    }
    void **next = (void **)realloc(v->items, new_cap * sizeof(void *));
    if (next == NULL) {
      abort();
    }
    v->items = next;
    v->cap = new_cap;
  }
  v->items[v->count++] = block;
}

static value block_vec_to_ocaml(stag_block_vec_t *v) {
  CAMLparam0();
  CAMLlocal2(v_arr, v_elem);
  if (v->count == 0U) {
    free(v->items);
    CAMLreturn(Atom(0));
  }
  v_arr = caml_alloc((mlsize_t)v->count, 0);
  for (size_t i = 0; i < v->count; i++) {
    v_elem = caml_copy_nativeint((intnat)(uintptr_t)v->items[i]);
    Store_field(v_arr, i, v_elem);
  }
  free(v->items);
  CAMLreturn(v_arr);
}

CAMLprim value stag_rt_ocaml_heap_blocks(value v_rt) {
  CAMLparam1(v_rt);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  stag_block_vec_t vec = {NULL, 0, 0};
  if (w != NULL && w->rt != NULL) {
    stag_rt_heap_iter(w->rt, block_vec_push, &vec);
  }
  CAMLreturn(block_vec_to_ocaml(&vec));
}

CAMLprim value stag_rt_ocaml_data_stack_blocks(value v_rt) {
  CAMLparam1(v_rt);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  stag_block_vec_t vec = {NULL, 0, 0};
  if (w != NULL && w->rt != NULL) {
    stag_rt_data_stack_iter(w->rt, block_vec_push, &vec);
  }
  CAMLreturn(block_vec_to_ocaml(&vec));
}

CAMLprim value stag_rt_ocaml_static_blocks(value v_rt) {
  CAMLparam1(v_rt);
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  stag_block_vec_t vec = {NULL, 0, 0};
  if (w != NULL && w->rt != NULL) {
    stag_rt_static_iter(w->rt, block_vec_push, &vec);
  }
  CAMLreturn(block_vec_to_ocaml(&vec));
}

CAMLprim value stag_rt_ocaml_gc_mark_stack_capacity(value v_rt) {
  stag_rt_ocaml_wrapper_t *w = Wrapper_val(v_rt);
  if (w == NULL || w->rt == NULL) {
    return Val_long(0);
  }
  return Val_long((intnat)stag_rt_gc_mark_stack_capacity(w->rt));
}
