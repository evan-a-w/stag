/* Code through the C runtime's reader and writer: [bytes] (with [num_statics]
   references, each to a distinct immortal static) built into a code value,
   then written back as for Stag.Code.run. Returns the bytes written, and for
   each reference they make, the index of the static in [bytes]' references. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "stag_rt.h"

/* One (byte size, pointer word indices) per plain capture, in template order.
   Root the source pointers independently of the code's own bitmap, then drop
   those roots and collect before inspecting the boxes. */
static void **build_captured(stag_rt_t *rt, value bytes, void **statics,
                             value layouts, void **code) {
  size_t n = Wosize_val(layouts);
  size_t ptrs = 0U;
  for (size_t i = 0; i < n; i++) {
    ptrs += Wosize_val(Field(Field(layouts, i), 1));
  }
  void **srcs = calloc(n == 0U ? 1U : n, sizeof(void *));
  if (srcs == NULL) caml_raise_out_of_memory();
  void **roots = ptrs == 0U ? NULL : stag_rt_shadow_push(rt, ptrs);
  size_t next = 0U;
  for (size_t i = 0; i < n; i++) {
    value layout = Field(layouts, i);
    size_t size = Long_val(Field(layout, 0));
    value indices = Field(layout, 1);
    srcs[i] = malloc(size == 0U ? 1U : size);
    if (srcs[i] == NULL) caml_raise_out_of_memory();
    memset(srcs[i], (int)(i + 1U), size);
    for (size_t j = 0; j < Wosize_val(indices); j++) {
      size_t word = Long_val(Field(indices, j));
      if (word >= size / sizeof(void *)) {
        caml_invalid_argument("capture pointer outside test source");
      }
      roots[next] = stag_rt_string_alloc(rt, "captured", 8U);
      ((void **)srcs[i])[word] = roots[next++];
    }
  }
  *code = stag_rt_quote_build_captured(rt, String_val(bytes),
                                        caml_string_length(bytes), statics,
                                        NULL, 0U, 0, srcs, n);
  if (ptrs > 0U) stag_rt_shadow_pop(rt, ptrs);
  return srcs;
}

static void free_sources(void **srcs, size_t n) {
  for (size_t i = 0; i < n; i++) free(srcs[i]);
  free(srcs);
}

CAMLprim value stag_code_wire_test_through_c(value v_bytes, value v_num_statics,
                                             value v_layouts) {
  CAMLparam3(v_bytes, v_num_statics, v_layouts);
  CAMLlocal4(v_out, v_refs, v_result, v_order);
  size_t num_statics = (size_t)Long_val(v_num_statics);
  stag_rt_t *rt = stag_rt_create();
  void **statics = stag_rt_static_alloc(
      rt, stag_header_ptr_only((uint64_t)num_statics, STAG_COLOR_IMMORTAL));
  for (size_t i = 0; i < num_statics; i++) {
    statics[i] = stag_rt_static_alloc(
        rt, stag_header_bytes(8ULL, STAG_COLOR_IMMORTAL));
  }
  void **roots = stag_rt_shadow_push(rt, 3U);
  size_t n = Wosize_val(v_layouts);
  v_order = caml_alloc_tuple(n);
  void **srcs = NULL;
  if (n == 0U) {
    roots[0] = stag_rt_quote_deserialize(rt, String_val(v_bytes),
                                         caml_string_length(v_bytes),
                                         num_statics == 0U ? NULL : statics);
  } else {
    srcs = build_captured(rt, v_bytes, statics, v_layouts, &roots[0]);
    stag_rt_gc_collect(rt);
  }
  roots[2] = stag_rt_code_erase_run(rt, roots[0], "test", &roots[1]);
  const uint64_t *words = (const uint64_t *)roots[2];
  size_t num_refs = (size_t)words[0];
  if (n > 0U) {
    if (stag_block_size_words(words, stag_header_load(words)) !=
        1U + num_refs + n) {
      caml_failwith("unexpected number of capture boxes");
    }
    roots[0] = NULL;
    /* Finalising the code releases its slots only after marking. At the
       second collection only the erased captures block protects the boxes. */
    stag_rt_gc_collect(rt);
    stag_rt_gc_collect(rt);
    for (size_t i = 0; i < n; i++) {
      void *box = (void *)(uintptr_t)words[1U + num_refs + i];
      if (!stag_rt_heap_is_live(rt, box)) {
        caml_failwith("lost capture box during collection");
      }
      /* Erasure emits in first-use order. Identify the actual payloads
         independently of the serialised metadata the OCaml reader sees. */
      uint64_t box_words = stag_block_size_words(box, stag_header_load(box));
      size_t source = n;
      for (size_t k = 0; k < n; k++) {
        size_t size = Long_val(Field(Field(v_layouts, k), 0));
        if (box_words == (size + 7U) / 8U && memcmp(box, srcs[k], size) == 0) {
          if (source != n) caml_failwith("ambiguous test capture payload");
          source = k;
        }
      }
      if (source == n) {
        caml_failwith("capture box changed during round trip");
      }
      Store_field(v_order, i, Val_long(source));
      value indices = Field(Field(v_layouts, source), 1);
      for (size_t j = 0; j < Wosize_val(indices); j++) {
        size_t word = Long_val(Field(indices, j));
        if (!stag_rt_heap_is_live(rt, ((void **)box)[word])) {
          caml_failwith("lost captured pointer during collection");
        }
      }
    }
    free_sources(srcs, n);
  }
  v_refs = caml_alloc_tuple(num_refs == 0U ? 1U : num_refs);
  for (size_t i = 0; i < num_refs; i++) {
    intnat index = -1;
    for (size_t j = 0; j < num_statics; j++) {
      if ((uint64_t)(uintptr_t)statics[j] == words[1U + i]) {
        index = (intnat)j;
      }
    }
    Store_field(v_refs, i, Val_long(index));
  }
  size_t len = stag_string_len(roots[1]);
  v_out = caml_alloc_initialized_string(len, stag_string_data(roots[1]));
  stag_rt_shadow_pop(rt, 3U);
  stag_rt_destroy(rt);
  v_result = caml_alloc_tuple(4U);
  Store_field(v_result, 0, v_out);
  Store_field(v_result, 1, v_refs);
  Store_field(v_result, 2, Val_long(num_refs));
  Store_field(v_result, 3, v_order);
  CAMLreturn(v_result);
}

/* Rejection is fatal; the caller runs this in a child process. */
CAMLprim value stag_code_wire_test_c_reads(value v_bytes, value v_layouts) {
  CAMLparam2(v_bytes, v_layouts);
  stag_rt_t *rt = stag_rt_create();
  void **roots = stag_rt_shadow_push(rt, 1U);
  void **srcs = build_captured(rt, v_bytes, NULL, v_layouts, &roots[0]);
  free_sources(srcs, Wosize_val(v_layouts));
  stag_rt_shadow_pop(rt, 1U);
  stag_rt_destroy(rt);
  CAMLreturn(Val_unit);
}
