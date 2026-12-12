/* Code through the C runtime's reader and writer: [bytes] (with [num_statics]
   references, each to a distinct immortal static) built into a code value,
   then written back as for Stag.Code.run. Returns the bytes written, and for
   each reference they make, the index of the static in [bytes]' references. */

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <string.h>

#include "stag_rt.h"

CAMLprim value stag_code_wire_test_through_c(value v_bytes,
                                             value v_num_statics) {
  CAMLparam2(v_bytes, v_num_statics);
  CAMLlocal3(v_out, v_refs, v_result);
  size_t num_statics = (size_t)Long_val(v_num_statics);
  stag_rt_t *rt = stag_rt_create();
  void **statics = stag_rt_static_alloc(
      rt, stag_header_ptr_only((uint64_t)num_statics, STAG_COLOR_IMMORTAL));
  for (size_t i = 0; i < num_statics; i++) {
    statics[i] = stag_rt_static_alloc(
        rt, stag_header_bytes(8ULL, STAG_COLOR_IMMORTAL));
  }
  void **roots = stag_rt_shadow_push(rt, 2U);
  roots[0] = stag_rt_quote_deserialize(rt, String_val(v_bytes),
                                       caml_string_length(v_bytes),
                                       num_statics == 0U ? NULL : statics);
  void *block = stag_rt_code_erase_run(rt, roots[0], "test", &roots[1]);
  const uint64_t *words = (const uint64_t *)block;
  size_t num_refs = (size_t)words[0];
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
  stag_rt_shadow_pop(rt, 2U);
  stag_rt_destroy(rt);
  v_result = caml_alloc_tuple(3U);
  Store_field(v_result, 0, v_out);
  Store_field(v_result, 1, v_refs);
  Store_field(v_result, 2, Val_long(num_refs));
  CAMLreturn(v_result);
}

/* [bytes] read by the C runtime's reader, as code built with [num_captures]
   captures of one word (scalar). A reader that rejects them is fatal: the
   caller runs this in a child process. */
CAMLprim value stag_code_wire_test_c_reads(value v_bytes, value v_num_captures) {
  CAMLparam2(v_bytes, v_num_captures);
  size_t num_captures = (size_t)Long_val(v_num_captures);
  if (num_captures > 4U) {
    caml_invalid_argument("stag_code_wire_test_c_reads: num_captures > 4");
  }
  stag_rt_t *rt = stag_rt_create();
  int64_t word = 0;
  void *srcs[4] = {&word, &word, &word, &word};
  void **roots = stag_rt_shadow_push(rt, 1U);
  roots[0] = stag_rt_quote_build_captured(
      rt, String_val(v_bytes), caml_string_length(v_bytes), NULL, NULL, 0U, 0,
      srcs, (uint64_t)num_captures);
  stag_rt_shadow_pop(rt, 1U);
  stag_rt_destroy(rt);
  CAMLreturn(Val_unit);
}
