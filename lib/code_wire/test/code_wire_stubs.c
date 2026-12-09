/* Code through the C runtime's reader and writer: [bytes] (with [num_statics]
   references, each to a distinct immortal static) built into a code value,
   then written back as for Stag.Code.run. Returns the bytes written, and for
   each reference they make, the index of the static in [bytes]' references. */

#include <caml/alloc.h>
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
      rt, stag_header_scanned((uint32_t)num_statics, 0U, STAG_COLOR_IMMORTAL));
  for (size_t i = 0; i < num_statics; i++) {
    statics[i] = stag_rt_static_alloc(
        rt, stag_header_scanned(1U, 1U, STAG_COLOR_IMMORTAL));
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
