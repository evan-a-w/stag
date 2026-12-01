#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

void stag_jit_runner_init(void) {
  static char *argv[] = {"stag_jit_runner", NULL};
  caml_startup(argv);
}

/* As [Stag_jit.Session.compile]: the address of the entry, or NULL with
   [*error] a malloc'd message. */
void *stag_jit_runner_compile(const char *program, const char *lib,
                              int64_t site, void *expr_s, void *expr_p,
                              void *captures,
                              char **error) {
  CAMLparam0();
  CAMLlocalN(args, 6);
  CAMLlocal1(result);
  const value *compile = caml_named_value("stag_jit_runner_compile");
  args[0] = caml_copy_string(program);
  args[1] = caml_copy_string(lib);
  args[2] = Val_long(site);
  args[3] = caml_copy_nativeint((intnat)(uintptr_t)expr_s);
  args[4] = caml_copy_nativeint((intnat)(uintptr_t)expr_p);
  args[5] = caml_copy_nativeint((intnat)(uintptr_t)captures);
  result = caml_callbackN(*compile, 6, args);
  value payload = Field(result, 0);
  void *entry = NULL;
  if (Tag_val(result) == 0) {
    entry = (void *)(uintptr_t)Nativeint_val(payload);
  } else {
    size_t len = caml_string_length(payload);
    char *message = malloc(len + 1);
    if (message != NULL) {
      memcpy(message, String_val(payload), len);
      message[len] = '\0';
    }
    *error = message;
  }
  CAMLreturnT(void *, entry);
}
