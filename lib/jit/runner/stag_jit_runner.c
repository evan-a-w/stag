#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

typedef void (*stag_register_seals_fn)(const void *entries, uint64_t count);
extern void stag_jit_set_register_seals(stag_register_seals_fn fn);

void stag_jit_runner_init(stag_register_seals_fn register_seals) {
  static char *argv[] = {"stag_jit_runner", NULL};
  stag_jit_set_register_seals(register_seals);
  caml_startup(argv);
}

/* As [Stag_jit.Session.compile]: the address of the entry and [*owner] its
   run object's owner record, or NULL with [*error] a malloc'd message. */
void *stag_jit_runner_compile(const char *program, const char *lib,
                              int64_t site, const char *ast_data,
                              int64_t ast_len, void *captures,
                              void **owner, char **error) {
  CAMLparam0();
  CAMLlocalN(args, 5);
  CAMLlocal1(result);
  const value *compile = caml_named_value("stag_jit_runner_compile");
  args[0] = caml_copy_string(program);
  args[1] = caml_copy_string(lib);
  args[2] = Val_long(site);
  args[3] = caml_alloc_initialized_string((mlsize_t)ast_len, ast_data);
  args[4] = caml_copy_nativeint((intnat)(uintptr_t)captures);
  result = caml_callbackN(*compile, 5, args);
  value payload = Field(result, 0);
  void *entry = NULL;
  if (Tag_val(result) == 0) {
    entry = (void *)(uintptr_t)Nativeint_val(Field(payload, 0));
    *owner = (void *)(uintptr_t)Nativeint_val(Field(payload, 1));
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
