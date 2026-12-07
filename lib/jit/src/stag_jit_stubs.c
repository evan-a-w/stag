#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdint.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

/* The address of a symbol of the process, or 0. */
value stag_jit_dlsym_default(value name) {
  CAMLparam1(name);
  void *addr = dlsym(RTLD_DEFAULT, String_val(name));
  CAMLreturn(caml_copy_nativeint((intnat)(uintptr_t)addr));
}

/* Loads the shared library at [path] for good, its symbols visible to those
   loaded later, and the address of its symbol [name]. */
value stag_jit_dlopen(value path, value name) {
  CAMLparam2(path, name);
  void *handle = dlopen(String_val(path), RTLD_NOW | RTLD_GLOBAL);
  if (handle == NULL) {
    caml_failwith(dlerror());
  }
  void *addr = dlsym(handle, String_val(name));
  if (addr == NULL) {
    caml_failwith(dlerror());
  }
  CAMLreturn(caml_copy_nativeint((intnat)(uintptr_t)addr));
}

value stag_jit_read_cstring(value addr) {
  CAMLparam1(addr);
  CAMLreturn(caml_copy_string((const char *)(uintptr_t)Nativeint_val(addr)));
}

value stag_jit_read_int(value addr) {
  return Val_long(*(const int64_t *)(uintptr_t)Nativeint_val(addr));
}

typedef void (*stag_register_seals_fn)(const void *entries, uint64_t count);

static stag_register_seals_fn g_host_register_seals = NULL;

void stag_jit_set_register_seals(stag_register_seals_fn fn) {
  g_host_register_seals = fn;
}

value stag_jit_register_seals(value bytes) {
  CAMLparam1(bytes);
  mlsize_t len = caml_string_length(bytes);
  if (len >= 12U && g_host_register_seals != NULL) {
    g_host_register_seals(Bytes_val(bytes), (uint64_t)(len / 12U));
  }
  CAMLreturn(Val_unit);
}
