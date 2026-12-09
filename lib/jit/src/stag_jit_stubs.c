#define _GNU_SOURCE
#include <dlfcn.h>
#include <stdint.h>
#include <stdlib.h>

#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

#include "stag_rt.h"

static value copy_ptr(const void *ptr) {
  return caml_copy_nativeint((intnat)(uintptr_t)ptr);
}

static void *ptr_val(value v) { return (void *)(uintptr_t)Nativeint_val(v); }

/* The address of a symbol of the process, or 0. */
value stag_jit_dlsym_default(value name) {
  CAMLparam1(name);
  CAMLreturn(copy_ptr(dlsym(RTLD_DEFAULT, String_val(name))));
}

/* Loads the shared library at [path], its symbols visible to those loaded
   later if [global], and returns its handle. */
value stag_jit_dlopen(value path, value global) {
  CAMLparam2(path, global);
  int flags = RTLD_NOW | (Bool_val(global) ? RTLD_GLOBAL : RTLD_LOCAL);
  void *handle = dlopen(String_val(path), flags);
  if (handle == NULL) {
    caml_failwith(dlerror());
  }
  CAMLreturn(copy_ptr(handle));
}

/* The address of the symbol [name] of the library [handle]. */
value stag_jit_dlsym(value handle, value name) {
  CAMLparam2(handle, name);
  void *addr = dlsym(ptr_val(handle), String_val(name));
  if (addr == NULL) {
    caml_failwith(dlerror());
  }
  CAMLreturn(copy_ptr(addr));
}

value stag_jit_dlclose(value handle) {
  CAMLparam1(handle);
  if (dlclose(ptr_val(handle)) != 0) {
    caml_failwith(dlerror());
  }
  CAMLreturn(Val_unit);
}

/* Calls [fn], a [void (void)] function of a loaded module. */
value stag_jit_call_void(value fn) {
  CAMLparam1(fn);
  ((void (*)(void))ptr_val(fn))();
  CAMLreturn(Val_unit);
}

/* A record for the owner of a run object whose owner cell is at [cell]. */
value stag_jit_owner_create(value cell) {
  CAMLparam1(cell);
  stag_jit_owner_t *owner = malloc(sizeof(stag_jit_owner_t));
  if (owner == NULL) {
    caml_raise_out_of_memory();
  }
  owner->handle.kind = STAG_HANDLE_JIT_OWNER;
  owner->block = NULL;
  owner->cell = (void **)ptr_val(cell);
  CAMLreturn(copy_ptr(owner));
}

value stag_jit_owner_is_held(value owner) {
  return Val_bool(((stag_jit_owner_t *)ptr_val(owner))->block != NULL);
}

value stag_jit_owner_free(value owner) {
  CAMLparam1(owner);
  free(ptr_val(owner));
  CAMLreturn(Val_unit);
}

value stag_jit_read_cstring(value addr) {
  CAMLparam1(addr);
  CAMLreturn(caml_copy_string((const char *)ptr_val(addr)));
}

value stag_jit_read_int(value addr) {
  return Val_long(*(const int64_t *)ptr_val(addr));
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
