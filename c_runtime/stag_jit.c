#include "stag_rt.h"

#include <dlfcn.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Self-contained (no stag_rt_internal.h), so that the stag runtime archive
   links it too. */
#if defined(__GNUC__) || defined(__clang__)
__attribute__((noreturn, format(printf, 1, 2)))
#endif
static void jit_fatal(const char *fmt, ...) {
  va_list ap;
  fflush(stdout);
  fprintf(stderr, "stag runtime fatal error: ");
  va_start(ap, fmt);
  vfprintf(stderr, fmt, ap);
  va_end(ap);
  fputc('\n', stderr);
  fflush(stderr);
  abort();
}

typedef void (*stag_jit_register_seals_fn)(const void *entries, uint64_t count);
typedef void (*stag_jit_init_fn)(stag_jit_register_seals_fn register_seals);
typedef void *(*stag_jit_compile_fn)(const char *program, const char *lib,
                                     int64_t site, const char *ast_data,
                                     int64_t ast_len, void *captures,
                                     void **owner, char **error);

static stag_jit_compile_fn stag_jit_compile = NULL;

static void stag_jit_load(const char *lib) {
  const char *env = getenv("STAG_JIT_LIB");
  const char *path = (env != NULL && env[0] != '\0') ? env : lib;
  void *handle = dlopen(path, RTLD_NOW | RTLD_LOCAL);
  if (handle == NULL) {
    jit_fatal("Stag.Code.run: can't load %s: %s", path, dlerror());
  }
  stag_jit_init_fn init =
      (stag_jit_init_fn)dlsym(handle, "stag_jit_runner_init");
  stag_jit_compile_fn compile =
      (stag_jit_compile_fn)dlsym(handle, "stag_jit_runner_compile");
  if (init == NULL || compile == NULL) {
    jit_fatal("Stag.Code.run: %s isn't a stag_jit_runner library", path);
  }
  init(&stag_quote_register_seals);
  stag_jit_compile = compile;
}

typedef void (*stag_jit_entry_fn)(void *dst_s, void *dst_p, void *captures);

void stag_jit_run(const char *program, const char *lib, int64_t site,
                  void *ast_bytes, void *captures, void *dst_s, void *dst_p) {
  if (stag_jit_compile == NULL) {
    stag_jit_load(lib);
  }
  const char *ast_data = stag_string_data(ast_bytes);
  int64_t ast_len = (int64_t)stag_string_len(ast_bytes);
  char *error = NULL;
  void *owner_record = NULL;
  void *entry = stag_jit_compile(program, lib, site, ast_data, ast_len,
                                 captures, &owner_record, &error);
  stag_jit_owner_t *owner = owner_record;
  if (entry == NULL || owner == NULL) {
    jit_fatal("Stag.Code.run: %s",
                  error != NULL ? error : "out of memory");
  }
  /* A module whose owner was swept (or a new one) gets a fresh owner. The
     caller keeps the captures in shadow slots, so this may collect; nothing
     allocates between here and the entry storing its owner. */
  if (owner->block == NULL) {
    stag_quote_install_handle_finalizer();
    void *block = stag_gc_alloc(stag_header_handle(0U));
    uint64_t id = (uint64_t)(uintptr_t)owner | STAG_JIT_OWNER_TAG;
    memcpy(block, &id, sizeof(id));
    owner->block = block;
  }
  *owner->cell = owner->block;
  ((stag_jit_entry_fn)entry)(dst_s, dst_p, captures);
}
