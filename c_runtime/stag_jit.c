#include "stag_rt_internal.h"

#include <dlfcn.h>
#include <stdlib.h>

typedef void (*stag_jit_init_fn)(void);
typedef void *(*stag_jit_compile_fn)(const char *program, const char *lib,
                                     int64_t site, void *expr_s, void *expr_p,
                                     void *captures,
                                     char **error);

static stag_jit_compile_fn stag_jit_compile = NULL;

static void stag_jit_load(const char *lib) {
  const char *env = getenv("STAG_JIT_LIB");
  const char *path = (env != NULL && env[0] != '\0') ? env : lib;
  void *handle = dlopen(path, RTLD_NOW | RTLD_GLOBAL);
  if (handle == NULL) {
    stag_rt_fatal("Stag.Code.run: can't load %s: %s", path, dlerror());
  }
  stag_jit_init_fn init =
      (stag_jit_init_fn)dlsym(handle, "stag_jit_runner_init");
  stag_jit_compile_fn compile =
      (stag_jit_compile_fn)dlsym(handle, "stag_jit_runner_compile");
  if (init == NULL || compile == NULL) {
    stag_rt_fatal("Stag.Code.run: %s isn't a stag_jit_runner library", path);
  }
  init();
  stag_jit_compile = compile;
}

void *stag_jit_run(const char *program, const char *lib, int64_t site,
                   void *expr_s, void *expr_p, void *captures) {
  if (stag_jit_compile == NULL) {
    stag_jit_load(lib);
  }
  char *error = NULL;
  void *entry = stag_jit_compile(program, lib, site, expr_s, expr_p, captures,
                                 &error);
  if (entry == NULL) {
    stag_rt_fatal("Stag.Code.run: %s",
                  error != NULL ? error : "out of memory");
  }
  return entry;
}
