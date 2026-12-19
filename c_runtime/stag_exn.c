#define _XOPEN_SOURCE 700

#include "stag_rt_internal.h"

#include <errno.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

static const char *const k_default_exn_names[4] = {
    "Division_by_zero",
    "Invalid_argument",
    "Failure",
    "Sys_error",
};

/* Single default global runtime instance used by compiled Stag binaries. */
stag_rt_t *stag_rt_default_instance = NULL;

/* Without a default runtime, top = limit = NULL sends compiled code's pushes
 * to the slow path, which fails. */
static struct stag_shadow_stack_abi g_shadow_stack_none;

struct stag_shadow_stack_abi *stag_shadow_current = &g_shadow_stack_none;

void stag_rt_set_default(stag_rt_t *rt) {
  stag_rt_default_instance = rt;
  stag_shadow_current = (rt != NULL) ? &rt->ss.abi : &g_shadow_stack_none;
}

/* =========================================================================
 * Runtime Lifecycle
 * ========================================================================= */

stag_rt_t *stag_rt_create(void) {
  stag_rt_t *rt = (stag_rt_t *)calloc(1U, sizeof(stag_rt_t));
  if (rt == NULL) {
    stag_rt_fatal("out of memory (stag_rt_create)");
  }
  bool debug = getenv(STAG_GC_DEBUG_ENV_VAR) != NULL;
  rt->debug.junk_freed = debug;
  stag_heap_init_rt(rt);
  stag_static_init_rt(rt);
  stag_desc_pool_init_rt(rt);
  stag_stack_init_rt(rt);
  stag_gc_init_rt(rt, debug);
  stag_exn_init_rt(rt);
  rt->next_quote_stamp = STAG_INITIAL_QUOTE_STAMP;
  rt->argc = 0;
  rt->argv = NULL;
  rt->initialized = true;
  return rt;
}

void stag_rt_destroy(stag_rt_t *rt) {
  if (rt == NULL) {
    return;
  }
  if (rt == stag_rt_default_instance) {
    stag_rt_set_default(NULL);
  }
  if (rt->initialized) {
    stag_heap_finalize_handles_rt(rt);
    stag_prim_shutdown_rt(rt);
    stag_exn_shutdown_rt(rt);
    stag_gc_shutdown_rt(rt);
    stag_quote_shutdown_rt(rt);
    stag_stack_shutdown_rt(rt);
    stag_static_shutdown_rt(rt);
    stag_desc_pool_shutdown_rt(rt);
    stag_heap_shutdown_rt(rt);
    rt->initialized = false;
  }
  free(rt);
}

stag_rt_t *stag_rt_default(void) {
  return stag_rt_default_instance;
}

void stag_rt_default_uninitialized(const char *fn_name) {
  stag_rt_fatal("%s: runtime not initialized", fn_name);
}

void stag_rt_init(int argc, char **argv) {
  stag_rt_destroy(stag_rt_default_instance);
  stag_rt_t *rt = stag_rt_create();
  stag_rt_set_argv(rt, argc, argv);
  stag_rt_set_default(rt);
}

void stag_rt_shutdown(void) {
  fflush(stdout);
  fflush(stderr);
  stag_rt_destroy(stag_rt_default_instance);
}

/* =========================================================================
 * Exception State & Handling (Explicit-Instance)
 * ========================================================================= */

void stag_exn_init_rt(stag_rt_t *rt) {
  memset(&rt->exn, 0, sizeof(rt->exn));
}

void stag_exn_shutdown_rt(stag_rt_t *rt) {
  free((void *)rt->exn.names);
  for (size_t i = 0; i < rt->exn.fresh_names_count; i++) {
    free(rt->exn.fresh_names[i]);
  }
  free(rt->exn.fresh_names);
  memset(&rt->exn, 0, sizeof(rt->exn));
}

int64_t stag_rt_exn_fresh_id(stag_rt_t *rt, const char *name) {
  stag_rt_require(rt, "stag_rt_exn_fresh_id");
  size_t idx = rt->exn.fresh_names_count;
  if (idx >= ((size_t)1U << 61) || idx >= SIZE_MAX / sizeof(char *)) {
    stag_rt_fatal("stag_rt_exn_fresh_id: counter overflow");
  }
  if (idx >= rt->exn.fresh_names_cap) {
    size_t new_cap =
        (rt->exn.fresh_names_cap == 0U) ? 8U : rt->exn.fresh_names_cap * 2U;
    if (new_cap < idx + 1U || new_cap > SIZE_MAX / sizeof(char *)) {
      new_cap = idx + 1U;
    }
    char **grown =
        (char **)realloc(rt->exn.fresh_names, new_cap * sizeof(char *));
    if (grown == NULL) {
      stag_rt_fatal("out of memory (stag_rt_exn_fresh_id)");
    }
    rt->exn.fresh_names = grown;
    rt->exn.fresh_names_cap = new_cap;
  }
  char *copy = NULL;
  if (name != NULL) {
    size_t len = strlen(name);
    copy = (char *)malloc(len + 1U);
    if (copy == NULL) {
      stag_rt_fatal("out of memory (stag_rt_exn_fresh_id)");
    }
    memcpy(copy, name, len + 1U);
  }
  rt->exn.fresh_names[idx] = copy;
  rt->exn.fresh_names_count = idx + 1U;
  return STAG_FRESH_EXN_ID_BASE + (int64_t)idx;
}

void stag_rt_register_exn_names(stag_rt_t *rt,
                                size_t first_id,
                                const char *const *names,
                                size_t count) {
  stag_rt_require(rt, "stag_rt_register_exn_names");
  if (names == NULL || count == 0U) {
    return;
  }
  if (first_id > SIZE_MAX - count) {
    stag_rt_fatal("stag_rt_register_exn_names: count overflow (%zu + %zu)",
                  first_id, count);
  }
  size_t needed = first_id + count;
  if (needed > SIZE_MAX / sizeof(const char *)) {
    stag_rt_fatal("stag_rt_register_exn_names: count overflow (%zu)", needed);
  }
  if (needed > rt->exn.names_cap) {
    size_t new_cap = (rt->exn.names_cap == 0U) ? 8U : rt->exn.names_cap;
    while (new_cap < needed) {
      if (new_cap > SIZE_MAX / 2U) {
        new_cap = needed;
        break;
      }
      new_cap *= 2U;
    }
    if (new_cap > SIZE_MAX / sizeof(const char *)) {
      new_cap = needed;
    }
    const char **grown = (const char **)realloc(
        (void *)rt->exn.names, new_cap * sizeof(const char *));
    if (grown == NULL) {
      stag_rt_fatal("out of memory (stag_rt_register_exn_names)");
    }
    memset((void *)(grown + rt->exn.names_cap),
           0,
           (new_cap - rt->exn.names_cap) * sizeof(const char *));
    rt->exn.names = grown;
    rt->exn.names_cap = new_cap;
  }
  memcpy((void *)(rt->exn.names + first_id),
         names,
         count * sizeof(const char *));
  if (needed > rt->exn.names_count) {
    rt->exn.names_count = needed;
  }
}

void stag_rt_exn_push(stag_rt_t *rt, stag_exn_frame_t *frame) {
  stag_rt_require(rt, "stag_rt_exn_push");
  frame->shadow_frame = stag_rt_shadow_top_frame(rt);
  stag_data_stack_capture_rt(rt,
                             &frame->region_mark,
                             &frame->region_depth,
                             &frame->region_pos);
  frame->prev = rt->exn.top;
  rt->exn.top = frame;
}

void stag_rt_exn_pop(stag_rt_t *rt, stag_exn_frame_t *frame) {
  stag_rt_require(rt, "stag_rt_exn_pop");
  if (rt->exn.top != frame) {
    stag_rt_fatal("stag_rt_exn_pop: frame mismatch");
  }
  rt->exn.top = frame->prev;
  frame->prev = NULL;
}

void *stag_rt_take_pending_exn(stag_rt_t *rt) {
  stag_rt_require(rt, "stag_rt_take_pending_exn");
  void *exn = rt->exn.pending_exn;
  rt->exn.pending_exn = NULL;
  return exn;
}

int64_t stag_exn_id(const void *exn_block) {
  int64_t id = 0;
  memcpy(&id, exn_block, sizeof(id));
  return id;
}

/* Loads payload pointer word [1 + ptr_index] from an exception block (used for
 * built-in string exceptions where word 1 is the message pointer; general
 * user exceptions use mixed layouts starting at byte offset 8). */
void *stag_exn_payload_ptr(const void *exn_block, size_t ptr_index) {
  return stag_load_ptr(exn_block, 1U + ptr_index);
}

void *stag_rt_alloc_exn_unit(stag_rt_t *rt, int64_t exn_id) {
  void *block = stag_rt_gc_alloc(
      rt, stag_header_bytes(8ULL, STAG_COLOR_UNMARKED));
  memcpy(block, &exn_id, sizeof(exn_id));
  return block;
}

void *stag_rt_alloc_exn_string_len(stag_rt_t *rt,
                                   int64_t exn_id,
                                   const char *msg,
                                   size_t len) {
  void **roots = stag_rt_shadow_push(rt, 1U);
  roots[0] = stag_rt_string_alloc(rt, msg, len);
  void *block = stag_rt_gc_alloc(
      rt, stag_header_inline_bitmap(2U, UINT64_C(0x2), STAG_COLOR_UNMARKED));
  memcpy(block, &exn_id, sizeof(exn_id));
  stag_store_ptr(block, 1U, roots[0]);
  stag_rt_shadow_pop(rt, 1U);
  return block;
}

void *stag_rt_alloc_exn_string(stag_rt_t *rt, int64_t exn_id, const char *msg) {
  size_t len = (msg != NULL) ? strlen(msg) : 0U;
  return stag_rt_alloc_exn_string_len(rt, exn_id, (msg != NULL) ? msg : "", len);
}

static const char *lookup_exn_name(const stag_rt_t *rt, int64_t id) {
  if (id >= STAG_FRESH_EXN_ID_BASE) {
    uint64_t idx = (uint64_t)(id - STAG_FRESH_EXN_ID_BASE);
    if (idx < (uint64_t)rt->exn.fresh_names_count &&
        rt->exn.fresh_names[idx] != NULL) {
      return rt->exn.fresh_names[idx];
    }
    return NULL;
  }
  if (id >= 0 && (uint64_t)id < (uint64_t)rt->exn.names_count &&
      rt->exn.names[id] != NULL) {
    return rt->exn.names[id];
  }
  if (id >= 0 && id < 4) {
    return k_default_exn_names[id];
  }
  return NULL;
}

static void fprint_escaped_bytes(FILE *out, const char *data, size_t len) {
  fputc('"', out);
  for (size_t i = 0; i < len; i++) {
    unsigned char c = (unsigned char)data[i];
    switch (c) {
      case '\\': fputs("\\\\", out); break;
      case '"':  fputs("\\\"", out); break;
      case '\b': fputs("\\b", out); break;
      case '\n': fputs("\\n", out); break;
      case '\r': fputs("\\r", out); break;
      case '\t': fputs("\\t", out); break;
      default:
        if (c >= 0x20U && c < 0x7FU) {
          fputc((int)c, out);
        } else {
          fprintf(out, "\\%03u", (unsigned)c);
        }
        break;
    }
  }
  fputc('"', out);
}

static void *exn_bytes(stag_rt_t *rt, void *exn_block) {
  uint64_t h = stag_header_load(exn_block);
  if (stag_header_kind(h) == STAG_KIND_INLINE_BITMAP &&
      stag_header_inline_size_words(h) == 2U &&
      stag_header_inline_bitmap_bits(h) == UINT64_C(0x2)) {
    void *payload = stag_load_ptr(exn_block, 1U);
    if (!stag_is_non_pointer(payload) &&
        (payload == stag_empty_bytes() ||
         stag_rt_heap_block_start(rt, payload) == payload ||
         stag_static_is_block_base_rt(rt, payload)) &&
        stag_header_kind(stag_header_load(payload)) == STAG_KIND_BYTES) {
      return payload;
    }
  }
  return NULL;
}

void *stag_exn_bytes(void *exn_block) {
  return exn_bytes(stag_rt_require_default("stag_exn_bytes"), exn_block);
}

/* The exception, as [E "payload"], without a newline. */
static void stag_rt_fprint_exn(stag_rt_t *rt, FILE *out, void *exn_block) {
  if (exn_block == NULL || stag_is_non_pointer(exn_block)) {
    fputs("<invalid>", out);
    return;
  }
  int64_t id = stag_exn_id(exn_block);
  const char *name = lookup_exn_name(rt, id);
  if (name != NULL) {
    fputs(name, out);
  } else {
    fprintf(out, "<exn#%" PRId64 ">", id);
  }
  void *payload = exn_bytes(rt, exn_block);
  if (payload != NULL) {
    fputc(' ', out);
    fprint_escaped_bytes(out, stag_string_data(payload), stag_string_len(payload));
  }
}

static void stag_rt_fprint_uncaught_exn(stag_rt_t *rt, FILE *out, void *exn_block) {
  fputs("Uncaught exception ", out);
  stag_rt_fprint_exn(rt, out, exn_block);
  fputc('\n', out);
}

void stag_fprint_exn(void *out, void *exn_block) {
  stag_rt_fprint_exn(stag_rt_require_default("stag_fprint_exn"), (FILE *)out,
                     exn_block);
}

void stag_fprint_uncaught_exn(void *out, void *exn_block) {
  stag_rt_fprint_uncaught_exn(
      stag_rt_require_default("stag_fprint_uncaught_exn"), (FILE *)out, exn_block);
}

STAG_NORETURN void stag_rt_raise(stag_rt_t *rt, void *exn_block) {
  stag_rt_require(rt, "stag_rt_raise");
  if (rt->exn.top != NULL) {
    stag_exn_frame_t *frame = rt->exn.top;
    rt->exn.top = frame->prev;
    frame->prev = NULL;
    rt->exn.pending_exn = exn_block;
    stag_shadow_unwind_rt(rt, frame->shadow_frame);
    stag_data_stack_unwind_rt(rt,
                              frame->region_mark,
                              frame->region_depth,
                              frame->region_pos);
    stag_shadow_clear_dead_region_ptrs_rt(rt);
    _longjmp(frame->env, 1);
  }

  fflush(stdout);
  stag_rt_fprint_uncaught_exn(rt, stderr, exn_block);
  fflush(stderr);
  exit(2);
}

/* =========================================================================
 * Default Global-Instance Exception Wrappers & Fatal Errors
 * ========================================================================= */

void stag_register_exn_names(size_t first_id,
                             const char *const *names,
                             size_t count) {
  stag_rt_register_exn_names(stag_rt_require_default("stag_register_exn_names"),
                             first_id, names, count);
}

int64_t stag_exn_fresh_id(const char *name) {
  return stag_rt_exn_fresh_id(stag_rt_require_default("stag_exn_fresh_id"),
                              name);
}

void stag_exn_push(stag_exn_frame_t *frame) {
  stag_rt_exn_push(stag_rt_require_default("stag_exn_push"), frame);
}

void stag_exn_pop(stag_exn_frame_t *frame) {
  stag_rt_exn_pop(stag_rt_require_default("stag_exn_pop"), frame);
}

STAG_NORETURN void stag_raise(void *exn_block) {
  stag_rt_raise(stag_rt_require_default("stag_raise"), exn_block);
}

void *stag_take_pending_exn(void) {
  return stag_rt_take_pending_exn(stag_rt_require_default("stag_take_pending_exn"));
}

void *stag_alloc_exn_unit(int64_t exn_id) {
  return stag_rt_alloc_exn_unit(stag_rt_require_default("stag_alloc_exn_unit"),
                                exn_id);
}

void *stag_alloc_exn_string_len(int64_t exn_id, const char *msg, size_t len) {
  return stag_rt_alloc_exn_string_len(
      stag_rt_require_default("stag_alloc_exn_string_len"), exn_id, msg, len);
}

void *stag_alloc_exn_string(int64_t exn_id, const char *msg) {
  return stag_rt_alloc_exn_string(stag_rt_require_default("stag_alloc_exn_string"),
                                  exn_id, msg);
}

STAG_NORETURN void stag_match_failure(const char *loc) {
  fflush(stdout);
  if (loc != NULL && loc[0] != '\0') {
    fprintf(stderr, "Fatal error: match failure at %s\n", loc);
  } else {
    fprintf(stderr, "Fatal error: match failure\n");
  }
  fflush(stderr);
  exit(2);
}

STAG_NORETURN void stag_reached_error(const char *loc) {
  fflush(stdout);
  if (loc != NULL && loc[0] != '\0') {
    fprintf(stderr, "Fatal error: reached unreachable code at %s\n", loc);
  } else {
    fprintf(stderr, "Fatal error: reached unreachable code\n");
  }
  fflush(stderr);
  exit(2);
}

STAG_NORETURN void stag_rt_reached_error(stag_rt_t *rt, const char *loc) {
  (void)rt;
  stag_reached_error(loc);
}

STAG_NORETURN void stag_rt_runtime_error(stag_rt_t *rt,
                                         const char *loc,
                                         const char *msg) {
  (void)rt;
  fflush(stdout);
  const char *text = (msg != NULL) ? msg : "runtime error";
  if (loc != NULL && loc[0] != '\0') {
    fprintf(stderr, "Fatal error: %s: %s\n", loc, text);
  } else {
    fprintf(stderr, "Fatal error: %s\n", text);
  }
  fflush(stderr);
  exit(2);
}

STAG_NORETURN void stag_runtime_error(const char *loc, const char *msg) {
  stag_rt_runtime_error(stag_rt_default(), loc, msg);
}

/* Whether [stag_exit] is exiting the process: for [atexit] handlers to tell
   the program's own exit from its runtime's fatal errors. */
static int64_t g_exit_requested = 0;

STAG_NORETURN void stag_exit(int64_t code) {
  if (code < 0 || code > 255) {
    int stdout_err = fflush(stdout);
    fprintf(stderr, "Error: exit %" PRId64 ": the exit code must be in 0..255\n", code);
    int stderr_err = fflush(stderr);
    if (stdout_err != 0 || stderr_err != 0) {
      _exit(1);
    }
    exit(1);
  }
  errno = 0;
  if (fflush(stdout) != 0) {
    int err = errno;
    fprintf(stderr, "Error: Writing to stdout failed: %s\n",
            strerror(err != 0 ? err : EIO));
    (void)fflush(stderr);
    _exit(code == 0 ? 1 : (int)code);
  }
  if (fflush(stderr) != 0) {
    _exit((int)code);
  }
  g_exit_requested = 1;
  exit((int)code);
}

int64_t stag_exit_requested(void) { return g_exit_requested; }
