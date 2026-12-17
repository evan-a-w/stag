#define _XOPEN_SOURCE 700

#include "stag_rt.h"

#include <dirent.h>
#include <errno.h>
#include <setjmp.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

_Static_assert(sizeof(jmp_buf) < STAG_EXN_FRAME_OFF_SHADOW_FRAME,
               "jmp_buf must fit before Stag exn frame metadata at offset 472");
_Static_assert(sizeof(stag_exn_frame_t) == STAG_EXN_FRAME_BYTES,
               "stag_exn_frame_t must be 512 bytes");
_Static_assert(offsetof(stag_exn_frame_t, env) == 0U &&
                   offsetof(stag_exn_frame_t, shadow_frame) ==
                       STAG_EXN_FRAME_OFF_SHADOW_FRAME &&
                   offsetof(stag_exn_frame_t, region_mark) ==
                       STAG_EXN_FRAME_OFF_REGION_MARK &&
                   offsetof(stag_exn_frame_t, region_depth) ==
                       STAG_EXN_FRAME_OFF_REGION_DEPTH &&
                   offsetof(stag_exn_frame_t, region_pos) ==
                       STAG_EXN_FRAME_OFF_REGION_POS &&
                   offsetof(stag_exn_frame_t, prev) ==
                       STAG_EXN_FRAME_OFF_PREV,
               "stag_exn_frame_t field offsets must match stag_runtime/exn.stag");
_Static_assert(sizeof(stag_gc_stats_t) == 48,
               "stag_gc_stats_t layout must match Gc.fill_stats");
_Static_assert(offsetof(stag_gc_stats_t, collections) == 0 &&
                   offsetof(stag_gc_stats_t, marked_blocks) == 8 &&
                   offsetof(stag_gc_stats_t, marked_words) == 16 &&
                   offsetof(stag_gc_stats_t, freed_blocks) == 24 &&
                   offsetof(stag_gc_stats_t, freed_words) == 32 &&
                   offsetof(stag_gc_stats_t, live_words) == 40,
               "stag_gc_stats_t field offsets must match Gc.fill_stats");

extern void stag_gc_fill_stats(stag_gc_stats_t *out);

/* The shadow stack state compiled code pushes on (see stack.stag). */
typedef struct stag_shadow_stack {
  char *top;
  char *limit;
  void *frame;
  char *chunk_start;
} stag_os_shadow_stack_t;

_Static_assert(offsetof(stag_os_shadow_stack_t, top) ==
                       STAG_SHADOW_STACK_OFF_TOP &&
                   offsetof(stag_os_shadow_stack_t, limit) ==
                       STAG_SHADOW_STACK_OFF_LIMIT &&
                   offsetof(stag_os_shadow_stack_t, frame) ==
                       STAG_SHADOW_STACK_OFF_FRAME &&
                   offsetof(stag_os_shadow_stack_t, chunk_start) ==
                       STAG_SHADOW_STACK_OFF_CHUNK_START,
               "shadow stack offsets must match stag_abi.h");

static stag_os_shadow_stack_t stag_os_shadow_stack_state;

/* Before initialisation, top = limit = NULL sends a push to the slow path,
   which fails. */
struct stag_shadow_stack *stag_shadow_current = &stag_os_shadow_stack_state;

void *stag_os_shadow_stack(void) {
  return &stag_os_shadow_stack_state;
}

void *stag_os_stdin(void) {
  return (void *)stdin;
}

void *stag_os_stdout(void) {
  return (void *)stdout;
}

void *stag_os_stderr(void) {
  return (void *)stderr;
}

int32_t stag_os_get_errno(void) {
  return (int32_t)errno;
}

void stag_os_clear_errno(void) {
  errno = 0;
}

int32_t stag_os_eio(void) {
  return (int32_t)EIO;
}

uint8_t stag_os_file_exists(const char *path) {
  struct stat st;
  return (stat(path, &st) == 0) ? 1U : 0U;
}

const char *stag_os_readdir_name(void *dir) {
  struct dirent *ent = readdir((DIR *)dir);
  return (ent != NULL) ? ent->d_name : NULL;
}

int32_t stag_os_mkdir(const char *path, int32_t mode) {
  return (int32_t)mkdir(path, (mode_t)mode);
}

void *stag_os_alloc_aligned(size_t align, size_t bytes) {
  void *ptr = NULL;
  if (posix_memalign(&ptr, align, bytes) != 0) {
    return NULL;
  }
  return ptr;
}

_Noreturn void stag_os_longjmp(void *env, int32_t val) {
  _longjmp(*(jmp_buf *)env, (int)val);
}

void stag_os_call_finalizer(void *fn, void *block, void *userdata) {
  void (*cb)(void *, void *) = NULL;
  memcpy(&cb, &fn, sizeof(cb));
  cb(block, userdata);
}

int64_t stag_os_ctz64(uint64_t x) {
  return (x == 0ULL) ? 64 : (int64_t)__builtin_ctzll(x);
}

stag_gc_stats_t stag_gc_stats(void) {
  stag_gc_stats_t stats;
  memset(&stats, 0, sizeof(stats));
  stag_gc_fill_stats(&stats);
  return stats;
}
