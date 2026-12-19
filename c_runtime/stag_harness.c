/* The runtime side of [stag test -compiled] and [stag bench -compiled], shared
   by both runtimes through stag_rt.h.

   The host passes, in the environment:
   - STAG_HOST_FD: the file descriptor markers and replies are written to
     (stderr if unset);
   - STAG_COMMAND_FD: the file descriptor commands are read from (stdin if
     unset), so that the program's own stdin stays its own;
   - STAG_TEST_EXN_FIELDS: indexed by static exception id. 'i', 's' and 'e'
     indicate integer, string and empty payloads. Other types are unreported.
   - STAG_BENCH_FAKE_TICK_NS: unless 0, makes the bench clock fake, moving by
     this many nanoseconds at each read. */

#define _POSIX_C_SOURCE 200809L

#include "stag_rt.h"

#include <errno.h>
#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

static FILE *g_host = NULL;

static FILE *host(void) {
  if (g_host == NULL) {
    const char *fd = getenv("STAG_HOST_FD");
    if (fd != NULL && *fd != '\0') {
      g_host = fdopen(atoi(fd), "w");
      if (g_host == NULL) {
        fprintf(stderr, "Fatal error: STAG_HOST_FD=%s: %s\n", fd,
                strerror(errno));
        exit(2);
      }
    } else {
      g_host = stderr;
    }
  }
  return g_host;
}

static FILE *g_commands = NULL;

static FILE *commands(void) {
  if (g_commands == NULL) {
    const char *fd = getenv("STAG_COMMAND_FD");
    if (fd != NULL && *fd != '\0') {
      g_commands = fdopen(atoi(fd), "r");
      if (g_commands == NULL) {
        fprintf(stderr, "Fatal error: STAG_COMMAND_FD=%s: %s\n", fd,
                strerror(errno));
        exit(2);
      }
    } else {
      g_commands = stdin;
    }
  }
  return g_commands;
}

static int64_t env_int(const char *name) {
  const char *value = getenv(name);
  return (value == NULL) ? 0 : (int64_t)strtoll(value, NULL, 10);
}

/* The offset of the next byte written to [fd], or -1 if it is not a file. */
static int64_t offset(int fd) {
  off_t off = lseek(fd, 0, SEEK_CUR);
  return (off < 0) ? -1 : (int64_t)off;
}

static void flush_all(void) {
  fflush(stdout);
  fflush(stderr);
}

static void marker_prefix(const char *text) {
  flush_all();
  fprintf(host(), "%" PRId64 " %" PRId64 " %s", offset(STDOUT_FILENO),
          offset(STDERR_FILENO), text);
}

void stag_test_marker(const char *text) {
  marker_prefix(text);
  fputc('\n', host());
  fflush(host());
}

/* The program's own exit, as opposed to a crash or a fatal error. */
static void exit_marker(void) {
  if (stag_exit_requested()) stag_test_marker("exit");
}

/* Called first, so that output up to a crash, which kills the runner, is
   flushed by then, unless the crash interrupts a line. */
void stag_test_init(void) {
  setvbuf(stdout, NULL, _IOLBF, BUFSIZ);
  atexit(exit_marker);
}

/* Each evaluation of a local exception declaration has a fresh tag. The
   interpreter reports the declaration, so retain that identity for markers. */
typedef struct {
  int64_t tag;
  int64_t declaration;
  char field;
} test_tag_t;

static test_tag_t *test_tags;
static size_t tag_count;
static size_t tag_capacity;

static void init_test_tags(void) {
  if (test_tags != NULL) return;
  const char *fields = getenv("STAG_TEST_EXN_FIELDS");
  tag_count = fields == NULL ? 0 : strlen(fields);
  tag_capacity = tag_count < 16 ? 16 : tag_count;
  test_tags = calloc(tag_capacity, sizeof(*test_tags));
  if (test_tags == NULL) abort();
  for (size_t i = 0; i < tag_count; ++i)
    test_tags[i] = (test_tag_t){(int64_t)i, (int64_t)i, fields[i]};
}

int64_t stag_test_exn_fresh_id(const char *name, int64_t declaration) {
  init_test_tags();
  if (tag_count == tag_capacity) {
    size_t capacity = tag_capacity * 2;
    if (capacity > SIZE_MAX / sizeof(test_tag_t)) abort();
    test_tag_t *grown = realloc(test_tags, capacity * sizeof(test_tag_t));
    if (grown == NULL) abort();
    test_tags = grown;
    tag_capacity = capacity;
  }
  int64_t tag = stag_exn_fresh_id(name);
  test_tags[tag_count++] = (test_tag_t){tag, declaration, '-'};
  return tag;
}

static test_tag_t *test_tag(int64_t tag) {
  init_test_tags();
  size_t lo = 0, hi = tag_count;
  while (lo < hi) {
    size_t i = lo + (hi - lo) / 2;
    if (test_tags[i].tag == tag) return &test_tags[i];
    if (test_tags[i].tag < tag) lo = i + 1;
    else hi = i;
  }
  return NULL;
}

void stag_test_exn_field(int64_t tag, int64_t field) {
  test_tag_t *entry = test_tag(tag);
  if (entry != NULL) entry->field = (char)field;
}

void stag_test_marker_exn(const char *text, void *exn) {
  marker_prefix(text);
  int64_t tag = stag_exn_id(exn);
  test_tag_t *entry = test_tag(tag);
  int64_t id = entry != NULL ? entry->declaration : tag;
  fprintf(host(), " %" PRId64 " ", id);
  char field = entry != NULL ? entry->field : '-';
  void *bytes = field == 's' ? stag_exn_bytes(exn) : NULL;
  uint64_t header = stag_header_load(exn);
  if (field == 'i' && stag_header_kind(header) == STAG_KIND_BYTES &&
      stag_header_bytes_len(header) == 2U * sizeof(int64_t)) {
    int64_t value;
    memcpy(&value, (const char *)exn + sizeof(int64_t), sizeof(value));
    fprintf(host(), "i%" PRId64, value);
  } else if (bytes != NULL) {
    const unsigned char *data = (const unsigned char *)stag_string_data(bytes);
    size_t length = stag_string_len(bytes);
    fputc('s', host());
    for (size_t i = 0; i < length; i++) fprintf(host(), "%02x", (unsigned)data[i]);
  } else if (field == 'e' && stag_header_kind(header) == STAG_KIND_BYTES &&
             stag_header_bytes_len(header) == sizeof(int64_t)) {
    fputc('e', host());
  } else {
    fputc('-', host());
    field = '-';
  }
  fputc(' ', host());
  if (field != '-') stag_fprint_exn(host(), exn);
  else fprintf(host(), "<exn#%" PRId64 ">", id);
  fputc('\n', host());
  fflush(host());
}

/* =========================================================================
 * Bench server
 * ========================================================================= */

/* Commands, one per line:
   - [session K]: ends the current session, if any, and starts session [K]
     (a bench, with its argument evaluated), replying [ready] or [exn ...];
   - [run N]: in a session, runs [N] iterations, replying
     [ok NS HEAP_WORDS STACK_WORDS COLLECTIONS] or [exn ...];
   - the end of the commands ends the server. */

static int64_t g_start_ns = 0;
static int64_t g_start_counters[3];
static int64_t g_fake_tick = -1;
static int64_t g_fake_now = 0;
static int g_pending = 0;
static char g_line[128];

static int64_t now_ns(void) {
  if (g_fake_tick < 0) {
    g_fake_tick = env_int("STAG_BENCH_FAKE_TICK_NS");
    if (g_fake_tick <= 0) {
      g_fake_tick = 0;
    }
  }
  if (g_fake_tick > 0) {
    int64_t now = g_fake_now;
    g_fake_now += g_fake_tick;
    return now;
  }
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (int64_t)ts.tv_sec * 1000000000 + (int64_t)ts.tv_nsec;
}

static void reply(const char *text) {
  flush_all();
  fputs(text, host());
  fflush(host());
}

/* The next command in [g_line], or [false] at the end of the commands. */
static bool next_line(void) {
  if (g_pending) {
    g_pending = 0;
    return true;
  }
  flush_all();
  return fgets(g_line, (int)sizeof(g_line), commands()) != NULL;
}

/* Test commands, one per line, after the runner's [ready]:
   - [test I]: runs test [I], between markers [start I] and [end I] (or
     [exn I ...] if it raises);
   - the end of the commands ends the runner, after [done]. */
int64_t stag_test_next_index(void) {
  for (;;) {
    if (!next_line()) {
      return -1;
    }
    long long index = 0;
    if (sscanf(g_line, "test %lld", &index) == 1 && index >= 0) {
      return (int64_t)index;
    }
    reply("error malformed command\n");
  }
}

int64_t stag_bench_next_session(void) {
  for (;;) {
    if (!next_line()) {
      return -1;
    }
    long long session = 0;
    if (sscanf(g_line, "session %lld", &session) == 1 && session >= 0) {
      return (int64_t)session;
    }
    reply("error expected a session\n");
  }
}

int64_t stag_bench_next_run(void) {
  for (;;) {
    if (!next_line()) {
      return -1;
    }
    long long iterations = 0;
    if (sscanf(g_line, "run %lld", &iterations) == 1 && iterations >= 0) {
      return (int64_t)iterations;
    }
    if (strncmp(g_line, "session", 7) == 0) {
      g_pending = 1;
      return -1;
    }
    reply("error malformed command\n");
  }
}

void stag_bench_ready(void) { reply("ready\n"); }

void stag_bench_start(void) {
  stag_alloc_counters(g_start_counters);
  g_start_ns = now_ns();
}

void stag_bench_stop(void) {
  int64_t stop_ns = now_ns();
  int64_t counters[3];
  stag_alloc_counters(counters);
  flush_all();
  fprintf(host(), "ok %" PRId64 " %" PRId64 " %" PRId64 " %" PRId64 "\n",
          stop_ns - g_start_ns, counters[0] - g_start_counters[0],
          counters[1] - g_start_counters[1],
          counters[2] - g_start_counters[2]);
  fflush(host());
}

void stag_bench_exn(void *exn) {
  flush_all();
  fputs("exn ", host());
  stag_fprint_uncaught_exn(host(), exn);
  fflush(host());
}

