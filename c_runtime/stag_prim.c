#define _POSIX_C_SOURCE 200809L

#include "stag_rt_internal.h"

#include <dirent.h>
#include <errno.h>
#include <inttypes.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

void stag_rt_set_argv(stag_rt_t *rt, int argc, char **argv) {
  stag_rt_require(rt, "stag_rt_set_argv");
  rt->argc = (argc > 0 && argv != NULL) ? argc : 0;
  rt->argv = argv;
}

void stag_prim_shutdown_rt(stag_rt_t *rt) {
  rt->argc = 0;
  rt->argv = NULL;
}

/* =========================================================================
 * Internal Helpers (parameterized on stag_rt_t *rt)
 * ========================================================================= */

STAG_NORETURN static void raise_sys_error_msg(stag_rt_t *rt, const char *msg) {
  stag_rt_raise(rt, stag_rt_alloc_exn_string(rt, STAG_EXN_SYS_ERROR, msg));
}

STAG_NORETURN static void raise_sys_error_errno(stag_rt_t *rt,
                                                const char *prefix,
                                                int errnum) {
  char buf[512];
  const char *errstr = strerror(errnum);
  if (prefix != NULL && prefix[0] != '\0') {
    snprintf(buf, sizeof(buf), "%s: %s", prefix, errstr);
  } else {
    snprintf(buf, sizeof(buf), "%s", errstr);
  }
  raise_sys_error_msg(rt, buf);
}

STAG_NORETURN static void raise_invalid_arg(stag_rt_t *rt, const char *msg) {
  stag_rt_raise(rt, stag_rt_alloc_exn_string(rt, STAG_EXN_INVALID_ARGUMENT, msg));
}

/* Copies a Stag string to a NUL-terminated C string. Returns NULL if it
 * contains an embedded NUL byte. */
static char *copy_cstr_no_nul(const void *str) {
  size_t len = stag_string_len(str);
  const char *data = stag_string_data(str);
  if (len > 0 && memchr(data, '\0', len) != NULL) {
    return NULL;
  }
  char *buf = (char *)malloc(len + 1U);
  if (buf == NULL) {
    stag_rt_fatal("out of memory (copy_cstr_no_nul %zu)", len);
  }
  if (len > 0) {
    memcpy(buf, data, len);
  }
  buf[len] = '\0';
  return buf;
}

static char *require_path_cstr(stag_rt_t *rt, const void *path_str) {
  char *cstr = copy_cstr_no_nul(path_str);
  if (cstr == NULL) {
    raise_sys_error_msg(rt, "path contains NUL byte");
  }
  return cstr;
}

/* =========================================================================
 * Integer Primitives (64-bit signed, trap-free)
 * ========================================================================= */

int64_t stag_int_div(int64_t a, int64_t b) {
  if (b == 0) {
    stag_rt_t *rt = stag_rt_require_default("stag_int_div");
    stag_rt_raise(rt, stag_rt_alloc_exn_unit(rt, STAG_EXN_DIVISION_BY_ZERO));
  }
  if (a == INT64_MIN && b == -1) {
    return INT64_MIN;
  }
  return a / b;
}

int64_t stag_int_rem(int64_t a, int64_t b) {
  if (b == 0) {
    stag_rt_t *rt = stag_rt_require_default("stag_int_rem");
    stag_rt_raise(rt, stag_rt_alloc_exn_unit(rt, STAG_EXN_DIVISION_BY_ZERO));
  }
  if (a == INT64_MIN && b == -1) {
    return 0;
  }
  return a % b;
}

int64_t stag_int_compare(int64_t a, int64_t b) {
  return (a < b) ? -1 : ((a > b) ? 1 : 0);
}

/* =========================================================================
 * Strings & Characters
 * ========================================================================= */

void *stag_rt_string_alloc(stag_rt_t *rt, const char *bytes, size_t len) {
  stag_rt_require(rt, "stag_rt_string_alloc");
  if (len == 0) {
    return stag_empty_bytes();
  }
  if ((uint64_t)len > STAG_HEADER_MAX_LENGTH) {
    stag_rt_fatal("stag_rt_string_alloc: length %zu exceeds max", len);
  }
  void *block = stag_rt_gc_alloc(
      rt, stag_header_bytes((uint64_t)len, STAG_COLOR_UNMARKED));
  memcpy(block, bytes, len);
  return block;
}

void *stag_string_alloc(const char *bytes, size_t len) {
  return stag_rt_string_alloc(stag_rt_require_default("stag_string_alloc"),
                              bytes, len);
}

size_t stag_string_len(const void *str) {
  return (size_t)stag_header_bytes_len(stag_header_load(str));
}

const char *stag_string_data(const void *str) {
  return (const char *)str;
}

void *stag_string_append(void *a, void *b) {
  stag_rt_t *rt = stag_rt_require_default("stag_string_append");
  void **roots = stag_rt_shadow_push(rt, 2U);
  roots[0] = a;
  roots[1] = b;

  size_t la = stag_string_len(a);
  size_t lb = stag_string_len(b);
  if (la > SIZE_MAX - lb || (uint64_t)(la + lb) > STAG_HEADER_MAX_LENGTH) {
    stag_rt_shadow_pop(rt, 2U);
    stag_rt_fatal("stag_string_append: length overflow");
  }
  size_t total = la + lb;
  if (total == 0) {
    stag_rt_shadow_pop(rt, 2U);
    return stag_empty_bytes();
  }

  void *res = stag_rt_gc_alloc(
      rt, stag_header_bytes((uint64_t)total, STAG_COLOR_UNMARKED));
  if (la > 0) {
    memcpy(res, roots[0], la);
  }
  if (lb > 0) {
    memcpy((char *)res + la, roots[1], lb);
  }
  stag_rt_shadow_pop(rt, 2U);
  return res;
}

void *stag_string_sub(void *s, int64_t start, int64_t len) {
  stag_rt_t *rt = stag_rt_require_default("stag_string_sub");
  size_t slen = stag_string_len(s);
  if (start < 0 || len < 0 ||
      (uint64_t)start > (uint64_t)slen ||
      (uint64_t)len > (uint64_t)slen - (uint64_t)start) {
    char msg[160];
    snprintf(msg, sizeof(msg),
             "String.sub: invalid substring (position %" PRId64
             ", length %" PRId64 ") of a string of length %zu",
             start, len, slen);
    raise_invalid_arg(rt, msg);
  }
  if (len == 0) {
    return stag_empty_bytes();
  }

  void **roots = stag_rt_shadow_push(rt, 1U);
  roots[0] = s;
  void *res = stag_rt_gc_alloc(
      rt, stag_header_bytes((uint64_t)len, STAG_COLOR_UNMARKED));
  memcpy(res, (const char *)roots[0] + (size_t)start, (size_t)len);
  stag_rt_shadow_pop(rt, 1U);
  return res;
}

void *stag_string_concat(void *sep, void *list_ptr) {
  stag_rt_t *rt = stag_rt_require_default("stag_string_concat");
  void **roots = stag_rt_shadow_push(rt, 2U);
  roots[0] = sep;
  roots[1] = list_ptr;

  size_t sep_len = stag_string_len(sep);
  size_t count = 0;
  size_t total = 0;
  void *cur = list_ptr;
  while (!stag_is_non_pointer(cur)) {
    void *hd = stag_load_ptr(cur, 0U);
    size_t elen = stag_string_len(hd);
    if (count > 0) {
      if (total > SIZE_MAX - sep_len) {
        stag_rt_shadow_pop(rt, 2U);
        stag_rt_fatal("stag_string_concat: length overflow");
      }
      total += sep_len;
    }
    if (total > SIZE_MAX - elen ||
        (uint64_t)(total + elen) > STAG_HEADER_MAX_LENGTH) {
      stag_rt_shadow_pop(rt, 2U);
      stag_rt_fatal("stag_string_concat: length overflow");
    }
    total += elen;
    count++;
    cur = stag_load_ptr(cur, 1U);
  }

  if (count == 0 || total == 0) {
    stag_rt_shadow_pop(rt, 2U);
    return stag_empty_bytes();
  }

  void *res = stag_rt_gc_alloc(
      rt, stag_header_bytes((uint64_t)total, STAG_COLOR_UNMARKED));
  char *dst = (char *)res;
  const char *sep_data = stag_string_data(roots[0]);
  cur = roots[1];
  size_t idx = 0;
  while (!stag_is_non_pointer(cur)) {
    void *hd = stag_load_ptr(cur, 0U);
    if (idx > 0 && sep_len > 0) {
      memcpy(dst, sep_data, sep_len);
      dst += sep_len;
    }
    size_t elen = stag_string_len(hd);
    if (elen > 0) {
      memcpy(dst, stag_string_data(hd), elen);
      dst += elen;
    }
    idx++;
    cur = stag_load_ptr(cur, 1U);
  }

  stag_rt_shadow_pop(rt, 2U);
  return res;
}

uint8_t stag_string_equal(const void *a, const void *b) {
  if (a == b) {
    return 1U;
  }
  size_t la = stag_string_len(a);
  size_t lb = stag_string_len(b);
  if (la != lb) {
    return 0U;
  }
  if (la == 0) {
    return 1U;
  }
  return (memcmp(a, b, la) == 0) ? 1U : 0U;
}

int64_t stag_string_compare(const void *a, const void *b) {
  if (a == b) {
    return 0;
  }
  size_t la = stag_string_len(a);
  size_t lb = stag_string_len(b);
  size_t min_len = (la < lb) ? la : lb;
  if (min_len > 0) {
    int cmp = memcmp(a, b, min_len);
    if (cmp < 0) {
      return -1;
    }
    if (cmp > 0) {
      return 1;
    }
  }
  return (la < lb) ? -1 : ((la > lb) ? 1 : 0);
}

uint8_t stag_string_get(const void *s, int64_t idx) {
  size_t len = stag_string_len(s);
  if (idx < 0 || (uint64_t)idx >= (uint64_t)len) {
    stag_rt_t *rt = stag_rt_require_default("stag_string_get");
    char msg[128];
    snprintf(msg, sizeof(msg),
             "String.get: index %" PRId64
             " out of bounds of a string of length %zu",
             idx, len);
    raise_invalid_arg(rt, msg);
  }
  return ((const uint8_t *)s)[idx];
}

void *stag_string_of_int(int64_t n) {
  char buf[32];
  int len = snprintf(buf, sizeof(buf), "%" PRId64, n);
  return stag_string_alloc(buf, (size_t)len);
}

void *stag_string_of_char(uint8_t c) {
  char ch = (char)c;
  return stag_string_alloc(&ch, 1U);
}

void *stag_string_of_bool(uint8_t b) {
  return b ? stag_string_alloc("true", 4U) : stag_string_alloc("false", 5U);
}

/* Matches lib/ir/src/prim.ml: only optional '-' and decimal ASCII digits,
 * range-checked to signed 64-bit int64_t. */
int64_t stag_int_of_string(const void *s) {
  size_t len = stag_string_len(s);
  const char *data = stag_string_data(s);
  size_t i = 0;
  bool neg = false;

  if (len > 0 && data[0] == '-') {
    neg = true;
    i = 1;
  }

  bool ok = (i < len);
  uint64_t limit = neg ? ((uint64_t)INT64_MAX + 1ULL) : (uint64_t)INT64_MAX;
  uint64_t acc = 0;

  while (ok && i < len) {
    unsigned char c = (unsigned char)data[i];
    if (c < '0' || c > '9') {
      ok = false;
      break;
    }
    uint64_t digit = (uint64_t)(c - '0');
    if (acc > (limit - digit) / 10ULL) {
      ok = false;
      break;
    }
    acc = acc * 10ULL + digit;
    i++;
  }

  if (!ok) {
    stag_rt_t *rt = stag_rt_require_default("stag_int_of_string");
    /* Format quoted string before allocating the exception block. */
    if (len > (SIZE_MAX - 68U) / 4U) {
      stag_rt_fatal("out of memory (stag_int_of_string error)");
    }
    size_t cap = 64U + (len * 4U) + 4U;
    char *msg = (char *)malloc(cap);
    if (msg == NULL) {
      stag_rt_fatal("out of memory (stag_int_of_string error)");
    }
    size_t pos = (size_t)snprintf(msg, cap, "Int.of_string_exn: invalid integer \"");
    for (size_t k = 0; k < len; k++) {
      unsigned char c = (unsigned char)data[k];
      switch (c) {
        case '\\': msg[pos++] = '\\'; msg[pos++] = '\\'; break;
        case '"':  msg[pos++] = '\\'; msg[pos++] = '"';  break;
        case '\b': msg[pos++] = '\\'; msg[pos++] = 'b';  break;
        case '\n': msg[pos++] = '\\'; msg[pos++] = 'n';  break;
        case '\r': msg[pos++] = '\\'; msg[pos++] = 'r';  break;
        case '\t': msg[pos++] = '\\'; msg[pos++] = 't';  break;
        default:
          if (c >= 0x20U && c < 0x7FU) {
            msg[pos++] = (char)c;
          } else {
            pos += (size_t)snprintf(msg + pos, cap - pos, "\\%03u", (unsigned)c);
          }
          break;
      }
    }
    msg[pos++] = '"';
    msg[pos] = '\0';
    void *exn = stag_rt_alloc_exn_string_len(rt, STAG_EXN_FAILURE, msg, pos);
    free(msg);
    stag_rt_raise(rt, exn);
  }

  if (neg) {
    if (acc == (uint64_t)INT64_MAX + 1ULL) {
      return INT64_MIN;
    }
    return -(int64_t)acc;
  }
  return (int64_t)acc;
}

uint8_t stag_char_of_code(int64_t n) {
  if (n < 0 || n > 255) {
    stag_rt_t *rt = stag_rt_require_default("stag_char_of_code");
    char msg[96];
    snprintf(msg, sizeof(msg),
             "Char.of_code: invalid character code %" PRId64, n);
    raise_invalid_arg(rt, msg);
  }
  return (uint8_t)n;
}

/* =========================================================================
 * Standard I/O Primitives
 * ========================================================================= */

static void write_all_stream(stag_rt_t *rt,
                             FILE *out,
                             const char *data,
                             size_t len) {
  if (len > 0) {
    errno = 0;
    if (fwrite(data, 1U, len, out) != len) {
      int err = errno;
      clearerr(out);
      raise_sys_error_errno(rt, NULL, err != 0 ? err : EIO);
    }
  }
}

static void flush_stream(stag_rt_t *rt, FILE *out) {
  errno = 0;
  if (fflush(out) != 0) {
    int err = errno;
    clearerr(out);
    raise_sys_error_errno(rt, NULL, err != 0 ? err : EIO);
  }
}

void stag_print_string(const void *s) {
  stag_rt_t *rt = stag_rt_require_default("stag_print_string");
  write_all_stream(rt, stdout, stag_string_data(s), stag_string_len(s));
}

void stag_print_endline(const void *s) {
  stag_rt_t *rt = stag_rt_require_default("stag_print_endline");
  write_all_stream(rt, stdout, stag_string_data(s), stag_string_len(s));
  errno = 0;
  if (fputc('\n', stdout) == EOF) {
    int err = errno;
    clearerr(stdout);
    raise_sys_error_errno(rt, NULL, err != 0 ? err : EIO);
  }
}

void stag_print_int(int64_t n) {
  stag_rt_t *rt = stag_rt_require_default("stag_print_int");
  char buf[32];
  int len = snprintf(buf, sizeof(buf), "%" PRId64, n);
  write_all_stream(rt, stdout, buf, (size_t)len);
}

void stag_print_char(uint8_t c) {
  stag_rt_t *rt = stag_rt_require_default("stag_print_char");
  errno = 0;
  if (fputc((int)c, stdout) == EOF) {
    int err = errno;
    clearerr(stdout);
    raise_sys_error_errno(rt, NULL, err != 0 ? err : EIO);
  }
}

void stag_print_newline(void) {
  stag_print_char((uint8_t)'\n');
}

void stag_flush(void) {
  stag_rt_t *rt = stag_rt_require_default("stag_flush");
  flush_stream(rt, stdout);
  flush_stream(rt, stderr);
}

void stag_flush_stdout(void) {
  stag_rt_t *rt = stag_rt_require_default("stag_flush_stdout");
  flush_stream(rt, stdout);
}

void stag_prerr_string(const void *s) {
  stag_rt_t *rt = stag_rt_require_default("stag_prerr_string");
  flush_stream(rt, stdout);
  write_all_stream(rt, stderr, stag_string_data(s), stag_string_len(s));
  flush_stream(rt, stderr);
}

void stag_prerr_endline(const void *s) {
  stag_rt_t *rt = stag_rt_require_default("stag_prerr_endline");
  flush_stream(rt, stdout);
  write_all_stream(rt, stderr, stag_string_data(s), stag_string_len(s));
  errno = 0;
  if (fputc('\n', stderr) == EOF) {
    int err = errno;
    clearerr(stderr);
    raise_sys_error_errno(rt, NULL, err != 0 ? err : EIO);
  }
  flush_stream(rt, stderr);
}

/* Matches lib/ir/src/prim.ml: strips '\n' or "\r\n", keeps lone '\r' at EOF. */
void *stag_read_line(void) {
  stag_rt_t *rt = stag_rt_require_default("stag_read_line");
  flush_stream(rt, stdout);

  size_t cap = 80U;
  size_t len = 0;
  char *buf = (char *)malloc(cap);
  if (buf == NULL) {
    stag_rt_fatal("out of memory (stag_read_line)");
  }

  for (;;) {
    errno = 0;
    int ch = fgetc(stdin);
    if (ch == EOF) {
      if (ferror(stdin)) {
        int err = errno;
        clearerr(stdin);
        free(buf);
        raise_sys_error_errno(rt, "stdin", err != 0 ? err : EIO);
      }
      if (len == 0) {
        free(buf);
        return NULL; /* None */
      }
      break;
    }
    if (ch == '\n') {
      if (len > 0 && buf[len - 1U] == '\r') {
        len--;
      }
      break;
    }
    if (len == cap) {
      if (cap > SIZE_MAX / 2U) {
        free(buf);
        stag_rt_fatal("stag_read_line: line too long");
      }
      cap *= 2U;
      char *next = (char *)realloc(buf, cap);
      if (next == NULL) {
        free(buf);
        stag_rt_fatal("out of memory (stag_read_line)");
      }
      buf = next;
    }
    buf[len++] = (char)ch;
  }

  void *res = stag_rt_string_alloc(rt, buf, len);
  free(buf);
  return res;
}

static bool read_all_fp(FILE *in, char **out_buf, size_t *out_len, int *out_err) {
  size_t cap = 4096U;
  size_t len = 0;
  char *buf = (char *)malloc(cap);
  if (buf == NULL) {
    stag_rt_fatal("out of memory (read_all_fp)");
  }

  for (;;) {
    if (cap - len < 4096U) {
      if (cap > SIZE_MAX / 2U) {
        free(buf);
        stag_rt_fatal("read_all_fp: input too large");
      }
      cap *= 2U;
      char *next = (char *)realloc(buf, cap);
      if (next == NULL) {
        free(buf);
        stag_rt_fatal("out of memory (read_all_fp)");
      }
      buf = next;
    }
    size_t want = cap - len;
    errno = 0;
    size_t n = fread(buf + len, 1U, want, in);
    len += n;
    if (n < want) {
      if (ferror(in)) {
        int err = errno;
        clearerr(in);
        free(buf);
        *out_err = (err != 0) ? err : EIO;
        return false;
      }
      if (feof(in) || n == 0) {
        break;
      }
    }
  }

  *out_buf = buf;
  *out_len = len;
  *out_err = 0;
  return true;
}

void *stag_read_all_stdin(void) {
  stag_rt_t *rt = stag_rt_require_default("stag_read_all_stdin");
  flush_stream(rt, stdout);
  char *buf = NULL;
  size_t len = 0;
  int err = 0;
  if (!read_all_fp(stdin, &buf, &len, &err)) {
    raise_sys_error_errno(rt, "stdin", err);
  }
  void *res = stag_rt_string_alloc(rt, buf, len);
  free(buf);
  return res;
}

/* =========================================================================
 * Filesystem, Environment & Argv Primitives
 * ========================================================================= */

void *stag_read_file(const void *path_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_read_file");
  char *path = require_path_cstr(rt, path_str);
  FILE *f = fopen(path, "rb");
  if (f == NULL) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    free(path);
    raise_sys_error_msg(rt, msg);
  }

  char *buf = NULL;
  size_t len = 0;
  int err = 0;
  if (!read_all_fp(f, &buf, &len, &err)) {
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    fclose(f);
    free(path);
    raise_sys_error_msg(rt, msg);
  }

  errno = 0;
  if (fclose(f) != 0) {
    err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err != 0 ? err : EIO));
    free(buf);
    free(path);
    raise_sys_error_msg(rt, msg);
  }

  free(path);
  void *res = stag_rt_string_alloc(rt, buf, len);
  free(buf);
  return res;
}

void stag_write_file(const void *path_str, const void *data_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_write_file");
  char *path = require_path_cstr(rt, path_str);
  size_t len = stag_string_len(data_str);
  const char *data = stag_string_data(data_str);

  FILE *f = fopen(path, "wb");
  if (f == NULL) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    free(path);
    raise_sys_error_msg(rt, msg);
  }
  if (len > 0) {
    errno = 0;
    if (fwrite(data, 1U, len, f) != len) {
      int err = errno;
      char msg[512];
      snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err != 0 ? err : EIO));
      fclose(f);
      free(path);
      raise_sys_error_msg(rt, msg);
    }
  }
  errno = 0;
  if (fclose(f) != 0) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err != 0 ? err : EIO));
    free(path);
    raise_sys_error_msg(rt, msg);
  }
  free(path);
}

uint8_t stag_file_exists(const void *path_str) {
  char *path = copy_cstr_no_nul(path_str);
  if (path == NULL) {
    return 0;
  }
  struct stat st;
  uint8_t exists = (stat(path, &st) == 0) ? 1U : 0U;
  free(path);
  return exists;
}

void stag_remove_file(const void *path_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_remove_file");
  char *path = require_path_cstr(rt, path_str);
  if (unlink(path) != 0) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    free(path);
    raise_sys_error_msg(rt, msg);
  }
  free(path);
}

void stag_rename_file(const void *old_path_str, const void *new_path_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_rename_file");
  char *old_path = require_path_cstr(rt, old_path_str);
  char *new_path = copy_cstr_no_nul(new_path_str);
  if (new_path == NULL) {
    free(old_path);
    raise_sys_error_msg(rt, "path contains NUL byte");
  }
  if (rename(old_path, new_path) != 0) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", old_path, strerror(err));
    free(old_path);
    free(new_path);
    raise_sys_error_msg(rt, msg);
  }
  free(old_path);
  free(new_path);
}

void stag_mkdir(const void *path_str, int64_t mode) {
  stag_rt_t *rt = stag_rt_require_default("stag_mkdir");
  char *path = require_path_cstr(rt, path_str);
  if (mkdir(path, (mode_t)mode) != 0) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    free(path);
    raise_sys_error_msg(rt, msg);
  }
  free(path);
}

void *stag_readdir(const void *path_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_readdir");
  char *path = require_path_cstr(rt, path_str);
  DIR *dir = opendir(path);
  if (dir == NULL) {
    int err = errno;
    char msg[512];
    snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
    free(path);
    raise_sys_error_msg(rt, msg);
  }

  size_t count = 0;
  size_t cap = 16U;
  char **entries = (char **)malloc(cap * sizeof(char *));
  if (entries == NULL) {
    closedir(dir);
    free(path);
    stag_rt_fatal("out of memory (stag_readdir)");
  }

  for (;;) {
    errno = 0;
    struct dirent *ent = readdir(dir);
    if (ent == NULL) {
      if (errno != 0) {
        int err = errno;
        char msg[512];
        snprintf(msg, sizeof(msg), "%s: %s", path, strerror(err));
        for (size_t i = 0; i < count; i++) {
          free(entries[i]);
        }
        free(entries);
        closedir(dir);
        free(path);
        raise_sys_error_msg(rt, msg);
      }
      break;
    }
    if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0) {
      continue;
    }
    if (count == cap) {
      if (cap > SIZE_MAX / 2U || (cap * 2U) > SIZE_MAX / sizeof(char *)) {
        for (size_t i = 0; i < count; i++) {
          free(entries[i]);
        }
        free(entries);
        closedir(dir);
        free(path);
        stag_rt_fatal("stag_readdir: directory entry count overflow");
      }
      cap *= 2U;
      char **next = (char **)realloc(entries, cap * sizeof(char *));
      if (next == NULL) {
        for (size_t i = 0; i < count; i++) {
          free(entries[i]);
        }
        free(entries);
        closedir(dir);
        free(path);
        stag_rt_fatal("out of memory (stag_readdir)");
      }
      entries = next;
    }
    size_t nlen = strlen(ent->d_name);
    char *copy = (char *)malloc(nlen + 1U);
    if (copy == NULL) {
      for (size_t i = 0; i < count; i++) {
        free(entries[i]);
      }
      free(entries);
      closedir(dir);
      free(path);
      stag_rt_fatal("out of memory (stag_readdir)");
    }
    memcpy(copy, ent->d_name, nlen + 1U);
    entries[count++] = copy;
  }

  closedir(dir);
  free(path);

  /* Build list[string] from back to front with GC rooting. */
  void **roots = stag_rt_shadow_push(rt, 2U);
  roots[0] = NULL;
  roots[1] = NULL;
  for (size_t i = count; i > 0; i--) {
    const char *name = entries[i - 1U];
    roots[1] = stag_rt_string_alloc(rt, name, strlen(name));
    void *cell = stag_rt_gc_alloc(
        rt, stag_header_scanned(2U, 0U, STAG_COLOR_UNMARKED));
    stag_store_ptr(cell, 0U, roots[1]);
    stag_store_ptr(cell, 1U, roots[0]);
    roots[0] = cell;
    roots[1] = NULL;
    free(entries[i - 1U]);
  }
  free(entries);

  void *res = roots[0];
  stag_rt_shadow_pop(rt, 2U);
  return res;
}

void *stag_getenv(const void *name_str) {
  stag_rt_t *rt = stag_rt_require_default("stag_getenv");
  char *name = copy_cstr_no_nul(name_str);
  if (name == NULL) {
    return NULL;
  }
  const char *val = getenv(name);
  free(name);
  if (val == NULL) {
    return NULL;
  }
  return stag_rt_string_alloc(rt, val, strlen(val));
}

void *stag_argv(void) {
  stag_rt_t *rt = stag_rt_require_default("stag_argv");
  if (rt->argc <= 1 || rt->argv == NULL) {
    return NULL;
  }
  void **roots = stag_rt_shadow_push(rt, 2U);
  roots[0] = NULL;
  roots[1] = NULL;
  for (int i = rt->argc - 1; i >= 1; i--) {
    const char *arg = (rt->argv[i] != NULL) ? rt->argv[i] : "";
    roots[1] = stag_rt_string_alloc(rt, arg, strlen(arg));
    void *cell = stag_rt_gc_alloc(
        rt, stag_header_scanned(2U, 0U, STAG_COLOR_UNMARKED));
    stag_store_ptr(cell, 0U, roots[1]);
    stag_store_ptr(cell, 1U, roots[0]);
    roots[0] = cell;
    roots[1] = NULL;
  }
  void *res = roots[0];
  stag_rt_shadow_pop(rt, 2U);
  return res;
}
