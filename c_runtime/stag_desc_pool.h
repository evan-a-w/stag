#ifndef STAG_DESC_POOL_H
#define STAG_DESC_POOL_H

#include "stag_rt.h"
#include <stdlib.h>
#include <string.h>

#ifdef STAG_QUOTE_STANDALONE
static STAG_NORETURN void stag_rt_fatal(const char *fmt, ...);
#else
STAG_NORETURN void stag_rt_fatal(const char *fmt, ...);
#endif

/* The standalone quote shim owns a separate pool because it has no stag_rt_t. */
typedef struct {
  stag_type_desc_t **type_descs;
  size_t type_count;
  size_t type_cap;
  stag_array_desc_t **array_descs;
  size_t array_count;
  size_t array_cap;
} stag_desc_pool_t;

static inline void stag_desc_pool_clear(stag_desc_pool_t *p) {
  for (size_t i = 0; i < p->type_count; i++) {
    free(p->type_descs[i]);
  }
  free(p->type_descs);
  for (size_t i = 0; i < p->array_count; i++) {
    free(p->array_descs[i]);
  }
  free(p->array_descs);
  *p = (stag_desc_pool_t){0};
}

static inline size_t stag_checked_bitmap_words(const uint64_t *bitmap,
                                                uint32_t ptrdata_words,
                                                const char *where) {
  if (ptrdata_words != 0U && bitmap == NULL) {
    stag_rt_fatal("%s: NULL bitmap with ptrdata_words=%u", where, ptrdata_words);
  }
  uint32_t rem = ptrdata_words % 64U;
  if (rem != 0U) {
    uint64_t last = bitmap[ptrdata_words / 64U];
    uint64_t valid_mask = (UINT64_C(1) << rem) - 1ULL;
    if ((last & ~valid_mask) != 0ULL) {
      stag_rt_fatal("%s: bitmap has set bits beyond ptrdata_words (%u)",
                    where, ptrdata_words);
    }
  }
  return stag_bitmap_word_count(ptrdata_words);
}

static inline void *stag_alloc_desc(size_t bytes, const char *where) {
  void *desc = malloc(bytes);
  if (desc == NULL) {
    stag_rt_fatal("%s: out of memory", where);
  }
  if (((uintptr_t)desc >> STAG_HEADER_UPPER_BITS) != 0U ||
      ((uintptr_t)desc & 7U) != 0U) {
    free(desc);
    stag_rt_fatal("%s: invalid descriptor address", where);
  }
  return desc;
}

static inline void *stag_desc_pool_grow(void *table, size_t *capacity,
                                        size_t entry_size, const char *where) {
  size_t cap = *capacity == 0U ? 16U : *capacity * 2U;
  if (cap < *capacity || cap > SIZE_MAX / entry_size) {
    stag_rt_fatal("%s: table overflow", where);
  }
  void *grown = realloc(table, cap * entry_size);
  if (grown == NULL) {
    stag_rt_fatal("%s: out of memory", where);
  }
  *capacity = cap;
  return grown;
}

static inline const stag_type_desc_t *
stag_desc_pool_intern_type(stag_desc_pool_t *p, uint32_t size_words,
                           uint32_t ptrdata_words, const uint64_t *bitmap,
                           const char *where) {
  if (ptrdata_words > size_words) {
    stag_rt_fatal("%s: ptrdata_words (%u) > size_words (%u)",
                  where, ptrdata_words, size_words);
  }
  size_t bytes = stag_checked_bitmap_words(bitmap, ptrdata_words, where) *
                 sizeof(uint64_t);
  for (size_t i = 0; i < p->type_count; i++) {
    stag_type_desc_t *d = p->type_descs[i];
    if (d->size_words == size_words && d->ptrdata_words == ptrdata_words &&
        (bytes == 0U || memcmp(d->bitmap, bitmap, bytes) == 0)) {
      return d;
    }
  }
  if (p->type_count == p->type_cap) {
    p->type_descs = stag_desc_pool_grow(p->type_descs, &p->type_cap,
                                        sizeof(*p->type_descs), where);
  }
  stag_type_desc_t *desc = stag_alloc_desc(sizeof(*desc) + bytes, where);
  desc->size_words = size_words;
  desc->ptrdata_words = ptrdata_words;
  if (bytes != 0U) {
    memcpy(desc->bitmap, bitmap, bytes);
  }
  p->type_descs[p->type_count++] = desc;
  return desc;
}

static inline const stag_array_desc_t *
stag_desc_pool_intern_array(stag_desc_pool_t *p, uint32_t elem_bytes,
                            uint32_t elem_ptrdata_words,
                            const uint64_t *elem_bitmap, const char *where) {
  if (elem_ptrdata_words > 0U &&
      (elem_bytes % 8U != 0U || elem_ptrdata_words > elem_bytes / 8U)) {
    stag_rt_fatal("%s: invalid elem_bytes=%u for elem_ptrdata_words=%u",
                  where, elem_bytes, elem_ptrdata_words);
  }
  size_t bytes = stag_checked_bitmap_words(elem_bitmap, elem_ptrdata_words,
                                           where) * sizeof(uint64_t);
  for (size_t i = 0; i < p->array_count; i++) {
    stag_array_desc_t *d = p->array_descs[i];
    if (d->elem_bytes == elem_bytes &&
        d->elem_ptrdata_words == elem_ptrdata_words &&
        (bytes == 0U || memcmp(d->elem_bitmap, elem_bitmap, bytes) == 0)) {
      return d;
    }
  }
  if (p->array_count == p->array_cap) {
    p->array_descs = stag_desc_pool_grow(p->array_descs, &p->array_cap,
                                         sizeof(*p->array_descs), where);
  }
  stag_array_desc_t *desc = stag_alloc_desc(sizeof(*desc) + bytes, where);
  desc->elem_bytes = elem_bytes;
  desc->elem_ptrdata_words = elem_ptrdata_words;
  if (bytes != 0U) {
    memcpy(desc->elem_bitmap, elem_bitmap, bytes);
  }
  p->array_descs[p->array_count++] = desc;
  return desc;
}

#endif
