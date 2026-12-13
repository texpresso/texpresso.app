#ifndef UTIL_H_
#define UTIL_H_

#include <stdint.h>
#include <stdlib.h>
#include <stdbool.h>

struct xbuffer {
  unsigned char *data;
  size_t len, cap;
};

void xbuffer_release(struct xbuffer *x);
void xbuffer_ensure(struct xbuffer *x, size_t cap);

enum xcell_key_kind {
  XCELL_EMPTY = 0,
  XCELL_TOMB = 1,
};

typedef union {
  const char *key;
  uintptr_t kind;
} xcell_key;

static bool xcell_key_is_null(xcell_key key) { return key.key == NULL; }
static bool xcell_key_is_tomb(xcell_key key) { return key.kind == XCELL_TOMB; }
static bool xcell_key_is_empty(xcell_key key) { return key.kind <= XCELL_TOMB; }

static const char *xcell_key_get(xcell_key key)
{
  return xcell_key_is_empty(key) ? NULL : key.key;
}

struct xcell {
  xcell_key key;
  void *value;
};

struct xtable {
  struct xcell *cells;
  unsigned count, pow;
};

void xtable_release(struct xtable *t);
struct xcell *xtable_find(struct xtable *t, const char *key[]);
#define MK_KEY(...) ((const char*[]){__VA_ARGS__, NULL})
bool str_equal_key(const char *text, const char *key[]);

void xtable_increase_count(struct xtable *t);

struct xcell *xtable_first(struct xtable *t);
struct xcell *xtable_next(struct xtable *t, struct xcell *cell);

struct xtracker {
  struct xtracker_entry {
    unsigned int cycle, offset;
  } *entries;
  unsigned int len, cap;
};

void xtracker_release(struct xtracker *xt);
void xtracker_backtrack(struct xtracker *xt, unsigned int cycle);
void xtracker_entry(struct xtracker *xt, unsigned int cycle, unsigned int offset);

#endif // UTIL_H_
