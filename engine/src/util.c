#include "util.h"
#include <string.h>
#include <stdlib.h>

void xbuffer_release(struct xbuffer *x)
{
  free(x->data);
  x->data = NULL;
  x->len = x->cap = 0;
}

void xbuffer_ensure(struct xbuffer *x, size_t cap)
{
  if (x->cap >= cap)
    return;

  if (x->cap == 0)
    x->cap = 128;

  do x->cap *= 2;
  while (x->cap < cap);

  x->data = realloc(x->data, x->cap);

  if (x->data == NULL)
    abort();
}

void xtable_release(struct xtable *t)
{
  free(t->cells);
  t->cells = NULL;
  t->count = t->pow = 0;
}

static unsigned long sdbm_hash(unsigned long hash, const void *p)
{
  for (const unsigned char *str = p; *str; str++)
    hash = *str + (hash << 6) + (hash << 16) - hash;
  return hash;
}

static unsigned long sdbm_hash_finalize (unsigned long hash)
{
  return hash * 2654435761UL;
}

static const void *str_starts_with(const void *text, const void *prefix)
{
  const unsigned char *t = text, *p = prefix;
  while (*t && *t == *p)
    t++, p++;
  return (*p) ? NULL : t;
}

bool str_equal_key(const char *text, const char *key[])
{
  while (*key && (text = str_starts_with(text, *key)))
    key++;

  return (!*key && !*text);
}

struct xcell *xtable_find(struct xtable *t, const char *key[])
{
  if (t->cells == NULL)
  {
    t->cells = calloc(8, sizeof(struct xcell));
    t->pow = 3;
  }

  unsigned mask = (1 << t->pow) - 1;

  unsigned long hash = 0;
  for (const char **k = key; *k; k++)
    hash = sdbm_hash(hash, *k);
  unsigned index = sdbm_hash_finalize(hash) & mask;

  struct xcell *empty = NULL;

  while (1)
  {
    struct xcell *cell = &t->cells[index];

    if (xcell_key_is_null(cell->key))
      return empty ? empty : cell;
    else if (xcell_key_is_tomb(cell->key))
    {
      if (!empty)
        empty = cell;
    }
    else if (str_equal_key(cell->key.key, key))
      return cell;

    index = (index + 1) & mask;
  }
}

static void rehash(struct xtable *t, struct xcell *old, struct xcell *end)
{
  for (struct xcell *cell = old; cell < end; cell++)
  {
    const char *key = xcell_key_get(cell->key);
    if (key)
      *xtable_find(t, MK_KEY(key)) = *cell;
  }
}

void xtable_increase_count(struct xtable *t)
{
  t->count += 1;

  if (t->count * 4 < (1 << t->pow) * 3U)
    return;

  struct xcell *old_cells = t->cells, *end = old_cells + (1 << t->pow);

  t->pow += 1;
  t->cells = calloc(1 << t->pow, sizeof(struct xcell));
  if (t->cells == NULL)
    abort();

  rehash(t, old_cells, end);

  free(old_cells);
}

struct xcell *xtable_first(struct xtable *t)
{
  if (!t->cells)
    return NULL;

  for (struct xcell *c = t->cells, *end = c + (1 << t->pow); c < end; c++)
  {
    const char *key = xcell_key_get(c->key);
    if (key)
      return c;
  }

  return NULL;
}

struct xcell *xtable_next(struct xtable *t, struct xcell *c)
{
  c += 1;

  for (struct xcell *end = t->cells + (1 << t->pow); c < end; c++)
  {
    const char *key = xcell_key_get(c->key);
    if (key)
      return c;
  }

  return NULL;
}

void xtracker_release(struct xtracker *xt)
{
  if (xt->entries)
    free(xt->entries);
  xt->entries = NULL;
  xt->cap = xt->len = 0;
}

void xtracker_backtrack(struct xtracker *xt, unsigned int cycle)
{
  while (xt->len > 0 && xt->entries[xt->len - 1].cycle > cycle)
    xt->len -= 1;
}

void xtracker_entry(struct xtracker *xt, unsigned int cycle, unsigned int offset)
{
  if (xt->len != 0 && (xt->entries[xt->len - 1].cycle == cycle ||
                       xt->entries[xt->len - 1].offset >= offset))
    return;

  if (xt->len == xt->cap)
  {
    xt->cap = (xt->cap == 0) ? 8 : (xt->cap * 2);
    xt->entries = realloc(xt->entries, sizeof(struct xtracker_entry) * xt->cap);
    if (xt->entries == NULL)
      abort();
  }

  xt->entries[xt->len] = (struct xtracker_entry){ .cycle = cycle, .offset = offset };
  xt->len += 1;
}
