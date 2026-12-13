/* extractbb, answered by the driver of LuaTeX

   The graphics driver of dvipdfmx (dvipdfmx.def) reads the bounding box of a
   PDF, PNG or JPEG figure from "|extractbb [-p PAGE] [-B BOX] -O FILE", a
   command of the restricted shell escape. The driver answers in place of the
   program (its popen): xbb_command parses the command, xbb_answer gives the
   text of TeX Live's extractbb for the figure, but its date. That extractbb
   (extractbb.lua) measures with LuaTeX's img.scan: these are the readers and
   the roundings of LuaTeX's image library, with pplib for the PDF files (as
   pdftoepdf.c). The answers are cached, by the name, the MD5 of the
   contents, the page and the box: kept for the life of the program, outside
   of the compartment.

   The same file in TeXpresso (src/engines/luatex) and in the app
   (driver/src), included by their drivers. */

#include <math.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "picohash.h"
#include "pplib/ppapi.h"

// The boxes of a page of PDF (img.scan's pagebox)
enum xbb_box { XBB_MEDIA, XBB_CROP, XBB_BLEED, XBB_TRIM, XBB_ART };

/* The command */

// The words of [cmd], unquoted (the arguments are quoted by
// shell_cmd_is_allowed of LuaTeX), in [buf]; their number, -1 if they do not
// fit
static int xbb_words(const char *cmd, char *buf, size_t size, char **words, int max)
{
  int n = 0;
  char *o = buf, *end = buf + size - 1;
  while (*cmd)
  {
    while (*cmd == ' ' || *cmd == '\t')
      cmd++;
    if (!*cmd)
      break;
    if (n == max)
      return -1;
    words[n++] = o;
    while (*cmd && *cmd != ' ' && *cmd != '\t' && o < end)
    {
      char q = *cmd;
      if (q == '\'' || q == '"')
      {
        for (cmd++; *cmd && *cmd != q && o < end; cmd++)
          *o++ = *cmd;
        if (*cmd != q)
          return -1;
        cmd++;
      }
      else
        *o++ = *cmd++;
    }
    if (o >= end)
      return -1;
    *o++ = 0;
  }
  return n;
}

// Parse "extractbb [-p PAGE] [-B BOX] -O FILE": the file into [file], false
// if [cmd] is not that
static bool xbb_command(const char *cmd, char *file, size_t size, int *page, enum xbb_box *box)
{
  char buf[4096], *w[8];
  int n = xbb_words(cmd, buf, sizeof buf, w, 8);
  bool out = false;
  const char *name = NULL;
  *page = 1;
  *box = XBB_CROP;
  if (n < 2 || strcmp(w[0], "extractbb") != 0)
    return false;
  for (int i = 1; i < n; i++)
  {
    if (!strcmp(w[i], "-O"))
      out = true;
    else if (!strcmp(w[i], "-p") && i + 1 < n)
      *page = atoi(w[++i]);
    else if (!strcmp(w[i], "-B") && i + 1 < n)
    {
      // (media or mediabox..., auto for the default)
      static const char *const names[] = {"media", "crop", "bleed", "trim", "art"};
      const char *b = w[++i];
      int k = 0;
      while (k < 5 && strncmp(b, names[k], strlen(names[k])) != 0)
        k++;
      if (k == 5 && strcmp(b, "auto") != 0)
        return false;
      *box = k == 5 ? XBB_CROP : (enum xbb_box)k;
    }
    else if (w[i][0] != '-' && i == n - 1)
      name = w[i];
    else
      return false;
  }
  if (!out || !name || strlen(name) >= size)
    return false;
  strcpy(file, name);
  return true;
}

/* The readers */

// bp2sp of LuaTeX: the scaled points of [bp], rounded away from zero
static double xbb_sp(double bp)
{
  double x = bp * 65781.76;
  return x >= 0 ? floor(x + 0.5) : -floor(-x + 0.5);
}

// The bounding box of [page] of a PDF, in bp (read_pdf_info and get_pagebox
// of pdftoepdf.c: the media box, then the crop box, then the box asked for,
// each if the page has it, inherited; its origin and size in sp)
static bool xbb_pdf(const unsigned char *data, size_t len, int page, enum xbb_box box,
                    double bb[4], int *pages, int *major, int *minor)
{
  // (ppdoc_mem takes the buffer)
  void *copy = malloc(len ? len : 1);
  if (!copy)
    return false;
  memcpy(copy, data, len);
  ppdoc *pdf = ppdoc_mem(copy, len);
  if (!pdf)
    return false;
  bool ok = false;
  *pages = (int)ppdoc_page_count(pdf);
  *major = ppdoc_version_number(pdf, minor);
  ppdict *dict = NULL;
  int i = 1;
  for (ppref *r = ppdoc_first_page(pdf); r; r = ppdoc_next_page(pdf), i++)
    if (i == page)
    {
      dict = ppref_obj(r)->dict;
      break;
    }
  if (dict && page >= 1 && page <= *pages)
  {
    static const char *const keys[] = {
      [XBB_BLEED] = "BleedBox", [XBB_TRIM] = "TrimBox", [XBB_ART] = "ArtBox"};
    pprect r = {0, 0, 0, 0}, t;
    if (ppdict_get_box(dict, "MediaBox", &t))
      r = t;
    if (box != XBB_MEDIA && ppdict_get_box(dict, "CropBox", &t))
      r = t;
    if (box > XBB_CROP && ppdict_get_box(dict, keys[box], &t))
      r = t;
    double x = xbb_sp(r.rx > r.lx ? r.lx : r.rx), w = xbb_sp(fabs(r.rx - r.lx));
    double y = xbb_sp(r.ry > r.ly ? r.ly : r.ry), h = xbb_sp(fabs(r.ry - r.ly));
    bb[0] = x / 65781.76;
    bb[1] = y / 65781.76;
    bb[2] = (x + w) / 65781.76;
    bb[3] = (y + h) / 65781.76;
    ok = true;
  }
  ppdoc_free(pdf);
  return ok;
}

static unsigned xbb_u16(const unsigned char *p) { return p[0] << 8 | p[1]; }
static unsigned xbb_u32(const unsigned char *p)
{
  return (unsigned)p[0] << 24 | p[1] << 16 | p[2] << 8 | p[3];
}

// The size in pixels and the resolution of a PNG (writepng.c: the pHYs
// chunk in pixels per meter, else none)
static bool xbb_png(const unsigned char *d, size_t n, double size[2], double res[2])
{
  if (n < 33 || memcmp(d, "\x89PNG\r\n\x1a\n", 8) || memcmp(d + 12, "IHDR", 4))
    return false;
  size[0] = xbb_u32(d + 16);
  size[1] = xbb_u32(d + 20);
  res[0] = res[1] = 0;
  for (size_t i = 8; i + 12 <= n; )
  {
    size_t len = xbb_u32(d + i);
    const unsigned char *type = d + i + 4, *body = d + i + 8;
    if (len > n - i - 12 || !memcmp(type, "IDAT", 4))
      break;
    if (!memcmp(type, "pHYs", 4) && len >= 9 && body[8] == 1)
    {
      res[0] = round(0.0254 * xbb_u32(body));
      res[1] = round(0.0254 * xbb_u32(body + 4));
    }
    i += 12 + len;
  }
  return true;
}

// The resolution of an Exif segment of a JPEG, into [res] when it has one
// (read_APP1_Exif of writejpg.c: the fields of its first directory)
static void xbb_exif(const unsigned char *p, size_t n, double res[2])
{
  const unsigned char *end = p + n;
  while (p < end && *p == 0)
    p++;
  const unsigned char *tiff = p;
  if (end - tiff < 8 || !((p[0] == 'M' && p[1] == 'M') || (p[0] == 'I' && p[1] == 'I')))
    return;
  bool big = p[0] == 'M';
  // (read_exif_bytes: big or little-endian, inside the segment)
#define EXIF(q, k) ((q) + (k) > end ? 0 : \
    (k) == 2 ? (big ? (q)[0] << 8 | (q)[1] : (q)[1] << 8 | (q)[0]) : \
    (big ? (unsigned)(q)[0] << 24 | (q)[1] << 16 | (q)[2] << 8 | (q)[3] \
         : (unsigned)(q)[3] << 24 | (q)[2] << 16 | (q)[1] << 8 | (q)[0]))
  if (EXIF(p + 2, 2) != 42)
    return;
  unsigned ifd = EXIF(p + 4, 4);
  if (ifd > (size_t)(end - tiff) - 2)
    return;
  p = tiff + ifd;
  int fields = EXIF(p, 2);
  p += 2;
  double xres = 0, yres = 0, unit = 1.0, unit_ms = 0;
  unsigned xres_ms = 0, yres_ms = 0;
  bool found_x = false, found_y = false, found_x_ms = false, found_y_ms = false;
  for (; fields-- > 0 && p + 12 <= end; p += 12)
  {
    int tag = EXIF(p, 2), type = EXIF(p + 2, 2);
    const unsigned char *v = p + 8;
    unsigned value = 0, num = 0, den = 0;
    switch (type)
    {
      case 1: case 7: value = v[0]; break;
      case 3: case 8: value = EXIF(v, 2); break;
      case 4: case 9: value = EXIF(v, 4); break;
      case 5: case 10:
      {
        unsigned off = EXIF(v, 4);
        if (off <= (size_t)(end - tiff) - 8)
        {
          num = EXIF(tiff + off, 4);
          den = EXIF(tiff + off + 4, 4);
        }
        break;
      }
    }
    switch (tag)
    {
      case 282: if (den) { xres = (double)num / den; found_x = true; } break;
      case 283: if (den) { yres = (double)num / den; found_y = true; } break;
      case 296: unit = value == 2 ? 1.0 : value == 3 ? 2.54 : 0; break;
      case 0x5110: unit_ms = value == 1 ? 0.0254 : 0; break;
      case 0x5111: found_x_ms = true; xres_ms = value; break;
      case 0x5112: found_y_ms = true; yres_ms = value; break;
    }
  }
#undef EXIF
  int x, y;
  if (found_x && found_y && unit > 0)
    x = (int)(xres * unit + 0.5), y = (int)(yres * unit + 0.5);
  else if (found_x_ms && found_y_ms && unit_ms == 0.0254)
    x = (int)(xres_ms * unit_ms + 0.5), y = (int)(yres_ms * unit_ms + 0.5);
  else
    return;
  if (x > 0 && y > 0)
    res[0] = x, res[1] = y;
}

// The size in pixels and the resolution of a JPEG (read_jpg_info of
// writejpg.c: its frame, the density of JFIF, that of Exif first)
static bool xbb_jpeg(const unsigned char *d, size_t n, double size[2], double res[2])
{
  if (n < 4 || xbb_u16(d) != 0xFFD8)
    return false;
  bool okay = false;
  res[0] = res[1] = 0;
  for (size_t i = 2; i + 4 <= n && d[i] == 0xFF; )
  {
    int m = d[i + 1];
    if (m == 0xFF) { i++; continue; }
    if (m == 0xD9 || m == 0xDA)
      break;
    if (m == 0x01 || (m >= 0xD0 && m <= 0xD8)) { i += 2; continue; }
    size_t len = xbb_u16(d + i + 2);
    const unsigned char *s = d + i + 4;
    if (len < 2 || len > n - i - 2)
      break;
    if (m == 0xC0 || m == 0xC1 || m == 0xC2)
    {
      if (len < 7)
        return false;
      size[1] = xbb_u16(s + 1);
      size[0] = xbb_u16(s + 3);
      okay = true;
    }
    else if (m == 0xC3 || (m >= 0xC5 && m <= 0xCF && m != 0xC8 && m != 0xCC))
      return false; // (a compression LuaTeX does not support)
    else if (m == 0xE0 && len >= 14 && !memcmp(s, "JFIF", 5))
    {
      int units = s[7];
      double x = xbb_u16(s + 8), y = xbb_u16(s + 10);
      if (units == 2)
        x = (int)(x * 2.54), y = (int)(y * 2.54);
      else if (units != 1)
        x = y = 0;
      res[0] = x, res[1] = y;
    }
    else if (m == 0xE1 && len > 7 && !memcmp(s, "Exif", 5))
      xbb_exif(s + 5, len - 7, res);
    i += 2 + len;
  }
  return okay;
}

/* The answers */

struct xbb_cached
{
  char *key, *text;
  struct xbb_cached *next;
};

static struct xbb_cached *xbb_cache[256];

// The answer of extractbb for the figure [name], of contents [data] (NULL
// if it is not one extractbb measures)
static const char *xbb_answer(const char *name, const unsigned char *data, size_t len,
                              int page, enum xbb_box box)
{
  unsigned char md5[16];
  _picohash_md5_ctx_t ctx;
  _picohash_md5_init(&ctx);
  _picohash_md5_update(&ctx, data, len);
  _picohash_md5_final(&ctx, md5);
  size_t klen = strlen(name) + 64;
  char *key = malloc(klen);
  if (!key)
    return NULL;
  int k = snprintf(key, klen, "%d %d ", page, (int)box);
  for (int i = 0; i < 16; i++)
    k += snprintf(key + k, klen - k, "%02x", md5[i]);
  snprintf(key + k, klen - k, " %s", name);
  struct xbb_cached **bucket = &xbb_cache[md5[0]];
  for (struct xbb_cached *c = *bucket; c; c = c->next)
    if (strcmp(c->key, key) == 0)
    {
      free(key);
      return c->text;
    }

  double bb[4];
  int pages = 0, major = 0, minor = 0;
  bool pdf = len >= 5 && !memcmp(data, "%PDF-", 5);
  if (pdf)
  {
    if (!xbb_pdf(data, len, page, box, bb, &pages, &major, &minor))
      goto fail;
  }
  else
  {
    double size[2], res[2];
    if (page != 1 || !(xbb_png(data, len, size, res) || xbb_jpeg(data, len, size, res)))
      goto fail;
    // (72 dpi when the image says none)
    for (int i = 0; i < 2; i++)
      if (res[i] == 0)
        res[i] = 72;
    bb[0] = bb[1] = 0;
    bb[2] = size[0] / res[0] * 72;
    bb[3] = size[1] / res[1] * 72;
  }
  size_t tlen = strlen(name) + 512;
  char *text = malloc(tlen);
  struct xbb_cached *c = malloc(sizeof *c);
  if (!text || !c)
    abort();
  int n = snprintf(text, tlen,
                   "%%%%Title: %s\n%%%%Creator: extractbb (TeXpresso)\n"
                   "%%%%BoundingBox: %d %d %d %d\n"
                   "%%%%HiResBoundingBox: %0.6f %0.6f %0.6f %0.6f\n",
                   name, (int)floor(bb[0] + 0.5), (int)floor(bb[1] + 0.5),
                   (int)floor(bb[2] + 0.5), (int)floor(bb[3] + 0.5),
                   bb[0], bb[1], bb[2], bb[3]);
  if (pdf)
    n += snprintf(text + n, tlen - n, "%%%%PDFVersion: %d.%d\n%%%%Pages: %d\n",
                  major, minor, pages);
  snprintf(text + n, tlen - n, "\n");
  c->key = key;
  c->text = text;
  c->next = *bucket;
  *bucket = c;
  return text;

fail:
  free(key);
  return NULL;
}
