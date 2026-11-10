/* The host of xdvipdfmx: the XDV of the engine to a PDF.
 *
 * Tectonic's xdvipdfmx (dvipdfmx.c, pdf_io/) does its I/O through the
 * functions of its core bridge (bridge/support.c), implemented here on:
 * - the XDV, given in memory, completed with its postamble (see
 *   complete_xdv), opened as "texput.xdv";
 * - the PDF, written in memory ("texput.pdf");
 * - the other files (fonts, maps, encodings, images...), looked up as the
 *   engine does (fs_lookup/fs_fetch, see rmain.c): from Module.host in the
 *   browser (worker.js), in the working directory then ../bundle natively;
 * - messages, to a log in memory (and stderr natively).
 *
 * An instance runs once: xdvipdfmx keeps global state, so the worker
 * instantiates the module for each export.
 */

#include "tectonic_bridge_core.h"
#include "tectonic_bridge_flate.h"
#include "xdvipdfmx_bindings.h"
#include "dpx-dpxcrypt.h"

#include <stdio.h>
#include <zlib.h>

#ifdef __EMSCRIPTEN__
#include <emscripten.h>
#else
#include <sys/stat.h>
#define EMSCRIPTEN_KEEPALIVE
#endif

#define XDV_NAME "texput.xdv"
#define PDF_NAME "texput.pdf"

struct buf { uint8_t *data; size_t len, cap; };

static void buf_reserve(struct buf *b, size_t len)
{
  if (b->len + len > b->cap)
  {
    b->cap = (b->len + len) * 2 + 4096;
    b->data = realloc(b->data, b->cap);
  }
}

static void buf_put(struct buf *b, const void *data, size_t len)
{
  buf_reserve(b, len);
  memcpy(b->data + b->len, data, len);
  b->len += len;
}

static void buf_byte(struct buf *b, int c) { uint8_t x = c; buf_put(b, &x, 1); }

static void buf_quad(struct buf *b, uint32_t q)
{
  uint8_t x[4] = {q >> 24, q >> 16, q >> 8, q};
  buf_put(b, x, 4);
}

static struct buf xdv, pdf, log_text;

/* Lookups, as in rmain.c */

#ifdef __EMSCRIPTEN__

EM_JS(int, fs_lookup, (const char *cpath, const char *cexts),
{
  const path = UTF8ToString(cpath);
  const exts = cexts ? UTF8ToString(cexts).split("/") : [];
  return Module.host.lookup(path, exts);
})

EM_JS(size_t, fs_lookup_size, (void),
{
  return Module.host.lookupSize();
})

EM_JS(void, fs_fetch, (const char *cpath, const char *cexts, int index, void *data, size_t sz),
{
  const path = UTF8ToString(cpath);
  const exts = cexts ? UTF8ToString(cexts).split("/") : [];
  return Module.host.fetch(path, exts, index, data, sz);
})

#else

/* The candidates: the path, then with each extension; in the working
 * directory, then in ../bundle */
static char found_path[4096];
static size_t found_size;

static int fs_lookup(const char *path, const char *exts)
{
  static const char *roots[] = {"", "../bundle/"};
  int index = 0;
  for (int r = 0; r < 2; r++)
  {
    const char *e = exts;
    for (int first = 1; first || *e; first = 0)
    {
      int n = 0;
      if (!first)
      {
        n = strcspn(e, "/");
      }
      snprintf(found_path, sizeof(found_path), "%s%s%.*s", roots[r], path, n, e);
      if (!first)
        e += n + (e[n] == '/');
      struct stat st;
      if (stat(found_path, &st) == 0 && S_ISREG(st.st_mode))
      {
        found_size = st.st_size;
        return index;
      }
      index++;
    }
  }
  return -1;
}

static size_t fs_lookup_size(void) { return found_size; }

static void fs_fetch(const char *path, const char *exts, int index, void *data, size_t sz)
{
  FILE *f = fopen(found_path, "rb");
  if (!f || fread(data, 1, sz, f) != sz)
    fprintf(stderr, "xdvipdfmx: cannot read %s\n", found_path);
  if (f)
    fclose(f);
}

#endif

/* The extensions tried for a file of each format, after the name alone, as
 * Tectonic's I/O does */
static const char *format_extensions(ttbc_file_format format)
{
  switch (format)
  {
    case TTBC_FILE_FORMAT_AFM: return ".afm";
    case TTBC_FILE_FORMAT_CMAP: return "";
    case TTBC_FILE_FORMAT_ENC: return ".enc";
    case TTBC_FILE_FORMAT_FONT_MAP: return ".map";
    case TTBC_FILE_FORMAT_OFM: return ".ofm/.tfm";
    case TTBC_FILE_FORMAT_OPEN_TYPE: return ".otf/.OTF";
    case TTBC_FILE_FORMAT_OVF: return ".ovf/.vf";
    case TTBC_FILE_FORMAT_PK: return ".pk";
    case TTBC_FILE_FORMAT_SFD: return ".sfd";
    case TTBC_FILE_FORMAT_TEX: return ".tex";
    case TTBC_FILE_FORMAT_TEX_PS_HEADER: return ".pro";
    case TTBC_FILE_FORMAT_TFM: return ".tfm";
    case TTBC_FILE_FORMAT_TRUE_TYPE: return ".ttf/.ttc/.TTF/.TTC/.dfont";
    case TTBC_FILE_FORMAT_TYPE1: return ".pfb/.pfa";
    case TTBC_FILE_FORMAT_VF: return ".vf";
    default: return "";
  }
}

/* Files read: their contents are kept, a file is fetched once */

struct file { char *key; uint8_t *data; size_t len; struct file *next; };
static struct file *files;

static struct file *file_get(const char *name, ttbc_file_format format)
{
  const char *exts = format_extensions(format);
  size_t klen = strlen(name) + strlen(exts) + 2;
  char *key = malloc(klen);
  snprintf(key, klen, "%s|%s", name, exts);
  for (struct file *f = files; f; f = f->next)
    if (strcmp(f->key, key) == 0)
    {
      free(key);
      return f->data ? f : NULL;
    }

  struct file *f = calloc(1, sizeof(*f));
  f->key = key;
  f->next = files;
  files = f;
  int index = fs_lookup(name, exts);
  if (index < 0)
    return NULL;
  f->len = fs_lookup_size();
  f->data = malloc(f->len ? f->len : 1);
  fs_fetch(name, exts, index, f->data, f->len);
  return f;
}

/* Handles */

struct input { const uint8_t *data; size_t len, pos; };

#define STDOUT_HANDLE ((Option_OutputId)&log_text)
#define PDF_HANDLE ((Option_OutputId)&pdf)

static void log_append(const char *text, size_t len)
{
  buf_put(&log_text, text, len);
#ifndef __EMSCRIPTEN__
  fwrite(text, 1, len, stderr);
#endif
}

void ttbc_issue_warning(ttbc_state_t *es, const char *text)
{
  log_append("warning: ", 9);
  log_append(text, strlen(text));
  log_append("\n", 1);
}

void ttbc_issue_error(ttbc_state_t *es, const char *text)
{
  log_append("error: ", 7);
  log_append(text, strlen(text));
  log_append("\n", 1);
}

/* Diagnostics: built in a buffer, then logged */

struct ttbc_diagnostic_t { const char *kind; struct buf text; };

static ttbc_diagnostic_t *diag_begin(const char *kind)
{
  ttbc_diagnostic_t *d = calloc(1, sizeof(*d));
  d->kind = kind;
  return d;
}

ttbc_diagnostic_t *ttbc_diag_begin_warning(void) { return diag_begin("warning: "); }
ttbc_diagnostic_t *ttbc_diag_begin_error(void) { return diag_begin("error: "); }

void ttbc_diag_append(ttbc_diagnostic_t *diag, const char *text)
{
  buf_put(&diag->text, text, strlen(text));
}

void ttbc_diag_finish(ttbc_state_t *es, ttbc_diagnostic_t *diag)
{
  log_append(diag->kind, strlen(diag->kind));
  log_append((const char *)diag->text.data, diag->text.len);
  log_append("\n", 1);
  free(diag->text.data);
  free(diag);
}

int ttbc_get_data_md5(const uint8_t *data, size_t len, uint8_t *digest)
{
  MD5_CONTEXT ctx;
  MD5_init(&ctx);
  MD5_write(&ctx, data, len);
  MD5_final(digest, &ctx);
  return 0;
}

int ttbc_get_file_md5(ttbc_state_t *es, const char *path, uint8_t *digest)
{
  struct file *f = file_get(path, TTBC_FILE_FORMAT_PROGRAM_DATA);
  if (!f)
    return 1;
  return ttbc_get_data_md5(f->data, f->len, digest);
}

int ttbc_shell_escape(ttbc_state_t *es, const uint16_t *cmd, size_t len)
{
  return 1;
}

/* Outputs: the PDF, and messages to the log */

Option_OutputId ttbc_output_open(ttbc_state_t *es, const char *name, int is_gz)
{
  if (strcmp(name, PDF_NAME) != 0 || is_gz)
    return INVALID_HANDLE;
  pdf.len = 0;
  return PDF_HANDLE;
}

Option_OutputId ttbc_output_open_stdout(ttbc_state_t *es)
{
  return STDOUT_HANDLE;
}

size_t ttbc_output_write(ttbc_state_t *es, Option_OutputId handle, const uint8_t *data, size_t len)
{
  if (handle == STDOUT_HANDLE)
    log_append((const char *)data, len);
  else
    buf_put((struct buf *)handle, data, len);
  return len;
}

int ttbc_output_putc(ttbc_state_t *es, Option_OutputId handle, int c)
{
  uint8_t x = c;
  ttbc_output_write(es, handle, &x, 1);
  return c;
}

int ttbc_output_flush(ttbc_state_t *es, Option_OutputId handle) { return 0; }
int ttbc_output_close(ttbc_state_t *es, Option_OutputId handle) { return 0; }

/* Inputs */

Option_InputId ttbc_input_open(ttbc_state_t *es, const char *name, ttbc_file_format format, int is_gz)
{
  const uint8_t *data;
  size_t len;
  if (strcmp(name, XDV_NAME) == 0)
  {
    data = xdv.data;
    len = xdv.len;
  }
  else
  {
    struct file *f = is_gz ? NULL : file_get(name, format);
    if (!f)
      return INVALID_HANDLE;
    data = f->data;
    len = f->len;
  }
  struct input *in = calloc(1, sizeof(*in));
  in->data = data;
  in->len = len;
  return (Option_InputId)in;
}

Option_InputId ttbc_input_open_primary(ttbc_state_t *es) { return INVALID_HANDLE; }

ssize_t ttbc_get_last_input_abspath(ttbc_state_t *es, uint8_t *buffer, size_t len) { return -1; }

size_t ttbc_input_get_size(ttbc_state_t *es, Option_InputId handle)
{
  return ((struct input *)handle)->len;
}

int64_t ttbc_input_get_mtime(ttbc_state_t *es, Option_InputId handle) { return 0; }

size_t ttbc_input_seek(ttbc_state_t *es, Option_InputId handle, ssize_t offset, int whence,
                       int *internal_error)
{
  struct input *in = (struct input *)handle;
  ssize_t base = whence == SEEK_CUR ? (ssize_t)in->pos : whence == SEEK_END ? (ssize_t)in->len : 0;
  ssize_t pos = base + offset;
  if (pos < 0 || (size_t)pos > in->len)
  {
    *internal_error = 1;
    return in->pos;
  }
  in->pos = pos;
  return pos;
}

int ttbc_input_getc(ttbc_state_t *es, Option_InputId handle)
{
  struct input *in = (struct input *)handle;
  return in->pos < in->len ? in->data[in->pos++] : EOF;
}

int ttbc_input_ungetc(ttbc_state_t *es, Option_InputId handle, int ch)
{
  struct input *in = (struct input *)handle;
  if (in->pos == 0)
    return -1;
  in->pos--;
  return 0;
}

ssize_t ttbc_input_read_partial(ttbc_state_t *es, Option_InputId handle, uint8_t *data, size_t len)
{
  struct input *in = (struct input *)handle;
  if (len > in->len - in->pos)
    len = in->len - in->pos;
  memcpy(data, in->data + in->pos, len);
  in->pos += len;
  return len;
}

/* All of it, or an error */
ssize_t ttbc_input_read(ttbc_state_t *es, Option_InputId handle, uint8_t *data, size_t len)
{
  struct input *in = (struct input *)handle;
  if (len > in->len - in->pos)
    return -1;
  return ttbc_input_read_partial(es, handle, data, len);
}

int ttbc_input_close(ttbc_state_t *es, Option_InputId handle)
{
  free((struct input *)handle);
  return 0;
}

/* Compression, with zlib (Tectonic uses flate2) */

FlateResult tectonic_flate_compress(uint8_t *output_ptr, uint64_t *output_len,
                                    const uint8_t *input_ptr, uint64_t input_len,
                                    uint32_t compression_level)
{
  uLongf len = *output_len;
  int ret = compress2(output_ptr, &len, input_ptr, input_len, compression_level);
  *output_len = ret == Z_OK ? len : 0;
  return ret == Z_OK ? FlateResult_Success : FlateResult_OtherError;
}

FlateResult tectonic_flate_decompress(uint8_t *output_ptr, uint64_t *output_len,
                                      const uint8_t *input_ptr, uint64_t input_len)
{
  uLongf len = *output_len;
  int ret = uncompress(output_ptr, &len, input_ptr, input_len);
  *output_len = ret == Z_OK ? len : 0;
  return ret == Z_OK ? FlateResult_StreamEnd : ret == Z_BUF_ERROR ? FlateResult_BufError
                                                                  : FlateResult_OtherError;
}

void *tectonic_flate_new_decompressor(const uint8_t *input_ptr, uint64_t input_len)
{
  z_stream *strm = calloc(1, sizeof(z_stream));
  if (inflateInit(strm) != Z_OK)
  {
    free(strm);
    return NULL;
  }
  strm->avail_in = input_len;
  strm->next_in = (void *)input_ptr;
  return strm;
}

int tectonic_flate_decompress_chunk(void *handle, uint8_t *output_ptr, uint64_t *output_len)
{
  z_stream *strm = handle;
  strm->avail_out = *output_len;
  strm->next_out = output_ptr;
  int ret = inflate(strm, Z_NO_FLUSH);
  *output_len -= strm->avail_out;
  /* As upstream dvipdfmx, a data error at the end of the input is ignored:
     what was decoded is kept. */
  if (ret == Z_DATA_ERROR && strm->avail_in == 0)
    return 0;
  return ret != Z_OK && ret != Z_STREAM_END && !(ret == Z_BUF_ERROR && *output_len == 0);
}

void tectonic_flate_free_decompressor(void *handle)
{
  inflateEnd(handle);
  free(handle);
}

/* The XDV.
 *
 * The page has the XDV of the engine up to the last page, without its
 * postamble: the engine waits for edits instead of ending the run. xdvipdfmx
 * reads the postamble first (the pages, from the last one back, and the
 * fonts): it is added here, as XeTeX would write it. The pointers to the
 * previous page are set again on the way. A document already complete is
 * used as it is. */

enum {
  SET1 = 128, SET_RULE = 132, PUT1 = 133, PUT_RULE = 137, NOP = 138, BOP = 139,
  EOP = 140, PUSH = 141, POP = 142, RIGHT1 = 143, W0 = 147, W1 = 148, X0 = 152,
  X1 = 153, DOWN1 = 157, Y0 = 161, Y1 = 162, Z0 = 166, Z1 = 167, FNT_NUM_0 = 171,
  FNT1 = 235, XXX1 = 239, FNT_DEF1 = 243, PRE = 247, POST = 248, POST_POST = 249,
  BEGIN_REFLECT = 250, END_REFLECT = 251, NATIVE_FONT_DEF = 252, GLYPHS = 253,
  TEXT_AND_GLYPHS = 254, PTEXDIR = 255, PADDING = 223,
};

#define FLAG_COLORED 0x0200
#define FLAG_VARIATIONS 0x0800
#define FLAG_EXTEND 0x1000
#define FLAG_SLANT 0x2000
#define FLAG_EMBOLDEN 0x4000

static uint32_t get_num(const uint8_t *p, int n)
{
  uint32_t v = 0;
  while (n--)
    v = (v << 8) | *p++;
  return v;
}

/* The length of the operation at p (whose opcode is p[0]), 0 if past end */
static size_t op_length(const uint8_t *p, const uint8_t *end)
{
  int op = p[0];
#define NEED(n) do { if ((size_t)(end - p) < (size_t)(n)) return 0; } while (0)
  if (op < SET1 || op == NOP || op == EOP || op == PUSH || op == POP || op == W0 || op == X0 ||
      op == Y0 || op == Z0 || (op >= FNT_NUM_0 && op < FNT1) || op == BEGIN_REFLECT ||
      op == END_REFLECT)
    return 1;
  if (op < SET_RULE) return 1 + op - SET1 + 1;
  if (op == SET_RULE || op == PUT_RULE) return 9;
  if (op < PUT_RULE) return 1 + op - PUT1 + 1;
  if (op == BOP) return 45;
  if (op >= RIGHT1 && op < W0) return 1 + op - RIGHT1 + 1;
  if (op >= W1 && op < X0) return 1 + op - W1 + 1;
  if (op >= X1 && op < DOWN1) return 1 + op - X1 + 1;
  if (op >= DOWN1 && op < Y0) return 1 + op - DOWN1 + 1;
  if (op >= Y1 && op < Z0) return 1 + op - Y1 + 1;
  if (op >= Z1 && op < FNT_NUM_0) return 1 + op - Z1 + 1;
  if (op >= FNT1 && op < XXX1) return 1 + op - FNT1 + 1;
  if (op >= XXX1 && op < FNT_DEF1)
  {
    int k = op - XXX1 + 1;
    NEED(1 + k);
    return 1 + k + get_num(p + 1, k);
  }
  if (op >= FNT_DEF1 && op < PRE)
  {
    int k = op - FNT_DEF1 + 1;
    NEED(1 + k + 14);
    return 1 + k + 14 + p[1 + k + 12] + p[1 + k + 13];
  }
  if (op == NATIVE_FONT_DEF)
  {
    NEED(12);
    unsigned flags = get_num(p + 9, 2);
    size_t len = 12 + p[11] + 4;
    if (flags & FLAG_COLORED) len += 4;
    if (flags & FLAG_EXTEND) len += 4;
    if (flags & FLAG_SLANT) len += 4;
    if (flags & FLAG_EMBOLDEN) len += 4;
    if (flags & FLAG_VARIATIONS)
    {
      NEED(len + 2);
      len += 2 + 4 * get_num(p + len, 2);
    }
    return len;
  }
  if (op == GLYPHS)
  {
    NEED(7);
    return 7 + 10 * get_num(p + 5, 2);
  }
  if (op == TEXT_AND_GLYPHS)
  {
    NEED(3);
    size_t l = 3 + 2 * get_num(p + 1, 2);
    NEED(l + 6);
    return l + 6 + 10 * get_num(p + l + 4, 2);
  }
  if (op == PTEXDIR) return 2;
  return 0; /* PRE, POST, POST_POST: not in a page */
#undef NEED
}

/* The font definitions, by number (each kept once) */
struct font_def { uint32_t id; size_t offset, len; };

static const char *complete_xdv(const uint8_t *data, size_t len)
{
  xdv.len = 0;
  if (len < 15 || data[0] != PRE)
    return "not a DVI file";
  size_t pre_len = 15 + data[14];
  if (pre_len > len)
    return "truncated preamble";

  struct font_def *fonts = NULL;
  int font_count = 0, font_cap = 0;
  uint32_t pages = 0, last_bop = (uint32_t)-1;
  int depth = 0, max_depth = 0;
  size_t pos = pre_len, complete = pre_len; /* the end of the last page */

  buf_put(&xdv, data, len);
  uint8_t *p = xdv.data;
  while (pos < len)
  {
    if (p[pos] == POST)
    {
      /* Already complete (e.g. from the native engine) */
      free(fonts);
      return NULL;
    }
    size_t n = op_length(p + pos, p + len);
    if (n == 0 || pos + n > len)
      break;
    switch (p[pos])
    {
      case BOP:
        /* The pointer to the previous page, as it is now */
        p[pos + 41] = last_bop >> 24; p[pos + 42] = last_bop >> 16;
        p[pos + 43] = last_bop >> 8; p[pos + 44] = last_bop;
        last_bop = pos;
        pages++;
        depth = 0;
        break;
      case EOP:
        complete = pos + 1;
        break;
      case PUSH:
        if (++depth > max_depth)
          max_depth = depth;
        break;
      case POP:
        depth--;
        break;
      default:
        if ((p[pos] >= FNT_DEF1 && p[pos] < PRE) || p[pos] == NATIVE_FONT_DEF)
        {
          uint32_t id = p[pos] == NATIVE_FONT_DEF ? get_num(p + pos + 1, 4)
                                                  : get_num(p + pos + 1, p[pos] - FNT_DEF1 + 1);
          int i = 0;
          while (i < font_count && fonts[i].id != id)
            i++;
          if (i == font_count)
          {
            if (font_count == font_cap)
              fonts = realloc(fonts, (font_cap = font_cap * 2 + 16) * sizeof(*fonts));
            fonts[font_count++] = (struct font_def){id, pos, n};
          }
        }
    }
    pos += n;
  }
  /* A page started and not finished: dropped */
  if (pages > 0 && complete <= last_bop)
  {
    pages--;
    last_bop = get_num(p + last_bop + 41, 4);
  }
  if (pages == 0)
  {
    free(fonts);
    return "no page";
  }
  xdv.len = complete;

  /* Copied from the buffer itself: no reallocation on the way */
  size_t fonts_len = 0;
  for (int i = 0; i < font_count; i++)
    fonts_len += fonts[i].len;
  buf_reserve(&xdv, 29 + fonts_len + 5 + 8);

  /* post p[4] num[4] den[4] mag[4] l[4] u[4] s[2] t[2] */
  size_t post = xdv.len;
  buf_byte(&xdv, POST);
  buf_quad(&xdv, last_bop);
  buf_put(&xdv, xdv.data + 2, 12); /* num, den, mag of the preamble */
  buf_quad(&xdv, 0);               /* tallest and widest pages: unused */
  buf_quad(&xdv, 0);
  buf_byte(&xdv, max_depth >> 8);
  buf_byte(&xdv, max_depth);
  buf_byte(&xdv, pages >> 8);
  buf_byte(&xdv, pages);
  for (int i = 0; i < font_count; i++)
    if (fonts[i].offset < complete)
      buf_put(&xdv, xdv.data + fonts[i].offset, fonts[i].len);
  buf_byte(&xdv, POST_POST);
  buf_quad(&xdv, post);
  buf_byte(&xdv, xdv.data[1]); /* the identification of the preamble */
  for (int k = 0; k < 4 || xdv.len % 4 != 0; k++)
    buf_byte(&xdv, PADDING);
  free(fonts);
  return NULL;
}

/* Entry point: 0 and the PDF, or 1 and an error in the log */

EMSCRIPTEN_KEEPALIVE
int xdvipdfmx_export(const uint8_t *data, size_t len, double build_date, int compress)
{
  const char *error = complete_xdv(data, len);
  if (error)
  {
    ttbc_issue_error(NULL, error);
    return 1;
  }
  XdvipdfmxConfig config = {
    .paperspec = "letter",
    .enable_compression = compress,
    .deterministic_tags = 0,
    .build_date = build_date,
  };
  if (tt_engine_xdvipdfmx_main(NULL, &config, XDV_NAME, PDF_NAME) != 0)
  {
    /* An abort: its message */
    ttbc_issue_error(NULL, _ttbc_get_error_message());
    return 1;
  }
  return pdf.len == 0;
}

EMSCRIPTEN_KEEPALIVE const uint8_t *xdvipdfmx_pdf(void) { return pdf.data; }
EMSCRIPTEN_KEEPALIVE size_t xdvipdfmx_pdf_size(void) { return pdf.len; }
EMSCRIPTEN_KEEPALIVE const char *xdvipdfmx_log(void)
{
  buf_byte(&log_text, 0);
  log_text.len--;
  return (const char *)log_text.data;
}

#ifndef __EMSCRIPTEN__
/* xdvipdfmx-bin.exe IN.xdv OUT.pdf, files looked up in the working directory
 * then ../bundle; the date of the document from SOURCE_DATE_EPOCH */
int main(int argc, char **argv)
{
  if (argc != 3)
  {
    fprintf(stderr, "Usage: %s input.xdv output.pdf\n", argv[0]);
    return 2;
  }
  FILE *f = fopen(argv[1], "rb");
  if (!f)
  {
    perror(argv[1]);
    return 2;
  }
  struct buf in = {0};
  uint8_t chunk[65536];
  size_t n;
  while ((n = fread(chunk, 1, sizeof(chunk), f)) > 0)
    buf_put(&in, chunk, n);
  fclose(f);
  const char *epoch = getenv("SOURCE_DATE_EPOCH");
  int status = xdvipdfmx_export(in.data, in.len, epoch ? atof(epoch) : (double)time(NULL), 1);
  if (status == 0)
  {
    f = fopen(argv[2], "wb");
    if (!f || fwrite(pdf.data, 1, pdf.len, f) != pdf.len)
    {
      perror(argv[2]);
      return 2;
    }
    fclose(f);
  }
  return status;
}
#endif
