/* The I/O of the LuaTeX compartment, included by rmain.c (RETCON_LUATEX).

   commode redirects the stdio calls of the compartment to retcon_io_*
   (boundary -io), and its kpathsea's checked file functions to kpse_io_*
   (tools/luatex/kpse-io.c in commode, replaced here). They are implemented on
   the handles and the VFS of the bridge above, as the ttstub_* calls of
   XeTeX: the reads are tracked for the invalidation and the marks, the files
   written are new versions of their entries, the DVI and the log go to their
   channels, the terminal (stdout) to CHAN_OUT; the handles are saved with the
   checkpoints of the driver. A FILE * of the compartment is a handle of the
   table; stderr and the files of the driver are the ones of stdio.

   The data the driver writes into the memory of the compartment (fread,
   fgets, fstat) is logged on the trail first (retcon_trail_store), as
   commode's retcon_io does.

   The lookups of kpathsea (lkpse.c) are the ones of the bridge too
   (kpse_io_find_file): the files of the user, then the bundle. The format
   given by the host is LUATEX_FORMAT; LuaTeX reads it through zlib, from a
   copy in a temporary file (kpse_io_gzdopen). */

#include <errno.h>
#include <zlib.h>
#include <utime.h>
#include "retcon_io.h"
#include "extractbb.c"
#ifdef __linux__
#include <sys/mman.h>
#endif

// The descriptors of the handles (fileno), for fstat and gzdopen
#define LIO_FD_BASE (1 << 29)

static handle_t lio_terminal = {.kind = H_CHANNEL, .chan = CHAN_OUT};

// The handle of [f], or NULL for a stream of stdio
static handle_t *lio(FILE *f)
{
  if (f == stdout)
    return &lio_terminal;
  handle_t *h = (handle_t *)f;
  return h >= handles && h < handles + MAX_HANDLES ? h : NULL;
}

static bool lio_reading(handle_t *h)
{
  return h->kind == H_INPUT || h->kind == H_FORMAT || h->kind == H_DATA;
}

// The copies of other files in [bytes] from [offset] of the file read by
// [f], for the input clock of LuaTeX (see ttstub_input_shadow)
const unsigned long long *luatex_input_shadow(FILE *f, unsigned long long offset, unsigned long long bytes)
{
  handle_t *h = lio(f);
  return h ? (const unsigned long long *)ttstub_input_shadow((void *)h, offset, bytes) : NULL;
}

// A lookup without extensions (LuaTeX gives the names kpathsea found)
#define LIO_PLAIN ((ttbc_file_format)-1)

FILE *retcon_io_fopen(const char *path, const char *mode)
{
  handle_t *h = NULL;
  if (mode[0] == 'r' && !strchr(mode, '+'))
  {
    if (state.format.data && strcmp(path, LUATEX_FORMAT ".fmt") == 0)
      h = new_handle(H_FORMAT);
    else
      h = input_open(path, LIO_PLAIN, true);
  }
  else if (mode[0] == 'w' || mode[0] == 'a')
  {
#ifdef FORMAT_GENERATION
    if (str_endswith(path, ".fmt"))
    {
      printf("Opening %s for format output.\n", path);
      FILE *f = fopen(path, "wb");
      h = f ? new_handle(H_FILE) : NULL;
      if (h)
        h->file = f;
    }
    else
#endif
    {
      // (appending: a new version, with the contents of the last one)
      struct vfs_entry *old = mode[0] == 'a' ? xtable_find(&state.vfs, MK_KEY(path))->value : NULL;
      struct vfs_output *last = old ? old->output : NULL;
      h = (handle_t *)ttstub_output_open(path, 0);
      if (h && h->kind == H_OUTPUT && last && last->contents.len)
        ttstub_output_write((void *)h, (const char *)last->contents.data, last->contents.len);
    }
  }
  if (!h)
  {
    errno = ENOENT;
    return NULL;
  }
  h->eof = false;
  return (FILE *)h;
}

FILE *retcon_io_freopen(const char *path, const char *mode, FILE *f)
{
  if (!lio(f))
    return freopen(path, mode, f);
  retcon_io_fclose(f);
  return path ? retcon_io_fopen(path, mode) : NULL;
}

int retcon_io_fclose(FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fclose(f);
  if (h == &lio_terminal)
    return 0;
  if (lio_reading(h))
    return ttstub_input_close((void *)h);
  return ttstub_output_close((void *)h);
}

int retcon_io_setvbuf(FILE *f, char *buf, int mode, size_t n)
{
  return lio(f) ? 0 : setvbuf(f, buf, mode, n);
}

void retcon_io_flockfile(FILE *f)
{
  if (!lio(f))
    flockfile(f);
}

void retcon_io_funlockfile(FILE *f)
{
  if (!lio(f))
    funlockfile(f);
}

/* Reading */

size_t retcon_io_fread(void *data, size_t size, size_t n, FILE *f)
{
  retcon_trail_store(data, size * n);
  handle_t *h = lio(f);
  if (!h)
    return fread(data, size, n, f);
  if (!lio_reading(h) || size == 0 || n == 0)
    return 0;
  size_t got = ttstub_input_read((void *)h, data, size * n);
  if (got < size * n)
    h->eof = true;
  // (a partial element is read too, as by stdio)
  return got / size;
}

int retcon_io_fgetc(FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fgetc(f);
  if (!lio_reading(h))
    return EOF;
  int c = ttstub_input_getc((void *)h);
  if (c == EOF)
    h->eof = true;
  return c;
}

int retcon_io_getc(FILE *f)
{
  return retcon_io_fgetc(f);
}

int retcon_io_ungetc(int c, FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return ungetc(c, f);
  if (c == EOF || !lio_reading(h) || h->pos == 0)
    return EOF;
  h->eof = false;
  return ttstub_input_ungetc((void *)h, c);
}

char *retcon_io_fgets(char *s, int n, FILE *f)
{
  retcon_trail_store(s, n > 0 ? n : 0);
  handle_t *h = lio(f);
  if (!h)
    return fgets(s, n, f);
  int k = 0;
  while (k < n - 1)
  {
    int c = retcon_io_fgetc(f);
    if (c == EOF)
      break;
    s[k++] = c;
    if (c == '\n')
      break;
  }
  if (k == 0 && n > 1)
    return NULL;
  if (n > 0)
    s[k] = 0;
  return s;
}

/* Writing */

size_t retcon_io_fwrite(const void *data, size_t size, size_t n, FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fwrite(data, size, n, f);
  if (lio_reading(h) || size == 0)
    return 0;
  ttstub_output_write((void *)h, data, size * n);
  return n;
}

int retcon_io_fputc(int c, FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fputc(c, f);
  char ch = c;
  return retcon_io_fwrite(&ch, 1, 1, f) == 1 ? (unsigned char)c : EOF;
}

int retcon_io_putc(int c, FILE *f)
{
  return retcon_io_fputc(c, f);
}

int retcon_io_putchar(int c)
{
  return retcon_io_fputc(c, stdout);
}

int retcon_io_fputs(const char *s, FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fputs(s, f);
  retcon_io_fwrite(s, 1, strlen(s), f);
  return 0;
}

int retcon_io_puts(const char *s)
{
  retcon_io_fputs(s, stdout);
  return retcon_io_fputc('\n', stdout);
}

int retcon_io_vfprintf(FILE *f, const char *fmt, va_list ap)
{
  if (!lio(f))
    return vfprintf(f, fmt, ap);
  va_list aq;
  va_copy(aq, ap);
  int len = vsnprintf(scratch_buf, sizeof scratch_buf, fmt, ap);
  if (len >= (int)sizeof scratch_buf)
  {
    char *big = malloc(len + 1);
    if (!big)
      abort();
    vsnprintf(big, len + 1, fmt, aq);
    retcon_io_fwrite(big, 1, len, f);
    free(big);
  }
  else if (len > 0)
    retcon_io_fwrite(scratch_buf, 1, len, f);
  va_end(aq);
  return len;
}

int retcon_io_fprintf(FILE *f, const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  int r = retcon_io_vfprintf(f, fmt, ap);
  va_end(ap);
  return r;
}

int retcon_io_printf(const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  int r = retcon_io_vfprintf(stdout, fmt, ap);
  va_end(ap);
  return r;
}

// The DVI is flushed at the end of each page (dvi_flush_page in the clock
// patch of LuaTeX): a page for the host
int retcon_io_fflush(FILE *f)
{
  handle_t *h = f ? lio(f) : NULL;
  if (!h)
    return f ? fflush(f) : 0;
  if (!lio_reading(h))
    ttstub_output_flush((void *)h);
  return 0;
}

/* Positions */

int retcon_io_fseeko(FILE *f, off_t offset, int whence)
{
  handle_t *h = lio(f);
  if (!h)
    return fseeko(f, offset, whence);
  if (!lio_reading(h))
  {
    // (the outputs are only appended to)
    errno = ESPIPE;
    return -1;
  }
  // Read out of order: the reads are no longer tracked by position
  if (h->kind == H_INPUT && h->entry->input.data)
    h->entry->input.binary = true;
  size_t size = handle_length(h);
  off_t at = whence == SEEK_CUR ? (off_t)h->pos + offset : whence == SEEK_END ? (off_t)size + offset : offset;
  if (at < 0)
  {
    errno = EINVAL;
    return -1;
  }
  // (past the end: at the end, as no file is written by seeking)
  h->pos = (size_t)at < size ? (size_t)at : size;
  h->eof = false;
  return 0;
}

int retcon_io_fseek(FILE *f, long offset, int whence)
{
  return retcon_io_fseeko(f, offset, whence);
}

off_t retcon_io_ftello(FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return ftello(f);
  switch (h->kind)
  {
    case H_OUTPUT: return h->output->contents.len;
    case H_FILE: return ftello(h->file);
    case H_CHANNEL:
    {
      struct outbuf *b = channel_buffer(h->chan);
      return b->offset + b->bufpos;
    }
    default: return h->pos;
  }
}

long retcon_io_ftell(FILE *f)
{
  return retcon_io_ftello(f);
}

// (the large-file names, which some builds of the compartment call)
int retcon_io_fseeko64(FILE *f, off_t offset, int whence)
{
  return retcon_io_fseeko(f, offset, whence);
}

off_t retcon_io_ftello64(FILE *f)
{
  return retcon_io_ftello(f);
}

void retcon_io_rewind(FILE *f)
{
  if (!lio(f))
    rewind(f);
  else
    retcon_io_fseeko(f, 0, SEEK_SET);
}

int retcon_io_feof(FILE *f)
{
  handle_t *h = lio(f);
  return h ? h->eof : feof(f);
}

int retcon_io_ferror(FILE *f)
{
  return lio(f) ? 0 : ferror(f);
}

void retcon_io_clearerr(FILE *f)
{
  handle_t *h = lio(f);
  if (h)
    h->eof = false;
  else
    clearerr(f);
}

int retcon_io_fileno(FILE *f)
{
  handle_t *h = lio(f);
  if (!h)
    return fileno(f);
  return h == &lio_terminal ? 1 : LIO_FD_BASE + (int)(h - handles);
}

static handle_t *lio_fd(int fd)
{
  return fd >= LIO_FD_BASE && fd < LIO_FD_BASE + MAX_HANDLES ? &handles[fd - LIO_FD_BASE] : NULL;
}

int retcon_io_fstat(int fd, struct stat *st)
{
  retcon_trail_store(st, sizeof *st);
  handle_t *h = lio_fd(fd);
  if (!h)
    return fstat(fd, st);
  memset(st, 0, sizeof *st);
  st->st_mode = S_IFREG | 0644;
  st->st_size = lio_reading(h) ? handle_length(h) : retcon_io_ftello((FILE *)h);
  st->st_mtime = state.document_time;
  return 0;
}

/* The clock: the time of the document */

int retcon_io_gettimeofday(struct timeval *tv, void *tz)
{
  (void)tz;
  retcon_trail_store(tv, sizeof *tv);
  tv->tv_sec = state.document_time;
  tv->tv_usec = 0;
  return 0;
}

time_t retcon_io_time(time_t *t)
{
  if (t)
  {
    retcon_trail_store(t, sizeof *t);
    *t = state.document_time;
  }
  return state.document_time;
}

// (the driver attaches its state itself, in tex_start)
void retcon_io_attach(void) {}

/* kpathsea's checked functions (kpse-io.c in commode) */

static void lio_fatal(const char *what, const char *name)
{
  snprintf(scratch_buf, sizeof scratch_buf, "%s: %s failed", name, what);
  free(state.fatal);
  state.fatal = strdup(scratch_buf);
  retcon_trail_exit(3);
}

FILE *kpse_io_xfopen(const char *name, const char *mode)
{
  FILE *f = retcon_io_fopen(name, mode);
  if (!f)
    lio_fatal("fopen", name);
  return f;
}

void kpse_io_xfclose(FILE *f, const char *name)
{
  if (retcon_io_fclose(f) == EOF)
    lio_fatal("fclose", name);
}

void kpse_io_xfseek(FILE *f, long off, int whence, const char *name)
{
  if (retcon_io_fseek(f, off, whence) != 0)
    lio_fatal("fseek", name);
}

void kpse_io_xfseeko(FILE *f, off_t off, int whence, const char *name)
{
  if (retcon_io_fseeko(f, off, whence) != 0)
    lio_fatal("fseeko", name);
}

long kpse_io_xftell(FILE *f, const char *name)
{
  long r = retcon_io_ftell(f);
  if (r < 0)
    lio_fatal("ftell", name);
  return r;
}

off_t kpse_io_xftello(FILE *f, const char *name)
{
  off_t r = retcon_io_ftello(f);
  if (r < 0)
    lio_fatal("ftello", name);
  return r;
}

/* Lookups */

static const char *exts_lua[]  = {".lua", "", ".lua", NULL};
static const char *exts_ofm[]  = {".ofm/.tfm", "", ".ofm", ".tfm", NULL};
static const char *exts_ovf[]  = {".ovf/.vf", "", ".ovf", ".vf", NULL};
static const char *exts_cnf[]  = {".cnf", "", ".cnf", NULL};

// kpathsea's formats (kpse_file_format_type) whose numbers are not those of
// the bridge (which come from kpathsea's)
enum { KPSE_FMT = 10, KPSE_OFM = 20, KPSE_OVF = 23, KPSE_CNF = 8, KPSE_LUA = 51 };

// The file kpathsea would find for [name] in [format]: the name of its
// entry, without the prefix of the bundle (NULL if missing). The lookup is
// tracked: a missing file added later invalidates the run from there.
char *kpse_io_find_file(const char *name, int format, int must_exist)
{
  (void)must_exist;
  if (format == KPSE_FMT)
  {
    if (state.format.data)
      return strdup(LUATEX_FORMAT ".fmt");
    // (making the format: the formats are not files of the VFS)
    return NULL;
  }
  const char **exts = format == KPSE_LUA ? exts_lua : format == KPSE_OFM ? exts_ofm
                    : format == KPSE_OVF ? exts_ovf : format == KPSE_CNF ? exts_cnf
                    : extensions_to_try(format);
  struct vfs_entry *e = open_reader_exts(name, exts);
  if (!e)
    return NULL;
  const char *p = e->path;
  if (strncmp(p, "bundle://", 9) == 0)
    p += 9;
  return strdup(p);
}

char *kpse_io_kpathsea_find_file(void *kpse, const char *name, int format, int must_exist)
{
  (void)kpse;
  return kpse_io_find_file(name, format, must_exist);
}

char *kpse_io_readable_file(char *name)
{
  return open_reader(name, LIO_PLAIN) ? name : NULL;
}

/* zlib: the format, and the gzipped files of Lua (the lgzip library) */

// A temporary descriptor (a copy of a file, or the compressed output)
static int lio_scratch_fd(void)
{
#ifdef __linux__
  return memfd_create("gz", 0);
#else
  FILE *t = tmpfile();
  int m = t ? dup(fileno(t)) : -1;
  if (t)
    fclose(t);
  return m;
#endif
}

// The streams writing to handles: zlib writes to a temporary descriptor,
// copied to the handle when the stream is closed
static struct { gzFile gz; handle_t *to; int fd; } lio_gz_outs[4];

// zlib reads a handle through a copy of its file, from its position
void *kpse_io_gzdopen(int fd, const char *mode)
{
  handle_t *h = lio_fd(fd);
  if (!h)
    return gzdopen(fd, mode);
  int m = lio_scratch_fd();
  if (m < 0)
    lio_fatal("a temporary file", "gzdopen");
  if (mode[0] != 'r')
  {
    for (int i = 0; i < 4; i++)
      if (!lio_gz_outs[i].gz)
      {
        lio_gz_outs[i].fd = dup(m);
        lio_gz_outs[i].to = h;
        return lio_gz_outs[i].gz = gzdopen(m, mode);
      }
    lio_fatal("a free stream", "gzdopen");
  }
  if (h->kind == H_INPUT && h->entry->input.data)
    h->entry->input.binary = true;
  size_t size = handle_length(h);
  char chunk[65536];
  for (size_t at = h->pos; at < size;)
  {
    size_t n = size - at < sizeof chunk ? size - at : sizeof chunk;
    if (h->kind == H_FORMAT)
      memcpy(chunk, (char *)state.format.data + at, n);
    else if (h->kind == H_DATA)
      memcpy(chunk, h->data + at, n);
    else
      entry_copy(h->entry, at, chunk, n);
    for (size_t w = 0; w < n;)
    {
      ssize_t k = write(m, chunk + w, n - w);
      if (k <= 0)
        lio_fatal("write", "gzdopen");
      w += k;
    }
    at += n;
  }
  lseek(m, 0, SEEK_SET);
  return gzdopen(m, mode);
}

int kpse_io_gzclose(gzFile gz)
{
  for (int i = 0; i < 4; i++)
    if (lio_gz_outs[i].gz == gz && gz)
    {
      int r = gzclose(gz);
      char buf[65536];
      ssize_t n;
      lseek(lio_gz_outs[i].fd, 0, SEEK_SET);
      while ((n = read(lio_gz_outs[i].fd, buf, sizeof buf)) > 0)
        ttstub_output_write((void *)lio_gz_outs[i].to, buf, n);
      close(lio_gz_outs[i].fd);
      lio_gz_outs[i].gz = NULL;
      return r;
    }
  return gzclose(gz);
}

/* The readers of images outside the compartment, libpng and pplib (LuaTeX's
   PDF mode, as for XDV), read the files through the handles: libpng by a read
   function on the handle, pplib from a copy of the file in memory, which it
   frees (the aliases of commode's luatex.trail) */
typedef void (*lio_png_read_fn)(void *png, unsigned char *data, size_t len);
void png_set_read_fn(void *png, void *io, lio_png_read_fn fn);
void *png_get_io_ptr(const void *png);
void png_error(const void *png, const char *message);

static void lio_png_read(void *png, unsigned char *data, size_t len)
{
  if (retcon_io_fread(data, 1, len, png_get_io_ptr(png)) != len)
    png_error(png, "Read Error");
}

void kpse_io_png_init_io(void *png, FILE *f)
{
  png_set_read_fn(png, f, lio_png_read);
}

void *kpse_io_ppdoc_load(const char *name)
{
  FILE *f = retcon_io_fopen(name, "rb");
  if (!f)
    return NULL;
  size_t len = 0, cap = 65536;
  unsigned char *data = malloc(cap);
  for (size_t n; data && (n = retcon_io_fread(data + len, 1, cap - len, f)) > 0;)
  {
    len += n;
    if (len == cap)
      data = realloc(data, cap *= 2);
  }
  retcon_io_fclose(f);
  if (!data)
    lio_fatal("malloc", name);
  return ppdoc_mem(data, len);
}

// zlib writes the output of a stream into the buffer of the compartment at
// next_out: logged, as far as avail_out, before the call
int kpse_io_inflate(z_streamp s, int flush)
{
  if (s->next_out && s->avail_out)
    retcon_trail_store(s->next_out, s->avail_out);
  return inflate(s, flush);
}

int kpse_io_deflate(z_streamp s, int flush)
{
  if (s->next_out && s->avail_out)
    retcon_trail_store(s->next_out, s->avail_out);
  return deflate(s, flush);
}

/* The files of the system: the calls of the primitives of the compartment
   (prims.c, compiled with these names: see retcon.mk), on the VFS. There
   are no other directories than the root of the files of the user and the
   cache, no processes, no temporary files, no environment. */

static bool lio_dir(const char *path)
{
  while (path[0] == '.' && path[1] == '/')
    path += 2;
  // In the cache, what is not a file (luaotfload looks for its files with
  // lfs.isfile: they would never be found), but for names with an extension:
  // those of the files, which lualibs's file.is_readable would take for
  // readable directories (luatexja's cache, opened at once)
  if (strncmp(path, "luatex-cache", 12) == 0 && (path[12] == 0 || path[12] == '/'))
  {
    const char *base = strrchr(path, '/');
    return !strchr(base ? base + 1 : path, '.') && !open_reader(path, LIO_PLAIN);
  }
  return path[0] == 0 || strcmp(path, ".") == 0 || strcmp(path, "/") == 0 ||
         strcmp(path, LIO_FONTS) == 0;
}

#define LIO_STAT(name, type)                                    \
  int name(const char *restrict path, type *restrict st)        \
  {                                                             \
    retcon_trail_store(st, sizeof *st);                         \
    memset(st, 0, sizeof *st);                                  \
    st->st_mtime = state.document_time;                         \
    if (lio_dir(path))                                          \
    {                                                           \
      st->st_mode = S_IFDIR | 0755;                             \
      return 0;                                                 \
    }                                                           \
    struct vfs_entry *e = open_reader(path, LIO_PLAIN);         \
    if (!e)                                                     \
    {                                                           \
      errno = ENOENT;                                           \
      return -1;                                                \
    }                                                           \
    st->st_mode = S_IFREG | 0644;                               \
    st->st_size = entry_length(e);                              \
    return 0;                                                   \
  }

LIO_STAT(lio_stat, struct stat)
LIO_STAT(lio_lstat, struct stat)
#ifdef __GLIBC__
LIO_STAT(lio_stat64, struct stat64)
LIO_STAT(lio_lstat64, struct stat64)
#endif

int lio_access(const char *path, int mode)
{
  (void)mode;
  if (lio_dir(path) || open_reader(path, LIO_PLAIN))
    return 0;
  errno = ENOENT;
  return -1;
}

// The listings: of the root, the files of the user and of the bundle; of
// LIO_FONTS, their fonts (for the database of the fonts of luaotfload); the
// other directories are empty
struct lio_dir
{
  char **names;
  size_t count, next;
  struct dirent entry;
#ifdef __GLIBC__
  struct dirent64 entry64;
#endif
};

static bool lio_font(const char *name)
{
  static const char *exts[] = {".otf", ".ttf", ".ttc", ".otc", ".pfb", ".afm", NULL};
  const char *dot = strrchr(name, '.');
  for (int i = 0; dot && exts[i]; i++)
    if (strcasecmp(dot, exts[i]) == 0)
      return true;
  return false;
}

static void lio_list(struct lio_dir *d, const char *dir, bool fonts)
{
#ifndef RETCON_WORKER
  DIR *sys = opendir(dir);
  struct dirent *e;
  while (sys && (e = readdir(sys)))
  {
    if (e->d_name[0] == '.' || (fonts && !lio_font(e->d_name)))
      continue;
    d->names = realloc(d->names, (d->count + 1) * sizeof *d->names);
    if (!d->names)
      abort();
    d->names[d->count++] = strdup(e->d_name);
  }
  if (sys)
    closedir(sys);
#else
  (void)d; (void)dir; (void)fonts;
#endif
}

DIR *lio_opendir(const char *path)
{
  if (!lio_dir(path))
  {
    errno = ENOENT;
    return NULL;
  }
  struct lio_dir *d = calloc(1, sizeof *d);
  if (!d)
    abort();
  while (path[0] == '.' && path[1] == '/')
    path += 2;
  bool fonts = strcmp(path, LIO_FONTS) == 0;
  if (path[0] == 0 || strcmp(path, ".") == 0 || fonts)
  {
    lio_list(d, ".", fonts);
    lio_list(d, "../bundle", fonts);
  }
  return (DIR *)d;
}

static const char *lio_next(DIR *dir)
{
  struct lio_dir *d = (struct lio_dir *)dir;
  return d->next < d->count ? d->names[d->next++] : NULL;
}

struct dirent *lio_readdir(DIR *dir)
{
  struct lio_dir *d = (struct lio_dir *)dir;
  const char *name = lio_next(dir);
  if (!name)
    return NULL;
  memset(&d->entry, 0, sizeof d->entry);
  d->entry.d_type = DT_REG;
  snprintf(d->entry.d_name, sizeof d->entry.d_name, "%s", name);
  return &d->entry;
}

#ifdef __GLIBC__
struct dirent64 *lio_readdir64(DIR *dir)
{
  struct lio_dir *d = (struct lio_dir *)dir;
  const char *name = lio_next(dir);
  if (!name)
    return NULL;
  memset(&d->entry64, 0, sizeof d->entry64);
  d->entry64.d_type = DT_REG;
  snprintf(d->entry64.d_name, sizeof d->entry64.d_name, "%s", name);
  return &d->entry64;
}
#endif

int lio_closedir(DIR *dir)
{
  struct lio_dir *d = (struct lio_dir *)dir;
  for (size_t i = 0; i < d->count; i++)
    free(d->names[i]);
  free(d->names);
  free(d);
  return 0;
}

int lio_mkdir(const char *path, mode_t mode) { (void)path; (void)mode; return 0; }
int lio_rmdir(const char *path) { (void)path; return 0; }
int lio_chdir(const char *path) { return lio_dir(path) ? 0 : (errno = ENOENT, -1); }

char *lio_getcwd(char *buf, size_t size)
{
  if (size < 2)
  {
    errno = ERANGE;
    return NULL;
  }
  retcon_trail_store(buf, 2);
  strcpy(buf, ".");
  return buf;
}

// (the files written stay: a later version replaces them)
int lio_unlink(const char *path) { (void)path; return 0; }
int lio_remove(const char *path) { (void)path; return 0; }

// A file written moved: a new version at [to], with its contents
int lio_rename(const char *from, const char *to)
{
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(from))->value;
  if (!e || !e->output)
  {
    errno = ENOENT;
    return -1;
  }
  handle_t *h = open_output(to);
  if (!h)
    return -1;
  ttstub_output_write((void *)h, (const char *)e->output->contents.data, e->output->contents.len);
  ttstub_output_close((void *)h);
  return 0;
}

int lio_utime(const char *path, const void *times) { (void)path; (void)times; return 0; }
ssize_t lio_readlink(const char *restrict path, char *restrict buf, size_t size)
{
  (void)path; (void)buf; (void)size;
  errno = EINVAL;
  return -1;
}
int lio_symlink(const char *a, const char *b) { (void)a; (void)b; errno = EPERM; return -1; }
int lio_link(const char *a, const char *b) { (void)a; (void)b; errno = EPERM; return -1; }

FILE *lio_tmpfile(void) { errno = EPERM; return NULL; }
int lio_mkstemp(char *template) { (void)template; errno = EPERM; return -1; }
char *lio_mkdtemp(char *template) { (void)template; errno = EPERM; return NULL; }

char *lio_getenv(const char *name) { (void)name; return NULL; }

// The commands of the restricted shell escape (lkpse.c) read through a
// pipe: only extractbb, answered by extractbb.c. The figure is read as a binary file: any change
// invalidates from its first use.
FILE *lio_popen(const char *cmd, const char *mode)
{
  char file[PATH_MAX];
  int page;
  enum xbb_box box;
  if (strcmp(mode, "r") != 0 || !xbb_command(cmd, file, sizeof file, &page, &box))
  {
    errno = EPERM;
    return NULL;
  }
  handle_t *fig = input_open(file, LIO_PLAIN, false);
  if (!fig)
  {
    errno = ENOENT;
    return NULL;
  }
  size_t len = entry_length(fig->entry);
  unsigned char *data = malloc(len ? len : 1);
  if (!data)
    abort();
  entry_copy(fig->entry, 0, data, len);
  log_entry(fig->entry);
  ttstub_input_close((void *)fig);
  const char *text = xbb_answer(file, data, len, page, box);
  free(data);
  handle_t *h = text ? new_handle(H_DATA) : NULL;
  if (!h)
  {
    errno = EINVAL;
    return NULL;
  }
  h->data = text;
  h->length = strlen(text);
  return (FILE *)h;
}

int lio_pclose(FILE *f)
{
  return lio(f) ? retcon_io_fclose(f) : -1;
}

// latexminted, the Python executable of minted 3, answered by the host
// (app/minted.js): minted writes its request in _MD5.data.minted and inputs
// the files latexminted writes, which are written here as outputs of TeX.
// The restricted shell escape gives the command quoted by kpathsea:
// latexminted 'COMMAND' '--timestamp' 'TIME' 'MD5'.

static uint32_t lio_u32(const unsigned char *p)
{
  return p[0] | p[1] << 8 | p[2] << 16 | (uint32_t)p[3] << 24;
}

static int lio_latexminted(const char *cmd)
{
  // The arguments, unquoted, one per line
  char args[1024], *a = args, *end = args + sizeof args - 2;
  int argc = 0;
  const char *p = cmd + strlen("latexminted");
  char md5[64] = "";
  while (*p)
  {
    while (*p == ' ')
      p++;
    if (!*p)
      break;
    char *start = a;
    while (*p && *p != ' ' && a < end)
    {
      if (*p == '\'')
      {
        for (p++; *p && *p != '\'' && a < end; p++)
          *a++ = *p;
        if (*p)
          p++;
      }
      else
        *a++ = *p++;
    }
    snprintf(md5, sizeof md5, "%.*s", (int)(a - start), start);
    *a++ = '\n';
    argc++;
  }
  if (argc < 2 || a >= end)
    return 127 << 8;
  a[-1] = 0;

  // The request
  char name[PATH_MAX];
  snprintf(name, sizeof name, "_%s.data.minted", md5);
  char *data = NULL;
  size_t len = 0;
  FILE *f = retcon_io_fopen(name, "rb");
  if (f)
  {
    size_t cap = 4096;
    data = malloc(cap);
    for (size_t n; data && (n = retcon_io_fread(data + len, 1, cap - len, f)) > 0;)
    {
      len += n;
      if (len == cap)
        data = realloc(data, cap *= 2);
    }
    retcon_io_fclose(f);
    if (!data)
      abort();
  }

  // The answer: the status, the number of files, and for each its name and
  // its contents (lengths in 4 bytes, little-endian)
  size_t sz = host_minted(args, data, len);
  free(data);
  if (sz < 8)
    return 127 << 8;
  unsigned char *answer = malloc(sz);
  if (!answer)
    abort();
  host_minted_fetch(answer, sz);
  int status = (int)lio_u32(answer);
  uint32_t count = lio_u32(answer + 4);
  size_t at = 8;
  for (uint32_t i = 0; i < count && at + 4 <= sz; i++)
  {
    uint32_t nlen = lio_u32(answer + at);
    if (at + 4 + nlen + 4 > sz || nlen >= sizeof name)
      break;
    memcpy(name, answer + at + 4, nlen);
    name[nlen] = 0;
    at += 4 + nlen;
    uint32_t clen = lio_u32(answer + at);
    at += 4;
    if (at + clen > sz)
      break;
    FILE *o = retcon_io_fopen(name, "wb");
    if (o)
    {
      retcon_io_fwrite(answer + at, 1, clen, o);
      retcon_io_fclose(o);
      // minted looked it up, missing, just before asking for it: not a
      // stale read for converge, which would run another pass for it
      struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(name))->value;
      if (e)
        e->generated = true;
    }
    at += clen;
  }
  free(answer);
  return status << 8;
}

int lio_system(const char *cmd)
{
  if (strncmp(cmd, "latexminted ", strlen("latexminted ")) == 0)
    return lio_latexminted(cmd);
  return -1;
}
int lio_execv(const char *path, char *const *argv) { (void)path; (void)argv; errno = EPERM; return -1; }
int lio_execve(const char *path, char *const *argv, char *const *envp)
{
  (void)path; (void)argv; (void)envp;
  errno = EPERM;
  return -1;
}
pid_t lio_fork(void) { errno = EPERM; return -1; }
FILE *lio_tmpfile64(void) { return lio_tmpfile(); }
int lio_mkstemp64(char *template) { return lio_mkstemp(template); }
