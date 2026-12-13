/* The driver of the engines of the app: the XeTeX and the LuaTeX of
   texpresso-engines (../engines), rewritten by commode's retcon, as
   compartments (retcon.mk, see doc/RETCON.md). It took over from dmain.c,
   the driver of the engine instrumented by hand the app had first, whose
   protocol with the host it keeps.

   The compartment logs its mutations on a trail: it takes checkpoints and
   backtracks to them, and it yields at the big_switch of main_control
   every few thousand passes, or at the next one when asked
   (retcon_trail_request_yield): the driver gets control back there,
   between two commands. These are its steps: the driver counts them, and
   the trackers of the inputs record the step of their reads, for the
   invalidation, the marks and the convergence.

   The engine calls the tectonic bridge (ttstub_*), implemented here on the
   VFS and the output channels. The state of the driver that
   depends on the run (the handles, the positions of the outputs, the log
   of the entries) is saved with each checkpoint and restored by the
   backtracks (retcon_trail_attach).

   Each character read gets a tag from the input clock of the compartment
   (retcon_clock.h); the XDV carries the tags of the glyphs (operation 250).
   The errors are placed with them. */

#ifdef RETCON_LUATEX
// (memfd_create, stat64)
#define _GNU_SOURCE
// The LuaTeX compartment (doc/RETCON.md): its interface is the main, the
// runtime and the clock; its stdio and kpathsea are implemented here (lio.c)
#include <ctype.h>
#include "tectonic_bridge_core.h"
int luatex_main(int argc, char **argv);
// The name of the format of the host, for LuaTeX (--fmt)
#define LUATEX_FORMAT "texpresso"
// The directory of the fonts of the VFS, for luaotfload (see lio.c)
#define LIO_FONTS "/fonts"
#else
#include "compartment.h"
#endif
#include "retcon_trail.h"
#include "retcon_clock.h"
#include "tectonic_bridge_flate.h"
#include "util.h"
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <unistd.h>
#include <limits.h>
#include <math.h>
#include <setjmp.h>
#include <stddef.h>
#include <strings.h>
#include <dirent.h>
#include <sys/time.h>
#include <time.h>
#ifdef __GLIBC__
#include <malloc.h>
#endif

#ifdef __EMSCRIPTEN__
#include <emscripten.h>
#else
#define EMSCRIPTEN_KEEPALIVE
#define EM_JS(...)
#endif

// The engine of the worker (see app/worker.js). RETCON_NODE is the native
// driver in wasm, run by node on the files: the LuaTeX format, and the caches
// of Lua bytecode made with it, are those of wasm
#if defined(__EMSCRIPTEN__) && !defined(RETCON_NODE)
#define RETCON_WORKER
#endif

static char *strcats(const char *text[])
{
  size_t size = 1;
  for (const char **t = text; *t; t++)
    size += strlen(*t);
  char *data = malloc(size);
  char *p = data;
  for (const char **t = text; *t; t++)
    p = stpcpy(p, *t);
  *p = 0;
  return data;
}

static bool str_endswith(const char *str, const char *sfx)
{
  size_t len = strlen(str), slen = strlen(sfx);
  return len >= slen && strcmp(str + len - slen, sfx) == 0;
}

enum output_channel
{
  CHAN_DVI,
  CHAN_LOG,
  // SyncTeX, of the former driver: not written, the tags of the input clock
  // replace it
  CHAN_UNUSED,
  CHAN_OUT,
  // Diagnostics: 'E' (error) or 'W' (warning), "file:line: message", '\0'
  CHAN_DIAG,
  CHAN_COUNT,
  // The input clock, to place the tags of the XDV (ui/tags.js), posted
  // when the driver gets control: the log, entries of 16 bytes (clock,
  // file, offset, parent: little-endian, 4 bytes each, the offset
  // truncated); the names of the files, each ending with '\0'; the
  // contexts of the macro calls, 8 bytes each (parent, tag)
  CHAN_CLOCK = CHAN_COUNT,
  CHAN_FILES,
  CHAN_CALLS,
  // How far the engine read: the clock of the next byte (4 bytes, at
  // offset 0), posted with the clock; empty after a backtrack, until the
  // next post (the problems of a run before, not emitted again yet, stay
  // while the engine has not passed them: app_problems.ml)
  CHAN_PROGRESS,
};

// All state of the frontend

struct vfs_entry {
  const char *path;

  bool logged;

  // Input contents (received from the editor or disk), a gap buffer;
  // data == NULL if there is no input.
  struct vfs_input
  {
    unsigned char *data;
    size_t prefix, gap, suffix, cap;
    struct xtracker tracker;
    // One past the last offset read so far (conservative: never decreases)
    size_t read_end;
    // Opened as a binary file: any change invalidates from first_use
    bool binary;
    // The edits of the text (struct text_edit), in order: version n is the
    // text after the first n (see input_translate)
    struct xbuffer edits;
  } input;

  // 1 + the step at which the engine first looked this entry up, 0 if never
  // (in the run as it is: a lookup at an earlier step, after a rollback,
  // moves it there)
  unsigned int first_use;

  // Written by latexminted (lio_system) when minted found it missing: its
  // lookup is not a stale read (converge)
  bool generated;

  // Output contents (produced by TeX)
  struct vfs_output {
    unsigned int cycle;
    struct xbuffer contents;
    // The runs of contents that are copies of other files (struct
    // shadow_run, by offset): see ttstub_input_shadow
    struct xbuffer shadow;
    // the tag of the token whose bytes were written last, its file in the
    // clock and the offset of its last byte there
    uint32_t shadow_tag;
    int32_t shadow_file;
    uint64_t shadow_byte;
    struct vfs_output *previous;
    struct xtracker tracker;
  } *output;
};

// The handles of the bridge
enum handle_kind
{
  H_FREE,
  H_INPUT,   // an entry of the VFS, read
  H_FORMAT,  // the format, read
  H_OUTPUT,  // an entry of the VFS, written
  H_CHANNEL, // an output channel
  H_FILE,    // a file on disk, written (making the format)
  H_DATA,    // bytes of the driver, read (the output of a command)
};

typedef struct
{
  enum handle_kind kind;
  // H_INPUT: read as a text file, whose reads are tracked
  bool text;
  struct vfs_entry *entry;
  struct vfs_output *output;
  // H_INPUT, H_FORMAT, H_DATA: the position; H_OUTPUT: the length written, saved
  // with the checkpoints
  size_t pos;
  enum output_channel chan;
  FILE *file;
  // H_DATA: the bytes, kept by the driver
  const char *data;
  size_t length;
  // The end of the file was read (the stdio of LuaTeX)
  bool eof;
} handle_t;

enum { MAX_HANDLES = 256 };

static handle_t handles[MAX_HANDLES];
static int handle_top;

// The state of the driver saved with a checkpoint
typedef struct {
  // Step at which the checkpoint was taken
  unsigned int cycle;

  // The history of the trail then (retcon_trail_history, less what merges
  // freed since: see snapshot_merge_one)
  size_t history;

  // The mark it was taken for (kept until the mark is taken again), or -1
  int mark;

  int vfs_commit;

  // Position of output streams
  int pdocument, pstdout, plogfile, pdiag;

  // Pages shipped out, errors seen, warnings posted (MAX_PROBLEMS)
  int pages, errors, problems;

  // The work of the run up to it, in ms (see snapshot_spacing)
  long run_work;

  // The entries of the log of the clock (see truncate_clock)
  int clock_log;

  int handle_top;
  handle_t handles[];
} snapshot_t;

enum { SNAPSHOT_MAX = 32 };

struct
{
  // The format, kept for the restarts (a backtrack to the first checkpoint)
  struct
  {
    size_t length;
    void *data;
  } format;
  char *jobname;
  time_t document_time;

  // Various buffer used for outputting information
  struct outbuf
  {
    int offset, bufpos;
    unsigned char data[1024];
  } bdocument, bstdout, blogfile, bdiag;

  // Virtual file system
  // A hashtable of vfs_entry
  struct xtable vfs;

  struct
  {
    struct vfs_entry **data;
    int len, cap;
  } entry_log;

  // Snapshots: the state of the driver at each live checkpoint of the
  // compartment, in order (checkpoint i is snapshots[i])
  snapshot_t *snapshots[SNAPSHOT_MAX + 1];
  int snapshot_count;
  // The first snapshot is not the state before the run: the history was
  // released (see memory_limit), an earlier change restarts the run
  bool rebased;

  // Steps of the compartment since the start of the run (see the trackers)
  unsigned int cycle;
  // Passes of the big_switch between two yields
  long step_limit;

  // Pages shipped out, the end of one not yet given to the host
  int pages;
  bool page_done;

  // Errors of the compartment placed in the diagnostics
  int errors;

  // Warnings posted in the diagnostics (MAX_PROBLEMS)
  int problems;

  // First step at which a read to a .aux file was attempted.  Used to guess
  // when all packages are loaded and where document contents begin.
  uint32_t aux_file_cycle;

  // A snapshot was requested (page end, aux file, cursor)
  bool want_snapshot;
  // The mark that requested it, or -1; the mark of the one being taken
  int snapshot_mark, taking_mark;
  // The time the steps took since the last snapshot (see observe)
  int work_ms;
  // The work of the run, in ms: the steps since its start (restored with a
  // snapshot); the pages in view, -1 if unknown (tex_set_view)
  long run_work;
  int view_first, view_last;

  // Earliest step that read input changed by tex_set_file (NO_CYCLE if none)
  unsigned int invalid_cycle;

  // Snapshots taken when reading a file reaches a position (see marks)
  struct read_mark
  {
    char *path;
    // MARK_CURSOR: position of the cursor
    size_t offset;
    // Snapshot when reading at or after trigger, and before limit
    size_t trigger, limit;
    struct vfs_entry *entry;
    // 1 + the step at which the snapshot was taken, 0 if not yet taken
    unsigned int taken;
  } marks[3];

  // The message of a fatal error of the run
  char *fatal;

  // Convergence passes since the last change of inputs, and in total
  int passes, total_passes;

  // Take a snapshot when reaching this step (testing)
  unsigned int snapshot_at;
} state = { .view_first = -1, .view_last = -1, .invalid_cycle = UINT_MAX, .snapshot_at = UINT_MAX, .snapshot_mark = -1,
            .taking_mark = -1, .step_limit = 1000 };

enum { NO_CYCLE = UINT_MAX };

// A database BibTeX read (see BibTeX below): edited, it runs again, at the
// end of the document. Returns the step to go back to, NO_CYCLE if none.
static unsigned int bib_input_changed(struct vfs_entry *e);

// Marks:
// - the cursor: snapshot just before reading the line preceding it, so that
//   edits on the cursor line restart from there;
// - \begin{document} in the main file: snapshot at the end of the preamble,
//   before the .aux file is read, so that LaTeX passes restart from there;
// - the place of a question (see Queries): snapshot when its line is read,
//   from which the engine goes to the place pass by pass.
enum { MARK_CURSOR, MARK_BEGIN_DOCUMENT, MARK_QUERY, MARK_COUNT };

static void mark_use(struct vfs_entry *entry)
{
  if (!entry->first_use || entry->first_use > state.cycle + 1)
    entry->first_use = state.cycle + 1;
}

static char scratch_buf[4096];

static void log_entry(struct vfs_entry *entry)
{
  if (entry->logged)
    return;

  if (state.entry_log.len == state.entry_log.cap)
  {
    int cap = state.entry_log.cap;
    state.entry_log.cap = cap = (cap == 0) ? 8 : (cap * 2);
    state.entry_log.data = realloc(state.entry_log.data, sizeof(struct vfs_entry *) * cap);
    if (state.entry_log.data == NULL)
      abort();
  }

  state.entry_log.data[state.entry_log.len++] = entry;
  entry->logged = true;
}

static int log_entry_commit(void)
{
  for (int i = state.entry_log.len - 1; i >= 0 && state.entry_log.data[i]->logged; i--)
    state.entry_log.data[i]->logged = 0;
  return state.entry_log.len;
}

static void release_output(struct vfs_output *output)
{
  xtracker_release(&output->tracker);
  free(output->contents.data);
  free(output->shadow.data);
  free(output);
}

static void log_entry_backtrack(unsigned int count, unsigned int cycle)
{
  if (state.entry_log.len == 0)
    return;

  for (unsigned int i = state.entry_log.len - 1; i >= count && i != UINT_MAX; --i)
  {
    struct vfs_entry *entry = state.entry_log.data[i];
    if (entry->logged)
      entry->logged = 0;
    xtracker_backtrack(&entry->input.tracker, cycle);

    while (entry->output)
    {
      struct vfs_output *output = entry->output;
      xtracker_backtrack(&output->tracker, cycle);
      if (output->tracker.len > 0 || output->cycle <= cycle)
        break;
      entry->output = output->previous;
      release_output(output);
    }
  }
  state.entry_log.len = count;
}

// Yield at the next pass of the compartment to take a snapshot
static void request_snapshot(void)
{
  state.want_snapshot = true;
  retcon_trail_request_yield();
}

// An edit of a text: [removed] bytes at [at] replaced by [inserted]
struct text_edit
{
  uint64_t at, removed, inserted;
};

static uint32_t input_version(struct vfs_input *in)
{
  return in->edits.len / sizeof(struct text_edit);
}

static void input_edited(struct vfs_input *in, uint64_t at, uint64_t removed, uint64_t inserted)
{
  struct text_edit e = {at, removed, inserted};
  xbuffer_ensure(&in->edits, in->edits.len + sizeof e);
  memcpy(in->edits.data + in->edits.len, &e, sizeof e);
  in->edits.len += sizeof e;
}

// The offset now of the [len] bytes at [*offset] in version [version] of
// the text: false if an edit since changed them
static bool input_translate(struct vfs_input *in, uint32_t version, uint64_t *offset, uint64_t len)
{
  const struct text_edit *e = (const void *)in->edits.data;
  for (uint32_t i = version, n = input_version(in); i < n; i++)
  {
    if (*offset + len <= e[i].at)
      continue;
    if (*offset < e[i].at + e[i].removed)
      return false;
    *offset = *offset - e[i].removed + e[i].inserted;
  }
  return true;
}

static unsigned char input_at(struct vfs_input *in, size_t i)
{
  return i < in->prefix ? in->data[i] : in->data[in->gap + i];
}

// Start of the line containing offset i, or of the lines before it
static size_t line_start(struct vfs_input *in, size_t i, int lines_before)
{
  for (; i > 0; i--)
    if (input_at(in, i - 1) == '\n' && lines_before-- == 0)
      break;
  return i;
}

static void mark_resolve(int index, struct vfs_entry *entry)
{
  struct read_mark *m = &state.marks[index];
  struct vfs_input *in = &entry->input;
  m->entry = entry;
  m->trigger = index == MARK_CURSOR ? 0 : SIZE_MAX;
  m->limit = SIZE_MAX;
  if (!in->data || entry->output)
    return;
  size_t len = in->prefix + in->suffix;
  if (index == MARK_CURSOR)
  {
    // While reading the line before the cursor line
    size_t offset = m->offset < len ? m->offset : len;
    m->trigger = line_start(in, offset, 1);
    m->limit = line_start(in, offset, 0);
    if (m->limit <= m->trigger)
      m->limit = m->trigger + 1;
  }
  else if (index == MARK_QUERY)
  {
    // While reading its line up to the place
    size_t offset = m->offset < len ? m->offset : len;
    m->trigger = line_start(in, offset, 0);
    m->limit = offset + 1;
  }
  else
  {
    static const char pattern[] = "\\begin{document}";
    size_t n = sizeof(pattern) - 1;
    for (size_t i = 0; i + n <= len; i++)
    {
      size_t k = 0;
      while (k < n && input_at(in, i + k) == (unsigned char)pattern[k])
        k++;
      if (k == n)
      {
        m->trigger = line_start(in, i, 0);
        break;
      }
    }
  }
}

static void mark_set(int index, const char *path)
{
  struct read_mark *m = &state.marks[index];
  if (!m->path || strcmp(m->path, path) != 0)
  {
    free(m->path);
    m->path = strdup(path);
    m->entry = NULL;
  }
  m->taken = 0;
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(path))->value;
  if (e)
    mark_resolve(index, e);
}

/*********************/
/* File lookups      */
/*********************/

static const char *exts_enc[]       = {".enc", "", ".enc", NULL};
static const char *exts_font_map[]  = {".map", "", ".map", NULL};
static const char *exts_tfm[]       = {".tfm", "", ".tfm", NULL};
static const char *exts_vf[]        = {".vf" , "", ".vf" , NULL};
static const char *exts_true_type[] = {".ttf", "", ".ttf", NULL};
static const char *exts_type1[]     = {".pfb", "", ".pfb", NULL};
static const char *exts_open_type[] = {".otf", "", ".otf", NULL};
static const char *exts_tex[]       = {".tex", "", ".tex", NULL};
static const char *exts_bib[]       = {".bib", "", ".bib", NULL};
static const char *exts_bst[]       = {".bst", "", ".bst", NULL};
static const char *exts_none[]      = {NULL, "", NULL};

static const char **extensions_to_try(ttbc_file_format format)
{
  switch (format)
  {
    case TTBC_FILE_FORMAT_ENC:       return exts_enc;
    case TTBC_FILE_FORMAT_FONT_MAP:  return exts_font_map;
    case TTBC_FILE_FORMAT_TFM:       return exts_tfm;
    case TTBC_FILE_FORMAT_VF:        return exts_vf;
    case TTBC_FILE_FORMAT_TRUE_TYPE: return exts_true_type;
    case TTBC_FILE_FORMAT_TYPE1:     return exts_type1;
    case TTBC_FILE_FORMAT_OPEN_TYPE: return exts_open_type;
    case TTBC_FILE_FORMAT_TEX:       return exts_tex;
    case TTBC_FILE_FORMAT_BIB:       return exts_bib;
    case TTBC_FILE_FORMAT_BST:       return exts_bst;
    default:
      return exts_none;
  }
}

#ifdef RETCON_WORKER

// File-system requests are forwarded to Module.host, installed by the worker
// (see app/worker.js): blocking (Atomics backend) or returning a Promise on
// which the wasm stack is suspended (JSPI backend). The compartment uses wasm
// exceptions for setjmp/longjmp: no JS frame is in the way.

// (addresses past 2 GB come as negative numbers: made unsigned, >>> 0)
EM_JS(int, fs_lookup, (const char *cpath, const char *cexts),
{
  cpath >>>= 0; cexts >>>= 0;
  const path = UTF8ToString(cpath);
  const exts = cexts ? UTF8ToString(cexts).split("/") : [];
  return Module.host.lookup(path, exts);
})

EM_JS(int, fs_lookup_nocase, (const char *cpath, const char *cexts, char *buf, size_t cap),
{
  cpath >>>= 0; cexts >>>= 0; buf >>>= 0; cap >>>= 0;
  const path = UTF8ToString(cpath);
  const exts = cexts ? UTF8ToString(cexts).split("/") : [];
  const name = Module.host.lookupNocase(path, exts);
  if (name === null) return 0;
  stringToUTF8(name, buf, cap);
  return 1;
})

EM_JS(size_t, fs_lookup_size, (void),
{
  return Module.host.lookupSize();
})

EM_JS(void, fs_fetch, (const char *cpath, const char *cexts, int index, void *data, size_t sz),
{
  cpath >>>= 0; cexts >>>= 0; data >>>= 0; sz >>>= 0;
  const path = UTF8ToString(cpath);
  const exts = cexts ? UTF8ToString(cexts).split("/") : [];
  return Module.host.fetch(path, exts, index, data, sz);
})

EM_JS(void, post_output, (enum output_channel channel, size_t offset,
                          const uint8_t* ptrA, size_t lenA,
                          const uint8_t* ptrB, size_t lenB),
{
  offset >>>= 0; ptrA >>>= 0; lenA >>>= 0; ptrB >>>= 0; lenB >>>= 0;
  const out = new Uint8Array(lenA + lenB);
  out.set(Module.HEAPU8.subarray(ptrA, ptrA + lenA), 0);
  out.set(Module.HEAPU8.subarray(ptrB, ptrB + lenB), lenA);
  // version: that of the texts the engine has (Session.given, worker.js)
  self.postMessage({'command': 'output', 'offset': offset, 'channel': channel, 'data': out.buffer,
                    'version': Module.session ? Module.session.given : 0}, [out.buffer]);
})

// The message of a fatal error, for the failure reported by the host
EM_JS(void, host_fatal, (const char *message),
{
  message >>>= 0;
  if (Module.session) Module.session.fatal = message ? UTF8ToString(message) : null;
})

// latexminted, answered by the host (app/minted.js; see lio_system): the
// arguments, one per line, and the data file of minted (NULL if missing).
// Returns the size of the answer, which host_minted_fetch copies.
EM_JS(size_t, host_minted, (const char *cargs, const char *data, size_t len),
{
  cargs >>>= 0; data >>>= 0; len >>>= 0;
  const args = UTF8ToString(cargs).split("\n");
  const text = data ? new TextDecoder().decode(Module.HEAPU8.subarray(data, data + len)) : null;
  return Module.host.minted(args, text);
})

EM_JS(void, host_minted_fetch, (void *data, size_t sz),
{
  data >>>= 0; sz >>>= 0;
  Module.host.mintedFetch(data, sz);
})

#else

// No latexminted outside the browser
static size_t host_minted(const char *cargs, const char *data, size_t len)
{
  (void)cargs; (void)data; (void)len;
  return 0;
}

static void host_minted_fetch(void *data, size_t sz) { (void)data; (void)sz; }

static size_t last_lookup_size = 0;

static bool try_fs_lookup(int *counter, char path[PATH_MAX], char *p, const char *cexts)
{
  struct stat st;

  if (!cexts)
    cexts = "";

  while(1)
  {
    if (stat(path, &st) == 0 && (st.st_mode & S_IFMT) == S_IFREG)
    {
      last_lookup_size = st.st_size;
      return true;
    }

    *counter += 1;

    if (!*cexts)
      return false;

    char *q = p;
    while (*cexts && *cexts != '/')
      *q++ = *cexts++;
    if (*cexts == '/')
      cexts++;
    *q = '\0';
  }
}

int fs_lookup(const char *cpath, const char *cexts)
{
  char path[PATH_MAX];
  int counter = 0;

  if (try_fs_lookup(&counter, path, stpcpy(path, cpath), cexts))
    return counter;

  if (try_fs_lookup(&counter, path, stpcpy(stpcpy(path, "../bundle/"), cpath), cexts))
      return counter;

  return -1;
}

// Native version of fs_lookup_nocase: each component of the candidate is
// matched ignoring case, in the working directory or the bundle.
static bool try_nocase(const char *root, const char *cand, char *buf, size_t cap)
{
  char dir[PATH_MAX];
  snprintf(dir, sizeof(dir), "%s", root);
  size_t len = 0; // of the name found, in buf
  buf[0] = '\0';
  while (*cand)
  {
    const char *end = strchrnul(cand, '/');
    int n = end - cand;
    DIR *d = opendir(dir);
    if (!d)
      return false;
    struct dirent *de;
    while ((de = readdir(d)) &&
           !(strncasecmp(de->d_name, cand, n) == 0 && de->d_name[n] == '\0'))
      ;
    if (de)
    {
      len += snprintf(buf + len, cap - len, "%s%s", len ? "/" : "", de->d_name);
      snprintf(dir + strlen(dir), sizeof(dir) - strlen(dir), "/%s", de->d_name);
    }
    closedir(d);
    if (!de || len >= cap)
      return false;
    cand = *end ? end + 1 : end;
  }
  struct stat st;
  return len > 0 && stat(dir, &st) == 0 && (st.st_mode & S_IFMT) == S_IFREG;
}

int fs_lookup_nocase(const char *cpath, const char *cexts, char *buf, size_t cap)
{
  static const char *roots[] = {".", "../bundle"};
  for (int r = 0; r < 2; r++)
  {
    // Candidates: the path, then the path with each extension
    if (try_nocase(roots[r], cpath, buf, cap))
      return 1;
    for (const char *e = cexts ? cexts : ""; *e;)
    {
      char cand[PATH_MAX];
      int n = strchrnul(e, '/') - e;
      snprintf(cand, sizeof(cand), "%s%.*s", cpath, n, e);
      if (try_nocase(roots[r], cand, buf, cap))
        return 1;
      e += n + (e[n] == '/');
    }
  }
  return 0;
}

size_t fs_lookup_size(void)
{
  return last_lookup_size;
}

void fs_fetch(const char *path, const char *cexts, int ext_index, void *data, size_t sz)
{
  char buf[PATH_MAX];

  if (!cexts)
    cexts = "";

  // Candidates: the path then the path with each extension, in the working
  // directory (indexes 0..count) then in the bundle
  if (ext_index > 0)
  {
    int count = 0;
    if (*cexts)
    {
      count = 1;
      for (const char *p = cexts; *p; p++)
        if (*p == '/')
          count += 1;
    }

    char *p;
    if (ext_index <= count)
      p = stpcpy(buf, path);
    else
    {
      p = stpcpy(stpcpy(buf, "../bundle/"), path);
      ext_index -= count + 1;
      if (ext_index > count)
          abort();
    }
    path = buf;
    if (ext_index > 0)
    {
      while (ext_index > 1)
      {
        ext_index -= 1;
        for (char c = *cexts++; c; c = *cexts++)
          if (c == '/')
              break;
      }
      while (*cexts && *cexts != '/')
        *p++ = *cexts++;
      *p = '\0';
    }
  }

  FILE *f = fopen(path, "rb");
  if (!f)
  {
    fprintf(stderr, "failed to read %s\n", path);
    abort();
  }

  // (READ_TRACE set: each read on stdout, for bundles/make-prefetch.py)
  static int read_trace = -1;
  if (read_trace < 0)
    read_trace = getenv("READ_TRACE") != NULL;
  while (sz > 0)
  {
    ssize_t n = fread(data, 1, sz, f);
    if (read_trace)
      printf("read %d bytes of %s\n", (int)n, path);
    if (n <= 0)
    {
      fprintf(stderr, "failed to read %s (expecting %d bytes, got %d)\n", path, (int)sz, (int)n);
      abort();
    }
    data += n;
    sz -= n;
  }

  fclose(f);
}

// Outputs of the run, assembled from offset-tagged chunks
static struct xbuffer native_output[CHAN_PROGRESS + 1];

void post_output(enum output_channel channel, size_t offset,
                 const uint8_t *ptrA, size_t lenA, const uint8_t *ptrB,
                 size_t lenB)
{
  struct xbuffer *b = &native_output[channel];
  size_t len = offset + lenA + lenB;
  if (len > b->cap)
  {
    b->cap = len > 2 * b->cap ? len : 2 * b->cap;
    b->data = realloc(b->data, b->cap);
    if (b->data == NULL)
      abort();
  }
  if (lenA) memcpy(b->data + offset, ptrA, lenA);
  if (lenB) memcpy(b->data + offset + lenA, ptrB, lenB);
  b->len = len;
  if (channel == CHAN_OUT && getenv("KMAIN_VERBOSE"))
    fprintf(stderr, "%.*s%.*s", (int)lenA, (char *)(ptrA ? ptrA : (void *)""),
            (int)lenB, (char *)(ptrB ? ptrB : (void *)""));
}

static void host_fatal(const char *message) {}

#endif

// The working directory of TeX: that of the main file, as LaTeX runs
// there ("latex/" for latex/main.tex, "" at the root of the user files).
// The files TeX names are looked up there first, then as before (from the
// root: the files of the host, the bundle), and written there.
static char tex_root[PATH_MAX];

// [path] in the working directory, its "." and ".." resolved, in buf;
// [path] itself when it is not relative to it (absolute, the caches and
// fonts of LuaTeX, the working directory at the root) or would be above the
// root of the user files
static const char *root_path(const char *path, char *buf, size_t cap)
{
  if (!tex_root[0] || path[0] == '/' || strncmp(path, "luatex-cache", 12) == 0 ||
      strstr(path, "://") != NULL)
    return path;
  // (segments: those of the root, then of the path; ".." drops the last)
  size_t len = 0;
  const char *parts[2] = {tex_root, path};
  for (int k = 0; k < 2; k++)
  {
    const char *p = parts[k];
    while (*p)
    {
      const char *end = strchr(p, '/');
      if (!end)
        end = p + strlen(p);
      size_t n = end - p;
      if (n == 0 || (n == 1 && p[0] == '.'))
        ;
      else if (n == 2 && p[0] == '.' && p[1] == '.')
      {
        if (len == 0)
          return path;
        while (len > 0 && buf[len - 1] != '/')
          len--;
        if (len > 0)
          len--;
      }
      else
      {
        if (len + (len > 0) + n + 1 > cap)
          return path;
        if (len > 0)
          buf[len++] = '/';
        memcpy(buf + len, p, n);
        len += n;
      }
      p = *end ? end + 1 : end;
    }
  }
  // (a directory: the path itself)
  if (len == 0)
    return path;
  buf[len] = '\0';
  return buf;
}

static struct vfs_entry *try_lookup(const char *prefix, const char *path, const char **exts)
{
  exts += 1;
  struct vfs_entry *entry;
  do
  {
    entry = xtable_find(&state.vfs, MK_KEY(prefix, path, *exts))->value;
    if (!entry || entry->input.data || entry->output)
      return entry;
    // (a candidate missing: looked up at this step too, for tex_set_file)
    mark_use(entry);
    exts++;
  } while (*exts);
  return entry;
}

// The entry of [path] with the extensions [exts0] (see extensions_to_try)
static struct vfs_entry *open_reader_exts(const char *path, const char **exts0)
{
  struct vfs_entry *entry;

  // In the working directory first (missing there, then from the root: a
  // file added there later invalidates the run from this lookup)
  static bool in_root = false;
  if (!in_root)
  {
    char buf[PATH_MAX];
    const char *rooted = root_path(path, buf, sizeof(buf));
    if (rooted != path)
    {
      in_root = true;
      entry = open_reader_exts(rooted, exts0);
      in_root = false;
      if (entry)
        return entry;
    }
  }

  // Files are relative to the working directory, the root of user files:
  // "./name" is "name" (so that edits of "name" invalidate it)
  while (path[0] == '.' && path[1] == '/')
  {
    path += 2;
    while (*path == '/')
      path++;
  }
#ifdef RETCON_LUATEX
  // (the fonts of the VFS, in a directory of their own for luaotfload)
  if (strncmp(path, LIO_FONTS "/", sizeof LIO_FONTS) == 0)
    path += sizeof LIO_FONTS;
#endif

  // Step 1: find in vfs cache, try all extensions and bundle
  entry = try_lookup("", path, exts0);

  if (entry && !entry->input.data && !entry->output)
    entry = try_lookup("bundle://", path, exts0);

  if (entry)
  {
    mark_use(entry);
    if (!entry->input.data && !entry->output)
      return NULL;
    return entry;
  }

  // Step 2a: lookup file system
  int index0 = fs_lookup(path, *exts0);
  int index = index0;

  // Not found: a file whose name differs only by case (from Windows) is
  // opened under its own name, so that its edits invalidate the run. The
  // requested name is not cached as missing: it is looked up again, and a
  // file with this exact name, if added, is found.
  static bool nocase_lookup = false;
  if (index0 == -1 && !nocase_lookup)
  {
    char real[PATH_MAX];
    if (fs_lookup_nocase(path, *exts0, real, sizeof(real)))
    {
      fprintf(stderr, "lookup %s: using %s (case differs)\n", path, real);
      nocase_lookup = true;
      entry = open_reader_exts(real, exts0);
      nocase_lookup = false;
      return entry;
    }
  }

  // Step 2b: populate cache until reaching the cell that matched on the VFS
  const char *prefix = "";
  const char **exts = exts0 + 1;
  struct xcell *cell;

  while (1)
  {
    const char **key = MK_KEY(prefix, path, *exts);
    cell = xtable_find(&state.vfs, key);
    if (xcell_key_is_empty(cell->key))
    {
      assert(cell->value == 0);

      cell->value = entry = calloc(1, sizeof(struct vfs_entry));
      if (entry == NULL)
        abort();

      entry->path = cell->key.key = strcats(key);

      // This can grow the table: cell is no longer valid after it
      xtable_increase_count(&state.vfs);
    }
    else
    {
      // The cell can exist already: a file set by the host before TeX
      // looked it up (tex_set_file), or a missing file
      assert(cell->value != 0);
      entry = cell->value;
    }
    mark_use(entry);

    if (index == 0)
      break;

    exts += 1;
    index -= 1;

    if (!*exts)
    {
      if (!*prefix)
      {
        exts = exts0 + 1;
        prefix = "bundle://";
      }
      else
        break;
    }
  }

  if (index != 0)
    return NULL;

  // Step 3: fetch contents, copy in successful entry
  assert(entry);

  // Contents set by the host are the latest ones
  if (entry->input.data || entry->output)
    return entry;

  size_t sz = fs_lookup_size();
  entry->input.data = malloc(sz ? sz : 1);
  if (entry->input.data == NULL)
    abort();
  entry->input.prefix = sz;
  entry->input.cap = sz;
  fs_fetch(path, *exts0, index0, entry->input.data, sz);

  return entry;
}

static struct vfs_entry *open_reader(const char *path, ttbc_file_format format)
{
  return open_reader_exts(path, extensions_to_try(format));
}

/***************/
/* Data output */
/***************/

static void outbuf_flush(struct outbuf *buf, enum output_channel chan, const void *extra, size_t extra_len)
{
  if (buf->bufpos + extra_len == 0)
    return;

  post_output(chan, buf->offset, buf->data, buf->bufpos, extra, extra_len);
  buf->offset += buf->bufpos + extra_len;
  buf->bufpos = 0;
}

// The channels of the outbufs (CHAN_UNUSED aside)
static const enum output_channel buffered[] = {CHAN_DVI, CHAN_LOG, CHAN_OUT, CHAN_DIAG};
enum { BUFFERED = sizeof(buffered) / sizeof(buffered[0]) };

static struct outbuf *channel_buffer(enum output_channel chan)
{
  switch (chan)
  {
    case CHAN_DVI: return &state.bdocument;
    case CHAN_LOG: return &state.blogfile;
    case CHAN_OUT: return &state.bstdout;
    default:       return &state.bdiag;
  }
}

static void outbuf_putc(struct outbuf *buf, enum output_channel chan, int c)
{
  if (buf->bufpos == sizeof(buf->data))
    outbuf_flush(buf, chan, NULL, 0);
  buf->data[buf->bufpos++] = c;
}

static void outbuf_write(struct outbuf *buf, enum output_channel chan, const void *data, size_t len)
{
  if (buf->bufpos + len > sizeof(buf->data))
    outbuf_flush(buf, chan, data, len);
  else
  {
    memcpy(buf->data + buf->bufpos, data, len);
    buf->bufpos += len;
  }
}

static void flush_output(void)
{
  for (int i = 0; i < BUFFERED; i++)
    outbuf_flush(channel_buffer(buffered[i]), buffered[i], NULL, 0);
}

/*************************************/
/* The bridge: the I/O of the engine */
/*************************************/

static char last_open[PATH_MAX + 1];

static handle_t *new_handle(enum handle_kind kind)
{
  for (int i = 0; i < MAX_HANDLES; i++)
    if (handles[i].kind == H_FREE)
    {
      handles[i] = (handle_t){.kind = kind};
      if (i >= handle_top)
        handle_top = i + 1;
      return &handles[i];
    }
  fprintf(stderr, "[compartment] all handles are in use\n");
  return NULL;
}

static size_t entry_length(struct vfs_entry *e)
{
  return e->output ? e->output->contents.len : e->input.prefix + e->input.suffix;
}

// The bytes [from, from + n) of the contents of [e]
static void entry_copy(struct vfs_entry *e, size_t from, void *data, size_t n)
{
  if (e->output)
    memcpy(data, e->output->contents.data + from, n);
  else
  {
    struct vfs_input *in = &e->input;
    size_t a = from < in->prefix ? in->prefix - from : 0;
    if (a > n)
      a = n;
    memcpy(data, in->data + from, a);
    memcpy((char *)data + a, in->data + in->gap + from + a, n - a);
  }
}

// The work after which reading the project takes a snapshot, in ms
// (SNAPSHOT_WORK_MS, 0: never)
static int snapshot_work_ms(void)
{
  static int ms = -1;
  if (ms < 0)
  {
    const char *v = getenv("SNAPSHOT_WORK_MS");
    ms = v ? atoi(v) : 150;
    if (ms == 0)
      ms = INT_MAX;
  }
  return ms;
}

// The work between two snapshots, in ms: SNAPSHOT_WORK_MS, more in a long
// run. The snapshots kept (SNAPSHOT_MAX) spread over the run as it grows
// (snapshot_merge_one): those taken closer are merged away, and each merge
// rewrites the trail after it (the Stacks project, 7600 pages: a snapshot a
// page, 40% of the time). Where the user works, they stay close: the pages
// in view (snapshot_at_page) and the line before the cursor (MARK_CURSOR).
static int snapshot_spacing(void)
{
  long spread = state.run_work / SNAPSHOT_MAX;
  int floor = snapshot_work_ms();
  return spread > floor ? (spread < INT_MAX ? (int)spread : INT_MAX) : floor;
}

// A snapshot at the start of page [page] (from 0): in view or near it,
// always (an edit there restarts from its page); elsewhere, spaced
static bool snapshot_at_page(int page)
{
  if (state.view_first >= 0 && page >= state.view_first - 1 && page <= state.view_last + 2)
    return true;
  return state.work_ms >= snapshot_spacing();
}

// The engine reads the text of [h] from its position: the read is tracked
// for the invalidation, and the marks are checked
static void observe(handle_t *h, size_t n)
{
  struct vfs_entry *e = h->entry;
  size_t pos = h->pos;
  log_entry(e);
  if (e->output)
  {
    xtracker_entry(&e->output->tracker, state.cycle, pos);
    return;
  }
  xtracker_entry(&e->input.tracker, state.cycle, pos);
  if (e->input.read_end < pos + n)
    e->input.read_end = pos + n;
  for (int i = 0; i < MARK_COUNT; i++)
  {
    struct read_mark *m = &state.marks[i];
    if (e == m->entry && !m->taken && pos + n > m->trigger && pos < m->limit)
    {
      m->taken = state.cycle + 1;
      state.snapshot_mark = i;
      request_snapshot();
    }
  }
  // A snapshot when a file of the project is read after a long stretch of
  // work (the packages of a preamble, a long page): an edit of the text
  // after it restarts from there. Edits are only in the files of the
  // project, not in those of the bundle, nor in those TeX writes.
  if (h->text && strncmp(e->path, "bundle://", 9) != 0 &&
      state.work_ms >= snapshot_spacing() && !state.want_snapshot)
    request_snapshot();
}

// A file of the VFS opened for reading, whose reads are tracked if [text]
static handle_t *input_open(const char *path, ttbc_file_format format, bool text)
{
  if (text && !state.aux_file_cycle && str_endswith(path, ".aux"))
  {
    fprintf(stderr, "Opening auxiliary file, good time for snapshot\n");
    state.aux_file_cycle = state.cycle;
    request_snapshot();
  }

  struct vfs_entry *entry = open_reader(path, format);
  if (!entry || (!entry->input.data && !entry->output))
    return NULL;

  if (!text)
    entry->input.binary = true;
  else
    for (int i = 0; i < MARK_COUNT; i++)
      if (state.marks[i].path && !state.marks[i].entry &&
          strcmp(entry->path, state.marks[i].path) == 0)
        mark_resolve(i, entry);

  handle_t *h = new_handle(H_INPUT);
  if (!h)
    return NULL;
  h->entry = entry;
  h->text = text;
  snprintf(last_open, sizeof last_open, "%s", entry->path);
  return h;
}

ttbc_input_handle_t *ttstub_input_open(const char *path, ttbc_file_format format, int is_gz)
{
  if (is_gz)
    return NULL;

  if (format == TTBC_FILE_FORMAT_FORMAT)
  {
    if (!state.format.data)
      return NULL;
    return (void *)new_handle(H_FORMAT);
  }

  bool text = format == TTBC_FILE_FORMAT_TEX || format == TTBC_FILE_FORMAT_TECTONIC_PRIMARY;
  return (void *)input_open(path, format, text);
}

ttbc_input_handle_t *ttstub_input_open_primary(void)
{
  return ttstub_input_open(state.jobname, TTBC_FILE_FORMAT_TEX, 0);
}

static size_t handle_length(handle_t *h)
{
  if (h->kind == H_FORMAT)
    return state.format.length;
  if (h->kind == H_DATA)
    return h->length;
  return entry_length(h->entry);
}

int ttstub_input_close(ttbc_input_handle_t *handle)
{
  handle_t *h = (void *)handle;
  if (h)
    h->kind = H_FREE;
  return 0;
}

int ttstub_input_getc(ttbc_input_handle_t *handle)
{
  handle_t *h = (void *)handle;
  if (h->pos >= handle_length(h))
    return EOF;
  if (h->kind == H_FORMAT)
    return ((unsigned char *)state.format.data)[h->pos++];
  if (h->kind == H_DATA)
    return ((unsigned char *)h->data)[h->pos++];
  if (h->text)
    observe(h, 1);
  unsigned char c;
  entry_copy(h->entry, h->pos++, &c, 1);
  return c;
}

int ttstub_input_ungetc(ttbc_input_handle_t *handle, int ch)
{
  handle_t *h = (void *)handle;
  if (h->pos == 0)
    return EOF;
  h->pos -= 1;
  return ch;
}

ssize_t ttstub_input_read(ttbc_input_handle_t *handle, char *data, size_t len)
{
  handle_t *h = (void *)handle;
  size_t size = handle_length(h);
  size_t n = h->pos < size ? size - h->pos : 0;
  if (n > len)
    n = len;
  if (h->kind == H_FORMAT)
    memcpy(data, (char *)state.format.data + h->pos, n);
  else if (h->kind == H_DATA)
    memcpy(data, h->data + h->pos, n);
  else
  {
    if (h->text && n > 0)
      observe(h, n);
    entry_copy(h->entry, h->pos, data, n);
  }
  h->pos += n;
  return n;
}

size_t ttstub_input_seek(ttbc_input_handle_t *handle, ssize_t offset, int whence)
{
  handle_t *h = (void *)handle;
  size_t size = handle_length(h);
  if (whence == SEEK_CUR)
    offset += h->pos;
  else if (whence == SEEK_END)
    offset += size;
  if (offset < 0)
    offset = 0;
  else if ((size_t)offset > size)
    offset = size;
  h->pos = offset;
  return offset;
}

size_t ttstub_input_get_size(ttbc_input_handle_t *handle)
{
  return handle_length((void *)handle);
}

// The modification time of a file: fixed, that of the bundle for its files,
// else that of the document (\filemoddate; hyperxmp takes the date of the
// day from that of the log, see getfilemoddate), as lio_mtime for LuaTeX
enum { BUNDLE_TIME = 1704067200 };
time_t ttstub_input_get_mtime(ttbc_input_handle_t *handle)
{
  handle_t *h = (void *)handle;
  return h && h->entry && strncmp(h->entry->path, "bundle://", 9) == 0 ? BUNDLE_TIME : state.document_time;
}

ssize_t ttstub_get_last_input_abspath(char *buffer, size_t len)
{
  size_t llen = strlen(last_open);
  memmove(buffer, last_open, llen > len ? len : llen);
  if (llen < len)
    buffer[llen] = '\0';
  return llen;
}

// A file written by TeX: a new version of its entry
static handle_t *open_output(const char *path)
{
  char buf[PATH_MAX];
  path = root_path(path, buf, sizeof(buf));
  struct xcell *cell = xtable_find(&state.vfs, MK_KEY(path));
  if (xcell_key_get(cell->key) == NULL)
    cell->key.key = strdup(path);

  struct vfs_entry *e = cell->value;
  if (e == NULL)
  {
    cell->value = e = calloc(1, sizeof(struct vfs_entry));
    if (e == NULL)
      abort();
    e->path = cell->key.key;
    xtable_increase_count(&state.vfs);
  }

  struct vfs_output *o = calloc(1, sizeof(struct vfs_output));
  if (o == NULL)
    abort();
  o->cycle = state.cycle;
  o->previous = e->output;
  e->output = o;
  // Logged so that a rollback before this step drops this version
  log_entry(e);

  handle_t *h = new_handle(H_OUTPUT);
  if (h)
  {
    h->entry = e;
    h->output = o;
  }
  return h;
}

static handle_t *channel_handle(enum output_channel chan)
{
  handle_t *h = new_handle(H_CHANNEL);
  if (h)
    h->chan = chan;
  return h;
}

static int clock_entry(uint32_t tag);
static struct vfs_entry *clock_source(int serial);
static void byte_place(struct vfs_entry *e, size_t b, int *line, int *column);

// The shadows of the files written: the runs of their bytes that are
// copies of the text of other files, from the places in the clock of the
// tokens a \write prints (input_clock_print_tag, as each byte is written),
// for the bytes that are those of the place. Read back (a beamer frame
// written to .vrb, the titles of a .toc), the clock maps them to the files
// they were copied from (ttstub_input_shadow, input_clock_line). Only the
// files of the project are copied from: the text of the distribution has
// nothing to show. A file read in a later pass (an .aux) has its serial of
// that pass.
//
// The text copied may be edited since (the edit log, input_translate): a
// run is read back at its offset now, or not if the edit changed its text.
// An edit does not invalidate those reads: the table of contents read before
// the sections stays, and the host moves its places with the edits (each
// entry of the clock is posted with the version of the texts it was read
// in, tex_set_version).
struct shadow_run
{
  uint64_t at;      // offset in the file written
  uint32_t len;
  int32_t file;     // serial of the file copied in the clock, when written
  struct vfs_entry *source;
  uint64_t offset;  // offset there, in its version of then
  uint32_t version;
  // not a copy: placed there all the same (minted's \PYGZob{} at {, see
  // shadow_compose)
  bool loose;
};

// The serial of [e] in the clock now: [serial] if it is still that file,
// else the last opening of it; -1 if not open yet
static int32_t clock_serial(struct vfs_entry *e, int32_t serial)
{
  if (serial >= 0 && serial < input_clock_file_count && clock_source(serial) == e)
    return serial;
  for (int32_t i = input_clock_file_count - 1; i >= 0; i--)
    if (clock_source(i) == e)
      return i;
  return -1;
}

// The length of the text of [e]
static size_t source_length(struct vfs_entry *e) { return e->input.prefix + e->input.suffix; }

// A byte [c] of a \write ending [o], printed for the token of [tag]
static void shadow_byte(struct vfs_output *o, uint32_t tag, unsigned char c)
{
  uint64_t at = o->contents.len - 1, b;
  if (tag == o->shadow_tag)
    b = ++o->shadow_byte; // the next byte of the token (a control sequence, UTF-8)
  else
  {
    int k = clock_entry(tag);
    o->shadow_tag = tag;
    o->shadow_file = k < 0 ? -1 : input_clock_log[k].file;
    b = o->shadow_byte = k < 0 ? 0 : input_clock_log[k].offset + (tag - input_clock_log[k].clock);
  }
  struct vfs_entry *src = o->shadow_file >= 0 ? clock_source(o->shadow_file) : NULL;
  if (!src || strncmp(src->path, "bundle://", 9) == 0 || b >= source_length(src) ||
      input_at(&src->input, b) != c)
    return;
  struct shadow_run *runs = (void *)o->shadow.data;
  size_t n = o->shadow.len / sizeof *runs;
  struct shadow_run *r = n ? &runs[n - 1] : NULL;
  uint32_t version = input_version(&src->input);
  if (r && r->at + r->len == at && r->file == o->shadow_file && r->offset + r->len == b &&
      r->version == version && !r->loose)
  {
    r->len++;
    return;
  }
  xbuffer_ensure(&o->shadow, o->shadow.len + sizeof *runs);
  r = (void *)(o->shadow.data + o->shadow.len);
  *r = (struct shadow_run){at, 1, o->shadow_file, src, b, version};
  o->shadow.len += sizeof *runs;
}

// After a backtrack: the runs of the bytes left
static void shadow_truncate(struct vfs_output *o)
{
  struct shadow_run *runs = (void *)o->shadow.data;
  size_t n = o->shadow.len / sizeof *runs, len = o->contents.len;
  while (n > 0 && runs[n - 1].at >= len)
    n--;
  if (n > 0 && runs[n - 1].at + runs[n - 1].len > len)
    runs[n - 1].len = len - runs[n - 1].at;
  o->shadow.len = n * sizeof *runs;
  o->shadow_tag = 0;
}

// The runs of [bytes] from [offset] of the file read by [handle] that are
// copies: quadruples (offset in them, length, serial, offset there), ended
// by a length 0, or NULL. The bytes are checked against the files copied
// as they are now: those that are not the same any more are not given.
static struct xbuffer shadow_answer;
const uint64_t *ttstub_input_shadow(ttbc_input_handle_t *handle, uint64_t offset, uint64_t bytes)
{
  handle_t *h = (void *)handle;
  struct vfs_output *o = h && h->kind == H_INPUT && h->entry ? h->entry->output : NULL;
  if (!o || !o->shadow.len)
    return NULL;
  struct shadow_run *runs = (void *)o->shadow.data;
  size_t n = o->shadow.len / sizeof *runs, lo = 0, hi = n;
  while (lo < hi)
  {
    size_t mid = (lo + hi) / 2;
    if (runs[mid].at + runs[mid].len <= offset)
      lo = mid + 1;
    else
      hi = mid;
  }
  shadow_answer.len = 0;
  uint64_t end = offset + bytes;
  for (size_t i = lo; i < n && runs[i].at < end; i++)
  {
    struct shadow_run *r = &runs[i];
    struct vfs_entry *src = r->source;
    int32_t serial = clock_serial(src, r->file);
    if (serial < 0)
      continue;
    uint64_t from = r->at > offset ? r->at : offset, to = r->at + r->len < end ? r->at + r->len : end;
    // (where the bytes are now, if not edited since)
    uint64_t base = r->offset + (from - r->at);
    if (!input_translate(&src->input, r->version, &base, to - from))
      continue;
    if (r->loose)
    {
      if (base + (to - from) <= source_length(src))
      {
        uint64_t q[4] = {from - offset, to - from, (uint64_t)serial, base};
        xbuffer_ensure(&shadow_answer, shadow_answer.len + sizeof q);
        memcpy(shadow_answer.data + shadow_answer.len, q, sizeof q);
        shadow_answer.len += sizeof q;
      }
      continue;
    }
    // (the bytes that are still those of the file copied)
    for (uint64_t a = from; a < to;)
    {
      uint64_t z = a;
      while (z < to && z < o->contents.len && base + (z - from) < source_length(src) &&
             input_at(&src->input, base + (z - from)) == (unsigned char)o->contents.data[z])
        z++;
      if (z > a)
      {
        uint64_t q[4] = {a - offset, z - a, (uint64_t)serial, base + (a - from)};
        xbuffer_ensure(&shadow_answer, shadow_answer.len + sizeof q);
        memcpy(shadow_answer.data + shadow_answer.len, q, sizeof q);
        shadow_answer.len += sizeof q;
      }
      a = z > a ? z : a + 1;
    }
  }
  if (!shadow_answer.len)
    return NULL;
  uint64_t zero[4] = {0, 0, 0, 0};
  xbuffer_ensure(&shadow_answer, shadow_answer.len + sizeof zero);
  memcpy(shadow_answer.data + shadow_answer.len, zero, sizeof zero);
  return (const uint64_t *)shadow_answer.data;
}

// The run of the shadow of [o] with byte [at], or NULL
static struct shadow_run *shadow_find(struct vfs_output *o, uint64_t at)
{
  struct shadow_run *runs = (void *)o->shadow.data;
  size_t lo = 0, hi = o->shadow.len / sizeof *runs;
  while (lo < hi)
  {
    size_t mid = (lo + hi) / 2;
    if (runs[mid].at + runs[mid].len <= at)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo < o->shadow.len / sizeof *runs && runs[lo].at <= at ? &runs[lo] : NULL;
}

// [len] bytes from [at] of [o] placed at [offset] of the file copied of [r]
static void shadow_append(struct vfs_output *o, uint64_t at, uint32_t len, const struct shadow_run *r,
                          uint64_t offset, bool loose)
{
  struct shadow_run *runs = (void *)o->shadow.data;
  size_t n = o->shadow.len / sizeof *runs;
  struct shadow_run *last = n ? &runs[n - 1] : NULL;
  if (last && last->at + last->len > at)
    return;
  if (last && !loose && !last->loose && last->at + last->len == at && last->source == r->source &&
      last->file == r->file && last->version == r->version && last->offset + last->len == offset)
  {
    last->len += len;
    return;
  }
  xbuffer_ensure(&o->shadow, o->shadow.len + sizeof *runs);
  last = (void *)(o->shadow.data + o->shadow.len);
  *last = (struct shadow_run){at, len, r->file, r->source, offset, r->version, loose};
  o->shadow.len += sizeof *runs;
}

static uint32_t le32(const unsigned char *p)
{
  return p[0] | p[1] << 8 | p[2] << 16 | (uint32_t)p[3] << 24;
}

// The shadow of a highlight of minted [o] (latexminted), from its places
// (app/minted.js, places): its bytes at those of the code, the code at the
// bytes of the data file, whose shadow has them in the files of the project
// (minted wrote the code there by \write). An escape of the data file (\"
// for ") is placed between its neighbours, when they are copies of the same
// file at the same distance as in the code.
struct code_place
{
  bool known;
  struct shadow_run run; // (file, source, version)
  uint64_t offset;
};

static void shadow_compose(struct vfs_output *o, struct vfs_output *data, const unsigned char *p, size_t len)
{
  if (!o || !data || !data->shadow.len || len < 8)
    return;
  uint32_t ncode = le32(p);
  if (ncode > (len - 8) / 12)
    return;
  const unsigned char *code = p + 4, *text = code + 12 * (size_t)ncode + 4;
  uint32_t ntext = le32(text - 4);
  if (ntext > (size_t)(p + len - text) / 16)
    return;
  size_t n = 0;
  for (uint32_t i = 0; i < ncode; i++)
  {
    size_t end = (size_t)le32(code + 12 * i) + le32(code + 12 * i + 4);
    if (end > n)
      n = end;
  }
  if (n == 0 || n > (1 << 26))
    return;
  struct code_place *pl = calloc(n, sizeof *pl);
  if (!pl)
    abort();
  for (uint32_t i = 0; i < ncode; i++)
  {
    uint32_t c = le32(code + 12 * i), l = le32(code + 12 * i + 4), d = le32(code + 12 * i + 8);
    for (uint32_t k = 0; k < l; k++)
    {
      struct shadow_run *r = shadow_find(data, (uint64_t)d + k);
      if (r && !r->loose)
        pl[c + k] = (struct code_place){true, *r, r->offset + (d + k - r->at)};
    }
  }
  // (the escapes, between two places of the same file)
  size_t prev = SIZE_MAX;
  for (size_t i = 0; i < n; i++)
  {
    if (!pl[i].known)
      continue;
    struct code_place *a = prev != SIZE_MAX ? &pl[prev] : NULL;
    if (a && i > prev + 1 && a->run.source == pl[i].run.source && a->run.file == pl[i].run.file &&
        a->run.version == pl[i].run.version && pl[i].offset > a->offset && pl[i].offset - a->offset == i - prev)
      for (size_t j = prev + 1; j < i; j++)
        pl[j] = (struct code_place){true, a->run, a->offset + (j - prev)};
    prev = i;
  }
  for (uint32_t i = 0; i < ntext; i++)
  {
    const unsigned char *t = text + 16 * i;
    uint32_t at = le32(t), l = le32(t + 4), c = le32(t + 8);
    bool exact = le32(t + 12) != 0;
    if (!exact)
    {
      if (c < n && pl[c].known)
        shadow_append(o, at, 1, &pl[c].run, pl[c].offset, true);
      continue;
    }
    for (uint32_t k = 0; k < l && c + k < n; k++)
      if (pl[c + k].known && at + k < o->contents.len)
        shadow_append(o, at + k, 1, &pl[c + k].run, pl[c + k].offset, false);
  }
  free(pl);
}

ttbc_output_handle_t *ttstub_output_open(char const *path, int is_gz)
{
  if (is_gz)
    return NULL;
  const char *ext = strrchr(path, '.');
  ext = ext ? ext + 1 : "";
  if (strcmp(ext, "xdv") == 0 || strcmp(ext, "dvi") == 0)
    return (void *)channel_handle(CHAN_DVI);
  if (strcmp(ext, "log") == 0)
    return (void *)channel_handle(CHAN_LOG);
  return (void *)open_output(path);
}

ttbc_output_handle_t *ttstub_output_open_format(char const *path, int is_gz)
{
#ifdef FORMAT_GENERATION
  printf("Opening %s for format output.\n", path);
  FILE *f = is_gz ? NULL : fopen(path, "wb");
  if (!f)
    return NULL;
  handle_t *h = new_handle(H_FILE);
  if (h)
    h->file = f;
  return (void *)h;
#else
  return NULL;
#endif
}

ttbc_output_handle_t *ttstub_output_open_stdout(void)
{
  return (void *)channel_handle(CHAN_OUT);
}

size_t ttstub_output_write(ttbc_output_handle_t *handle, const char *data, size_t len)
{
  handle_t *h = (void *)handle;
  switch (h->kind)
  {
    case H_CHANNEL:
      outbuf_write(channel_buffer(h->chan), h->chan, data, len);
      return len;
    case H_FILE:
      return fwrite(data, 1, len, h->file);
    case H_OUTPUT:
    {
      struct xbuffer *b = &h->output->contents;
      xbuffer_ensure(b, b->len + len);
      memcpy(b->data + b->len, data, len);
      b->len += len;
      // (a byte of a \write: the place of the token printed)
      if (len == 1 && input_clock_print_tag)
        shadow_byte(h->output, input_clock_print_tag, (unsigned char)data[0]);
      else
        h->output->shadow_tag = 0;
      return len;
    }
    default:
      return 0;
  }
}

int ttstub_output_putc(ttbc_output_handle_t *handle, int c)
{
  char ch = c;
  ttstub_output_write(handle, &ch, 1);
  return c;
}

// The XDV is flushed at the end of each page (dvi_eop): the compartment yields
// at its next pass, where the outputs of the page (the log follows the
// XDV) are complete
int ttstub_output_flush(ttbc_output_handle_t *handle)
{
  handle_t *h = (void *)handle;
  if (h->kind == H_FILE)
    fflush(h->file);
  else if (h->kind == H_CHANNEL && h->chan == CHAN_DVI)
  {
    state.pages += 1;
    state.page_done = true;
    if (snapshot_at_page(state.pages))
      request_snapshot();
  }
  return 0;
}

int ttstub_output_close(ttbc_output_handle_t *handle)
{
  handle_t *h = (void *)handle;
  if (!h)
    return 0;
  if (h->kind == H_FILE)
    fclose(h->file);
  else if (h->kind == H_CHANNEL)
    outbuf_flush(channel_buffer(h->chan), h->chan, NULL, 0);
  h->kind = H_FREE;
  return 0;
}

PRINTF_FUNC(2, 3)
int ttstub_fprintf(ttbc_output_handle_t *handle, const char *format, ...)
{
  va_list ap;
  va_start(ap, format);
  int len = vsnprintf(scratch_buf, sizeof scratch_buf, format, ap);
  va_end(ap);
  if (len >= (int)sizeof scratch_buf)
    len = sizeof scratch_buf - 1;
  return ttstub_output_write(handle, scratch_buf, len);
}

// latexminted, the Python executable of minted 3, answered by the host
// (app/minted.js): minted writes its request in _MD5.data.minted and inputs
// the files latexminted writes, which are written here as outputs of TeX,
// with the places of the code they show (shadow_compose). The shell escape
// gives the command, its arguments quoted by kpathsea for LuaTeX (restricted:
// lio_system): latexminted 'COMMAND' '--timestamp' 'TIME' 'MD5'. Returns
// the status, as system().
static int latexminted(const char *cmd)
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
  struct vfs_output *request = NULL;
  char *data = NULL;
  size_t len = 0;
  handle_t *f = input_open(name, (ttbc_file_format)-1, true);
  if (f)
  {
    request = f->entry->output;
    size_t cap = 4096;
    data = malloc(cap);
    for (ssize_t n; data && (n = ttstub_input_read((void *)f, data + len, cap - len)) > 0;)
    {
      len += n;
      if (len == cap)
        data = realloc(data, cap *= 2);
    }
    ttstub_input_close((void *)f);
    if (!data)
      abort();
  }

  // The answer: the status, the number of files, and for each its name, its
  // contents and its places (lengths in 4 bytes, little-endian)
  size_t sz = host_minted(args, data, len);
  free(data);
  if (sz < 8)
    return 127 << 8;
  unsigned char *answer = malloc(sz);
  if (!answer)
    abort();
  host_minted_fetch(answer, sz);
  int status = (int)le32(answer);
  uint32_t count = le32(answer + 4);
  size_t at = 8;
  for (uint32_t i = 0; i < count && at + 4 <= sz; i++)
  {
    uint32_t nlen = le32(answer + at);
    if (at + 4 + nlen + 4 > sz || nlen >= sizeof name)
      break;
    memcpy(name, answer + at + 4, nlen);
    name[nlen] = 0;
    at += 4 + nlen;
    uint32_t clen = le32(answer + at);
    at += 4;
    if (at + clen + 4 > sz)
      break;
    const unsigned char *contents = answer + at;
    at += clen;
    uint32_t plen = le32(answer + at);
    at += 4;
    if (at + plen > sz)
      break;
    handle_t *o = open_output(name);
    if (o)
    {
      ttstub_output_write((void *)o, (const char *)contents, clen);
      shadow_compose(o->output, request, answer + at, plen);
      ttstub_output_close((void *)o);
      // minted looked it up, missing, just before asking for it: not a
      // stale read for converge, which would run another pass for it
      char buf[PATH_MAX];
      struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(root_path(name, buf, sizeof(buf))))->value;
      if (e)
        e->generated = true;
    }
    at += plen;
  }
  free(answer);
  return status << 8;
}

// \write18 of XeTeX (shell_escape_enabled): latexminted only
int ttstub_shell_escape(const unsigned short *cmd, size_t len)
{
  char line[2048];
  size_t n = 0;
  for (size_t i = 0; i < len && n + 4 < sizeof line; i++)
  {
    unsigned c = cmd[i];
    if (c < 0x80)
      line[n++] = c;
    else if (c < 0x800)
      line[n++] = 0xC0 | c >> 6, line[n++] = 0x80 | (c & 0x3F);
    else
      line[n++] = 0xE0 | c >> 12, line[n++] = 0x80 | (c >> 6 & 0x3F), line[n++] = 0x80 | (c & 0x3F);
  }
  line[n] = 0;
  if (strncmp(line, "latexminted ", strlen("latexminted ")) == 0)
    return latexminted(line) >> 8;
  return 127;
}

int ttstub_pic_get_cached_bounds(const char *name, int type, int page, float bounds[4])
{
  return 0;
}

void ttstub_pic_set_cached_bounds(const char *name, int type, int page, const float bounds[4])
{
}

#ifdef RETCON_LUATEX
// The modification time of the files of the bundle, and of the caches of
// luaotfload given as its files (app/worker.js): fixed, as luaotfload makes
// again the cache of a font whose time is not the one in the cache. The
// caches deployed are made with it (DOCUMENT_TIME of the native driver,
// deploy/luatex-format.sh). Those of the project have the document's.
// (BUNDLE_TIME: see ttstub_input_get_mtime)
#include "lio.c"
#endif

/*******************************/
/* Reporting errors & warnings */
/*******************************/

static enum { DIAG_NONE, DIAG_WARN, DIAG_ERROR } diag_kind;
static char diag_buf[1024];
static size_t diag_len;

// Rolling back abandons a diagnostic being captured: its output is gone
static void diag_reset(void)
{
  diag_kind = DIAG_NONE;
  diag_len = 0;
}

void ttbc_diag_append(ttbc_diagnostic_t *diag, const char *text)
{
  if (diag_kind == DIAG_NONE)
    return;
  while (diag_len < sizeof(diag_buf) && *text)
    diag_buf[diag_len++] = *text++;
}

static void post_pending_error(void);

ttbc_diagnostic_t *ttbc_diag_begin_warning(void)
{
  post_pending_error();
  diag_kind = DIAG_WARN;
  diag_len = 0;
  return (void *)diag_buf;
}

ttbc_diagnostic_t *ttbc_diag_begin_error(void)
{
  post_pending_error();
  diag_kind = DIAG_ERROR;
  diag_len = 0;
  return (void *)diag_buf;
}

// The text file of the VFS named [name] by the clock
static struct vfs_entry *clock_entry_file(int serial)
{
  if (serial < 0 || serial >= input_clock_file_count)
    return NULL;
  const char *name = input_clock_files[serial];
  while (name[0] == '.' && name[1] == '/')
    name += 2;
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(name))->value;
  if (!e || !e->input.data)
    e = xtable_find(&state.vfs, MK_KEY(name, ".tex"))->value;
  return e && e->input.data ? e : NULL;
}

// The entry of the log of the clock for [tag]
static int clock_entry(uint32_t tag)
{
  int lo = 0, hi = input_clock_log_len;
  while (lo < hi)
  {
    int mid = (lo + hi) / 2;
    if (input_clock_log[mid].clock <= tag)
      lo = mid + 1;
    else
      hi = mid;
  }
  return lo - 1;
}

static void byte_place(struct vfs_entry *e, size_t b, int *line, int *column);

// The file and line of [tag], in a file of the user, and its column (in
// bytes, from 1) when column is not NULL
static struct vfs_entry *tag_line(uint32_t tag, int *line, int *column)
{
  input_clock_entry *ce = NULL;
  struct vfs_entry *e = NULL;
  // In a file of the distribution: where the file of the user read it (a
  // file pushed records the place of its parent)
  for (int depth = 0; depth < 64 && tag != 0; depth++)
  {
    int i = clock_entry(tag);
    if (i < 0)
      return NULL;
    ce = &input_clock_log[i];
    e = clock_entry_file(ce->file);
    if (e && strncmp(e->path, "bundle://", 9) != 0)
      break;
    e = NULL;
    if (ce->parent >= tag)
      return NULL;
    tag = ce->parent;
  }
  if (!e)
    return NULL;
  byte_place(e, ce->offset + (tag - ce->clock), line, column);
  return e;
}

// The line (from 1) of the byte b of [e], and its column (in bytes, from
// 1) when column is not NULL
static void byte_place(struct vfs_entry *e, size_t b, int *line, int *column)
{
  size_t len = e->input.prefix + e->input.suffix;
  if (b > len)
    b = len;
  *line = 1;
  size_t start = 0;
  for (size_t k = 0; k < b; k++)
    if (input_at(&e->input, k) == '\n')
    {
      *line += 1;
      start = k + 1;
    }
  if (column)
  {
    // (b is the last character read: on a control sequence, its backslash)
    size_t c = b;
    unsigned char at = c < len ? input_at(&e->input, c) : 0;
    if (isalpha(at) || at == '@' || at >= 0x80)
    {
      while (c > start)
      {
        unsigned char ch = input_at(&e->input, c - 1);
        if (!(isalpha(ch) || ch == '@' || ch >= 0x80))
          break;
        c--;
      }
      if (c > start && input_at(&e->input, c - 1) == '\\')
        b = c - 1;
    }
    else if (at && at != '\\' && b > start && input_at(&e->input, b - 1) == '\\')
      b = b - 1; // a control symbol
    *column = (int)(b - start) + 1;
  }
}

/* Queries of the editor (tex_query, see worker.js): the control sequences
   and environments defined at a place of the document, and the places of
   their definitions. Read from the compartment between its calls, as
   TeXpresso's engine_retcon.c does; the editor sends the text it has
   (the line, a prefix), the engine's copy of the file may lag behind. */

// The file of the clock [serial]: a file of the user, else of the bundle
static struct vfs_entry *clock_source(int serial)
{
  struct vfs_entry *e = clock_entry_file(serial);
  if (e)
    return e;
  if (serial < 0 || serial >= input_clock_file_count)
    return NULL;
  const char *name = input_clock_files[serial];
  while (name[0] == '.' && name[1] == '/')
    name += 2;
  e = xtable_find(&state.vfs, MK_KEY("bundle://", name))->value;
  if (!e || !e->input.data)
    e = xtable_find(&state.vfs, MK_KEY("bundle://", name, ".tex"))->value;
  return e && e->input.data ? e : NULL;
}

// The line (from 1) and column of [tag], read by the entry [i] of the
// log of the clock from [e]
static void tag_line_column(struct vfs_entry *e, int i, uint32_t tag, int *line, int *column)
{
  input_clock_entry *ce = &input_clock_log[i];
  struct vfs_input *in = &e->input;
  size_t len = in->prefix + in->suffix, b = ce->offset + (tag - ce->clock);
  if (b > len)
    b = len;
  size_t start = b;
  while (start > 0 && input_at(in, start - 1) != '\n' && input_at(in, start - 1) != '\r')
    start--;
  *column = (int)(b - start);
  *line = 1;
  for (size_t k = 0; k < start; k++)
    if (input_at(in, k) == '\n')
      *line += 1;
}

// The place of the definition [place] (a tag): its file and line; NULL if
// not known
static struct vfs_entry *definition_place(uint32_t place, int *line, int *column)
{
  int i = place ? clock_entry(place) : -1;
  struct vfs_entry *e = i >= 0 ? clock_source(input_clock_log[i].file) : NULL;
  if (e)
    tag_line_column(e, i, place, line, column);
  return e;
}

// The clock at line, column of [path], where the meanings and catcodes are
// those of then (UINT32_MAX: a place the engine has not read, the current
// state)
static uint32_t place_clock(const char *path, int line, int column)
{
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(path))->value;
  if (!e || !e->input.data)
    return UINT32_MAX;
  struct vfs_input *in = &e->input;
  size_t len = in->prefix + in->suffix, start = 0;
  for (int l = 1; l < line && start < len; start++)
    if (input_at(in, start) == '\n')
      l++;
  // the last stretch of the log reading the line
  for (int i = input_clock_log_len - 1; i >= 0; i--)
  {
    input_clock_entry *ce = &input_clock_log[i];
    if (ce->file < 0 || ce->offset > start || clock_entry_file(ce->file) != e)
      continue;
    uint32_t end = i + 1 < input_clock_log_len ? input_clock_log[i + 1].clock : input_clock;
    if (start - ce->offset >= end - ce->clock)
      continue;
    uint32_t t = ce->clock + (start - ce->offset) + column;
    return t >= end ? UINT32_MAX : t;
  }
  return UINT32_MAX;
}

enum { CAT_ESCAPE = 0, CAT_LETTER = 11, MAX_COMPLETIONS = 5000 };

// UTF-8
static uint32_t utf8_at(const unsigned char *s, size_t len, size_t i, size_t *next)
{
  uint32_t c = s[i++];
  int more = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0;
  if (more)
    c &= 0x3F >> more;
  for (; more > 0 && i < len && (s[i] & 0xC0) == 0x80; more--)
    c = c << 6 | (s[i++] & 0x3F);
  *next = i;
  return c;
}

static size_t utf8_before(const unsigned char *s, size_t i)
{
  do
    i--;
  while (i > 0 && (s[i] & 0xC0) == 0x80);
  return i;
}

static int utf8_put(char *out, uint32_t c)
{
  if (c < 0x80)
    return out[0] = c, 1;
  if (c < 0x800)
    return out[0] = 0xC0 | c >> 6, out[1] = 0x80 | (c & 0x3F), 2;
  if (c < 0x10000)
    return out[0] = 0xE0 | c >> 12, out[1] = 0x80 | (c >> 6 & 0x3F),
           out[2] = 0x80 | (c & 0x3F), 3;
  return out[0] = 0xF0 | c >> 18, out[1] = 0x80 | (c >> 12 & 0x3F),
         out[2] = 0x80 | (c >> 6 & 0x3F), out[3] = 0x80 | (c & 0x3F), 4;
}

static int utf8_decode(const char *s, int32_t *out, int max)
{
  size_t len = strlen(s), next;
  int n = 0;
  for (size_t i = 0; i < len && n < max; i = next)
    out[n++] = utf8_at((const unsigned char *)s, len, i, &next);
  return n;
}

/* The answer: a 32-bit length, then fields ended by NUL bytes */
static struct xbuffer answer;

static void answer_bytes(const void *data, size_t len)
{
  xbuffer_ensure(&answer, answer.len + len + 1);
  memcpy(answer.data + answer.len, data, len);
  answer.len += len;
  answer.data[answer.len++] = 0;
}

static void answer_str(const char *s) { answer_bytes(s ? s : "", s ? strlen(s) : 0); }

static void answer_int(int n)
{
  char buf[16];
  answer_bytes(buf, snprintf(buf, sizeof buf, "%d", n));
}

static void answer_cps(const int32_t *cps, int n)
{
  char buf[4 * 512 + 1];
  int b = 0;
  for (int i = 0; i < n && i < 512; i++)
    b += utf8_put(buf + b, cps[i]);
  answer_bytes(buf, b);
}

// An item: the name, its kind (macro, primitive), the path and line of its
// definition (empty, 0: not known), its replacement text (if asked)
static void answer_item(const int32_t *name, int len, int32_t kind, uint32_t place,
                        const char *text)
{
  int line = 0, column;
  struct vfs_entry *e = definition_place(place, &line, &column);
  answer_cps(name, len);
  answer_str(kind == 1 ? "macro" : "primitive");
  answer_str(e ? e->path : NULL);
  answer_int(e ? line : 0);
  answer_str(text);
}

// The control sequences defined whose names start with [prefix], then
// only letters (any characters if not [letters]), with their replacement
// texts if [text]
static void collect_cs(const int32_t *prefix, int plen, bool letters, bool text)
{
  int32_t name[256];
  for (int32_t p = input_clock_cs_next(0), count = 0; p && count < MAX_COMPLETIONS;
       p = input_clock_cs_next(p))
  {
    int len = input_clock_cs_name(p, name, 256);
    if (len < plen || memcmp(name, prefix, plen * sizeof *name) != 0)
      continue;
    int i = plen;
    while (letters && i < len && input_clock_catcode(name[i]) == CAT_LETTER)
      i++;
    if (letters && i < len)
      continue;
    int32_t kind;
    uint32_t place = input_clock_cs_place(p, &kind);
    if (kind == 0)
      continue;
    char body[4 * 512 + 1];
    const char *txt = NULL;
    if (text && kind == 1)
    {
      int32_t cps[512];
      int m = input_clock_cs_text(p, cps, 512), b = 0;
      for (int j = 0; j < m; j++)
        b += utf8_put(body + b, cps[j]);
      body[b] = 0;
      if (m >= 0)
        txt = body;
    }
    answer_item(name, len, kind, place, txt);
    count++;
  }
}

// The control sequence before the end of [before] (the line up to the
// cursor): the letters after an escape character, by the catcodes there.
// Answer: the prefix, then the items; nothing if there is no control
// sequence there
static void query_complete(const char *before)
{
  const unsigned char *s = (const unsigned char *)before;
  size_t len = strlen(before), b = len, next;
  int plen = 0;
  while (b > 0 && plen < 256)
  {
    size_t q = utf8_before(s, b);
    if (input_clock_catcode(utf8_at(s, len, q, &next)) != CAT_LETTER)
      break;
    b = q;
    plen++;
  }
  if (b > 0 && input_clock_catcode(utf8_at(s, len, utf8_before(s, b), &next)) == CAT_ESCAPE)
  {
    int32_t prefix[256];
    int k = 0;
    for (size_t i = b; i < len && k < plen; i = next)
      prefix[k++] = utf8_at(s, len, i, &next);
    answer_cps(prefix, k);
    collect_cs(prefix, k, true, false);
  }
}

// The environments defined (the macros NAME with a macro \endNAME) whose
// names start with [prefix]; those with an @ only if the prefix has one
static void query_environments(const char *prefix)
{
  int32_t want[260] = {'e', 'n', 'd'}, name[256];
  int plen = 3 + utf8_decode(prefix, want + 3, 256);
  bool internal = strchr(prefix, '@') != NULL;
  for (int32_t p = input_clock_cs_next(0), count = 0; p && count < MAX_COMPLETIONS;
       p = input_clock_cs_next(p))
  {
    int len = input_clock_cs_name(p, name, 256);
    if (len <= 3 || len < plen || memcmp(name, want, plen * sizeof *name) != 0)
      continue;
    bool at = false;
    for (int i = 3; i < len; i++)
      at |= name[i] == '@';
    if (at && !internal)
      continue;
    int32_t q = input_clock_cs_lookup(name + 3, len - 3);
    if (!q)
      continue;
    // both macros (not \input: \endinput is a primitive)
    int32_t ke, kn;
    input_clock_cs_place(p, &ke);
    uint32_t place = input_clock_cs_place(q, &kn);
    if (ke != 1 || kn != 1)
      continue;
    answer_item(name + 3, len - 3, 1, place, NULL);
    count++;
  }
}

// The letters of the names of control sequences, by class: 0 the ASCII
// letters, 1 with @ and the others of Unicode, 2 with _ and : (expl3)
static bool name_char(uint32_t c, int class)
{
  if ((c | 32) >= 'a' && (c | 32) <= 'z')
    return true;
  if (class >= 1 && (c == '@' || c >= 128))
    return true;
  return class >= 2 && (c == '_' || c == ':');
}

static size_t name_end(const unsigned char *s, size_t len, size_t i, int class)
{
  size_t next;
  while (i < len && name_char(utf8_at(s, len, i, &next), class))
    i = next;
  return i;
}

// The definition of the control sequence at [column] (characters) of
// [text] (its line): on its name, its backslash, or the name of an
// environment in \begin{...} or \end{...}. Answer: the name, then the
// path, line and column of the definition, or an empty path and why
static void query_definition(const char *text, int column)
{
  const unsigned char *s = (const unsigned char *)text;
  size_t len = strlen(text), p = 0, next;
  for (int c = 0; c < column && p < len; c++)
    utf8_at(s, len, p, &p);
  size_t q = p;
  while (q > 0 && name_char(utf8_at(s, len, utf8_before(s, q), &next), 2))
    q = utf8_before(s, q);
  size_t bs = SIZE_MAX, start = 0;
  if (p < len && s[p] == '\\')
    bs = p;
  else if (q > 0 && s[q - 1] == '\\' && q < len && name_char(utf8_at(s, len, q, &next), 1))
    bs = q - 1;
  else if (p > 0 && s[p - 1] == '\\')
    bs = p - 1;
  else if (p > 1 && s[p - 2] == '\\' && !name_char(s[p - 1], 2))
    bs = p - 2;
  else if (q > 0 && s[q - 1] == '{')
  {
    // \begin{NAME} or \end{NAME}: the macro of the environment
    size_t b = q - 1;
    if ((b >= 6 && memcmp(s + b - 6, "\\begin", 6) == 0) ||
        (b >= 4 && memcmp(s + b - 4, "\\end", 4) == 0))
      start = q;
  }
  if (bs != SIZE_MAX)
    start = bs + 1;
  if (start == 0 || start >= len)
    goto none;

  // the names to try: the longest first
  size_t ends[3];
  int n = 0;
  if (name_char(utf8_at(s, len, start, &next), 1))
  {
    for (int class = 2; class >= 0; class--)
    {
      size_t end = name_end(s, len, start, class);
      if (end > start && (n == 0 || end != ends[n - 1]))
        ends[n++] = end;
    }
  }
  else if (bs != SIZE_MAX)
    ends[n++] = next; // a control symbol
  if (n == 0)
    goto none;

  const char *reason = "undefined";
  char shown[1100];
  for (int k = 0; k < n; k++)
  {
    int32_t name[256];
    int nlen = 0;
    for (size_t i = start; i < ends[k] && nlen < 256; i = next)
      name[nlen++] = utf8_at(s, len, i, &next);
    snprintf(shown, sizeof shown, "\\%.*s", (int)(ends[k] - start), (const char *)s + start);
    int32_t kind = 0, p = input_clock_cs_lookup(name, nlen);
    uint32_t place = p ? input_clock_cs_place(p, &kind) : 0;
    if (kind == 0)
      continue;
    int line, col;
    struct vfs_entry *e = place ? definition_place(place, &line, &col) : NULL;
    answer_str(shown);
    if (!e)
    {
      answer_str(NULL);
      answer_str(place ? "defined in a file that is not available"
                 : kind == 1 ? "defined in the format" : "a primitive, or defined in the format");
      return;
    }
    answer_str(e->path);
    answer_int(line);
    answer_int(col);
    return;
  }
  snprintf(shown, sizeof shown, "\\%.*s", (int)(ends[0] - start), (const char *)s + start);
  answer_str(shown);
  answer_str(NULL);
  answer_str(reason);
  return;
none:
  answer_str(NULL);
  answer_str(NULL);
  answer_str("no control sequence here");
}

// The trace of the error [i]: the token at fault, the macro calls it was
// in, innermost first, and the place being read. Each frame: the path of
// its file (of the project or bundle://), the line, the column (in bytes
// from 1) and the text of the line; none if the error is not known (any
// more). (The macros of the format have no places: not there.)
static const input_clock_call *call_at(uint32_t c); // (the input clock, below)

static void query_trace(int i)
{
  if (i < 0 || i >= input_clock_error_count)
    return;
  input_clock_error *err = &input_clock_errors[i];
  uint32_t tags[66], c = err->ctx;
  int n = 0;
  tags[n++] = err->guilty;
  for (; c > 0 && c < (uint32_t)input_clock_call_count && n < 65; )
  {
    tags[n++] = call_at(c)->tag;
    uint32_t parent = call_at(c)->parent;
    c = parent < c ? parent : 0;
  }
  tags[n++] = err->raised;
  for (int j = 0; j < n; j++)
  {
    uint32_t tag = tags[j];
    bool seen = false;
    for (int l = 0; l < j && !seen; l++)
      seen = tags[l] == tag;
    int k = tag && !seen ? clock_entry(tag) : -1;
    struct vfs_entry *e = k >= 0 ? clock_source(input_clock_log[k].file) : NULL;
    if (e)
    {
      int line, column;
      byte_place(e, input_clock_log[k].offset + (tag - input_clock_log[k].clock), &line, &column);
      // (the line, from the start of the column's line)
      struct vfs_input *in = &e->input;
      size_t len = in->prefix + in->suffix, b = 0;
      for (int l = 1; l < line && b < len; b++)
        if (input_at(in, b) == '\n')
          l++;
      char text[201];
      int n = 0;
      for (; n < 200 && b + n < len; n++)
      {
        char ch = input_at(in, b + n);
        if (ch == '\n' || ch == '\r')
          break;
        text[n] = ch;
      }
      text[n] = 0;
      answer_str(e->path);
      answer_int(line);
      answer_int(column);
      answer_str(text);
    }
  }
}

enum query_kind {
  QUERY_COMPLETE,     // arg: the line before the cursor
  QUERY_PREFIX,       // arg: a prefix (any characters); flag 1: with the texts
  QUERY_ENVIRONMENTS, // arg: a prefix
  QUERY_DEFINITION,   // arg: the line, column: the cursor in it (characters)
  QUERY_TRACE,        // flag: an error (its index, #N# in its diagnostic)
};
// (flag of the first three: answered by the state as it is, the run not
// going to the place: the engine paused by the user)
enum { QUERY_NOW = 2 };

// The answer of a query, in [answer]
static void query_run(int kind, const char *arg, int column, int flag)
{
  answer.len = 0;
  xbuffer_ensure(&answer, 4);
  answer.len = 4;
  if (input_clock_log_len > 0)
  {
    int32_t prefix[256];
    switch (kind)
    {
    case QUERY_COMPLETE:
      query_complete(arg);
      break;
    case QUERY_PREFIX:
      collect_cs(prefix, utf8_decode(arg, prefix, 256), false, (flag & 1) != 0);
      break;
    case QUERY_ENVIRONMENTS:
      query_environments(arg);
      break;
    case QUERY_DEFINITION:
      query_definition(arg, column);
      break;
    case QUERY_TRACE:
      query_trace(flag);
      break;
    }
  }
  uint32_t n = answer.len - 4;
  memcpy(answer.data, &n, 4);
}

/* Queries

   The questions about a place of a document (completion, the names, the
   environments) are answered by the state of the engine there: its
   meanings and catcodes as it reads the place. The run stops at the place
   (a breakpoint): when it reads the line of the place (MARK_QUERY), the
   driver gives the engine the clocks of the place to the end of the stretch
   of the file read (input_clock_set_break); reading a character there, the
   engine yields, and the place it reads in its innermost file is that of
   the query (the characters before it read). A place the run has read
   already: the run goes back to the snapshot before (as for an edit there)
   and runs again to it. The queries of a place are answered later: tex_query
   says so, with their number, for tex_query_answer.

   Answered by the state as it is: a place the run will not read (it ended,
   or the history before it was released), the queries of a place when one
   about another place comes. */

struct place_query
{
  int id, kind, flag;
  char *arg;
  bool ready;
  struct xbuffer answer;
};

static struct
{
  struct place_query *q;
  int len, cap, next_id;
  // the place: its file, line (from 1), column, offset in the file
  char *path;
  int line, column;
  size_t offset;
  // the breakpoint given to the engine, since the line was read
  bool armed;
} queries;

// The offset of line (from 1), column in [in] (at most the end of the line)
static size_t place_offset(struct vfs_input *in, int line, int column)
{
  size_t len = in->prefix + in->suffix, i = 0;
  for (int l = 1; l < line && i < len; i++)
    if (input_at(in, i) == '\n')
      l++;
  for (int c = 0; c < column && i < len && input_at(in, i) != '\n'; c++)
    i++;
  return i;
}

// Whether the engine reads the file of the place, up to it: the next
// character it reads there is at the place or after it
static bool place_reached(void)
{
  uint32_t at = input_clock_position();
  int i = at ? clock_entry(at) : -1;
  if (i < 0 || input_clock_log[i].file < 0)
    return false;
  input_clock_entry *ce = &input_clock_log[i];
  struct vfs_entry *e = clock_entry_file(ce->file);
  return e && strcmp(e->path, queries.path) == 0 && ce->offset + (at - ce->clock) + 1 >= queries.offset;
}

// The queries of the place answered by the state now; no place
static void queries_answer(void)
{
  for (int i = 0; i < queries.len; i++)
  {
    struct place_query *q = &queries.q[i];
    if (q->ready)
      continue;
    query_run(q->kind, q->arg, 0, q->flag);
    q->answer.len = 0;
    xbuffer_ensure(&q->answer, answer.len);
    memcpy(q->answer.data, answer.data, answer.len);
    q->answer.len = answer.len;
    q->ready = true;
  }
  free(queries.path);
  queries.path = NULL;
  if (queries.armed)
    input_clock_set_break(1, 0);
  queries.armed = false;
  state.marks[MARK_QUERY].entry = NULL;
}

// At a yield of the run: the place reached (the queries answered), or its
// line read, the breakpoint given: from the place to the end of the stretch
// of its file read
static void queries_step(void)
{
  if (!queries.path)
    return;
  if (place_reached())
  {
    queries_answer();
    return;
  }
  if (queries.armed || !state.marks[MARK_QUERY].taken)
    return;
  uint32_t lo = place_clock(queries.path, queries.line, queries.column);
  int i = lo != UINT32_MAX ? clock_entry(lo) : -1;
  if (i < 0)
    return;
  uint32_t end = i + 1 < input_clock_log_len ? input_clock_log[i + 1].clock : input_clock;
  input_clock_set_break(lo, end - 1);
  queries.armed = true;
}

// The run is over (ended, failed): the places not read are not read
static void queries_run_over(void)
{
  if (queries.path)
    queries_answer();
}

// The run goes back: the place read again, the breakpoint given again when
// its line is read (the engine's is that of the snapshot)
static void queries_backtracked(void)
{
  queries.armed = false;
}

// Whether the run is over, waiting for changes (see drive)
static bool run_over;

static unsigned int tracker_cycle(struct xtracker *t, size_t offset);

// The place of a query: answered later (false), or now by the state as it
// is (true)
static bool query_place(const char *path, int line, int column)
{
  if (queries.path && (strcmp(queries.path, path) != 0 || queries.line != line ||
                       queries.column != column))
    queries_answer();
  if (queries.path)
    return false;
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(path))->value;
  if (!e || !e->input.data || e->output || input_clock_log_len == 0)
    return true;
  struct vfs_input *in = &e->input;
  size_t offset = place_offset(in, line, column);
  if (place_clock(path, line, 0) != UINT32_MAX)
  {
    // read already: again from the snapshot before its line, if there is one
    unsigned int cycle = tracker_cycle(&in->tracker, line_start(in, offset, 0));
    if (cycle == NO_CYCLE ||
        (state.rebased && (state.snapshot_count == 0 || state.snapshots[0]->cycle >= cycle)))
      return true;
    if (cycle < state.invalid_cycle)
      state.invalid_cycle = cycle;
  }
  else if (run_over)
    return true;
  queries.path = strdup(path);
  queries.line = line;
  queries.column = column;
  queries.offset = offset;
  queries.armed = false;
  state.marks[MARK_QUERY].offset = offset;
  mark_set(MARK_QUERY, path);
  return false;
}

// A query at line (from 1), column of [path] (its meanings and catcodes are
// those of the document there): the answer, its length in the first 4
// bytes, valid until the next query. A query answered later: 0xFFFFFFFF,
// then its number for tex_query_answer.
EMSCRIPTEN_KEEPALIVE
const unsigned char *tex_query(int kind, const char *path, int line, int column,
                               const char *arg, int flag)
{
  if (kind >= QUERY_DEFINITION || (flag & QUERY_NOW) || query_place(path, line, column))
  {
    query_run(kind, arg, column, flag);
    return answer.data;
  }
  if (queries.len == queries.cap)
  {
    queries.cap = queries.cap ? 2 * queries.cap : 8;
    queries.q = realloc(queries.q, queries.cap * sizeof *queries.q);
    if (!queries.q)
      abort();
  }
  struct place_query *q = &queries.q[queries.len++];
  *q = (struct place_query){.id = ++queries.next_id, .kind = kind, .flag = flag,
                            .arg = strdup(arg ? arg : "")};
  answer.len = 0;
  xbuffer_ensure(&answer, 8);
  uint32_t later = UINT32_MAX, id = q->id;
  memcpy(answer.data, &later, 4);
  memcpy(answer.data + 4, &id, 4);
  answer.len = 8;
  return answer.data;
}

// The answer of the query [id] (see tex_query), as tex_query gives it, or
// 0xFFFFFFFF while it waits; valid until the next query. An answer is given
// once.
EMSCRIPTEN_KEEPALIVE
const unsigned char *tex_query_answer(int id)
{
  answer.len = 0;
  xbuffer_ensure(&answer, 4);
  uint32_t later = UINT32_MAX;
  memcpy(answer.data, &later, 4);
  answer.len = 4;
  for (int i = 0; i < queries.len; i++)
  {
    struct place_query *q = &queries.q[i];
    if (q->id != id || !q->ready)
      continue;
    xbuffer_ensure(&answer, q->answer.len);
    memcpy(answer.data, q->answer.data, q->answer.len);
    answer.len = q->answer.len;
    free(q->arg);
    free(q->answer.data);
    queries.q[i] = queries.q[--queries.len];
    break;
  }
  return answer.data;
}

#ifdef RETCON_LUATEX
// The errors of LuaTeX, which has no diagnostics: the new ones of the clock,
// each placed where it was raised (its message, the first line of the error
// in the log)
static void post_errors(void)
{
  for (; state.errors < input_clock_error_count; state.errors++)
  {
    input_clock_error *err = &input_clock_errors[state.errors];
    outbuf_putc(&state.bdiag, CHAN_DIAG, 'E');
    int line, column;
    struct vfs_entry *e = tag_line(err->raised, &line, &column);
    int n = snprintf(scratch_buf, sizeof scratch_buf, "#%d#", state.errors);
    outbuf_write(&state.bdiag, CHAN_DIAG, scratch_buf, n);
    if (e)
    {
      n = snprintf(scratch_buf, sizeof scratch_buf, "%s:%d:%d: ", e->path, line, column);
      outbuf_write(&state.bdiag, CHAN_DIAG, scratch_buf, n < (int)sizeof scratch_buf ? n : 0);
    }
    outbuf_write(&state.bdiag, CHAN_DIAG, input_clock_error_texts + err->text, err->text_len);
    outbuf_putc(&state.bdiag, CHAN_DIAG, 0);
  }
}
#endif

// An error waits for the clock to record it (TeX's error routine does,
// after the diagnostic): it is then placed where it was raised, in a file
// of the user, before TeX's place (an error in a package, at the line of
// the document reading it), with its index (#N#, for QUERY_TRACE). It is
// posted at the next diagnostic, the end of the run of the engine, or a
// snapshot.
static char pending_buf[sizeof diag_buf];
static size_t pending_len;
static bool pending;

static void post_pending_error(void)
{
  if (!pending)
    return;
  pending = false;
  outbuf_putc(&state.bdiag, CHAN_DIAG, 'E');
  const char *text = pending_buf;
  size_t len = pending_len;
  if (input_clock_error_count > state.errors)
  {
    state.errors = input_clock_error_count;
    int line, column;
    struct vfs_entry *e = tag_line(input_clock_errors[state.errors - 1].raised, &line, &column);
    int k = snprintf(scratch_buf, sizeof scratch_buf, "#%d#", state.errors - 1);
    outbuf_write(&state.bdiag, CHAN_DIAG, scratch_buf, k);
    if (e)
    {
      int n = snprintf(scratch_buf, sizeof scratch_buf, "%s:%d:%d: ", e->path, line, column);
      if (n >= (int)sizeof scratch_buf)
        n = 0;
      outbuf_write(&state.bdiag, CHAN_DIAG, scratch_buf, n);
      // (TeX's place, file:line, when the same, once)
      int m = snprintf(scratch_buf, sizeof scratch_buf, "%s:%d: ", e->path, line);
      size_t skip = 0;
      while (skip + 1 < len && text[skip] == '.' && text[skip + 1] == '/')
        skip += 2;
      if (n && m < (int)sizeof scratch_buf && len - skip >= (size_t)m && memcmp(text + skip, scratch_buf, m) == 0)
      {
        text += skip + m;
        len -= skip + m;
      }
    }
  }
  outbuf_write(&state.bdiag, CHAN_DIAG, text, len);
  outbuf_putc(&state.bdiag, CHAN_DIAG, 0);
}

// The warnings a run reports, at most: a big document can have thousands
// (an undefined citation each, on the first pass), too many for the page
// to show. The errors are all reported (TeX stops after 100). The page
// learns it from the first record of the diagnostics ('L', see tex_start),
// and keeps as many of the warnings of the log.
enum { MAX_PROBLEMS = 300 };

void ttstub_diag_finish(ttbc_diagnostic_t *diag)
{
  if (diag_kind == DIAG_NONE)
    return;
  fprintf(stderr, "%s: %.*s\n", diag_kind == DIAG_ERROR ? "error" : "warning",
          (int)diag_len, diag_buf);
  post_pending_error();
  if (diag_kind == DIAG_ERROR)
  {
    memcpy(pending_buf, diag_buf, diag_len);
    pending_len = diag_len;
    pending = true;
  }
  else if (state.problems < MAX_PROBLEMS)
  {
    state.problems += 1;
    outbuf_putc(&state.bdiag, CHAN_DIAG, 'W');
    outbuf_write(&state.bdiag, CHAN_DIAG, diag_buf, diag_len);
    outbuf_putc(&state.bdiag, CHAN_DIAG, 0);
  }
  diag_reset();
}

void ttbc_diag_finish(ttbc_diagnostic_t *diag)
{
  ttstub_diag_finish(diag);
}

PRINTF_FUNC(2, 3)
void ttstub_diag_printf(ttbc_diagnostic_t *diag, const char *format, ...)
{
  va_list ap;
  va_start(ap, format);
  vsnprintf(scratch_buf, sizeof scratch_buf, format, ap);
  va_end(ap);
  ttbc_diag_append(diag, scratch_buf);
}

PRINTF_FUNC(1, 2) void ttstub_issue_warning(const char *format, ...)
{
  va_list ap;
  va_start(ap, format);
  vsnprintf(scratch_buf, sizeof scratch_buf, format, ap);
  va_end(ap);
  ttbc_diag_begin_warning();
  ttbc_diag_append(NULL, scratch_buf);
  ttstub_diag_finish(NULL);
}

PRINTF_FUNC(1, 2) void ttstub_issue_error(const char *format, ...)
{
  va_list ap;
  va_start(ap, format);
  vsnprintf(scratch_buf, sizeof scratch_buf, format, ap);
  va_end(ap);
  ttbc_diag_begin_error();
  ttbc_diag_append(NULL, scratch_buf);
  ttstub_diag_finish(NULL);
}

// A fatal error of the engine ends the compartment call; the driver waits for a
// change and backtracks
NORETURN PRINTF_FUNC(1, 2) int _tt_abort(const char *format, ...)
{
  va_list ap;
  va_start(ap, format);
  vsnprintf(scratch_buf, sizeof scratch_buf, format, ap);
  va_end(ap);
  fprintf(stderr, "Fatal error: %s\n", scratch_buf);
  free(state.fatal);
  state.fatal = strdup(scratch_buf);
  retcon_trail_exit(3);
}

/***************************/
/* Compression and hashing */
/***************************/

#include "picohash.h"
#include <zlib.h>

FlateResult tectonic_flate_compress(uint8_t *output_ptr, uint64_t *output_len,
                                    const uint8_t *input_ptr, uint64_t input_len,
                                    uint32_t compression_level)
{
  uLongf len = *output_len;
  int ret = compress2(output_ptr, &len, input_ptr, input_len, compression_level);
  *output_len = len;
  return ret == Z_OK ? FlateResult_Success : FlateResult_OtherError;
}

FlateResult tectonic_flate_decompress(uint8_t *output_ptr, unsigned long *output_len,
                                      const uint8_t *input_ptr, uint64_t input_len)
{
  return uncompress(output_ptr, output_len, input_ptr, input_len);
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
  strm->next_in = (void*)input_ptr;
  return strm;
}

int tectonic_flate_decompress_chunk(void *handle, uint8_t *output_ptr, uint64_t *output_len)
{
  z_stream *strm = handle;
  strm->avail_out = *output_len;
  strm->next_out = output_ptr;
  int ret = inflate(strm, Z_NO_FLUSH);
  *output_len -= strm->avail_out;
  /* As upstream dvipdfmx, a truncated stream (no progress) or a data error
     at the end of the input keeps what was decoded. */
  if (ret == Z_DATA_ERROR && strm->avail_in == 0)
    return 0;
  return ret != Z_OK && ret != Z_STREAM_END && !(ret == Z_BUF_ERROR && *output_len == 0);
}

void tectonic_flate_free_decompressor(void *handle)
{
  z_stream *strm = handle;
  inflateEnd(strm);
  free(strm);
}

int ttbc_get_data_md5(const uint8_t *data, size_t len, uint8_t *digest)
{
  _picohash_md5_ctx_t ctx;
  _picohash_md5_init(&ctx);
  _picohash_md5_update(&ctx, data, len);
  _picohash_md5_final(&ctx, digest);
  return 0;
}

int ttstub_get_file_md5(char const *path, char *digest)
{
  struct vfs_entry *e = open_reader(path, TTBC_FILE_FORMAT_PROGRAM_DATA);
  if (!e || (!e->output && !e->input.data))
    return 1;
  _picohash_md5_ctx_t ctx;
  _picohash_md5_init(&ctx);
  if (e->output)
    _picohash_md5_update(&ctx, e->output->contents.data, e->output->contents.len);
  else
  {
    struct vfs_input *in = &e->input;
    _picohash_md5_update(&ctx, in->data, in->prefix);
    _picohash_md5_update(&ctx, in->data + in->prefix + in->gap, in->suffix);
  }
  _picohash_md5_final(&ctx, digest);
  return 0;
}

/*********************/
/* The input clock   */
/*********************/

// What the host has of the clock: entries of the log, files and calls, and
// the length of the names posted
// (end: where the last entry posted ended then, the clock of the next
// byte; UINT32_MAX after a backtrack)
static struct { int log, files, calls; size_t names; uint32_t end; } clock_posted;
// The length of the log in the snapshot restored (outside_restore)
static int clock_log_restored;

// The contexts of the macro calls (retcon_clock.h): numbered by the
// compartment when something keeps one, and given here as they are; the
// first input_clock_call_count are those of now (a backtrack restores the
// count: the next numbered replace the rest). In chunks, never moved.
enum { CALLS_CHUNK = 1 << 16 };
static input_clock_call **calls_chunks;
static size_t calls_chunk_count;

void ttstub_input_clock_call(uint32_t id, uint32_t parent, uint32_t tag)
{
  size_t k = id / CALLS_CHUNK;
  if (k >= calls_chunk_count)
  {
    calls_chunks = realloc(calls_chunks, (k + 1) * sizeof *calls_chunks);
    if (!calls_chunks)
      abort();
    for (; calls_chunk_count <= k; calls_chunk_count++)
      if (!(calls_chunks[calls_chunk_count] = malloc(CALLS_CHUNK * sizeof **calls_chunks)))
        abort();
  }
  calls_chunks[k][id % CALLS_CHUNK] = (input_clock_call){parent, tag};
  // (one posted before a backtrack, numbered again)
  if (clock_posted.calls > (int)id)
    clock_posted.calls = id;
}

static const input_clock_call *call_at(uint32_t c)
{
  return &calls_chunks[c / CALLS_CHUNK][c % CALLS_CHUNK];
}

static void put_u32(unsigned char *p, uint32_t v)
{
  p[0] = v; p[1] = v >> 8; p[2] = v >> 16; p[3] = v >> 24;
}

// The version of the texts given by the host (tex_set_version): that of
// the entries of the clock posted, read in them
static uint32_t text_version;

// Post what the clock gained since the last time. The entries are posted
// after each step, before the host can edit the texts: an entry has the
// version its text was read in, and the host moves its offset with the
// edits made since (the edits of a text read before them do not
// invalidate it: a table of contents read back from the .toc).
//
// The last entry grows as the lines that follow its bytes are read, in the
// version of then: it is posted again with that version when it grew. Its
// bytes read before are in it too: an edit is past what the engine read
// (or it rolls back before it, the entry cut there), so it does not move
// them.
// The outputs of the clock, a message each: up to 64 KB, the rest of a
// step in the next (each a message to the page: not one per KB)
enum { CLOCK_POST_BYTES = 65536 };
static unsigned char *clock_post_buf;

static void post_clock(void)
{
  if (!clock_post_buf && !(clock_post_buf = malloc(CLOCK_POST_BYTES)))
    abort();
  unsigned char *buf = clock_post_buf;
  if (clock_posted.log > 0 && clock_posted.log <= input_clock_log_len)
  {
    int last = clock_posted.log - 1;
    uint32_t end = last + 1 < input_clock_log_len ? input_clock_log[last + 1].clock : input_clock;
    if (end != clock_posted.end)
      clock_posted.log = last;
  }
  while (clock_posted.log < input_clock_log_len)
  {
    int n = input_clock_log_len - clock_posted.log;
    if (n > CLOCK_POST_BYTES / 20)
      n = CLOCK_POST_BYTES / 20;
    for (int i = 0; i < n; i++)
    {
      input_clock_entry *e = &input_clock_log[clock_posted.log + i];
      put_u32(buf + 20 * i, e->clock);
      put_u32(buf + 20 * i + 4, e->file);
      put_u32(buf + 20 * i + 8, e->offset);
      put_u32(buf + 20 * i + 12, e->parent);
      put_u32(buf + 20 * i + 16, text_version);
    }
    post_output(CHAN_CLOCK, 20 * clock_posted.log, buf, 20 * n, NULL, 0);
    clock_posted.log += n;
  }
  clock_posted.end = input_clock;
  for (; clock_posted.files < input_clock_file_count; clock_posted.files++)
  {
    const char *name = input_clock_files[clock_posted.files];
    size_t len = strlen(name) + 1;
    post_output(CHAN_FILES, clock_posted.names, (const uint8_t *)name, len, NULL, 0);
    clock_posted.names += len;
  }
  while (clock_posted.calls < input_clock_call_count)
  {
    int n = input_clock_call_count - clock_posted.calls;
    if (n > CLOCK_POST_BYTES / 8)
      n = CLOCK_POST_BYTES / 8;
    for (int i = 0; i < n; i++)
    {
      const input_clock_call *c = call_at(clock_posted.calls + i);
      put_u32(buf + 8 * i, c->parent);
      put_u32(buf + 8 * i + 4, c->tag);
    }
    post_output(CHAN_CALLS, 8 * clock_posted.calls, buf, 8 * n, NULL, 0);
    clock_posted.calls += n;
  }
  put_u32(buf, input_clock);
  post_output(CHAN_PROGRESS, 0, buf, 4, NULL, 0);
}

// After a backtrack: the host drops what the clock no longer has. The
// entries kept are not posted again: they keep the version they were read
// in. (The log has its length of the snapshot, clock_log_restored: right
// after the backtrack, the globals of the compartment are not restored yet.)
static void truncate_clock(void)
{
  if (clock_posted.log > clock_log_restored)
    clock_posted.log = clock_log_restored;
  // (the last entry kept is read on in the version now)
  clock_posted.end = UINT32_MAX;
  if (clock_posted.calls > input_clock_call_count)
    clock_posted.calls = input_clock_call_count;
  if (clock_posted.files > input_clock_file_count)
  {
    clock_posted.files = input_clock_file_count;
    clock_posted.names = 0;
    for (int i = 0; i < clock_posted.files; i++)
      clock_posted.names += strlen(input_clock_files[i]) + 1;
  }
  post_output(CHAN_CLOCK, 20 * clock_posted.log, NULL, 0, NULL, 0);
  post_output(CHAN_FILES, clock_posted.names, NULL, 0, NULL, 0);
  post_output(CHAN_CALLS, 8 * clock_posted.calls, NULL, 0, NULL, 0);
  post_output(CHAN_PROGRESS, 0, NULL, 0, NULL, 0);
}

/*********************/
/* control           */
/*********************/

// Incremental mode: the driver regularly gives control to the host, which
// can change input files (tex_set_file) and decide to pause or stop.
enum poll_reason
{
  // Periodic, at each step of the compartment
  POLL_STEP = 0,
  // (dmain.c: a cycle expanding for long; the compartment only yields between
  // commands)
  POLL_EXPANSION = 1,
  // The document is finished: wait for changes
  POLL_DONE = 2,
  // The run failed with a fatal error: wait for changes
  POLL_FAILED = 3,
  // A page is finished and its outputs flushed (the "cycle" is then the
  // number of pages)
  POLL_PAGE = 4,
};

// Returns non-zero to stop the engine
#ifdef RETCON_WORKER
EM_JS(int, host_poll, (int reason, unsigned cycle),
{
  return Module.host.poll(reason, cycle);
})
#else
static int host_poll(int reason, unsigned cycle);
#endif

/*********************/
/* snapshot          */
/*********************/

static void *outside_save(void)
{
  // So that the positions of the outputs are those of the checkpoint
  post_pending_error();
  flush_output();
  snapshot_t *s = malloc(sizeof *s + handle_top * sizeof(handle_t));
  if (!s)
    abort();
  s->cycle = state.cycle;
  s->mark = state.taking_mark;
  s->pdocument = state.bdocument.offset;
  s->pstdout = state.bstdout.offset;
  s->plogfile = state.blogfile.offset;
  s->pdiag = state.bdiag.offset;
  s->pages = state.pages;
  s->errors = state.errors;
  s->problems = state.problems;
  s->run_work = state.run_work;
  s->clock_log = input_clock_log_len;
  s->handle_top = handle_top;
  memcpy(s->handles, handles, handle_top * sizeof(handle_t));
  for (int i = 0; i < handle_top; i++)
    if (s->handles[i].kind == H_OUTPUT)
      s->handles[i].pos = s->handles[i].output->contents.len;
  s->vfs_commit = log_entry_commit();
  state.snapshots[state.snapshot_count++] = s;
  return s;
}

static void outside_restore(void *saved)
{
  snapshot_t *s = saved;
  state.cycle = s->cycle;
  state.bdocument.offset = s->pdocument;
  state.bstdout.offset = s->pstdout;
  state.blogfile.offset = s->plogfile;
  state.bdiag.offset = s->pdiag;
  for (int i = 0; i < BUFFERED; i++)
    channel_buffer(buffered[i])->bufpos = 0;
  diag_reset();
  pending = false;
  state.pages = s->pages;
  state.errors = s->errors;
  state.problems = s->problems;
  state.run_work = s->run_work;
  clock_log_restored = s->clock_log;

  memcpy(handles, s->handles, s->handle_top * sizeof(handle_t));
  for (int i = s->handle_top; i < handle_top; i++)
    handles[i].kind = H_FREE;
  handle_top = s->handle_top;
  for (int i = 0; i < handle_top; i++)
    if (handles[i].kind == H_OUTPUT)
    {
      handles[i].output->contents.len = handles[i].pos;
      shadow_truncate(handles[i].output);
    }
  log_entry_backtrack(s->vfs_commit, state.cycle);

  if (state.cycle < state.aux_file_cycle)
    state.aux_file_cycle = 0;
  for (int i = 0; i < MARK_COUNT; i++)
    if (state.cycle + 1 < state.marks[i].taken)
      state.marks[i].taken = 0;

  // An empty write at the restored position tells the host to truncate
  for (int i = 0; i < BUFFERED; i++)
    post_output(buffered[i], channel_buffer(buffered[i])->offset, NULL, 0, NULL, 0);
}

static void outside_release(void *saved)
{
  for (int i = state.snapshot_count; i-- > 0;)
    if (state.snapshots[i] == saved)
    {
      memmove(&state.snapshots[i], &state.snapshots[i + 1],
              (state.snapshot_count - i - 1) * sizeof(snapshot_t *));
      state.snapshot_count -= 1;
      break;
    }
  free(saved);
}

static const struct retcon_trail_outside outside = {
  outside_save, outside_restore, outside_release, NULL
};

// Snapshots are taken at every page, and when the project is read after a
// long stretch of work (see observe), so they have to be thinned out. When
// all slots are used, the snapshot whose removal leaves the smallest gap
// for the memory it frees goes (the one being taken counts, see
// snapshot_merge_one): they stay spread over the run, and an edit anywhere
// restarts close to it. The first one, and the latest ones taken for marks
// (the cursor, \begin{document}), are kept.
// Over [memory_limit] bytes (0: none), at a snapshot or during a step (past
// it by an eighth), see memory_relieve: snapshots closer than
// MERGE_FLOOR_MS are merged, chosen as above; then the limit is raised (the
// host gives the runs after it that limit: tex_memory_limit); at the
// maximum, the oldest snapshots are dropped; at last the history is
// released: the run goes on with the memory of a run without backtracking,
// and a change before restarts the run from scratch (TEX_RESTART), the host
// seeding the outputs written so far.
static size_t memory_limit;
// The snapshots kept at least: two besides those of the marks, which are not
// dropped
enum { SNAPSHOT_MIN = MARK_COUNT + 2 };

static void memory_pressure(void);

// The limit, and the pressure past it by an eighth (in a 32-bit size_t:
// under 4 GB, the pressure too)
enum { MEMORY_MAX_MB = 3584, PRESSURE_MAX_MB = 3840 };
static void memory_set_limit(uint64_t limit)
{
  uint64_t max = (uint64_t)MEMORY_MAX_MB << 20;
  if (limit > max)
    limit = max;
  uint64_t pressure = limit + limit / 8;
  if (pressure > (uint64_t)PRESSURE_MAX_MB << 20)
    pressure = (uint64_t)PRESSURE_MAX_MB << 20;
  memory_limit = (size_t)limit;
  retcon_trail_set_pressure(memory_limit ? (size_t)pressure : 0, memory_limit ? memory_pressure : NULL);
}

// The oldest snapshot dropped: the history starts at the next one (an edit
// before restarts the run)
static void snapshot_drop_first(void)
{
  size_t history = retcon_trail_history();
  retcon_trail_drop(0);
  // (what the drop freed is no longer in the histories of those after)
  size_t freed = history > retcon_trail_history() ? history - retcon_trail_history() : 0;
  for (int i = 0; i < state.snapshot_count; i++)
    state.snapshots[i]->history -= freed < state.snapshots[i]->history ? freed : state.snapshots[i]->history;
  state.rebased = true;
}

// Over the limit, the history shortened from its start: the oldest
// snapshots dropped (what only they needed in the trail freed), down to
// three quarters of the limit (each drop rewrites the trail: not at every
// step), the latest kept, the cursor's among them unless it is the oldest.
// An edit before the first one kept restarts the run (rebased). True if
// under the limit then.
static bool history_trim(const char *when)
{
  size_t before = retcon_trail_footprint(), target = memory_limit / 4 * 3;
  int dropped = 0;
  while (retcon_trail_footprint() > target && state.snapshot_count > 1)
  {
    snapshot_drop_first();
    dropped++;
  }
  if (dropped)
    fprintf(stderr, "Memory: %zu MB over the limit of %zu MB %s, %d oldest snapshots dropped, history from step %u (%zu MB)\n",
            before >> 20, memory_limit >> 20, when, dropped, state.snapshots[0]->cycle, retcon_trail_footprint() >> 20);
  return retcon_trail_footprint() <= memory_limit;
}

// Between two snapshots, one long step (a Lua function, a font loaded)
// can allocate past what the memory has: past the limit by an eighth, the
// history is released as the program allocates (retcon_trail_set_pressure),
// as at a snapshot over the limit; the snapshot taken next becomes the
// first.
static void memory_relieve(const char *when);
static void memory_pressure(void)
{
  memory_relieve("during a step");
}

EMSCRIPTEN_KEEPALIVE
void tex_set_memory_limit(size_t megabytes)
{
  memory_set_limit((uint64_t)megabytes << 20);
}

// The limit now, in MB (raised: memory_raise)
EMSCRIPTEN_KEEPALIVE
size_t tex_memory_limit(void)
{
  return memory_limit >> 20;
}

// The memory in use, in MB (see retcon_trail_footprint)
EMSCRIPTEN_KEEPALIVE
size_t tex_memory(void)
{
  return retcon_trail_footprint() >> 20;
}

// The memory in detail, for the reports of crashes (in MB, but [part] 4):
// 0 the arena up to its top, 1 its footprint, 2 the blocks freed kept for
// their size class, 3 the history, 4 the checkpoints live, 5 the outputs
// (all their versions), 6 the inputs
EMSCRIPTEN_KEEPALIVE
size_t tex_memory_part(int part)
{
  struct retcon_trail_memory m;
  retcon_trail_memory(&m);
  switch (part)
  {
  case 0: return m.arena >> 20;
  case 1: return m.footprint >> 20;
  case 2: return m.free_listed >> 20;
  case 3: return m.history >> 20;
  case 4: return m.depth;
  case 5:
  case 6:
  {
    size_t n = 0;
    for (struct xcell *c = xtable_first(&state.vfs); c; c = xtable_next(&state.vfs, c))
    {
      struct vfs_entry *e = c->value;
      if (!e)
        continue;
      if (part == 5)
        for (struct vfs_output *o = e->output; o; o = o->previous)
          n += o->contents.cap + o->shadow.cap;
      else
        n += e->input.cap + e->input.edits.cap;
    }
    return n >> 20;
  }
  default: return 0;
  }
}

// What the history grew by from snapshot [i] to the next one (or now)
static size_t snapshot_growth(int i)
{
  size_t next = i + 1 < state.snapshot_count ? state.snapshots[i + 1]->history
                                             : retcon_trail_history();
  size_t at = state.snapshots[i]->history;
  return next > at ? next - at : 0;
}

// Merge a snapshot into the one before it (not the first, nor those of
// marks): false if there is none. The one merged leaves the smallest gap
// for the memory it frees: at most the smaller of the two histories
// merged, the words logged in both (plus 1 MB: between snapshots costing
// little, the smallest gap). The snapshots of a preamble, between which Lua
// and TeX rewrite the data of the format and of the packages, cost much more
// than those of the pages.
static bool snapshot_merge_one(long floor_ms)
{
  int victim = -1;
  double best = INFINITY;
  for (int i = 1; i < state.snapshot_count; i++)
  {
    if (state.snapshots[i]->mark >= 0)
      continue;
    // (the gap it would leave, in work: not over floor_ms, if any)
    long next_work = i + 1 < state.snapshot_count ? state.snapshots[i + 1]->run_work : state.run_work;
    if (floor_ms > 0 && next_work - state.snapshots[i - 1]->run_work > floor_ms)
      continue;
    unsigned int next = i + 1 < state.snapshot_count ? state.snapshots[i + 1]->cycle : state.cycle;
    size_t a = snapshot_growth(i - 1), b = snapshot_growth(i);
    double score = (next - state.snapshots[i - 1]->cycle) / ((double)(a < b ? a : b) + (1 << 20));
    if (score < best)
    {
      best = score;
      victim = i;
    }
  }
  if (victim < 0)
    return false;
  size_t before = retcon_trail_history();
  retcon_trail_drop(victim);
  // (what the merge freed is no longer in the histories of those after)
  size_t freed = before > retcon_trail_history() ? before - retcon_trail_history() : 0;
  for (int i = victim; i < state.snapshot_count; i++)
    state.snapshots[i]->history -= freed < state.snapshots[i]->history ? freed : state.snapshots[i]->history;
  return true;
}

#ifdef RETCON_LUATEX
// Lua's minor collection (lua53-gengc.patch of the engines)
struct lua_State;
extern struct lua_State *Luas;
void lua_gcyoung(struct lua_State *L);
#endif

// The memory of the engine, for wasm its whole heap (at most 4 GB, never
// shrinking: what is freed is reused): the footprint of the trail counts
// neither the arena's shadow nor its free runs of slabs too short for what
// is cut next (in the Stacks project, about 600 MB and 770 MB). Past
// HEAP_HIGH_MB, the history goes (memory_relieve), whatever the footprint:
// what it frees is reused before the heap grows again. 0 natively: no such
// limit.
enum { HEAP_HIGH_MB = 3584 };
static size_t heap_size(void)
{
#ifdef __EMSCRIPTEN__
  return (size_t)__builtin_wasm_memory_size(0) << 16;
#else
  return 0;
#endif
}
// (the heap at the last relief it caused: again only once it grew past)
static size_t heap_relieved;
static bool heap_high(void)
{
  size_t heap = heap_size(), high = (size_t)HEAP_HIGH_MB << 20;
  return heap > high && heap > heap_relieved + (64 << 20);
}

// Snapshots closer than this (in work) are merged to free memory: farther
// apart, a merge frees little (the trail holds what changed since the
// oldest snapshot, whatever their number), and an edit there would restart
// far back
enum { MERGE_FLOOR_MS = 5000 };

// The raise of the limit (1.61, up to MEMORY_MAX_MB), false at the maximum
static bool memory_raise(void)
{
  if (!memory_limit || memory_limit >= (size_t)MEMORY_MAX_MB << 20)
    return false;
  // (room in the heap for the history it lets grow)
  size_t heap = heap_size(), grow = memory_limit * 61 / 100;
  if (heap && heap + grow > (size_t)HEAP_HIGH_MB << 20)
    return false;
  size_t before = memory_limit;
  memory_set_limit((uint64_t)memory_limit * 161 / 100);
  fprintf(stderr, "Memory: limit raised from %zu MB to %zu MB (%zu MB in use)\n",
          before >> 20, memory_limit >> 20, retcon_trail_footprint() >> 20);
  return true;
}

// Over the limit: the snapshots closer than MERGE_FLOOR_MS merged; then a
// higher limit; at the maximum, the oldest snapshots dropped (history_trim);
// at last the history released, the run going on without it (an edit before
// restarts it, the host seeding the outputs written so far)
static void memory_relieve(const char *when)
{
  size_t before = retcon_trail_footprint();
  int merged = 0;
  // (down to 7/8 of it: not a merge at each snapshot)
  while (retcon_trail_footprint() > memory_limit - memory_limit / 8 && state.snapshot_count > SNAPSHOT_MIN &&
         snapshot_merge_one(MERGE_FLOOR_MS))
    merged++;
  if (merged)
    fprintf(stderr, "Memory: %zu MB over the limit of %zu MB %s, %d snapshots merged, %d kept (%zu MB)\n",
            before >> 20, memory_limit >> 20, when, merged, state.snapshot_count, retcon_trail_footprint() >> 20);
  bool high = heap_high();
  if (high)
    heap_relieved = heap_size();
  while (!high && retcon_trail_footprint() > memory_limit && memory_raise())
    ;
  if (!high && (retcon_trail_footprint() <= memory_limit || history_trim(when)))
    return;
  if (high && state.snapshot_count > 1)
  {
    // (the heap near its end: the oldest half of the snapshots goes, the
    // latest stay; the next half when it grew again)
    size_t footprint = retcon_trail_footprint();
    int drop = state.snapshot_count / 2;
    for (int k = 0; k < drop; k++)
      snapshot_drop_first();
    fprintf(stderr, "Memory: heap of %zu MB, %d oldest snapshots dropped, history from step %u (%zu MB, was %zu MB)\n",
            heap_size() >> 20, drop, state.snapshots[0]->cycle, retcon_trail_footprint() >> 20, footprint >> 20);
    return;
  }
  before = retcon_trail_footprint();
  retcon_trail_release(0);
  state.rebased = true;
  // (no backtrack reads the format again)
  bool reading = false;
  for (int i = 0; i < handle_top; i++)
    reading |= handles[i].kind == H_FORMAT;
  if (!reading && state.format.data)
  {
    free(state.format.data);
    state.format.data = NULL;
  }
  fprintf(stderr, "Memory: %zu MB over the limit of %zu MB %s, history released at step %u (%zu MB)\n",
          before >> 20, memory_limit >> 20, when, state.cycle, retcon_trail_footprint() >> 20);
}

static void snapshot_push(void)
{
#ifdef RETCON_LUATEX
  // The garbage Lua made since the last snapshot dies before this one keeps
  // it: snapshots are taken when the young generation is empty (Tardis, see
  // doc/RETCON.md)
  if (Luas)
    lua_gcyoung(Luas);
#endif
  if (memory_limit && state.snapshot_count > 0 && retcon_trail_footprint() > memory_limit)
    memory_relieve("at a snapshot");

  int mark = state.snapshot_mark;
  state.snapshot_mark = -1;
  if (mark >= 0)
    for (int i = 0; i < state.snapshot_count; i++)
      if (state.snapshots[i]->mark == mark)
        state.snapshots[i]->mark = -1;

  // (room for the one taken)
  while (state.snapshot_count >= SNAPSHOT_MAX)
  {
    bool dropped = snapshot_merge_one(0);
    assert(dropped);
    (void)dropped;
  }
  state.taking_mark = mark;
  retcon_trail_checkpoint();
  state.taking_mark = -1;
  state.snapshots[state.snapshot_count - 1]->history = retcon_trail_history();
  state.work_ms = 0;
}

static int elapsed_ms(void)
{
  static int last = 0;
#ifdef __EMSCRIPTEN__
  int time = emscripten_get_now();
#else
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  int time = (ts.tv_sec * 1000 + ts.tv_nsec / 1000000);
#endif
  int delta = time - last;
  last = time;
  return delta;
}

EMSCRIPTEN_KEEPALIVE
char *alloc_buffer(size_t size) { return (char *)malloc(size); }

EMSCRIPTEN_KEEPALIVE
void free_buffer(char *ptr) { free(ptr); }

// The step of the first read of a text file at or after offset.
static unsigned int tracker_cycle(struct xtracker *t, size_t offset)
{
  unsigned int cycle = NO_CYCLE;
  for (unsigned int i = 0; i < t->len && t->entries[i].offset <= offset; i++)
    cycle = t->entries[i].cycle;
  return cycle;
}

// Set the contents of a user file. Parts of the run that depend on the
// changed contents are invalidated: the engine rolls back to the latest
// snapshot before them when it next gives control to the driver.
// Returns 1 if the change invalidates part of the run.
EMSCRIPTEN_KEEPALIVE
int tex_set_file(const char *path, const void *data, size_t len)
{
  struct xcell *cell = xtable_find(&state.vfs, MK_KEY(path));
  struct vfs_entry *e = cell->value;
  unsigned int invalid = NO_CYCLE;

  // Rewritten by TeX in a previous pass or session (see converge,
  // tex_seed_output), as on disk: TeX reads its version. The host's
  // contents replace it when they differ (an edit, newer); the same ones
  // (the host took TeX's version) change nothing for TeX.
  struct vfs_output **base = e ? &e->output : NULL;
  while (base && *base && (*base)->previous)
    base = &(*base)->previous;
  if (base && *base && (*base)->cycle == 0)
  {
    struct vfs_output *b = *base;
    if (b->contents.len == len && memcmp(b->contents.data, data, len) == 0)
      goto store;
    if (b->tracker.len > 0)
      invalid = b->tracker.entries[0].cycle;
    release_output(b);
    *base = NULL;
  }

  if (e == NULL)
  {
    // Never looked up. The run may have used a file whose name differs only
    // by case instead (see open_reader): the new one has to be found.
    for (struct xcell *c = xtable_first(&state.vfs); c; c = xtable_next(&state.vfs, c))
    {
      struct vfs_entry *other = c->value;
      if (!other || !other->first_use || !other->path)
        continue;
      const char *name = other->path;
      if (strncmp(name, "bundle://", 9) == 0)
        name += 9;
      if (strcasecmp(name, path) == 0 && other->first_use - 1 < invalid)
        invalid = other->first_use - 1;
    }

    // Make it available
    cell = xtable_find(&state.vfs, MK_KEY(path));
    cell->key.key = strdup(path);
    cell->value = e = calloc(1, sizeof(struct vfs_entry));
    if (e == NULL)
      abort();
    e->path = cell->key.key;
    xtable_increase_count(&state.vfs);
  }
  else if (!e->input.data || e->input.binary)
  {
    // Was missing, or read as a whole
    if (e->first_use)
      invalid = e->first_use - 1;
    if (e->input.data)
      input_edited(&e->input, 0, e->input.prefix + e->input.suffix, len);
  }
  else
  {
    // Text: invalidate from the first read of the first changed byte
    struct vfs_input *in = &e->input;
    size_t old_len = in->prefix + in->suffix, p = 0, s = 0;
    const unsigned char *d = data;
    while (p < old_len && p < len && d[p] == input_at(in, p))
      p++;
    if (p == old_len && p == len && invalid == NO_CYCLE)
      return 0;
    if (p < in->read_end && tracker_cycle(&in->tracker, p) < invalid)
      invalid = tracker_cycle(&in->tracker, p);
    // (the edit: between the bytes kept at both ends)
    while (s < old_len - p && s < len - p && d[len - 1 - s] == input_at(in, old_len - 1 - s))
      s++;
    if (p < old_len || p < len)
      input_edited(in, p, old_len - p - s, len - p - s);
  }

store:
  free(e->input.data);
  e->input.data = malloc(len ? len : 1);
  if (e->input.data == NULL)
    abort();
  memcpy(e->input.data, data, len);
  e->input.prefix = e->input.cap = len;
  e->input.gap = e->input.suffix = 0;

  for (int i = 0; i < MARK_COUNT; i++)
    if (e == state.marks[i].entry)
      mark_resolve(i, e);
  unsigned int bib_cycle = bib_input_changed(e);
  if (bib_cycle < invalid)
    invalid = bib_cycle;

  if (invalid != NO_CYCLE)
    state.passes = 0;
  if (invalid < state.invalid_cycle)
    state.invalid_cycle = invalid;
  fprintf(stderr, "tex_set_file(%s, %d bytes): invalidates step %d\n",
          path, (int)len, invalid == NO_CYCLE ? -1 : (int)invalid);
  return invalid != NO_CYCLE;
}

// A file written by an earlier session, kept by the host (the .aux): the
// base version of the output, as if written by a previous pass (see
// converge). Called before tex_start.
EMSCRIPTEN_KEEPALIVE
void tex_seed_output(const char *path, const void *data, size_t len)
{
  struct xcell *cell = xtable_find(&state.vfs, MK_KEY(path));
  struct vfs_entry *e = cell->value;
  if (e == NULL)
  {
    cell->key.key = strdup(path);
    cell->value = e = calloc(1, sizeof(struct vfs_entry));
    if (e == NULL)
      abort();
    e->path = cell->key.key;
    xtable_increase_count(&state.vfs);
  }
  if (e->output)
    return;
  struct vfs_output *o = calloc(1, sizeof(struct vfs_output));
  if (o == NULL)
    abort();
  xbuffer_ensure(&o->contents, len);
  memcpy(o->contents.data, data, len);
  o->contents.len = len;
  e->output = o;
}

// The files written by TeX, for the host: a 32-bit count, then for each
// file the length of its path, the path, the length of its contents and
// the contents (lengths 32-bit, little-endian). Files of the host too, when
// TeX rewrote them. Valid until the next call.
EMSCRIPTEN_KEEPALIVE
const void *tex_outputs(void)
{
  static struct xbuffer b;
  uint32_t count = 0;
  b.len = 4;
  xbuffer_ensure(&b, b.len);
  for (struct xcell *c = xtable_first(&state.vfs); c;
       c = xtable_next(&state.vfs, c))
  {
    struct vfs_entry *e = c->value;
    if (!e || !e->output)
      continue;
    uint32_t n = strlen(e->path), len = e->output->contents.len;
    xbuffer_ensure(&b, b.len + 8 + n + len);
    memcpy(b.data + b.len, &n, 4);
    memcpy(b.data + b.len + 4, e->path, n);
    memcpy(b.data + b.len + 4 + n, &len, 4);
    memcpy(b.data + b.len + 8 + n, e->output->contents.data, len);
    b.len += 8 + n + len;
    count++;
  }
  memcpy(b.data, &count, 4);
  return b.data;
}

// Text inputs are gap buffers: logical offset i is at data[i] before the gap
// (i < prefix), at data[gap + i] after it. Edits from the host happen near
// the cursor, where the gap stays.

static void input_move_gap(struct vfs_input *in, size_t offset)
{
  if (offset < in->prefix)
  {
    size_t n = in->prefix - offset;
    memmove(in->data + offset + in->gap, in->data + offset, n);
    in->prefix -= n;
    in->suffix += n;
  }
  else if (offset > in->prefix)
  {
    size_t n = offset - in->prefix;
    memmove(in->data + in->prefix, in->data + in->prefix + in->gap, n);
    in->prefix += n;
    in->suffix -= n;
  }
}

// Make room for len bytes in the gap
static void input_reserve(struct vfs_input *in, size_t len)
{
  if (in->gap >= len)
    return;
  size_t cap = in->prefix + in->suffix + len;
  cap += cap / 8 + 4096;
  unsigned char *data = malloc(cap);
  if (data == NULL)
    abort();
  size_t gap = cap - in->prefix - in->suffix;
  memcpy(data, in->data, in->prefix);
  memcpy(data + in->prefix + gap, in->data + in->prefix + in->gap, in->suffix);
  free(in->data);
  in->data = data;
  in->gap = gap;
  in->cap = cap;
}

// Replace bytes [from, to) of a text file set by the host with len bytes of
// data. Returns 1 if the change invalidates part of the run, 0 if not, and
// -1 if the file cannot be patched (unknown, binary...): the host sets it
// in full instead.
EMSCRIPTEN_KEEPALIVE
int tex_patch_file(const char *path, size_t from, size_t to, const void *data, size_t len)
{
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(path))->value;
  if (!e || !e->input.data || e->input.binary || e->output)
    return -1;
  struct vfs_input *in = &e->input;
  if (from > to || to > in->prefix + in->suffix)
    return -1;

  // The first changed byte
  const unsigned char *d = data;
  size_t p = from;
  while (p < to && p - from < len && input_at(in, p) == d[p - from])
    p++;
  if (p == to && to - from == len)
    return 0;

  unsigned int invalid = NO_CYCLE;
  if (p < in->read_end)
    invalid = tracker_cycle(&in->tracker, p);
  input_edited(in, from, to - from, len);

  input_move_gap(in, to);
  in->prefix = from;
  in->gap += to - from;
  input_reserve(in, len);
  memcpy(in->data + in->prefix, data, len);
  in->prefix += len;
  in->gap -= len;

  for (int i = 0; i < MARK_COUNT; i++)
    if (e == state.marks[i].entry)
      mark_resolve(i, e);
  unsigned int bib_cycle = bib_input_changed(e);
  if (bib_cycle < invalid)
    invalid = bib_cycle;

  if (invalid != NO_CYCLE)
    state.passes = 0;
  if (invalid < state.invalid_cycle)
    state.invalid_cycle = invalid;
  fprintf(stderr, "tex_patch_file(%s, %d-%d, %d bytes): invalidates step %d\n",
          path, (int)from, (int)to, (int)len, invalid == NO_CYCLE ? -1 : (int)invalid);
  return invalid != NO_CYCLE;
}

// The version of the texts now, as the host numbers them (see post_clock)
EMSCRIPTEN_KEEPALIVE
void tex_set_version(uint32_t version)
{
  text_version = version;
}

// The pages in view (from 0; -1, -1: unknown): snapshots at each of them
// and around (see snapshot_at_page)
EMSCRIPTEN_KEEPALIVE
void tex_set_view(int first, int last)
{
  state.view_first = first;
  state.view_last = last;
}

// Position of the user cursor: a snapshot is taken just before reading the
// line preceding it.
EMSCRIPTEN_KEEPALIVE
void tex_set_cursor(const char *path, size_t offset)
{
  state.marks[MARK_CURSOR].offset = offset;
  mark_set(MARK_CURSOR, path);
}

// Restore the latest snapshot taken before the invalidated step (the first
// one, before the run, restarts it). False if there is none, the history
// released: the run restarts from scratch.
static bool rollback(void)
{
  unsigned int cycle = state.invalid_cycle;
  state.invalid_cycle = NO_CYCLE;

  int i = state.snapshot_count - 1;
  while (i > 0 && state.snapshots[i]->cycle >= cycle)
    i--;
  // (released during a step: no snapshot until the next one)
  if (state.rebased && (state.snapshot_count == 0 || state.snapshots[0]->cycle >= cycle))
  {
    fprintf(stderr, "Rollback: step %d invalidated, before the history (step %d): restart\n",
            (int)cycle, state.snapshot_count ? (int)state.snapshots[0]->cycle : (int)state.cycle);
    return false;
  }

  fprintf(stderr, "Rollback: step %d invalidated, restarting from step %d (snapshot %d)\n",
          (int)cycle, (int)state.snapshots[i]->cycle, i);
  retcon_trail_backtrack(i);
  truncate_clock();
  queries_backtracked();
  state.want_snapshot = false;
  state.snapshot_mark = -1;
  state.work_ms = 0;
  state.page_done = false;
  free(state.fatal);
  state.fatal = NULL;
  retcon_trail_set_step_limit(state.step_limit);
  return true;
}

// BibTeX (src/bibtex), between passes, as latexmk would run it: when the
// document is finished and the .aux files name a bibliography (\bibdata)
// whose citations, databases or style changed since BibTeX last ran, or
// whose .bib files were edited. It reads the .aux files TeX wrote, the .bib
// files and the style (.bst, from the bundle). Its .bbl and .blg become the
// base versions of these files, as if written by a previous pass (see
// converge): the run is invalidated from the first read of the .bbl.
//
// Not run when a database is missing: a .bbl of the project (from arXiv,
// without its .bib) is then read as it is.
//
// BibTeX recovers from errors with setjmp/longjmp, which the JSPI build
// cannot suspend through: the files it reads are looked up (downloaded)
// before it runs, and it finds them in the VFS.

static struct {
  // The jobname: the .aux BibTeX starts from is AUX_NAME.aux
  char *aux_name;
  // What BibTeX used of the .aux files when it last ran (see bibtex_key)
  struct xbuffer key;
  // A database it read changed since (tex_set_file)
  bool dirty;
  // The key the passes last turned on for, and a database changed since
  // then (see bib_changed)
  struct xbuffer asked;
  bool dirty_unasked;
  // A database was missing when it last ran or was due: a .bib added since
  // may be it
  bool missing;
  // The .bib files it read
  struct vfs_entry **reads;
  int read_count, read_cap;
  // Files being written: the .bbl and .blg
  struct bib_output {
    char *path;
    struct xbuffer contents;
  } outputs[4];
  int output_count;
} bib;

static bool bib_read_by(struct vfs_entry *e)
{
  for (int i = 0; i < bib.read_count; i++)
    if (bib.reads[i] == e)
      return true;
  return false;
}

static unsigned int bib_input_changed(struct vfs_entry *e)
{
  if (!bib_read_by(e) && !(bib.missing && str_endswith(e->path, ".bib")))
    return NO_CYCLE;
  bib.dirty = true;
  bib.dirty_unasked = true;
  // TeX does not read it: back to the end of the run (to its last
  // snapshot), where converge runs BibTeX
  return state.cycle;
}

// Contents of a file as TeX would read it now: the latest version written
// by TeX, else the input. NULL if missing.
static const unsigned char *vfs_contents(struct vfs_entry *e, size_t *len,
                                         struct xbuffer *scratch)
{
  if (!e)
    return NULL;
  if (e->output)
  {
    *len = e->output->contents.len;
    return e->output->contents.data;
  }
  if (!e->input.data)
    return NULL;
  struct vfs_input *in = &e->input;
  if (in->suffix == 0)
  {
    *len = in->prefix;
    return in->data;
  }
  xbuffer_ensure(scratch, in->prefix + in->suffix);
  memcpy(scratch->data, in->data, in->prefix);
  memcpy(scratch->data + in->prefix, in->data + in->prefix + in->gap, in->suffix);
  *len = in->prefix + in->suffix;
  return scratch->data;
}

// An .aux file written by TeX (never looked up elsewhere)
static struct vfs_entry *aux_entry(const char *path)
{
  char buf[PATH_MAX];
  struct vfs_entry *e = xtable_find(&state.vfs, MK_KEY(root_path(path, buf, sizeof(buf))))->value;
  return e && e->output ? e : NULL;
}

// The lines of the .aux files BibTeX reads (\citation, \bibdata,
// \bibstyle), following \@input, appended to key. depth: of \@input.
static void bibtex_key(const char *path, struct xbuffer *key, int depth)
{
  size_t len;
  struct xbuffer scratch = {0};
  const unsigned char *data = vfs_contents(aux_entry(path), &len, &scratch);
  if (!data || depth > 20)
    return;
  static const char *commands[] = {"\\citation{", "\\bibdata{", "\\bibstyle{", "\\@input{"};
  for (size_t i = 0; i < len;)
  {
    size_t end = i;
    while (end < len && data[end] != '\n' && data[end] != '\r')
      end++;
    for (int c = 0; c < 4; c++)
    {
      size_t n = strlen(commands[c]);
      if (end - i < n || memcmp(data + i, commands[c], n) != 0)
        continue;
      xbuffer_ensure(key, key->len + end - i + 1);
      memcpy(key->data + key->len, data + i, end - i);
      key->len += end - i;
      key->data[key->len++] = '\n';
      if (c == 3)
      {
        // \@input{sub.aux}
        const unsigned char *close = memchr(data + i + n, '}', end - i - n);
        if (close)
        {
          char sub[PATH_MAX];
          snprintf(sub, sizeof(sub), "%.*s", (int)(close - (data + i + n)), data + i + n);
          bibtex_key(sub, key, depth + 1);
        }
      }
    }
    i = end + 1;
  }
  xbuffer_release(&scratch);
}

// The comma-separated names of a command of key (\bibdata{a,b}): calls f
// on each, stops at the first returning false.
static bool bibtex_names(struct xbuffer *key, const char *command,
                         bool (*f)(const char *name))
{
  size_t n = strlen(command);
  for (size_t i = 0; i < key->len;)
  {
    unsigned char *nl = memchr(key->data + i, '\n', key->len - i);
    size_t end = nl ? (size_t)(nl - key->data) : key->len;
    if (end - i > n && memcmp(key->data + i, command, n) == 0)
    {
      size_t p = i + n;
      while (p < end && key->data[p] != '}')
      {
        size_t q = p;
        while (q < end && key->data[q] != ',' && key->data[q] != '}')
          q++;
        char name[PATH_MAX];
        snprintf(name, sizeof(name), "%.*s", (int)(q - p), key->data + p);
        if (*name && !f(name))
          return false;
        p = q < end && key->data[q] == ',' ? q + 1 : q;
      }
    }
    i = end + 1;
  }
  return true;
}

static bool bib_found(const char *name)
{
  struct vfs_entry *e = open_reader(name, TTBC_FILE_FORMAT_BIB);
  if (!e)
  {
    fprintf(stderr, "BibTeX: database %s not found\n", name);
    bib.missing = true;
  }
  return e != NULL;
}

static bool bst_lookup(const char *name)
{
  open_reader(name, TTBC_FILE_FORMAT_BST);
  return true;
}

// The memory of a run of BibTeX (bibtex-bridge.h): a list of blocks, all
// freed after the run
struct bib_block {
  struct bib_block *prev, *next;
  max_align_t data[];
};
static struct bib_block bib_blocks = { &bib_blocks, &bib_blocks };

void *bibtex_malloc(size_t size)
{
  struct bib_block *b = malloc(sizeof(struct bib_block) + size);
  if (b == NULL)
    abort();
  b->next = bib_blocks.next;
  b->prev = &bib_blocks;
  b->next->prev = b;
  bib_blocks.next = b;
  return b->data;
}

void *bibtex_calloc(size_t nelem, size_t elsize)
{
  void *p = bibtex_malloc(nelem * elsize);
  memset(p, 0, nelem * elsize);
  return p;
}

void bibtex_free(void *p)
{
  if (!p)
    return;
  struct bib_block *b = (struct bib_block *)((char *)p - offsetof(struct bib_block, data));
  b->prev->next = b->next;
  b->next->prev = b->prev;
  free(b);
}

void *bibtex_realloc(void *p, size_t size)
{
  if (!p)
    return bibtex_malloc(size);
  struct bib_block *b = (struct bib_block *)((char *)p - offsetof(struct bib_block, data));
  struct bib_block *prev = b->prev, *next = b->next;
  b = realloc(b, sizeof(struct bib_block) + size);
  if (b == NULL)
    abort();
  prev->next = next->prev = b;
  return b->data;
}

void bibtex_free_all(void)
{
  while (bib_blocks.next != &bib_blocks)
    bibtex_free(bib_blocks.next->data);
}

// Reading files (handles in the memory of the run)
struct bib_input {
  const unsigned char *data;
  size_t len, offset;
};

// The entry point of BibTeX (bibtex_bindings.h, not included: its History
// has the names of tt_history_t, with the same values). Its bridge is
// Tectonic's, whose names are the compartment's here: bibtex.c is compiled
// with them renamed bibtex_* (retcon.mk), its handles void *.
typedef struct { int min_crossrefs; } BibtexConfig;
int tt_engine_bibtex_main(void *api, const BibtexConfig *config, const char *aux_name);

static jmp_buf bib_jmp;
jmp_buf *bibtex_engine_enter(void *api) { return &bib_jmp; }
void bibtex_engine_exit(void) {}

void *bibtex_input_open(const char *path, int format, int is_gz)
{
  struct vfs_entry *e = format == TTBC_FILE_FORMAT_TEX ? aux_entry(path) : open_reader(path, format);
  if (!e)
    return NULL;
  struct bib_input *in = bibtex_calloc(1, sizeof(struct bib_input));
  struct xbuffer scratch = {0};
  in->data = vfs_contents(e, &in->len, &scratch);
  if (scratch.data)
  {
    // (an edited file, in two parts: copied)
    unsigned char *copy = bibtex_malloc(in->len ? in->len : 1);
    memcpy(copy, in->data, in->len);
    in->data = copy;
    xbuffer_release(&scratch);
  }
  if (format == TTBC_FILE_FORMAT_BIB && !bib_read_by(e))
  {
    if (bib.read_count == bib.read_cap)
    {
      bib.read_cap = bib.read_cap ? bib.read_cap * 2 : 8;
      bib.reads = realloc(bib.reads, bib.read_cap * sizeof(*bib.reads));
      if (bib.reads == NULL)
        abort();
    }
    bib.reads[bib.read_count++] = e;
  }
  return in;
}

int bibtex_input_getc(void *handle)
{
  struct bib_input *in = handle;
  return in->offset < in->len ? in->data[in->offset++] : EOF;
}

int bibtex_input_close(void *handle)
{
  return 0;
}

// Writing: the .bbl and .blg, kept until BibTeX is over; the terminal
// output goes away (the .blg has it all)
static int bib_stdout;

void *bibtex_output_open(const char *path, int is_gz)
{
  if (bib.output_count == (int)(sizeof(bib.outputs) / sizeof(bib.outputs[0])))
    return NULL;
  struct bib_output *o = &bib.outputs[bib.output_count++];
  o->path = strdup(path);
  o->contents.len = 0;
  return o;
}

void *bibtex_output_open_stdout(void) { return &bib_stdout; }

size_t bibtex_output_write(void *handle, const char *data, size_t len)
{
  if (handle == &bib_stdout)
    return len;
  struct xbuffer *b = &((struct bib_output *)handle)->contents;
  xbuffer_ensure(b, b->len + len);
  memcpy(b->data + b->len, data, len);
  b->len += len;
  return len;
}

int bibtex_output_putc(void *handle, int c)
{
  char ch = c;
  bibtex_output_write(handle, &ch, 1);
  return c;
}

int bibtex_fprintf(void *handle, const char *format, ...)
{
  char buf[1024];
  va_list ap;
  va_start(ap, format);
  int n = vsnprintf(buf, sizeof(buf), format, ap);
  va_end(ap);
  if (n > 0)
    bibtex_output_write(handle, buf, n < (int)sizeof(buf) ? (size_t)n : sizeof(buf) - 1);
  return n;
}

int bibtex_output_close(void *handle) { return 0; }

// Contents as the base version of a file, as if written by a previous pass.
// Returns the cycle of the first read of what the run read instead,
// NO_CYCLE if it read nothing else.
static unsigned int install_base(const char *path, const unsigned char *data, size_t len)
{
  char buf[PATH_MAX];
  path = root_path(path, buf, sizeof(buf));
  struct xcell *cell = xtable_find(&state.vfs, MK_KEY(path));
  struct vfs_entry *e = cell->value;
  if (e == NULL)
  {
    cell->key.key = strdup(path);
    cell->value = e = calloc(1, sizeof(struct vfs_entry));
    if (e == NULL)
      abort();
    e->path = cell->key.key;
    xtable_increase_count(&state.vfs);
  }

  struct vfs_output **slot = &e->output;
  while (*slot && (*slot)->previous)
    slot = &(*slot)->previous;
  if (*slot && (*slot)->cycle != 0)
    slot = &(*slot)->previous;
  struct vfs_output *base = *slot;

  unsigned int read = NO_CYCLE;
  if (base)
  {
    if (base->contents.len == len && memcmp(base->contents.data, data, len) == 0)
      return NO_CYCLE;
    if (base->tracker.len > 0)
      read = base->tracker.entries[0].cycle;
  }
  else if (e->input.data)
  {
    struct vfs_input *in = &e->input;
    if (in->prefix + in->suffix == len &&
        memcmp(in->data, data, in->prefix) == 0 &&
        memcmp(in->data + in->prefix + in->gap, data + in->prefix, in->suffix) == 0)
      return NO_CYCLE;
    if (in->tracker.len > 0)
      read = in->tracker.entries[0].cycle;
  }
  else if (e->first_use)
    read = e->first_use - 1;

  if (!base)
  {
    base = calloc(1, sizeof(struct vfs_output));
    if (base == NULL)
      abort();
    *slot = base;
  }
  xbuffer_ensure(&base->contents, len);
  memcpy(base->contents.data, data, len);
  base->contents.len = len;
  return read;
}

// Runs BibTeX if needed: returns the cycle from which the run is invalid,
// NO_CYCLE if none
static unsigned int run_bibtex(void)
{
  if (!bib.aux_name)
    return NO_CYCLE;
  char aux[PATH_MAX];
  snprintf(aux, sizeof(aux), "%s.aux", bib.aux_name);

  struct xbuffer key = {0};
  bibtex_key(aux, &key, 0);
  bool same = key.len == bib.key.len && memcmp(key.data, bib.key.data, key.len) == 0;
  bool has_data = key.len && memmem(key.data, key.len, "\\bibdata{", 9);
  if ((same && !bib.dirty) || !has_data)
  {
    xbuffer_release(&key);
    return NO_CYCLE;
  }
  // The databases and the style, before (see above)
  bib.missing = false;
  if (!bibtex_names(&key, "\\bibdata{", bib_found))
  {
    xbuffer_release(&key);
    return NO_CYCLE;
  }
  bibtex_names(&key, "\\bibstyle{", bst_lookup);

  xbuffer_release(&bib.key);
  bib.key = key;
  bib.dirty = false;
  bib.read_count = 0;
  bib.output_count = 0;

  BibtexConfig config = { .min_crossrefs = 2 };
  int history = tt_engine_bibtex_main(NULL, &config, aux);
  fprintf(stderr, "BibTeX on %s: history %d\n", aux, (int)history);

  unsigned int invalid = NO_CYCLE;
  for (int i = 0; i < bib.output_count; i++)
  {
    struct bib_output *o = &bib.outputs[i];
    // A fatal error leaves the .bbl unfinished: the last one stays
    if (str_endswith(o->path, ".bbl") && history >= HISTORY_FATAL_ERROR)
      continue;
    unsigned int read = install_base(o->path, o->contents.data ? o->contents.data : (unsigned char *)"",
                                     o->contents.len);
    if (read < invalid)
      invalid = read;
    free(o->path);
    xbuffer_release(&o->contents);
  }
  bib.output_count = 0;
  return invalid;
}

// LaTeX-style convergence. When the document is finished, an output file
// read by the run may have been rewritten with different contents (.aux,
// .toc...). The final contents become the "base" version of the file (step
// 0, kept by rollbacks, as if written by a previous run), and the run is
// invalidated from the first read of the stale contents.
//
// A file looked up while missing and written later is stale from the
// lookup. Returns true if the run has to continue.

enum { MAX_PASSES = 4 };

// The passes, on or off: by default at the end of each run. The host may
// turn them off (tex_set_converge), then on until they settle (or reach
// MAX_PASSES): they turn off again, and tex_converge_settled counts that,
// for the host to tell. Turned on while the run is finished, they run at
// once.
static bool converge_on = true, converge_by_host = false, converge_now = false;
static int converge_settled_count = 0;

EMSCRIPTEN_KEEPALIVE
void tex_set_converge(int on)
{
  converge_by_host = true;
  converge_on = on != 0;
  converge_now = converge_on;
}

EMSCRIPTEN_KEEPALIVE
int tex_converge_settled(void)
{
  return converge_settled_count;
}

// The passes off, they turn on by themselves when the bibliography
// changes (tex_set_converge_bibliography)
static bool converge_bibliography = false;

EMSCRIPTEN_KEEPALIVE
void tex_set_converge_bibliography(int on)
{
  converge_bibliography = on != 0;
}

// Whether the passes are on (turned on by the host, or by a change of the
// bibliography)
EMSCRIPTEN_KEEPALIVE
int tex_converge_on(void)
{
  return converge_on;
}

static bool same_key(struct xbuffer *a, struct xbuffer *b)
{
  return a->len == b->len && memcmp(a->data, b->data, a->len) == 0;
}

// Whether the bibliography changed since BibTeX last ran (the citations,
// the style or the databases in the .aux files, or a database it read),
// once per change: a BibTeX that does not run (a database missing) does
// not start the passes again at each end of the run
static bool bib_changed(void)
{
  if (!bib.aux_name)
    return false;
  char aux[PATH_MAX];
  snprintf(aux, sizeof(aux), "%s.aux", bib.aux_name);
  struct xbuffer key = {0};
  bibtex_key(aux, &key, 0);
  bool has_data = key.len && memmem(key.data, key.len, "\\bibdata{", 9);
  bool changed = has_data && ((!same_key(&key, &bib.key) && !same_key(&key, &bib.asked)) || bib.dirty_unasked);
  if (changed)
  {
    xbuffer_release(&bib.asked);
    bib.asked = key;
    bib.dirty_unasked = false;
  }
  else
    xbuffer_release(&key);
  return changed;
}

static bool converge(void);

// The passes at the end of a run, if on (or turned on by a change of the
// bibliography): true if the run has to continue; settled (or given up),
// they turn off when the host turned them on
static bool converge_if_on(void)
{
  converge_now = false;
  if (!converge_on && converge_bibliography && converge_by_host && bib_changed())
    converge_on = true;
  if (!converge_on)
    return false;
  if (converge())
    return true;
  state.passes = 0;
  if (converge_by_host)
  {
    converge_on = false;
    converge_settled_count += 1;
  }
  return false;
}

static bool converge(void)
{
  // (the .bbl, if BibTeX ran: base version, compared to nothing below)
  unsigned int invalid = run_bibtex();

  for (struct xcell *c = xtable_first(&state.vfs); c;
       c = xtable_next(&state.vfs, c))
  {
    struct vfs_entry *e = c->value;
    if (!e || !e->output)
      continue;
#ifdef RETCON_LUATEX
    // The caches of luaotfload (TEXMFCACHE, see lkpse.c), written again by
    // each pass, their bytes not always the same: not the document's state
    if (strncmp(e->path, "luatex-cache/", 13) == 0)
      continue;
#endif

    struct vfs_output *last = e->output, *base = last;
    while (base->previous)
      base = base->previous;
    unsigned int read;
    if (base->cycle == 0)
    {
      // Read stale contents of the previous pass?
      if (base == last || base->tracker.len == 0)
        continue;
      if (base->contents.len == last->contents.len &&
          memcmp(base->contents.data, last->contents.data, last->contents.len) == 0)
        continue;
      read = base->tracker.entries[0].cycle;
    }
    else if (e->input.data)
    {
      // A file of the host rewritten with other contents: read before?
      struct vfs_input *in = &e->input;
      size_t n = in->prefix + in->suffix;
      if (n == last->contents.len &&
          memcmp(in->data, last->contents.data, in->prefix) == 0 &&
          memcmp(in->data + in->prefix + in->gap, last->contents.data + in->prefix, in->suffix) == 0)
        continue;
      read = in->tracker.len > 0 ? in->tracker.entries[0].cycle : NO_CYCLE;
      base = calloc(1, sizeof(struct vfs_output));
      if (base == NULL)
        abort();
      struct vfs_output *o = last;
      while (o->previous)
        o = o->previous;
      o->previous = base;
    }
    else
    {
      // Missing when looked up? Looked up during the step that opened it
      // for writing counts: \tableofcontents reads the .toc, then opens it.
      if (!e->first_use || e->first_use - 1 > base->cycle || e->generated)
        continue;
      read = e->first_use - 1;
      base = calloc(1, sizeof(struct vfs_output));
      if (base == NULL)
        abort();
      struct vfs_output *o = last;
      while (o->previous)
        o = o->previous;
      o->previous = base;
    }

    xbuffer_ensure(&base->contents, last->contents.len);
    memcpy(base->contents.data, last->contents.data, last->contents.len);
    base->contents.len = last->contents.len;
    // (and its shadow, the places of its text)
    xbuffer_ensure(&base->shadow, last->shadow.len);
    memcpy(base->shadow.data, last->shadow.data, last->shadow.len);
    base->shadow.len = last->shadow.len;
    base->shadow_tag = 0;

    // (not read: its next reads get the new version, no pass needed)
    if (read == NO_CYCLE)
      continue;
    fprintf(stderr, "Converging: %s changed, read at step %u\n", e->path, read);
    if (read < invalid)
      invalid = read;
  }

  if (invalid == NO_CYCLE)
    return false;

  if (state.passes >= MAX_PASSES)
  {
    fprintf(stderr, "Not converging after %d passes, giving up\n", state.passes);
    return false;
  }
  state.passes += 1;
  state.total_passes += 1;
  if (invalid < state.invalid_cycle)
    state.invalid_cycle = invalid;
  return true;
}

// Results of tex_start
enum { TEX_FAILED = 0, TEX_DONE = 1, TEX_RESTART = 2 };

#ifdef RETCON_LUATEX
// The command line of LuaTeX: the document with the format of the host, in
// XDV (the tags are operations of the DVI): LuaTeX's PDF mode, its drivers
// and \pdfextension, written as DVI with the specials of dvipdfmx (the
// renderer, and xdvipdfmx for the export); without stops on errors
static char *luatex_argv[8];
static int luatex_argc;

static void luatex_args(const char *jobname)
{
  static char *args[] = {"luatex", "--fmt=" LUATEX_FORMAT, "--output-format=xdv",
                         "--progname=lualatex", "--interaction=nonstopmode", NULL, NULL};
  free(args[5]);
  args[5] = strdup(jobname);
  memcpy(luatex_argv, args, sizeof args);
  luatex_argc = 6;
}
#endif

// A step of the compartment, resumed where it yielded
static int run_engine(void)
{
#ifdef RETCON_LUATEX
  // The options are parsed by getopt of libc, outside the compartment: its
  // state is not rolled back with it. 0 starts it again (glibc and musl),
  // for a run from the beginning; a resumed run has parsed them already.
  optind = 0;
  return luatex_main(luatex_argc, luatex_argv);
#else
  return tt_run_engine("xetex.fmt", state.jobname, state.document_time);
#endif
}

// The compartment exited: whether the run failed. LuaTeX always ends by
// exit (with the status 1 after errors): only a fatal error of the driver
// fails it.
static bool run_failed(void)
{
  int status;
#ifdef RETCON_LUATEX
  (void)status;
  return state.fatal != NULL;
#else
  return retcon_trail_exited(&status) || state.fatal;
#endif
}

static int drive(void);

// Run the document. In incremental mode (the host waits in POLL_DONE), the
// run continues after each change of the inputs and never returns unless
// the host stops it.
EMSCRIPTEN_KEEPALIVE
int tex_start(void *format_data, size_t format_length, const char *jobname, size_t document_time)
{
  // Kept for the restarts: the buffer of the host (alloc_buffer), not a copy
  state.format.data = format_data;
  state.format.length = format_length;
  state.jobname = strdup(jobname);
  state.document_time = document_time;

#ifdef RETCON_LUATEX
  luatex_args(jobname);
#else
  // No SyncTeX: the tags of the input clock place the glyphs exactly
  compartment_set_synctex_enabled(false);
  // \write18: latexminted (ttstub_shell_escape)
  compartment_set_shell_escape_enabled(true);
#endif

  mark_set(MARK_BEGIN_DOCUMENT, jobname);

  // TeX's \jobname: the name of the main file, without folder nor .tex
  {
    const char *base = strrchr(jobname, '/');
    // (TeX in the directory of the main file)
    tex_root[0] = '\0';
    if (base && jobname[0] != '/' && (size_t)(base - jobname) < sizeof(tex_root))
    {
      memcpy(tex_root, jobname, base - jobname);
      tex_root[base - jobname] = '\0';
    }
    base = base ? base + 1 : jobname;
    free(bib.aux_name);
    bib.aux_name = strdup(base);
    if (str_endswith(bib.aux_name, ".tex"))
      bib.aux_name[strlen(bib.aux_name) - 4] = '\0';
  }

  // Outputs start empty (the host may have outputs of a previous run)
  for (int chan = CHAN_DVI; chan <= CHAN_PROGRESS; chan++)
    if (chan != CHAN_UNUSED)
      post_output(chan, 0, NULL, 0, NULL, 0);

  // The diagnostics start with the most warnings reported ('L'): before the
  // first checkpoint, kept by every restart of the run
  state.bdiag.offset = 0;
  state.bdiag.bufpos = 0;
  state.problems = 0;
  state.run_work = 0;
  {
    int n = snprintf(scratch_buf, sizeof scratch_buf, "L%d", MAX_PROBLEMS);
    outbuf_write(&state.bdiag, CHAN_DIAG, scratch_buf, n);
    outbuf_putc(&state.bdiag, CHAN_DIAG, 0);
  }

  // The first checkpoint is the state before the run: a backtrack to it
  // restarts the run
  retcon_trail_attach(&outside);
  state.snapshot_count = 0;
  retcon_trail_checkpoint();
  retcon_trail_set_step_limit(state.step_limit);
  elapsed_ms();
  return drive();
}

// Kept for the protocol of the former driver: the compartment does not unwind
EMSCRIPTEN_KEEPALIVE
int tex_resume(void)
{
  return TEX_FAILED;
}

// Steps of about 10 ms
static void adapt_step_limit(int elapsed)
{
  if (elapsed < 5 && state.step_limit < 1000000)
    state.step_limit *= 2;
  else if (elapsed > 20 && state.step_limit > 16)
    state.step_limit /= 2;
  retcon_trail_set_step_limit(state.step_limit);
}

// The driver loop: run, take snapshots, poll, converge, wait for changes.
static int drive(void)
{
  printf("Running...\n");
  while (1)
  {
    state.cycle += 1;
    elapsed_ms();
    int r = run_engine();
    int elapsed = elapsed_ms();
    state.work_ms += elapsed;
    state.run_work += elapsed;
    if (heap_high() && retcon_trail_depth() > 0)
      memory_relieve("with the heap at its end");
    post_pending_error();
#ifdef RETCON_LUATEX
    post_errors();
#endif

    if (retcon_trail_is_suspended())
    {
      queries_step();
      adapt_step_limit(elapsed);
      if (state.cycle >= state.snapshot_at)
      {
        state.snapshot_at = NO_CYCLE;
        state.want_snapshot = true;
      }
      post_clock();
      if (state.page_done)
      {
        state.page_done = false;
        flush_output();
        if (host_poll(POLL_PAGE, state.pages))
          return TEX_FAILED;
      }
      if (state.want_snapshot && state.invalid_cycle == NO_CYCLE)
      {
        state.want_snapshot = false;
        if (getenv("KMAIN_VERBOSE"))
          fprintf(stderr, "Taking snapshot (step %d)\n", state.cycle);
        snapshot_push();
      }
      if (state.invalid_cycle == NO_CYCLE && host_poll(POLL_STEP, state.cycle))
        return TEX_FAILED;
    }
    else
    {
      flush_output();
      post_clock();
      queries_run_over();
      run_over = true;
      if (run_failed())
      {
        fprintf(stderr, "# Failed at step %d\n", state.cycle);
        host_fatal(state.fatal ? state.fatal : "the engine stopped");
        while (state.invalid_cycle == NO_CYCLE)
          if (host_poll(POLL_FAILED, state.cycle))
            return TEX_FAILED;
      }
      else
      {
        fprintf(stderr, "# Finished in %d steps (history %d); %d contexts, %d leaves\n", state.cycle, r,
                input_clock_call_count, input_clock_leaf_count);
        // Rerun if auxiliary files changed (the passes on), otherwise wait
        // for a change that invalidates part of the run, or the passes
        // turned on
        converge_if_on();
        while (state.invalid_cycle == NO_CYCLE)
        {
          if (host_poll(POLL_DONE, state.cycle))
            return TEX_DONE;
          if (converge_now && state.invalid_cycle == NO_CYCLE)
            converge_if_on();
        }
      }
    }

    run_over = false;
    if (state.invalid_cycle != NO_CYCLE && !rollback())
      return TEX_RESTART;
  }
}

#ifndef RETCON_WORKER

enum { DOCUMENT_TIME = 1704067200 };
_Static_assert(DOCUMENT_TIME == BUNDLE_TIME, "the caches deployed are made with the time of the bundle");

static void usage(void)
{
#ifdef FORMAT_GENERATION
  printf("Format generation: kxetex <format-file>\n");
#endif
  printf("Document generation: kxetex <format-file> <input.tex> [<version>...]\n");
  printf("  Each time the document is finished, the output is\n"
         "  saved to <input.tex>.<n>.xdv (and .out, .diag, .clock...) and the contents of <input.tex> are\n"
         "  replaced by the next version, continuing the run incrementally.\n"
         "  CURSOR=<offset> sets the cursor position in <input.tex> (CURSOR_FILE: in that file).\n"
         "  QUERIES=<file>: when the run is done, the queries of <file>, one per line\n"
         "  (KIND LINE COLUMN ARG, in <input.tex> or QUERY_FILE), answers on stdout.\n"
         "  ENGINE_STATS=1: the memory of the engine, at the end.\n"
         "  RANDOM_WALK=<n> [SEED=<s>]: after the first run, roll back <n> times\n"
         "  to a random step (taking a snapshot there) and check that the\n"
         "  output does not change.\n");
}

// Edit script of the test driver
static struct
{
  const char *input;
  char **versions;
  int count, next, run;

  // Random walk: output of the first run, remaining walks, failures
  struct xbuffer reference;
  int walks, failures, passes;
  unsigned int target;
} script;

// The outputs of a run: the document, the diagnostics and the clock, then
// the files written by TeX
static void collect_outputs(struct xbuffer *b)
{
  b->len = 0;
  static const enum output_channel channels[] = {CHAN_DVI, CHAN_DIAG, CHAN_CLOCK, CHAN_FILES, CHAN_CALLS};
  for (int i = 0; i < (int)(sizeof(channels) / sizeof(channels[0])); i++)
  {
    struct xbuffer *o = &native_output[channels[i]];
    xbuffer_ensure(b, b->len + o->len + 1);
    memcpy(b->data + b->len, o->data, o->len);
    b->len += o->len;
    b->data[b->len++] = 0;
  }
  for (struct xcell *c = xtable_first(&state.vfs); c;
       c = xtable_next(&state.vfs, c))
  {
    struct vfs_entry *e = c->value;
    if (!e || !e->output)
      continue;
    size_t n = strlen(e->path) + 1, len = e->output->contents.len;
    xbuffer_ensure(b, b->len + n + len);
    memcpy(b->data + b->len, e->path, n);
    memcpy(b->data + b->len + n, e->output->contents.data, len);
    b->len += n + len;
  }
}

// Random walk: compare with the outputs of the first run, then roll back
// to a random step. Returns false when the walk is over.
static bool random_walk(unsigned cycle)
{
  static struct xbuffer out;
  collect_outputs(&out);
  if (!script.reference.data)
  {
    xbuffer_ensure(&script.reference, out.len);
    memcpy(script.reference.data, out.data, out.len);
    script.reference.len = out.len;
    script.passes = state.total_passes;
  }
  else if (out.len != script.reference.len ||
           memcmp(out.data, script.reference.data, out.len) != 0)
  {
    fprintf(stderr, "# Random walk: output differs after rollback to step %u\n",
            script.target);
    script.failures += 1;
  }
  else if (state.total_passes != script.passes)
  {
    fprintf(stderr, "# Random walk: rerun needed after rollback to step %u\n",
            script.target);
    script.failures += 1;
    script.passes = state.total_passes;
  }
  else
    fprintf(stderr, "# Random walk: same output after rollback to step %u\n",
            script.target);

  if (script.walks == 0)
    return false;
  script.walks -= 1;
  script.target = 1 + (unsigned)rand() % cycle;
  state.invalid_cycle = script.target;
  state.snapshot_at = script.target;
  return true;
}

static void save_channel(enum output_channel chan, const char *ext, int run)
{
  char name[PATH_MAX];
  snprintf(name, sizeof(name), "%s.%d.%s", script.input, run, ext);
  FILE *f = fopen(name, "wb");
  if (!f)
    abort();
  fwrite(native_output[chan].data, 1, native_output[chan].len, f);
  fclose(f);
}

// QUERIES=FILE (tests): when the run is done, the queries of FILE, one per
// line ("KIND LINE COLUMN ARG", of the input file or of QUERY_FILE), each
// answered before the next one is asked; their answers on stdout ("query
// N: FIELD|FIELD...", and the time it waited)
static bool native_queries(int reason)
{
  static FILE *f;
  static int started, begun, pending = -1, n;
  static long waited;
  if (!started)
  {
    const char *path = getenv("QUERIES");
    started = 1;
    f = path ? fopen(path, "r") : NULL;
  }
  if (!f)
    return false;
  if (!begun)
  {
    if (reason != POLL_DONE)
      return false;
    begun = 1;
  }
  for (;;)
  {
    const unsigned char *a;
    if (pending >= 0)
    {
      a = tex_query_answer(pending);
      if (*(const uint32_t *)a == UINT32_MAX)
        return true;
      pending = -1;
      struct timespec ts;
      clock_gettime(CLOCK_MONOTONIC, &ts);
      printf("query %d: answered in %ld ms\n", n, ts.tv_sec * 1000 + ts.tv_nsec / 1000000 - waited);
    }
    else
    {
      char line[1024], arg[1024] = "";
      int kind, l, c;
      if (!fgets(line, sizeof line, f) || sscanf(line, "%d %d %d %1023[^\n]", &kind, &l, &c, arg) < 3)
      {
        fclose(f);
        f = NULL;
        return false;
      }
      n++;
      a = tex_query(kind, getenv("QUERY_FILE") ? getenv("QUERY_FILE") : script.input, l, c, arg, 0);
      if (*(const uint32_t *)a == UINT32_MAX)
      {
        pending = (int)((const uint32_t *)a)[1];
        printf("query %d: later (%d)\n", n, pending);
        struct timespec ts;
        clock_gettime(CLOCK_MONOTONIC, &ts);
        waited = ts.tv_sec * 1000 + ts.tv_nsec / 1000000;
        return true;
      }
    }
    uint32_t len = *(const uint32_t *)a;
    printf("query %d:", n);
    for (uint32_t i = 0; i < len; i++)
      putchar(a[4 + i] ? a[4 + i] : '|');
    putchar('\n');
    fflush(stdout);
  }
}

static int host_poll(int reason, unsigned cycle)
{
  if (native_queries(reason))
    return 0;
  if (reason == POLL_STEP || reason == POLL_PAGE)
    return 0;

  if (reason == POLL_DONE && script.walks >= 0 && random_walk(cycle))
    return 0;
  script.walks = -1;

  int run = script.run++;
  save_channel(CHAN_DVI, "xdv", run);
  save_channel(CHAN_OUT, "out", run);
  save_channel(CHAN_DIAG, "diag", run);
  save_channel(CHAN_CLOCK, "clock", run);
  save_channel(CHAN_FILES, "files", run);
  save_channel(CHAN_CALLS, "calls", run);
  // The files written by TeX (and BibTeX), into $TEXPRESSO_OUTPUTS (tests)
  const char *outdir = getenv("TEXPRESSO_OUTPUTS");
  for (struct xcell *c = outdir ? xtable_first(&state.vfs) : NULL; c;
       c = xtable_next(&state.vfs, c))
  {
    struct vfs_entry *e = c->value;
    if (!e || !e->output || strncmp(e->path, "bundle://", 9) == 0)
      continue;
    // (the files of directories with their / as %2F)
    char flat[PATH_MAX], *q = flat;
    for (const char *p = e->path; *p && q < flat + sizeof flat - 4; p++)
      q = *p == '/' ? stpcpy(q, "%2F") : (*q = *p, q + 1);
    *q = 0;
    char name[PATH_MAX];
    snprintf(name, sizeof(name), "%s/%s.%d", outdir, flat, run);
    FILE *o = fopen(name, "wb");
    if (!o)
      abort();
    fwrite(e->output->contents.data, 1, e->output->contents.len, o);
    fclose(o);
  }
  fprintf(stderr, "# %s at step %u: saved %s.%d.xdv (%d bytes)\n",
          reason == POLL_DONE ? "Done" : "Failed", cycle, script.input, run,
          (int)native_output[CHAN_DVI].len);
#ifdef __GLIBC__
  fprintf(stderr, "# Heap in use: %zu KiB\n", mallinfo2().uordblks / 1024);
#endif

  if (script.next == script.count)
    return 1;

  const char *version = script.versions[script.next++];
  FILE *f = fopen(version, "rb");
  if (!f)
  {
    fprintf(stderr, "Cannot read %s\n", version);
    abort();
  }
  struct xbuffer b = {0};
  char chunk[4096];
  size_t n;
  while ((n = fread(chunk, 1, sizeof(chunk), f)) > 0)
  {
    xbuffer_ensure(&b, b.len + n);
    memcpy(b.data + b.len, chunk, n);
    b.len += n;
  }
  fclose(f);
  fprintf(stderr, "# Edit: %s := %s\n", script.input, version);
  tex_set_file(script.input, b.data, b.len);
  xbuffer_release(&b);
  return 0;
}

int main(int argc, char **argv)
{
  if (argc < 2)
  {
    printf("Usage error: expecting a format file.\n");
    usage();
    return 1;
  }

  const char *format_file = argv[1];

#ifdef FORMAT_GENERATION
  if (argc == 2)
  {
    if (fs_lookup(format_file, "") != -1)
    {
      printf("Format file already exists. Aborting generation.");
      usage();
      return 2;
    }

#ifdef RETCON_LUATEX
    // lualatex.ini, its jobname the name of the format: the format is
    // written in the working directory. The documents are in XDV
    // (luatex_args): LaTeX's drivers are those of LuaTeX's PDF mode.
    // Through texpresso-lualatex.ini, texpresso-xdv.tex is put in the format
    // just before \dump (latex.ltx ends with it), once LaTeX is loaded: pgf's
    // resources in the page resources, so that each page ends at once (an
    // end of page waits while an object has no data yet; pgf fills its
    // objects at the end of the document otherwise).
    static const char ini[] =
      "% TeXpresso's LuaLaTeX format (rmain.c)\n"
      "\\catcode`\\{=1 \\catcode`\\}=2\n"
      "\\let\\texpressodump\\dump\n"
      "\\def\\dump{\\input texpresso-xdv.tex \\texpressodump}\n"
      "% (latex.ltx checks that its catcodes are those of initex)\n"
      "\\catcode`\\{=12 \\catcode`\\}=12\n"
      "\\input lualatex.ini\n";
    static const char xdv[] =
      "% pgf's resources in LuaTeX's XDV mode: in the page resources, inline,\n"
      "% instead of objects reserved and filled at the end of the document, so that\n"
      "% the end of a page is written at once (see commode's doc/luatex-xdv.md).\n"
      "% Not with l3pdfmanagement, which has its own (pdfmanagement-firstaid).\n"
      "\\makeatletter\n"
      "\\AddToHook{file/pgfrcs.sty/after}{%\n"
      "  \\IfPDFManagementActiveTF{}{%\n"
      "    \\def\\pgfutil@setuppdfresources{%\n"
      "      \\let\\pgf@sys@pgf@resource@list@extgs\\pgfutil@empty\n"
      "      \\let\\pgf@sys@pgf@resource@list@patterns\\pgfutil@empty\n"
      "      \\let\\pgf@sys@pgf@resource@list@colorspaces\\pgfutil@empty\n"
      "      \\def\\pgf@sys@pdf@possible@resources{%\n"
      "        /ColorSpace <<\\pgf@sys@pgf@resource@list@colorspaces>>\n"
      "        /Pattern <<\\pgf@sys@pgf@resource@list@patterns>>\n"
      "        /ExtGState <<\\pgf@sys@pgf@resource@list@extgs>>}%\n"
      "      \\let\\pgf@sys@pdf@check@resources\\relax\n"
      "      \\def\\pgf@sys@pdf@install@pageresources{%\n"
      "        {\\edef\\temp{\\pgf@sys@pdf@possible@resources}%\n"
      "         \\expandafter\\global\\expandafter\\pdfvariable pageresources\\expandafter{\\temp}}}%\n"
      "      \\pgf@sys@pdf@install@pageresources\n"
      "      \\def\\pgf@sys@addpdfresource@extgs@plain##1{%\n"
      "        \\xdef\\pgf@sys@pgf@resource@list@extgs{\\pgf@sys@pgf@resource@list@extgs\\space##1}%\n"
      "        \\pgf@sys@pdf@install@pageresources}%\n"
      "      \\def\\pgf@sys@addpdfresource@patterns@plain##1{%\n"
      "        \\xdef\\pgf@sys@pgf@resource@list@patterns{\\pgf@sys@pgf@resource@list@patterns\\space##1}%\n"
      "        \\pgf@sys@pdf@install@pageresources}%\n"
      "      \\def\\pgf@sys@addpdfresource@colorspaces@plain##1{%\n"
      "        \\xdef\\pgf@sys@pgf@resource@list@colorspaces{\\pgf@sys@pgf@resource@list@colorspaces\\space##1}%\n"
      "        \\pgf@sys@pdf@install@pageresources}}}}\n"
      "\\makeatother\n";
    {
      const char *base = strrchr(format_file, '/');
      base = base ? base + 1 : format_file;
      char job[PATH_MAX];
      snprintf(job, sizeof job, "--jobname=%.*s", (int)(strcspn(base, ".")), base);
      char *args[] = {"luatex", "-ini", "--progname=lualatex", "--interaction=nonstopmode",
                      job, "texpresso-lualatex.ini", NULL};
      tex_set_file("texpresso-lualatex.ini", ini, sizeof ini - 1);
      tex_set_file("texpresso-xdv.tex", xdv, sizeof xdv - 1);
      retcon_trail_set_step_limit(0);
      state.document_time = DOCUMENT_TIME;
      printf("Running...\n");
      do
        luatex_main(6, args);
      while (retcon_trail_is_suspended());
      flush_output();
      int status = 1;
      retcon_trail_exited(&status);
      // The terminal, and the log in JOB.log
      fwrite(native_output[CHAN_OUT].data, 1, native_output[CHAN_OUT].len, stdout);
      snprintf(job, sizeof job, "%.*s.log", (int)(strcspn(base, ".")), base);
      FILE *log = fopen(job, "wb");
      if (log)
      {
        fwrite(native_output[CHAN_LOG].data, 1, native_output[CHAN_LOG].len, log);
        fclose(log);
      }
      printf(status == 0 ? "Generated format.\n" : "Error during format generation (status %d).\n", status);
      return status == 0 ? 0 : 1;
    }
#else
    compartment_set_in_initex_mode(true);
    retcon_trail_set_step_limit(0);
    state.jobname = "xelatex.ini";
    printf("Running...\n");
    tt_history_t result;
    // resumed after the yields asked for snapshots, none taken here
    do
      result = tt_run_engine(format_file, "xelatex.ini", DOCUMENT_TIME);
    while (retcon_trail_is_suspended());
    flush_output();
    int status;
    // A fatal error ends the compartment call (_tt_abort)
    if (retcon_trail_exited(&status) || state.fatal)
      result = HISTORY_FATAL_ERROR;
    if (result == HISTORY_SPOTLESS)
      printf("Generated format.\n");
    else
      printf("Error during format generation (history %d).\n", result);
    return result == HISTORY_SPOTLESS ? 0 : 1;
#endif
  }
#endif

  if (argc >= 3)
  {
    const char *input_file = argv[2];
    script.input = input_file;
    script.versions = argv + 3;
    script.count = argc - 3;
    const char *limit = getenv("MEMORY_LIMIT_MB");
    if (limit)
      tex_set_memory_limit(atoi(limit));
    const char *cursor = getenv("CURSOR");
    if (cursor)
      tex_set_cursor(getenv("CURSOR_FILE") ? getenv("CURSOR_FILE") : input_file, atoi(cursor));
    const char *walks = getenv("RANDOM_WALK"), *seed = getenv("SEED");
    script.walks = walks ? atoi(walks) : -1;
    srand(seed ? atoi(seed) : 1);
    int index = fs_lookup(format_file, "");
    if (index == -1)
    {
      printf("Cannot find format file: %s\n", format_file);
      return 1;
    }

    size_t sz = fs_lookup_size();
    void *fmt = malloc(sz);
    fs_fetch(format_file, "", index, fmt, sz);

    printf("tex_start: %d\n", tex_start(fmt, sz, input_file, DOCUMENT_TIME));
    free(fmt);
    if (getenv("ENGINE_STATS"))
    {
      struct retcon_trail_memory m;
      retcon_trail_memory(&m);
      fprintf(stderr, "# arena %zu MB, footprint %zu MB, history %zu MB\n",
              m.arena >> 20, m.footprint >> 20, m.history >> 20);
    }

    // The complete document, with its postamble, for other DVI tools
    char name[PATH_MAX];
    snprintf(name, sizeof(name), "%s.xdv", input_file);
    FILE *f = fopen(name, "wb");
    if (f)
    {
      fwrite(native_output[CHAN_DVI].data, 1, native_output[CHAN_DVI].len, f);
      fclose(f);
    }

    if (script.failures)
      fprintf(stderr, "# Random walk: %d failures\n", script.failures);
    return script.failures ? 1 : 0;
  }

  usage();
  return 1;
}

#endif
