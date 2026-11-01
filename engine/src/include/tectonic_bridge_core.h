/* Copyright 2016-2020 the Tectonic Project
 * Licensed under the MIT License.
*/

/* This header should (eventually ...) be included first in all of Tectonic's
 * C/C++ files. It essentially concerns itself with defining basic types and
 * portability.
 */

#ifndef TECTONIC_CORE_BRIDGE_H
#define TECTONIC_CORE_BRIDGE_H

/* High-level defines */

#define _DARWIN_USE_64_BIT_INODE 1

/* Some versions of g++ do not define PRId64 and friends unless we #define
 * this before including inttypes.h. This was apparently an idea that was
 * proposed for C++11 but didn't make it into the final standard. */
#define __STDC_FORMAT_MACROS

/* Universal headers */

#include <assert.h>
#include <ctype.h>
#include <float.h>
#include <inttypes.h>
#include <limits.h>
#include <math.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <time.h> /* time_t */

/* Convenience for C++: this way Emacs doesn't try to indent the prototypes,
 * which I find annoying. */

#ifdef __cplusplus
#define BEGIN_EXTERN_C extern "C" {
#define END_EXTERN_C }
#else
#define BEGIN_EXTERN_C
#define END_EXTERN_C
#endif

/* Portability: NORETURN annotation */

#if defined __GNUC__ && __GNUC__ >= 3
#define NORETURN __attribute__((__noreturn__))
#else
#define NORETURN
#endif

/* Portability: annotations to validate args of printf-like functions */

#if defined __GNUC__ && __GNUC__ >= 3
#define PRINTF_FUNC(ifmt,iarg) __attribute__((format(printf, ifmt, iarg)))
#else
#define PRINTF_FUNC(ifmt,iarg)
#endif

/* Portability: inline annotation */

#ifdef _MSC_VER
# ifndef __cplusplus
#  define inline __inline
# endif
#endif

/* Portability: MSVC variations on various common functions */

#ifdef _MSC_VER
# define strcasecmp _stricmp
# define strncasecmp _strnicmp
# if defined(_VC_CRT_MAJOR_VERSION) && _VC_CRT_MAJOR_VERSION < 14
#  define snprintf _snprintf
#  define strtoll _strtoi64
# endif
#endif

/* Portability: ssize_t
 *
 * On Unix, sys/types.h gives ssize_t. On MSVC we need to do the following:
 */

#if defined(_MSC_VER)
#include <BaseTsd.h>
typedef SSIZE_T ssize_t;
#endif

/* Portability: M_PI
 *
 * MSVC doesn't always define it. Based on research, sometimes #defining
 * _USE_MATH_DEFINES should fix the problem, but it's not clear if that
 * *always* works in all versions, and it's easy to cut to the heart of the
 * matter:
 */

#ifndef M_PI
# define M_PI 3.14159265358979
#endif

/* Portability: printf format arguments for various non-core types.
 *
 * <inttypes.h> ought to define these for most types. We use a custom one for
 * size_t since older MSVC doesn't provide %z.
 */

#ifndef PRId64
# if defined(SIZEOF_LONG)
#  if SIZEOF_LONG == 8
#   define PRId64 "ld"
#  else
#   define PRId64 "lld"
#  endif
# elif defined(_WIN32)
#  define PRId64 "I64d"
# else
#  error "unhandled compiler/platform for PRId64 definition"
# endif
#endif

#ifndef PRIdPTR
# define PRIdPTR "ld"
#endif
#ifndef PRIxPTR
# define PRIxPTR "lx"
#endif

#ifdef _WIN32
# define PRIuZ "Iu"
# define PRIXZ "IX"
#else
# define PRIuZ "zu"
# define PRIXZ "zX"
#endif

/* Now, extra definitions implemented in C */

BEGIN_EXTERN_C

/**
 * Different types of files that can be opened by TeX engines
 *
 * This enumeration is used to guess filename extensions to try when looking
 * for a file to open.
 *
 */
typedef enum
{
  /**
   * An Adobe Font Metrics file.
   */
  TT_FILE_FORMAT_AFM = 4,
  /**
   * A BibTeX bibliography data file.
   */
  TT_FILE_FORMAT_BIB = 6,
  /**
   * A BibTeX style file.
   */
  TT_FILE_FORMAT_BST = 7,
  /**
   * A character map data file.
   */
  TT_FILE_FORMAT_CMAP = 45,
  /**
   * A configuration file.
   */
  TT_FILE_FORMAT_CNF = 8,
  /**
   * An encoding data file.
   */
  TT_FILE_FORMAT_ENC = 44,
  /**
   * A TeX "format" file.
   */
  TT_FILE_FORMAT_FORMAT = 10,
  /**
   * A font-map file.
   */
  TT_FILE_FORMAT_FONT_MAP = 11,
  /**
   * A miscellaneous font file.
   */
  TT_FILE_FORMAT_MISC_FONTS = 41,
  /**
   * An OFM font metrics file.
   */
  TT_FILE_FORMAT_OFM = 20,
  /**
   * An OpenType font file.
   */
  TT_FILE_FORMAT_OPEN_TYPE = 47,
  /**
   * An OVF file.
   */
  TT_FILE_FORMAT_OVF = 23,
  /**
   * An image file.
   */
  TT_FILE_FORMAT_PICT = 25,
  /**
   * A PK font file.
   */
  TT_FILE_FORMAT_PK = 1,
  /**
   * A general program data file.
   */
  TT_FILE_FORMAT_PROGRAM_DATA = 39,
  /**
   * An SFD file.
   */
  TT_FILE_FORMAT_SFD = 46,
  /**
   * The Tectonic primary input file.
   */
  TT_FILE_FORMAT_TECTONIC_PRIMARY = 59,
  /**
   * A TeX language file.
   */
  TT_FILE_FORMAT_TEX = 26,
  /**
   * A TeX PostScript header file.
   */
  TT_FILE_FORMAT_TEX_PS_HEADER = 30,
  /**
   * A TeX Font Metrics file.
   */
  TT_FILE_FORMAT_TFM = 3,
  /**
   * A TrueType font file.
   */
  TT_FILE_FORMAT_TRUE_TYPE = 36,
  /**
   * A Type1 font file.
   */
  TT_FILE_FORMAT_TYPE1 = 32,
  /**
   * A Virtual Font file.
   */
  TT_FILE_FORMAT_VF = 33,
} tt_file_format;

/* Generic memory management wrappers used widely in the original code. */

static inline char *xstrdup(const char *s) { return strdup(s); }
static inline void *xmalloc(size_t size) { return malloc(size); }
static inline void *xrealloc(void *old, size_t size)
{
  return realloc(old, size);
}
static inline void *xcalloc(size_t nelem, size_t elsize)
{
  return calloc(nelem, elsize);
}

/* Generic string utilities used widely in the original code. */

#ifndef isblank
#define isblank(c) ((c) == ' ' || (c) == '\t')
#endif
#define ISBLANK(c) (isascii(c) && isblank((unsigned char)c))

/* Note that we explicitly do *not* change this on Windows. For maximum
 * portability, we should probably accept *either* forward or backward slashes
 * as directory separators. */
#define IS_DIR_SEP(ch) ((ch) == '/')

static inline bool streq_ptr(const char *s1, const char *s2)
{
  if (s1 && s2)
    return strcmp(s1, s2) == 0;
  return false;
}

static inline const char *strstartswith(const char *s, const char *prefix)
{
  size_t length;

  length = strlen(prefix);
  if (strncmp(s, prefix, length) == 0)
    return s + length;
  return NULL;
}

/* Bridge API helpers using C library functions */

PRINTF_FUNC(2,3) void tt_diag_printf(void *ctx, const char *format, ...);
PRINTF_FUNC(2,0) void tt_diag_vprintf(void *ctx, const char *format, va_list ap);

/* Wrappers that use our global state variables: a global handle to the bridge
 * state, and a global jmp_buf longjmp() buffer for error handling.
 *
 * The naming here is a bit haphazard, for historical reasons.
 *
 * The global state APIs **must* be used in this way:
 *
 * ```
 * int myentrypoint(const tt_state_t *api)
 * {
 *     if (setjmp(*tt_global_engine_enter(api))) {
 *         tt_global_engine_exit();
 *         return MY_FATAL_ABORT_CODE;
 *     }
 *
 *     my_result_code = my_main_implementation();
 *     tt_global_engine_exit();
 *     return my_result_code;
 * }
 * ```
 *
 * They are based on setjmp/longjmp to catch fatal error conditions so you have
 * to understand how those functions work.
 */

NORETURN PRINTF_FUNC(2,3) void tt_abort(void *ctx, const char *format, ...);

PRINTF_FUNC(2,3) void tt_issue_warning(void *ctx, const char *format, ...);
PRINTF_FUNC(2,3) void tt_issue_error(void *ctx, const char *format, ...);

void tt_diag_finish(void *ctx);

typedef struct tt_input_handle_t tt_input_handle_t;

// Specialized input functions

enum tt_read_kind
{
  TT_READ_KIND_INPUT, // Files opened for \input
  TT_READ_KIND_READ,  // Files opened for reading
  TT_READ_KIND_COUNT
};

enum {TT_READ_FILE_COUNT = 16};
typedef uint8_t tt_read_file_id;

char *tt_read_open(void *ctx, enum tt_read_kind kind, tt_read_file_id file_id,
                   const char *path, tt_file_format file_fmt,
                   uint8_t first_bytes[4]);

void tt_read_close(enum tt_read_kind kind, tt_read_file_id file_id);

int tt_read_getc(void *ctx, enum tt_read_kind kind, tt_read_file_id file_id);
void tt_read_ungetc(enum tt_read_kind kind, tt_read_file_id file_id);

// Specialized output functions

// Standard output
void tt_stdout_putc(void *ctx, int c);
void tt_stdout_write(void *ctx, const void *data, size_t len);
void tt_stdout_flush(void *ctx);

// Log file
void tt_logfile_open(void *ctx, const char *name);
void tt_logfile_close(void *ctx);
void tt_logfile_putc(void *ctx, int c);

// Synctex file
void tt_synctex_open(void *ctx);
void tt_synctex_close(void *ctx);
PRINTF_FUNC(2,3) int tt_synctex_printf(void *ctx, const char *format, ...);

// Document file
bool tt_document_open(void *ctx, const char *name);
bool tt_document_close(void *ctx);
ssize_t tt_document_write(void *ctx, const void *data, size_t len);
void tt_document_flush(void *ctx);
// A page was shipped out: all its outputs (XDV, SyncTeX, log) are written
void tt_page_done(void *ctx);

// Auxiliary files
typedef uint8_t tt_write_file_id;
enum { TT_WRITE_FILE_COUNT = 16 };
bool tt_write_open(void *ctx, tt_write_file_id file_id, const char *path);
void tt_write_close(void *ctx, tt_write_file_id file_id);
void tt_write_putc(void *ctx, tt_write_file_id file_id, int c);

// Format output
#ifdef FORMAT_GENERATION
bool tt_oformat_open(void *ctx, const char *name);
bool tt_oformat_close(void *ctx);
ssize_t tt_oformat_write(void *ctx, const void *data, size_t len);
#endif

// Format input
bool tt_iformat_open(void *ctx, const char *name);
bool tt_iformat_close(void *ctx);
ssize_t tt_iformat_read(void *ctx, void *data, size_t len);

tt_input_handle_t *tt_input_open(void *ctx, char const *path, tt_file_format format);
size_t tt_input_get_size(void *ctx, tt_input_handle_t *handle);
time_t tt_input_get_mtime(void *ctx, tt_input_handle_t *handle);
size_t tt_input_seek(void *ctx, tt_input_handle_t *handle, ssize_t offset, int whence);
ssize_t tt_input_read(void *ctx, tt_input_handle_t *handle, char *data, size_t len);
int tt_input_getc(void *ctx, tt_input_handle_t *handle);
void tt_input_ungetc(void *ctx, tt_input_handle_t *handle, int ch);
int tt_input_close(void *ctx, tt_input_handle_t *handle);

// Misc

bool tt_pic_get_cached_bounds(void *ctx, const char *name, int type, int page, float bounds[4]);
void tt_pic_set_cached_bounds(void *ctx, const char *name, int type, int page, float bounds[4]);

bool tt_get_file_md5(void *ctx, char const *path, char *digest);

int tt_shell_escape(void *ctx, const unsigned short *cmd, size_t len);

int tt_poll(void);

/**
 * Calculate the MD5 digest of a block of binary data.
 *
 * This actually doesn't rely on the state and isn't really I/O, but we also
 * have a get-file-MD5 routine so it's convenient to have this here.
 *
 * # Safety
 *
 * This function is unsafe because it dereferences raw pointers from C.
 */
bool tt_get_data_md5(void *ctx, const uint8_t *data, size_t len, uint8_t *digest);

/**
 * Create a new diagnostic that will be reported as a warning.
 */
void tt_diag_begin_warning(void *ctx);

/**
 * Create a new diagnostic that will be reported as an error.
 */
void tt_diag_begin_error(void *ctx);

/**
 * Append text to a diagnostic.
 *
 * # Safety
 *
 * This function is unsafe because it accepts a raw C string.
 */
void tt_diag_append(void *ctx, const char *text);

END_EXTERN_C

#endif /* not TECTONIC_CORE_BRIDGE_H */
