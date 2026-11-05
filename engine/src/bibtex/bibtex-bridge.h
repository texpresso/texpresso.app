/* The I/O of BibTeX (bibtex.c, from Tectonic): the names of Tectonic's
 * core bridge, implemented by the frontend (dmain.c) on its files. */

#ifndef BIBTEX_BRIDGE_H
#define BIBTEX_BRIDGE_H

#include <setjmp.h>
#include "tectonic_bridge_core.h"

typedef tt_file_format ttbc_file_format;
#define TTBC_FILE_FORMAT_TEX TT_FILE_FORMAT_TEX
#define TTBC_FILE_FORMAT_BIB TT_FILE_FORMAT_BIB
#define TTBC_FILE_FORMAT_BST TT_FILE_FORMAT_BST

typedef void *rust_input_handle_t;
typedef void *rust_output_handle_t;
typedef void ttbc_state_t;

jmp_buf *ttbc_global_engine_enter(ttbc_state_t *api);
void ttbc_global_engine_exit(void);

rust_input_handle_t ttstub_input_open(const char *path, ttbc_file_format format, int is_gz);
int ttstub_input_getc(rust_input_handle_t handle);
int ttstub_input_close(rust_input_handle_t handle);

rust_output_handle_t ttstub_output_open(const char *path, int is_gz);
rust_output_handle_t ttstub_output_open_stdout(void);
int ttstub_output_putc(rust_output_handle_t handle, int c);
size_t ttstub_output_write(rust_output_handle_t handle, const char *data, size_t len);
PRINTF_FUNC(2,3) int ttstub_fprintf(rust_output_handle_t handle, const char *format, ...);
int ttstub_output_close(rust_output_handle_t handle);

/* Memory of a run of BibTeX, all freed after it by bibtex_free_all (so
 * that runs do not accumulate what each leaves allocated) */
void *bibtex_malloc(size_t size);
void *bibtex_calloc(size_t nelem, size_t elsize);
void *bibtex_realloc(void *p, size_t size);
void bibtex_free(void *p);
void bibtex_free_all(void);

#ifdef BIBTEX_ARENA
#define xmalloc bibtex_malloc
#define xcalloc bibtex_calloc
#define xrealloc bibtex_realloc
#define free bibtex_free
#endif

#endif
