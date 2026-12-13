/* kpathsea for the LuaTeX compartment (RETCON_LUATEX): the functions of
   kpathsea that the compartment calls (primitives of commode), on the VFS of
   the driver instead of the trees of TeX Live. A file is looked up as the
   bridge looks up those of XeTeX (kpse_io_find_file in lio.c): the files of
   the user, then the bundle, flat; the paths of kpathsea are not searched.
   The variables of texmf.cnf have the values of this table, or none. Names
   are always accepted (the files written stay in the VFS).

   As in kpathsea, the strings returned are allocated with malloc: the
   compartment adopts or frees them (the gives of commode's luatex.trail). */

#define KPSE_COMPAT_API 1
#include <kpathsea/kpathsea.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

char *kpse_io_find_file(const char *name, int format, int must_exist);
char *kpse_io_readable_file(char *name);

kpathsea_instance kpse_def_inst;
kpathsea kpse_def = &kpse_def_inst;
const char *kpathsea_version_string = "kpathsea version 6.4.0 (TeXpresso)";

static string lk_strdup(const_string s)
{
  string d = strdup(s ? s : "");
  if (!d)
    abort();
  return d;
}

/* The variables */

static const char *const variables[][2] = {
  // the cache of luaotfload, in the VFS (made with the format)
  {"TEXMFCACHE", "luatex-cache"},
  {"TEXMFVAR", "luatex-cache"},
  {"TEXMFSYSVAR", "luatex-cache"},
  {"openout_any", "a"},
  {"openin_any", "a"},
  // the restricted shell escape, for extractbb and latexminted, which lio.c
  // answers (lio_popen, lio_system)
  {"shell_escape", "p"},
  {"shell_escape_commands", "extractbb,latexminted"},
  // the sizes of TeX Live's texmf.cnf
  {"buf_size", "200000"},
  {"dvi_buf_size", "16384"},
  {"error_line", "79"},
  {"half_error_line", "50"},
  {"max_print_line", "79"},
  {"hash_extra", "600000"},
  {"max_strings", "500000"},
  {"strings_free", "100"},
  {"max_in_open", "15"},
  {"nest_size", "1000"},
  {"param_size", "20000"},
  {"save_size", "200000"},
  {"stack_size", "10000"},
};

#include <stdbool.h>

static const char *variable(const char *var)
{
  for (size_t i = 0; i < sizeof variables / sizeof variables[0]; i++)
    if (strcmp(variables[i][0], var) == 0)
      return variables[i][1];
  if (getenv("LKPSE_VERBOSE"))
    fprintf(stderr, "kpathsea: no variable %s\n", var);
  return NULL;
}

string kpathsea_var_value(kpathsea kpse, const_string var)
{
  (void)kpse;
  const char *v = variable(var);
  return v ? lk_strdup(v) : NULL;
}

string kpse_var_value(const_string var)
{
  return kpathsea_var_value(kpse_def, var);
}

// $VAR and ${VAR} replaced by their values (none: empty)
string kpathsea_var_expand(kpathsea kpse, const_string src)
{
  (void)kpse;
  size_t cap = strlen(src) + 1, len = 0;
  string out = malloc(cap);
  if (!out)
    abort();
  for (const char *p = src; *p;)
  {
    const char *value = NULL;
    size_t skip = 1;
    if (*p == '$')
    {
      const char *a = p + 1, *b;
      bool brace = *a == '{';
      if (brace)
        a++;
      for (b = a; *b == '_' || (*b >= 'A' && *b <= 'Z') || (*b >= 'a' && *b <= 'z') || (*b >= '0' && *b <= '9'); b++)
        ;
      if (b > a && (!brace || *b == '}'))
      {
        char name[256];
        snprintf(name, sizeof name, "%.*s", (int)(b - a), a);
        value = variable(name);
        if (!value)
          value = "";
        skip = (b - p) + (brace ? 1 : 0);
      }
    }
    if (!value)
    {
      static char one[2];
      one[0] = *p;
      value = one;
    }
    size_t n = strlen(value);
    if (len + n + 1 > cap)
    {
      cap = 2 * (len + n + 1);
      out = realloc(out, cap);
      if (!out)
        abort();
    }
    memcpy(out + len, value, n);
    len += n;
    p += skip;
  }
  out[len] = 0;
  return out;
}

string kpse_var_expand(const_string src)
{
  return kpathsea_var_expand(kpse_def, src);
}

string kpathsea_path_expand(kpathsea kpse, const_string path)
{
  return kpathsea_var_expand(kpse, path);
}

string kpse_path_expand(const_string path)
{
  return kpathsea_path_expand(kpse_def, path);
}

string kpathsea_brace_expand(kpathsea kpse, const_string path)
{
  return kpathsea_var_expand(kpse, path);
}

string kpse_brace_expand(const_string path)
{
  return kpathsea_brace_expand(kpse_def, path);
}

/* Lookups */

string *kpathsea_find_file_generic(kpathsea kpse, const_string name, kpse_file_format_type format,
                                   boolean must_exist, boolean all)
{
  (void)kpse; (void)all;
  string *list = calloc(2, sizeof *list);
  if (!list)
    abort();
  list[0] = kpse_io_find_file(name, format, must_exist);
  return list;
}

// (the paths given are not searched: the names are looked up)
string kpathsea_path_search(kpathsea kpse, const_string path, const_string name, boolean must_exist)
{
  (void)kpse; (void)path;
  return kpse_io_find_file(name, -1, must_exist);
}

string *kpathsea_all_path_search(kpathsea kpse, const_string path, const_string name)
{
  (void)path;
  return kpathsea_find_file_generic(kpse, name, -1, true, true);
}

string kpathsea_readable_file(kpathsea kpse, string name)
{
  (void)kpse;
  return kpse_io_readable_file(name);
}

// No bitmap fonts
string kpathsea_find_glyph(kpathsea kpse, const_string font_name, unsigned dpi,
                           kpse_file_format_type format, kpse_glyph_file_type *glyph_file)
{
  (void)kpse; (void)font_name; (void)dpi; (void)format; (void)glyph_file;
  return NULL;
}

string kpse_find_glyph(const_string font_name, unsigned dpi, kpse_file_format_type format,
                       kpse_glyph_file_type *glyph_file)
{
  return kpathsea_find_glyph(kpse_def, font_name, dpi, format, glyph_file);
}

// The path of each format: the root (kpse.show_path, for luaotfload)
const_string kpathsea_init_format(kpathsea kpse, kpse_file_format_type format)
{
  if (format >= 0 && format < kpse_last_format && !kpse->format_info[format].path)
  {
    // the fonts, in their directory (LIO_FONTS of rmain.c)
    bool font = format == kpse_opentype_format || format == kpse_truetype_format ||
                format == kpse_type1_format || format == kpse_afm_format;
    kpse->format_info[format].path = font ? "/fonts" : ".";
    kpse->format_info[format].type = "";
  }
  return ".";
}

const_string kpse_init_format(kpse_file_format_type format)
{
  return kpathsea_init_format(kpse_def, format);
}

/* Names */

boolean kpathsea_in_name_ok(kpathsea kpse, const_string fname) { (void)kpse; (void)fname; return true; }
boolean kpathsea_in_name_ok_silent_extended(kpathsea kpse, const_string fname) { (void)kpse; (void)fname; return true; }
boolean kpathsea_out_name_ok(kpathsea kpse, const_string fname) { (void)kpse; (void)fname; return true; }
boolean kpathsea_out_name_ok_silent_extended(kpathsea kpse, const_string fname) { (void)kpse; (void)fname; return true; }
boolean kpse_in_name_ok(const_string fname) { (void)fname; return true; }
boolean kpse_in_name_ok_silent_extended(const_string fname) { (void)fname; return true; }
boolean kpse_out_name_ok(const_string fname) { (void)fname; return true; }
boolean kpse_out_name_ok_silent_extended(const_string fname) { (void)fname; return true; }

boolean kpse_absolute_p(const_string filename, boolean relative_ok)
{
  if (filename[0] == '/')
    return true;
  return relative_ok && filename[0] == '.' &&
         (filename[1] == '/' || (filename[1] == '.' && filename[2] == '/'));
}

/* The instance */

kpathsea kpathsea_new(void)
{
  kpathsea k = calloc(1, sizeof *k);
  if (!k)
    abort();
  return k;
}

void kpathsea_finish(kpathsea kpse)
{
  if (kpse != kpse_def)
    free(kpse);
}

void kpathsea_set_program_name(kpathsea kpse, const_string argv0, const_string progname)
{
  kpse->invocation_name = lk_strdup(argv0);
  kpse->invocation_short_name = lk_strdup(xbasename(argv0));
  kpse->program_name = lk_strdup(progname ? progname : kpse->invocation_short_name);
}

void kpse_set_program_name(const_string argv0, const_string progname)
{
  kpathsea_set_program_name(kpse_def, argv0, progname);
}

void kpse_reset_program_name(const_string progname)
{
  kpse_def->program_name = lk_strdup(progname);
}

string kpse_program_basename(const_string argv0)
{
  string s = lk_strdup(xbasename(argv0));
  char *dot = strrchr(s, '.');
  if (dot && dot != s)
    *dot = 0;
  return s;
}

string kpse_selfdir(const_string argv0)
{
  (void)argv0;
  return lk_strdup(".");
}

void kpathsea_init_prog(kpathsea kpse, const_string prefix, unsigned dpi, const_string mode, const_string fallback)
{
  (void)kpse; (void)prefix; (void)dpi; (void)mode; (void)fallback;
}

void kpse_init_prog(const_string prefix, unsigned dpi, const_string mode, const_string fallback)
{
  kpathsea_init_prog(kpse_def, prefix, dpi, mode, fallback);
}

void kpathsea_maketex_option(kpathsea kpse, const_string fmtname, boolean value) { (void)kpse; (void)fmtname; (void)value; }
void kpse_maketex_option(const_string fmtname, boolean value) { (void)fmtname; (void)value; }
void kpathsea_cnf_line_env_progname(kpathsea kpse, string l) { (void)kpse; (void)l; }
void kpse_set_program_enabled(kpse_file_format_type fmt, boolean value, kpse_src_type level)
{
  (void)fmt; (void)value; (void)level;
}

/* Bitmap resolutions (kpathsea's tex-glyph.c and tex-make.c) */

boolean kpse_bitmap_tolerance(double dpi1, double dpi2)
{
  unsigned tolerance = (unsigned)(dpi2 / 500.0) + 1;
  unsigned lower = dpi2 - tolerance < 0 ? 0 : (unsigned)(dpi2 - tolerance);
  return lower <= dpi1 && dpi1 <= dpi2 + tolerance;
}

unsigned kpse_magstep_fix(unsigned dpi, unsigned bdpi, int *m_ret)
{
  if (m_ret)
    *m_ret = 0;
  (void)bdpi;
  return dpi;
}

/* The utilities of kpathsea's library */

string concat(const_string s1, const_string s2)
{
  size_t a = strlen(s1), b = strlen(s2);
  string s = malloc(a + b + 1);
  if (!s)
    abort();
  memcpy(s, s1, a);
  memcpy(s + a, s2, b + 1);
  return s;
}

string concat3(const_string s1, const_string s2, const_string s3)
{
  string t = concat(s1, s2 ? s2 : "");
  string s = concat(t, s3 ? s3 : "");
  free(t);
  return s;
}

const_string xbasename(const_string name)
{
  const char *b = strrchr(name, '/');
  return b ? b + 1 : name;
}

string xdirname(const_string name)
{
  const char *b = strrchr(name, '/');
  if (!b)
    return lk_strdup(".");
  if (b == name)
    return lk_strdup("/");
  return strndup(name, b - name);
}

const_string find_suffix(const_string name)
{
  const char *dot = strrchr(name, '.');
  return dot && !strchr(dot, '/') ? dot + 1 : NULL;
}

string remove_suffix(const_string name)
{
  const char *suffix = find_suffix(name);
  return suffix ? strndup(name, suffix - 1 - name) : lk_strdup(name);
}

// The working directory: the root of the files of the user
string xgetcwd(void)
{
  return lk_strdup(".");
}

void xputenv(const_string var, const_string value)
{
  (void)var; (void)value;
}

void str_list_add(str_list_type *l, string s)
{
  STR_LIST_LENGTH(*l)++;
  STR_LIST(*l) = realloc(STR_LIST(*l), STR_LIST_LENGTH(*l) * sizeof(string));
  if (!STR_LIST(*l))
    abort();
  STR_LIST_LAST_ELT(*l) = s;
}

// Directories: the root of the user's files, and the cache
boolean dir_p(string fn)
{
  return strcmp(fn, ".") == 0 || strcmp(fn, "./") == 0 || strncmp(fn, "luatex-cache", 12) == 0;
}
