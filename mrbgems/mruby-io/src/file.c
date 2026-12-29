/*
** file.c - File class
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/io.h>
#include <mruby/error.h>
#include <mruby/internal.h>
#include "io_hal.h"

#include <sys/types.h>

#include <errno.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

/* Every file operation goes through the HAL, so what a platform is asked for
   here is the spelling of a path and the numbers File::Constants publishes. */
#if defined(_WIN32)
  #define NULL_FILE "NUL"
  #define MAXPATHLEN 1024
 #if !defined(PATH_MAX)
  #define PATH_MAX _MAX_PATH
 #endif
#else
  #define NULL_FILE "/dev/null"
  #include <sys/file.h>   /* LOCK_* */
  #include <sys/param.h>  /* MAXPATHLEN */
#endif

/* A host that names struct stat's time fields with macros (st_atime for
   st_atim.tv_sec, as glibc does) would rewrite the same field names on
   mrb_io_stat, whose own are plain members.  Undone after the last system
   header, so that a header included above is free to define them. */
#ifdef st_atime
#undef st_atime
#endif
#ifdef st_mtime
#undef st_mtime
#endif
#ifdef st_ctime
#undef st_ctime
#endif

#define FILE_SEPARATOR "/"

#if defined(_WIN32)
  #define PATH_SEPARATOR ";"
  #define FILE_ALT_SEPARATOR "\\"
  #define DIRSEP_P(ch) (((ch) == '/') | ((ch) == '\\'))
  #define VOLSEP_P(ch) ((ch) == ':')
  #define UNC_PATH_P(path) (DIRSEP_P((path)[0]) && DIRSEP_P((path)[1]))
  #define DRIVE_LETTER_P(path) (((size_t)(((path)[0]) | 0x20) - 'a' <= (size_t)'z' - 'a') && (path)[1] == ':')
  #define DRIVE_EQUAL_P(x, y) (((x)[0] | 0x20) == ((y)[0] | 0x20))
#else
  #define PATH_SEPARATOR ":"
  #define DIRSEP_P(ch) ((ch) == '/')
#endif

/* Use HAL lock constants */
#ifndef LOCK_SH
#define LOCK_SH MRB_IO_LOCK_SH
#endif
#ifndef LOCK_EX
#define LOCK_EX MRB_IO_LOCK_EX
#endif
#ifndef LOCK_NB
#define LOCK_NB MRB_IO_LOCK_NB
#endif
#ifndef LOCK_UN
#define LOCK_UN MRB_IO_LOCK_UN
#endif

mrb_value
mrb_io_path(mrb_state *mrb, mrb_value path)
{
  if (!mrb_string_p(path) && mrb_respond_to(mrb, path, MRB_SYM(to_path))) {
    path = mrb_funcall_argv(mrb, path, MRB_SYM(to_path), 0, NULL);
  }
  mrb_ensure_string_type(mrb, path);
  return path;
}

/*
 * call-seq:
 *   File.umask([mask]) -> integer
 *
 * Returns the current umask value for this process. If the optional
 * `mask` argument is given, set the umask to that value and return
 * the previous value.
 *
 *   File.umask(0006)   #=> 18
 *   File.umask         #=> 6
 */
static mrb_value
mrb_file_s_umask(mrb_state *mrb, mrb_value klass)
{
  mrb_int mask, omask;

  if (mrb_get_args(mrb, "|i", &mask) == 0) {
    omask = mrb_hal_io_umask(mrb, -1);
  }
  else {
    omask = mrb_hal_io_umask(mrb, mask);
  }
  return mrb_fixnum_value(omask);
}

/*
 * call-seq:
 *   File.delete(file_name, ...) -> integer
 *   File.unlink(file_name, ...) -> integer
 *
 * Deletes the named file(s). Returns the number of files deleted.
 *
 *   File.delete("a.txt", "b.txt") #=> 2
 */
static mrb_value
mrb_file_s_unlink(mrb_state *mrb, mrb_value obj)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  for (int i = 0; i < argc; i++) {
    mrb_value pathv = mrb_io_path(mrb, argv[i]);
    const char *utf8_path = RSTRING_CSTR(mrb, pathv);
    char *path = mrb_locale_from_utf8(utf8_path, -1);
    if (mrb_hal_io_unlink(mrb, path) < 0) {
      mrb_locale_free(path);
      mrb_sys_fail(mrb, utf8_path);
    }
    mrb_locale_free(path);
  }
  return mrb_fixnum_value(argc);
}

/*
 * call-seq:
 *   File.rename(old_name, new_name) -> 0
 *
 * Renames the given file to the new name.
 *
 *   File.rename("a.txt", "b.txt") #=> 0
 */
static mrb_value
mrb_file_s_rename(mrb_state *mrb, mrb_value obj)
{
  mrb_value from, to;

  mrb_get_args(mrb, "oo", &from, &to);
  from = mrb_io_path(mrb, from);
  to = mrb_io_path(mrb, to);
  char *src = mrb_locale_from_utf8(RSTRING_CSTR(mrb, from), -1);
  char *dst = mrb_locale_from_utf8(RSTRING_CSTR(mrb, to), -1);
  if (mrb_hal_io_rename(mrb, src, dst) < 0) {
#if defined(_WIN32)
    /* Windows retry: try chmod+unlink+rename if initial rename fails */
    if (mrb_hal_io_chmod(mrb, dst, 0666) == 0 &&
        mrb_hal_io_unlink(mrb, dst) == 0 &&
        mrb_hal_io_rename(mrb, src, dst) == 0) {
      mrb_locale_free(src);
      mrb_locale_free(dst);
      return mrb_fixnum_value(0);
    }
#endif
    mrb_locale_free(src);
    mrb_locale_free(dst);
    mrb_sys_fail(mrb, RSTRING_CSTR(mrb, mrb_format(mrb, "(%v, %v)", from, to)));
    return mrb_fixnum_value(-1); /* not reached */
  }
  mrb_locale_free(src);
  mrb_locale_free(dst);
  return mrb_fixnum_value(0);
}

#define SKIP_DIRSEP(p) for (; DIRSEP_P(*(p)); (p)++)
#define NEXT_DIRSEP(p) for (; *(p) != '\0' && !DIRSEP_P(*(p)); (p)++)

static const char*
scan_dirname(const char *path, mrb_int level)
{
  const char *p = path + strlen(path);
  if (level < 1) return p;
  for (; p > path && DIRSEP_P(p[-1]); p--)
    ;
  for (; level > 0; level--) {
    for (; p > path && !DIRSEP_P(p[-1]); p--)
      ;
    for (; p > path && DIRSEP_P(p[-1]); p--)
      ;
  }
  return p > path ? p : path;
}

/*
 * call-seq:
 *   File.dirname(file_name) -> string
 *
 * Returns the directory part of a file name.
 *
 *   File.dirname("/usr/bin/ruby") #=> "/usr/bin"
 */
static mrb_value
mrb_file_dirname(mrb_state *mrb, mrb_value klass)
{
  mrb_value pathv;
  mrb_int level = 1;
  mrb_get_args(mrb, "o|i", &pathv, &level);
  const char *path = RSTRING_CSTR(mrb, mrb_io_path(mrb, pathv));

  if (level < 0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "negative level: %i", level);
  }

  const char *p = path;
#ifdef _WIN32
  if (UNC_PATH_P(p)) {
    p += 2;
    SKIP_DIRSEP(p);
    path = p - 2; /* if consecutive, point to the trailing slash */
    NEXT_DIRSEP(p);
    const char *o = p;
    SKIP_DIRSEP(p);
    if (*p == '\0') {
      p = o;
    }
    else {
      NEXT_DIRSEP(p);
      p = scan_dirname(p, level);
    }
    return mrb_str_new(mrb, path, p - path);
  }
  else if (ISALPHA(p[0]) && p[1] == ':') {
    p += 2;
    const char *o = p;
    SKIP_DIRSEP(p);
    p = scan_dirname(p, level);
    mrb_value s = mrb_str_new(mrb, path, p - path);
    if (p == o) {
      mrb_str_cat_lit(mrb, s, ".");
    }
    return s;
  }
#endif
  SKIP_DIRSEP(p);
  if (p > path) {
    path = p - 1; /* if consecutive, point to the trailing slash */
  }
  p = scan_dirname(p, level);
  return (p == path) ? mrb_str_new_lit(mrb, ".") : mrb_str_new(mrb, path, p - path);
}

/*
 * call-seq:
 *   File.basename(file_name, [suffix]) -> string
 *
 * Returns the last component of the file name.
 * If suffix is ".*", removes the last extension.
 *
 *   File.basename("/usr/bin/ruby") #=> "ruby"
 *   File.basename("/usr/bin/ruby.exe", ".exe") #=> "ruby"
 *   File.basename("/usr/bin/ruby.exe", ".*") #=> "ruby"
 */
static mrb_value
mrb_file_basename(mrb_state *mrb, mrb_value klass)
{
  mrb_value pathv, suffixv = mrb_nil_value();
  const char *suffix = NULL;

  mrb_get_args(mrb, "o|S", &pathv, &suffixv);
  const char *path = RSTRING_CSTR(mrb, mrb_io_path(mrb, pathv));
  /* after to_path, which can change the suffix string */
  if (!mrb_nil_p(suffixv)) suffix = RSTRING_CSTR(mrb, suffixv);

  const char *endp = path + strlen(path);
  if (path == endp) {
    return mrb_str_new_lit(mrb, "");
  }

#ifdef _WIN32
  if (UNC_PATH_P(path)) {
    path += 2;
    SKIP_DIRSEP(path);
    NEXT_DIRSEP(path); // skip server name
    SKIP_DIRSEP(path);
    NEXT_DIRSEP(path); // skip share name
  }
  else if (DRIVE_LETTER_P(path)) {
    path += 2;
    if (path == endp) {
      return mrb_str_new_lit(mrb, "");
    }
  }
#endif // _WIN32

  // Remove trailing slashes (except when path is only "/")
  while (path < endp && DIRSEP_P(endp[-1])) {
    endp--;
  }

  // Find the last path separator
  const char *base = endp;
  while (path < base && !DIRSEP_P(base[-1])) {
    base--;
  }

  // If path is all slashes, return "/"
  if (base == endp) {
    return mrb_str_new_lit(mrb, "/");
  }

  // Suffix removal (CRuby compatible)
  if (suffix && *suffix) {
    if (strcmp(suffix, ".*") == 0) {
      const char *p = base;
      // Leading dots are part of the name, not an extension.
      while (p < endp && *p == '.') {
        p++;
      }
      const char *ext = endp;
      while (ext > p) {
        if (*--ext == '.') {
          endp = ext;
          break;
        }
      }
    }
    else {
      mrb_int blen = endp - base;
      mrb_int slen = strlen(suffix);
      if (blen > slen && memcmp(endp - slen, suffix, slen) == 0) {
        endp -= slen;
      }
    }
  }

  return mrb_str_new(mrb, base, endp - base);
}

/*
 * call-seq:
 *   File.realpath(pathname, [dir_string]) -> string
 *
 * Returns the real (absolute) path of `pathname` in the actual
 * filesystem.
 *
 *   File.realpath("../../bin/ruby") #=> "/usr/bin/ruby"
 */
static mrb_value
mrb_file_realpath(mrb_state *mrb, mrb_value klass)
{
  mrb_value pathname, dir_string;

  mrb_int argc = mrb_get_args(mrb, "o|o", &pathname, &dir_string);
  pathname = mrb_io_path(mrb, pathname);
  if (argc == 2 && !mrb_nil_p(dir_string)) {
    mrb_value s = mrb_str_dup(mrb, mrb_io_path(mrb, dir_string));
    s = mrb_str_cat_cstr(mrb, s, FILE_SEPARATOR);
    s = mrb_str_append(mrb, s, pathname);
    pathname = s;
  }
  char *cpath = mrb_locale_from_utf8(RSTRING_CSTR(mrb, pathname), -1);
  mrb_value result = mrb_str_new_capa(mrb, PATH_MAX);
  if (mrb_hal_io_realpath(mrb, cpath, RSTRING_PTR(result)) == NULL) {
    mrb_locale_free(cpath);
    mrb_sys_fail(mrb, RSTRING_CSTR(mrb, pathname));
    return result;              /* not reached */
  }
  mrb_locale_free(cpath);
  mrb_str_resize(mrb, result, strlen(RSTRING_PTR(result)));
  return result;
}

static const char*
path_getwd(mrb_state *mrb)
{
  char buf[MAXPATHLEN];

  if (mrb_hal_io_getcwd(mrb, buf, MAXPATHLEN) == NULL) {
    mrb_sys_fail(mrb, "getcwd(2)");
  }
  char *utf8 = mrb_utf8_from_locale(buf, -1);
  mrb_value path = mrb_str_new_cstr(mrb, utf8);
  mrb_utf8_free(utf8);
  return RSTRING_CSTR(mrb, path);
}

static mrb_bool
path_absolute_p(const char *path)
{
#ifdef _WIN32
  return UNC_PATH_P(path) ||
         (ISALPHA(path[0]) && VOLSEP_P(path[1]) && DIRSEP_P(path[2]));
#else
  return DIRSEP_P(path[0]);
#endif
}

static void
path_parse(mrb_state *mrb, mrb_value ary, const char *path, int ai)
{
#ifdef _WIN32
  if (DRIVE_LETTER_P(path)) {
    mrb_ary_set(mrb, ary, 0, mrb_str_new(mrb, path, 2));
    path += 2;
    if (DIRSEP_P(*path)) {
      ARY_SET_LEN(mrb_ary_ptr(ary), 1);
    }
    mrb_gc_arena_restore(mrb, ai);
  }
  else if (UNC_PATH_P(path)) {
    path += 2;
    SKIP_DIRSEP(path);
    const char *path0 = path;
    NEXT_DIRSEP(path);
    mrb_value prefix = mrb_str_new_lit(mrb, "//");
    mrb_str_cat(mrb, prefix, path0, path - path0);
    ARY_SET_LEN(mrb_ary_ptr(ary), 0);
    mrb_ary_push(mrb, ary, prefix);
    mrb_gc_arena_restore(mrb, ai);
  }
  else
#endif /* _WIN32 */
  {
    if (RARRAY_LEN(ary) == 0) {
      mrb_ary_set(mrb, ary, 0, mrb_nil_value());
    }
    else if (DIRSEP_P(*path)) {
      ARY_SET_LEN(mrb_ary_ptr(ary), 1);
    }
  }

  for (;;) {
    SKIP_DIRSEP(path);
    const char *path0 = path;
    NEXT_DIRSEP(path);
    ptrdiff_t len = path - path0;
    if (len == 0) {
      break;
    }
    else if (len == 1 && path0[0] == '.') {
      /* do nothing */
    }
    else if (len == 2 && path0[0] == '.' && path0[1] == '.') {
      if (RARRAY_LEN(ary) >= 2) {
        mrb_ary_pop(mrb, ary);
      }
    }
    else {
      mrb_ary_push(mrb, ary, mrb_str_new(mrb, path0, path - path0));
      mrb_gc_arena_restore(mrb, ai);
    }
  }
}

// This function decomposes path into an array based on basedir and workdir.
// The array consists of the root prefix at ary[0], zero or more directories, and finally file names.
// The root prefix is nil for non-Windows, or the drive name or UNC host name for Windows.
static mrb_value
path_split(mrb_state *mrb, const char *path, const char *basedir, const char *workdir)
{
  mrb_value ary = mrb_ary_new(mrb);
  int ai = mrb_gc_arena_save(mrb);

  if (workdir) {
    path_parse(mrb, ary, workdir, ai);
  }

  if (basedir) {
    path_parse(mrb, ary, basedir, ai);
  }

  path_parse(mrb, ary, path, ai);

  return ary;
}

static const char*
path_gethome(mrb_state *mrb, const char **pathp)
{
  mrb_assert(pathp && *pathp && **pathp == '~');

  const char *home;
  mrb_value path;

  const char *username = ++*pathp;
  NEXT_DIRSEP(*pathp);
  ptrdiff_t len = *pathp - username;

  if (len == 0) {
    home = mrb_hal_io_gethome(mrb, NULL);
    if (home == NULL) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "couldn't find HOME environment -- expanding '~'");
    }
    if (!path_absolute_p(home)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "non-absolute home");
    }
  }
  else {
    const char *uname = RSTRING_CSTR(mrb, mrb_str_new(mrb, username, (mrb_int)len));
    home = mrb_hal_io_gethome(mrb, uname);
    if (home == NULL) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "user %s doesn't exist", uname);
    }
    if (!path_absolute_p(home)) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "non-absolute home of ~%s", uname);
    }
  }
  char *home_utf8 = mrb_utf8_from_locale(home, -1);
  path = mrb_str_new_cstr(mrb, home_utf8);
  mrb_utf8_free(home_utf8);

  SKIP_DIRSEP(*pathp);
  return RSTRING_CSTR(mrb, path);
}

static mrb_value
path_expand(mrb_state *mrb, const char *path, const char *base, mrb_bool tilda)
{
  mrb_value ary;

  // split path components as array and normalization
  if (tilda && path[0] == '~') {
    base = path_gethome(mrb, &path);
    ary = path_split(mrb, path, base, NULL);
  }
  else if (path_absolute_p(path)) {
    ary = path_split(mrb, path, NULL, NULL);
  }
  else {
    const char *wd = NULL;
    if (tilda && base[0] == '~') {
      wd = path_gethome(mrb, &base);
    }
#ifndef _WIN32
    else if (!path_absolute_p(base)) {
      wd = path_getwd(mrb);
    }
#else
    else if (DRIVE_LETTER_P(path)) {
      if (DRIVE_LETTER_P(base) && DRIVE_EQUAL_P(path, base) && DIRSEP_P(base[2])) {
        wd = NULL;
      }
      else {
        wd = path_getwd(mrb);
        if (UNC_PATH_P(base) || (DRIVE_LETTER_P(base) && !DRIVE_EQUAL_P(path, base))) {
          base = NULL;
        }
        if (!DRIVE_EQUAL_P(path, wd)) {
          wd = NULL;
        }
      }
    }
    else if (UNC_PATH_P(base)) {
      wd = NULL;
    }
    else {
      wd = path_getwd(mrb);
    }
#endif /* _WIN32 */
    ary = path_split(mrb, path, base, wd);
  }

  // join path components as string
  mrb_value ret;
  mrb_assert(RARRAY_LEN(ary) >= 1);
#ifndef _WIN32
  mrb_assert(mrb_nil_p(RARRAY_PTR(ary)[0]));
  ret = mrb_str_new(mrb, NULL, 0);
#else
  mrb_assert(mrb_string_p(RARRAY_PTR(ary)[0]));
  ret = RARRAY_PTR(ary)[0];
#endif
  if (RARRAY_LEN(ary) == 1) {
#ifdef _WIN32
    mrb_assert(mrb_string_p(ret));
    mrb_assert(RSTRING_LEN(ret) >= 2); // drive letter or UNC prefix
    if (!DIRSEP_P(RSTRING_PTR(ret)[0]))
#endif
    {
      mrb_str_cat_lit(mrb, ret, "/");
    }
  }
  else {
    for (int i = 1; i < RARRAY_LEN(ary); i++) {
      mrb_str_cat_lit(mrb, ret, "/");
      mrb_assert(mrb_string_p(RARRAY_PTR(ary)[i]));
      mrb_str_cat_str(mrb, ret, RARRAY_PTR(ary)[i]);
    }
  }

  return ret;
}

static mrb_value
mrb_file_expand_path(mrb_state *mrb, mrb_value self)
{
  mrb_value pathv, dirv;
  const char *default_dir = ".";
  mrb_int argc = mrb_get_args(mrb, "o|o", &pathv, &dirv);
  /* both to_path calls run before either string is read: one can change
     the other */
  pathv = mrb_io_path(mrb, pathv);
  if (argc == 2 && !mrb_nil_p(dirv)) {
    default_dir = RSTRING_CSTR(mrb, mrb_io_path(mrb, dirv));
  }
  return path_expand(mrb, RSTRING_CSTR(mrb, pathv), default_dir, TRUE);
}

/*
 * call-seq:
 *   File.absolute_path(file_name, [dir_string]) -> string
 *
 * Converts a pathname to an absolute pathname.
 *
 *   File.absolute_path("~oracle/bin/oracle") #=> "/home/oracle/bin/oracle"
 */
static mrb_value
mrb_file_absolute_path(mrb_state *mrb, mrb_value self)
{
  mrb_value pathv, dirv;
  const char *default_dir = ".";
  mrb_int argc = mrb_get_args(mrb, "o|o", &pathv, &dirv);
  /* as in File.expand_path */
  pathv = mrb_io_path(mrb, pathv);
  if (argc == 2 && !mrb_nil_p(dirv)) {
    default_dir = RSTRING_CSTR(mrb, mrb_io_path(mrb, dirv));
  }
  return path_expand(mrb, RSTRING_CSTR(mrb, pathv), default_dir, FALSE);
}

/*
 * call-seq:
 *   File.absolute_path?(file_name) -> true or false
 *
 * Returns `true` if the file name is an absolute path, `false` otherwise.
 *
 *   File.absolute_path?("/usr/bin/ruby") #=> true
 *   File.absolute_path?("bin/ruby")      #=> false
 */
static mrb_value
mrb_file_absolute_path_p(mrb_state *mrb, mrb_value klass)
{
  mrb_value path = mrb_io_path(mrb, mrb_get_arg1(mrb));
  return mrb_bool_value(path_absolute_p(RSTRING_CSTR(mrb, path)));
}

static mrb_value
mrb_file_atime(mrb_state *mrb, mrb_value self)
{
  int fd = mrb_io_fileno(mrb, self);
  mrb_io_stat st;

  mrb->c->ci->mid = 0;
  if (mrb_hal_io_fstat(mrb, fd, &st) == -1)
    mrb_sys_fail(mrb, "atime");
  return mrb_int_value(mrb, st.st_atime);
}

static mrb_value
mrb_file_ctime(mrb_state *mrb, mrb_value self)
{
  int fd = mrb_io_fileno(mrb, self);
  mrb_io_stat st;

  mrb->c->ci->mid = 0;
  if (mrb_hal_io_fstat(mrb, fd, &st) == -1)
    mrb_sys_fail(mrb, "ctime");
  return mrb_int_value(mrb, st.st_ctime);
}

static mrb_value
mrb_file_mtime(mrb_state *mrb, mrb_value self)
{
  int fd = mrb_io_fileno(mrb, self);
  mrb_io_stat st;

  mrb->c->ci->mid = 0;
  if (mrb_hal_io_fstat(mrb, fd, &st) == -1)
    mrb_sys_fail(mrb, "mtime");
  return mrb_int_value(mrb, st.st_mtime);
}

#ifdef MRB_HAL_IO_HAS_BIRTHTIME
/* File#_birthtime: the creation time in whole seconds, which File#birthtime
   turns into a Time.  A filesystem that keeps none raises
   NotImplementedError, as CRuby's does. */
static mrb_value
mrb_file_birthtime(mrb_state *mrb, mrb_value self)
{
  int fd = mrb_io_fileno(mrb, self);
  mrb_int t;
  int ret;

  mrb->c->ci->mid = 0;
  ret = mrb_hal_io_birthtime(mrb, NULL, fd, &t);
  if (ret == -1)
    mrb_sys_fail(mrb, "birthtime");
  if (ret != 0)
    mrb_raise(mrb, E_NOTIMP_ERROR, "birthtime is unimplemented on this filesystem");
  return mrb_int_value(mrb, t);
}
#else
/* this port keeps no creation time: unimplemented, and named as such so
   `respond_to?` can answer false */
# define mrb_file_birthtime mrb_notimplement_m
#endif

#ifndef MRB_HAL_IO_HAS_FLOCK
/* this port has no file locking: unimplemented, and named as such so
   `respond_to?` can answer false */
# define mrb_file_flock mrb_notimplement_m
#else
/*
 * call-seq:
 *   file.flock(locking_constant) -> 0 or false
 *
 * Locks or unlocks a file according to `locking_constant`.
 * See `File::LOCK_*` for locking constants.
 *
 *   f = File.new("testfile")
 *   f.flock(File::LOCK_EX)  #=> 0
 *   f.flock(File::LOCK_UN)  #=> 0
 */
static mrb_value
mrb_file_flock(mrb_state *mrb, mrb_value self)
{
  mrb_int operation;

  mrb_get_args(mrb, "i", &operation);
  int fd = mrb_io_fileno(mrb, self);

  while (mrb_hal_io_flock(mrb, fd, (int)operation) == -1) {
    switch (errno) {
      case EINTR:
        /* retry */
        break;
      case EAGAIN:      /* NetBSD */
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
      case EWOULDBLOCK: /* FreeBSD OpenBSD Linux */
#endif
        if (operation & MRB_IO_LOCK_NB) {
          return mrb_false_value();
        }
        /* FALLTHRU - should not happen */
      default:
        mrb_sys_fail(mrb, "flock");
        break;
    }
  }
  return mrb_fixnum_value(0);
}
#endif

/*
 * call-seq:
 *   file.size -> integer
 *
 * Returns the size of `file` in bytes.
 *
 *   File.new("testfile").size #=> 66
 */
static mrb_value
mrb_file_size(mrb_state *mrb, mrb_value self)
{
  mrb_io_stat st;
  int fd = mrb_io_fileno(mrb, self);
  if (mrb_hal_io_fstat(mrb, fd, &st) == -1) {
    mrb_sys_fail(mrb, "fstat");
  }
  return mrb_int_value(mrb, st.st_size);
}

/*
 * call-seq:
 *   file.truncate(integer) -> 0
 *
 * Truncates a file to a maximum of `integer` bytes.
 *
 *   f = File.new("out", "w")
 *   f.write("1234567890")   #=> 10
 *   f.truncate(5)         #=> 0
 *   f.size                #=> 5
 */
static mrb_value
mrb_file_truncate(mrb_state *mrb, mrb_value self)
{
  mrb_value lenv = mrb_get_arg1(mrb);
  int fd = mrb_io_fileno(mrb, self);
  mrb_int length = mrb_as_int(mrb, lenv);
  if (mrb_hal_io_ftruncate(mrb, fd, length) != 0) {
    mrb_sys_fail(mrb, "ftruncate");
  }

  return mrb_fixnum_value(0);
}

#ifdef MRB_HAL_IO_HAS_SYMLINK
/*
 * call-seq:
 *   File.symlink(old_name, new_name) -> 0
 *
 * Creates a symbolic link `new_name` for the file `old_name`.
 *
 *   File.symlink("testfile", "link-to-test") #=> 0
 */
static mrb_value
mrb_file_s_symlink(mrb_state *mrb, mrb_value klass)
{
  mrb_value from, to;

  mrb_get_args(mrb, "oo", &from, &to);
  from = mrb_io_path(mrb, from);
  to = mrb_io_path(mrb, to);
  char *src = mrb_locale_from_utf8(RSTRING_CSTR(mrb, from), -1);
  char *dst = mrb_locale_from_utf8(RSTRING_CSTR(mrb, to), -1);
  if (mrb_hal_io_symlink(mrb, src, dst) == -1) {
    mrb_locale_free(src);
    mrb_locale_free(dst);
    mrb_sys_fail(mrb, RSTRING_CSTR(mrb, mrb_format(mrb, "(%v, %v)", from, to)));
  }
  mrb_locale_free(src);
  mrb_locale_free(dst);
  return mrb_fixnum_value(0);
}
#else
/* this port has no symbolic links: unimplemented, and named as such so
   `respond_to?` can answer false */
# define mrb_file_s_symlink mrb_notimplement_m
#endif

/* a time for File.utime: an Integer or Float of seconds since the Epoch,
   or [seconds, microseconds], the form File.utime turns a Time into */
static mrb_io_timeval
file_timeval(mrb_state *mrb, mrb_value time)
{
  mrb_io_timeval t = { 0, 0 };

  switch (mrb_type(time)) {
    case MRB_TT_INTEGER:
      t.tv_sec = mrb_integer(time);
      break;

#ifndef MRB_NO_FLOAT
    case MRB_TT_FLOAT: {
      /* floored, so that a time before the Epoch keeps 0 <= usec < 1000000 */
      mrb_float f = mrb_float(time);
      mrb_float sec = floor(f);
      t.tv_sec = mrb_as_int(mrb, mrb_float_value(mrb, sec));
      t.tv_usec = (mrb_int)((f - sec) * 1000000.0);
      break;
    }
#endif

    case MRB_TT_ARRAY:
      if (RARRAY_LEN(time) == 2) {
        t.tv_sec = mrb_as_int(mrb, RARRAY_PTR(time)[0]);
        t.tv_usec = mrb_as_int(mrb, RARRAY_PTR(time)[1]);
        break;
      }
      /* fall through */
    default:
      mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %T into time", time);
  }
  return t;
}

/* File.__utime(atime, mtime, *paths): the body of File.utime, which hands
   it each time as nil, a number, or [seconds, microseconds] */
static mrb_value
mrb_file_s_utime(mrb_state *mrb, mrb_value klass)
{
  mrb_value atime, mtime;
  mrb_int argc;
  const mrb_value *filenames;
  mrb_io_timeval at, mt;
  int ai;

  mrb_get_args(mrb, "oo*", &atime, &mtime, &filenames, &argc);
  if (!mrb_nil_p(atime)) at = file_timeval(mrb, atime);
  if (!mrb_nil_p(mtime)) mt = file_timeval(mrb, mtime);
  ai = mrb_gc_arena_save(mrb);
  for (int i = 0; i < argc; i++) {
    const char *utf8_path = RSTRING_CSTR(mrb, mrb_io_path(mrb, filenames[i]));
    char *path = mrb_locale_from_utf8(utf8_path, -1);
    if (mrb_hal_io_utime(mrb, path, mrb_nil_p(atime) ? NULL : &at,
                         mrb_nil_p(mtime) ? NULL : &mt) == -1) {
      mrb_locale_free(path);
      mrb_sys_fail(mrb, utf8_path);
    }
    mrb_locale_free(path);
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_fixnum_value(argc);
}

static void
file_chmod_path(mrb_state *mrb, mrb_value name, mrb_int mode)
{
  const char *utf8_path = RSTRING_CSTR(mrb, mrb_io_path(mrb, name));
  char *path = mrb_locale_from_utf8(utf8_path, -1);
  int ret = mrb_hal_io_chmod(mrb, path, mode);
  mrb_locale_free(path);
  if (ret == -1) {
    mrb_sys_fail(mrb, utf8_path);
  }
}

/*
 * call-seq:
 *   File.chmod(mode_int, file_name, ...) -> integer
 *
 * Changes permission bits on the named file(s) to the bit pattern
 * represented by `mode_int`.
 *
 *   File.chmod(0644, "testfile", "out") #=> 2
 */
static mrb_value
mrb_file_s_chmod(mrb_state *mrb, mrb_value klass)
{
  mrb_int mode;
  mrb_int argc;
  const mrb_value *filenames;
  int ai = mrb_gc_arena_save(mrb);

  mrb_get_args(mrb, "i*", &mode, &filenames, &argc);
  for (int i = 0; i < argc; i++) {
    file_chmod_path(mrb, filenames[i], mode);
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_fixnum_value(argc);
}

/*
 * call-seq:
 *   file.chmod(mode_int) -> 0
 *
 * Changes the permission bits of the open `file` to the bit pattern
 * represented by `mode_int`.
 *
 *   File.open("testfile", "w") { |f| f.chmod(0600) } #=> 0
 */
#ifndef MRB_HAL_IO_HAS_FCHMOD
/* not by the path instead, which may name another file by now */
# define mrb_file_chmod mrb_notimplement_m
#else
static mrb_value
mrb_file_chmod(mrb_state *mrb, mrb_value self)
{
  mrb_int mode;

  mrb_get_args(mrb, "i", &mode);
  if (mrb_hal_io_fchmod(mrb, mrb_io_fileno(mrb, self), mode) == -1) {
    mrb_sys_fail(mrb, "fchmod");
  }
  return mrb_fixnum_value(0);
}
#endif

#ifndef MRB_HAL_IO_HAS_CHOWN
/* this port's files have no owner to change: unimplemented, and named as
   such so `respond_to?` can answer false */
# define mrb_file_s_chown mrb_notimplement_m
# define mrb_file_chown mrb_notimplement_m
#else
/* A user or group ID; nil is -1, which leaves the owner or the group as it
   is. The range is what CRuby takes for an unsigned 32-bit ID. */
static uint32_t
owner_id(mrb_state *mrb, mrb_value id)
{
  if (mrb_nil_p(id)) return UINT32_MAX;

  int64_t n = mrb_as_int64(mrb, id);
  if (n < INT32_MIN || n > (int64_t)UINT32_MAX) {
    mrb_raisef(mrb, E_RANGE_ERROR, "%v is out of range for a user or group ID", id);
  }
  return (uint32_t)n;
}

/*
 * call-seq:
 *   File.chown(owner_int, group_int, file_name, ...) -> integer
 *
 * Changes the owner and the group of the named file(s) to the given IDs, and
 * returns the number of files. An ID of `nil` or -1 is left as it is.
 *
 *   File.chown(nil, 100, "testfile") #=> 1
 */
static mrb_value
mrb_file_s_chown(mrb_state *mrb, mrb_value klass)
{
  mrb_value owner, group;
  mrb_int argc;
  const mrb_value *filenames;
  int ai = mrb_gc_arena_save(mrb);

  mrb_get_args(mrb, "oo*", &owner, &group, &filenames, &argc);
  uint32_t uid = owner_id(mrb, owner);
  uint32_t gid = owner_id(mrb, group);
  for (mrb_int i = 0; i < argc; i++) {
    const char *utf8_path = RSTRING_CSTR(mrb, mrb_io_path(mrb, filenames[i]));
    char *path = mrb_locale_from_utf8(utf8_path, -1);
    int ret = mrb_hal_io_chown(mrb, path, -1, uid, gid);
    mrb_locale_free(path);
    if (ret == -1) {
      mrb_sys_fail(mrb, utf8_path);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_int_value(mrb, argc);
}

/*
 * call-seq:
 *   file.chown(owner_int, group_int) -> 0
 *
 * Changes the owner and the group of the open `file` to the given IDs. An ID
 * of `nil` or -1 is left as it is.
 *
 *   File.open("testfile") { |f| f.chown(nil, 100) } #=> 0
 */
static mrb_value
mrb_file_chown(mrb_state *mrb, mrb_value self)
{
  mrb_value owner, group;

  mrb_get_args(mrb, "oo", &owner, &group);
  uint32_t uid = owner_id(mrb, owner);
  uint32_t gid = owner_id(mrb, group);
  if (mrb_hal_io_chown(mrb, NULL, mrb_io_fileno(mrb, self), uid, gid) == -1) {
    mrb_sys_fail(mrb, "fchown");
  }
  return mrb_fixnum_value(0);
}
#endif

#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

#ifdef MRB_HAL_IO_HAS_SYMLINK
/*
 * call-seq:
 *   File.readlink(link_name) -> string
 *
 * Returns the name of the file referenced by the given link.
 *
 *   File.symlink("testfile", "link-to-test") #=> 0
 *   File.readlink("link-to-test")          #=> "testfile"
 */
static mrb_value
mrb_file_s_readlink(mrb_state *mrb, mrb_value klass)
{
  const char *path = RSTRING_CSTR(mrb, mrb_io_path(mrb, mrb_get_arg1(mrb)));

  char *tmp = mrb_locale_from_utf8(path, -1);
  /* Use mrb_temp_alloc for exception safety - GC will clean up on exception */
  char *buf = (char*)mrb_temp_alloc(mrb, PATH_MAX);

  mrb_int rc = mrb_hal_io_readlink(mrb, tmp, buf, PATH_MAX);
  mrb_locale_free(tmp);
  if (rc == -1) {
    mrb_sys_fail(mrb, path);
  }
  tmp = mrb_utf8_from_locale(buf, -1);

  mrb_value ret = mrb_str_new(mrb, tmp, rc);
  mrb_utf8_free(tmp);

  return ret;
}
#else
# define mrb_file_s_readlink mrb_notimplement_m
#endif

/*
 * call-seq:
 *   File.extname(path) -> string
 *
 * Returns the extension (the portion of file name in path starting from the
 * last period). If path is a dotfile, or starts with a period, then the starting
 * dot is not dealt with the start of the extension.
 *
 *   File.extname("test.rb")         #=> ".rb"
 *   File.extname("a/b/d/test.rb")   #=> ".rb"
 *   File.extname("test")            #=> ""
 *   File.extname(".profile")        #=> ""
 */
static mrb_value
mrb_file_extname(mrb_state *mrb, mrb_value klass)
{
  const char *path = RSTRING_CSTR(mrb, mrb_io_path(mrb, mrb_get_arg1(mrb)));

  size_t len = strlen(path);
  if (len == 0) {
    return mrb_str_new_lit(mrb, "");
  }

  // Remove trailing slashes to find the actual filename
  while (len > 1 && path[len - 1] == '/') {
    len--;
  }

  // Find the last path separator to get basename
  ssize_t base_start = len - 1;
  while (base_start >= 0 && path[base_start] != '/') {
    base_start--;
  }
  base_start++; // move to first character after '/'

  // If the result is only slashes, no extension
  if ((size_t)base_start == len) {
    return mrb_str_new_lit(mrb, "");
  }

  // Leading dots do not start an extension
  size_t name_start = base_start;
  while (name_start < len && path[name_start] == '.') {
    name_start++;
  }

  // Look for the last '.' in the rest
  ssize_t dot_pos = -1;
  for (size_t i = name_start; i < len; i++) {
    if (path[i] == '.') {
      dot_pos = i;
    }
  }

  // No dot found
  if (dot_pos == -1) {
    return mrb_str_new_lit(mrb, "");
  }

  // Return extension from dot to end
  return mrb_str_new(mrb, path + dot_pos, len - dot_pos);
}

/*
 * call-seq:
 *   File.path(path)  -> string
 *
 * Returns the string representation of the path
 *
 *   File.path("/dev/null")          #=> "/dev/null"
 *   File.path(Pathname.new("/tmp")) #=> "/tmp"
 */
static mrb_value
mrb_file_path(mrb_state *mrb, mrb_value klass)
{
  return mrb_io_path(mrb, mrb_get_arg1(mrb));
}

/* Flattens the elements of `ary` into `names`, checking each value is a
   String as it lands. `seen` holds the arrays currently being walked,
   innermost last, so an array that contains itself (directly or through
   another array) is caught on re-entry the way CRuby catches it. Only
   the ancestors are kept, so the same array may appear twice as siblings.
   Each element is read anew by index: `to_path` may change the array. */
static void
mrb_file_join_flatten(mrb_state *mrb, mrb_value names, mrb_value seen, mrb_value ary)
{
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    mrb_value arg = RARRAY_PTR(ary)[i];

    if (mrb_array_p(arg)) {
      for (mrb_int k = 0; k < RARRAY_LEN(seen); k++) {
        if (mrb_obj_eq(mrb, RARRAY_PTR(seen)[k], arg)) {
          mrb_raise(mrb, E_ARGUMENT_ERROR, "recursive array");
        }
      }
      mrb_ary_push(mrb, seen, arg);
      mrb_file_join_flatten(mrb, names, seen, arg);
      mrb_ary_pop(mrb, seen);
    }
    else {
      mrb_ary_push(mrb, names, mrb_io_path(mrb, arg));
    }
  }
}

/*
 * call-seq:
 *   File.join(string, ...) -> string
 *
 * Returns a new string formed by joining the strings using the operating
 * system's path separator (File::SEPARATOR).
 *
 *   File.join("usr", "mail", "gumby")   #=> "usr/mail/gumby"
 *   File.join("usr", "mail", "gumby")   #=> "usr\\mail\\gumby" (on Windows)
 */
static mrb_value
mrb_file_join(mrb_state *mrb, mrb_value klass)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);

  // Handle empty case
  if (argc == 0) {
    return mrb_str_new_lit(mrb, "");
  }

  /* `to_path` runs Ruby in the middle of the walk: the Arrays it works in
     are hidden from ObjectSpace.each_object, so only strings go in them */
  mrb_value names = mrb_ary_new_capa(mrb, argc);
  mrb_value seen = mrb_ary_new(mrb);
  mrb_value args = mrb_ary_new_from_values(mrb, argc, argv);
  mrb_ary_ptr(names)->c = NULL;
  mrb_ary_ptr(seen)->c = NULL;
  mrb_ary_ptr(args)->c = NULL;
  mrb_file_join_flatten(mrb, names, seen, args);

  mrb_int names_len = RARRAY_LEN(names);
  if (names_len == 0) {
    return mrb_str_new_lit(mrb, "");
  }

  // Handle single element case
  if (names_len == 1) {
    return RARRAY_PTR(names)[0];
  }

  // Start building the result
  mrb_value first = RARRAY_PTR(names)[0];
  mrb_value result = mrb_str_dup(mrb, first);

  // Remove trailing separator from first component
  const char *sep = FILE_SEPARATOR;
  mrb_int sep_len = strlen(sep);
  if (RSTRING_LEN(result) > 0 &&
      RSTRING_LEN(result) >= sep_len &&
      memcmp(RSTRING_PTR(result) + RSTRING_LEN(result) - sep_len, sep, sep_len) == 0) {
    mrb_str_resize(mrb, result, RSTRING_LEN(result) - sep_len);
  }

  // Process middle components
  for (mrb_int i = 1; i < names_len - 1; i++) {
    mrb_value component = RARRAY_PTR(names)[i];
    const char *comp_str = RSTRING_PTR(component);
    mrb_int comp_len = RSTRING_LEN(component);

    // Skip empty components
    if (comp_len == 0) continue;

    // Remove leading separator
    if (comp_len >= sep_len && memcmp(comp_str, sep, sep_len) == 0) {
      comp_str += sep_len;
      comp_len -= sep_len;
    }

    // Remove trailing separator
    if (comp_len >= sep_len && memcmp(comp_str + comp_len - sep_len, sep, sep_len) == 0) {
      comp_len -= sep_len;
    }

    // Add separator and component if not empty
    if (comp_len > 0) {
      mrb_str_cat_cstr(mrb, result, sep);
      mrb_str_cat(mrb, result, comp_str, comp_len);
    }
  }

  // Process last component
  if (names_len > 1) {
    mrb_value last = RARRAY_PTR(names)[names_len - 1];
    const char *last_str = RSTRING_PTR(last);
    mrb_int last_len = RSTRING_LEN(last);

    // Remove leading separator from last component
    if (last_len >= sep_len && memcmp(last_str, sep, sep_len) == 0) {
      last_str += sep_len;
      last_len -= sep_len;
    }

    // Add separator and last component
    mrb_str_cat_cstr(mrb, result, sep);
    mrb_str_cat(mrb, result, last_str, last_len);
  }

  return result;
}

/* ---------------------------*/
static const mrb_mt_entry file_rom_entries[] = {
  MRB_MT_ENTRY(mrb_file_flock,    MRB_SYM(flock), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_file_atime,    MRB_SYM(_atime), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_file_ctime,    MRB_SYM(_ctime), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_file_mtime,    MRB_SYM(_mtime), MRB_ARGS_NONE()),
#ifdef MRB_HAL_IO_HAS_BIRTHTIME
  MRB_MT_ENTRY(mrb_file_birthtime, MRB_SYM(_birthtime), MRB_ARGS_NONE()),
#else
  /* the public name itself, so that `respond_to?(:birthtime)` answers
     false; mrblib defines the Time-returning one only over _birthtime */
  MRB_MT_ENTRY(mrb_file_birthtime, MRB_SYM(birthtime), MRB_ARGS_NONE()),
#endif
  MRB_MT_ENTRY(mrb_file_chmod,    MRB_SYM(chmod), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_file_chown,    MRB_SYM(chown), MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(mrb_file_size,     MRB_SYM(size),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_file_truncate, MRB_SYM(truncate), MRB_ARGS_REQ(1)),
};

/* The Integer constants of File::Constants: a table takes less code than
   a call for each */
static const struct {
  mrb_sym sym;
  int val;
} file_int_consts[] = {
  { MRB_SYM(LOCK_SH), LOCK_SH },
  { MRB_SYM(LOCK_EX), LOCK_EX },
  { MRB_SYM(LOCK_UN), LOCK_UN },
  { MRB_SYM(LOCK_NB), LOCK_NB },
  { MRB_SYM(RDONLY), MRB_O_RDONLY },
  { MRB_SYM(WRONLY), MRB_O_WRONLY },
  { MRB_SYM(RDWR), MRB_O_RDWR },
  { MRB_SYM(APPEND), MRB_O_APPEND },
  { MRB_SYM(CREAT), MRB_O_CREAT },
  { MRB_SYM(EXCL), MRB_O_EXCL },
  { MRB_SYM(TRUNC), MRB_O_TRUNC },
  { MRB_SYM(NONBLOCK), MRB_O_NONBLOCK },
  { MRB_SYM(NOCTTY), MRB_O_NOCTTY },
  { MRB_SYM(BINARY), MRB_O_BINARY },
  { MRB_SYM(SHARE_DELETE), MRB_O_SHARE_DELETE },
  { MRB_SYM(SYNC), MRB_O_SYNC },
  { MRB_SYM(DSYNC), MRB_O_DSYNC },
  { MRB_SYM(RSYNC), MRB_O_RSYNC },
  { MRB_SYM(NOFOLLOW), MRB_O_NOFOLLOW },
  { MRB_SYM(NOATIME), MRB_O_NOATIME },
  { MRB_SYM(DIRECT), MRB_O_DIRECT },
  { MRB_SYM(TMPFILE), MRB_O_TMPFILE },
};

void
mrb_init_file(mrb_state *mrb)
{
  struct RClass *io   = mrb_class_get_id(mrb, MRB_SYM(IO));
  struct RClass *file = mrb_define_class_id(mrb, MRB_SYM(File), io);
  MRB_SET_INSTANCE_TT(file, MRB_TT_CDATA);
  mrb_define_class_method_id(mrb, file, MRB_SYM(umask),  mrb_file_s_umask, MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(delete), mrb_file_s_unlink, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, file, MRB_SYM(unlink), mrb_file_s_unlink, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, file, MRB_SYM(rename), mrb_file_s_rename, MRB_ARGS_REQ(2));
  mrb_define_class_method_id(mrb, file, MRB_SYM(symlink), mrb_file_s_symlink, MRB_ARGS_REQ(2));
  mrb_define_class_method_id(mrb, file, MRB_SYM(chmod), mrb_file_s_chmod, MRB_ARGS_REQ(1) | MRB_ARGS_REST());
  mrb_define_class_method_id(mrb, file, MRB_SYM(chown), mrb_file_s_chown, MRB_ARGS_REQ(2) | MRB_ARGS_REST());
  mrb_define_class_method_id(mrb, file, MRB_SYM(__utime), mrb_file_s_utime, MRB_ARGS_REQ(2) | MRB_ARGS_REST());
  mrb_define_class_method_id(mrb, file, MRB_SYM(readlink), mrb_file_s_readlink, MRB_ARGS_REQ(1));

  mrb_define_class_method_id(mrb, file, MRB_SYM(dirname),   mrb_file_dirname,    MRB_ARGS_ARG(1,1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(basename),  mrb_file_basename,   MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(extname),   mrb_file_extname,    MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(join),      mrb_file_join,       MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, file, MRB_SYM(path),      mrb_file_path,       MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(realpath),  mrb_file_realpath,   MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(absolute_path), mrb_file_absolute_path, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM_Q(absolute_path), mrb_file_absolute_path_p, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(expand_path),  mrb_file_expand_path, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));

  MRB_MT_INIT_ROM(mrb, file, file_rom_entries);

  struct RClass *cnst = mrb_define_module_under_id(mrb, file, MRB_SYM(Constants));
  for (size_t i = 0; i < sizeof(file_int_consts) / sizeof(file_int_consts[0]); i++) {
    mrb_define_const_id(mrb, cnst, file_int_consts[i].sym, mrb_fixnum_value(file_int_consts[i].val));
  }
  mrb_define_const_id(mrb, cnst, MRB_SYM(SEPARATOR), mrb_str_new_cstr(mrb, FILE_SEPARATOR));
  mrb_define_const_id(mrb, cnst, MRB_SYM(PATH_SEPARATOR), mrb_str_new_cstr(mrb, PATH_SEPARATOR));
#if defined(_WIN32)
  mrb_define_const_id(mrb, cnst, MRB_SYM(ALT_SEPARATOR), mrb_str_new_cstr(mrb, FILE_ALT_SEPARATOR));
#else
  mrb_define_const_id(mrb, cnst, MRB_SYM(ALT_SEPARATOR), mrb_nil_value());
#endif
  mrb_define_const_id(mrb, cnst, MRB_SYM(NULL), mrb_str_new_cstr(mrb, NULL_FILE));
}
