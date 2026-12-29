/*
** dir.c - Dir
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/error.h>
#include <mruby/string.h>
#include <mruby/internal.h>
#include "dir_hal.h"

#include <string.h>
#include <errno.h>

/* mruby-io's <mruby/io.h> defines the same lookup; reuse it when visible
   in this translation unit (e.g. the amalgamated build) */
#ifndef E_IO_ERROR
#define E_IO_ERROR mrb_exc_get_id(mrb, MRB_SYM(IOError))
#endif

struct mrb_dir {
  mrb_dir_handle *handle;
  mrb_bool binary;              /* names are binary strings (encoding:) */
};

/* whether `p` (`len` bytes) spells `name`, letter case aside */
static mrb_bool
dir_enc_name_p(const char *p, mrb_int len, const char *name)
{
  mrb_int i;

  for (i = 0; i < len && name[i]; i++) {
    if (TOLOWER(p[i]) != TOLOWER(name[i])) return FALSE;
  }
  return i == len && name[i] == '\0';
}

/* Whether the encoding: option asks for binary names. mruby's names are
   UTF-8 or binary: ASCII-8BIT and BINARY give binary strings, and any other
   name UTF-8 ones, as mruby-io reads a named encoding. */
static mrb_bool
dir_enc_binary_p(mrb_state *mrb, mrb_value enc)
{
  if (mrb_nil_p(enc)) return FALSE;
  enc = mrb_ensure_string_type(mrb, enc);
  const char *p = RSTRING_PTR(enc);
  mrb_int len = RSTRING_LEN(enc);
  return dir_enc_name_p(p, len, "BINARY") || dir_enc_name_p(p, len, "ASCII-8BIT");
}

/* the path argument and whether its encoding: option asks for binary names */
static mrb_value
dir_get_args(mrb_state *mrb, mrb_bool *binary)
{
  static const mrb_sym knames[] = { MRB_SYM(encoding) };
  mrb_value path, enc = mrb_nil_value();
  const mrb_kwargs kw = { 1, 0, knames, &enc, NULL };

  mrb_get_args(mrb, "o:", &path, &kw);
  if (mrb_undef_p(enc)) enc = mrb_nil_value();
  *binary = dir_enc_binary_p(mrb, enc);
  return path;
}

static mrb_value
dir_name_str(mrb_state *mrb, const char *name, mrb_bool binary)
{
  mrb_value str = mrb_str_new_cstr(mrb, name);
  if (binary) {
    RSTR_ENCODING_SET(mrb_str_ptr(str), MRB_STR_ENCODING_BINARY);
  }
  return str;
}

/* A path argument as a C string: a String, or what the object's to_path
   answers, as a Pathname stands for its path. */
static const char*
dir_path(mrb_state *mrb, mrb_value path)
{
  if (!mrb_string_p(path) && mrb_respond_to(mrb, path, MRB_SYM(to_path))) {
    path = mrb_funcall_argv(mrb, path, MRB_SYM(to_path), 0, NULL);
  }
  return RSTRING_CSTR(mrb, path);
}

static void
mrb_dir_free(mrb_state *mrb, void *ptr)
{
  struct mrb_dir *mdir = (struct mrb_dir*)ptr;

  if (mdir->handle) {
    mrb_hal_dir_close(mrb, mdir->handle);
    mdir->handle = NULL;
  }
  mrb_free(mrb, mdir);
}

static struct mrb_data_type mrb_dir_type = { "DIR", mrb_dir_free };

/*
 * call-seq:
 *   dir.close -> nil
 *
 * Closes the directory stream. Any further attempts to access dir will
 * raise an IOError, except that closing it again does nothing.
 *
 *   d = Dir.new("testdir")
 *   d.close   #=> nil
 *   d.close   #=> nil
 */
static mrb_value
mrb_dir_close(mrb_state *mrb, mrb_value self)
{
  struct mrb_dir *mdir;
  mdir = (struct mrb_dir*)mrb_get_datatype(mrb, self, &mrb_dir_type);
  if (!mdir || !mdir->handle) return mrb_nil_value();
  if (mrb_hal_dir_close(mrb, mdir->handle) == -1) {
    mrb_sys_fail(mrb, "closedir");
  }
  mdir->handle = NULL;
  return mrb_nil_value();
}

/*
 * call-seq:
 *   Dir.new(string, encoding: nil) -> aDir
 *
 * Returns a new directory object for the named directory.
 * encoding: names the encoding of the names: ASCII-8BIT or BINARY gives
 * binary strings, and any other name UTF-8 ones, as by default.
 *
 *   d = Dir.new("testdir")
 */
static mrb_value
mrb_dir_init(mrb_state *mrb, mrb_value self)
{
  mrb_dir_handle *handle;
  struct mrb_dir *mdir;
  const char *path;
  mrb_bool binary;

  /* to_path can initialize self again: call it before the struct below is
     freed and replaced */
  path = dir_path(mrb, dir_get_args(mrb, &binary));

  mdir = (struct mrb_dir*)DATA_PTR(self);
  if (mdir) {
    mrb_dir_free(mrb, mdir);
  }
  DATA_TYPE(self) = &mrb_dir_type;
  DATA_PTR(self) = NULL;

  mdir = (struct mrb_dir*)mrb_malloc(mrb, sizeof(*mdir));
  mdir->handle = NULL;
  mdir->binary = binary;
  DATA_PTR(self) = mdir;

  if ((handle = mrb_hal_dir_open(mrb, path)) == NULL) {
    mrb_sys_fail(mrb, path);
  }
  mdir->handle = handle;
  return self;
}

/*
 * call-seq:
 *   Dir.delete(string) -> 0
 *
 * Deletes the named directory. Raises a subclass of SystemCallError if the
 * directory isn't empty.
 *
 *   Dir.delete("testdir")
 */
static mrb_value
mrb_dir_delete(mrb_state *mrb, mrb_value klass)
{
  const char *path;

  path = dir_path(mrb, mrb_get_arg1(mrb));
  if (mrb_hal_dir_rmdir(mrb, path) == -1) {
    mrb_sys_fail(mrb, path);
  }
  return mrb_fixnum_value(0);
}

/*
 * call-seq:
 *   Dir.exist?(file_name) -> true or false
 *
 * Returns true if the named file is a directory, false otherwise.
 *
 *   Dir.exist?(".")   #=> true
 *   Dir.exist?("foo") #=> false
 */
static mrb_value
mrb_dir_existp(mrb_state *mrb, mrb_value klass)
{
  const char *path;

  path = dir_path(mrb, mrb_get_arg1(mrb));
  if (mrb_hal_dir_is_directory(mrb, path)) {
    return mrb_true_value();
  }
  else {
    return mrb_false_value();
  }
}

/*
 * call-seq:
 *   Dir.getwd -> string
 *   Dir.pwd   -> string
 *
 * Returns the path to the current working directory of this process as a string.
 *
 *   Dir.getwd   #=> "/usr/local"
 */
static mrb_value
mrb_dir_getwd(mrb_state *mrb, mrb_value klass)
{
  mrb_int size = 64;

  mrb_value path = mrb_str_buf_new(mrb, size);
  while (mrb_hal_dir_getcwd(mrb, RSTRING_PTR(path), (size_t)size) == -1) {
    int e = errno;
    if (e != ERANGE) {
      mrb_sys_fail(mrb, "getcwd(2)");
    }
    size *= 2;
    mrb_str_resize(mrb, path, size);
  }
  mrb_str_resize(mrb, path, strlen(RSTRING_PTR(path)));
  return path;
}

/*
 * call-seq:
 *   Dir.mkdir(string [, integer]) -> 0
 *
 * Makes a new directory named by string, with permissions specified by the
 * optional parameter integer. The permissions may be modified by the value
 * of File.umask, and are ignored on NT. Raises a SystemCallError if the
 * directory cannot be created.
 *
 *   Dir.mkdir("testdir")         #=> 0
 *   Dir.mkdir("testdir", 0755)   #=> 0
 */
static mrb_value
mrb_dir_mkdir(mrb_state *mrb, mrb_value klass)
{
  mrb_int mode;
  const char *path;

  mode = 0777;
  mrb_value pathv;
  mrb_get_args(mrb, "o|i", &pathv, &mode);
  path = dir_path(mrb, pathv);
  if (mrb_hal_dir_mkdir(mrb, path, (int)mode) == -1) {
    mrb_sys_fail(mrb, path);
  }
  return mrb_fixnum_value(0);
}

/* Helper for Dir.chdir - internal method to change directory */
static mrb_value
mrb_dir_chdir(mrb_state *mrb, mrb_value klass)
{
  const char *path;

  path = dir_path(mrb, mrb_get_arg1(mrb));
  if (mrb_hal_dir_chdir(mrb, path) == -1) {
    mrb_sys_fail(mrb, path);
  }
  return mrb_fixnum_value(0);
}

/*
 * call-seq:
 *   Dir.chroot(string) -> 0
 *
 * Changes this process's idea of the file system root. Only a privileged
 * process may make this call. Not available on all platforms.
 *
 *   Dir.chroot("/production/secure/root")
 */
#ifdef MRB_HAL_DIR_HAS_CHROOT
static mrb_value
mrb_dir_chroot(mrb_state *mrb, mrb_value self)
{
  const char *path;
  int res;

  path = dir_path(mrb, mrb_get_arg1(mrb));
  res = mrb_hal_dir_chroot(mrb, path);
  if (res == -1) {
    mrb_sys_fail(mrb, path);
  }

  return mrb_fixnum_value(res);
}
#else
/* this port cannot change the root: unimplemented, and named as such so
   `respond_to?` can answer false */
# define mrb_dir_chroot mrb_notimplement_m
#endif

static mrb_bool
skip_name_p(const char *name)
{
  if (name[0] != '.') return FALSE;
  if (name[1] == '\0') return TRUE;
  if (name[1] != '.') return FALSE;
  if (name[2] == '\0') return TRUE;
  return FALSE;
}

struct mrb_dir_iteration {
  mrb_dir_handle *handle;
  mrb_bool skip_special;
  mrb_bool binary;
};

static mrb_value
mrb_dir_empty_body(mrb_state *mrb, void *ptr)
{
  struct mrb_dir_iteration *ctx = (struct mrb_dir_iteration*)ptr;
  const char *name;

  while ((name = mrb_hal_dir_read(mrb, ctx->handle)) != NULL) {
    if (!skip_name_p(name)) {
      return mrb_false_value();
    }
  }
  return mrb_true_value();
}

static mrb_value
mrb_dir_collect_body(mrb_state *mrb, void *ptr)
{
  struct mrb_dir_iteration *ctx = (struct mrb_dir_iteration*)ptr;
  mrb_value ary = mrb_ary_new(mrb);
  const char *name;

  while ((name = mrb_hal_dir_read(mrb, ctx->handle)) != NULL) {
    if (!ctx->skip_special || !skip_name_p(name)) {
      mrb_ary_push(mrb, ary, dir_name_str(mrb, name, ctx->binary));
    }
  }
  return ary;
}

/*
 * call-seq:
 *   Dir.empty?(path_name) -> true or false
 *
 * Returns true if the named directory is empty, false otherwise.
 *
 *   Dir.empty?(".")   #=> false
 *   Dir.empty?("/tmp") #=> false
 */
static mrb_value
mrb_dir_empty(mrb_state *mrb, mrb_value self)
{
  mrb_dir_handle *handle;
  const char *path;
  mrb_value result;

  path = dir_path(mrb, mrb_get_arg1(mrb));
  if ((handle = mrb_hal_dir_open(mrb, path)) == NULL) {
    mrb_sys_fail(mrb, path);
  }

  struct mrb_dir_iteration ctx = { handle, FALSE };
  MRB_ENSURE(mrb, result, mrb_dir_empty_body, &ctx) {
    mrb_hal_dir_close(mrb, handle);
  }
  return result;
}

/*
 * call-seq:
 *   dir.read -> string or nil
 *
 * Reads the next entry from dir and returns it as a string. Returns nil
 * at the end of the stream.
 *
 *   d = Dir.new("testdir")
 *   d.read   #=> "."
 *   d.read   #=> ".."
 *   d.read   #=> "config.h"
 */
static mrb_value
mrb_dir_read(mrb_state *mrb, mrb_value self)
{
  struct mrb_dir *mdir;
  const char *name;

  mdir = (struct mrb_dir*)mrb_get_datatype(mrb, self, &mrb_dir_type);
  if (!mdir) return mrb_nil_value();
  if (!mdir->handle) {
    mrb_raise(mrb, E_IO_ERROR, "closed directory");
  }
  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  name = mrb_hal_dir_read(mrb, mdir->handle);
  if (name != NULL) {
    return dir_name_str(mrb, name, mdir->binary);
  }
  else {
    return mrb_nil_value();
  }
}

/*
 * call-seq:
 *   dir.rewind -> dir
 *
 * Repositions dir to the beginning of the stream.
 *
 *   d = Dir.new("testdir")
 *   d.read     #=> "."
 *   d.rewind   #=> #<Dir:testdir>
 *   d.read     #=> "."
 */
static mrb_value
mrb_dir_rewind(mrb_state *mrb, mrb_value self)
{
  struct mrb_dir *mdir;

  mdir = (struct mrb_dir*)mrb_get_datatype(mrb, self, &mrb_dir_type);
  if (!mdir) return mrb_nil_value();
  if (!mdir->handle) {
    mrb_raise(mrb, E_IO_ERROR, "closed directory");
  }
  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  mrb_hal_dir_rewind(mrb, mdir->handle);
  return self;
}

/*
 * call-seq:
 *   dir.seek(integer) -> dir
 *
 * Seeks to a particular location in dir. integer must be a value returned
 * by Dir#tell.
 *
 *   d = Dir.new("testdir")
 *   pos = d.tell      #=> 0
 *   d.read            #=> "."
 *   d.seek(pos)       #=> #<Dir:testdir>
 *   d.read            #=> "."
 */
#ifdef MRB_HAL_DIR_HAS_SEEK
static mrb_value
mrb_dir_seek(mrb_state *mrb, mrb_value self)
{
  struct mrb_dir *mdir;
  mrb_int pos;

  mdir = (struct mrb_dir*)mrb_get_datatype(mrb, self, &mrb_dir_type);
  if (!mdir) return mrb_nil_value();
  if (!mdir->handle) {
    mrb_raise(mrb, E_IO_ERROR, "closed directory");
  }
  mrb_get_args(mrb, "i", &pos);
  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  if (mrb_hal_dir_seek(mrb, mdir->handle, (long)pos) == -1) {
    mrb_sys_fail(mrb, "seekdir");
  }
  return self;
}
#else
/* this port has no directory position: unimplemented, and named as such so
   `respond_to?` can answer false */
# define mrb_dir_seek mrb_notimplement_m
#endif

/*
 * call-seq:
 *   dir.tell -> integer
 *   dir.pos  -> integer
 *
 * Returns the current position in dir.
 *
 *   d = Dir.new("testdir")
 *   d.tell   #=> 0
 *   d.read   #=> "."
 *   d.tell   #=> 1
 */
#ifdef MRB_HAL_DIR_HAS_TELL
static mrb_value
mrb_dir_tell(mrb_state *mrb, mrb_value self)
{
  struct mrb_dir *mdir;
  long pos;

  mdir = (struct mrb_dir*)mrb_get_datatype(mrb, self, &mrb_dir_type);
  if (!mdir) return mrb_nil_value();
  if (!mdir->handle) {
    mrb_raise(mrb, E_IO_ERROR, "closed directory");
  }
  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  pos = mrb_hal_dir_tell(mrb, mdir->handle);
  if (pos == -1) {
    mrb_sys_fail(mrb, "telldir");
  }
  return mrb_fixnum_value((mrb_int)pos);
}
#else
# define mrb_dir_tell mrb_notimplement_m
#endif

/*
 * call-seq:
 *   Dir.entries(dirname, encoding: nil) -> array
 *
 * Returns an array containing all of the filenames in the given directory.
 * Will raise a SystemCallError if the named directory doesn't exist.
 * encoding: is as for Dir.new.
 */
static mrb_value
mrb_dir_entries(mrb_state *mrb, mrb_value klass)
{
  const char *path;
  mrb_value result;

  mrb_bool binary;
  path = dir_path(mrb, dir_get_args(mrb, &binary));

  mrb_dir_handle *handle = mrb_hal_dir_open(mrb, path);
  if (handle == NULL) {
    mrb_sys_fail(mrb, path);
  }

  struct mrb_dir_iteration ctx = { handle, FALSE, binary };
  MRB_ENSURE(mrb, result, mrb_dir_collect_body, &ctx) {
    mrb_hal_dir_close(mrb, handle);
  }
  return result;
}

/*
 * call-seq:
 *   Dir.children(dirname, encoding: nil) -> array
 *
 * Returns an array containing all of the filenames except for "." and ".."
 * in the given directory. Will raise a SystemCallError if the named
 * directory doesn't exist. encoding: is as for Dir.new.
 */
static mrb_value
mrb_dir_children(mrb_state *mrb, mrb_value klass)
{
  const char *path;
  mrb_value result;

  mrb_bool binary;
  path = dir_path(mrb, dir_get_args(mrb, &binary));

  mrb_dir_handle *handle = mrb_hal_dir_open(mrb, path);
  if (handle == NULL) {
    mrb_sys_fail(mrb, path);
  }

  struct mrb_dir_iteration ctx = { handle, TRUE, binary };
  MRB_ENSURE(mrb, result, mrb_dir_collect_body, &ctx) {
    mrb_hal_dir_close(mrb, handle);
  }
  return result;
}

void
mrb_mruby_dir_gem_init(mrb_state *mrb)
{
  struct RClass *d;

  mrb_hal_dir_init(mrb);

  d = mrb_define_class_id(mrb, MRB_SYM(Dir), mrb->object_class);
  MRB_SET_INSTANCE_TT(d, MRB_TT_DATA);
  mrb_define_class_method_id(mrb, d, MRB_SYM(delete),  mrb_dir_delete, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM_Q(exist), mrb_dir_existp, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM(getwd),   mrb_dir_getwd,  MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, d, MRB_SYM(mkdir),   mrb_dir_mkdir,  MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM(_chdir),  mrb_dir_chdir,  MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM(chroot),  mrb_dir_chroot, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM_Q(empty), mrb_dir_empty, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, d, MRB_SYM(entries), mrb_dir_entries, MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0));
  mrb_define_class_method_id(mrb, d, MRB_SYM(children), mrb_dir_children, MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0));

  mrb_define_method_id(mrb, d, MRB_SYM(close),      mrb_dir_close,  MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(initialize), mrb_dir_init,   MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0));
  mrb_define_method_id(mrb, d, MRB_SYM(read),       mrb_dir_read,   MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(rewind),     mrb_dir_rewind, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(seek),       mrb_dir_seek,   MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, d, MRB_SYM(tell),       mrb_dir_tell,   MRB_ARGS_NONE());

  mrb_define_class_id(mrb, MRB_SYM(IOError), E_STANDARD_ERROR);
}

void
mrb_mruby_dir_gem_final(mrb_state *mrb)
{
  mrb_hal_dir_final(mrb);
}
