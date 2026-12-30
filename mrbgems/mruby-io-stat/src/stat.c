/*
** stat.c - File::Stat on the status mruby-io's HAL reads
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/error.h>
#include <mruby/io.h>
#include "io_hal.h"

#include <errno.h>
#include <stdlib.h>
#include <string.h>

static const struct mrb_data_type stat_type = { "File::Stat", mrb_free };

static mrb_io_stat*
stat_get(mrb_state *mrb, mrb_value self)
{
  return (mrb_io_stat*)mrb_data_get_ptr(mrb, self, &stat_type);
}

#define STAT_STATUS 0
#define STAT_LINK   1

/* the status of the file `obj` names into `st`: an IO's by its
   descriptor, a path's following a symbolic link, or not with STAT_LINK;
   raises SystemCallError when it cannot be read */
static void
stat_read(mrb_state *mrb, mrb_value obj, mrb_io_stat *st, int how)
{
  int ret;

  memset(st, 0, sizeof(*st));
  if (mrb_obj_is_kind_of(mrb, obj, mrb_class_get_id(mrb, MRB_SYM(IO)))) {
    ret = mrb_hal_io_fstat(mrb, mrb_io_fileno(mrb, obj), st);
    if (ret == 0) return;
    mrb_sys_fail(mrb, "fstat");
  }

  mrb_value pathv = mrb_io_path(mrb, obj);
  char *path = mrb_locale_from_utf8(RSTRING_CSTR(mrb, pathv), -1);

  if (path == NULL) {
    errno = EINVAL;
    ret = -1;
  }
  else {
    ret = (how == STAT_LINK) ? mrb_hal_io_lstat(mrb, path, st) : mrb_hal_io_stat(mrb, path, st);
    mrb_locale_free(path);
  }
  if (ret != 0) mrb_sys_fail(mrb, RSTRING_CSTR(mrb, pathv));
}

/* a new File::Stat holding the status of the file `obj` names */
static mrb_value
stat_new(mrb_state *mrb, mrb_value obj, int how)
{
  struct RClass *file = mrb_class_get_id(mrb, MRB_SYM(File));
  struct RClass *c = mrb_class_get_under_id(mrb, file, MRB_SYM(Stat));
  struct RData *d = mrb_data_object_alloc(mrb, c, NULL, &stat_type);
  mrb_io_stat *st = (mrb_io_stat*)mrb_malloc(mrb, sizeof(mrb_io_stat));

  d->data = st;
  stat_read(mrb, obj, st, how);
  return mrb_obj_value(d);
}

/*
 * call-seq:
 *   File::Stat.new(file_name)  -> stat
 *
 * The status of the named file, following a symbolic link.
 */
static mrb_value
stat_init(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  mrb_io_stat *st = (mrb_io_stat*)DATA_PTR(self);

  if (st == NULL) {
    st = (mrb_io_stat*)mrb_malloc(mrb, sizeof(mrb_io_stat));
    mrb_data_init(self, st, &stat_type);
  }
  stat_read(mrb, obj, st, STAT_STATUS);
  return self;
}

static mrb_value
stat_init_copy(mrb_state *mrb, mrb_value self)
{
  mrb_value src = mrb_get_arg1(mrb);
  mrb_io_stat *from = stat_get(mrb, src);
  mrb_io_stat *st = (mrb_io_stat*)DATA_PTR(self);

  if (from == NULL) mrb_raise(mrb, E_TYPE_ERROR, "uninitialized File::Stat");
  if (st == NULL) {
    st = (mrb_io_stat*)mrb_malloc(mrb, sizeof(mrb_io_stat));
    mrb_data_init(self, st, &stat_type);
  }
  memcpy(st, from, sizeof(mrb_io_stat));
  return self;
}

/*
 * call-seq:
 *   File.stat(file_name)    -> stat
 *   File.lstat(file_name)   -> stat
 *
 * The status of the named file. File.lstat reads a symbolic link's own,
 * where File.stat follows it.
 */
static mrb_value
file_s_stat(mrb_state *mrb, mrb_value klass)
{
  return stat_new(mrb, mrb_get_arg1(mrb), STAT_STATUS);
}

static mrb_value
file_s_lstat(mrb_state *mrb, mrb_value klass)
{
  return stat_new(mrb, mrb_get_arg1(mrb), STAT_LINK);
}

/*
 * call-seq:
 *   io.stat      -> stat
 *   file.lstat   -> stat
 *
 * The status of the file open in `io`. File#lstat reads the path the file
 * was opened by, without following a symbolic link.
 */
static mrb_value
io_stat(mrb_state *mrb, mrb_value self)
{
  return stat_new(mrb, self, STAT_STATUS);
}

static mrb_value
file_lstat(mrb_state *mrb, mrb_value self)
{
  mrb_value path = mrb_iv_get(mrb, self, MRB_IVSYM(path));

  if (!mrb_string_p(path)) mrb_raise(mrb, E_IO_ERROR, "File#lstat: no path");
  return stat_new(mrb, path, STAT_LINK);
}

static mrb_io_stat*
stat_self(mrb_state *mrb, mrb_value self)
{
  mrb_io_stat *st = stat_get(mrb, self);

  if (st == NULL) mrb_raise(mrb, E_TYPE_ERROR, "uninitialized File::Stat");
  return st;
}

#define STAT_INT_READER(name, field) \
  static mrb_value name(mrb_state *mrb, mrb_value self) \
  { return mrb_int_value(mrb, stat_self(mrb, self)->field); }

STAT_INT_READER(stat_mode,    st_mode)
STAT_INT_READER(stat_nlink,   st_nlink)
STAT_INT_READER(stat_uid,     st_uid)
STAT_INT_READER(stat_gid,     st_gid)
STAT_INT_READER(stat_rdev,    st_rdev)
STAT_INT_READER(stat_size,    st_size)
STAT_INT_READER(stat_blksize, st_blksize)
STAT_INT_READER(stat_blocks,  st_blocks)

/* File::Stat#__atime, #__mtime and #__ctime: [seconds, microseconds] */
#define STAT_TIME_READER(name, sec, usec) \
  static mrb_value name(mrb_state *mrb, mrb_value self) \
  { \
    mrb_io_stat *st = stat_self(mrb, self); \
    return mrb_assoc_new(mrb, mrb_int_value(mrb, st->sec), mrb_int_value(mrb, st->usec)); \
  }

STAT_TIME_READER(stat_atime, st_atime, atime_usec)
STAT_TIME_READER(stat_mtime, st_mtime, mtime_usec)
STAT_TIME_READER(stat_ctime, st_ctime, ctime_usec)

/* st_dev and st_ino are whole 64-bit numbers even where mrb_int is
   narrower: they name a file, so cutting them would make two files equal */
static mrb_value
stat_dev(mrb_state *mrb, mrb_value self)
{
  return mrb_uint64_value(mrb, stat_self(mrb, self)->st_dev);
}

static mrb_value
stat_ino(mrb_state *mrb, mrb_value self)
{
  return mrb_uint64_value(mrb, stat_self(mrb, self)->st_ino);
}

#ifdef MRB_HAL_IO_HAS_OWNER
/* File::Stat#__owner: MRB_IO_OWNER_* or'ed, which owned?, grpowned?,
   readable? and the others read */
static mrb_value
stat_owner(mrb_state *mrb, mrb_value self)
{
  return mrb_fixnum_value(mrb_hal_io_owner(mrb, stat_self(mrb, self)));
}
#endif

static const mrb_mt_entry stat_rom_entries[] = {
  MRB_MT_ENTRY(stat_init,      MRB_SYM(initialize),      MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(stat_init_copy, MRB_SYM(initialize_copy), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(stat_dev,       MRB_SYM(dev),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_ino,       MRB_SYM(ino),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_mode,      MRB_SYM(mode),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_nlink,     MRB_SYM(nlink),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_uid,       MRB_SYM(uid),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_gid,       MRB_SYM(gid),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_rdev,      MRB_SYM(rdev),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_size,      MRB_SYM(size),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_blksize,   MRB_SYM(blksize), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_blocks,    MRB_SYM(blocks),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_atime,     MRB_SYM(__atime), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_mtime,     MRB_SYM(__mtime), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(stat_ctime,     MRB_SYM(__ctime), MRB_ARGS_NONE()),
#ifdef MRB_HAL_IO_HAS_OWNER
  MRB_MT_ENTRY(stat_owner,     MRB_SYM(__owner), MRB_ARGS_NONE()),
#endif
};

void
mrb_mruby_io_stat_gem_init(mrb_state *mrb)
{
  struct RClass *io = mrb_class_get_id(mrb, MRB_SYM(IO));
  struct RClass *file = mrb_class_get_id(mrb, MRB_SYM(File));
  struct RClass *stat = mrb_define_class_under_id(mrb, file, MRB_SYM(Stat), mrb->object_class);

  MRB_SET_INSTANCE_TT(stat, MRB_TT_CDATA);
  MRB_MT_INIT_ROM(mrb, stat, stat_rom_entries);
  mrb_define_class_method_id(mrb, file, MRB_SYM(stat),  file_s_stat,  MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, file, MRB_SYM(lstat), file_s_lstat, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, io,   MRB_SYM(stat),  io_stat,    MRB_ARGS_NONE());
  mrb_define_method_id(mrb, file, MRB_SYM(lstat), file_lstat, MRB_ARGS_NONE());
}

void
mrb_mruby_io_stat_gem_final(mrb_state *mrb)
{
}
