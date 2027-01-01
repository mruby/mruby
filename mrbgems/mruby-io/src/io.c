/*
** io.c - IO class
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/hash.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/io.h>
#include <mruby/error.h>
#include <mruby/internal.h>
#include "io_hal.h"

#include <sys/types.h>
#include <sys/stat.h>

/* A descriptor and the bytes moved through it go through the HAL, so what a
   platform is asked for here is the open flags it names and the way it
   reports a child's exit. */
#if defined(_WIN32)
  #include <winsock.h>    /* getsockopt(), to tell a socket from a descriptor */
  #include <io.h>         /* _setmode() */
  #include <stdlib.h>
  #define WEXITSTATUS(x) (x)

  #ifndef O_TMPFILE
    #define O_TMPFILE O_TEMPORARY
  #endif

#else
  #include <sys/wait.h>   /* WEXITSTATUS() */
  #include <unistd.h>
#endif

#ifdef _MSC_VER
typedef mrb_int pid_t;
#endif

#include <fcntl.h>

#include <errno.h>
#include <stdlib.h>
#include <string.h>

#define OPEN_ACCESS_MODE_FLAGS (O_RDONLY | O_WRONLY | O_RDWR)
#define OPEN_RDONLY_P(f)       ((mrb_bool)(((f) & OPEN_ACCESS_MODE_FLAGS) == O_RDONLY))
#define OPEN_WRONLY_P(f)       ((mrb_bool)(((f) & OPEN_ACCESS_MODE_FLAGS) == O_WRONLY))
#define OPEN_RDWR_P(f)         ((mrb_bool)(((f) & OPEN_ACCESS_MODE_FLAGS) == O_RDWR))
#define OPEN_READABLE_P(f)     ((mrb_bool)(OPEN_RDONLY_P(f) || OPEN_RDWR_P(f)))
#define OPEN_WRITABLE_P(f)     ((mrb_bool)(OPEN_WRONLY_P(f) || OPEN_RDWR_P(f)))

static void io_free(mrb_state *mrb, void *ptr);
struct mrb_data_type mrb_io_type = { "IO", io_free };


static int io_modestr_to_flags(mrb_state *mrb, const char *modestr);
static int io_mode_to_flags(mrb_state *mrb, mrb_value mode);
static int io_fill_buf_comp(mrb_state *mrb, struct mrb_io *fptr);
static void io_buf_reset(struct mrb_io_buf *buf);
static void io_buf_shift(struct mrb_io_buf *buf, mrb_int n);
static void fptr_finalize(mrb_state *mrb, struct mrb_io *fptr, int quiet);

/* Every method that touches the stream starts here; only the ones that give a
   descriptor up rather than use it go on to accept a closed one. */
static struct mrb_io*
io_get_fptr(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = (struct mrb_io*)mrb_data_get_ptr(mrb, io, &mrb_io_type);
  if (fptr == NULL) {
    mrb_raise(mrb, E_IO_ERROR, "uninitialized stream");
  }
  return fptr;
}

static struct mrb_io*
io_get_open_fptr(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_fptr(mrb, io);
  if (fptr->fd < 0) {
    mrb_raise(mrb, E_IO_ERROR, "closed stream");
  }
  return fptr;
}

#ifdef MRB_HAL_IO_HAS_SPAWN_PROCESS
static void
io_set_process_status(mrb_state *mrb, pid_t pid, int status)
{
  struct RClass *c_status = NULL;
  mrb_value v;

  if (mrb_class_defined_id(mrb, MRB_SYM(Process))) {
    struct RClass *c_process = mrb_module_get_id(mrb, MRB_SYM(Process));
    if (mrb_const_defined(mrb, mrb_obj_value(c_process), MRB_SYM(Status))) {
      c_status = mrb_class_get_under_id(mrb, c_process, MRB_SYM(Status));
    }
  }
  if (c_status != NULL) {
    /* What this needs is the status object, and asking the class for `new` is
       not the way to it: mrb_obj_new() allocates one and hands #initialize the
       pid and the raw status, which is the path mruby-process takes itself.
       CRuby's Process::Status has no `new` to call. */
    mrb_value argv[2];

    argv[0] = mrb_fixnum_value(pid);
    argv[1] = mrb_fixnum_value(status);
    v = mrb_obj_new(mrb, c_status, 2, argv);
  }
  else {
    v = mrb_fixnum_value(WEXITSTATUS(status));
  }
  mrb_gv_set(mrb, mrb_intern_lit(mrb, "$?"), v);
}
#endif

static mrb_noreturn void
mode_error(mrb_state *mrb, const char *mode)
{
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "illegal access mode %s", mode);
}

static int
io_modestr_to_flags(mrb_state *mrb, const char *mode)
{
  int flags;
  const char *m = mode;

  switch (*m++) {
    case 'r':
      flags = O_RDONLY;
      break;
    case 'w':
      flags = O_WRONLY | O_CREAT | O_TRUNC;
      break;
    case 'a':
      flags = O_WRONLY | O_CREAT | O_APPEND;
      break;
    default:
      mode_error(mrb, mode);
  }

  while (*m) {
    switch (*m++) {
      case 'b':
#ifdef O_BINARY
        flags |= O_BINARY;
#endif
        break;
      case 'x':
        if (mode[0] != 'w') mode_error(mrb, mode);
        flags |= O_EXCL;
        break;
      case '+':
        flags = (flags & ~OPEN_ACCESS_MODE_FLAGS) | O_RDWR;
        break;
      case ':':
        /* the encoding follows ("r:UTF-8"); io_mode_binary_p() reads it */
        return flags;
      default:
        mode_error(mrb, mode);
    }
  }

  return flags;
}

/* whether `p` (`len` bytes) spells `name`, letter case aside */
static mrb_bool
io_enc_name_p(const char *p, mrb_int len, const char *name)
{
  mrb_int i;

  for (i = 0; i < len && name[i]; i++) {
    if (TOLOWER(p[i]) != TOLOWER(name[i])) return FALSE;
  }
  return i == len && name[i] == '\0';
}

/* An encoding, as a mode names it after its ':' ("r:UTF-8",
   "rb:BOM|UTF-8:UTF-8") or the encoding: and external_encoding: options do.
   mruby reads UTF-8 and binary only: ASCII-8BIT and BINARY make the stream
   binary, and "BOM|" has a UTF-8 byte order mark at the start skipped. Any
   other name reads as UTF-8; CRuby too ignores a name it does not know. The
   part after a second ':', the internal encoding, is mruby's own anyway.
   `*named` is set, since a named encoding decides what a read answers. */
static void
io_enc_parse(const char *p, mrb_int len, mrb_bool *named, mrb_bool *binary, mrb_bool *bom)
{
  const char *colon = (const char*)memchr(p, ':', len);
  if (colon) len = colon - p;
  if (len >= 4 && io_enc_name_p(p, 4, "BOM|")) {
    *bom = TRUE;
    p += 4;
    len -= 4;
  }
  if (len == 0) return;
  *named = TRUE;
  *binary = io_enc_name_p(p, len, "BINARY") || io_enc_name_p(p, len, "ASCII-8BIT");
}

/* Does the stream read binary strings? The mode ("rb", "wb+", ... or
   File::BINARY) or the binmode: option says so, unless an encoding is named
   ("r:BINARY", "rb:UTF-8", or the encoding: or external_encoding: option),
   which decides, as in CRuby. `*fd_binary` tells whether the descriptor
   itself is put in binary mode (no newline conversion), which "b" and a
   binary encoding do, `*bom` whether a byte order mark is skipped, and
   `*enc_named` whether an encoding is named at all. */
static mrb_bool
io_mode_binary_p(mrb_state *mrb, mrb_value mode, mrb_value opt, mrb_bool *fd_binary, mrb_bool *bom, mrb_bool *enc_named)
{
  mrb_bool binary = FALSE, named = FALSE, enc_binary = FALSE;

  *bom = FALSE;
  if (mrb_string_p(mode)) {
    const char *p = RSTRING_PTR(mode);
    mrb_int len = RSTRING_LEN(mode);
    const char *colon = (const char*)memchr(p, ':', len);
    mrb_int flen = colon ? colon - p : len;

    binary = memchr(p, 'b', flen) != NULL;
    if (colon) io_enc_parse(colon + 1, len - flen - 1, &named, &enc_binary, bom);
  }
  else if (mrb_integer_p(mode)) {
    binary = (mrb_integer(mode) & MRB_O_BINARY) != 0;
  }
  if (!mrb_nil_p(opt)) {
    static const mrb_sym keys[] = { MRB_SYM(encoding), MRB_SYM(external_encoding) };
    mrb_value v = mrb_hash_get(mrb, opt, mrb_symbol_value(MRB_SYM(binmode)));
    if (mrb_test(v)) binary = TRUE;
    for (int i = 0; i < 2; i++) {
      v = mrb_hash_get(mrb, opt, mrb_symbol_value(keys[i]));
      if (mrb_string_p(v)) io_enc_parse(RSTRING_PTR(v), RSTRING_LEN(v), &named, &enc_binary, bom);
    }
  }
  *fd_binary = binary || enc_binary;
  *enc_named = named;
  return named ? enc_binary : binary;
}

/* On Windows the CRT turns CRLF into LF on a descriptor left in text mode,
   which is what a mode without "b" leaves it in: binary mode is the
   descriptor's to keep, not only a flag of ours. */
static void
io_fd_binmode(struct mrb_io *fptr)
{
#ifdef _WIN32
  /* a Winsock handle is no CRT descriptor, and IO#initialize runs before
     the socket says it is one */
  DWORD err;
  int len = sizeof(err);
  if (fptr->is_socket ||
      getsockopt(fptr->fd, SOL_SOCKET, SO_ERROR, (char*)&err, &len) == 0) {
    return;
  }
  if (fptr->fd >= 0) _setmode(fptr->fd, _O_BINARY);
  if (fptr->fd2 >= 0) _setmode(fptr->fd2, _O_BINARY);
#else
  (void)fptr;
#endif
}

/* How far the descriptor is ahead of the caller: the bytes of the file that
   the read-ahead was made from. On Windows a descriptor in text mode turns
   CRLF into LF, so those can be more than the buffer holds. The bytes in
   front of the descriptor's position are read again as they are, and matched
   with the buffer from its end. */
static mrb_int
io_readahead_len(mrb_state *mrb, struct mrb_io *fptr)
{
  if (fptr->buf == NULL) return 0;
  mrb_int len = fptr->buf->len;
#ifdef _WIN32
  if (len == 0 || fptr->is_socket) return len;
  int omode = _setmode(fptr->fd, _O_BINARY);
  if (omode == -1 || (omode & _O_BINARY)) return len;

  __int64 end = _lseeki64(fptr->fd, 0, SEEK_CUR);
  if (end > 0) {
    const char *mem = fptr->buf->mem + fptr->buf->start;
    __int64 pos = end;
    mrb_int i = len;
    char raw[512];

    /* _read() that ends between CR and LF leaves the CR out, for the next one
       to begin with the LF */
    if (_lseeki64(fptr->fd, end - 1, SEEK_SET) != -1 && _read(fptr->fd, raw, 2) == 2 &&
        raw[0] == '\r' && raw[1] == '\n') {
      pos--;
    }
    while (i > 0 && pos > 0) {
      int n = pos < (__int64)sizeof(raw) ? (int)pos : (int)sizeof(raw);
      if (_lseeki64(fptr->fd, pos - n, SEEK_SET) == -1 || _read(fptr->fd, raw, n) != n) break;
      int j = n;
      while (i > 0 && j > 0) {
        if (mem[i-1] == '\n' && raw[j-1] == '\n') {
          if (j == 1 && pos > n) break;  /* what is in front of it comes with the next bytes */
          if (j > 1 && raw[j-2] == '\r') j--;
        }
        i--; j--;
      }
      pos -= n - j;
    }
    _lseeki64(fptr->fd, end, SEEK_SET);
    /* what is left is no part of the file, as from ungetc */
    len = (mrb_int)(end - pos) + i;
  }
  _setmode(fptr->fd, omode);
#else
  (void)mrb;
#endif
  return len;
}

static int
io_mode_to_flags(mrb_state *mrb, mrb_value mode)
{
  if (mrb_nil_p(mode)) {
    return O_RDONLY;
  }
  else if (mrb_string_p(mode)) {
    return io_modestr_to_flags(mrb, RSTRING_CSTR(mrb, mode));
  }
  else {
    int flags = 0;
    mrb_int flags0 = mrb_as_int(mrb, mode);

    switch (flags0 & MRB_O_ACCMODE) {
      case MRB_O_RDONLY:
        flags |= O_RDONLY;
        break;
      case MRB_O_WRONLY:
        flags |= O_WRONLY;
        break;
      case MRB_O_RDWR:
        flags |= O_RDWR;
        break;
      default:
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "illegal access mode %v", mode);
    }

    if (flags0 & MRB_O_APPEND)        flags |= O_APPEND;
    if (flags0 & MRB_O_CREAT)         flags |= O_CREAT;
    if (flags0 & MRB_O_EXCL)          flags |= O_EXCL;
    if (flags0 & MRB_O_TRUNC)         flags |= O_TRUNC;
#ifdef O_NONBLOCK
    if (flags0 & MRB_O_NONBLOCK)      flags |= O_NONBLOCK;
#endif
#ifdef O_NOCTTY
    if (flags0 & MRB_O_NOCTTY)        flags |= O_NOCTTY;
#endif
#ifdef O_BINARY
    if (flags0 & MRB_O_BINARY)        flags |= O_BINARY;
#endif
#ifdef O_SHARE_DELETE
    if (flags0 & MRB_O_SHARE_DELETE)  flags |= O_SHARE_DELETE;
#endif
#ifdef O_SYNC
    if (flags0 & MRB_O_SYNC)          flags |= O_SYNC;
#endif
#ifdef O_DSYNC
    if (flags0 & MRB_O_DSYNC)         flags |= O_DSYNC;
#endif
#ifdef O_RSYNC
    if (flags0 & MRB_O_RSYNC)         flags |= O_RSYNC;
#endif
#ifdef O_NOFOLLOW
    if (flags0 & MRB_O_NOFOLLOW)      flags |= O_NOFOLLOW;
#endif
#ifdef O_NOATIME
    if (flags0 & MRB_O_NOATIME)       flags |= O_NOATIME;
#endif
#ifdef O_DIRECT
    if (flags0 & MRB_O_DIRECT)        flags |= O_DIRECT;
#endif
#ifdef O_TMPFILE
    if (flags0 & MRB_O_TMPFILE)       flags |= O_TMPFILE;
#endif

    return flags;
  }
}

static void
io_fd_cloexec(mrb_state *mrb, int fd)
{
#if defined(F_GETFD) && defined(F_SETFD) && defined(FD_CLOEXEC)
  int flags = mrb_hal_io_fcntl(mrb, fd, F_GETFD, 0);
  int flags2;

  if (flags < 0) {
    mrb_sys_fail(mrb, "cloexec GETFD");
  }
  if (fd <= 2) {
    flags2 = flags & ~FD_CLOEXEC; /* Clear CLOEXEC for standard file descriptors: 0, 1, 2. */
  }
  else {
    flags2 = flags | FD_CLOEXEC; /* Set CLOEXEC for non-standard file descriptors: 3, 4, 5, ... */
  }
  if (flags != flags2) {
    if (mrb_hal_io_fcntl(mrb, fd, F_SETFD, flags2) < 0) {
      mrb_sys_fail(mrb, "cloexec SETFD");
    }
  }
#endif
}


static void
io_free(mrb_state *mrb, void *ptr)
{
  struct mrb_io *io = (struct mrb_io*)ptr;
  if (io != NULL) {
    fptr_finalize(mrb, io, TRUE);
    mrb_free(mrb, io);
  }
}

static void
io_init_buf(mrb_state *mrb, struct mrb_io *fptr)
{
  if (fptr->readable) {
    fptr->buf = (struct mrb_io_buf*)mrb_malloc(mrb, sizeof(struct mrb_io_buf));
    fptr->buf->start = 0;
    fptr->buf->len = 0;
  }
}

/* What the open flags say of the stream: its access, and what else opens a
   file the same way again. */
static void
io_set_flags(struct mrb_io *fptr, int flags)
{
  fptr->readable = OPEN_READABLE_P(flags);
  fptr->writable = OPEN_WRITABLE_P(flags);
  fptr->append = (flags & O_APPEND) != 0;
  fptr->creat = (flags & O_CREAT) != 0;
  fptr->trunc = (flags & O_TRUNC) != 0;
  fptr->excl = (flags & O_EXCL) != 0;
}

static int
io_flags(const struct mrb_io *fptr)
{
  int flags = fptr->writable ? (fptr->readable ? O_RDWR : O_WRONLY) : O_RDONLY;

  if (fptr->append) flags |= O_APPEND;
  if (fptr->creat) flags |= O_CREAT;
  if (fptr->trunc) flags |= O_TRUNC;
  if (fptr->excl) flags |= O_EXCL;
  return flags;
}

static struct mrb_io *
io_alloc(mrb_state *mrb)
{
  struct mrb_io *fptr = (struct mrb_io*)mrb_malloc(mrb, sizeof(struct mrb_io));
  fptr->fd = -1;
  fptr->fd2 = -1;
  fptr->pid = 0;
  fptr->buf = 0;
  fptr->readable = 0;
  fptr->writable = 0;
  fptr->sync = 0;
  fptr->eof = 0;
  fptr->is_socket = 0;
  fptr->close_fd = 1;
  fptr->close_fd2 = 1;
  fptr->binmode = 0;
  fptr->enc_named = 0;
  fptr->append = 0;
  fptr->creat = 0;
  fptr->trunc = 0;
  fptr->excl = 0;
  return fptr;
}

#ifndef MRB_HAL_IO_HAS_SPAWN_PROCESS
/* this port runs no command: unimplemented, and named as such so
   `respond_to?` can answer false */
# define io_s_popen mrb_notimplement_m
#else
struct popen_params {
  mrb_value klass;
  const char *cmd;
  int flags;
  int doexec;
  int opt_in, opt_out, opt_err;
};

static int
option_to_fd(mrb_state *mrb, mrb_value v)
{
  if (mrb_undef_p(v)) return -1;
  if (mrb_nil_p(v)) return -1;

  switch (mrb_type(v)) {
    case MRB_TT_CDATA: /* IO */
      return mrb_io_fileno(mrb, v);
    case MRB_TT_INTEGER:
#if MRB_INT_MAX > INT_MAX
      if (mrb_integer(v) < INT_MIN || mrb_integer(v) > INT_MAX) {
        mrb_raisef(mrb, E_RANGE_ERROR, "file descriptor out of range: %v", v);
      }
#endif
      return (int)mrb_integer(v);
    default:
      mrb_raise(mrb, E_ARGUMENT_ERROR, "wrong exec redirect action");
      break;
  }
  return -1; /* never reached */
}

static void
parse_popen_args(mrb_state *mrb, struct popen_params *p)
{
  mrb_value mode = mrb_nil_value();
  struct { mrb_value opt_in, opt_out, opt_err; } kv;
  mrb_sym knames[3] = {MRB_SYM(in), MRB_SYM(out), MRB_SYM(err)};
  const mrb_kwargs kw = {
    3, 0,
    knames,
    &kv.opt_in,
    NULL,
  };

  mrb_get_args(mrb, "zo:", &p->cmd, &mode, &kw);

  p->flags = io_mode_to_flags(mrb, mode);
  p->doexec = (strcmp("-", p->cmd) != 0);
  p->opt_in = option_to_fd(mrb, kv.opt_in);
  p->opt_out = option_to_fd(mrb, kv.opt_out);
  p->opt_err = option_to_fd(mrb, kv.opt_err);
}

static mrb_value
io_s_popen(mrb_state *mrb, mrb_value klass)
{
  struct popen_params p;
  p.klass = klass;
  int pid = 0;
  int pr[2] = { -1, -1 };  /* read pipe: parent reads, child writes */
  int pw[2] = { -1, -1 };  /* write pipe: parent writes, child reads */
  int readable, writable;
  int stdin_fd = -1, stdout_fd = -1, stderr_fd = -1;

  mrb->c->ci->mid = 0;
  parse_popen_args(mrb, &p);

  readable = OPEN_READABLE_P(p.flags);
  writable = OPEN_WRITABLE_P(p.flags);

  /* Create pipes for communication */
  if (readable) {
    if (mrb_hal_io_pipe(mrb, pr) == -1) {
      mrb_sys_fail(mrb, "pipe");
    }
  }

  if (writable) {
    if (mrb_hal_io_pipe(mrb, pw) == -1) {
      if (pr[0] != -1) {
        mrb_hal_io_close(mrb, pr[0]);
        mrb_hal_io_close(mrb, pr[1]);
      }
      mrb_sys_fail(mrb, "pipe");
    }
  }

  /* Set up child process file descriptors */
  if (p.doexec) {
    /* Child stdin: either write pipe read end or opt_in */
    stdin_fd = (p.opt_in != -1) ? p.opt_in : (writable ? pw[0] : -1);

    /* Child stdout: either read pipe write end or opt_out */
    stdout_fd = (p.opt_out != -1) ? p.opt_out : (readable ? pr[1] : -1);

    /* Child stderr: opt_err or stdout */
    stderr_fd = (p.opt_err != -1) ? p.opt_err : stdout_fd;

    /* Spawn child process using HAL */
    if (mrb_hal_io_spawn_process(mrb, p.cmd, stdin_fd, stdout_fd, stderr_fd, &pid) == -1) {
      int saved_errno = errno;
      if (readable) {
        mrb_hal_io_close(mrb, pr[0]);
        mrb_hal_io_close(mrb, pr[1]);
      }
      if (writable) {
        mrb_hal_io_close(mrb, pw[0]);
        mrb_hal_io_close(mrb, pw[1]);
      }
      errno = saved_errno;
      mrb_raisef(mrb, E_IO_ERROR, "command not found: %s", p.cmd);
    }

  }
  else {
    /* "-": the child is this program, reading and writing the pipes as its
       standard input and output */
    if (mrb_hal_io_fork_process(mrb, writable ? pw[0] : -1,
                                readable ? pr[1] : -1, &pid) == -1) {
      int saved_errno = errno;
      if (readable) {
        mrb_hal_io_close(mrb, pr[0]);
        mrb_hal_io_close(mrb, pr[1]);
      }
      if (writable) {
        mrb_hal_io_close(mrb, pw[0]);
        mrb_hal_io_close(mrb, pw[1]);
      }
      if (saved_errno == ENOSYS) {
        mrb_raise(mrb, E_NOTIMP_ERROR, "fork() function is unimplemented on this machine");
      }
      errno = saved_errno;
      mrb_sys_fail(mrb, "fork");
    }
    if (pid == 0) {
      /* the child: the port has moved its ends onto stdin and stdout */
      if (readable) mrb_hal_io_close(mrb, pr[0]);
      if (writable) mrb_hal_io_close(mrb, pw[1]);
      return mrb_nil_value();
    }
  }

  /* Close child ends of pipes in parent */
  if (readable) {
    mrb_hal_io_close(mrb, pr[1]);  /* close write end */
  }
  if (writable) {
    mrb_hal_io_close(mrb, pw[0]);  /* close read end */
  }

  /* Set up parent IO object */
  mrb_value io = mrb_obj_value(mrb_data_object_alloc(mrb, mrb_class_ptr(klass), NULL, &mrb_io_type));
  struct mrb_io *fptr = io_alloc(mrb);

  if (readable && writable) {
    fptr->fd = pr[0];      /* parent reads from here */
    fptr->fd2 = pw[1];     /* parent writes to here */
  }
  else if (readable) {
    fptr->fd = pr[0];      /* parent reads from here */
    fptr->fd2 = -1;
  }
  else {
    fptr->fd = pw[1];      /* parent writes to here */
    fptr->fd2 = -1;
  }

  fptr->pid = pid;
  io_set_flags(fptr, p.flags);
  io_init_buf(mrb, fptr);

  DATA_TYPE(io) = &mrb_io_type;
  DATA_PTR(io)  = fptr;
  return io;
}

/*
 * call-seq:
 *   IO.__exit_child(exc) -> never returns
 *
 * Ends the child IO.popen("-") ran a block in, as Process.fork does: _exc_
 * is nil when the block finished, and the exception that ended it
 * otherwise, a SystemExit giving its status and anything else reported
 * and giving failure.
 */
static mrb_value
io_s_exit_child(mrb_state *mrb, mrb_value klass)
{
  mrb_value exc = mrb_get_arg1(mrb);
  int status = EXIT_SUCCESS;

  if (mrb_exception_p(exc)) {
    struct RObject *e = mrb_obj_ptr(exc);
    if (MRB_EXC_EXIT_P(e)) {
      status = MRB_EXC_EXIT_STATUS(mrb, e);
    }
    else {
      mrb->exc = e;
      mrb_print_error(mrb);
      status = EXIT_FAILURE;
    }
  }
  exit(status);
  return mrb_nil_value();       /* not reached */
}
#endif /* MRB_HAL_IO_HAS_SPAWN_PROCESS */

static int
symdup(mrb_state *mrb, int fd, mrb_bool *failed)
{
  int new_fd;

  *failed = TRUE;
  if (fd < 0)
    return fd;

  new_fd = mrb_hal_io_dup(mrb, fd);
  if (new_fd >= 0) *failed = FALSE;  /* 0 is a descriptor, not a failure */
  return new_fd;
}

static mrb_value
io_init_copy(mrb_state *mrb, mrb_value copy)
{
  mrb_value orig = mrb_get_arg1(mrb);
  struct mrb_io *fptr_copy;
  struct mrb_io *fptr_orig;
  mrb_bool failed = TRUE;

  fptr_orig = io_get_open_fptr(mrb, orig);
  fptr_copy = (struct mrb_io*)DATA_PTR(copy);
  if (fptr_orig == fptr_copy) return copy;
  mrb_check_frozen(mrb, mrb_obj_ptr(copy));
  if (fptr_copy != NULL) {
    fptr_finalize(mrb, fptr_copy, FALSE);
    mrb_free(mrb, fptr_copy);
  }
  fptr_copy = (struct mrb_io*)io_alloc(mrb);
  fptr_copy->pid = fptr_orig->pid;
  io_set_flags(fptr_copy, io_flags(fptr_orig));
  fptr_copy->sync = fptr_orig->sync;
  fptr_copy->is_socket = fptr_orig->is_socket;
  fptr_copy->binmode = fptr_orig->binmode;
  fptr_copy->enc_named = fptr_orig->enc_named;

  io_init_buf(mrb, fptr_copy);

  DATA_TYPE(copy) = &mrb_io_type;
  DATA_PTR(copy) = fptr_copy;

  fptr_copy->fd = symdup(mrb, fptr_orig->fd, &failed);
  if (failed) {
    mrb_sys_fail(mrb, 0);
  }
  io_fd_cloexec(mrb, fptr_copy->fd);

  if (fptr_orig->fd2 != -1) {
    fptr_copy->fd2 = symdup(mrb, fptr_orig->fd2, &failed);
    if (failed) {
      /* `copy` is already reachable from the GC, so it outlives this error and
         is finalized later. Give up the descriptor rather than leaving it in
         `fd`, or that finalizer closes whatever has since reused the number. */
      int err = errno;
      mrb_hal_io_close(mrb, fptr_copy->fd);
      fptr_copy->fd = -1;
      errno = err;
      mrb_sys_fail(mrb, 0);
    }
    io_fd_cloexec(mrb, fptr_copy->fd2);
  }

  return copy;
}

static mrb_noreturn void
badfd_error(mrb_state *mrb)
{
  mrb_sys_fail(mrb, "bad file descriptor");
}

#if defined(_WIN32) && defined(_MSC_VER)
/* Stands in for the CRT's default invalid parameter handler, which ends the
   process. Doing nothing lets the call that tripped it return an error. */
static void
ignore_invalid_parameter(const wchar_t *expression, const wchar_t *function,
                         const wchar_t *file, unsigned int line, uintptr_t reserved)
{
  (void)expression; (void)function; (void)file; (void)line; (void)reserved;
}
#endif

static void
check_file_descriptor(mrb_state *mrb, mrb_int fd)
{
  struct stat sb;
  int fdi = (int)fd;

#if MRB_INT_MIN < INT_MIN || MRB_INT_MAX > INT_MAX
  if (fdi != fd) {
    errno = EBADF;
    badfd_error(mrb);
  }
#endif

#ifdef _WIN32
  /* A Winsock handle is not a CRT file descriptor, and fstat below cannot
     vouch for one, so ask Winsock before the CRT gets a say. */
  {
    DWORD err;
    int len = sizeof(err);

    if (getsockopt(fdi, SOL_SOCKET, SO_ERROR, (char*)&err, &len) == 0) {
      return;
    }
  }

  {
    int ok;
#ifdef _MSC_VER
    /* Asking the CRT about a descriptor it does not have invokes the invalid
       parameter handler, and the default one ends the process rather than
       returning: a bare IO.new(400) would take the program with it. A handler
       that does nothing leaves fstat to report the failure the way it reports
       any other. Thread-local, so an embedding program's own handler stands. */
    _invalid_parameter_handler prev =
      _set_thread_local_invalid_parameter_handler(ignore_invalid_parameter);
#endif
    ok = (fdi >= 0 && fstat(fdi, &sb) == 0);
#ifdef _MSC_VER
    _set_thread_local_invalid_parameter_handler(prev);
#endif
    if (ok) return;
    /* Whatever the CRT set errno to on the way out, what the caller asked is
       whether the descriptor is one, and it is not. */
    errno = EBADF;
    badfd_error(mrb);
  }
#endif /* _WIN32 */

  if (fstat(fdi, &sb) == 0) return;
  if (errno == EBADF) badfd_error(mrb);
}

/* "BOM|UTF-8": a UTF-8 byte order mark at the start is no text, and is
   skipped as the stream opens, as CRuby does. A read may hand over less than
   the whole mark, as a pipe's may, so reading goes on while what is there
   could still be one. */
static mrb_value
io_skip_bom(mrb_state *mrb, void *p)
{
  static const char bom[] = "\xEF\xBB\xBF";
  struct mrb_io *fptr = (struct mrb_io*)p;
  struct mrb_io_buf *buf = fptr->buf;

  while (buf->len < 3 && memcmp(buf->mem + buf->start, bom, buf->len) == 0) {
    if (io_fill_buf_comp(mrb, fptr) == 0) break;  /* the end, or no room */
  }
  if (buf->len >= 3 && memcmp(buf->mem + buf->start, bom, 3) == 0) {
    io_buf_shift(buf, 3);
  }
  return mrb_nil_value();
}

static mrb_value
io_init(mrb_state *mrb, mrb_value io)
{
  mrb_int fd;
  mrb_value mode = mrb_nil_value();
  mrb_value opt = mrb_nil_value();

  if (mrb_block_given_p(mrb)) {
    mrb_warn(mrb, "File.new() does not take block; use File.open() instead");
  }
  mrb_get_args(mrb, "i|oH", &fd, &mode, &opt);
  if (mrb_hash_p(mode) && mrb_nil_p(opt)) {
    /* IO.new(fd, autoclose: false): the keywords without a mode */
    opt = mode;
    mode = mrb_nil_value();
  }
  if (mrb_nil_p(mode) && !mrb_nil_p(opt)) {
    mode = mrb_hash_get(mrb, opt, mrb_symbol_value(MRB_SYM(mode)));
  }
  int flags = io_mode_to_flags(mrb, mode);
  /* the keyword options: autoclose: false keeps the descriptor open
   * after close and binmode: true sets binary mode; the others (path:,
   * ...) are accepted and left to the caller */
  mrb_bool autoclose = TRUE;
  if (!mrb_nil_p(opt)) {
    mrb_value v = mrb_hash_get(mrb, opt, mrb_symbol_value(MRB_SYM(autoclose)));
    if (!mrb_nil_p(v)) autoclose = mrb_test(v);
  }
  /* the lookups can run a Hash's default proc, which can initialize io
     again: ask them all before the struct below is freed and replaced */
  mrb_bool fd_binary, bom, enc_named;
  mrb_bool binmode = io_mode_binary_p(mrb, mode, opt, &fd_binary, &bom, &enc_named);
  /* after the lookups: one of them may have closed the descriptor */
  if (fd < 0 || fd > 2) check_file_descriptor(mrb, fd);

  struct mrb_io *fptr = (struct mrb_io*)DATA_PTR(io);
  if (fptr != NULL) {
    /* the old stream would close the descriptor it is asked to adopt,
       leaving io on a number the next open() hands out again */
    if (fd > 2 && ((fptr->fd == fd && fptr->close_fd) ||
                   (fptr->fd2 == fd && fptr->close_fd2))) {
      errno = EBADF;
      badfd_error(mrb);
    }
    fptr_finalize(mrb, fptr, TRUE);
    mrb_free(mrb, fptr);
  }
  fptr = io_alloc(mrb);

  DATA_TYPE(io) = &mrb_io_type;
  DATA_PTR(io) = fptr;

  fptr->fd = (int)fd;
  io_set_flags(fptr, flags);
  fptr->close_fd = autoclose;
  fptr->close_fd2 = autoclose;
  fptr->binmode = binmode;
  fptr->enc_named = enc_named;
  if (fd_binary) io_fd_binmode(fptr);
  io_init_buf(mrb, fptr);
  if (bom && fptr->readable) {
    mrb_bool error;
    mrb_value exc = mrb_protect_error(mrb, io_skip_bom, fptr, &error);
    if (error) {
      /* the stream did not open: the descriptor stays the caller's to
         close, as it is when IO.new raises before taking it */
      fptr->fd = -1;
      fptr->fd2 = -1;
      mrb_exc_raise(mrb, exc);
    }
  }
  return io;
}

static void
fptr_finalize(mrb_state *mrb, struct mrb_io *fptr, int quiet)
{
  int saved_errno = 0;
  int limit = quiet ? 3 : 0;

  if (fptr == NULL) {
    return;
  }

  if (fptr->fd >= limit) {
#ifdef _WIN32
    if (fptr->is_socket) {
      if (fptr->close_fd && closesocket(fptr->fd) != 0) {
        saved_errno = WSAGetLastError();
      }
      fptr->fd = -1;
    }
#endif
    if (fptr->fd != -1 && fptr->close_fd) {
      if (mrb_hal_io_close(mrb, fptr->fd) == -1) {
        saved_errno = errno;
      }
    }
    fptr->fd = -1;
  }

  if (fptr->fd2 >= limit) {
    if (fptr->close_fd2 && mrb_hal_io_close(mrb, fptr->fd2) == -1) {
      if (saved_errno == 0) {
        saved_errno = errno;
      }
    }
    fptr->fd2 = -1;
  }

#ifdef MRB_HAL_IO_HAS_SPAWN_PROCESS
  if (fptr->pid != 0) {
    /* The pid is whatever mrb_hal_io_spawn_process() handed out, and only
       the port that made it knows what it names and how to wait on it. */
    int pid, status;
    do {
      pid = mrb_hal_io_waitpid(mrb, fptr->pid, &status, 0);
    } while (pid == -1 && errno == EINTR);
    if (!quiet && pid > 0 && pid == fptr->pid) {
      io_set_process_status(mrb, pid, status);
    }
    fptr->pid = 0;
    /* Note: we don't raise an exception when the wait fails */
  }
#endif

  if (fptr->buf) {
    mrb_free(mrb, fptr->buf);
    fptr->buf = NULL;
  }

  if (!quiet && saved_errno != 0) {
    errno = saved_errno;
    mrb_sys_fail(mrb, "fptr_finalize failed");
  }
}

static struct mrb_io*
io_get_read_fptr(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  if (!fptr->readable) {
    mrb_raise(mrb, E_IO_ERROR, "not opened for reading");
  }
  return fptr;
}

static struct mrb_io*
io_get_write_fptr(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  if (!fptr->writable) {
    mrb_raise(mrb, E_IO_ERROR, "not opened for writing");
  }
  return fptr;
}

static int
io_get_write_fd(struct mrb_io *fptr)
{
  if (fptr->fd2 == -1) {
    return fptr->fd;
  }
  else {
    return fptr->fd2;
  }
}

static mrb_value
io_isatty(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  if (mrb_hal_io_isatty(mrb, fptr->fd) == 0)
    return mrb_false_value();
  return mrb_true_value();
}

static mrb_value
io_s_for_fd(mrb_state *mrb, mrb_value klass)
{
  struct RClass *c = mrb_class_ptr(klass);
  enum mrb_vtype ttype = MRB_INSTANCE_TT(c);

  /* copied from mrb_instance_alloc() */
  if (ttype == 0) ttype = MRB_TT_OBJECT;

  mrb_value obj = mrb_obj_value((struct RObject*)mrb_obj_alloc(mrb, ttype, c));
  return io_init(mrb, obj);
}

static mrb_value
io_s_sysclose(mrb_state *mrb, mrb_value klass)
{
  mrb_int fd;
  mrb->c->ci->mid = 0;
  mrb_get_args(mrb, "i", &fd);
  if (mrb_hal_io_close(mrb, (int)fd) == -1) {
    mrb_sys_fail(mrb, "close");
  }
  return mrb_fixnum_value(0);
}

static int
io_cloexec_open(mrb_state *mrb, const char *pathname, int flags, mrb_int mode)
{
  int retry = FALSE;
  char *fname = mrb_locale_from_utf8(pathname, -1);
  int fd;

#ifdef O_CLOEXEC
  /* O_CLOEXEC is available since Linux 2.6.23.  Linux 2.6.18 silently ignore it. */
  flags |= O_CLOEXEC;
#elif defined O_NOINHERIT
  flags |= O_NOINHERIT;
#endif
reopen:
  fd = mrb_hal_io_open(mrb, fname, flags, mode);
  if (fd == -1) {
    if (!retry) {
      switch (errno) {
      case ENFILE:
      case EMFILE:
        mrb_garbage_collect(mrb);
        retry = TRUE;
        goto reopen;
      }
    }
    mrb_sys_fail(mrb, RSTRING_CSTR(mrb, mrb_format(mrb, "open %s", pathname)));
  }
  mrb_locale_free(fname);

  if (fd <= 2) {
    io_fd_cloexec(mrb, fd);
  }
  return fd;
}

static mrb_value
io_s_sysopen(mrb_state *mrb, mrb_value klass)
{
  mrb_value path = mrb_nil_value();
  mrb_value mode = mrb_nil_value();
  mrb_value perm_v = mrb_nil_value();

  /* a nil permission is the default one, as an omitted one is */
  mrb_get_args(mrb, "o|oo", &path, &mode, &perm_v);
  path = mrb_io_path(mrb, path);
  mrb_int perm = mrb_nil_p(perm_v) ? -1 : mrb_as_int(mrb, perm_v);
  if (perm < 0) {
    perm = 0666;
  }

  const char *pat = RSTRING_CSTR(mrb, path);
  int flags = io_mode_to_flags(mrb, mode);
  mrb_int fd = io_cloexec_open(mrb, pat, flags, perm);
  return mrb_fixnum_value(fd);
}

/* Standard input stays readable, and standard output and error writable: what
   uses them, here or in a child process, is not told of the reopen. */
static void
io_reopen_check_access(mrb_state *mrb, const struct mrb_io *fptr, mrb_bool readable, mrb_bool writable)
{
  if (fptr->fd < 0 || fptr->fd > 2) return;
  if (fptr->fd == 0 ? (fptr->readable && !readable) : (fptr->writable && !writable)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "can't change access mode of a standard stream");
  }
}

/* The buffer for reading what the stream is reopened with. It is allocated
   before anything changes, as that can raise. */
static void
io_reopen_reserve_buf(mrb_state *mrb, struct mrb_io *fptr)
{
  if (fptr->buf == NULL) {
    fptr->buf = (struct mrb_io_buf*)mrb_malloc(mrb, sizeof(struct mrb_io_buf));
    io_buf_reset(fptr->buf);
  }
}

/* File#path follows the reopen */
static void
io_reopen_path(mrb_state *mrb, mrb_value io, mrb_value path)
{
  if (mrb_obj_is_kind_of(mrb, io, mrb_class_get_id(mrb, MRB_SYM(File)))) {
    mrb_iv_set(mrb, io, MRB_IVSYM(path), path);
  }
}

static void
io_reopen_io(mrb_state *mrb, mrb_value io, mrb_value other)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  struct mrb_io *orig = io_get_open_fptr(mrb, other);

  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  if (fptr == orig) return;
#ifdef _WIN32
  /* a Winsock handle is no CRT descriptor, for _dup2() to take */
  if (fptr->is_socket || orig->is_socket) {
    mrb_raise(mrb, E_NOTIMP_ERROR, "reopen of a socket");
  }
#endif
  /* with two descriptors, it is the one to read that takes the number */
  io_reopen_check_access(mrb, fptr, orig->readable, orig->writable && orig->fd2 < 0);
  if (orig->readable) io_reopen_reserve_buf(mrb, fptr);

  /* the write end of its own; its number is no one's to know */
  int fd2 = -1;
  if (orig->fd2 >= 0) {
    fd2 = mrb_hal_io_dup(mrb, orig->fd2);
    if (fd2 >= 0 && fd2 == fptr->fd) {
      /* the number to keep, when another IO has closed it */
      int n = mrb_hal_io_dup(mrb, orig->fd2);
      int err = errno;
      mrb_hal_io_close(mrb, fd2);
      errno = err;
      fd2 = n;
    }
    if (fd2 < 0) mrb_sys_fail(mrb, "dup");
  }
  if (fptr->fd != orig->fd && mrb_hal_io_dup2(mrb, orig->fd, fptr->fd) < 0) {
    int err = errno;
    if (fd2 >= 0) mrb_hal_io_close(mrb, fd2);
    errno = err;
    mrb_sys_fail(mrb, "dup2");
  }
  /* the same number, when another IO has closed it */
  if (fptr->fd2 >= 0 && fptr->close_fd2 && fptr->fd2 != fd2) mrb_hal_io_close(mrb, fptr->fd2);
  fptr->fd2 = fd2;
  fptr->close_fd2 = 1;

  /* The two share a position from here on, which is where the caller of
     `other` is and not the end of what it read ahead. What cannot be given
     back, as from a pipe, stays with `other`. */
  if (orig->buf && orig->buf->len > 0 &&
      mrb_hal_io_lseek(mrb, orig->fd, -io_readahead_len(mrb, orig), MRB_IO_SEEK_CUR) >= 0) {
    io_buf_reset(orig->buf);
  }
  if (fptr->buf) io_buf_reset(fptr->buf);

  /* `pid` stays: each stream waits for the child it started */
  io_set_flags(fptr, io_flags(orig));
  fptr->eof = 0;
  fptr->sync = orig->sync;
  fptr->is_socket = orig->is_socket;
  fptr->binmode = orig->binmode;
  fptr->enc_named = orig->enc_named;
  io_reopen_path(mrb, io, mrb_iv_get(mrb, other, MRB_IVSYM(path)));
}

/*
 * call-seq:
 *   ios.reopen(other_io)              -> ios
 *   ios.reopen(path, mode, **options) -> ios
 *
 * Reopens the stream with what `other_io` reads from or writes to, or with
 * the file at `path`. The stream keeps its file descriptor number, so a child
 * process started afterwards has a reopened standard stream too.
 *
 * With an IO, the stream takes its position and its mode. With a path, the
 * mode and the options are those of IO.new, and without them the stream
 * keeps the mode it has. Standard input has to stay readable, and standard
 * output and error writable.
 *
 * Unlike in CRuby, the class of the stream does not change.
 *
 *   $stdout.reopen("out.log", "w")
 *   $stdout.reopen(w)
 */
static mrb_value
io_reopen(mrb_state *mrb, mrb_value io)
{
  mrb_value arg, mode = mrb_nil_value(), opt = mrb_nil_value();
  mrb_int argc = mrb_get_args(mrb, "o|oH", &arg, &mode, &opt);

  io_get_fptr(mrb, io);
  if (argc == 1) {
    mrb_value other = arg;
    if (!mrb_data_check_get_ptr(mrb, other, &mrb_io_type) &&
        mrb_respond_to(mrb, other, MRB_SYM(to_io))) {
      other = mrb_funcall_argv(mrb, other, MRB_SYM(to_io), 0, NULL);
      if (!mrb_nil_p(other) && !mrb_data_check_get_ptr(mrb, other, &mrb_io_type)) {
        mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %T to IO (%T#to_io gives %T)", arg, arg, other);
      }
    }
    if (mrb_data_check_get_ptr(mrb, other, &mrb_io_type)) {
      io_reopen_io(mrb, io, other);
      return io;
    }
  }

  if (mrb_hash_p(mode) && mrb_nil_p(opt)) {
    opt = mode;
    mode = mrb_nil_value();
  }
  if (mrb_nil_p(mode) && !mrb_nil_p(opt)) {
    mode = mrb_hash_get(mrb, opt, mrb_symbol_value(MRB_SYM(mode)));
  }
  mrb_bool keep = mrb_nil_p(mode) && mrb_nil_p(opt);
  mrb_bool fd_binary = FALSE, bom = FALSE, enc_named = FALSE, binmode = FALSE;
  int flags = 0;
  if (!keep) {
    flags = io_mode_to_flags(mrb, mode);
    binmode = io_mode_binary_p(mrb, mode, opt, &fd_binary, &bom, &enc_named);
  }
  mrb_value path = mrb_io_path(mrb, arg);
  const char *cpath = RSTRING_CSTR(mrb, path);

  /* no Ruby runs from here on, which could close the stream */
  struct mrb_io *fptr = io_get_fptr(mrb, io);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
#ifdef _WIN32
  if (fptr->is_socket) mrb_raise(mrb, E_NOTIMP_ERROR, "reopen of a socket");
#endif
  if (keep) {
    flags = io_flags(fptr);
    binmode = fd_binary = fptr->binmode;
#ifdef _WIN32
    /* "rb:UTF-8" leaves the stream without `binmode`, but not the descriptor */
    if (fptr->fd >= 0) {
      int omode = _setmode(fptr->fd, _O_BINARY);
      if (omode != -1) {
        fd_binary = (omode & _O_BINARY) != 0;
        _setmode(fptr->fd, omode);
      }
    }
#endif
    enc_named = fptr->enc_named;
  }
  io_reopen_check_access(mrb, fptr, OPEN_READABLE_P(flags), OPEN_WRITABLE_P(flags));
  if (OPEN_READABLE_P(flags)) io_reopen_reserve_buf(mrb, fptr);

  int fd = io_cloexec_open(mrb, cpath, flags, 0666);
  if (fptr->fd < 0) {
    /* a closed stream has no number to keep */
    fptr->fd = fd;
    fptr->close_fd = 1;
  }
  else if (fptr->fd != fd) {  /* the same number, when another IO has closed it */
    int n = mrb_hal_io_dup2(mrb, fd, fptr->fd);
    int err = errno;
    mrb_hal_io_close(mrb, fd);
    if (n < 0) {
      errno = err;
      mrb_sys_fail(mrb, "dup2");
    }
  }
  if (fptr->fd2 >= 0 && fptr->close_fd2) mrb_hal_io_close(mrb, fptr->fd2);
  fptr->fd2 = -1;

  if (fptr->buf) io_buf_reset(fptr->buf);
  io_set_flags(fptr, flags);
  fptr->eof = 0;
  fptr->is_socket = 0;
  fptr->binmode = binmode;
  fptr->enc_named = enc_named;
  if (fd_binary) io_fd_binmode(fptr);
  io_reopen_path(mrb, io, path);
  if (bom && fptr->readable) io_skip_bom(mrb, fptr);
  return io;
}

static void
eof_error(mrb_state *mrb)
{
  mrb_raise(mrb, E_EOF_ERROR, "end of file reached");
}

/* What a read hands back is binary (ASCII-8BIT in CRuby) when it was read
   by its length in bytes, as #read(length), #sysread and #pread read, or
   from a stream in binary mode; otherwise it keeps the default encoding. */
static mrb_value
io_str_binary(mrb_value str)
{
  if (mrb_string_p(str)) {
    RSTR_ENCODING_SET(mrb_str_ptr(str), MRB_STR_ENCODING_BINARY);
  }
  return str;
}

static mrb_value
io_str_read(struct mrb_io *fptr, mrb_value str)
{
  return fptr->binmode ? io_str_binary(str) : str;
}

/* A read by length is binary, but a buffer the caller hands in keeps its
   own encoding, as in CRuby. */
static mrb_value
io_str_bytes(mrb_value str, mrb_bool outbuf_given)
{
  return outbuf_given ? str : io_str_binary(str);
}

/* The unbuffered readers (#sysread, #pread) hand the descriptor a string of
   `maxlen` bytes and trim it to what arrived. A read of nothing is answered
   here with an empty string and asks the stream for nothing, not even to be
   open. Everything else takes the stream first and sizes the string after:
   growing a string hands it whatever the heap left in the new bytes, and
   only the read writes over them, so a stream that cannot be read must
   leave a caller's buffer as it was rather than filled with that memory.
   The stream is answered through `fptr`, NULL for the read of nothing. */
static mrb_value
io_sysread_buf(mrb_state *mrb, mrb_value io, mrb_value buf, mrb_int maxlen,
               struct mrb_io **fptr)
{
  *fptr = NULL;
  if (maxlen < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "negative expanding string size");
  }
  else if (maxlen == 0) {
    return mrb_str_new(mrb, NULL, 0);
  }

  *fptr = io_get_read_fptr(mrb, io);

  if (mrb_nil_p(buf)) {
    buf = mrb_str_new(mrb, NULL, maxlen);
  }

  if (RSTRING_LEN(buf) != maxlen) {
    buf = mrb_str_resize(mrb, buf, maxlen);
  }
  else {
    mrb_str_modify(mrb, RSTRING(buf));
  }
  return buf;
}

/* Raises SystemCallError for errno after emptying `buf`, which a failed
   read wrote nothing into. Shrinking the string may realloc, so errno is
   kept across it. */
static mrb_noreturn void
io_buf_sys_fail(mrb_state *mrb, mrb_value buf, const char *mesg)
{
  int e = errno;
  mrb_str_resize(mrb, buf, 0);
  errno = e;
  mrb_sys_fail(mrb, mesg);
}

static mrb_value
io_sysread_done(mrb_state *mrb, struct mrb_io *fptr, mrb_value buf, mrb_int n)
{
  if (n < 0) {
    /* The read wrote none of the bytes the string was sized for; they are
       the heap's, so the buffer is emptied as it is at the end of a stream. */
    io_buf_sys_fail(mrb, buf, "sysread failed");
  }
  if (RSTRING_LEN(buf) != n) {
    buf = mrb_str_resize(mrb, buf, n);
  }
  if (n == 0) {
    fptr->eof = 1;
    eof_error(mrb);
  }
  return buf;
}

static mrb_value
io_sysread(mrb_state *mrb, mrb_value io)
{
  mrb_value buf = mrb_nil_value();
  mrb_int maxlen;

  mrb_get_args(mrb, "i|S!", &maxlen, &buf);

  mrb_bool given = !mrb_nil_p(buf);
  struct mrb_io *fptr;
  buf = io_sysread_buf(mrb, io, buf, maxlen, &fptr);
  if (maxlen == 0) return io_str_binary(buf);
  mrb_int n = mrb_hal_io_read(mrb, fptr->fd, RSTRING_PTR(buf), (size_t)maxlen);
  return io_str_bytes(io_sysread_done(mrb, fptr, buf, n), given);
}

/* The bytes the stream read ahead (gets, read) come before the descriptor's:
   up to maxlen of them into dst, answering how many */
static mrb_int
io_take_buffered(struct mrb_io *fptr, char *dst, mrb_int maxlen)
{
  struct mrb_io_buf *buf = fptr->buf;
  if (buf == NULL || buf->len <= 0) return 0;
  mrb_int n = buf->len < maxlen ? buf->len : maxlen;
  memcpy(dst, buf->mem + buf->start, (size_t)n);
  io_buf_shift(buf, n);
  return n;
}

/*
 * call-seq:
 *   io.readpartial(maxlen, outbuf = nil) -> string
 *
 * Reads up to `maxlen` bytes: the bytes the stream read ahead first, else
 * what the descriptor has, waiting only until the first byte is there. At
 * the end of the stream raises EOFError, with `outbuf` emptied.
 */
static mrb_value
io_readpartial(mrb_state *mrb, mrb_value io)
{
  mrb_value buf = mrb_nil_value();
  mrb_int maxlen;

  mrb_get_args(mrb, "i|S!", &maxlen, &buf);

  mrb_bool given = !mrb_nil_p(buf);
  struct mrb_io *fptr;
  buf = io_sysread_buf(mrb, io, buf, maxlen, &fptr);
  if (maxlen == 0) return io_str_bytes(buf, given);
  mrb_int n = io_take_buffered(fptr, RSTRING_PTR(buf), maxlen);
  if (n == 0) {
    do {   /* retried when a signal interrupts the wait */
      n = mrb_hal_io_read(mrb, fptr->fd, RSTRING_PTR(buf), (size_t)maxlen);
    } while (n == -1 && errno == EINTR);
    if (n == -1) {
      io_buf_sys_fail(mrb, buf, "readpartial");
    }
    if (n == 0) {
      fptr->eof = 1;
      mrb_str_resize(mrb, buf, 0);
      eof_error(mrb);
    }
  }
  return io_str_bytes(mrb_str_resize(mrb, buf, n), given);
}

#ifdef O_NONBLOCK
/* O_NONBLOCK on the descriptor around one read or write: set here, put
   back by io_restore_flags unless it was set already */
static int
io_set_nonblock(mrb_state *mrb, int fd, int *saved)
{
  int flags = mrb_hal_io_fcntl(mrb, fd, F_GETFL, 0);
  if (flags == -1) return -1;
  *saved = flags;
  if (flags & O_NONBLOCK) return 0;
  return mrb_hal_io_fcntl(mrb, fd, F_SETFL, flags | O_NONBLOCK);
}

static void
io_restore_flags(mrb_state *mrb, int fd, int saved)
{
  int saved_errno = errno;
  if (!(saved & O_NONBLOCK)) {
    mrb_hal_io_fcntl(mrb, fd, F_SETFL, saved);
  }
  errno = saved_errno;
}

/* the exception: keyword of the non-blocking calls, true unless given false */
static mrb_bool
io_kw_exception(const mrb_value *kw_values)
{
  return mrb_undef_p(kw_values[0]) ? TRUE : mrb_test(kw_values[0]);
}

static struct RClass *
io_wait_error(mrb_state *mrb, mrb_sym name)
{
  return mrb_class_get_under_id(mrb, mrb_class_get_id(mrb, MRB_SYM(IO)), name);
}
#endif

/*
 * call-seq:
 *   io.read_nonblock(maxlen, outbuf = nil, exception: true) -> string, :wait_readable or nil
 *
 * Reads up to `maxlen` bytes without waiting: the bytes the stream read
 * ahead first, else what the descriptor has. With nothing there raises
 * IO::EAGAINWaitReadable, or answers :wait_readable when `exception` is
 * false; at the end of the stream raises EOFError, or answers nil. `outbuf`
 * is emptied in those cases.
 */
static mrb_value
io_read_nonblock(mrb_state *mrb, mrb_value io)
{
#ifndef O_NONBLOCK
  mrb_raise(mrb, E_NOTIMP_ERROR, "read_nonblock is not supported on this platform");
#else
  mrb_value buf = mrb_nil_value();
  mrb_int maxlen;
  const mrb_sym kw_names[] = { MRB_SYM(exception) };
  mrb_value kw_values[1];
  const mrb_kwargs kw = { 1, 0, kw_names, kw_values, NULL };

  mrb_get_args(mrb, "i|S!:", &maxlen, &buf, &kw);

  mrb_bool exception = io_kw_exception(kw_values);
  mrb_bool given = !mrb_nil_p(buf);
  struct mrb_io *fptr;
  buf = io_sysread_buf(mrb, io, buf, maxlen, &fptr);
  if (maxlen == 0) return io_str_bytes(buf, given);
  mrb_int n = io_take_buffered(fptr, RSTRING_PTR(buf), maxlen);
  if (n == 0) {
    int saved;
    if (io_set_nonblock(mrb, fptr->fd, &saved) == -1) {
      io_buf_sys_fail(mrb, buf, "fcntl");
    }
    do {
      n = mrb_hal_io_read(mrb, fptr->fd, RSTRING_PTR(buf), (size_t)maxlen);
    } while (n == -1 && errno == EINTR);
    io_restore_flags(mrb, fptr->fd, saved);
    if (n == -1) {
      if (errno == EAGAIN || errno == EWOULDBLOCK) {
        mrb_str_resize(mrb, buf, 0);
        if (!exception) return mrb_symbol_value(MRB_SYM(wait_readable));
        mrb_raise(mrb, io_wait_error(mrb, MRB_SYM(EAGAINWaitReadable)), "Resource temporarily unavailable - read would block");
      }
      io_buf_sys_fail(mrb, buf, "read_nonblock");
    }
    if (n == 0) {
      fptr->eof = 1;
      mrb_str_resize(mrb, buf, 0);
      if (!exception) return mrb_nil_value();
      eof_error(mrb);
    }
  }
  return io_str_bytes(mrb_str_resize(mrb, buf, n), given);
#endif
}

/*
 * call-seq:
 *   io.write_nonblock(string, exception: true) -> integer or :wait_writable
 *
 * Writes what the descriptor takes without waiting and answers how many
 * bytes that was. When it takes nothing raises IO::EAGAINWaitWritable, or
 * answers :wait_writable when `exception` is false.
 */
static mrb_value
io_write_nonblock(mrb_state *mrb, mrb_value io)
{
#ifndef O_NONBLOCK
  mrb_raise(mrb, E_NOTIMP_ERROR, "write_nonblock is not supported on this platform");
#else
  mrb_value str;
  const mrb_sym kw_names[] = { MRB_SYM(exception) };
  mrb_value kw_values[1];
  const mrb_kwargs kw = { 1, 0, kw_names, kw_values, NULL };

  mrb_get_args(mrb, "S:", &str, &kw);

  mrb_bool exception = io_kw_exception(kw_values);
  int fd = io_get_write_fd(io_get_write_fptr(mrb, io));
  int saved;
  if (io_set_nonblock(mrb, fd, &saved) == -1) {
    mrb_sys_fail(mrb, "fcntl");
  }
  mrb_int n;
  do {
    n = mrb_hal_io_write(mrb, fd, RSTRING_PTR(str), (size_t)RSTRING_LEN(str));
  } while (n == -1 && errno == EINTR);
  io_restore_flags(mrb, fd, saved);
  if (n == -1) {
    if (errno == EAGAIN || errno == EWOULDBLOCK) {
      if (!exception) return mrb_symbol_value(MRB_SYM(wait_writable));
      mrb_raise(mrb, io_wait_error(mrb, MRB_SYM(EAGAINWaitWritable)), "Resource temporarily unavailable - write would block");
    }
    mrb_sys_fail(mrb, "write_nonblock");
  }
  return mrb_int_value(mrb, n);
#endif
}

/*
 * call-seq:
 *   io.to_io -> io
 *
 * The IO itself, as what IO.select and the socket library ask of their
 * arguments.
 */
static mrb_value
io_to_io(mrb_state *mrb, mrb_value io)
{
  return io;
}

static mrb_value
io_seek_to(mrb_state *mrb, struct mrb_io *fptr, mrb_int offset, mrb_int whence)
{
  off_t pos = (off_t)mrb_hal_io_lseek(mrb, fptr->fd, offset, (int)whence);
  if (pos == -1) {
    mrb_sys_fail(mrb, "sysseek");
  }
  fptr->eof = 0;
  if (sizeof(off_t) > sizeof(mrb_int) && pos > (off_t)MRB_INT_MAX) {
    mrb_raise(mrb, E_IO_ERROR, "sysseek reached too far for mrb_int");
  }
  return mrb_int_value(mrb, (mrb_int)pos);
}

static void
io_seek_args(mrb_state *mrb, mrb_int *offset, mrb_int *whence)
{
  *whence = -1;
  mrb_get_args(mrb, "i|i", offset, whence);
  if (*whence < 0) {
    *whence = MRB_IO_SEEK_SET;
  }
}

static mrb_value
io_sysseek(mrb_state *mrb, mrb_value io)
{
  mrb_int offset, whence;

  io_seek_args(mrb, &offset, &whence);
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  return io_seek_to(mrb, fptr, offset, whence);
}

static mrb_value
io_seek(mrb_state *mrb, mrb_value io)
{
  mrb_int offset, whence;

  io_seek_args(mrb, &offset, &whence);

  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  if (whence == MRB_IO_SEEK_CUR && fptr->buf && fptr->buf->len > 0) {
    /* The descriptor sits at the end of what was read ahead, and the caller
       sits at the front of it. A relative seek counts from where the caller
       is, so what is still buffered is given back to the descriptor first. */
    mrb_int len = io_readahead_len(mrb, fptr);
    if (offset < MRB_INT_MIN + len) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "seek offset too far back for mrb_int");
    }
    offset -= len;
  }
  mrb_value pos = io_seek_to(mrb, fptr, offset, whence);
  if (fptr->buf) {
    fptr->buf->start = 0;
    fptr->buf->len = 0;
  }
  return pos;
}

static mrb_value
io_syswrite(mrb_state *mrb, mrb_value io)
{
  mrb_value buf;

  mrb_get_args(mrb, "S", &buf);

  int fd = io_get_write_fd(io_get_write_fptr(mrb, io));
  mrb_int n = mrb_hal_io_write(mrb, fd, RSTRING_PTR(buf), (size_t)RSTRING_LEN(buf));
  if (n == -1) {
    mrb_sys_fail(mrb, "syswrite");
  }
  return mrb_int_value(mrb, n);
}

  /* def write(string) */
  /*   str = string.is_a?(String) ? string : string.to_s */
  /*   return 0 if str.empty? */
  /*   len = syswrite(str) */
  /*   len */
  /* end */

static mrb_int
fd_write_buf(mrb_state *mrb, int fd, const char *ptr, mrb_int len)
{
  if (len == 0) return 0;
  mrb_int sum = 0;
  while (sum < len) {
    mrb_int n = mrb_hal_io_write(mrb, fd, ptr + sum, (size_t)(len - sum));
    if (n == -1) {
      if (errno == EINTR) continue;
      mrb_sys_fail(mrb, "syswrite");
    }
    sum += n;
  }
  return len;
}

#define FD_WRITE_LIT(mrb, fd, s) fd_write_buf(mrb, fd, "" s "", sizeof(s) - 1)

/* Writing to a stream that has read ahead of what the caller consumed puts
   the descriptor's position back where the caller stands, so the write lands
   where the reader left off. Only a stream whose two ends share one seekable
   descriptor has such a position to give back. */
static void
io_prepare_write(mrb_state *mrb, struct mrb_io *fptr)
{
  if (fptr->buf == NULL || fptr->buf->len == 0) return;
  /* Reads come from `fd` and writes go to `fd2`, which carries a position of
     its own that owes nothing to what was read. */
  if (fptr->fd2 != -1) return;

  off_t n = (off_t)mrb_hal_io_lseek(mrb, fptr->fd, 0, MRB_IO_SEEK_CUR);
  if (n == -1) {
    /* A pipe or a socket has no position at all, so nothing was taken from it
       that a seek could hand back. The read-ahead stays for the reader. */
    if (errno == ESPIPE) return;
    mrb_sys_fail(mrb, "lseek");
  }
  n = (off_t)mrb_hal_io_lseek(mrb, fptr->fd, (mrb_int)(n - io_readahead_len(mrb, fptr)), MRB_IO_SEEK_SET);
  if (n == -1) mrb_sys_fail(mrb, "lseek(2)");
  fptr->buf->start = fptr->buf->len = 0;
}

/* The descriptor to write to, valid only until Ruby runs again: an
   argument's #to_s can close or reopen the stream, and the number a close
   frees goes to the next file opened, so every writer below looks it up
   again after each conversion. */
static int
io_write_fd(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_write_fptr(mrb, io);

  io_prepare_write(mrb, fptr);
  return io_get_write_fd(fptr);
}

static mrb_int
io_write_obj(mrb_state *mrb, mrb_value io, mrb_value obj)
{
  mrb_value str = mrb_obj_as_string(mrb, obj);
  return fd_write_buf(mrb, io_write_fd(mrb, io), RSTRING_PTR(str), RSTRING_LEN(str));
}

static mrb_value
io_write(mrb_state *mrb, mrb_value io)
{
  /* A stream that cannot be written fails before any argument is converted. */
  io_write_fd(mrb, io);

  mrb_int len = 0;
  if (mrb_get_argc(mrb) == 1) {
    len = io_write_obj(mrb, io, mrb_get_arg1(mrb));
  }
  else {
    mrb_value *argv;
    mrb_int argc;

    mrb_get_args(mrb, "*", &argv, &argc);
    while (argc--) {
      len += io_write_obj(mrb, io, *argv++);
    }
  }
  return mrb_int_value(mrb, len);
}

/* A longer string than this is not copied to write the newline with it */
#define IO_PUTS_COPY_MAX 65535

/* Helper function to write a string followed by newline if needed. The two go
   out in one write: what another process writes to the same file could get in
   between otherwise, and a datagram socket would send them one by one. */
static void
io_puts_str(mrb_state *mrb, mrb_value io, mrb_value str)
{
  int ai = mrb_gc_arena_save(mrb);
  str = mrb_obj_as_string(mrb, str);
  const char *ptr = RSTRING_PTR(str);
  mrb_int len = RSTRING_LEN(str);
  mrb_bool newline = len == 0 || ptr[len-1] != '\n';
  mrb_value line = mrb_nil_value();
  char buf[256];

  if (newline && len <= IO_PUTS_COPY_MAX) {
    if (len < (mrb_int)sizeof(buf)) {
      memcpy(buf, ptr, (size_t)len);
      buf[len] = '\n';
      ptr = buf;
    }
    else {
      line = mrb_str_new_capa(mrb, len + 1);
      mrb_str_cat(mrb, line, ptr, len);
      mrb_str_cat_lit(mrb, line, "\n");
      ptr = RSTRING_PTR(line);
    }
    len++;
    newline = FALSE;
  }

  int fd = io_write_fd(mrb, io);
  fd_write_buf(mrb, fd, ptr, len);
  if (newline) {
    FD_WRITE_LIT(mrb, fd, "\n");
  }
  /* long lines would use a lot of memory until the GC runs */
  if (mrb_string_p(line)) mrb_str_resize(mrb, line, 0);
  mrb_gc_arena_restore(mrb, ai);
}

/* Maximum nesting depth for puts with arrays; guards against cyclic and
   pathologically deep arrays causing C stack overflow. */
#define IO_PUTS_MAX_DEPTH 16

/* Recursive helper for puts with arrays */
static void
io_puts_ary(mrb_state *mrb, mrb_value io, mrb_value ary, int depth)
{
  if (depth >= IO_PUTS_MAX_DEPTH) {
    FD_WRITE_LIT(mrb, io_write_fd(mrb, io), "[...]\n");
    return;
  }

  mrb_int len = RARRAY_LEN(ary);

  if (len == 0) {
    /* Empty array - write a single newline */
    FD_WRITE_LIT(mrb, io_write_fd(mrb, io), "\n");
    return;
  }

  /* An element's #to_s can replace `ary` with a shorter array, which moves the
     buffer as well as the length, so the next index has to be checked against
     what RARRAY_PTR() now points at. The saved length stays as the upper
     bound: an element that grows the array does not extend the traversal. */
  for (mrb_int i = 0; i < len && i < RARRAY_LEN(ary); i++) {
    mrb_value elem = RARRAY_PTR(ary)[i];
    if (mrb_array_p(elem)) {
      /* Nothing but this walk holds a nested array once an element's #to_s
         drops it from `ary`, so it stays on the arena until the walk is done
         with it. */
      int ai = mrb_gc_arena_save(mrb);
      mrb_gc_protect(mrb, elem);
      io_puts_ary(mrb, io, elem, depth + 1);
      mrb_gc_arena_restore(mrb, ai);
    }
    else {
      io_puts_str(mrb, io, elem);
    }
  }
}

static mrb_value
io_puts(mrb_state *mrb, mrb_value io)
{
  int fd = io_write_fd(mrb, io);

  mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  if (argc == 0) {
    /* No arguments - just write a newline */
    FD_WRITE_LIT(mrb, fd, "\n");
    return mrb_nil_value();
  }

  /* Process each argument */
  for (mrb_int i = 0; i < argc; i++) {
    mrb_value arg = argv[i];
    if (mrb_array_p(arg)) {
      io_puts_ary(mrb, io, arg, 0);
    }
    else {
      io_puts_str(mrb, io, arg);
    }
  }

  return mrb_nil_value();
}

/*
 * call-seq:
 *   ios.print()             -> nil
 *   ios.print(obj, ...)     -> nil
 *
 * Writes the given object(s) to ios. Objects that aren't strings will be
 * converted by calling their to_s method.
 */
static mrb_value
io_print(mrb_state *mrb, mrb_value io)
{
  io_write_fd(mrb, io);         /* fail before converting, as #write does */

  mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  /* Convert each argument to string and write it */
  for (mrb_int i = 0; i < argc; i++) {
    io_write_obj(mrb, io, argv[i]);
  }

  return mrb_nil_value();
}

/*
 * call-seq:
 *   ios.putc(obj)  -> obj
 *
 * If obj is Integer, write the byte (mod 256).
 * If obj is String, write the first character.
 * Returns obj.
 */
static mrb_value
io_putc(mrb_state *mrb, mrb_value io)
{
  int fd = io_write_fd(mrb, io);
  mrb_value c = mrb_get_arg1(mrb);
  const char *ptr;
  mrb_int write_len;

  if (mrb_integer_p(c)) {
    unsigned char byte = (unsigned char)(mrb_integer(c) & 0xff);
    ssize_t n;
    do {
      n = mrb_hal_io_write(mrb, fd, &byte, 1);
    } while (n == -1 && errno == EINTR);
    if (n == -1) mrb_sys_fail(mrb, "write");
    return c;
  }

  mrb_value str;
  if (mrb_string_p(c)) {
    str = c;
  }
  else {
    str = mrb_obj_as_string(mrb, c);
    fd = io_write_fd(mrb, io);
  }

  ptr = RSTRING_PTR(str);
  mrb_int len = RSTRING_LEN(str);

  if (len == 0) return c;

#ifdef MRB_UTF8_STRING
  write_len = mrb_utf8len(ptr, ptr + len);
#else
  write_len = 1;          /* Non-UTF8: write single byte */
#endif

  /* Write the character bytes */
  while (write_len > 0) {
    ssize_t n = mrb_hal_io_write(mrb, fd, ptr, write_len);
    if (n == -1) {
      if (errno == EINTR) continue;
      mrb_sys_fail(mrb, "write");
    }
    ptr += n;
    write_len -= n;
  }

  return c;
}

/*
 * call-seq:
 *   ios << obj     -> ios
 *
 * String Output - Writes obj to ios. obj will be converted to a string using
 * to_s.
 */
static mrb_value
io_lshift(mrb_state *mrb, mrb_value io)
{
  io_write_fd(mrb, io);         /* fail before converting, as #write does */
  io_write_obj(mrb, io, mrb_get_arg1(mrb));
  return io;
}

/*
 * call-seq:
 *   ios.close -> nil
 *
 * Closes the stream. A stream that is already closed is left as it is.
 *
 *   f = File.new("testfile")
 *   f.close         #=> nil
 *   f.close         #=> nil
 */
static mrb_value
io_close(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_fptr(mrb, io);

  /* Closing what is closed asks for nothing, and the stream already answers
     #closed? with true, so there is nothing for a raise to tell. */
  if (fptr->fd < 0) {
    return mrb_nil_value();
  }
  fptr_finalize(mrb, fptr, FALSE);
  return mrb_nil_value();
}

/*
 * call-seq:
 *   ios.close_write -> nil
 *
 * Closes the write end of a duplex I/O stream (i.e., a pipe).
 *
 * A stream that is not duplex has no write end of its own. If it cannot be
 * read from, or it was opened to a child process, its only end is the one
 * being closed and the whole stream is closed; otherwise an `IOError` is
 * raised. A stream that is already closed is left as it is.
 *
 *   r, w = IO.pipe
 *   w.close_write
 *   r.read #=> ""
 */
static mrb_value
io_close_write(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_fptr(mrb, io);

  /* A closed stream has no write end left to give up, duplex or not, so the
     answer is the one #close gives and nothing below it applies. */
  if (fptr->fd < 0) {
    return mrb_nil_value();
  }

  int fd2 = fptr->fd2;
  if (fd2 == -1) {
    /* No second descriptor, so writing goes through fd, which is also what
       reading goes through. There is a write end to give up only where
       nothing reads from the stream for the caller's own sake, and then it is
       the whole stream: what a stream opened to a child process reads is the
       child, which ends with the pipe. */
    if (fptr->readable && fptr->pid == 0) {
      mrb_raise(mrb, E_IO_ERROR, "closing non-duplex IO for writing");
    }
    fptr_finalize(mrb, fptr, FALSE);
    return mrb_nil_value();
  }
  /* The write end is gone whatever close(2) answers, and leaving its number
     behind would have #close try to close it a second time. */
  fptr->fd2 = -1;
  /* A stream that has an fd2 writes to it and reads from fd, so closing the
     write end leaves nowhere to write to: the flag every writer is gated on
     has to fall with the descriptor. */
  fptr->writable = 0;
  if (mrb_hal_io_close(mrb, fd2) == -1) {
    mrb_sys_fail(mrb, "close");
  }
  return mrb_nil_value();
}

/*
 * call-seq:
 *   ios.closed? -> true or false
 *
 * Returns `true` if the stream is closed, `false` otherwise.
 *
 *   f = File.new("testfile")
 *   f.close         #=> nil
 *   f.closed?       #=> true
 */
static mrb_value
io_closed(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = (struct mrb_io*)mrb_data_get_ptr(mrb, io, &mrb_io_type);
  if (fptr == NULL || fptr->fd >= 0) {
    return mrb_false_value();
  }

  return mrb_true_value();
}

static mrb_value
io_pos(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  off_t pos = (off_t)mrb_hal_io_lseek(mrb, fptr->fd, 0, MRB_IO_SEEK_CUR);
  if (pos == -1) mrb_sys_fail(mrb, 0);

  return mrb_int_value(mrb, pos - io_readahead_len(mrb, fptr));
}

/*
 * call-seq:
 *   ios.pid -> integer or nil
 *
 * Returns the process ID of a child process on a pipe, or `nil` if the
 * stream is not a pipe.
 *
 *   r, w = IO.pipe
 *   fork do
 *     r.close
 *     w.write "hello"
 *     w.close
 *   end
 *   w.close
 *   p r.pid   #=> 2056
 *   r.read    #=> "hello"
 *   r.close
 */
static mrb_value
io_pid(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);

  if (fptr->pid > 0) {
    return mrb_fixnum_value(fptr->pid);
  }

  return mrb_nil_value();
}

static mrb_io_timeval
time2timeval(mrb_state *mrb, mrb_value time)
{
  mrb_io_timeval t = { 0, 0 };

  switch (mrb_type(time)) {
    case MRB_TT_INTEGER:
      t.tv_sec = mrb_integer(time);
      t.tv_usec = 0;
      break;

#ifndef MRB_NO_FLOAT
    case MRB_TT_FLOAT:
      /* The seconds go through the checked conversion: a Float no mrb_int
         holds, Infinity and NaN among them, is out of range rather than
         whatever the cast makes of it.  The microseconds are the fraction
         left over, which is bounded once the seconds are. */
      t.tv_sec = mrb_as_int(mrb, time);
      t.tv_usec = (mrb_int)((mrb_float(time) - t.tv_sec) * 1000000.0);
      break;
#endif

    default:
      mrb_raise(mrb, E_TYPE_ERROR, "wrong argument class");
  }

  return t;
}

/*
 * call-seq:
 *   IO.new(fd, mode="r") -> io
 *
 * Returns a new `IO` object for the given integer file descriptor `fd` and
 * `mode` string.
 *
 *   f = IO.new(1, "w")  # STDOUT
 *   f.puts "hello"
 */

static mrb_value
io_s_pipe(mrb_state *mrb, mrb_value klass)
{
  int pipes[2];

  if (mrb_hal_io_pipe(mrb, pipes) == -1) {
    mrb_sys_fail(mrb, "pipe");
  }

  mrb_value r = mrb_obj_value(mrb_data_object_alloc(mrb, mrb_class_ptr(klass), NULL, &mrb_io_type));
  struct mrb_io *fptr_r = io_alloc(mrb);
  fptr_r->fd = pipes[0];
  fptr_r->readable = 1;
  DATA_TYPE(r) = &mrb_io_type;
  DATA_PTR(r)  = fptr_r;
  io_init_buf(mrb, fptr_r);

  mrb_value w = mrb_obj_value(mrb_data_object_alloc(mrb, mrb_class_ptr(klass), NULL, &mrb_io_type));
  struct mrb_io *fptr_w = io_alloc(mrb);
  fptr_w->fd = pipes[1];
  fptr_w->writable = 1;
  fptr_w->sync = 1;
  DATA_TYPE(w) = &mrb_io_type;
  DATA_PTR(w)  = fptr_w;

  return mrb_assoc_new(mrb, r, w);
}

static int
mrb_io_read_data_pending(mrb_state *mrb, struct mrb_io *fptr)
{
  if (fptr->buf && fptr->buf->len > 0) return 1;
  return 0;
}

/*
 * call-seq:
 *   IO.select(read_array, write_array=nil, error_array=nil, timeout=nil) -> array or nil
 *
 * Performs a `select(2)` system call on the given arrays of `IO` objects.
 *
 * For each array, it can contain `IO` objects or `nil`.
 *
 * The `timeout` argument is a number of seconds.
 *
 * It returns a three-element array containing the `IO` objects that are
 * ready for reading, writing, or have an error, respectively.
 *
 * If the `timeout` is reached, it returns `nil`.
 *
 *   r, w = IO.pipe
 *   IO.select([r], [w])   #=> [[#<IO:fd 6>], [#<IO:fd 7>], []]
 */
static mrb_value
io_s_select(mrb_state *mrb, mrb_value klass)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_value read_io, list;
  struct mrb_io *fptr;
  int pending = 0;
  mrb_value result;
  int max = 0;
  int interrupt_flag = 0;

  mrb_get_args(mrb, "*", &argv, &argc);

  if (argc < 1 || argc > 4) {
    mrb_argnum_error(mrb, argc, 1, 4);
  }

  mrb_value timeout = mrb_nil_value();
  mrb_value except = mrb_nil_value();
  mrb_value write = mrb_nil_value();
  if (argc > 3)
    timeout = argv[3];
  if (argc > 2)
    except = argv[2];
  if (argc > 1)
    write = argv[1];
  mrb_value read = argv[0];

  mrb_io_timeval *tp, timerec;
  if (mrb_nil_p(timeout)) {
    tp = NULL;
  }
  else {
    timerec = time2timeval(mrb, timeout);
    tp = &timerec;
  }

  /* The sets are the GC's to release, which is what this method needs: the
     argument checks, io_get_open_fptr() and mrb_hal_io_fdset_set() all raise,
     and there is nowhere between here and the return to free them. */
  mrb_io_fdset *pset = mrb_hal_io_fdset_alloc(mrb);
  mrb_io_fdset *rp = NULL;
  mrb_hal_io_fdset_zero(mrb, pset);
  if (!mrb_nil_p(read)) {
    mrb_check_type(mrb, read, MRB_TT_ARRAY);
    rp = mrb_hal_io_fdset_alloc(mrb);
    mrb_hal_io_fdset_zero(mrb, rp);
    /* Hoist pointer retrieval outside loop */
    mrb_value *read_ptr = RARRAY_PTR(read);
    for (int i = 0; i < RARRAY_LEN(read); i++) {
      read_io = read_ptr[i];
      fptr = io_get_open_fptr(mrb, read_io);
      mrb_hal_io_fdset_set(mrb, fptr->fd, rp);
      if (mrb_io_read_data_pending(mrb, fptr)) {
        pending++;
        mrb_hal_io_fdset_set(mrb, fptr->fd, pset);
      }
      if (max < fptr->fd)
        max = fptr->fd;
    }
    if (pending) {
      timerec.tv_sec = timerec.tv_usec = 0;
      tp = &timerec;
    }
  }

  mrb_io_fdset *wp = NULL;
  if (!mrb_nil_p(write)) {
    mrb_check_type(mrb, write, MRB_TT_ARRAY);
    wp = mrb_hal_io_fdset_alloc(mrb);
    mrb_hal_io_fdset_zero(mrb, wp);
    /* Hoist pointer retrieval outside loop */
    mrb_value *write_ptr = RARRAY_PTR(write);
    for (int i = 0; i < RARRAY_LEN(write); i++) {
      fptr = io_get_open_fptr(mrb, write_ptr[i]);
      mrb_hal_io_fdset_set(mrb, fptr->fd, wp);
      if (max < fptr->fd)
        max = fptr->fd;
      if (fptr->fd2 >= 0) {
        mrb_hal_io_fdset_set(mrb, fptr->fd2, wp);
        if (max < fptr->fd2)
          max = fptr->fd2;
      }
    }
  }

  mrb_io_fdset *ep = NULL;
  if (!mrb_nil_p(except)) {
    mrb_check_type(mrb, except, MRB_TT_ARRAY);
    ep = mrb_hal_io_fdset_alloc(mrb);
    mrb_hal_io_fdset_zero(mrb, ep);
    /* Hoist pointer retrieval outside loop */
    mrb_value *except_ptr = RARRAY_PTR(except);
    for (int i = 0; i < RARRAY_LEN(except); i++) {
      fptr = io_get_open_fptr(mrb, except_ptr[i]);
      mrb_hal_io_fdset_set(mrb, fptr->fd, ep);
      if (max < fptr->fd)
        max = fptr->fd;
      if (fptr->fd2 >= 0) {
        mrb_hal_io_fdset_set(mrb, fptr->fd2, ep);
        if (max < fptr->fd2)
          max = fptr->fd2;
      }
    }
  }

  max++;

  int n;
retry:
  n = mrb_hal_io_select(mrb, max, rp, wp, ep, tp);
  if (n < 0) {
    if (errno != EINTR) {
      mrb_sys_fail(mrb, "select failed");
    }
    if (tp == NULL)
      goto retry;
    interrupt_flag = 1;
  }

  if (!pending && n == 0) {
    return mrb_nil_value();
  }

  result = mrb_ary_new_capa(mrb, 3);
  mrb_ary_push(mrb, result, rp ? mrb_ary_new(mrb) : mrb_ary_new_capa(mrb, 0));
  mrb_ary_push(mrb, result, wp ? mrb_ary_new(mrb) : mrb_ary_new_capa(mrb, 0));
  mrb_ary_push(mrb, result, ep ? mrb_ary_new(mrb) : mrb_ary_new_capa(mrb, 0));

  if (interrupt_flag == 0) {
    if (rp) {
      list = RARRAY_PTR(result)[0];
      /* Hoist pointer retrieval outside loop */
      mrb_value *read_ptr = RARRAY_PTR(read);
      for (int i = 0; i < RARRAY_LEN(read); i++) {
        mrb_value io = read_ptr[i];
        fptr = io_get_open_fptr(mrb, io);
        if (mrb_hal_io_fdset_isset(mrb, fptr->fd, rp) ||
            mrb_hal_io_fdset_isset(mrb, fptr->fd, pset)) {
          mrb_ary_push(mrb, list, io);
        }
      }
    }

    if (wp) {
      list = RARRAY_PTR(result)[1];
      /* Hoist pointer retrieval outside loop */
      mrb_value *write_ptr = RARRAY_PTR(write);
      for (int i = 0; i < RARRAY_LEN(write); i++) {
        mrb_value io = write_ptr[i];
        fptr = io_get_open_fptr(mrb, io);
        if (mrb_hal_io_fdset_isset(mrb, fptr->fd, wp)) {
          mrb_ary_push(mrb, list, io);
        }
        else if (fptr->fd2 >= 0 && mrb_hal_io_fdset_isset(mrb, fptr->fd2, wp)) {
          mrb_ary_push(mrb, list, io);
        }
      }
    }

    if (ep) {
      list = RARRAY_PTR(result)[2];
      /* Hoist pointer retrieval outside loop */
      mrb_value *except_ptr = RARRAY_PTR(except);
      for (int i = 0; i < RARRAY_LEN(except); i++) {
        mrb_value io = except_ptr[i];
        fptr = io_get_open_fptr(mrb, io);
        if (mrb_hal_io_fdset_isset(mrb, fptr->fd, ep)) {
          mrb_ary_push(mrb, list, io);
        }
        else if (fptr->fd2 >= 0 && mrb_hal_io_fdset_isset(mrb, fptr->fd2, ep)) {
          mrb_ary_push(mrb, list, io);
        }
      }
    }
  }

  return result;
}

int
mrb_io_fileno(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  return fptr->fd;
}

/*
 * call-seq:
 *   ios.fileno -> integer
 *
 * Returns the integer file descriptor number for the `IO` object.
 *
 *   $stdin.fileno    #=> 0
 *   $stdout.fileno   #=> 1
 */
static mrb_value
io_fileno(mrb_state *mrb, mrb_value io)
{
  int fd = mrb_io_fileno(mrb, io);
  return mrb_fixnum_value(fd);
}

#if defined(F_GETFD) && defined(F_SETFD) && defined(FD_CLOEXEC)
/*
 * call-seq:
 *   ios.close_on_exec? -> true or false
 *
 * Returns `true` if the `FD_CLOEXEC` flag is set for the `IO` object, `false`
 * otherwise.
 *
 *   f = IO.new(1, "w")
 *   f.close_on_exec?   #=> true
 */
static mrb_value
io_close_on_exec_p(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  int ret;

  if (fptr->fd2 >= 0) {
    if ((ret = mrb_hal_io_fcntl(mrb, fptr->fd2, F_GETFD, 0)) == -1) mrb_sys_fail(mrb, "F_GETFD failed");
    if (!(ret & FD_CLOEXEC)) return mrb_false_value();
  }

  if ((ret = mrb_hal_io_fcntl(mrb, fptr->fd, F_GETFD, 0)) == -1) mrb_sys_fail(mrb, "F_GETFD failed");
  if (!(ret & FD_CLOEXEC)) return mrb_false_value();
  return mrb_true_value();
}
#else
# define io_close_on_exec_p mrb_notimplement_m
#endif

#if defined(F_GETFD) && defined(F_SETFD) && defined(FD_CLOEXEC)
/*
 * call-seq:
 *   ios.close_on_exec = bool -> bool
 *
 * Sets the `FD_CLOEXEC` flag on the `IO` object.
 *
 *   f = IO.new(1, "w")
 *   f.close_on_exec = false
 *   f.close_on_exec?   #=> false
 */
static mrb_value
io_set_close_on_exec(mrb_state *mrb, mrb_value io)
{

  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_bool b;

  mrb_get_args(mrb, "b", &b);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));

  int flag = b ? FD_CLOEXEC : 0;
  int ret;

  if (fptr->fd2 >= 0) {
    if ((ret = mrb_hal_io_fcntl(mrb, fptr->fd2, F_GETFD, 0)) == -1) mrb_sys_fail(mrb, "F_GETFD failed");
    if ((ret & FD_CLOEXEC) != flag) {
      ret = (ret & ~FD_CLOEXEC) | flag;
      ret = mrb_hal_io_fcntl(mrb, fptr->fd2, F_SETFD, ret);

      if (ret == -1) mrb_sys_fail(mrb, "F_SETFD failed");
    }
  }

  if ((ret = mrb_hal_io_fcntl(mrb, fptr->fd, F_GETFD, 0)) == -1) mrb_sys_fail(mrb, "F_GETFD failed");
  if ((ret & FD_CLOEXEC) != flag) {
    ret = (ret & ~FD_CLOEXEC) | flag;
    ret = mrb_hal_io_fcntl(mrb, fptr->fd, F_SETFD, ret);
    if (ret == -1) mrb_sys_fail(mrb, "F_SETFD failed");
  }

  return mrb_bool_value(b);
}
#else
# define io_set_close_on_exec mrb_notimplement_m
#endif

/*
 * call-seq:
 *   ios.sync = bool -> bool
 *
 * Sets the sync mode for the `IO` object.
 *
 * If `true`, all output is immediately flushed to the underlying operating
 * system and is not buffered internally.
 *
 *   f = File.new("testfile", "w")
 *   f.sync = true
 */
static mrb_value
io_set_sync(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_bool b;

  mrb_get_args(mrb, "b", &b);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  fptr->sync = b;
  return mrb_bool_value(b);
}

/*
 * call-seq:
 *   ios.sync -> true or false
 *
 * Returns the sync mode for the `IO` object.
 *
 *   f = File.new("testfile", "w")
 *   f.sync   #=> false
 */
static mrb_value
io_sync(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  return mrb_bool_value(fptr->sync);
}

/*
 * call-seq:
 *   ios.binmode -> ios
 *
 * Puts the stream into binary mode and returns it.  Strings are bytes,
 * so what changes is that a platform translating line endings in text
 * mode (Windows) stops doing so.
 *
 *   f = File.new("testfile")
 *   f.binmode.binmode?   #=> true
 */
static mrb_value
io_binmode(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  fptr->binmode = 1;
  io_fd_binmode(fptr);
  return io;
}

/*
 * call-seq:
 *   ios.binmode? -> true or false
 *
 * Returns whether the stream is in binary mode: opened with a "b" mode,
 * File::BINARY or binmode: true, or put into it by #binmode.
 */
static mrb_value
io_binmode_p(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  return mrb_bool_value(fptr->binmode);
}

/* The constant `name` of Encoding, or nil in a build without
   mruby-encoding */
static mrb_value
io_encoding_const(mrb_state *mrb, mrb_sym name)
{
  mrb_value object = mrb_obj_value(mrb->object_class);
  if (!mrb_const_defined(mrb, object, MRB_SYM(Encoding))) return mrb_nil_value();
  return mrb_const_get(mrb, mrb_const_get(mrb, object, MRB_SYM(Encoding)), name);
}

/*
 * call-seq:
 *   ios.external_encoding -> encoding or nil
 *
 * Returns the encoding the stream reads: Encoding::BINARY in binary mode
 * and Encoding::UTF_8 otherwise. As in CRuby, a stream that can be
 * written and has no encoding named by its mode, its options or
 * #set_encoding returns nil, as $stdout does. Without mruby-encoding the
 * method returns nil.
 *
 *   $stdin.external_encoding                    #=> "UTF-8"
 *   $stdout.external_encoding                   #=> nil
 *   File.open("f", "rb").external_encoding      #=> "ASCII-8BIT"
 */
static mrb_value
io_external_encoding(mrb_state *mrb, mrb_value io)
{
  /* a closed stream answers too, as in CRuby */
  struct mrb_io *fptr = io_get_fptr(mrb, io);
  if (fptr->writable && !fptr->enc_named && !fptr->binmode) {
    return mrb_nil_value();
  }
  return io_encoding_const(mrb, fptr->binmode ? MRB_SYM(ASCII_8BIT) : MRB_SYM(UTF_8));
}

/*
 * call-seq:
 *   ios.internal_encoding -> nil
 *
 * Returns nil: mruby converts no encoding on read.
 */
static mrb_value
io_internal_encoding(mrb_state *mrb, mrb_value io)
{
  io_get_fptr(mrb, io);
  return mrb_nil_value();
}

/* Is the encoding a mode or #set_encoding names ("UTF-8", "BOM|UTF-8",
   "BINARY:UTF-8") one that mruby reads? */
static mrb_bool
io_enc_known_p(const char *p, mrb_int len)
{
  const char *colon = (const char*)memchr(p, ':', len);
  if (colon) len = colon - p;
  if (len >= 4 && io_enc_name_p(p, 4, "BOM|")) {
    p += 4;
    len -= 4;
  }
  return io_enc_name_p(p, len, "UTF-8") ||
         io_enc_name_p(p, len, "BINARY") || io_enc_name_p(p, len, "ASCII-8BIT") ||
         io_enc_name_p(p, len, "US-ASCII") || io_enc_name_p(p, len, "ASCII");
}

/*
 * call-seq:
 *   ios.set_encoding(ext_enc)            -> ios
 *   ios.set_encoding("ext:int")          -> ios
 *   ios.set_encoding(ext_enc, int_enc)   -> ios
 *
 * Sets the encoding the stream reads. mruby reads UTF-8 and binary only.
 * ASCII-8BIT and BINARY make reads return binary strings, and UTF-8 and
 * US-ASCII make them return UTF-8 strings. nil names no encoding again.
 * A name that mruby does not read is ignored with a warning, as CRuby
 * ignores a name it does not know. mruby converts nothing on read, so the
 * internal encoding and the keyword options are taken and ignored.
 *
 * As in CRuby, the method leaves the line ending translation of the
 * descriptor (Windows) as it is, and "BOM|" skips no byte order mark:
 * only an open does these.
 *
 *   f = File.open("f")
 *   f.set_encoding("BINARY")
 *   f.read.encoding        #=> "ASCII-8BIT"
 */
static mrb_value
io_set_encoding(mrb_state *mrb, mrb_value io)
{
  mrb_value ext, int_enc, opts;
  mrb_kwargs kw = { 0, 0, NULL, NULL, &opts };

  mrb_get_args(mrb, "o|o:", &ext, &int_enc, &kw);
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  if (mrb_nil_p(ext)) {
    fptr->binmode = 0;
    fptr->enc_named = 0;
    return io;
  }
  mrb_ensure_string_type(mrb, ext);
  const char *p = RSTRING_PTR(ext);
  mrb_int len = RSTRING_LEN(ext);
  if (!io_enc_known_p(p, len)) {
    mrb_warn(mrb, "Unsupported encoding %v ignored", ext);
    return io;
  }

  mrb_bool named = FALSE, binary = FALSE, bom = FALSE;
  io_enc_parse(p, len, &named, &binary, &bom);
  fptr->enc_named = 1;
  fptr->binmode = binary;
  return io;
}

#ifndef MRB_USE_IO_PREAD_PWRITE
# define io_pread   mrb_notimplement_m
# define io_pwrite  mrb_notimplement_m
#else
/* pread/pwrite are POSIX-only positional I/O, compiled only where the
   platform provides pread(2)/pwrite(2) (see MRB_USE_IO_PREAD_PWRITE in
   mruby/io.h). They call the platform functions directly rather than going
   through the IO HAL: the HAL has no positional entry point, and emulating
   them with seek + read/write would be slower and non-atomic for no gain
   on the only platforms that compile this code. */

/*
 * call-seq:
 *  pread(maxlen, offset, outbuf = "") -> outbuf
 */
static mrb_value
io_pread(mrb_state *mrb, mrb_value io)
{
  mrb_value buf = mrb_nil_value();
  mrb_value off;
  mrb_int maxlen;

  mrb_get_args(mrb, "io|S!", &maxlen, &off, &buf);

  off_t offset = (off_t)mrb_as_int(mrb, off);
  mrb_bool given = !mrb_nil_p(buf);
  struct mrb_io *fptr;
  buf = io_sysread_buf(mrb, io, buf, maxlen, &fptr);
  if (maxlen == 0) return io_str_binary(buf);
  mrb_int n = (mrb_int)pread(fptr->fd, RSTRING_PTR(buf), (size_t)maxlen, offset);
  return io_str_bytes(io_sysread_done(mrb, fptr, buf, n), given);
}

/*
 * call-seq:
 *  pwrite(buffer, offset) -> wrote_bytes
 */
static mrb_value
io_pwrite(mrb_state *mrb, mrb_value io)
{
  mrb_value buf, off;

  mrb_get_args(mrb, "So", &buf, &off);

  off_t offset = (off_t)mrb_as_int(mrb, off);
  int fd = io_get_write_fd(io_get_write_fptr(mrb, io));
  mrb_int n = (mrb_int)pwrite(fd, RSTRING_PTR(buf), (size_t)RSTRING_LEN(buf), offset);
  if (n == -1) {
    mrb_sys_fail(mrb, "syswrite");
  }
  return mrb_int_value(mrb, n);
}
#endif /* MRB_USE_IO_PREAD_PWRITE */

/*
 * call-seq:
 *   ios.ungetc(string)   -> nil
 *
 * Pushes back characters (passed as a parameter) onto ios, such that a
 * subsequent buffered character read will return it. Has no effect with
 * unbuffered reads (such as IO#sysread).
 *
 *   f = File.new("testfile")   #=> #<File:testfile>
 *   c = f.getc                 #=> "H"
 *   f.ungetc(c)                #=> nil
 *   f.getc                     #=> "H"
 */
/* Helper function for ungetc operations with raw data */
static void
io_unget_data(mrb_state *mrb, struct mrb_io *fptr, const char *ptr, mrb_int len)
{
  struct mrb_io_buf *buf = fptr->buf;

  if (len > SHRT_MAX) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "string too long to ungetc");
  }
  if (buf->len + len > SHRT_MAX) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "total ungetc buffer exceeds maximum size");
  }
  if (buf->len + len > MRB_IO_BUF_SIZE) {
    /* Compact the live bytes to the front before the realloc. The realloc is
       sized from len, but the memmove below reads buf->len bytes starting at
       buf->start, and a prior grow followed by a partial read can leave
       start+len past the new (possibly smaller) block. Compacting first, the
       way io_fill_buf_comp does, keeps that read in bounds (#6964). */
    if (buf->start > 0) {
      memmove(buf->mem, buf->mem+buf->start, buf->len);
      buf->start = 0;
    }
    fptr->buf = (struct mrb_io_buf*)mrb_realloc(mrb, buf, sizeof(struct mrb_io_buf)+buf->len+len-MRB_IO_BUF_SIZE);
    buf = fptr->buf;
  }
  memmove(buf->mem+len, buf->mem+buf->start, buf->len);
  memcpy(buf->mem, ptr, len);
  buf->start = 0;
  buf->len += (short)len;
}

static mrb_value
io_ungetc(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  mrb_value str;

  mrb_get_args(mrb, "S", &str);
  io_unget_data(mrb, fptr, RSTRING_PTR(str), RSTRING_LEN(str));
  return mrb_nil_value();
}

/*
 * call-seq:
 *   ios.ungetbyte(string)   -> nil
 *   ios.ungetbyte(integer)  -> nil
 *
 * Pushes back bytes (passed as a parameter) onto ios, such that a subsequent
 * buffered character read will return it. Only one byte may be pushed back
 * before a subsequent read operation (that is, you will be able to read only
 * the last of several bytes that have been pushed back). Has no effect with
 * unbuffered reads (such as IO#sysread).
 */
static mrb_value
io_ungetbyte(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  mrb_value c = mrb_get_arg1(mrb);
  unsigned char byte_val;

  if (mrb_nil_p(c)) {
    return mrb_nil_value(); /* nil pushes nothing back, as in CRuby */
  }
  if (mrb_string_p(c)) {
    if (RSTRING_LEN(c) == 0) {
      return mrb_nil_value(); /* Empty string, do nothing */
    }
    byte_val = (unsigned char)RSTRING_PTR(c)[0];
  }
  else {
    mrb_int val = mrb_as_int(mrb, c);
    byte_val = (unsigned char)(val & 0xff);
  }

  /* Use helper function with single byte */
  io_unget_data(mrb, fptr, (const char*)&byte_val, 1);
  return mrb_nil_value();
}

static void
io_buf_reset(struct mrb_io_buf *buf)
{
  buf->start = 0;
  buf->len = 0;
}

static void
io_buf_shift(struct mrb_io_buf *buf, mrb_int n)
{
  mrb_assert(n <= SHRT_MAX);
  buf->start += (short)n;
  buf->len -= (short)n;
}

/* Read after what the buffer already holds, keeping those bytes. `eof` is
   the answer to what the buffer can hand out and not to what the last read(2)
   returned: bytes are put in front of the descriptor by #ungetc, and held back
   across a fill by #gets, and a stream is not at its end while they are
   there. */
static int
io_fill_buf_comp(mrb_state *mrb, struct mrb_io *fptr)
{
  struct mrb_io_buf *buf = fptr->buf;
  int keep = buf->len;

  /* #ungetc can grow the buffer past MRB_IO_BUF_SIZE, and then there is no
     room to read into. What is already there is what the stream hands out. */
  if (keep >= MRB_IO_BUF_SIZE) {
    fptr->eof = 0;
    return 0;
  }
  if (buf->start > 0) {
    memmove(buf->mem, buf->mem+buf->start, keep);
    buf->start = 0;
  }
  int n = mrb_hal_io_read(mrb, fptr->fd, buf->mem+keep, MRB_IO_BUF_SIZE-keep);
  if (n < 0) mrb_sys_fail(mrb, 0);
  buf->len = (short)(keep + n);
  fptr->eof = (buf->len == 0);
  return n;
}

static void
io_fill_buf(mrb_state *mrb, struct mrb_io *fptr)
{
  /* Bytes to hand out already, so the descriptor is not asked again and the
     stream is not at its end whatever an earlier read(2) reported. */
  if (fptr->buf->len > 0) {
    fptr->eof = 0;
    return;
  }
  io_fill_buf_comp(mrb, fptr);
}

static mrb_value
io_eof(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);

  io_fill_buf(mrb, fptr);
  return mrb_bool_value(fptr->eof);
}

static void
io_buf_cat(mrb_state *mrb, mrb_value outbuf, struct mrb_io_buf *buf, mrb_int n)
{
  mrb_assert(n <= buf->len);
  mrb_str_cat(mrb, outbuf, buf->mem+buf->start, n);
  io_buf_shift(buf, n);
}

static void
io_buf_cat_all(mrb_state *mrb, mrb_value outbuf, struct mrb_io_buf *buf)
{
  mrb_str_cat(mrb, outbuf, buf->mem+buf->start, buf->len);
  io_buf_reset(buf);
}

static mrb_value
io_read_all(mrb_state *mrb, struct mrb_io *fptr, mrb_value outbuf)
{
  for (;;) {
    io_fill_buf(mrb, fptr);
    if (fptr->eof) {
      return outbuf;
    }
    io_buf_cat_all(mrb, outbuf, fptr->buf);
  }
}

static mrb_value
io_reset_outbuf(mrb_state *mrb, mrb_value outbuf, mrb_int len)
{
  if (mrb_nil_p(outbuf)) {
    outbuf = mrb_str_new(mrb, NULL, 0);
  }
  else {
    mrb_str_modify(mrb, mrb_str_ptr(outbuf));
    RSTR_SET_LEN(mrb_str_ptr(outbuf), 0);
  }
  return outbuf;
}

/*
 * call-seq:
 *   ios.read(length = nil, outbuf = "") -> string, outbuf, or nil
 *
 * Reads `length` bytes from the I/O stream.
 *
 * If `length` is `nil`, it reads until end of file.
 * If `outbuf` is given, it will be used as the buffer.
 *
 *   f = File.new("testfile")
 *   f.read(16)   #=> "This is line one"
 */
static mrb_value
io_read(mrb_state *mrb, mrb_value io)
{
  mrb_value outbuf = mrb_nil_value();
  mrb_value len;
  mrb_int length = 0;
  mrb_bool length_given;
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);

  mrb_get_args(mrb, "|o?S!", &len, &length_given, &outbuf);
  mrb_bool given = !mrb_nil_p(outbuf);
  if (length_given) {
    if (mrb_nil_p(len)) {
      length_given = FALSE;
    }
    else {
      length = mrb_as_int(mrb, len);
      if (length < 0) {
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "negative length %i given", length);
      }
      if (length == 0) {
        return io_str_bytes(io_reset_outbuf(mrb, outbuf, 0), given);
      }
    }
  }

  outbuf = io_reset_outbuf(mrb, outbuf, MRB_IO_BUF_SIZE);
  if (!length_given) {          /* read as much as possible */
    return io_str_read(fptr, io_read_all(mrb, fptr, outbuf));
  }

  struct mrb_io_buf *buf = fptr->buf;

  for (;;) {
    io_fill_buf(mrb, fptr);
    if (fptr->eof || length == 0) {
      if (RSTRING_LEN(outbuf) == 0)
        return mrb_nil_value();
      return io_str_bytes(outbuf, given);
    }
    if (buf->len < length) {
      length -= buf->len;
      io_buf_cat_all(mrb, outbuf, buf);
    }
    else {
      io_buf_cat(mrb, outbuf, buf, length);
      return io_str_bytes(outbuf, given);
    }
  }
}

static mrb_int
io_find_index(struct mrb_io *fptr, const char *rs, mrb_int rslen)
{
  struct mrb_io_buf *buf = fptr->buf;

  mrb_assert(rslen > 0);
  const char c = rs[0];
  const mrb_int limit = buf->len - rslen + 1;
  const char *p = buf->mem+buf->start;
  for (mrb_int i=0; i<limit; i++) {
    if (p[i] == c && (rslen == 1 || memcmp(p+i, rs, rslen) == 0)) {
      return i;
    }
  }
  return -1;
}

/* Takes the separator off the end of a line, and the "\r" of a "\r\n" too
   where the separator is the newline. */
static mrb_value
io_chomp_rs(mrb_state *mrb, mrb_value line, mrb_value rs)
{
  mrb_int rslen = RSTRING_LEN(rs);
  mrb_int len = RSTRING_LEN(line) - rslen;

  if (rslen == 1 && RSTRING_PTR(rs)[0] == '\n' &&
      len > 0 && RSTRING_PTR(line)[len-1] == '\r') {
    len--;
  }
  return mrb_str_resize(mrb, line, len);
}

/* The arguments of #gets, #readline and #readlines. */
struct io_gets_args {
  mrb_value rs;                 /* the separator, or nil for none */
  mrb_int limit;
  mrb_bool limit_given;
  mrb_bool chomp;
  mrb_bool paragraph;           /* an empty separator was given */
};

static void
io_get_gets_args(mrb_state *mrb, struct io_gets_args *args)
{
  mrb_value rs = mrb_nil_value();
  mrb_bool rs_given = FALSE;    /* newline break */
  mrb_value lim = mrb_nil_value();
  mrb_bool lim_given = FALSE;
  mrb_int limit = 0;
  mrb_bool limit_given = FALSE; /* no limit */
  mrb_bool paragraph = FALSE;
  const mrb_sym kw_names[] = { MRB_SYM(chomp) };
  mrb_value kw_values[1] = { mrb_undef_value() };
  const mrb_kwargs kw = { 1, 0, kw_names, kw_values, NULL };

  /* ":" makes a Hash also where no keyword is given, which a #gets for each
     line of a file has no use for */
  if (mrb->c->ci->kw) {
    mrb_get_args(mrb, "|o?o?:", &rs, &rs_given, &lim, &lim_given, &kw);
  }
  else {
    mrb_get_args(mrb, "|o?o?", &rs, &rs_given, &lim, &lim_given);
  }

  if (lim_given) {
    if (!mrb_nil_p(lim)) {      /* nil is no limit */
      limit = mrb_as_int(mrb, lim);
      limit_given = TRUE;
    }
  }
  else if (rs_given && !mrb_nil_p(rs) && !mrb_string_p(rs)) {
    limit = mrb_as_int(mrb, rs);
    limit_given = TRUE;
    rs_given = FALSE;           /* a limit alone keeps the default separator */
  }
  if (rs_given) {
    if (!mrb_nil_p(rs)) {
      mrb_ensure_string_type(mrb, rs);
      if (RSTRING_LEN(rs) == 0) { /* paragraph mode */
        rs = mrb_str_new_lit(mrb, "\n\n");
        paragraph = TRUE;
      }
    }
  }
  else {
    rs = mrb_str_new_lit(mrb, "\n");
  }

  args->paragraph = paragraph;
  args->rs = rs;
  args->limit = limit;
  args->limit_given = limit_given;
  args->chomp = !mrb_undef_p(kw_values[0]) && mrb_test(kw_values[0]);
}

/* Skips the newlines at the position. Paragraphs can be any number of empty
   lines apart. */
static void
io_skip_newlines(mrb_state *mrb, struct mrb_io *fptr)
{
  struct mrb_io_buf *buf = fptr->buf;

  for (;;) {
    io_fill_buf(mrb, fptr);
    if (fptr->eof) return;
    mrb_int n = 0;
    while (n < buf->len && buf->mem[buf->start+n] == '\n') n++;
    mrb_bool more = (n == buf->len);
    io_buf_shift(buf, n);
    if (!more) return;
  }
}

/* Reads the rest of the character that a limit has cut in two at the end of
   the line. */
static mrb_value
io_complete_char(mrb_state *mrb, struct mrb_io *fptr, mrb_value line)
{
#ifdef MRB_UTF8_STRING
  struct mrb_io_buf *buf = fptr->buf;
  const char *s = RSTRING_PTR(line);
  const char *e = s + RSTRING_LEN(line);
  const char *p = e - 1;

  if (fptr->binmode) return line;          /* binary mode reads bytes */
  while (p > s && e - p < 4 && ((unsigned char)*p & 0xc0) == 0x80) p--;

  const unsigned char c = (unsigned char)*p;
  const int have = (int)(e - p);
  const int want = (c < 0xc2 || c > 0xf4) ? 1 : (c < 0xe0) ? 2 : (c < 0xf0) ? 3 : 4;
  if (have >= want) return line;

  /* Stops at a byte that cannot go on with the character, so that a pipe is
     not waited on for more than that. */
  const int rest = want - have;
  for (int i=0; i<rest; i++) {
    if (buf->len <= i && io_fill_buf_comp(mrb, fptr) == 0) return line;
    if (((unsigned char)buf->mem[buf->start+i] & 0xc0) != 0x80) return line;
  }
  char ch[4];
  memcpy(ch, p, have);
  memcpy(ch+have, buf->mem+buf->start, rest);
  if (mrb_utf8len(ch, ch+want) == want) {
    io_buf_cat(mrb, line, buf, rest);
  }
#endif
  return line;
}

static mrb_value
io_gets_line(mrb_state *mrb, struct mrb_io *fptr, const struct io_gets_args *args)
{
  struct mrb_io_buf *buf = fptr->buf;
  const mrb_value rs = args->rs;
  const mrb_bool rs_given = !mrb_nil_p(rs);
  const mrb_bool limit_given = args->limit_given;
  mrb_int limit = args->limit;
  const mrb_bool chomp = args->chomp;

  if (limit_given) {
    if (limit < 0) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "negative length %i given", limit);
    }
    if (limit == 0) return mrb_str_new(mrb, NULL, 0);
  }

  io_fill_buf(mrb, fptr);
  if (fptr->eof) return mrb_nil_value();

  if (!rs_given && !limit_given) {
    return io_read_all(mrb, fptr, mrb_str_new_capa(mrb, MRB_IO_BUF_SIZE));
  }

  mrb_value outbuf;
  if (limit_given) {
    outbuf = mrb_str_new_capa(mrb, limit);
  }
  else {
    outbuf = mrb_str_new(mrb, NULL, 0);
  }

  mrb_int rslen = rs_given ? RSTRING_LEN(rs) : 0;
  for (;;) {
    if (rs_given) {                /* with RS */
      mrb_int idx = io_find_index(fptr, RSTRING_PTR(rs), rslen);
      if (idx >= 0) {              /* found */
        mrb_int n = idx+rslen;
        if (limit_given && limit < n) {  /* the separator is not read whole */
          const mrb_int len = RSTRING_LEN(outbuf) + n;
          io_buf_cat(mrb, outbuf, buf, limit);
          outbuf = io_complete_char(mrb, fptr, outbuf);
          /* unless the character that was cut ends with it */
          if (RSTRING_LEN(outbuf) != len) return outbuf;
          return chomp ? io_chomp_rs(mrb, outbuf, rs) : outbuf;
        }
        io_buf_cat(mrb, outbuf, buf, n);
        return chomp ? io_chomp_rs(mrb, outbuf, rs) : outbuf;
      }
    }
    /* A separator of more than one byte can lie across the seam between what
       this fill read and what the next one will, and the scan above sees only
       one side of it. Its first rslen-1 bytes stay behind so that the next
       scan reads them beside what follows. Room to read into has to be left,
       or the fill below has nowhere to put the other side. */
    mrb_int keep = 0;
    if (rslen > 1) {
      keep = (rslen - 1 < buf->len) ? rslen - 1 : buf->len;
      if (keep >= MRB_IO_BUF_SIZE) keep = MRB_IO_BUF_SIZE - 1;
    }
    mrb_int avail = buf->len - keep;
    if (limit_given && limit <= avail) {
      io_buf_cat(mrb, outbuf, buf, limit);
      return io_complete_char(mrb, fptr, outbuf);
    }
    if (limit_given) limit -= avail;
    io_buf_cat(mrb, outbuf, buf, avail);
    if (io_fill_buf_comp(mrb, fptr) == 0) {
      /* The descriptor has no more to give, so whatever was held back for the
         seam ends the last line rather than starting a separator. */
      if (limit_given && limit < buf->len) {
        io_buf_cat(mrb, outbuf, buf, limit);
        return io_complete_char(mrb, fptr, outbuf);
      }
      io_buf_cat_all(mrb, outbuf, buf);
      if (RSTRING_LEN(outbuf) == 0) return mrb_nil_value();
      return outbuf;
    }
  }
}

static mrb_value
io_gets_str(mrb_state *mrb, struct mrb_io *fptr, const struct io_gets_args *args)
{
  if (!args->paragraph || (args->limit_given && args->limit == 0)) {
    return io_gets_line(mrb, fptr, args);
  }
  io_skip_newlines(mrb, fptr);
  mrb_value line = io_gets_line(mrb, fptr, args);
  if (!mrb_nil_p(line)) io_skip_newlines(mrb, fptr);
  return line;
}

static mrb_value
io_gets(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  struct io_gets_args args;

  io_get_gets_args(mrb, &args);
  return io_str_read(fptr, io_gets_str(mrb, fptr, &args));
}

static mrb_value
io_readline(mrb_state *mrb, mrb_value io)
{
  mrb_value result = io_gets(mrb, io);
  if (mrb_nil_p(result)) {
    eof_error(mrb);
  }
  return result;
}

static mrb_value
io_readlines(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  struct io_gets_args args;

  io_get_gets_args(mrb, &args);
  if (args.limit_given && args.limit == 0) {
    /* would read nothing forever */
    mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid limit: 0 for readlines");
  }
  mrb_value ary = mrb_ary_new(mrb);
  int ai = mrb_gc_arena_save(mrb);
  for (;;) {
    mrb_value line = io_str_read(fptr, io_gets_str(mrb, fptr, &args));

    if (mrb_nil_p(line)) return ary;
    mrb_ary_push(mrb, ary, line);
    mrb_gc_arena_restore(mrb, ai);
  }
}

static mrb_value
io_getc(mrb_state *mrb, mrb_value io)
{
  mrb_int len = 1;
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  struct mrb_io_buf *buf = fptr->buf;

  io_fill_buf(mrb, fptr);
  if (fptr->eof) return mrb_nil_value();
#ifdef MRB_UTF8_STRING
  const char *p = &buf->mem[buf->start];
  if (!fptr->binmode && ((*p) & 0x80)) {   /* binary mode reads bytes */
    len = mrb_utf8len(p, p+buf->len);
    if (len == 1 && buf->len < 4) { /* partial UTF-8 */
      io_fill_buf_comp(mrb, fptr);
      p = &buf->mem[buf->start];
      len = mrb_utf8len(p, p+buf->len);
    }
  }
#endif
  mrb_value str = mrb_str_new(mrb, buf->mem+buf->start, len);
  io_buf_shift(buf, len);
  return io_str_read(fptr, str);
}

static mrb_value
io_readchar(mrb_state *mrb, mrb_value io)
{
  mrb_value result = io_getc(mrb, io);
  if (mrb_nil_p(result)) {
    eof_error(mrb);
  }
  return result;
}

/*
 * call-seq:
 *   ios.getbyte -> integer or nil
 *
 * Reads a byte from the `IO` stream.
 *
 * Returns the byte as an integer, or `nil` at end of file.
 *
 *   f = File.new("testfile")
 *   f.getbyte   #=> 72
 */
static mrb_value
io_getbyte(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_read_fptr(mrb, io);
  struct mrb_io_buf *buf = fptr->buf;

  io_fill_buf(mrb, fptr);
  if (fptr->eof) return mrb_nil_value();

  unsigned char c = buf->mem[buf->start];
  io_buf_shift(buf, 1);
  return mrb_int_value(mrb, (mrb_int)c);
}

/*
 * call-seq:
 *   ios.readbyte -> integer
 *
 * Reads a byte from the `IO` stream.
 *
 * Returns the byte as an integer. Raises `EOFError` at end of file.
 *
 *   f = File.new("testfile")
 *   f.readbyte   #=> 72
 */
static mrb_value
io_readbyte(mrb_state *mrb, mrb_value io)
{
  mrb_value result = io_getbyte(mrb, io);
  if (mrb_nil_p(result)) {
    eof_error(mrb);
  }
  return result;
}

/*
 * call-seq:
 *   ios.flush -> ios
 *
 * Flushes any buffered data within the `IO` object to the underlying
 * operating system.
 *
 *   $stdout.print "no newline"
 *   $stdout.flush
 */
static mrb_value
io_flush(mrb_state *mrb, mrb_value io)
{
  io_get_open_fptr(mrb, io);
  return io;
}

/*
 * call-seq:
 *   ios.autoclose = bool -> bool
 *
 * Sets the autoclose flag.
 *
 * If the autoclose flag is set, the underlying file descriptor(s) of +ios+
 * will be closed when +ios+ is closed (explicitly via +#close+, or implicitly
 * when the +IO+ object is garbage-collected). When unset, the file
 * descriptor(s) are left open.
 *
 *   f = File.open("testfile")
 *   IO.for_fd(f.fileno).autoclose = false
 */
static mrb_value
io_set_autoclose(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  mrb_bool b;

  mrb_get_args(mrb, "b", &b);
  mrb_check_frozen(mrb, mrb_obj_ptr(io));
  fptr->close_fd = b;
  fptr->close_fd2 = b;
  return mrb_bool_value(b);
}

/*
 * call-seq:
 *   ios.autoclose? -> true or false
 *
 * Returns +true+ if the underlying file descriptor of +ios+ will be closed
 * when +ios+ is closed, otherwise +false+.
 *
 *   f = File.open("testfile")
 *   f.autoclose?         #=> true
 *   f.autoclose = false
 *   f.autoclose?         #=> false
 */
static mrb_value
io_autoclose_p(mrb_state *mrb, mrb_value io)
{
  struct mrb_io *fptr = io_get_open_fptr(mrb, io);
  return mrb_bool_value(fptr->close_fd);
}

/* ---------------------------*/
static const mrb_mt_entry io_rom_entries[] = {
  MRB_MT_ENTRY(io_init,              MRB_SYM(initialize), MRB_ARGS_ARG(1,2)),
  MRB_MT_ENTRY(io_init_copy, MRB_SYM(initialize_copy), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(io_reopen,            MRB_SYM(reopen),        MRB_ARGS_ARG(1,2)),
  MRB_MT_ENTRY(io_isatty,            MRB_SYM(isatty),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_eof,               MRB_SYM_Q(eof),         MRB_ARGS_NONE()),  /* 15.2.20.5.6 */
  MRB_MT_ENTRY(io_getc,              MRB_SYM(getc),          MRB_ARGS_NONE()),  /* 15.2.20.5.8 */
  MRB_MT_ENTRY(io_gets,              MRB_SYM(gets), MRB_ARGS_OPT(2) | MRB_ARGS_KEY(1,0)),  /* 15.2.20.5.9 */
  MRB_MT_ENTRY(io_read,              MRB_SYM(read), MRB_ARGS_OPT(2)),  /* 15.2.20.5.14 */
  MRB_MT_ENTRY(io_readchar,          MRB_SYM(readchar),      MRB_ARGS_NONE()),  /* 15.2.20.5.15 */
  MRB_MT_ENTRY(io_readline,          MRB_SYM(readline), MRB_ARGS_OPT(2) | MRB_ARGS_KEY(1,0)),  /* 15.2.20.5.16 */
  MRB_MT_ENTRY(io_readlines,         MRB_SYM(readlines), MRB_ARGS_OPT(2) | MRB_ARGS_KEY(1,0)),  /* 15.2.20.5.17 */
  MRB_MT_ENTRY(io_binmode,           MRB_SYM(binmode),       MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_binmode_p,         MRB_SYM_Q(binmode),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_external_encoding, MRB_SYM(external_encoding), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_internal_encoding, MRB_SYM(internal_encoding), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_set_encoding,      MRB_SYM(set_encoding),  MRB_ARGS_ARG(1,1) | MRB_ARGS_KEY(0,1)),
  MRB_MT_ENTRY(io_sync,              MRB_SYM(sync),          MRB_ARGS_NONE()),  /* 15.2.20.5.18 */
  MRB_MT_ENTRY(io_set_sync,          MRB_SYM_E(sync), MRB_ARGS_REQ(1)),  /* 15.2.20.5.19 */
  MRB_MT_ENTRY(io_sysread,           MRB_SYM(sysread), MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(io_readpartial,       MRB_SYM(readpartial), MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(io_read_nonblock,     MRB_SYM(read_nonblock), MRB_ARGS_ARG(1,1) | MRB_ARGS_KEY(1,0)),
  MRB_MT_ENTRY(io_write_nonblock,    MRB_SYM(write_nonblock), MRB_ARGS_REQ(1) | MRB_ARGS_KEY(1,0)),
  MRB_MT_ENTRY(io_to_io,             MRB_SYM(to_io),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_sysseek,           MRB_SYM(sysseek), MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(io_syswrite,          MRB_SYM(syswrite), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_seek,              MRB_SYM(seek), MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(io_close,             MRB_SYM(close),         MRB_ARGS_NONE()),  /* 15.2.20.5.1 */
  MRB_MT_ENTRY(io_close_write,       MRB_SYM(close_write),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_set_close_on_exec, MRB_SYM_E(close_on_exec), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_close_on_exec_p,   MRB_SYM_Q(close_on_exec), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_closed,            MRB_SYM_Q(closed),      MRB_ARGS_NONE()),  /* 15.2.20.5.2 */
  MRB_MT_ENTRY(io_flush,             MRB_SYM(flush),         MRB_ARGS_NONE()),  /* 15.2.20.5.7 */
  MRB_MT_ENTRY(io_ungetc,            MRB_SYM(ungetc), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_ungetbyte,         MRB_SYM(ungetbyte), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_pos,               MRB_SYM(pos),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_pid,               MRB_SYM(pid),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_fileno,            MRB_SYM(fileno),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_write,             MRB_SYM(write), MRB_ARGS_ANY()),  /* 15.2.20.5.20 */
  MRB_MT_ENTRY(io_puts,              MRB_SYM(puts), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(io_print,             MRB_SYM(print), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(io_putc,              MRB_SYM(putc), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_lshift,            MRB_OPSYM(lshift), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_pread,             MRB_SYM(pread), MRB_ARGS_ANY()),  /* Ruby 2.5 feature */
  MRB_MT_ENTRY(io_pwrite,            MRB_SYM(pwrite), MRB_ARGS_ANY()),  /* Ruby 2.5 feature */
  MRB_MT_ENTRY(io_getbyte,           MRB_SYM(getbyte),       MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_readbyte,          MRB_SYM(readbyte),      MRB_ARGS_NONE()),
  MRB_MT_ENTRY(io_set_autoclose,     MRB_SYM_E(autoclose),   MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(io_autoclose_p,       MRB_SYM_Q(autoclose),   MRB_ARGS_NONE()),
};

void
mrb_init_io(mrb_state *mrb)
{
  struct RClass *io = mrb_define_class_id(mrb, MRB_SYM(IO), mrb->object_class);
  MRB_SET_INSTANCE_TT(io, MRB_TT_CDATA);

  mrb_include_module(mrb, io, mrb_module_get_id(mrb, MRB_SYM(Enumerable))); /* 15.2.20.3 */
  mrb_define_class_method_id(mrb, io, MRB_SYM(_popen),  io_s_popen,   MRB_ARGS_ARG(1,2));
#ifdef MRB_HAL_IO_HAS_SPAWN_PROCESS
  mrb_define_class_method_id(mrb, io, MRB_SYM(__exit_child), io_s_exit_child, MRB_ARGS_REQ(1));
#endif
  mrb_define_class_method_id(mrb, io, MRB_SYM(_sysclose),  io_s_sysclose, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, io, MRB_SYM(for_fd),  io_s_for_fd,   MRB_ARGS_ARG(1,2));
  mrb_define_class_method_id(mrb, io, MRB_SYM(select),  io_s_select,  MRB_ARGS_ARG(1,3));
  mrb_define_class_method_id(mrb, io, MRB_SYM(sysopen), io_s_sysopen, MRB_ARGS_ARG(1,2));
  mrb_define_class_method_id(mrb, io, MRB_SYM(_pipe), io_s_pipe, MRB_ARGS_NONE());

  MRB_MT_INIT_ROM(mrb, io, io_rom_entries);

  /* Use the HAL's platform-independent whence values; mrb_hal_io_lseek()
     maps them back to the platform SEEK_* (these coincide on POSIX). */
  mrb_define_const_id(mrb, io, MRB_SYM(SEEK_SET), mrb_fixnum_value(MRB_IO_SEEK_SET));
  mrb_define_const_id(mrb, io, MRB_SYM(SEEK_CUR), mrb_fixnum_value(MRB_IO_SEEK_CUR));
  mrb_define_const_id(mrb, io, MRB_SYM(SEEK_END), mrb_fixnum_value(MRB_IO_SEEK_END));
}
