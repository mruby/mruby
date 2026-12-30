/*
** io_hal.c - Windows HAL implementation for mruby-io
**
** See Copyright Notice in mruby.h
**
** Windows implementation for I/O operations using Win32 APIs.
** Supported platforms: Windows, MinGW
*/

#include <mruby.h>
#include "io_hal.h"

#include <winsock2.h>
#include <windows.h>
#include <io.h>
#include <fcntl.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <direct.h>
#include <sys/utime.h>
#include <time.h>
#include <stdint.h>

/* Maximum path length */
#ifndef PATH_MAX
#define PATH_MAX 4096
#endif

/*
 * Helper Functions
 */

/* The permission bits, this host's to the HAL's.  The C runtime names
   three, _S_IREAD, _S_IWRITE and _S_IEXEC, and they are the owner's.
   _stat() reports all three, _S_IEXEC from the file's extension, while
   _chmod(), _umask() and _open() read _S_IREAD and _S_IWRITE and no others,
   so a mode handed down is read for its owner read and write bits alone.
   `File.umask(0022)` must leave the owner writing; collapsing any write bit
   into _S_IWRITE would hand _umask() the one bit that takes writing away.
   What _stat() reports for group and other is a mirror of the owner's,
   which convert_stat() makes for itself. */
static mrb_int
perm_to_hal(unsigned short m)
{
  return ((m & _S_IREAD)  ? MRB_IO_S_IRUSR : 0) |
         ((m & _S_IWRITE) ? MRB_IO_S_IWUSR : 0) |
         ((m & _S_IEXEC)  ? MRB_IO_S_IXUSR : 0);
}

/* The same the other way, for a mode handed down from Ruby.  No _S_IEXEC:
   none of the three that take a mode reads it, and _open() is documented
   to refuse a mode with anything beyond the two. */
static int
perm_from_hal(mrb_int m)
{
  return ((m & MRB_IO_S_IRUSR) ? _S_IREAD  : 0) |
         ((m & MRB_IO_S_IWUSR) ? _S_IWRITE : 0);
}

/* Convert Windows struct _stat64 to mrb_io_stat */
static void
convert_stat(const struct _stat64 *src, mrb_io_stat *dst)
{
  dst->st_dev = (uint64_t)src->st_dev;
  dst->st_ino = (uint64_t)src->st_ino;
  /* The kind is tested with the runtime's own names and written in the
     HAL's terms; _stat64() names a regular file, a directory and a
     character device and nothing else, and a kind it cannot name leaves
     the type empty, which every MRB_IO_S_IS* reads as false. */
  dst->st_mode = perm_to_hal(src->st_mode);
  dst->st_mode |= (dst->st_mode >> 3) | (dst->st_mode >> 6);
  if ((src->st_mode & _S_IFMT) == _S_IFREG) {
    dst->st_mode |= MRB_IO_S_IFREG;
  }
  else if ((src->st_mode & _S_IFMT) == _S_IFDIR) {
    dst->st_mode |= MRB_IO_S_IFDIR;
  }
  else if ((src->st_mode & _S_IFMT) == _S_IFCHR) {
    dst->st_mode |= MRB_IO_S_IFCHR;
  }
  dst->st_nlink = (mrb_int)src->st_nlink;
  dst->st_uid = 0;  /* Windows doesn't have Unix-style UIDs */
  dst->st_gid = 0;  /* Windows doesn't have Unix-style GIDs */
  dst->st_rdev = (mrb_int)src->st_rdev;
  dst->st_size = (mrb_int)src->st_size;
  dst->st_atime = (mrb_int)src->st_atime;
  dst->st_mtime = (mrb_int)src->st_mtime;
  dst->st_ctime = (mrb_int)src->st_ctime;
  /* _stat64() has whole seconds */
  dst->atime_usec = dst->mtime_usec = dst->ctime_usec = 0;
  dst->st_blksize = 512;
  dst->st_blocks = (dst->st_size + 511) / 512;
}

/* Test the last path character without mistaking a DBCS trail byte for '\\'. */
static int
path_has_trailing_separator(const char *path)
{
  const unsigned char *p = (const unsigned char*)path;
  UINT codepage = GetACP();
  int trailing_separator = 0;

  while (*p) {
    if (IsDBCSLeadByteEx(codepage, *p) && p[1] != '\0') {
      p += 2;
      trailing_separator = 0;
    }
    else {
      trailing_separator = (*p == '/' || *p == '\\');
      p++;
    }
  }

  return trailing_separator;
}

/* Convert errno to Windows errno */
static void
set_errno_from_win_error(DWORD error)
{
  switch (error) {
    case ERROR_FILE_NOT_FOUND:
    case ERROR_PATH_NOT_FOUND:
      errno = ENOENT;
      break;
    case ERROR_ACCESS_DENIED:
      errno = EACCES;
      break;
    case ERROR_NOT_ENOUGH_MEMORY:
      errno = ENOMEM;
      break;
    case ERROR_INVALID_HANDLE:
      errno = EBADF;
      break;
    case ERROR_ALREADY_EXISTS:
      errno = EEXIST;
      break;
    default:
      errno = EIO;
      break;
  }
}

/*
 * File Operations
 */

int
mrb_hal_io_stat(mrb_state *mrb, const char *path, mrb_io_stat *st)
{
  struct _stat64 s;
  (void)mrb;

  if (path_has_trailing_separator(path)) {
    size_t path_len = strlen(path);
    char *stat_path;
    int ret;
    int saved_errno;

    if (path_len > SIZE_MAX - 2) {
      errno = ENOMEM;
      return -1;
    }
    /* Keep roots and separators intact so the final component is ".". */
    stat_path = (char*)malloc(path_len + 2);
    if (stat_path == NULL) {
      errno = ENOMEM;
      return -1;
    }
    memcpy(stat_path, path, path_len);
    stat_path[path_len] = '.';
    stat_path[path_len + 1] = '\0';

    ret = _stat64(stat_path, &s);
    saved_errno = errno;
    free(stat_path);
    errno = saved_errno;
    if (ret == -1) {
      return -1;
    }
    /* Some CRTs ignore "/." on regular files, so enforce directory semantics. */
    if ((s.st_mode & _S_IFMT) != _S_IFDIR) {
      errno = ENOTDIR;
      return -1;
    }
  }
  else if (_stat64(path, &s) == -1) {
    return -1;
  }
  convert_stat(&s, st);
  return 0;
}

int
mrb_hal_io_fstat(mrb_state *mrb, int fd, mrb_io_stat *st)
{
  struct _stat64 s;
  (void)mrb;

  if (_fstat64(fd, &s) == -1) {
    return -1;
  }
  convert_stat(&s, st);
  return 0;
}

int
mrb_hal_io_lstat(mrb_state *mrb, const char *path, mrb_io_stat *st)
{
  /* Windows doesn't distinguish lstat from stat */
  return mrb_hal_io_stat(mrb, path, st);
}

int
mrb_hal_io_birthtime(mrb_state *mrb, const char *path, int fd, mrb_int *t)
{
  mrb_io_stat st;

  if ((path ? mrb_hal_io_stat(mrb, path, &st) : mrb_hal_io_fstat(mrb, fd, &st)) == -1) {
    return -1;
  }
  /* _stat64()'s st_ctime is the creation time */
  *t = st.st_ctime;
  return 0;
}

int
mrb_hal_io_chmod(mrb_state *mrb, const char *path, mrb_int mode)
{
  (void)mrb;
  return _chmod(path, perm_from_hal(mode));
}

#ifdef MRB_HAL_IO_HAS_FCHMOD
int
mrb_hal_io_fchmod(mrb_state *mrb, int fd, mrb_int mode)
{
  HANDLE h, attr;
  BY_HANDLE_FILE_INFORMATION info;
  FILE_BASIC_INFO basic;
  BOOL ok;
  (void)mrb;

  h = (HANDLE)_get_osfhandle(fd);
  if (h == INVALID_HANDLE_VALUE) {
    errno = EBADF;
    return -1;
  }
  /* a file open to read only has no right to change its attributes; one more
     handle to the same file has */
  attr = ReOpenFile(h, FILE_READ_ATTRIBUTES | FILE_WRITE_ATTRIBUTES,
                    FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, 0);
  if (attr == INVALID_HANDLE_VALUE) {
    set_errno_from_win_error(GetLastError());
    return -1;
  }

  ok = GetFileInformationByHandle(attr, &info);
  if (ok) {
    /* the one permission _chmod() changes too.  A time of 0 is left as it
       is, and so would the attributes be, for which 0 is not a value. */
    memset(&basic, 0, sizeof(basic));
    basic.FileAttributes = info.dwFileAttributes & ~(DWORD)FILE_ATTRIBUTE_READONLY;
    if (!(perm_from_hal(mode) & _S_IWRITE)) {
      basic.FileAttributes |= FILE_ATTRIBUTE_READONLY;
    }
    if (basic.FileAttributes == 0) basic.FileAttributes = FILE_ATTRIBUTE_NORMAL;
    ok = SetFileInformationByHandle(attr, FileBasicInfo, &basic, sizeof(basic));
  }
  if (!ok) set_errno_from_win_error(GetLastError());
  CloseHandle(attr);
  return ok ? 0 : -1;
}
#endif /* MRB_HAL_IO_HAS_FCHMOD */

int
mrb_hal_io_access(mrb_state *mrb, const char *path, int mode)
{
  int amode = 0;

  if (mode & MRB_IO_ACCESS_R) amode |= 4;
  if (mode & MRB_IO_ACCESS_W) amode |= 2;
  if (_access(path, amode) != 0) return -1;
  if (mode & MRB_IO_ACCESS_X) {
    /* no execute permission here: _stat() gives a directory, and a file
       by its extension (.exe, .bat and the like), the owner's execute bit */
    mrb_io_stat st;

    if (mrb_hal_io_stat(mrb, path, &st) != 0) return -1;
    if (!MRB_IO_S_ISDIR(st.st_mode) && !(st.st_mode & MRB_IO_S_IXUSR)) {
      errno = EACCES;
      return -1;
    }
  }
  return 0;
}

int
mrb_hal_io_utime(mrb_state *mrb, const char *path,
                 const mrb_io_timeval *atime,
                 const mrb_io_timeval *mtime)
{
  struct _utimbuf t;
  time_t now;

  (void)mrb;
  if (!atime && !mtime) return _utime(path, NULL);
  now = time(NULL);
  /* _utime keeps whole seconds */
  t.actime = atime ? (time_t)atime->tv_sec : now;
  t.modtime = mtime ? (time_t)mtime->tv_sec : now;
  return _utime(path, &t);
}

mrb_int
mrb_hal_io_umask(mrb_state *mrb, mrb_int mask)
{
  int old;
  (void)mrb;

  if (mask < 0) {
    /* Just query current value */
    old = _umask(0);
    _umask(old);
  }
  else {
    old = _umask(perm_from_hal(mask));
  }
  return perm_to_hal((unsigned short)old);
}

int
mrb_hal_io_ftruncate(mrb_state *mrb, int fd, mrb_int length)
{
  (void)mrb;
  return _chsize_s(fd, (__int64)length);
}

#ifdef MRB_HAL_IO_HAS_FLOCK
int
mrb_hal_io_flock(mrb_state *mrb, int fd, int operation)
{
  HANDLE h;
  OVERLAPPED overlapped;
  DWORD flags = 0;
  (void)mrb;

  h = (HANDLE)_get_osfhandle(fd);
  if (h == INVALID_HANDLE_VALUE) {
    errno = EBADF;
    return -1;
  }

  memset(&overlapped, 0, sizeof(overlapped));

  if (operation & MRB_IO_LOCK_UN) {
    if (!UnlockFileEx(h, 0, MAXDWORD, MAXDWORD, &overlapped)) {
      set_errno_from_win_error(GetLastError());
      return -1;
    }
    return 0;
  }

  if (operation & MRB_IO_LOCK_EX) {
    flags |= LOCKFILE_EXCLUSIVE_LOCK;
  }
  if (operation & MRB_IO_LOCK_NB) {
    flags |= LOCKFILE_FAIL_IMMEDIATELY;
  }

  if (!LockFileEx(h, flags, 0, MAXDWORD, MAXDWORD, &overlapped)) {
    set_errno_from_win_error(GetLastError());
    return -1;
  }

  return 0;
}
#endif /* MRB_HAL_IO_HAS_FLOCK */

int
mrb_hal_io_unlink(mrb_state *mrb, const char *path)
{
  (void)mrb;
  return _unlink(path);
}

int
mrb_hal_io_rename(mrb_state *mrb, const char *oldpath, const char *newpath)
{
  (void)mrb;
  return rename(oldpath, newpath);
}

char*
mrb_hal_io_realpath(mrb_state *mrb, const char *path, char *resolved)
{
  DWORD ret;
  (void)mrb;

  ret = GetFullPathName(path, PATH_MAX, resolved, NULL);
  if (ret == 0 || ret >= PATH_MAX) {
    set_errno_from_win_error(GetLastError());
    return NULL;
  }
  return resolved;
}

char*
mrb_hal_io_getcwd(mrb_state *mrb, char *buf, size_t size)
{
  (void)mrb;
  return _getcwd(buf, (int)size);
}

const char*
mrb_hal_io_getenv(mrb_state *mrb, const char *name)
{
  (void)mrb;
  return getenv(name);
}

const char*
mrb_hal_io_gethome(mrb_state *mrb, const char *username)
{
  const char *home;
  (void)mrb;

  if (username != NULL && *username != '\0') {
    /* Windows doesn't have a simple way to get other users' home directories */
    errno = ENOSYS;
    return NULL;
  }

  /* Try USERPROFILE first, then HOMEDRIVE+HOMEPATH */
  home = getenv("USERPROFILE");
  if (home == NULL) {
    const char *homedrive = getenv("HOMEDRIVE");
    const char *homepath = getenv("HOMEPATH");
    if (homedrive && homepath) {
      static char homebuf[PATH_MAX];
      snprintf(homebuf, PATH_MAX, "%s%s", homedrive, homepath);
      return homebuf;
    }
    errno = ENOENT;
    return NULL;
  }

  return home;
}

/*
 * Core I/O Operations
 */

int
mrb_hal_io_open(mrb_state *mrb, const char *path, int flags, mrb_int mode)
{
  int fd;
  (void)mrb;

  /* Honor the caller's flags verbatim. mruby-io selects text vs binary
     mode itself (it adds O_BINARY only for a "b" mode), so forcing
     _O_BINARY here would override that and break the text-mode CRLF
     handling that IO#gets and friends rely on. */
  fd = _open(path, flags, perm_from_hal(mode));
  if (fd == -1) {
    return -1;
  }

  /* Set close-on-exec for non-standard descriptors */
  if (fd > 2) {
    SetHandleInformation((HANDLE)_get_osfhandle(fd), HANDLE_FLAG_INHERIT, 0);
  }

  return fd;
}

int
mrb_hal_io_close(mrb_state *mrb, int fd)
{
  (void)mrb;
  return _close(fd);
}

mrb_int
mrb_hal_io_read(mrb_state *mrb, int fd, void *buf, size_t count)
{
  (void)mrb;
  return (mrb_int)_read(fd, buf, (unsigned int)count);
}

#define MRB_CONSOLE_WRITE_CHUNK_SIZE 16384

static size_t
console_utf8_chunk_size(const unsigned char *buf, size_t count)
{
  size_t len = count > MRB_CONSOLE_WRITE_CHUNK_SIZE ? MRB_CONSOLE_WRITE_CHUNK_SIZE : count;
  size_t lead;
  int sequence_len;

  if (len == count || (buf[len] & 0xc0) != 0x80) {
    return len;
  }

  /* Do not split a valid UTF-8 sequence across console writes. */
  lead = len;
  for (int i = 0; i < 3 && lead > 0 && (buf[lead] & 0xc0) == 0x80; i++) {
    lead--;
  }

  if ((buf[lead] & 0xe0) == 0xc0) {
    sequence_len = 2;
  }
  else if ((buf[lead] & 0xf0) == 0xe0) {
    sequence_len = 3;
  }
  else if ((buf[lead] & 0xf8) == 0xf0) {
    sequence_len = 4;
  }
  else {
    return len;
  }

  return lead + (size_t)sequence_len > len ? lead : len;
}

mrb_int
mrb_hal_io_write(mrb_state *mrb, int fd, const void *buf, size_t count)
{
  if (count == 0) {
    return 0;
  }

  /*
   * The Windows console does not interpret the UTF-8 bytes written by the
   * CRT according to the string's encoding.  Match the core print path by
   * converting terminal output to UTF-16 and writing it through the wide
   * character console API.  Keep using _write() for redirected output so
   * files and pipes continue to receive the original bytes.
   */
  if (_isatty(fd)) {
    HANDLE handle = (HANDLE)_get_osfhandle(fd);
    const unsigned char *bytes = (const unsigned char*)buf;
    size_t offset = 0;

    while (offset < count) {
      size_t chunk_len = console_utf8_chunk_size(bytes + offset, count - offset);
      int wlen = MultiByteToWideChar(CP_UTF8, 0, (const char*)bytes + offset,
                                     (int)chunk_len, NULL, 0);
      wchar_t *utf16;
      DWORD total_written = 0;

      if (wlen == 0) {
        set_errno_from_win_error(GetLastError());
        return -1;
      }

      utf16 = (wchar_t*)mrb_malloc(mrb, (size_t)wlen * sizeof(wchar_t));
      if (MultiByteToWideChar(CP_UTF8, 0, (const char*)bytes + offset,
                              (int)chunk_len, utf16, wlen) == 0) {
        DWORD error = GetLastError();
        mrb_free(mrb, utf16);
        set_errno_from_win_error(error);
        return -1;
      }

      while (total_written < (DWORD)wlen) {
        DWORD written;
        if (!WriteConsoleW(handle, utf16 + total_written,
                           (DWORD)wlen - total_written, &written, NULL)) {
          DWORD error = GetLastError();
          mrb_free(mrb, utf16);
          set_errno_from_win_error(error);
          return -1;
        }
        if (written == 0) {
          mrb_free(mrb, utf16);
          errno = EIO;
          return -1;
        }
        total_written += written;
      }

      mrb_free(mrb, utf16);
      offset += chunk_len;
    }

    return (mrb_int)count;
  }

  (void)mrb;
  return (mrb_int)_write(fd, buf, (unsigned int)count);
}

mrb_int
mrb_hal_io_lseek(mrb_state *mrb, int fd, mrb_int offset, int whence)
{
  int win_whence;
  (void)mrb;

  /* Convert MRB_IO_SEEK_* to Windows SEEK_* */
  switch (whence) {
    case MRB_IO_SEEK_SET: win_whence = SEEK_SET; break;
    case MRB_IO_SEEK_CUR: win_whence = SEEK_CUR; break;
    case MRB_IO_SEEK_END: win_whence = SEEK_END; break;
    default:
      errno = EINVAL;
      return -1;
  }

  return (mrb_int)_lseeki64(fd, (__int64)offset, win_whence);
}

int
mrb_hal_io_dup(mrb_state *mrb, int fd)
{
  int new_fd;
  (void)mrb;

  new_fd = _dup(fd);
  if (new_fd == -1) {
    return -1;
  }

  /* Set close-on-exec */
  if (new_fd > 2) {
    SetHandleInformation((HANDLE)_get_osfhandle(new_fd), HANDLE_FLAG_INHERIT, 0);
  }

  return new_fd;
}

int
mrb_hal_io_dup2(mrb_state *mrb, int fd, int new_fd)
{
  (void)mrb;

  if (_dup2(fd, new_fd) != 0) return -1;

  /* Set close-on-exec */
  if (new_fd > 2) {
    SetHandleInformation((HANDLE)_get_osfhandle(new_fd), HANDLE_FLAG_INHERIT, 0);
  }
  return 0;
}

int
mrb_hal_io_fcntl(mrb_state *mrb, int fd, int cmd, int arg)
{
  /* Windows has limited fcntl support */
  (void)mrb;
  (void)fd;
  (void)cmd;
  (void)arg;
  errno = ENOSYS;
  return -1;
}

int
mrb_hal_io_isatty(mrb_state *mrb, int fd)
{
  (void)mrb;
  return _isatty(fd) ? 1 : 0;
}

int
mrb_hal_io_pipe(mrb_state *mrb, int fds[2])
{
  int ret;
  (void)mrb;

  ret = _pipe(fds, 4096, _O_BINARY);
  if (ret == -1) {
    return -1;
  }

  /* Set close-on-exec on both ends */
  SetHandleInformation((HANDLE)_get_osfhandle(fds[0]), HANDLE_FLAG_INHERIT, 0);
  SetHandleInformation((HANDLE)_get_osfhandle(fds[1]), HANDLE_FLAG_INHERIT, 0);

  return 0;
}

/*
 * Process Operations
 */

#ifdef MRB_HAL_IO_HAS_SPAWN_PROCESS
int
mrb_hal_io_spawn_process(mrb_state *mrb, const char *cmd,
                          int stdin_fd, int stdout_fd, int stderr_fd,
                          int *pid)
{
  STARTUPINFO si;
  PROCESS_INFORMATION pi;
  HANDLE h_stdin = INVALID_HANDLE_VALUE;
  HANDLE h_stdout = INVALID_HANDLE_VALUE;
  HANDLE h_stderr = INVALID_HANDLE_VALUE;
  char cmdline[8192];
  BOOL ret;
  (void)mrb;

  /* Skip leading whitespace */
  while (*cmd == ' ' || *cmd == '\t' || *cmd == '\n') {
    cmd++;
  }

  if (!*cmd) {
    errno = ENOENT;
    return -1;
  }

  /* Build command line - use cmd.exe to execute */
  snprintf(cmdline, sizeof(cmdline), "cmd.exe /c %s", cmd);

  /* Setup startup info */
  memset(&si, 0, sizeof(si));
  si.cb = sizeof(si);
  si.dwFlags = STARTF_USESTDHANDLES;

  /* Convert file descriptors to handles and make them inheritable */
  if (stdin_fd != -1) {
    h_stdin = (HANDLE)_get_osfhandle(stdin_fd);
    SetHandleInformation(h_stdin, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
    si.hStdInput = h_stdin;
  }
  else {
    si.hStdInput = GetStdHandle(STD_INPUT_HANDLE);
  }

  if (stdout_fd != -1) {
    h_stdout = (HANDLE)_get_osfhandle(stdout_fd);
    SetHandleInformation(h_stdout, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
    si.hStdOutput = h_stdout;
  }
  else {
    si.hStdOutput = GetStdHandle(STD_OUTPUT_HANDLE);
  }

  if (stderr_fd != -1) {
    h_stderr = (HANDLE)_get_osfhandle(stderr_fd);
    SetHandleInformation(h_stderr, HANDLE_FLAG_INHERIT, HANDLE_FLAG_INHERIT);
    si.hStdError = h_stderr;
  }
  else {
    si.hStdError = GetStdHandle(STD_ERROR_HANDLE);
  }

  /* Create process */
  memset(&pi, 0, sizeof(pi));
  ret = CreateProcess(NULL, cmdline, NULL, NULL, TRUE, 0, NULL, NULL, &si, &pi);

  if (!ret) {
    set_errno_from_win_error(GetLastError());
    return -1;
  }

  /* Close thread handle - we don't need it */
  CloseHandle(pi.hThread);

  /* Store process handle as PID (will be used in waitpid) */
  *pid = (int)(intptr_t)pi.hProcess;

  return 0;
}

int
mrb_hal_io_fork_process(mrb_state *mrb, int stdin_fd, int stdout_fd, int *pid)
{
  (void)mrb; (void)stdin_fd; (void)stdout_fd; (void)pid;
  errno = ENOSYS;
  return -1;
}

int
mrb_hal_io_waitpid(mrb_state *mrb, int pid, int *status, int options)
{
  HANDLE h = (HANDLE)(intptr_t)pid;
  DWORD wait_result;
  DWORD exit_code;
  DWORD timeout;
  (void)mrb;

  /* Convert options to timeout */
  timeout = (options != 0) ? 0 : INFINITE;

  wait_result = WaitForSingleObject(h, timeout);

  if (wait_result == WAIT_TIMEOUT) {
    return 0;  /* Non-blocking wait, no change */
  }

  /* A -1 is final to the caller, which drops the pid, so the handle goes
     with it either way. */
  if (wait_result != WAIT_OBJECT_0) {
    set_errno_from_win_error(GetLastError());
    CloseHandle(h);
    return -1;
  }

  if (!GetExitCodeProcess(h, &exit_code)) {
    set_errno_from_win_error(GetLastError());
    CloseHandle(h);
    return -1;
  }

  if (status != NULL) {
    /* The raw status on this host is the exit code itself: io.c reads it
       through a WEXITSTATUS() that is the identity here, and the Windows
       port of mruby-process decodes it the same way. */
    *status = (int)exit_code;
  }

  CloseHandle(h);

  return pid;
}
#endif /* MRB_HAL_IO_HAS_SPAWN_PROCESS */

/*
 * I/O Multiplexing
 */

struct mrb_io_fdset {
  fd_set fds;
};

mrb_io_fdset*
mrb_hal_io_fdset_alloc(mrb_state *mrb)
{
  mrb_io_fdset *fdset = (mrb_io_fdset*)mrb_temp_alloc(mrb, sizeof(mrb_io_fdset));
  FD_ZERO(&fdset->fds);
  return fdset;
}

void
mrb_hal_io_fdset_zero(mrb_state *mrb, mrb_io_fdset *fdset)
{
  (void)mrb;
  if (fdset) {
    FD_ZERO(&fdset->fds);
  }
}

void
mrb_hal_io_fdset_set(mrb_state *mrb, int fd, mrb_io_fdset *fdset)
{
  (void)mrb;
  if (fdset->fds.fd_count >= FD_SETSIZE) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "too many sockets for fd_set");
      return;
  }

  if (fdset) {
    FD_SET(fd, &fdset->fds);
  }
}

int
mrb_hal_io_fdset_isset(mrb_state *mrb, int fd, mrb_io_fdset *fdset)
{
  (void)mrb;
  if (fdset) {
    return FD_ISSET(fd, &fdset->fds);
  }
  return 0;
}

int
mrb_hal_io_select(mrb_state *mrb, int nfds,
                   mrb_io_fdset *readfds,
                   mrb_io_fdset *writefds,
                   mrb_io_fdset *errorfds,
                   mrb_io_timeval *timeout)
{
  fd_set *r = readfds ? &readfds->fds : NULL;
  fd_set *w = writefds ? &writefds->fds : NULL;
  fd_set *e = errorfds ? &errorfds->fds : NULL;
  struct timeval *tv = NULL;
  struct timeval tv_storage;
  (void)mrb;
  (void)nfds;  /* Windows select() doesn't use nfds */

  if (timeout) {
    tv_storage.tv_sec = (long)timeout->tv_sec;
    tv_storage.tv_usec = (long)timeout->tv_usec;
    tv = &tv_storage;
  }

  return select(0, r, w, e, tv);
}

/*
 * HAL Initialization/Finalization
 */

void
mrb_hal_io_init(mrb_state *mrb)
{
  (void)mrb;
  /* Initialize Winsock for select() support */
  WSADATA wsaData;
  WSAStartup(MAKEWORD(2, 2), &wsaData);
}

void
mrb_hal_io_final(mrb_state *mrb)
{
  (void)mrb;
  /* Cleanup Winsock */
  WSACleanup();
}
