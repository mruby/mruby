/*
** io_hal.h - IO Hardware Abstraction Layer (HAL)
**
** See Copyright Notice in mruby.h
**
** This header defines the HAL interface for platform-specific I/O operations.
** Platform-specific implementations (hal-posix-io, hal-win-io, etc.) must
** provide all functions declared here.
*/

#ifndef MRUBY_IO_HAL_H
#define MRUBY_IO_HAL_H

#include <mruby.h>

/*
 * What the port implements
 *
 * The port publishes it in a header under its include/, and the build puts
 * that directory on the include path of this gem and of every gem that
 * depends on it.  Whether a method exists is the port's to say, because the
 * port is what a build names: a cross build has no host to detect one from,
 * and a `hal-io-<conf>` gem may stand in for the bundled ports altogether.
 * What each macro says, and what it guards, is written where it is defined.
 *
 * MRB_NO_IO_POPEN is a build's veto over process creation: a configuration
 * that defines it gets a gem with no `IO.popen` whatever the port could do.
 */
#include "io_hal_features.h"

#ifdef MRB_NO_IO_POPEN
# undef MRB_HAL_IO_HAS_SPAWN_PROCESS
#endif

MRB_BEGIN_DECL

/*
 * Platform-independent type definitions
 */

/* A host that names struct stat's time fields with macros (st_atime for
   st_atim.tv_sec, as glibc does) would rewrite the same names below, whose
   own are plain members.  A source of this gem includes <sys/stat.h> after
   this header and never sees them defined here, but the amalgamated build
   puts every header in one translation unit, where another gem's header
   (mruby-compiler's prism) has pulled <sys/stat.h> in first.  Set them
   aside across the struct and put them back, so that reading the system's
   fields by their documented names still works afterwards. */
#ifdef st_atime
# define MRB_IO_STAT_TIME_MACROS_SET_ASIDE
# if defined(__GNUC__) || defined(__clang__) || defined(_MSC_VER)
#  pragma push_macro("st_atime")
#  pragma push_macro("st_mtime")
#  pragma push_macro("st_ctime")
#  define MRB_IO_STAT_TIME_MACROS_RESTORABLE
# endif
# undef st_atime
# undef st_mtime
# undef st_ctime
#endif

/* File status structure - platform-independent representation */
typedef struct mrb_io_stat {
  uint64_t st_dev;      /* Device ID, whole: it names the file with st_ino */
  uint64_t st_ino;      /* Inode number, whole, even where mrb_int is narrower */
  mrb_int st_mode;      /* File mode/permissions */
  mrb_int st_nlink;     /* Number of hard links */
  mrb_int st_uid;       /* User ID */
  mrb_int st_gid;       /* Group ID */
  mrb_int st_rdev;      /* Device ID (if special file) */
  mrb_int  st_size;      /* File size in bytes */
  mrb_int  st_atime;     /* Last access time */
  mrb_int  st_mtime;     /* Last modification time */
  mrb_int  st_ctime;     /* Last status change time */
  mrb_int  st_blksize;   /* Block size for filesystem I/O */
  mrb_int  st_blocks;    /* Number of 512B blocks allocated */
  /* The microseconds of the three times, 0 to 999999.  A caller that reads
     them clears the struct first, so a port whose system has whole seconds
     need not set them. */
  mrb_int  atime_usec;
  mrb_int  mtime_usec;
  mrb_int  ctime_usec;
} mrb_io_stat;

#ifdef MRB_IO_STAT_TIME_MACROS_SET_ASIDE
# ifdef MRB_IO_STAT_TIME_MACROS_RESTORABLE
#  pragma pop_macro("st_ctime")
#  pragma pop_macro("st_mtime")
#  pragma pop_macro("st_atime")
#  undef MRB_IO_STAT_TIME_MACROS_RESTORABLE
# endif
# undef MRB_IO_STAT_TIME_MACROS_SET_ASIDE
#endif

/* Timeval structure for select() */
typedef struct mrb_io_timeval {
  mrb_int tv_sec;        /* Seconds */
  mrb_int tv_usec;       /* Microseconds */
} mrb_io_timeval;

/* File descriptor set for select() */
typedef struct mrb_io_fdset mrb_io_fdset;

/*
 * File mode
 *
 * The encoding of mrb_io_stat's st_mode, and of the mode `File.chmod`,
 * `File.umask` and the creation mode of mrb_hal_io_open() hand down.  These
 * numbers are the HAL's own: POSIX fixes the names S_IFMT, S_IFLNK, S_IRUSR
 * and the rest, and the S_IS*() macros that read them, but not the values
 * behind any of them.  So a port tests the host's mode with the host's own
 * macros and writes the answer in these terms, and maps them back for a
 * mode handed down; the gem above reads and writes nothing else.  The
 * permission bits are the numbers a Ruby program writes, as in
 * File.chmod(0644, path), so the language fixes them, and a port whose host
 * numbers them otherwise maps them in both directions.
 */

/* File type masks */
#define MRB_IO_S_IFMT   0170000  /* Type of file mask */
#define MRB_IO_S_IFSOCK 0140000  /* Socket */
#define MRB_IO_S_IFLNK  0120000  /* Symbolic link */
#define MRB_IO_S_IFREG  0100000  /* Regular file */
#define MRB_IO_S_IFBLK  0060000  /* Block device */
#define MRB_IO_S_IFDIR  0040000  /* Directory */
#define MRB_IO_S_IFCHR  0020000  /* Character device */
#define MRB_IO_S_IFIFO  0010000  /* FIFO */

/* File type test macros */
#define MRB_IO_S_ISREG(m)  (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFREG)
#define MRB_IO_S_ISDIR(m)  (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFDIR)
#define MRB_IO_S_ISCHR(m)  (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFCHR)
#define MRB_IO_S_ISBLK(m)  (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFBLK)
#define MRB_IO_S_ISFIFO(m) (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFIFO)
#define MRB_IO_S_ISLNK(m)  (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFLNK)
#define MRB_IO_S_ISSOCK(m) (((m) & MRB_IO_S_IFMT) == MRB_IO_S_IFSOCK)

/* Permission bits */
#define MRB_IO_S_ISUID  0004000  /* Set user ID on execution */
#define MRB_IO_S_ISGID  0002000  /* Set group ID on execution */
#define MRB_IO_S_ISVTX  0001000  /* Restricted deletion (sticky) */
#define MRB_IO_S_IRWXU  0000700  /* Read, write, execute by owner */
#define MRB_IO_S_IRUSR  0000400  /* Read by owner */
#define MRB_IO_S_IWUSR  0000200  /* Write by owner */
#define MRB_IO_S_IXUSR  0000100  /* Execute by owner */
#define MRB_IO_S_IRWXG  0000070  /* Read, write, execute by group */
#define MRB_IO_S_IRGRP  0000040  /* Read by group */
#define MRB_IO_S_IWGRP  0000020  /* Write by group */
#define MRB_IO_S_IXGRP  0000010  /* Execute by group */
#define MRB_IO_S_IRWXO  0000007  /* Read, write, execute by others */
#define MRB_IO_S_IROTH  0000004  /* Read by others */
#define MRB_IO_S_IWOTH  0000002  /* Write by others */
#define MRB_IO_S_IXOTH  0000001  /* Execute by others */

/* File lock constants */
#define MRB_IO_LOCK_SH 1  /* Shared lock */
#define MRB_IO_LOCK_EX 2  /* Exclusive lock */
#define MRB_IO_LOCK_NB 4  /* Non-blocking */
#define MRB_IO_LOCK_UN 8  /* Unlock */

/* Seek constants */
#define MRB_IO_SEEK_SET 0  /* Seek from beginning */
#define MRB_IO_SEEK_CUR 1  /* Seek from current position */
#define MRB_IO_SEEK_END 2  /* Seek from end */

/*
 * HAL Interface - File Operations
 */

/**
 * Get file status by path
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param st Output stat structure
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_stat(mrb_state *mrb, const char *path, mrb_io_stat *st);

/**
 * Get file status by descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param st Output stat structure
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_fstat(mrb_state *mrb, int fd, mrb_io_stat *st);

/**
 * Get link status (don't follow symlinks)
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param st Output stat structure
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_lstat(mrb_state *mrb, const char *path, mrb_io_stat *st);

/**
 * Change file permissions
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param mode New permission mode
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_chmod(mrb_state *mrb, const char *path, mrb_int mode);

#ifdef MRB_HAL_IO_HAS_FCHMOD
/**
 * Change the permissions of an open file
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param mode New permission mode
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_fchmod(mrb_state *mrb, int fd, mrb_int mode);
#endif /* MRB_HAL_IO_HAS_FCHMOD */

#ifdef MRB_HAL_IO_HAS_CHOWN
/**
 * Change the owner and the group of a file
 *
 * @param mrb mruby state
 * @param path File path (UTF-8), or NULL to change the open file `fd`
 * @param fd File descriptor, read when `path` is NULL
 * @param uid New owner, or (uint32_t)-1 to leave it
 * @param gid New group, or (uint32_t)-1 to leave it
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_chown(mrb_state *mrb, const char *path, int fd, uint32_t uid, uint32_t gid);
#endif /* MRB_HAL_IO_HAS_CHOWN */

/* What mrb_hal_io_access() is asked of a file, or'ed together */
#define MRB_IO_ACCESS_R 4
#define MRB_IO_ACCESS_W 2
#define MRB_IO_ACCESS_X 1
/* by the real user and group IDs rather than the effective ones, for
   File.readable_real? and the rest; a port where the two are one ignores
   it */
#define MRB_IO_ACCESS_REAL 8

/**
 * Check whether the process may read, write or execute a file
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param mode MRB_IO_ACCESS_R, MRB_IO_ACCESS_W and MRB_IO_ACCESS_X or'ed
 * @return 0 if every access asked is allowed, -1 otherwise (sets errno)
 */
int mrb_hal_io_access(mrb_state *mrb, const char *path, int mode);

#ifdef MRB_HAL_IO_HAS_OWNER
/* What mrb_hal_io_owner() answers, or'ed together */
#define MRB_IO_OWNER_USER  1  /* the effective user owns the file */
#define MRB_IO_OWNER_GROUP 2  /* its group is the effective group or one of
                                 the process's supplementary groups */
#define MRB_IO_OWNER_SUPER 4  /* the effective user bypasses permission bits
                                 (root); a port that has none leaves it out */

/**
 * Whether the process owns a file, as `File.owned?` and `File.grpowned?` ask,
 * and whether its permission bits bind the process at all, as
 * `File::Stat#readable?` and the others need to know
 *
 * @param mrb mruby state
 * @param st The file's status, from mrb_hal_io_stat()
 * @return MRB_IO_OWNER_USER, MRB_IO_OWNER_GROUP and MRB_IO_OWNER_SUPER or'ed
 */
int mrb_hal_io_owner(mrb_state *mrb, const mrb_io_stat *st);
#endif

/**
 * Set file access and modification times
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param atime New access time, or NULL for the current time
 * @param mtime New modification time, or NULL for the current time
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_utime(mrb_state *mrb, const char *path,
                     const mrb_io_timeval *atime,
                     const mrb_io_timeval *mtime);

/**
 * Set/get file creation mask
 *
 * @param mrb mruby state
 * @param mask New umask value (if < 0, only returns current value)
 * @return Previous umask value
 */
mrb_int mrb_hal_io_umask(mrb_state *mrb, mrb_int mask);

/**
 * Truncate file to specified length
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param length New file length
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_ftruncate(mrb_state *mrb, int fd, mrb_int length);

#ifdef MRB_HAL_IO_HAS_BIRTHTIME
/**
 * Get the creation time of a file
 *
 * Kept apart from mrb_hal_io_stat(): where reading it takes a system call
 * of its own (statx(2) on Linux), only the caller who asks pays for it.
 *
 * @param mrb mruby state
 * @param path File path (UTF-8), or NULL to ask by descriptor
 * @param fd File descriptor, read when path is NULL
 * @param t Output creation time in seconds
 * @return 0 on success, 1 when the file has no creation time (a filesystem
 *         or kernel that keeps none), -1 on error (sets errno)
 */
int mrb_hal_io_birthtime(mrb_state *mrb, const char *path, int fd, mrb_int *t);
#endif /* MRB_HAL_IO_HAS_BIRTHTIME */

#ifdef MRB_HAL_IO_HAS_FLOCK
/**
 * Apply or remove advisory lock on file
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param operation Lock operation (MRB_IO_LOCK_*)
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_flock(mrb_state *mrb, int fd, int operation);
#endif /* MRB_HAL_IO_HAS_FLOCK */

/**
 * Delete a file
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_unlink(mrb_state *mrb, const char *path);

/**
 * Rename a file
 *
 * @param mrb mruby state
 * @param oldpath Old file path (UTF-8)
 * @param newpath New file path (UTF-8)
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_rename(mrb_state *mrb, const char *oldpath, const char *newpath);

#ifdef MRB_HAL_IO_HAS_SYMLINK
/**
 * Create a symbolic link
 *
 * @param mrb mruby state
 * @param target Target path (UTF-8)
 * @param linkpath Link path (UTF-8)
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_symlink(mrb_state *mrb, const char *target, const char *linkpath);

/**
 * Read value of a symbolic link
 *
 * @param mrb mruby state
 * @param path Symlink path (UTF-8)
 * @param buf Buffer to store result (UTF-8)
 * @param bufsize Buffer size
 * @return Number of bytes placed in buf, -1 on error (sets errno)
 */
mrb_int mrb_hal_io_readlink(mrb_state *mrb, const char *path, char *buf, size_t bufsize);
#endif /* MRB_HAL_IO_HAS_SYMLINK */

/**
 * Resolve pathname to absolute path
 *
 * @param mrb mruby state
 * @param path Pathname (UTF-8)
 * @param resolved Buffer for resolved path (must be at least PATH_MAX size)
 * @return Pointer to resolved on success, NULL on error (sets errno)
 */
char* mrb_hal_io_realpath(mrb_state *mrb, const char *path, char *resolved);

/**
 * Get current working directory
 *
 * @param mrb mruby state
 * @param buf Buffer to store result (UTF-8)
 * @param size Buffer size
 * @return Pointer to buf on success, NULL on error (sets errno)
 */
char* mrb_hal_io_getcwd(mrb_state *mrb, char *buf, size_t size);

/**
 * Get environment variable
 *
 * @param mrb mruby state
 * @param name Variable name
 * @return Value string (UTF-8) or NULL if not found
 */
const char* mrb_hal_io_getenv(mrb_state *mrb, const char *name);

/**
 * Get user's home directory
 *
 * @param mrb mruby state
 * @param username User name (NULL for current user)
 * @return Home directory path (UTF-8) or NULL on error (sets errno)
 */
const char* mrb_hal_io_gethome(mrb_state *mrb, const char *username);

/*
 * HAL Interface - Core I/O Operations
 */

/**
 * Open file
 *
 * @param mrb mruby state
 * @param path File path (UTF-8)
 * @param flags Open flags (O_RDONLY, O_WRONLY, O_RDWR, etc.)
 * @param mode Creation mode (used if O_CREAT is set), in the MRB_IO_S_I* bits
 * @return File descriptor on success, -1 on error (sets errno)
 */
int mrb_hal_io_open(mrb_state *mrb, const char *path, int flags, mrb_int mode);

/**
 * Close file descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_close(mrb_state *mrb, int fd);

/**
 * Read from file descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param buf Buffer to store data
 * @param count Maximum bytes to read
 * @return Number of bytes read, 0 on EOF, -1 on error (sets errno)
 */
mrb_int mrb_hal_io_read(mrb_state *mrb, int fd, void *buf, size_t count);

/**
 * Write to file descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param buf Data to write
 * @param count Number of bytes to write
 * @return Number of bytes written, -1 on error (sets errno)
 */
mrb_int mrb_hal_io_write(mrb_state *mrb, int fd, const void *buf, size_t count);

/**
 * Reposition file offset
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param offset Offset value
 * @param whence Reference point (MRB_IO_SEEK_SET/CUR/END)
 * @return New offset from beginning of file, -1 on error (sets errno)
 */
mrb_int mrb_hal_io_lseek(mrb_state *mrb, int fd, mrb_int offset, int whence);

/**
 * Duplicate file descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor to duplicate
 * @return New descriptor on success, -1 on error (sets errno)
 */
int mrb_hal_io_dup(mrb_state *mrb, int fd);

/**
 * Make a descriptor number refer to what another one does, closing what it
 * referred to before
 *
 * @param mrb mruby state
 * @param fd File descriptor to duplicate
 * @param new_fd Descriptor number that takes the duplicate
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_dup2(mrb_state *mrb, int fd, int new_fd);

/**
 * Manipulate file descriptor
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param cmd Command (F_GETFD, F_SETFD, etc.)
 * @param arg Command argument
 * @return Depends on command, -1 on error (sets errno)
 */
int mrb_hal_io_fcntl(mrb_state *mrb, int fd, int cmd, int arg);

/**
 * Check if descriptor refers to terminal
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @return 1 if TTY, 0 if not, -1 on error (sets errno)
 */
int mrb_hal_io_isatty(mrb_state *mrb, int fd);

/**
 * Create pipe
 *
 * @param mrb mruby state
 * @param fds Array to store two file descriptors [read_end, write_end]
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_pipe(mrb_state *mrb, int fds[2]);

/*
 * HAL Interface - Process Operations
 */

#ifdef MRB_HAL_IO_HAS_SPAWN_PROCESS
/**
 * Spawn a new process
 *
 * Creates a new process and executes the command. File descriptors can be
 * redirected for stdin/stdout/stderr (-1 means don't redirect).
 *
 * POSIX: Uses fork() + dup2() + execl()
 * Windows: Uses CreateProcess() with STARTUPINFO
 *
 * @param mrb mruby state
 * @param cmd Command to execute (shell command)
 * @param stdin_fd File descriptor to use for stdin (-1 = don't redirect)
 * @param stdout_fd File descriptor to use for stdout (-1 = don't redirect)
 * @param stderr_fd File descriptor to use for stderr (-1 = don't redirect)
 * @param pid Output parameter for process ID
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_spawn_process(mrb_state *mrb, const char *cmd,
                               int stdin_fd, int stdout_fd, int stderr_fd,
                               int *pid);

/**
 * Fork the process without running a command, for `IO.popen("-")`
 *
 * Both processes return 0, the parent with the child's pid in *pid and the
 * child with 0 there. In the child, stdin_fd and stdout_fd (-1 = don't
 * redirect) become the standard input and output and are then closed; the
 * other descriptors stay open, as fork(2) leaves them.
 *
 * POSIX: Uses fork() + dup2()
 * Windows: Fails with ENOSYS, as a process there cannot be forked
 *
 * @param mrb mruby state
 * @param stdin_fd File descriptor the child reads as stdin
 * @param stdout_fd File descriptor the child writes as stdout
 * @param pid Output parameter for process ID
 * @return 0 on success, -1 on error (sets errno)
 */
int mrb_hal_io_fork_process(mrb_state *mrb, int stdin_fd, int stdout_fd,
                            int *pid);

/**
 * Wait for a process mrb_hal_io_spawn_process() or
 * mrb_hal_io_fork_process() started
 *
 * The pid is the one that function handed out, whatever it stands for on
 * this port (a process ID on POSIX, a process handle on Windows): the gem
 * never reads it, and the port owes it the wait and whatever release it
 * needs afterwards. The status is the host's raw wait status, the value
 * WEXITSTATUS() reads on this host and the one Process::Status is built
 * from; on Windows that is the exit code itself. A wait a signal cut short
 * returns -1 with errno EINTR, and the gem retries it as it does a read.
 *
 * @param mrb mruby state
 * @param pid Process ID to wait for
 * @param status Output parameter for the raw wait status
 * @param options Wait options (0 for blocking wait)
 * @return Process ID on success, -1 on error (sets errno)
 */
int mrb_hal_io_waitpid(mrb_state *mrb, int pid, int *status, int options);
#endif /* MRB_HAL_IO_HAS_SPAWN_PROCESS */

/*
 * HAL Interface - I/O Multiplexing
 */

/**
 * Allocate file descriptor set
 *
 * The set belongs to the GC, which releases it with the rest of the garbage;
 * the caller has nothing to free.
 *
 * @param mrb mruby state
 * @return Pointer to fdset
 */
mrb_io_fdset* mrb_hal_io_fdset_alloc(mrb_state *mrb);

/**
 * Clear file descriptor set
 *
 * @param mrb mruby state
 * @param fdset File descriptor set
 */
void mrb_hal_io_fdset_zero(mrb_state *mrb, mrb_io_fdset *fdset);

/**
 * Add descriptor to set
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param fdset File descriptor set
 */
void mrb_hal_io_fdset_set(mrb_state *mrb, int fd, mrb_io_fdset *fdset);

/**
 * Check if descriptor is in set
 *
 * @param mrb mruby state
 * @param fd File descriptor
 * @param fdset File descriptor set
 * @return Non-zero if fd is in set, 0 otherwise
 */
int mrb_hal_io_fdset_isset(mrb_state *mrb, int fd, mrb_io_fdset *fdset);

/**
 * Monitor multiple file descriptors
 *
 * @param mrb mruby state
 * @param nfds Highest file descriptor number + 1
 * @param readfds Set of descriptors to check for reading (NULL = ignore)
 * @param writefds Set of descriptors to check for writing (NULL = ignore)
 * @param errorfds Set of descriptors to check for errors (NULL = ignore)
 * @param timeout Timeout (NULL = block indefinitely). A wait a signal cuts
 *        short is taken up again for the time left; the caller never gets
 *        an early answer because of a signal.
 * @return Number of ready descriptors, 0 on timeout, -1 on error (sets errno)
 */
int mrb_hal_io_select(mrb_state *mrb, int nfds,
                       mrb_io_fdset *readfds,
                       mrb_io_fdset *writefds,
                       mrb_io_fdset *errorfds,
                       mrb_io_timeval *timeout);

/*
 * HAL Initialization/Finalization
 */

/**
 * Initialize I/O HAL
 *
 * Called during gem initialization. Platform-specific HAL should perform
 * any necessary setup here.
 *
 * @param mrb mruby state
 */
void mrb_hal_io_init(mrb_state *mrb);

/**
 * Finalize I/O HAL
 *
 * Called during gem finalization. Platform-specific HAL should perform
 * any necessary cleanup here.
 *
 * @param mrb mruby state
 */
void mrb_hal_io_final(mrb_state *mrb);

MRB_END_DECL

#endif /* MRUBY_IO_HAL_H */
