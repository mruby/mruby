/*
** process_hal.c - POSIX HAL implementation for mruby-process
**
** See Copyright Notice in mruby.h
**
** POSIX implementation of the process HAL using getpid(2), getppid(2),
** waitpid(2) and kill(2).  The clocks are clock_hal.c's.
** Supported platforms: Linux, macOS, BSD, Unix
*/

#include <mruby.h>
#include "process_hal.h"

#ifdef MRB_HAL_PROCESS_HAS_SETPROCTITLE
#if defined(__linux__)
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#elif defined(__APPLE__)
#include <crt_externs.h>   /* _NSGetArgc(), _NSGetArgv() */
#include <string.h>
#elif defined(__FreeBSD__) || defined(__DragonFly__)
#include <unistd.h>   /* setproctitle(3) */
#elif defined(__NetBSD__) || defined(__OpenBSD__)
#include <stdlib.h>   /* setproctitle(3) */
#endif
#endif

#include <sys/types.h>
#include <sys/wait.h>

#include <errno.h>
#include <limits.h>
#include <signal.h>
#include <unistd.h>
#if defined(__APPLE__)
# include <TargetConditionals.h>
#endif

/*
 * Feature Capabilities
 *
 * Each MRB_PROCESS_HAVE_* is always defined, to 0 or 1, so the rest of this
 * file tests it with #if rather than #ifdef; the #ifndef guard around each
 * one lets a build override the detection below where it gets a host wrong.
 */

/* Whether WIFSIGNALED's status can also say the process dumped core; not
   every host's <sys/wait.h> defines this. */
#ifndef MRB_PROCESS_HAVE_WCOREDUMP
# ifdef WCOREDUMP
#  define MRB_PROCESS_HAVE_WCOREDUMP 1
# else
#  define MRB_PROCESS_HAVE_WCOREDUMP 0
# endif
#endif

/* An mrb_int is wider than a pid_t where mrb_int is 64-bit, so a pid from
   Ruby is range-checked rather than truncated into one. */
#define PID_FITS(pid) ((pid) >= (mrb_int)INT_MIN && (pid) <= (mrb_int)INT_MAX)

/*
 * Process Identity
 */

mrb_int
mrb_hal_process_pid(mrb_state *mrb)
{
  (void)mrb;
  return (mrb_int)getpid();
}

mrb_int
mrb_hal_process_ppid(mrb_state *mrb)
{
  (void)mrb;
  return (mrb_int)getppid();
}

mrb_int
mrb_hal_process_uid(mrb_state *mrb)
{
  return (mrb_int)getuid();
}

mrb_int
mrb_hal_process_euid(mrb_state *mrb)
{
  return (mrb_int)geteuid();
}

mrb_int
mrb_hal_process_gid(mrb_state *mrb)
{
  return (mrb_int)getgid();
}

mrb_int
mrb_hal_process_egid(mrb_state *mrb)
{
  return (mrb_int)getegid();
}

/* iOS lets no process run another; fork(2) is refused there as on Windows,
   which Process.fork reports as NotImplementedError. */
mrb_int
mrb_hal_process_fork(mrb_state *mrb)
{
#if defined(TARGET_OS_IPHONE) && TARGET_OS_IPHONE
  (void)mrb;
  errno = ENOSYS;
  return -1;
#else
  pid_t pid;
  pid = fork();
  return pid < 0 ? -1 : (mrb_int)pid;
#endif
}

int
mrb_hal_process_exec(mrb_state *mrb, const char *cmd, char *const argv[])
{
  (void)mrb;
#if defined(TARGET_OS_IPHONE) && TARGET_OS_IPHONE
  (void)cmd; (void)argv;
  errno = ENOSYS;
#else
  if (argv == NULL) {
    execl("/bin/sh", "sh", "-c", cmd, (char*)NULL);
  }
  else {
    execvp(cmd, argv);
  }
#endif
  return -1;
}

/*
 * Waiting
 */

#ifdef MRB_HAL_PROCESS_HAS_WAIT
int
mrb_hal_process_waitpid(mrb_state *mrb, mrb_int pid, unsigned int flags,
                        mrb_int *result_pid, mrb_int *raw_status)
{
  pid_t result;
  int status = 0;
  int options = 0;
  (void)mrb;

  if (!PID_FITS(pid)) {
    errno = ECHILD;
    return -1;
  }
  if (flags & MRB_PROCESS_WAIT_NOHANG) options |= WNOHANG;
  if (flags & MRB_PROCESS_WAIT_UNTRACED) options |= WUNTRACED;

  do {
    result = waitpid((pid_t)pid, &status, options);
  } while (result == -1 && errno == EINTR);

  if (result == -1) return -1;

  /* result is 0 when WNOHANG found nothing ready; status is untouched then */
  *result_pid = (mrb_int)result;
  *raw_status = (result == 0) ? 0 : (mrb_int)status;
  return 0;
}
#endif

/*
 * Signalling
 */

#ifdef MRB_HAL_PROCESS_HAS_SETPROCTITLE
/* The title is what ps shows as the command line, as CRuby's is.  The BSDs
   have setproctitle(3) for it.  Linux and macOS have no call: ps reads the
   argv strings out of the process there, so the title is written over
   them, as CRuby writes it.  It is cut to the room they take, and the
   strings main() was given are gone after the first call. */
#if defined(__linux__) || defined(__APPLE__)
/* The argv strings in memory: where they start and how many bytes they
   take, the NUL of the last one included.  FALSE where they are not found. */
static mrb_bool
argv_area(char **start, size_t *size)
{
#if defined(__linux__)
  /* The kernel reports the area in /proc/self/stat as arg_start and
     arg_end, fields 48 and 49.  Field 2 is the command name in parentheses
     and may hold spaces and parentheses itself, so the count starts at the
     last ")". */
  char buf[2048];
  int fd = open("/proc/self/stat", O_RDONLY);
  ssize_t n;
  char *p;
  unsigned long as, ae;

  if (fd < 0) return FALSE;
  n = read(fd, buf, sizeof(buf) - 1);
  close(fd);
  if (n <= 0) return FALSE;
  buf[n] = '\0';
  p = strrchr(buf, ')');
  if (p == NULL) return FALSE;
  for (int field = 2; field < 48; field++) {
    p = strchr(p + 1, ' ');
    if (p == NULL) return FALSE;
  }
  as = strtoul(p + 1, &p, 10);
  ae = strtoul(p, NULL, 10);
  if (as == 0 || ae <= as) return FALSE;
  *start = (char*)as;
  *size = (size_t)(ae - as);
  return TRUE;
#else /* __APPLE__ */
  /* The strings lie one after another.  The first call measures them and
     the area is kept: once a title is written over them they no longer say
     how long they were. */
  static char *area;
  static size_t area_size;

  if (area == NULL) {
    int argc = *_NSGetArgc();
    char **argv = *_NSGetArgv();
    char *end;

    if (argc <= 0 || argv == NULL || argv[0] == NULL) return FALSE;
    end = argv[0] + strlen(argv[0]) + 1;
    for (int i = 1; i < argc && argv[i] == end; i++) {
      end += strlen(end) + 1;
    }
    area_size = (size_t)(end - argv[0]);
    area = argv[0];
  }
  *start = area;
  *size = area_size;
  return TRUE;
#endif
}
#endif

int
mrb_hal_process_setproctitle(mrb_state *mrb, const char *title)
{
  (void)mrb;
#if defined(__FreeBSD__) || defined(__DragonFly__) || defined(__NetBSD__) || defined(__OpenBSD__)
  setproctitle("%s", title);
#else
  char *start;
  size_t size;

  /* a process whose argv strings cannot be found keeps its title, as one
     does under CRuby where the title cannot be set */
  if (argv_area(&start, &size)) {
    size_t len = strlen(title);

    if (len > size - 1) len = size - 1;
    memcpy(start, title, len);
    memset(start + len, 0, size - len);
  }
#endif
  return 0;
}
#endif

int
mrb_hal_process_kill(mrb_state *mrb, mrb_int pid, mrb_int signo)
{
  (void)mrb;

  /* Which numbers name a signal is kill(2)'s to say, and it answers EINVAL
     for the ones this host does not have, so the range asked for here is only
     the one an int can carry. */
  if (signo < 0 || signo > (mrb_int)INT_MAX) {
    errno = EINVAL;
    return -1;
  }
  if (!PID_FITS(pid)) {
    errno = ESRCH;
    return -1;
  }
  return kill((pid_t)pid, (int)signo);
}

/*
 * Status Decoding
 */

void
mrb_hal_process_status_decode(mrb_state *mrb, mrb_int pid, mrb_int raw_status,
                              mrb_process_status *status)
{
  int raw = (int)raw_status;
  (void)mrb;

  status->pid = pid;
  status->raw_status = raw_status;
  status->exitstatus = 0;
  status->termsig = 0;
  status->stopsig = 0;
  status->flags = 0;

  /* WIFSTOPPED comes first: a stopped status can also satisfy WIFSIGNALED on
     some platforms, and stopping is the more specific answer. */
  if (WIFSTOPPED(raw)) {
    status->flags |= MRB_PROCESS_STATUS_STOPPED;
    status->stopsig = (mrb_int)WSTOPSIG(raw);
  }
  else if (WIFEXITED(raw)) {
    status->flags |= MRB_PROCESS_STATUS_EXITED;
    status->exitstatus = (mrb_int)WEXITSTATUS(raw);
  }
  else if (WIFSIGNALED(raw)) {
    status->flags |= MRB_PROCESS_STATUS_SIGNALED;
    status->termsig = (mrb_int)WTERMSIG(raw);
#if MRB_PROCESS_HAVE_WCOREDUMP
    if (WCOREDUMP(raw)) {
      status->flags |= MRB_PROCESS_STATUS_COREDUMP;
    }
#endif
  }
}

/*
 * HAL Initialization/Finalization
 */

void
mrb_hal_process_init(mrb_state *mrb)
{
  (void)mrb;
}

void
mrb_hal_process_final(mrb_state *mrb)
{
  (void)mrb;
}
