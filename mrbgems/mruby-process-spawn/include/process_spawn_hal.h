/*
** process_spawn_hal.h - Process.spawn Hardware Abstraction Layer (HAL)
**
** See Copyright Notice in mruby.h
**
** A port under mruby-process-spawn/ports/<port_name>/ supplies what is
** declared here.  The common source under src/ turns the arguments of
** `Process.spawn` into a program, an argument vector, environment changes
** and redirections, and hands them over; the port starts the child.  No
** platform type or flag crosses: a file is opened by the
** MRB_PROCESS_SPAWN_* bits below and a process ID travels as `mrb_int`.
*/

#ifndef MRUBY_PROCESS_SPAWN_HAL_H
#define MRUBY_PROCESS_SPAWN_HAL_H

#include <mruby.h>

/* MRB_HAL_PROCESS_HAS_SPAWN, when the port can start a child */
#include "process_spawn_hal_features.h"

MRB_BEGIN_DECL

/* How a redirected descriptor is opened */
#define MRB_PROCESS_SPAWN_READ   (1 << 0)
#define MRB_PROCESS_SPAWN_WRITE  (1 << 1)
#define MRB_PROCESS_SPAWN_CREAT  (1 << 2)
#define MRB_PROCESS_SPAWN_TRUNC  (1 << 3)
#define MRB_PROCESS_SPAWN_APPEND (1 << 4)

typedef enum mrb_process_spawn_action {
  MRB_PROCESS_SPAWN_DUP,        /* fd becomes a copy of src_fd */
  MRB_PROCESS_SPAWN_OPEN,       /* fd is path, opened by flags and perm */
  MRB_PROCESS_SPAWN_CLOSE       /* fd is closed */
} mrb_process_spawn_action;

/* One descriptor of the child.  The redirections are carried out in the
   order given, so a DUP reads src_fd as the ones before it left it. */
typedef struct mrb_process_spawn_redirect {
  int fd;
  mrb_process_spawn_action action;
  int src_fd;                   /* DUP */
  const char *path;             /* OPEN */
  unsigned int flags;           /* OPEN: MRB_PROCESS_SPAWN_* bits */
  int perm;                     /* OPEN: permission of a created file */
} mrb_process_spawn_redirect;

#ifdef MRB_HAL_PROCESS_HAS_SPAWN
/*
 * Start a child process and do not wait for it.
 *
 * With argv NULL, `prog` is a command line for the shell; otherwise `prog`
 * is the program, found through PATH, and argv the NULL-terminated
 * argument vector it gets.  The child has this process's environment, or an
 * empty one with `unsetenv_others`, with each of the `nenv` names set to its
 * value, or removed where the value is NULL.  The child's descriptors are
 * this process's, apart from the redirections.
 *
 * @param pid  out: the child, for Process.waitpid
 * @return 0 on success, -1 on error (sets errno, ENOENT for a program that
 *         is not there where the platform can tell)
 */
int mrb_hal_process_spawn(mrb_state *mrb, const char *prog, char *const argv[],
                          const char *const env_names[], const char *const env_values[],
                          int nenv, mrb_bool unsetenv_others,
                          const mrb_process_spawn_redirect *redirects, int nredirects,
                          mrb_int *pid);

/*
 * The raw wait status, as mrb_hal_process_status_decode() reads one, of a
 * child that exited with status 127: what `$?` says, as in CRuby, after a
 * command that could not be run.
 */
mrb_int mrb_hal_process_spawn_failed_status(mrb_state *mrb);
#endif

MRB_END_DECL

#endif /* MRUBY_PROCESS_SPAWN_HAL_H */
