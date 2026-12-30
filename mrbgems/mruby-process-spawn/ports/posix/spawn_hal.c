/*
** spawn_hal.c - POSIX HAL implementation for mruby-process-spawn
**
** See Copyright Notice in mruby.h
**
** posix_spawn(3) rather than fork(2) and exec: it does not copy a large
** heap and it is safe in a process with threads.  The program is found
** through PATH here, before the child starts, so that one that is not
** there is an error of the call rather than an exit status of 127.
** Supported platforms: Linux, macOS, BSD, Unix
*/

#include <mruby.h>
#include "process_spawn_hal.h"

#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#if defined(__APPLE__)
# include <crt_externs.h>
# define spawn_environ (*_NSGetEnviron())
#else
extern char **environ;
# define spawn_environ environ
#endif

static int
open_flags(unsigned int flags)
{
  int oflag;

  if ((flags & MRB_PROCESS_SPAWN_READ) && (flags & MRB_PROCESS_SPAWN_WRITE)) oflag = O_RDWR;
  else if (flags & MRB_PROCESS_SPAWN_WRITE) oflag = O_WRONLY;
  else oflag = O_RDONLY;
  if (flags & MRB_PROCESS_SPAWN_CREAT) oflag |= O_CREAT;
  if (flags & MRB_PROCESS_SPAWN_TRUNC) oflag |= O_TRUNC;
  if (flags & MRB_PROCESS_SPAWN_APPEND) oflag |= O_APPEND;
  return oflag;
}

/* whether the environment entry `entry` ("NAME=value") is for one of the
   names */
static int
env_named(const char *entry, const char *const names[], int nenv)
{
  for (int i = 0; i < nenv; i++) {
    size_t len = strlen(names[i]);
    if (strncmp(entry, names[i], len) == 0 && entry[len] == '=') return 1;
  }
  return 0;
}

/* this process's environment, or none of it with unsetenv_others, with the
   changes, in one block of memory to free; NULL with errno set when there
   is no memory */
static char **
child_environ(const char *const names[], const char *const values[], int nenv,
              mrb_bool unsetenv_others)
{
  char **env = unsetenv_others ? NULL : spawn_environ;
  size_t n = 0, size;
  char **envp, *p;

  /* clearenv(3) leaves no environment at all */
  while (env && env[n]) n++;
  size = (n + (size_t)nenv + 1) * sizeof(char*);
  for (int i = 0; i < nenv; i++) {
    if (values[i]) size += strlen(names[i]) + 1 + strlen(values[i]) + 1;
  }
  envp = (char**)malloc(size);
  if (envp == NULL) return NULL;
  p = (char*)(envp + n + nenv + 1);

  size_t j = 0;
  for (size_t i = 0; i < n; i++) {
    if (!env_named(env[i], names, nenv)) envp[j++] = env[i];
  }
  for (int i = 0; i < nenv; i++) {
    if (values[i] == NULL) continue;
    size_t nlen = strlen(names[i]), vlen = strlen(values[i]);
    envp[j++] = p;
    memcpy(p, names[i], nlen);
    p[nlen] = '=';
    memcpy(p + nlen + 1, values[i], vlen + 1);
    p += nlen + 1 + vlen + 1;
  }
  envp[j] = NULL;
  return envp;
}

/* whether path names a regular file this process may execute; errno set
   otherwise */
static int
executable(const char *path)
{
  struct stat st;

  if (stat(path, &st) == -1) return 0;
  if (!S_ISREG(st.st_mode)) {
    errno = EACCES;
    return 0;
  }
  return access(path, X_OK) == 0;
}

/* The file a program name stands for, found through PATH as execvp(3)
   finds it, in memory to free; NULL with errno set when there is none.
   CRuby looks the program up before it starts the child too: a child that
   cannot exec has only its exit status to tell with, 127, and not every
   posix_spawn(3) passes the error back (glibc's under qemu-user does not). */
static char *
find_program(const char *prog)
{
  size_t plen = strlen(prog);
  const char *path, *p;
  int err = ENOENT;

  if (plen == 0) {
    errno = ENOENT;
    return NULL;
  }
  if (strchr(prog, '/')) {
    if (!executable(prog)) return NULL;
    return strdup(prog);
  }
  path = getenv("PATH");
  if (path == NULL) path = "/bin:/usr/bin";
  for (p = path; ; p++) {
    const char *end = strchr(p, ':');
    size_t dlen = end ? (size_t)(end - p) : strlen(p);
    /* an empty entry is the current directory */
    const char *dir = dlen ? p : ".";
    size_t n = dlen ? dlen : 1;
    char *file = (char*)malloc(n + 1 + plen + 1);

    if (file == NULL) return NULL;
    memcpy(file, dir, n);
    file[n] = '/';
    memcpy(file + n + 1, prog, plen + 1);
    if (executable(file)) return file;
    /* a file there that cannot be run is reported if nothing is found */
    if (errno == EACCES) err = EACCES;
    free(file);
    if (end == NULL) break;
    p = end;
  }
  errno = err;
  return NULL;
}

int
mrb_hal_process_spawn(mrb_state *mrb, const char *prog, char *const argv[],
                      const char *const env_names[], const char *const env_values[],
                      int nenv, mrb_bool unsetenv_others,
                      const mrb_process_spawn_redirect *redirects, int nredirects,
                      mrb_int *pid)
{
  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attr;
  sigset_t mask;
  static char *no_environ[] = { NULL };
  char **envp = spawn_environ ? spawn_environ : no_environ;
  pid_t child;
  int err = 0;
  (void)mrb;

  if (nenv > 0 || unsetenv_others) {
    envp = child_environ(env_names, env_values, nenv, unsetenv_others);
    if (envp == NULL) return -1;
  }
  if ((err = posix_spawn_file_actions_init(&actions)) != 0) goto free_env;
  if ((err = posix_spawnattr_init(&attr)) != 0) goto free_actions;

  for (int i = 0; i < nredirects && err == 0; i++) {
    const mrb_process_spawn_redirect *r = &redirects[i];
    switch (r->action) {
    case MRB_PROCESS_SPAWN_DUP:
      err = posix_spawn_file_actions_adddup2(&actions, r->src_fd, r->fd);
      break;
    case MRB_PROCESS_SPAWN_OPEN:
      err = posix_spawn_file_actions_addopen(&actions, r->fd, r->path,
                                             open_flags(r->flags), (mode_t)r->perm);
      break;
    case MRB_PROCESS_SPAWN_CLOSE:
      err = posix_spawn_file_actions_addclose(&actions, r->fd);
      break;
    }
  }
  /* the child starts with no signal blocked, whatever this process blocks
     at the moment */
  if (err == 0) {
    sigemptyset(&mask);
    err = posix_spawnattr_setsigmask(&attr, &mask);
  }
  if (err == 0) err = posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSIGMASK);

  if (err == 0) {
    if (argv == NULL) {
      char *const sh_argv[] = { (char*)"sh", (char*)"-c", (char*)prog, NULL };
      err = posix_spawn(&child, "/bin/sh", &actions, &attr, sh_argv, envp);
    }
    else {
      char *file = find_program(prog);
      if (file == NULL) {
        err = errno;
      }
      else {
        err = posix_spawn(&child, file, &actions, &attr, argv, envp);
        free(file);
      }
    }
  }

  posix_spawnattr_destroy(&attr);
 free_actions:
  posix_spawn_file_actions_destroy(&actions);
 free_env:
  if (nenv > 0 || unsetenv_others) free(envp);
  if (err != 0) {
    errno = err;
    return -1;
  }
  *pid = (mrb_int)child;
  return 0;
}

mrb_int
mrb_hal_process_spawn_failed_status(mrb_state *mrb)
{
  (void)mrb;
#ifdef W_EXITCODE
  return (mrb_int)W_EXITCODE(127, 0);
#else
  return (mrb_int)(127 << 8);
#endif
}
