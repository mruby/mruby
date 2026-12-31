/*
** spawn.c - Process.spawn
**
** See Copyright Notice in mruby.h
**
** The arguments of `Process.spawn` are sorted out in mrblib/spawn.rb; what
** reaches `Process.__spawn` here is a program, an argument vector,
** environment changes and redirections, each in one shape, and this file
** hands them to the port.
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/error.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/presym.h>
#include "process_internal.h"
#include "process_spawn_hal.h"
/* IO.popen is left as mruby-io has it where the port starts no child */
#if defined(MRB_PROCESS_SPAWN_POPEN) && !defined(MRB_HAL_PROCESS_HAS_SPAWN)
#undef MRB_PROCESS_SPAWN_POPEN
#endif
#ifdef MRB_PROCESS_SPAWN_POPEN
#include <mruby/data.h>
#include <mruby/io.h>
#endif

#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <string.h>

#ifdef MRB_HAL_PROCESS_HAS_SPAWN

static const char*
str_arg(mrb_state *mrb, mrb_value v)
{
  return mrb_string_value_cstr(mrb, &v);
}

static int
int_arg(mrb_state *mrb, mrb_value v)
{
  mrb_int i = mrb_as_int(mrb, v);
  if (i < 0 || i > INT_MAX) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "bad file descriptor: %i", i);
  }
  return (int)i;
}

/* the MRB_PROCESS_SPAWN_* bits of an open mode: "r", "w", "a", each with
   an optional "+" */
static unsigned int
mode_flags(mrb_state *mrb, mrb_value mode)
{
  const char *m = str_arg(mrb, mode);
  unsigned int flags;

  switch (m[0]) {
  case 'r': flags = MRB_PROCESS_SPAWN_READ; break;
  case 'w': flags = MRB_PROCESS_SPAWN_WRITE | MRB_PROCESS_SPAWN_CREAT | MRB_PROCESS_SPAWN_TRUNC; break;
  case 'a': flags = MRB_PROCESS_SPAWN_WRITE | MRB_PROCESS_SPAWN_CREAT | MRB_PROCESS_SPAWN_APPEND; break;
  default: goto invalid;
  }
  for (m++; *m; m++) {
    switch (*m) {
    case '+': flags |= MRB_PROCESS_SPAWN_READ | MRB_PROCESS_SPAWN_WRITE; break;
    case 'b': case 't': break;
    default: goto invalid;
    }
  }
  return flags;

 invalid:
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid access mode %v", mode);
  return 0;                     /* not reached */
}

/*
 * call-seq:
 *   Process.__spawn(env, unsetenv_others, prog, argv, redirects, exception) -> pid or nil
 *
 * env is nil or an Array of [name, value or nil], and the child gets no
 * other variables with unsetenv_others; argv nil runs prog as a
 * command line for the shell.  Each redirection is [fd, :dup, src_fd],
 * [fd, :open, path, mode, perm] or [fd, :close], carried out in order.
 * A child that could not be started raises SystemCallError, or, with
 * exception false, answers nil.
 */
static mrb_value
process_spawn(mrb_state *mrb, mrb_value self)
{
  mrb_value env, prog, argv, redirects;
  mrb_bool unsetenv_others, exception;
  const char **env_names = NULL, **env_values = NULL;
  char **c_argv = NULL;
  mrb_process_spawn_redirect *c_redirects = NULL;
  mrb_int nenv = 0, nredirects;
  mrb_int pid;

  mrb_get_args(mrb, "A!bSA!Ab", &env, &unsetenv_others, &prog, &argv, &redirects, &exception);

  /* everything is converted before the child is started, so a bad argument
     raises here; mrb_temp_alloc's memory is the GC's to free, raise or not */
  if (!mrb_nil_p(env)) {
    nenv = RARRAY_LEN(env);
    env_names = (const char**)mrb_temp_alloc(mrb, sizeof(char*) * (nenv + 1));
    env_values = (const char**)mrb_temp_alloc(mrb, sizeof(char*) * (nenv + 1));
    for (mrb_int i = 0; i < nenv; i++) {
      mrb_value pair = RARRAY_PTR(env)[i];
      mrb_ensure_array_type(mrb, pair);
      if (RARRAY_LEN(pair) != 2) mrb_raise(mrb, E_ARGUMENT_ERROR, "environment pair expected");
      env_names[i] = str_arg(mrb, RARRAY_PTR(pair)[0]);
      env_values[i] = mrb_nil_p(RARRAY_PTR(pair)[1]) ? NULL : str_arg(mrb, RARRAY_PTR(pair)[1]);
    }
  }
  if (!mrb_nil_p(argv)) {
    mrb_int argc = RARRAY_LEN(argv);
    c_argv = (char**)mrb_temp_alloc(mrb, sizeof(char*) * (argc + 1));
    for (mrb_int i = 0; i < argc; i++) {
      c_argv[i] = (char*)str_arg(mrb, RARRAY_PTR(argv)[i]);
    }
    c_argv[argc] = NULL;
  }
  nredirects = RARRAY_LEN(redirects);
  if (nredirects > INT_MAX) mrb_raise(mrb, E_ARGUMENT_ERROR, "too many redirections");
  c_redirects = (mrb_process_spawn_redirect*)mrb_temp_alloc(mrb, sizeof(mrb_process_spawn_redirect) * (nredirects + 1));
  for (mrb_int i = 0; i < nredirects; i++) {
    mrb_value r = RARRAY_PTR(redirects)[i];
    mrb_process_spawn_redirect *c = &c_redirects[i];

    mrb_ensure_array_type(mrb, r);
    memset(c, 0, sizeof(*c));
    if (RARRAY_LEN(r) < 2) goto bad_redirect;
    c->fd = int_arg(mrb, RARRAY_PTR(r)[0]);
    mrb_value action = RARRAY_PTR(r)[1];
    if (mrb_obj_eq(mrb, action, mrb_symbol_value(MRB_SYM(dup))) && RARRAY_LEN(r) == 3) {
      c->action = MRB_PROCESS_SPAWN_DUP;
      c->src_fd = int_arg(mrb, RARRAY_PTR(r)[2]);
    }
    else if (mrb_obj_eq(mrb, action, mrb_symbol_value(MRB_SYM(open))) && RARRAY_LEN(r) == 5) {
      c->action = MRB_PROCESS_SPAWN_OPEN;
      c->path = str_arg(mrb, RARRAY_PTR(r)[2]);
      c->flags = mode_flags(mrb, RARRAY_PTR(r)[3]);
      c->perm = (int)mrb_as_int(mrb, RARRAY_PTR(r)[4]);
    }
    else if (mrb_obj_eq(mrb, action, mrb_symbol_value(MRB_SYM(close))) && RARRAY_LEN(r) == 2) {
      c->action = MRB_PROCESS_SPAWN_CLOSE;
    }
    else {
      goto bad_redirect;
    }
  }

  /* what stdio holds would otherwise come out after what the child writes */
  fflush(NULL);
  if (mrb_hal_process_spawn(mrb, RSTRING_CSTR(mrb, prog), c_argv,
                            env_names, env_values, (int)nenv, unsetenv_others,
                            c_redirects, (int)nredirects, &pid) == -1) {
    int err = errno;
    /* as in CRuby, $? says the command could not be run: it exited with
       127, though no child was there to have a pid */
    mrb_gv_set(mrb, mrb_intern_lit(mrb, "$?"),
               mrb_process_status_new(mrb, 0, mrb_hal_process_spawn_failed_status(mrb)));
    if (!exception) return mrb_nil_value();
    errno = err;
    mrb_sys_fail(mrb, RSTRING_CSTR(mrb, prog));
  }
  return mrb_int_value(mrb, pid);

 bad_redirect:
  mrb_raise(mrb, E_ARGUMENT_ERROR, "wrong exec redirect action");
  return mrb_nil_value();       /* not reached */
}
#else
/* A port that cannot start a child: `respond_to?(:spawn)` answers false
   and a call raises NotImplementedError. */
# define process_spawn mrb_notimplement_m
#endif

#ifdef MRB_PROCESS_SPAWN_POPEN
/*
 * call-seq:
 *   Process.__popen_io(io, pid, fd) -> io
 *
 * Makes io, opened on the pipe of a child with autoclose: false, the
 * stream IO.popen returns: it owns its descriptor, writes to fd unless that
 * is -1, and waits for the child when it is closed.
 */
static mrb_value
process_popen_io(mrb_state *mrb, mrb_value self)
{
  mrb_value io;
  mrb_int pid, fd;

  mrb_get_args(mrb, "oii", &io, &pid, &fd);
  mrb_io_fileno(mrb, io);       /* raises unless io is an open IO */

  struct mrb_io *fptr = (struct mrb_io*)DATA_PTR(io);
  fptr->pid = (int)pid;
  fptr->fd2 = (int)fd;
  fptr->close_fd = 1;
  fptr->close_fd2 = 1;
  return io;
}
#endif

void
mrb_mruby_process_spawn_gem_init(mrb_state *mrb)
{
  struct RClass *process = mrb_define_module_id(mrb, MRB_SYM(Process));

  mrb_define_module_function_id(mrb, process, MRB_SYM(__spawn), process_spawn, MRB_ARGS_REQ(6));
#ifdef MRB_PROCESS_SPAWN_POPEN
  mrb_define_module_function_id(mrb, process, MRB_SYM(__popen_io), process_popen_io, MRB_ARGS_REQ(3));
#endif
}

void
mrb_mruby_process_spawn_gem_final(mrb_state *mrb)
{
}
