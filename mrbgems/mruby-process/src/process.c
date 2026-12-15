/*
** process.c - Process module
**
** See Copyright Notice in mruby.h
**
** The common half of mruby-process: what Ruby promises about a process,
** expressed over the platform-neutral primitives in process_hal.h.
** Argument shapes, return conventions, `$?` and `$$` live here; what a pid
** or a signal or a wait status *is* stays behind the HAL.  The clocks are
** clock.c's and Process::Status is status.c's; this file defines the module
** and calls each in turn.
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/error.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#ifdef MRB_USE_BIGINT
#include <mruby/internal.h>
#endif
#include "process_hal.h"
#include "process_internal.h"
#include "signal_hal.h"

#include <errno.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/*
 * Refuse a value that would not survive the narrowing a port has to do with
 * it.
 *
 * What is wrong with such a value is its size, and size is not something a
 * port can report: the HAL answers with an `errno`, which has no spelling for
 * "that was never a pid" and would have to borrow one that also means
 * something else.  So the value is refused here, where `RangeError` can be
 * said, and a port keeps `errno` for what the platform actually answered.
 * mruby-socket checks the `int` fields of a getaddrinfo hint the same way.
 */
mrb_int
mrb_process_int_arg(mrb_state *mrb, mrb_int v, const char *what)
{
#if MRB_INT_MAX > INT_MAX
  if (v < (mrb_int)INT_MIN || v > (mrb_int)INT_MAX) {
    mrb_raisef(mrb, E_RANGE_ERROR, "%s out of range: %i", what, v);
  }
#else
  (void)mrb;
  (void)what;
#endif
  return v;
}

/*
 * Read a signal argument into a number.
 *
 * Ruby lets a signal be an Integer, or a name as a String or Symbol, with or
 * without the "SIG" prefix.  Deciding that much is this gem's work; which
 * number a name stands for is mruby-signal's, through the signal HAL.
 */
static mrb_int
signal_to_number(mrb_state *mrb, mrb_value sig)
{
  const char *name;
  mrb_int len, signo;
  char bare[32];

  if (mrb_integer_p(sig)) {
    signo = mrb_integer(sig);
    if (signo < 0) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "signalling a process group is not supported");
    }
    return mrb_process_int_arg(mrb, signo, "signal number");
  }

  if (mrb_symbol_p(sig)) {
    name = mrb_sym_name_len(mrb, mrb_symbol(sig), &len);
  }
  else if (mrb_string_p(sig)) {
    name = RSTRING_PTR(sig);
    len = RSTRING_LEN(sig);
  }
  else {
    /* Anything else is refused by its class, as Ruby reports it.  A bigint
       lands here too: it is an Integer that no signal number can be, and
       `mrb_integer_p` is false for one, which is also how CRuby comes to
       report a value like 2**70 by class rather than by size. */
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "bad signal type %C", mrb_obj_class(mrb, sig));
  }
  if (name == NULL) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "bad signal name");
  }

  /* The HAL is asked in C strings, so a name holding a NUL would be read as
     the part before it and would signal something that was never asked for.
     Checked before the name is taken apart, as CRuby checks it. */
  if (memchr(name, '\0', (size_t)len) != NULL) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "signal name with null byte");
  }

  /* A leading "-" asks for the process group, which this gem does not do
     yet; say so rather than quietly signalling the process instead. */
  if (len > 0 && name[0] == '-') {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "signalling a process group is not supported");
  }
  /* A name that is exactly "SIG" loses the prefix like any other, leaving
     nothing to look up.  Nothing is not an error of its own: Ruby reports the
     empty name the way it reports the empty string, as the message below
     writing "SIG" and then nothing, so it goes on to the lookup and fails
     there. */
  if (len >= 3 && memcmp(name, "SIG", 3) == 0) {
    name += 3;
    len -= 3;
  }
  if ((size_t)len >= sizeof(bare)) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unsupported signal 'SIG%l'", name, (size_t)len);
  }
  /* The HAL takes a C string, and `name` is a slice of a longer one. */
  memcpy(bare, name, (size_t)len);
  bare[len] = '\0';

  if (mrb_hal_signal_number(mrb, bare, &signo) != 0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unsupported signal 'SIG%s'", bare);
  }
  return signo;
}

/*
 * call-seq:
 *   Process.pid -> integer
 *
 * The process ID of the running process.  Also available as <code>$$</code>.
 */
static mrb_value
process_pid(mrb_state *mrb, mrb_value self)
{
  mrb_int pid = mrb_hal_process_pid(mrb);

  if (pid < 0) mrb_sys_fail(mrb, "getpid");
  return mrb_int_value(mrb, pid);
}

/*
 * call-seq:
 *   Process.ppid -> integer
 *
 * The process ID of the parent of the running process.
 */
static mrb_value
process_ppid(mrb_state *mrb, mrb_value self)
{
  mrb_int ppid = mrb_hal_process_ppid(mrb);

  if (ppid < 0) mrb_sys_fail(mrb, "getppid");
  return mrb_int_value(mrb, ppid);
}

/*
 * call-seq:
 *   Process.uid -> integer
 *
 * The (real) user ID belonging to the current process.
 */
static mrb_value
process_uid(mrb_state *mrb, mrb_value self)
{
  mrb_int uid = mrb_hal_process_uid(mrb);
  if (uid < 0) mrb_sys_fail(mrb, "getuid");
  return mrb_int_value(mrb, uid);
}

/*
 * call-seq:
 *   Process.euid -> integer
 *
 * The (effective) user ID belonging to the current process.
 */
static mrb_value
process_euid(mrb_state *mrb, mrb_value self)
{
  mrb_int euid = mrb_hal_process_euid(mrb);
  if (euid < 0) mrb_sys_fail(mrb, "geteuid");
  return mrb_int_value(mrb, euid);
}

/*
 * call-seq:
 *   Process.__fork -> integer
 *
 * The fork(2) system call creates a new process that
 * inherits from its parent.
 *
 * See mruby-process/mrblib/kernel.rb for where and how
 * this method is called.
*/
static mrb_value
process_fork(mrb_state *mrb, mrb_value self)
{
  mrb_int pid;
  /* the child inherits the stdio buffers; flush them so that output still
     pending is not written by both processes */
  fflush(NULL);
  pid = mrb_hal_process_fork(mrb);
  if (pid == -1) {
    if (errno == ENOSYS) {
      mrb_raise(mrb, E_NOTIMP_ERROR, "fork(2) is not implemented on this platform");
    } else {
      mrb_sys_fail(mrb, "fork");
    }
  }
  if (pid == 0) {
    mrb_int childpid;
    childpid = mrb_hal_process_pid(mrb);
    mrb_gv_set(mrb, mrb_intern_lit(mrb, "$$"), mrb_int_value(mrb, childpid));
  }
  return mrb_int_value(mrb, pid);
}

/*
 * call-seq:
 *   Process.exec(command)              -> never returns
 *   Process.exec(cmd, arg1, ...)       -> never returns
 *
 * Replaces the current process by running the given command.  A single
 * _command_ is a command line run by the shell; with arguments, _cmd_ is
 * the program, found through PATH, and is run without a shell.  Raises
 * SystemCallError when the command cannot be run, and NotImplementedError
 * where a process cannot run another program.
 */
static mrb_value
process_exec(mrb_state *mrb, mrb_value self)
{
  const mrb_value *args;
  mrb_int argc;
  char **argv = NULL;

  mrb_get_args(mrb, "*", &args, &argc);
  if (argc == 0) {
    mrb_argnum_error(mrb, 0, 1, -1);
  }
  /* raise for a bad argument before anything is allocated; once done, each
     argument holds a NUL-terminated buffer and reading it allocates nothing */
  for (mrb_int i = 0; i < argc; i++) {
    mrb_value v = args[i];
    mrb_string_value_cstr(mrb, &v);
  }
  mrb_value v = args[0];
  const char *cmd = mrb_string_value_cstr(mrb, &v);
  if (argc > 1) {
    if ((size_t)argc >= SIZE_MAX / sizeof(char*)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "too many arguments");
    }
    argv = (char**)mrb_malloc(mrb, (size_t)(argc + 1) * sizeof(char*));
    for (mrb_int i = 0; i < argc; i++) {
      v = args[i];
      argv[i] = (char*)mrb_string_value_cstr(mrb, &v);
    }
    argv[argc] = NULL;
  }

  /* output still pending would be lost with the process image */
  fflush(NULL);
  mrb_hal_process_exec(mrb, cmd, argv);
  int err = errno;
  mrb_free(mrb, argv);
  errno = err;
  if (err == ENOSYS) {
    mrb_raise(mrb, E_NOTIMP_ERROR, "exec is not implemented on this platform");
  }
  mrb_sys_fail(mrb, cmd);
  return mrb_nil_value();       /* not reached */
}

/*
 * call-seq:
 *   Process.__exit_child(exc) -> never returns
 *
 * Ends the child Process.fork ran a block in, through exit(3) so that its
 * stdio buffers are flushed.  _exc_ is nil when the block finished, and
 * the exception that ended it otherwise: a SystemExit gives its status,
 * anything else is reported and gives failure.  SystemExit is recognized
 * by its flag, so this gem does not need mruby-exit.
 */
static mrb_value
process_exit_child(mrb_state *mrb, mrb_value self)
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
  /* not reached */
  return mrb_nil_value();
}

/*
 * call-seq:
 *   Process.gid -> integer
 *
 * The (real) group ID belonging to the current process.
 */
static mrb_value
process_gid(mrb_state *mrb, mrb_value self)
{
  mrb_int gid = mrb_hal_process_gid(mrb);
  if (gid < 0) mrb_sys_fail(mrb, "getgid");
  return mrb_int_value(mrb, gid);
}

/*
 * call-seq:
 *   Process.egid -> integer
 *
 * The (effective) group ID belonging to the current process.
 */
static mrb_value
process_egid(mrb_state *mrb, mrb_value self)
{
  mrb_int egid = mrb_hal_process_egid(mrb);
  if (egid < 0) mrb_sys_fail(mrb, "getegid");
  return mrb_int_value(mrb, egid);
}

/*
 * call-seq:
 *   Process.kill(signal, pid, ...) -> integer
 *
 * Sends +signal+ to each process, and returns how many it was sent to.
 * At least one process must be named.  +signal+ is a number, or a name as a
 * String or Symbol with or without the "SIG" prefix.  Signal 0 sends nothing
 * and only checks that the process is there to be signalled; it is spelled
 * as the number, since "EXIT" names it only where a handler is being set.
 *
 *   Process.kill(:TERM, pid)
 *   Process.kill("SIGTERM", pid)
 *   Process.kill(0, pid)          # => 1 if pid exists, Errno::ESRCH if not
 *
 * Which processes a +pid+ names is what its sign says, and what a sign says
 * is the platform's to answer.  A positive number names the process with that
 * ID everywhere; where the platform reads the rest as POSIX does, 0 names
 * every process in the caller's process group, -1 every process the caller
 * has permission to signal, and a number below -1 every process in the
 * process group whose ID is -pid.  Windows has no such selectors and answers
 * Errno::ESRCH for every one of them.
 *
 * Naming a process group through the signal instead, which is a negative
 * signal number or a name written with a leading "-" and asks for the group
 * of each +pid+ given, is not supported yet and raises ArgumentError.  A
 * signal of any other class, a big integer included, raises ArgumentError
 * naming that class.  A signal number or a pid too large for the platform
 * to carry raises RangeError.
 */
static mrb_value
process_kill(mrb_state *mrb, mrb_value self)
{
  mrb_value sig, *pids;
  mrb_int argc, i, signo;

  mrb_get_args(mrb, "o*", &sig, &pids, &argc);
  /* The rest is what names the processes, so an empty one leaves nothing to
     signal.  Counting the signal back in makes the message read as the call
     was written. */
  if (argc == 0) {
    mrb_argnum_error(mrb, 1, 2, -1);
  }
  signo = signal_to_number(mrb, sig);

  for (i = 0; i < argc; i++) {
    mrb_int pid = mrb_process_int_arg(mrb, mrb_as_int(mrb, pids[i]), "pid");
    if (mrb_hal_process_kill(mrb, pid, signo) != 0) {
      /* What a SystemCallError message carries after the error itself is the
         object the call was working on, the way `File.open` names the path it
         could not open.  Signalling a process works on no such object, and
         CRuby names nothing here.  Passing the name of the call instead would
         put a word in the message that CRuby never prints. */
      mrb_sys_fail(mrb, NULL);
    }
  }
  return mrb_int_value(mrb, argc);
}

#ifdef MRB_HAL_PROCESS_HAS_WAIT
/* `$?` and `$$` are not word names, so MRB_GVSYM() cannot spell them and
   they are interned where they are used. */
static void
set_last_status(mrb_state *mrb, mrb_value status)
{
  mrb_gv_set(mrb, mrb_intern_lit(mrb, "$?"), status);
}

/* The wait itself.  Two module functions differ only in whether the status
   is handed back beside the pid, so the wait is done here and both of them
   publish it through `$?`. */
static mrb_value
wait_for_child(mrb_state *mrb, mrb_value *statusp)
{
  mrb_int pid = MRB_PROCESS_WAIT_ANY;
  mrb_int flags = 0;
  mrb_int result_pid = 0, raw_status = 0;

  mrb_get_args(mrb, "|ii", &pid, &flags);
  pid = mrb_process_int_arg(mrb, pid, "pid");

  /* A port is told what a wait means in mruby's own bits and answers only for
     the ones it was given, so a bit that stands for nothing has to be refused
     before it reaches one.  Checked here rather than in each port, so that
     every port refuses the same values. */
  if (flags < 0 || (flags & ~(mrb_int)MRB_PROCESS_WAIT_FLAGS) != 0) {
    errno = EINVAL;
    mrb_sys_fail(mrb, NULL);
  }

  /* A wait names no object either, so both failures report the error alone. */
  if (mrb_hal_process_waitpid(mrb, pid, (unsigned int)flags, &result_pid, &raw_status) != 0) {
    mrb_sys_fail(mrb, NULL);
  }
  if (result_pid == 0) {
    /* MRB_PROCESS_WAIT_NOHANG and nothing had finished */
    *statusp = mrb_nil_value();
    set_last_status(mrb, mrb_nil_value());
    return mrb_nil_value();
  }
  *statusp = mrb_process_status_new(mrb, result_pid, raw_status);
  set_last_status(mrb, *statusp);
  return mrb_int_value(mrb, result_pid);
}

/*
 * call-seq:
 *   Process.waitpid(pid = -1, flags = 0) -> integer or nil
 *   Process.wait(pid = -1, flags = 0)    -> integer or nil
 *
 * Waits for a child process to finish and returns its process ID, setting
 * <code>$?</code> to the Process::Status it finished with.  Which children
 * are waited for is what +pid+ chooses: a positive number names one child,
 * 0 any child in the caller's process group, -1 (the default) any child at
 * all, and a number below -1 any child in the process group whose ID is
 * -pid.
 *
 * With Process::WNOHANG among +flags+, returns nil and sets <code>$?</code>
 * to nil when no child is ready.  With Process::WUNTRACED, a stopped child
 * is reported too, where the platform has such a thing.
 *
 * Raises Errno::ECHILD when there is no child to wait for, Errno::EINVAL
 * when +flags+ holds a bit that is not one of the two, and RangeError when
 * +pid+ is too large for the platform to carry.
 */
static mrb_value
process_waitpid(mrb_state *mrb, mrb_value self)
{
  mrb_value status;

  return wait_for_child(mrb, &status);
}

/*
 * call-seq:
 *   Process.waitpid2(pid = -1, flags = 0) -> [pid, status] or nil
 *   Process.wait2(pid = -1, flags = 0)    -> [pid, status] or nil
 *
 * Waits as Process.waitpid does and returns the process ID and the
 * Process::Status together, rather than leaving the status to be read from
 * <code>$?</code>, which is set either way.  With Process::WNOHANG among
 * +flags+ and no child ready, returns nil.
 *
 *   pid, status = Process.wait2
 *   status.exitstatus   #=> 0
 */
static mrb_value
process_waitpid2(mrb_state *mrb, mrb_value self)
{
  mrb_value status, pid = wait_for_child(mrb, &status);

  if (mrb_nil_p(pid)) return mrb_nil_value();
  return mrb_assoc_new(mrb, pid, status);
}
#else
/* A port that declares no wait has no children to wait for.  The four
   spellings are defined as `mrb_notimplement_m`, the mark of a body this
   build does not supply: `respond_to?` answers false for them and a call
   raises NotImplementedError, as mruby-dir and mruby-io mark theirs. */
# define process_waitpid  mrb_notimplement_m
# define process_waitpid2 mrb_notimplement_m
#endif

#ifdef MRB_HAL_PROCESS_HAS_SETPROCTITLE
/*
 * call-seq:
 *   Process.setproctitle(string) -> string
 *
 * Gives the process the title the system shows for it, as far as the
 * platform lets a program do that from inside: the whole title on the BSDs,
 * the thread name on Linux and macOS (see the README).  Returns +string+.
 * <code>$0</code> is not changed, as in CRuby.
 *
 *   Process.setproctitle("worker 3 - idle")
 */
static mrb_value
process_setproctitle(mrb_state *mrb, mrb_value self)
{
  mrb_value title;

  mrb_get_args(mrb, "S", &title);
  if (mrb_hal_process_setproctitle(mrb, RSTRING_CSTR(mrb, title)) != 0) {
    mrb_sys_fail(mrb, "setproctitle");
  }
  return title;
}
#else
# define process_setproctitle mrb_notimplement_m
#endif

void
mrb_mruby_process_gem_init(mrb_state *mrb)
{
  struct RClass *process;
  mrb_int pid;

  mrb_hal_process_init(mrb);

  process = mrb_define_module_id(mrb, MRB_SYM(Process));

  /* The wait flags are mruby's own bits, not the host's: a program that
     passes Process::WNOHANG means the same thing on every port. */
  mrb_define_const_id(mrb, process, MRB_SYM(WNOHANG),
                      mrb_fixnum_value(MRB_PROCESS_WAIT_NOHANG));
  mrb_define_const_id(mrb, process, MRB_SYM(WUNTRACED),
                      mrb_fixnum_value(MRB_PROCESS_WAIT_UNTRACED));
  mrb_define_module_function_id(mrb, process, MRB_SYM(pid),     process_pid,     MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(ppid),    process_ppid,    MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(uid),     process_uid,     MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(euid),    process_euid,    MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(__fork),  process_fork,    MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(exec),    process_exec,    MRB_ARGS_ANY());
  mrb_define_module_function_id(mrb, process, MRB_SYM(__exit_child), process_exit_child, MRB_ARGS_REQ(1));
  mrb_define_module_function_id(mrb, process, MRB_SYM(gid),     process_gid,     MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(egid),    process_egid,    MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, process, MRB_SYM(kill),    process_kill,    MRB_ARGS_REQ(2)|MRB_ARGS_REST());
  mrb_define_module_function_id(mrb, process, MRB_SYM(waitpid),  process_waitpid,  MRB_ARGS_OPT(2));
  mrb_define_module_function_id(mrb, process, MRB_SYM(wait),     process_waitpid,  MRB_ARGS_OPT(2));
  mrb_define_module_function_id(mrb, process, MRB_SYM(waitpid2), process_waitpid2, MRB_ARGS_OPT(2));
  mrb_define_module_function_id(mrb, process, MRB_SYM(wait2),    process_waitpid2, MRB_ARGS_OPT(2));
  mrb_define_module_function_id(mrb, process, MRB_SYM(setproctitle), process_setproctitle, MRB_ARGS_REQ(1));

  mrb_process_clock_init(mrb, process);
  mrb_process_status_init(mrb, process);

  pid = mrb_hal_process_pid(mrb);
  if (pid >= 0) {
    mrb_gv_set(mrb, mrb_intern_lit(mrb, "$$"), mrb_int_value(mrb, pid));
  }
}

void
mrb_mruby_process_gem_final(mrb_state *mrb)
{
  mrb_hal_process_final(mrb);
}
