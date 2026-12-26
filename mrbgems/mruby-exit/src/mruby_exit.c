#include <stdio.h>
#include <stdlib.h>
#include <mruby.h>
#include <mruby/array.h>
#include <mruby/error.h>
#include <mruby/string.h>
#include <mruby/variable.h>

#ifndef EXIT_SUCCESS
# define EXIT_SUCCESS 0
#endif

#ifndef EXIT_FAILURE
# define EXIT_FAILURE 1
#endif

static int
get_status(mrb_state *mrb)
{
  mrb_value status = mrb_true_value();

  mrb_get_args(mrb, "|o", &status);
  if (mrb_true_p(status)) return EXIT_SUCCESS;
  if (mrb_false_p(status)) return EXIT_FAILURE;
  mrb_int n = mrb_as_int(mrb, status);
#if MRB_INT_MAX > INT_MAX
  if (n < INT_MIN || n > INT_MAX) {
    mrb_raisef(mrb, E_RANGE_ERROR, "exit status out of range: %i", n);
  }
#endif
  return (int)n;
}

static mrb_noreturn void
raise_exit(mrb_state *mrb, int status, mrb_int argc, const mrb_value *argv)
{
  mrb_value exc = mrb_obj_new(mrb, mrb_exc_get_id(mrb, MRB_SYM(SystemExit)), argc, argv);
  struct RException *e = mrb_exc_ptr(exc);
  e->flags |= MRB_EXC_EXIT;
  mrb_iv_set(mrb, exc, MRB_IVSYM(status), mrb_int_value(mrb, (mrb_int)status));
  mrb_exc_raise(mrb, exc);
}

/*
 *  call-seq:
 *     exit(status=true)
 *
 *  Initiates the termination of the Ruby script by raising the
 *  SystemExit exception. This exception may be caught. The
 *  optional parameter is used to return a status code to the invoking
 *  environment.
 *
 *  `true` and `false` of _status_ means success and failure
 *  respectively.  The interpretation of other integer values are
 *  system dependent.
 *
 *     exit(0)
 */
static mrb_value
f_exit(mrb_state *mrb, mrb_value self)
{
  raise_exit(mrb, get_status(mrb), 0, NULL);
  /* not reached */
  return mrb_nil_value();
}

/* the last exception rescued, unless that was the end of the program */
static void
report_last_error(mrb_state *mrb)
{
  mrb_value last = mrb_gv_get(mrb, mrb_intern_lit(mrb, "$!"));
  if (!mrb_exception_p(last) || MRB_EXC_EXIT_P(mrb_exc_ptr(last))) return;

  struct RObject *exc = mrb->exc;
  mrb->exc = mrb_obj_ptr(last);
  mrb_print_error(mrb);
  mrb->exc = exc;
}

static void
write_error_line(mrb_state *mrb, mrb_value msg)
{
  mrb_value err = mrb_gv_get(mrb, mrb_intern_lit(mrb, "$stderr"));

  if (!mrb_nil_p(err)) {
    mrb_funcall_id(mrb, err, MRB_SYM(puts), 1, msg);
    return;
  }
#ifndef MRB_NO_STDIO
  /* no mruby-io in this build */
  mrb_int len = RSTRING_LEN(msg);
  fwrite(RSTRING_PTR(msg), (size_t)len, 1, stderr);
  if (len == 0 || RSTRING_PTR(msg)[len-1] != '\n') fputc('\n', stderr);
#endif
}

/*
 *  call-seq:
 *     abort
 *     abort(msg)
 *
 *  Ends the program in failure, as `exit(false)` does, once it has written
 *  _msg_ to `$stderr`. The SystemExit raised has _msg_ for its message.
 *  Without _msg_, the exception being rescued is reported, if there is one.
 *
 *     abort("no such file")
 */
static mrb_value
f_abort(mrb_state *mrb, mrb_value self)
{
  mrb_value msg;

  if (mrb_get_args(mrb, "|S", &msg) == 0) {
    report_last_error(mrb);
    msg = mrb_str_new_lit(mrb, "exit");
  }
  else {
    write_error_line(mrb, msg);
  }
  raise_exit(mrb, EXIT_FAILURE, 1, &msg);
  /* not reached */
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     exit!(status=true)
 *
 *  Exits the process immediately. No exit handlers are run.
 *  <em>status</em> is returned to the underlying system as the
 *  exit status.
 *
 *     exit!(0)
 */
static mrb_value
f_exit_bang(mrb_state *mrb, mrb_value self)
{
  exit(get_status(mrb));
  /* not reached */
  return mrb_nil_value();
}

/*
 * Kernel#at_exit keeps its blocks in this hidden global, and runs them when
 * the state is closed, from the function it registers on its first call
 * with mrb_state_atexit(); a program that registers none pays nothing.
 */
#define AT_EXIT_LIST MRB_SYM(__at_exit__)

static mrb_value
at_exit_call(mrb_state *mrb, void *proc)
{
  return mrb_yield_argv(mrb, *(mrb_value*)proc, 0, NULL);
}

static mrb_value
atexit_hook_call(mrb_state *mrb, void *f)
{
  (*(mrb_atexit_func*)f)(mrb);
  return mrb_nil_value();
}

static void at_exit_run(mrb_state *mrb);

/*
 * Runs the state's hooks registered before at_exit_run, which mrb_close()
 * would run next, so that they are not lost when the blocks end the
 * process. A hook that raises leaves the rest to run, as in mrb_close().
 */
static void
at_exit_run_rest(mrb_state *mrb)
{
  int i = mrb->atexit_stack_len;

  while (i > 0 && mrb->atexit_stack[i-1] != at_exit_run) i--;
  if (i == 0) return;
  for (i--; i > 0; i--) {
    mrb_atexit_func f = mrb->atexit_stack[i-1];
    mrb_bool error;
    mrb_protect_error(mrb, atexit_hook_call, &f, &error);
    mrb_gc_arena_restore(mrb, 0);
  }
}

/*
 * Runs the blocks, the last registered first, those they register in turn
 * included. While they run, `$!` is the exception the program ended with
 * (`mrb->exc`, left as it is), or the last one a block raised. A block that
 * raises anything but SystemExit has its exception reported; the rest run
 * either way. If one raised, the process then ends with the status of the
 * last SystemExit, or in failure when another exception came after it,
 * since mrb_close() has no status to answer, once the hooks mrb_close()
 * would run after this one have run.
 */
static void
at_exit_run(mrb_state *mrb)
{
  mrb_value list = mrb_gv_get(mrb, AT_EXIT_LIST);
  if (!mrb_array_p(list)) return;

  struct RObject *exc = mrb->exc;
  mrb_sym bang = mrb_intern_lit(mrb, "$!");
  /* what `$!` is next, and the exception mrb->exc gets back, rooted
     here: a block may set `$!` itself, and mrb->exc does not hold the
     exception while the blocks run; hidden from ObjectSpace, so a block
     cannot empty it */
  mrb_value held = mrb_ary_new_capa(mrb, 2);
  mrb_value ev = exc ? mrb_obj_value(exc) : mrb_nil_value();
  mrb_ary_push(mrb, held, ev);
  mrb_ary_push(mrb, held, ev);
  mrb_ary_ptr(held)->c = NULL;
  int ai = mrb_gc_arena_save(mrb);
  mrb_bool raised = FALSE;
  int status = EXIT_SUCCESS;

  mrb->exc = NULL;
  while (RARRAY_LEN(list) > 0) {
    mrb_value proc = mrb_ary_pop(mrb, list);
    mrb_bool error;

    /* out of the list, so rooted before anything allocates */
    mrb_gc_protect(mrb, proc);
    mrb_gv_set(mrb, bang, RARRAY_PTR(held)[0]);
    mrb_value r = mrb_protect_error(mrb, at_exit_call, &proc, &error);
    if (error && mrb_exception_p(r)) {
      struct RObject *e = mrb_obj_ptr(r);
      mrb_ary_set(mrb, held, 0, r);
      raised = TRUE;
      if (MRB_EXC_EXIT_P(mrb_exc_ptr(r))) {
        status = MRB_EXC_EXIT_STATUS(mrb, e);
      }
      else {
        mrb->exc = e;
        mrb_print_error(mrb);
        mrb->exc = NULL;
        status = EXIT_FAILURE;
      }
    }
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb->exc = exc;
  if (raised) {
    at_exit_run_rest(mrb);
    exit(status);
  }
}

/*
 *  call-seq:
 *     at_exit { block } -> proc
 *
 *  Registers the block to be called when the program ends, as the state is
 *  closed; blocks run in reverse order of registration. While they run,
 *  `$!` is the exception the program ended with, if any; a block that calls
 *  `exit` sets the exit status. `exit!` ends the program without running
 *  them.
 *
 *     at_exit { puts "goodbye" }
 *     at_exit { puts "see you" }
 *
 *  <em>produces:</em>
 *
 *     see you
 *     goodbye
 */
static mrb_value
f_at_exit(mrb_state *mrb, mrb_value self)
{
  mrb_value blk;

  mrb_get_args(mrb, "&", &blk);
  if (mrb_nil_p(blk)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "called without a block");
  }
  mrb_value list = mrb_gv_get(mrb, AT_EXIT_LIST);
  if (!mrb_array_p(list)) {
    list = mrb_ary_new(mrb);
    /* hidden from ObjectSpace: the exit path takes each entry for a Proc */
    mrb_ary_ptr(list)->c = NULL;
    /* the hook before the list: a list without one would not run */
    mrb_state_atexit(mrb, at_exit_run);
    mrb_gv_set(mrb, AT_EXIT_LIST, list);
  }
  mrb_ary_push(mrb, list, blk);
  return blk;
}

/* SystemExit#__exit(orig = nil): marks the exception as the end of the
   program, which the C side tells by the flag and not by the class. A copy
   is marked if the original is. Otherwise the status has to fit an int, as
   the one exit() takes: it is converted where no exception can be rescued.
   Without the mark, the exception ends the program as any error does. */
static mrb_value
system_exit_mark(mrb_state *mrb, mrb_value self)
{
  mrb_value orig;
  mrb_bool mark;

  if (mrb_get_args(mrb, "|o", &orig) == 1) {
    mark = mrb_exception_p(orig) && MRB_EXC_EXIT_P(mrb_exc_ptr(orig));
  }
  else {
    mrb_value status = mrb_iv_get(mrb, self, MRB_IVSYM(status));
    mark = mrb_integer_p(status);
#if MRB_INT_MAX > INT_MAX
    if (mark && (mrb_integer(status) < INT_MIN || mrb_integer(status) > INT_MAX)) mark = FALSE;
#endif
  }
  if (mark) mrb_exc_ptr(self)->flags |= MRB_EXC_EXIT;
  return self;
}

void
mrb_mruby_exit_gem_init(mrb_state* mrb)
{
  struct RClass *system_exit = mrb_define_class_id(mrb, MRB_SYM(SystemExit), E_EXCEPTION);
  mrb_define_private_method_id(mrb, system_exit, MRB_SYM(__exit), system_exit_mark, MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(exit), f_exit, MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM_B(exit), f_exit_bang, MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(abort), f_abort, MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(at_exit), f_at_exit, MRB_ARGS_BLOCK());
}

void
mrb_mruby_exit_gem_final(mrb_state* mrb)
{
}
