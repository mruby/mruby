/*
** thread.c - what the Ruby side of mruby-task-thread cannot see
**
** The classes themselves are Ruby (mrblib/). Two questions need C: whether
** the caller runs on a task, and how to drive the scheduler one step from
** the root context, where there is no task to park. So does a fork, whose
** child must not switch to another thread before it has stopped them all.
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/error.h>
#include <mruby/internal.h>
#include <mruby/proc.h>
#include <mruby/variable.h>
#include <mruby/presym.h>
#include "task.h"
#include "task_hal.h"
#include <stdlib.h>

/* Thread.__on_task? -> true when the caller runs on a task, directly or in
   a fiber a task resumed; false on the root context (bin/mruby, mrbtest)
   and in a fiber resumed from it. */
static mrb_value
thread_s_on_task_p(mrb_state *mrb, mrb_value self)
{
  return mrb_bool_value(mrb_task_running(mrb) != NULL);
}

/* Thread.__step -> one scheduler step from the root context: run the next
   ready task's slice and answer true, or, when none is ready, idle one tick
   (the HAL's idle, the wait the scheduler itself takes) and answer false. A
   wait made on the root context loops on this until its condition holds.
   mrb_task_run_once answers nil both for an idle step and for a task that
   ended its slice with nil, so a false here can be one tick late; the
   caller asks its condition again before reading anything into it. */
static mrb_value
thread_s_step(mrb_state *mrb, mrb_value self)
{
  if (mrb_task_running(mrb)) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "step is for the root context");
  }
  if (mrb_nil_p(mrb_task_run_once(mrb))) {
    mrb_hal_task_idle_cpu(mrb);
    return mrb_false_value();
  }
  return mrb_true_value();
}

/* Thread.__own_fiber -> what Fiber.current answers on the current task (or
   the root context) itself, for a caller that may be in a fiber resumed
   from it */
static mrb_value
thread_s_own_fiber(mrb_state *mrb, mrb_value self)
{
  mrb_task *t = mrb_task_running(mrb);
  struct mrb_context *c = t ? &t->c : mrb->root_c;

  if (!c->fib) {
    struct RFiber *f = MRB_OBJ_ALLOC(mrb, MRB_TT_FIBER, mrb_class_get_id(mrb, MRB_SYM(Fiber)));

    f->flags |= MRB_FL_FIBER_BORROWED;
    f->cxt = c;
    c->fib = f;
  }
  return mrb_obj_value(c->fib);
}

/* Thread.__schedulable? -> false inside a synchronous execution
   (mrb_execute_proc_synchronously), whose temporary task the scheduler takes
   back when it ends: a thread started there would outlive its main thread. */
static mrb_value
thread_s_schedulable_p(mrb_state *mrb, mrb_value self)
{
  return mrb_bool_value(mrb->task.scheduler_lock == 0);
}

/* Thread.__live_tasks? -> whether some task can still make progress on its
   own: one is ready, or one waits for a tick (a sleep, or a timed wait on a
   queue). A task parked on a queue or a join with no limit can only be woken
   by another task. The scheduler's own next-wakeup tick is no answer: it is
   a lower bound, and keeps the tick of a timed wait that was woken early. */
static mrb_value
thread_s_live_tasks_p(mrb_state *mrb, mrb_value self)
{
  mrb_bool live;

  mrb_task_excl_enter(mrb);
  live = (q_ready_ != NULL);
  for (mrb_task *t = q_waiting_; t && !live; t = t->next) {
    if (t->reason == MRB_TASK_REASON_SLEEP) {
      live = TRUE;
    }
    else if (t->reason == MRB_TASK_REASON_QUEUE) {
      live = (t->wait.queue.wakeup_tick != UINT32_MAX);
    }
  }
  mrb_task_excl_exit(mrb);
  return mrb_bool_value(live);
}

/* Thread.__parkable? -> whether a wait made here can give the CPU away: on
   the root context always (the wait steps the scheduler), on a task unless
   a C function or a synchronous execution lies between it and the
   scheduler. */
static mrb_value
thread_s_parkable_p(mrb_state *mrb, mrb_value self)
{
  if (mrb_task_running(mrb) == NULL) return mrb_true_value();
  return mrb_bool_value(mrb->task.scheduler_lock == 0 && !mrb_task_across_c_boundary(mrb));
}

/* Thread.__hold -> the raise mode in force, which is raised to "on
   blocking" if it was lower: a Thread#raise or kill made from now on waits
   until the thread waits. Code that changes several pieces of state
   together runs between this and Thread.__restore, so an exception cannot
   arrive between two of them. The root context is no task: its mode is the
   gem's own, which Thread.__check_root reads where it takes a raise. */
static mrb_value
thread_s_hold(mrb_state *mrb, mrb_value self)
{
  mrb_task *t = mrb_task_running(mrb);
  mrb_int old;

  if (t) {
    old = t->raise_mode;
    if (old < MRB_TASK_RAISE_ON_BLOCKING) {
      mrb_task_set_raise_mode(mrb, t, MRB_TASK_RAISE_ON_BLOCKING);
    }
  }
  else {
    mrb_value m = mrb_iv_get(mrb, self, MRB_IVSYM(root_mode));
    old = mrb_integer_p(m) ? mrb_integer(m) : MRB_TASK_RAISE_IMMEDIATE;
    if (old < MRB_TASK_RAISE_ON_BLOCKING) {
      mrb_iv_set(mrb, self, MRB_IVSYM(root_mode), mrb_fixnum_value(MRB_TASK_RAISE_ON_BLOCKING));
    }
  }
  return mrb_fixnum_value(old);
}

/* Thread.__restore(mode): set the raise mode, as Thread.__hold answered it */
static mrb_value
thread_s_restore(mrb_state *mrb, mrb_value self)
{
  mrb_int mode;
  mrb_task *t;

  mrb_get_args(mrb, "i", &mode);
  if (mode < MRB_TASK_RAISE_IMMEDIATE || MRB_TASK_RAISE_NEVER < mode) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid raise mode %i", mode);
  }
  t = mrb_task_running(mrb);
  if (t) {
    mrb_task_set_raise_mode(mrb, t, (uint8_t)mode);
  }
  else {
    mrb_iv_set(mrb, self, MRB_IVSYM(root_mode), mrb_fixnum_value(mode));
  }
  return mrb_nil_value();
}

/* Thread.__own_svars(block): the thread runs `block`, and `$~` in it is its
   own */
static mrb_value
thread_s_own_svars(mrb_state *mrb, mrb_value self)
{
  mrb_value block = mrb_get_arg1(mrb);

  mrb_check_type(mrb, block, MRB_TT_PROC);
  mrb_vm_svar_root_set(mrb, mrb_proc_ptr(block));
  return mrb_nil_value();
}

/* Thread.__task_raise_pending? -> whether the current task holds a raise */
static mrb_value
thread_s_task_raise_pending_p(mrb_state *mrb, mrb_value self)
{
  mrb_task *t = mrb_task_running(mrb);
  return mrb_bool_value(t && t->raise);
}

static mrb_value
end_process_hook(mrb_state *mrb, void *f)
{
  (*(mrb_atexit_func*)f)(mrb);
  return mrb_nil_value();
}

/* Thread.__end_process(exc) -> never returns: ends the process as the end of
   the program does, with the at_exit blocks and the other hooks of the state
   run, the last registered first. mrb_close() would drop the frames of the
   program first, and an at_exit block written there needs them: they are
   still running here, so they stay. _exc_ is what ended the main thread: nil, a SystemExit, which gives
   its status, or anything else, which is reported and gives failure. */
static mrb_value
thread_s_end_process(mrb_state *mrb, mrb_value self)
{
  mrb_value exc = mrb_get_arg1(mrb);
  int status = EXIT_SUCCESS;

  if (mrb_exception_p(exc)) {
    struct RObject *e = mrb_obj_ptr(exc);
    mrb->exc = e;
    if (MRB_EXC_EXIT_P(e)) {
      status = MRB_EXC_EXIT_STATUS(mrb, e);
    }
    else {
      mrb_print_error(mrb);
      status = EXIT_FAILURE;
    }
  }
  int ai = mrb_gc_arena_save(mrb);
  for (int i = mrb->atexit_stack_len; i > 0; i--) {
    mrb_atexit_func f = mrb->atexit_stack[i-1];
    mrb_bool error;
    mrb_protect_error(mrb, end_process_hook, &f, &error);
    mrb_gc_arena_restore(mrb, ai);
  }
  exit(status);
  /* not reached */
  return mrb_nil_value();
}

/* Thread.__fork -> integer: Process.__task_fork, the fork(2) itself, where
   mruby-process is in the build. In the child, the other threads' tasks
   (Thread.__tasks_to_hold) are suspended before this returns. The child
   ends them in Ruby afterwards (Thread.__after_fork_child), one at a time,
   and a task switch between two of those steps, which a tick or the end of
   a running task can ask for, would run a thread copied with the process.
   A suspended task is never picked, and no task switch happens inside a C
   function, so this one gathers them, forks and suspends them in one go.
   For the same reason it notes the forking thread here: the root context
   may run next, and its program must not go on in the child of a thread.
   Inside a synchronous execution the scheduler refuses to suspend; the
   tasks are left to Thread.__after_fork_child then, and the program that
   waits for the execution goes on in the child as its caller. */
static mrb_value
thread_s_fork(mrb_state *mrb, mrb_value self)
{
  mrb_value tasks = mrb_funcall_id(mrb, self, MRB_SYM(__tasks_to_hold), 0);
  mrb_value process = mrb_obj_value(mrb_module_get_id(mrb, MRB_SYM(Process)));
  mrb_value pid = mrb_funcall_id(mrb, process, MRB_SYM(__task_fork), 0);
  if (mrb_integer_p(pid) && mrb_integer(pid) == 0 &&
      mrb_array_p(tasks) && mrb->task.scheduler_lock == 0) {
    for (mrb_int i = 0; i < RARRAY_LEN(tasks); i++) {
      mrb_suspend_task(mrb, mrb_ary_ref(mrb, tasks, i));
    }
    mrb_funcall_id(mrb, self, MRB_SYM(__note_child_main), 0);
  }
  return pid;
}

void
mrb_mruby_task_thread_gem_init(mrb_state *mrb)
{
  struct RClass *th = mrb_define_class_id(mrb, MRB_SYM(Thread), mrb->object_class);
  mrb_define_class_method_id(mrb, th, MRB_SYM_Q(__on_task), thread_s_on_task_p, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM(__own_fiber), thread_s_own_fiber, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM(__step), thread_s_step, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM_Q(__schedulable), thread_s_schedulable_p, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM_Q(__live_tasks), thread_s_live_tasks_p, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM(__hold), thread_s_hold, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM(__restore), thread_s_restore, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, th, MRB_SYM(__own_svars), thread_s_own_svars, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, th, MRB_SYM_Q(__task_raise_pending), thread_s_task_raise_pending_p, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM_Q(__parkable), thread_s_parkable_p, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, th, MRB_SYM(__end_process), thread_s_end_process, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, th, MRB_SYM(__fork), thread_s_fork, MRB_ARGS_NONE());
}

void
mrb_mruby_task_thread_gem_final(mrb_state *mrb)
{
}
