/*
** task.c - Task scheduler
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/error.h>
#include <mruby/gc.h>
#include <mruby/hash.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/internal.h>
#include <string.h>
#include <stdint.h>
#include <stdlib.h>
#include "task.h"

/* Get task pointer from self with validation */
#define TASK_GET_PTR_OR_RAISE(var, self) \
  do { \
    (var) = (mrb_task*)mrb_data_get_ptr(mrb, (self), &mrb_task_type); \
    if (!(var)) { \
      mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid task"); \
    } \
  } while (0)

/* The ticks to wait for `usec` microseconds to pass: rounded up, and one
   more as part of the current tick has passed already. None for 0, which
   only gives the other tasks a turn. */
static uint32_t
usec_to_ticks(uint32_t usec)
{
  const uint32_t unit = MRB_TICK_UNIT * 1000;
  if (usec == 0) return 0;
  return (usec - 1) / unit + 2;
}

/* Maximum value for scheduler_lock (uint8_t max) */
#define MRB_TASK_SCHEDULER_LOCK_MAX 255

/* Detach envs that live on this task's stack before the stack goes away.
 * An escaped closure keeps its REnv alive after the task is gone; if the
 * env still points into the freed stack, the next GC marks garbage and
 * crashes in mrb_gc_mark. mruby does the same for fibers in gc.c's
 * MRB_TT_FIBER free path; the shared walk and the carrying policy for
 * each frame's special-variable container live in mrb_env_detach_all()
 * (vm.c). TRUE because this teardown runs outside a collection, so a
 * scopeless frame's owner is resolved here, on this side of the C
 * boundary a preempted nested load stopped at.
 *
 * Only called while the VM is alive. A task stays GC-registered for its
 * whole life, so the GC frees one only while tearing the heap down, and
 * there detaching would be both pointless (no later marking) and unsafe
 * (the env's page may already be gone). */
static void
task_unshare_envs(mrb_state *mrb, struct mrb_context *c)
{
  mrb_env_detach_all(mrb, c, TRUE);
}

/* What a Fiber object from Fiber.current holds once its task is freed: a
 * context that is over, so the object answers as a finished fiber does. */
static const struct mrb_context task_gone_context = {
  NULL, NULL, NULL, NULL, NULL, NULL, NULL, MRB_TASK_STOPPED
};

/* A task's context is part of its mrb_task, so a Fiber object from
 * Fiber.current can outlive it. Called before the context goes away or is
 * rebuilt. */
static void
task_release_fiber(struct mrb_context *c)
{
  if (c->fib) {
    c->fib->cxt = (struct mrb_context*)&task_gone_context;
    c->fib = NULL;
  }
}

/* The fibers a stopped task leaves unfinished never run again, and their prev
 * links would outlive the task's context. Envs are detached first and with
 * the chain intact, as that can run the GC, which reaches them all through
 * t->parked. Only called while the VM is alive, like task_unshare_envs(). */
static void
task_abandon_fibers(mrb_state *mrb, mrb_task *t)
{
  struct mrb_context *c;

  for (c = t->parked; c != &t->c; c = c->prev) {
    if (!c) return;
    mrb_env_detach_all(mrb, c, TRUE);
  }
  for (c = t->parked; c != &t->c; ) {
    struct mrb_context *prev = c->prev;
    c->status = MRB_FIBER_TERMINATED;
    c->prev = NULL;
    c = prev;
  }
  t->parked = NULL;
}

/*
 * Task data type for GC
 */
static void
mrb_task_free(mrb_state *mrb, void *ptr)
{
  mrb_task *t = (mrb_task*)ptr;
  if (t) {
    MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_FREE);

    /* Unregister from GC protection (unless it's the main task during shutdown) */
    if (t != mrb->task.main_task) {
      mrb_gc_unregister(mrb, t->self);
    }

    task_release_fiber(&t->c);

    /* Free context resources - always free if allocated */
    /* Main task never has allocated context (stbase/cibase are NULL) */
    if (t->c.stbase) {
      mrb_free(mrb, t->c.stbase);
    }
    if (t->c.cibase) {
      mrb_free(mrb, t->c.cibase);
    }
    mrb_free(mrb, t->c.svars);

    /* Free the task structure itself */
    mrb_free(mrb, t);
  }
}

static const struct mrb_data_type mrb_task_type = {
  "Task", mrb_task_free,
};

/*
 * GC marking function for all tasks
 * Called from gc.c during root_scan_phase
 */
void
mrb_task_mark_all(mrb_state *mrb)
{
  int qi;

  /* The main task is created lazily by Task.current and never queued, so
     the queue walk below cannot reach it. mrb_gc_register() pins only its
     wrapper object, while the values inside the mrb_task struct are
     reachable through this mark alone. It can exist while every queue is
     empty, so mark it before the early return. */
  if (mrb->task.main_task) {
    mrb_gc_mark_value(mrb, mrb->task.main_task->self);
    mrb_gc_mark_value(mrb, mrb->task.main_task->result);
    mrb_gc_mark_value(mrb, mrb->task.main_task->name);
  }

  /* GC can run before mruby-task's gem init (allocations during
     earlier gem inits trigger it, deterministically so under GC
     stress). At that point the queues are necessarily empty AND the
     HAL exclusion may not exist yet (the Windows HAL initializes its
     CRITICAL_SECTION in mrb_hal_task_init) — return before touching
     either. Tasks can only be queued after the HAL is initialized,
     so non-empty queues imply the exclusion is safe to take. */
  if (mrb->task.queues[0] == NULL && mrb->task.queues[1] == NULL &&
      mrb->task.queues[2] == NULL && mrb->task.queues[3] == NULL) {
    return;
  }

  /* The tick IRQ relinks tasks between queues (sleep wakeups, timeslice
     rotation). A relink that lands mid-traversal makes this walk skip
     still-queued tasks; a skipped task's object is swept while its
     mrb_task stays linked, and the freed chunk's reuse turns the queue
     links into garbage (observed on RP2350 as ASCII string bytes where
     next pointers should be). Exclude the scheduler IRQ for the whole
     walk — same family as the gc.iterating guard in vm.c. */
  mrb_task_excl_enter(mrb);
  for (qi = 0; qi < 4; qi++) {
    mrb_task *t = mrb->task.queues[qi];
    while (t) {
      struct mrb_context *c = &t->c;
      mrb_callinfo *ci;
      size_t i, e;

      /* Mark task's stack */
      if (c->stbase) {
        if (c->ci) {
          e = (c->ci->stack ? c->ci->stack - c->stbase : 0);
          e += mrb_ci_nregs(c->ci);
        }
        else {
          e = 0;
        }
        if (c->stbase + e > c->stend) e = c->stend - c->stbase;
        for (i = 0; i < e; i++) {
          mrb_gc_mark_value(mrb, c->stbase[i]);
        }
        /* Clear the dead slots above the live range, matching
           mark_context_stack() in gc.c. A preempted task whose live range
           later shrinks (a frame returned) would otherwise leave stale
           object pointers in those slots; the objects get swept while the
           pointers survive, and a subsequent mark of the resumed task trips
           the MRB_TT_FREE assertion in mrb_gc_mark (issue #6870). */
        size_t stend = c->stend - c->stbase;
        for (; i < stend; i++) {
          SET_NIL_VALUE(c->stbase[i]);
        }
      }

      /* Mark call stack */
      if (c->cibase && c->ci) {
        for (ci = c->cibase; ci <= c->ci; ci++) {
          if (ci->proc) {
            mrb_gc_mark(mrb, (struct RBasic*)ci->proc);
          }
          {
            /* the frame's special variables, which mark_context() in gc.c
               marks for every context this walk does not reach. A task
               context has no fiber to be marked through, and a write to the
               entry takes no barrier, so this walk is also its atomic
               re-scan, like the value stack's above. */
            struct RBasic *sv = mrb_ci_svar(c, ci);
            if (sv) mrb_gc_mark(mrb, sv);
          }
          if (ci->u.target_class) {
            mrb_gc_mark(mrb, (struct RBasic*)ci->u.target_class);
          }
        }
      }

      /* Mark what `$!` names in the task */
      mrb_gc_mark(mrb, (struct RBasic*)c->errinfo);

      /* Mark fiber */
      mrb_gc_mark(mrb, (struct RBasic*)c->fib);
      /* The fiber a slice stopped in, and through its resumers the rest */
      if (t->parked) mrb_gc_mark(mrb, (struct RBasic*)t->parked->fib);

      /* Mark task-specific values */
      mrb_gc_mark_value(mrb, t->self);
      mrb_gc_mark_value(mrb, t->result);
      if (t->raise) mrb_gc_mark(mrb, (struct RBasic*)t->raise);
      mrb_gc_mark_value(mrb, t->name);

      t = t->next;
    }
  }
  mrb_task_excl_exit(mrb);
}

/* For the symbol GC, which walks objects and the running context only:
   calls `ctx` with the context of each queued task, and `val` with the
   values each task, the main one too, keeps in its mrb_task. */
void
mrb_task_foreach(mrb_state *mrb, void (*ctx)(mrb_state*, struct mrb_context*),
                 void (*val)(mrb_state*, mrb_value))
{
  if (mrb->task.main_task) {
    val(mrb, mrb->task.main_task->result);
    val(mrb, mrb->task.main_task->name);
  }
  if (mrb->task.queues[0] == NULL && mrb->task.queues[1] == NULL &&
      mrb->task.queues[2] == NULL && mrb->task.queues[3] == NULL) {
    return;
  }
  mrb_task_excl_enter(mrb);
  for (int qi = 0; qi < 4; qi++) {
    for (mrb_task *t = mrb->task.queues[qi]; t; t = t->next) {
      ctx(mrb, &t->c);
      val(mrb, t->result);
      val(mrb, t->name);
    }
  }
  mrb_task_excl_exit(mrb);
}

/*
 * Queue operations
 */

/* Get queue head pointer based on task status */
static mrb_task**
q_get_queue(mrb_state *mrb, mrb_task *t)
{
  switch (t->status) {
    case MRB_TASK_STATUS_DORMANT:
      return &q_dormant_;
    case MRB_TASK_STATUS_READY:
    case MRB_TASK_STATUS_RUNNING:
      return &q_ready_;
    case MRB_TASK_STATUS_WAITING:
      return &q_waiting_;
    case MRB_TASK_STATUS_SUSPENDED:
      return &q_suspended_;
    default:
      return &q_dormant_;
  }
}

/* Insert task into queue based on priority (higher priority = lower number = earlier in queue) */
void
mrb_task_q_insert(mrb_state *mrb, mrb_task *t)
{
  mrb_task **q = q_get_queue(mrb, t);
  mrb_task *curr = *q;
  mrb_task *prev = NULL;

  /* Find insertion point - insert before first task with lower priority */
  while (curr != NULL && curr->priority <= t->priority) {
    prev = curr;
    curr = curr->next;
  }

  /* Insert task */
  t->next = curr;
  if (prev == NULL) {
    *q = t;  /* Insert at head */
  }
  else {
    prev->next = t;  /* Insert after prev */
  }
}

/* Delete task from its current queue */
void
mrb_task_q_delete(mrb_state *mrb, mrb_task *t)
{
  mrb_task **q = q_get_queue(mrb, t);
  mrb_task *curr = *q;
  mrb_task *prev = NULL;

  /* Find and remove task */
  while (curr != NULL) {
    if (curr == t) {
      if (prev == NULL) {
        *q = curr->next;  /* Remove from head */
      }
      else {
        prev->next = curr->next;  /* Remove from middle/end */
      }
      t->next = NULL;
      return;
    }
    prev = curr;
    curr = curr->next;
  }
}

/* Cleanup terminated task and move to dormant queue if needed */
static inline mrb_bool
task_cleanup_if_stopped(mrb_state *mrb, mrb_task *t)
{
  if (t->status == MRB_TASK_STATUS_DORMANT || t->c.status == MRB_TASK_STOPPED) {
    task_abandon_fibers(mrb, t);
    /* Task is terminated but still in queue - remove it */
    mrb_task_excl_enter(mrb);
    mrb_task_q_delete(mrb, t);
    if (t->status != MRB_TASK_STATUS_DORMANT) {
      t->status = MRB_TASK_STATUS_DORMANT;
      mrb_task_q_insert(mrb, t);
      MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);
    }
    mrb_task_excl_exit(mrb);
    return TRUE;
  }
  return FALSE;
}

/*
 * Task lifecycle
 */

/* Allocate new task */
static mrb_task*
task_alloc(mrb_state *mrb)
{
  mrb_task *t = (mrb_task*)mrb_malloc(mrb, sizeof(mrb_task));
  memset(t, 0, sizeof(mrb_task));
  return t;
}

/* Initialize task context (stack and callinfo) - similar to Fiber */
static void
task_init_context(mrb_state *mrb, mrb_task *t, const struct RProc *proc)
{
  static const struct mrb_context mrb_context_zero = { 0 };
  struct mrb_context *c = &t->c;

  *c = mrb_context_zero;

  /* Initialize VM stack */
  size_t slen = TASK_STACK_INIT_SIZE;
  if (proc->body.irep->nregs > slen) {
    slen += proc->body.irep->nregs;
  }

  /* Allocate both buffers atomically: mrb_malloc() raises on OOM via
   * longjmp, which would leave a half-built context (ci == NULL) on a
   * task that is still queued — the scheduler then dereferences it.
   * Allocate with the non-raising variant, and on failure retire the
   * task coherently BEFORE raising NoMemoryError. */
  mrb_value *stbase = (mrb_value*)mrb_malloc_simple(mrb, slen * sizeof(mrb_value));
  mrb_callinfo *cibase = (mrb_callinfo*)mrb_malloc_simple(mrb, TASK_CI_INIT_SIZE * sizeof(mrb_callinfo));
  if (stbase == NULL || cibase == NULL) {
    mrb_free(mrb, stbase);
    mrb_free(mrb, cibase);
    /* Mark only the CONTEXT as stopped. t->status must keep its
     * current value: q_get_queue() derives a task's queue from
     * t->status, so flipping it to DORMANT while the task is still
     * linked in another queue would make every later q_delete search
     * the wrong list (task_cleanup_if_stopped would then spin on an
     * unremovable queue head). The scheduler's existing safety nets
     * see c->status == MRB_TASK_STOPPED, unlink the task from its
     * true queue, and transition it to DORMANT coherently. */
    c->status = MRB_TASK_STOPPED;
    mrb_exc_raise(mrb, mrb_obj_value(mrb->nomem_err));
  }
  c->stbase = stbase;
  c->stend = c->stbase + slen;

  /* Initialize stack values to nil */
  {
    mrb_value *s = c->stbase + 1;
    mrb_value *send = c->stend;
    while (s < send) {
      SET_NIL_VALUE(*s);
      s++;
    }
  }

  /* The receiver is the one the block was made with, read off the block's
     own env: the running context is not asked, as a task can be made where
     it has no frame. A proc without an env is a program or its like, and
     runs with top self. */
  const struct REnv *env = MRB_PROC_ENV(proc);
  c->stbase[0] = (env && env->stack) ? env->stack[0] : mrb_top_self(mrb);

  /* Initialize callinfo stack (allocated above) */
  static const mrb_callinfo ci_zero = { 0 };
  c->cibase = cibase;
  c->ciend = c->cibase + TASK_CI_INIT_SIZE;
  c->ci = c->cibase;
  c->cibase[0] = ci_zero;

  /* Setup callinfo */
  mrb_callinfo *ci = c->ci;
  mrb_vm_ci_target_class_set(ci, MRB_PROC_TARGET_CLASS(proc));
  mrb_vm_ci_proc_set(ci, proc);
  ci->stack = c->stbase;
  ci->pc = proc->body.irep->iseq;  /* Initialize PC to start of bytecode */

  c->status = MRB_TASK_CREATED;
}

/*
 * Scheduler core
 */

/* The task whose slice this is, or NULL on the root context. mrb->c is the
   task's own context, or a fiber the task is running: a fiber's context
   lies in no mrb_task, so it is followed back through its resumers to the
   task's, or to the root context when the fiber was resumed outside any
   task. A transferred fiber has no resumer to follow, so the running task
   is read off the ready queue, the way mrb_tick does. */
mrb_task*
mrb_task_running(mrb_state *mrb)
{
  struct mrb_context *c = mrb->c;

  while (c->fib && !MRB_FLAG_TEST(c->fib, MRB_FL_FIBER_BORROWED)) {
    if (!c->prev) {
      for (mrb_task *t = q_ready_; t; t = t->next) {
        if (t->status == MRB_TASK_STATUS_RUNNING) return t;
      }
      return NULL;
    }
    c = c->prev;
  }
  if (c == mrb->root_c) return NULL;
  return MRB2TASK_C(c);
}

/* Wake up tasks waiting on join for a completed task */
static void
wake_up_join_waiters(mrb_state *mrb, mrb_task *completed_task)
{
  mrb_task_excl_enter(mrb);
  mrb_task *curr = q_waiting_;
  while (curr != NULL) {
    mrb_task *next = curr->next;
    if (curr->reason == MRB_TASK_REASON_JOIN && curr->wait.join == completed_task) {
      mrb_task_q_delete(mrb, curr);
      curr->status = MRB_TASK_STATUS_READY;
      curr->reason = MRB_TASK_REASON_NONE;
      curr->wait.join = NULL;
      mrb_task_q_insert(mrb, curr);
      MRB_TASK_TRACE(mrb, curr, MRB_TASK_TRACE_STATE);
      /* If a higher-priority waiter is resumed from task context,
       * request a context switch after leaving the critical section. */
      if (mrb->c != mrb->root_c && !switching_) {
        mrb_task *running = mrb_task_running(mrb);
        if (running && curr->priority < running->priority) {
          switching_ = TRUE;
        }
      }
    }
    curr = next;
  }
  mrb_task_excl_exit(mrb);
}

/* Change task state with IRQ protection and queue management */
static void
task_change_state(mrb_state *mrb, mrb_task *t, uint8_t new_status)
{
  mrb_task_excl_enter(mrb);
  mrb_task_q_delete(mrb, t);
  t->status = new_status;
  mrb_task_q_insert(mrb, t);
  mrb_task_excl_exit(mrb);
}

typedef struct execute_task_vm_args {
  mrb_task *t;
  const struct RProc *proc;
  const mrb_code *pc;
} execute_task_vm_args;

static mrb_value
execute_task_vm(mrb_state *mrb, void *ud)
{
  execute_task_vm_args *args = (execute_task_vm_args*)ud;
  mrb_task *t = args->t;

  mrb->task.exception_as_result = TRUE;
  /* Task#raise: mrb_vm_exec() takes it and unwinds from where the task
     stopped, if its mode lets it reach there; one that woke the task from a
     wait reaches it at that wait */
  if (t->raise && (t->raise_mode == MRB_TASK_RAISE_IMMEDIATE || t->raise_woken)) {
    mrb->task.raise = t->raise;
    t->raise = NULL;
  }
  t->raise_woken = FALSE;
  args->t->result = mrb_vm_exec(mrb, args->proc, args->pc);
  if (mrb->exc) {
    args->t->result = mrb_obj_value(mrb->exc);
    mrb->exc = NULL;
  }
  mrb->task.exception_as_result = FALSE;
  return args->t->result;
}

/* Execute a single task - core task execution logic */
static void
execute_task(mrb_state *mrb, mrb_task *t)
{
  struct mrb_context *prev_c;
  mrb_callinfo *prev_ci;
  uint8_t prev_cci;

  /* A task can lose its context without leaving the queues: OOM during
   * task_init_context unwinds via longjmp before the context is built
   * (ci == NULL). Retire such a task instead of dereferencing the hole
   * — checked BEFORE the context switch so the scheduler's own context
   * stays usable. */
  struct mrb_context *c = t->parked ? t->parked : &t->c;
  if (c->ci == NULL || c->ci->proc == NULL) {
    task_abandon_fibers(mrb, t);
    mrb_task_excl_enter(mrb);
    mrb_task_q_delete(mrb, t);
    t->status = MRB_TASK_STATUS_DORMANT;
    t->c.status = MRB_TASK_STOPPED;
    mrb_task_q_insert(mrb, t);
    mrb_task_excl_exit(mrb);
    MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);
    return;
  }

  /* Set task as running */
  t->timeslice = MRB_TIMESLICE_TICK_COUNT;
#ifdef MRB_USE_REDUCTION
  /* the slice is counted in reductions, and the VM ends it */
  mrb->reduction = MRB_REDUCTION_BUDGET;
  mrb->reduction_rest = 0;
#endif
  t->status = MRB_TASK_STATUS_RUNNING;
  MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_SWITCH_IN);

  /* Switch to task context */
  prev_c = mrb->c;
  prev_ci = prev_c->ci;
  prev_cci = prev_c->ci->cci;
  t->c.prev = mrb->c;
  /* Pick up where the last slice stopped, which may be inside a fiber */
  mrb->c = c;
  t->parked = NULL;

  /* Clear switching flag */
  switching_ = FALSE;

  /* Save proc and PC to locals before calling mrb_vm_exec */
  const struct RProc *proc = mrb->c->ci->proc;
  const mrb_code *pc = mrb->c->ci->pc;

  /* Set vmexec flag to prevent fiber_terminate from being called */
  t->c.vmexec = TRUE;

  /* Execute task - PC is saved in ci->pc from previous run.
     Unhandled task exceptions are converted to the task result by
     mrb_vm_exec() in task mode, so the scheduler protect frame stays intact. */
  execute_task_vm_args args = { t, proc, pc };
  mrb_bool error = FALSE;
  /* mrb_protect_error() roots its result in the GC arena (+1 entry,
   * never popped by the caller loop): one slot per execution slice
   * accumulates forever and pins every slice's result object. The
   * result is already reachable — and marked — through t->result
   * (mrb_task_mark_all), so the arena root is redundant here. */
  int ai = mrb_gc_arena_save(mrb);
  t->result = mrb_protect_error(mrb, execute_task_vm, &args, &error);
  mrb_gc_arena_restore(mrb, ai);
  mrb->task.exception_as_result = FALSE;

  /* Clear vmexec flag */
  t->c.vmexec = FALSE;

  /* Clear switching flag */
  switching_ = FALSE;

  /* A slice can end inside a fiber resumed from this task. Nothing wrote a
     barrier for that fiber's stack while it ran as the current context, and
     it is no longer one. */
  for (c = mrb->c; c; c = c->prev) {
    if (c == &t->c) {
      if (mrb->c != &t->c) {
        t->parked = mrb->c;
        mrb_write_barrier(mrb, (struct RBasic*)mrb->c->fib);
      }
      break;
    }
  }

  /* Restore context */
  mrb->c = prev_c;
  t->c.prev = NULL;
  prev_c->ci = prev_ci;
  prev_ci->cci = prev_cci;

  /* If an abnormal path inside mrb_vm_exec() bypassed
     exception_as_result and unwound via MRB_THROW (e.g. a
     CINFO_SKIP frame), mrb_protect_error caught it and stored the
     exception object in t->result. Force the task to terminate
     cleanly so the scheduler keeps running instead of aborting -
     re-raising into the scheduler would abort in pattern 1, where
     no outer jmpbuf exists. The exception remains observable via
     mrb_task_value() / Task#value. */
  if (error) {
    t->c.status = MRB_TASK_STOPPED;
  }

  /* Handle task termination */
  if (t->c.status == MRB_TASK_STOPPED) {
    switching_ = FALSE;
    task_abandon_fibers(mrb, t);
    mrb_task_excl_enter(mrb);
    mrb_task_q_delete(mrb, t);
    t->status = MRB_TASK_STATUS_DORMANT;
    mrb_task_q_insert(mrb, t);
    mrb_task_excl_exit(mrb);
    MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_SWITCH_OUT);

    /* Wake up tasks waiting on join */
    wake_up_join_waiters(mrb, t);
  }
  else {
    if (t->status == MRB_TASK_STATUS_RUNNING) {
      /* Task yielded but still running - move to ready queue */
      t->status = MRB_TASK_STATUS_READY;
    }
    MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_SWITCH_OUT);
  }
}

/* Tick handler - called by timer interrupt */
MRB_API void
mrb_tick(mrb_state *mrb)
{
#ifndef MRB_USE_REDUCTION
  mrb_task *t;
#endif

  /* Increment global tick counter */
  tick_++;

#ifndef MRB_USE_REDUCTION
  /* Decrease timeslice for running task */
  t = q_ready_;
  if (t && t->status == MRB_TASK_STATUS_RUNNING && t->timeslice > 0) {
    t->timeslice--;
    if (t->timeslice == 0) {
      switching_ = TRUE;  /* Trigger context switch */
    }
  }
#endif

  /* Wake up sleeping tasks whose wakeup time has passed.
   *
   * UINT32_MAX is the "no sleepers" sentinel. Without the explicit
   * check, (int32_t)(UINT32_MAX - tick_) evaluates negative for the
   * first half of the 32-bit range, so the queue walk fires every
   * tick with nothing to do. Short-circuiting saves the walk in the
   * common no-sleepers case -- benefits every HAL, not just
   * tickless ones. */
  if (wakeup_tick_ != UINT32_MAX &&
      (int32_t)(wakeup_tick_ - tick_) <= 0) {
    mrb_task *curr = q_waiting_;
    mrb_task *next;
    uint32_t next_wakeup = UINT32_MAX;

    while (curr != NULL) {
      next = curr->next;

      uint32_t curr_wakeup = UINT32_MAX;
      if (curr->reason == MRB_TASK_REASON_SLEEP) {
        curr_wakeup = curr->wait.wakeup_tick;
      }
      else if (curr->reason == MRB_TASK_REASON_QUEUE) {
        curr_wakeup = curr->wait.queue.wakeup_tick;
      }

      if (curr_wakeup != UINT32_MAX) {
        if ((int32_t)(curr_wakeup - tick_) <= 0) {
          /* Time to wake up. Only clear the queue-specific wait state when the
           * task was actually waiting on a queue; for a SLEEP waiter the active
           * union member is wait.wakeup_tick, not wait.queue. */
          mrb_task_q_delete(mrb, curr);
          curr->status = MRB_TASK_STATUS_READY;
          if (curr->reason == MRB_TASK_REASON_QUEUE) {
            curr->wait.queue.target = NULL;
            curr->wait.queue.wakeup_tick = UINT32_MAX;
          }
          curr->reason = MRB_TASK_REASON_NONE;
          mrb_task_q_insert(mrb, curr);
          switching_ = TRUE;
        }
        else if (next_wakeup == UINT32_MAX ||
                 (int32_t)(curr_wakeup - next_wakeup) < 0) {
          next_wakeup = curr_wakeup;
        }
      }

      curr = next;
    }

    wakeup_tick_ = next_wakeup;
  }
}

/* Body of the main scheduler loop. Wrapped by mrb_task_run() under
   mrb_protect_error so an exception raised from a task body unwinds
   cleanly without leaving `loop_running` set. */
static mrb_value
task_run_body(mrb_state *mrb, void *ud)
{
  mrb_task *t;
  (void)ud;

  while (1) {
    /* Scheduler servicing point. Runs before the ready-queue read so
       a task woken here (busy path, task termination, and idle return
       all pass through this loop top) is picked up in this iteration. */
    if (mrb->task.scheduler_hook) {
      mrb->task.scheduler_hook(mrb, mrb->task.scheduler_hook_ud);
    }
    t = q_ready_;

    /* No task ready - check if all tasks are done */
    if (!t) {
      mrb_task_excl_enter(mrb);
      mrb_bool exiting = !q_ready_ && !q_waiting_ && !q_suspended_;
      mrb_task_excl_exit(mrb);
      if (exiting) {
        /* All tasks are dormant - scheduler done */
        break;
      }
      /* Task-scheduled GC: every remaining task is waiting for a tick, so this
         CPU would otherwise idle. Spend it on one unit of GC and loop back to
         re-check q_ready_ -- if mrb_tick woke a task meanwhile we hand it the
         CPU immediately, so GC never delays a tick-driven wakeup. Only sleep
         once there is no GC work left. No-op (returns FALSE) unless
         GC.scheduler_driven is on. */
      if (mrb_gc_scheduler_pending(mrb)) {
        mrb_gc_step(mrb);
        /* q_ready_ was empty above; if a task is READY now, mrb_tick woke it
           *during* the step, so the step delayed it. Record the step's wall
           time as the jitter that task suffered (no-op without MRB_GC_PROFILE).
           q_ready_ is mutated by the mrb_tick IRQ, so read it under the
           scheduler-IRQ exclusion to get a defined, non-cached load. */
        mrb_task_excl_enter(mrb);
        mrb_bool delayed = (q_ready_ != NULL);
        mrb_task_excl_exit(mrb);
        mrb_gc_scheduler_jitter(mrb, delayed);
        continue;
      }
      /* If there are tasks waiting or suspended, idle */
      mrb_hal_task_idle_cpu(mrb);
      continue;
    }

    /* Safety check - don't execute terminated tasks */
    if (task_cleanup_if_stopped(mrb, t)) {
      continue;
    }

    /* Execute task using core logic */
    execute_task(mrb, t);

    /* Move to end of ready queue if still running (round-robin) */
    if (t->status == MRB_TASK_STATUS_READY) {
      task_change_state(mrb, t, MRB_TASK_STATUS_READY);
    }

    /* Run incremental GC if active */
    if (mrb->gc.state != MRB_GC_STATE_ROOT) {
      mrb_incremental_gc(mrb);
    }
  }
  return mrb_nil_value();
}

/* Main scheduler loop */
MRB_API mrb_value
mrb_task_run(mrb_state *mrb)
{
  if (mrb->task.loop_running) {
    return mrb_nil_value();
  }
  mrb->task.loop_running = TRUE;

  mrb_bool error = FALSE;
  mrb_value result = mrb_protect_error(mrb, task_run_body, NULL, &error);
  mrb->task.loop_running = FALSE;
  if (error) {
    mrb_exc_raise(mrb, result);
  }
  return result;
}

MRB_API void
mrb_task_set_scheduler_hook(mrb_state *mrb, void (*fn)(mrb_state *mrb, void *ud), void *ud)
{
  mrb->task.scheduler_hook = fn;
  mrb->task.scheduler_hook_ud = ud;
}

#ifdef MRB_USE_TASK_TRACE
MRB_API void
mrb_task_set_trace_hook(mrb_state *mrb, mrb_task_trace_func fn, void *ud)
{
  mrb->task.trace_hook = fn;
  mrb->task.trace_hook_ud = ud;
}
#endif

/* Single-step task execution for WASM event loop integration */
MRB_API mrb_value
mrb_task_run_once(mrb_state *mrb)
{
  mrb_task *t;

  /* Scheduler servicing point (see task_run_body) */
  if (mrb->task.scheduler_hook) {
    mrb->task.scheduler_hook(mrb, mrb->task.scheduler_hook_ud);
  }
  t = q_ready_;

  /* No task ready */
  if (!t) {
    /* Task-scheduled GC, single-step variant. Unlike mrb_task_run we cannot
       drain GC in a loop here: this call must stay non-blocking so the host
       event loop keeps spinning, so advance the collector by exactly one unit
       and return. Returning true (progress made) rather than nil tells a host
       that branches on the result to pump again promptly; nil is reserved for
       "truly idle", so GC never stalls because the host backed off to a long
       sleep. Hosts that ignore the result (e.g. a fixed timer) still advance
       GC one step per tick. No-op unless GC.scheduler_driven is on. */
    if (mrb_gc_scheduler_pending(mrb)) {
      mrb_gc_step(mrb);
      /* q_ready_ is mutated by the mrb_tick IRQ; read it under the
         scheduler-IRQ exclusion to get a defined, non-cached load
         (see the matching comment in task_run_body). */
      mrb_task_excl_enter(mrb);
      mrb_bool delayed = (q_ready_ != NULL);
      mrb_task_excl_exit(mrb);
      mrb_gc_scheduler_jitter(mrb, delayed);
      return mrb_true_value();
    }
    return mrb_nil_value();
  }

  /* Safety check - don't execute terminated tasks */
  if (task_cleanup_if_stopped(mrb, t)) {
    return mrb_true_value();
  }

  /* Execute task using core logic */
  execute_task(mrb, t);

  /* Move to end of ready queue if still ready (round-robin) */
  if (t->status == MRB_TASK_STATUS_READY) {
    task_change_state(mrb, t, MRB_TASK_STATUS_READY);
  }

  /* Run incremental GC if active */
  if (mrb->gc.state != MRB_GC_STATE_ROOT) {
    mrb_incremental_gc(mrb);
  }

  if (t->status == MRB_TASK_STATUS_DORMANT) {
    return t->result;
  }

  return mrb_true_value();
}

/*
 * Sleep operations
 */

static void
sleep_us_impl(mrb_state *mrb, uint32_t usec)
{
  mrb_task *t;

  /* Check if we're in a task context */
  if (mrb->c == mrb->root_c) {
    /* Not in task context - sleep in real wall-clock time using HAL */
    mrb_hal_task_sleep_us(mrb, usec);
    /* Clear switching flag - we're in root context, not switching to a task */
    switching_ = FALSE;
    return;
  }

  mrb_task_raise_at_wait(mrb, mrb_task_running(mrb));

  /* Across a C function the task cannot be parked: fall back to a blocking
     sleep without a context switch. */
  if (mrb_task_across_c_boundary(mrb)) {
    mrb_hal_task_sleep_us(mrb, usec);
    switching_ = FALSE;
    return;
  }

  /* A synchronous execution (mrb_execute_proc_synchronously) runs its
     temporary task with no scheduler to hand the CPU to, so parking that
     task here would leave nothing to resume it. Same rule as the other
     asynchronous Task APIs. */
  task_check_scheduler_lock(mrb);

  /* In task context - get current running task */
  t = mrb_task_running(mrb);

  mrb_task_excl_enter(mrb);

  /* Remove from ready queue */
  mrb_task_q_delete(mrb, t);

  /* Move to waiting queue */
  t->status = MRB_TASK_STATUS_WAITING;
  t->reason = MRB_TASK_REASON_SLEEP;
  t->wait.wakeup_tick = mrb_task_normalize_wakeup(tick_ + usec_to_ticks(usec));

  /* Update next wakeup time if this task wakes earlier.
   *
   * When wakeup_tick_ is UINT32_MAX (no prior sleepers), the
   * unsigned subtraction wraps to a small positive value and the
   * int32_t cast stays non-negative, so the update is skipped and
   * the global stays stale until the next mrb_tick self-heals it.
   * Handle the sentinel explicitly so tickless HALs that read this
   * field get a consistent value as soon as the sleeper is
   * installed. */
  if (wakeup_tick_ == UINT32_MAX ||
      (int32_t)(t->wait.wakeup_tick - wakeup_tick_) < 0) {
    wakeup_tick_ = t->wait.wakeup_tick;
  }
  mrb_task_q_insert(mrb, t);

  mrb_task_excl_exit(mrb);

  /* Trigger context switch */
  switching_ = TRUE;
}

static void
sleep_ms_impl(mrb_state *mrb, uint32_t ms)
{
  sleep_us_impl(mrb, ms * 1000);
}

static mrb_value
mrb_f_sleep(mrb_state *mrb, mrb_value self)
{
#ifndef MRB_NO_FLOAT
  mrb_float sec = 0;
  mrb_int n = mrb_get_args(mrb, "|f", &sec);
#else
  mrb_int sec = 0;
  mrb_int n = mrb_get_args(mrb, "|i", &sec);
#endif

  if (n == 0) {
    /* No argument - suspend indefinitely */
    if (mrb->c == mrb->root_c) {
      /* Root context has no task to suspend */
      return mrb_nil_value();
    }
    if (mrb_task_across_c_boundary(mrb)) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "can't sleep across C function boundary");
    }
    /* See sleep_us_impl: never park the temporary task of a synchronous
       execution. */
    task_check_scheduler_lock(mrb);
    mrb_task *t = mrb_task_running(mrb);
    mrb_task_raise_at_wait(mrb, t);
    mrb_task_excl_enter(mrb);
    mrb_task_q_delete(mrb, t);
    t->status = MRB_TASK_STATUS_SUSPENDED;
    mrb_task_q_insert(mrb, t);
    mrb_task_excl_exit(mrb);
    switching_ = TRUE;
    return mrb_nil_value();
  }

  if (sec < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "time interval must be positive");
  }

  /* The wait reaches sleep_ms_impl() as milliseconds, is multiplied to
     microseconds in a uint32_t there, and is then handed to the HAL as an
     mrb_int, which a narrow one cannot hold past its own maximum and answers
     by not sleeping at all. The smaller of those two is the longest wait
     that can be named: some 71 minutes where mrb_int is 64 bits, some 35
     where it is 32. A longer one is given that, which is also what keeps the
     conversion below defined, `sec * 1000` being a signed multiplication
     that overflows without Float and a product no mrb_int can hold with
     one. */
#if MRB_INT_MAX < UINT32_MAX
  const mrb_int sec_max = MRB_INT_MAX / 1000000;
#else
  const mrb_int sec_max = (mrb_int)(UINT32_MAX / 1000000);
#endif
  mrb_int ms = sec > sec_max ? sec_max * 1000 : (mrb_int)(sec * 1000);
  sleep_ms_impl(mrb, (uint32_t)ms);

  /* The seconds waited, which is what the cap leaves of the seconds asked
     for; casting `sec` itself is the second value a Float too wide for an
     mrb_int has nowhere to go. */
  return mrb_fixnum_value(ms / 1000);
}

static mrb_value
mrb_f_sleep_ms(mrb_state *mrb, mrb_value self)
{
  mrb_int ms;

  mrb_get_args(mrb, "i", &ms);

  if (ms < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "time interval must be positive");
  }

  sleep_ms_impl(mrb, (uint32_t)ms);

  return mrb_nil_value();
}

static mrb_value
mrb_f_usleep(mrb_state *mrb, mrb_value self)
{
  mrb_int usec;

  mrb_get_args(mrb, "i", &usec);

  if (usec < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "time interval must be positive");
  }

  sleep_us_impl(mrb, (uint32_t)usec);

  return mrb_fixnum_value(usec);
}

/* Common task creation logic shared by Task.new and mrb_create_task */
static mrb_task*
task_create_common(mrb_state *mrb, const struct RProc *proc,
                   mrb_value name, uint8_t priority)
{
  mrb_task *t = task_alloc(mrb);
  t->priority = priority;
  t->status = MRB_TASK_STATUS_READY;
  t->reason = MRB_TASK_REASON_NONE;
  t->name = name;

  mrb_value task_obj = mrb_obj_value(mrb_data_object_alloc(mrb, mrb->task.task_class,
                                                           t, &mrb_task_type));
  t->self = task_obj;
  mrb_gc_register(mrb, task_obj);
  task_init_context(mrb, t, proc);

  mrb_task_excl_enter(mrb);
  mrb_task_q_insert(mrb, t);
  mrb_task_excl_exit(mrb);
  MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_CREATE);

  if (q_ready_ && q_ready_->status == MRB_TASK_STATUS_RUNNING) {
    if (t->priority < q_ready_->priority) {
      switching_ = TRUE;
    }
  }

  return t;
}

/*
 * Task class methods
 */

static mrb_value
mrb_task_s_new(mrb_state *mrb, mrb_value self)
{
  mrb_value blk;
  mrb_value name_val = mrb_nil_value();
  mrb_int priority = 128;  /* Default middle priority */
  mrb_value kw_values[2] = {mrb_undef_value(), mrb_undef_value()};
  mrb_sym kw_names[2] = {MRB_SYM(name), MRB_SYM(priority)};
  const mrb_kwargs kwargs = {
    2, 0, kw_names, kw_values, NULL
  };

  /* Get block and optional keyword arguments */
  mrb_get_args(mrb, "&:", &blk, &kwargs);

  if (mrb_nil_p(blk)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "tried to create task without a block");
  }

  const struct RProc *proc = mrb_proc_ptr(blk);

  /* Parse keyword arguments */
  if (!mrb_undef_p(kw_values[0])) {
    if (!mrb_string_p(kw_values[0])) {
      mrb_raise(mrb, E_TYPE_ERROR, "name must be a String");
    }
    name_val = kw_values[0];
  }
  if (!mrb_undef_p(kw_values[1])) {
    if (!mrb_integer_p(kw_values[1])) {
      mrb_raise(mrb, E_TYPE_ERROR, "priority must be an Integer");
    }
    priority = mrb_integer(kw_values[1]);
    if (priority < 0 || priority > 255) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "priority must be 0-255");
    }
  }

  mrb_task *t = task_create_common(mrb, proc, name_val, (uint8_t)priority);
  return t->self;
}

static mrb_value
mrb_task_s_current(mrb_state *mrb, mrb_value self)
{
  /* The root context, or a fiber resumed from it, is the main task's */
  mrb_task *running = mrb_task_running(mrb);
  if (!running) {
    /* Return main task wrapper (lazy-allocate if needed) */
    if (!mrb->task.main_task) {
      struct RClass *task_class = mrb_class_ptr(self);
      struct RData *data = mrb_data_object_alloc(mrb, task_class, NULL, &mrb_task_type);
      mrb_task *t = (mrb_task*)mrb_calloc(mrb, 1, sizeof(mrb_task));

      /* Initialize as main task - special status that's never scheduled */
      t->priority = 0;
      t->status = MRB_TASK_STATUS_RUNNING;  /* Always running */
      t->name = mrb_str_new_cstr(mrb, "main");
      t->self = mrb_obj_value(data);
      data->data = t;
      data->type = &mrb_task_type;

      /* Register for GC protection */
      mrb_gc_register(mrb, t->self);

      /* Note: t->c is not used - root context is in mrb->root_c */
      mrb->task.main_task = t;
    }
    return mrb->task.main_task->self;
  }

  return running->self;
}

static mrb_value
mrb_task_s_list(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_new(mrb);

  /* Iterate all queues and collect tasks */
  for (int i = 0; i < MRB_NUM_TASK_QUEUE; i++) {
    mrb_task *t = mrb->task.queues[i];
    while (t != NULL) {
      mrb_ary_push(mrb, ary, t->self);
      t = t->next;
    }
  }

  return ary;
}

/*
 * Run one task iteration - helper for Task.pass from root context
 * Waits for ready tasks if needed (cooperative yielding)
 */
static void
task_run_one_iteration(mrb_state *mrb)
{
  mrb_task *t;

  /* Scheduler servicing point (see task_run_body) */
  if (mrb->task.scheduler_hook) {
    mrb->task.scheduler_hook(mrb, mrb->task.scheduler_hook_ud);
  }
  t = q_ready_;

  /* No ready task - just return (sleep from root provides delays) */
  if (!t) {
    return;
  }

  /* Skip terminated tasks */
  if (task_cleanup_if_stopped(mrb, t)) {
    return;
  }

  /* Execute ready task */
  execute_task(mrb, t);
}

static mrb_value
mrb_task_s_pass(mrb_state *mrb, mrb_value self)
{
  if (mrb->c == mrb->root_c) {
    /* Called from root context - run one task iteration */
    task_run_one_iteration(mrb);
  }
  else {
    /* Across a C function there is no frame to come back to from the
       scheduler. */
    if (mrb_task_across_c_boundary(mrb)) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "can't pass across C function boundary");
    }

    /* In task context - trigger context switch */
    switching_ = TRUE;
  }

  return mrb_nil_value();
}

/* Helper to build statistics for a task queue */
static mrb_value
mrb_stat_sub(mrb_state *mrb, mrb_task *queue)
{
  mrb_value stat = mrb_hash_new(mrb);
  mrb_value tasks = mrb_ary_new(mrb);
  mrb_task *curr = queue;
  int count = 0;

  /* Walk the queue and collect task objects */
  while (curr) {
    count++;
    mrb_ary_push(mrb, tasks, curr->self);
    curr = curr->next;
  }

  /* Build statistics hash */
  mrb_hash_set(mrb, stat, mrb_symbol_value(MRB_SYM(count)), mrb_fixnum_value(count));
  mrb_hash_set(mrb, stat, mrb_symbol_value(MRB_SYM(tasks)), tasks);

  return stat;
}

/* Body of Task.stat, run inside the exclusion. It allocates, and an
   allocation that fails raises, so mrb_task_s_stat() leaves the exclusion
   through MRB_ENSURE; a leaked one would stop the tick for good. */
static mrb_value
task_stat_body(mrb_state *mrb, void *ud)
{
  mrb_value data = *(mrb_value*)ud;

  /* Add global scheduler state */
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(tick)), mrb_fixnum_value(tick_));
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(wakeup_tick)), mrb_fixnum_value(wakeup_tick_));

  /* Add statistics for each queue */
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(dormant)), mrb_stat_sub(mrb, q_dormant_));
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(ready)), mrb_stat_sub(mrb, q_ready_));
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(waiting)), mrb_stat_sub(mrb, q_waiting_));
  mrb_hash_set(mrb, data, mrb_symbol_value(MRB_SYM(suspended)), mrb_stat_sub(mrb, q_suspended_));

  return data;
}

static mrb_value
mrb_task_s_stat(mrb_state *mrb, mrb_value self)
{
  mrb_value data = mrb_hash_new(mrb);
  mrb_value result;

  mrb_task_excl_enter(mrb);
  MRB_ENSURE(mrb, result, task_stat_body, &data) {
    mrb_task_excl_exit(mrb);
  }

  return result;
}

static mrb_value
mrb_task_s_run(mrb_state *mrb, mrb_value self)
{
  return mrb_task_run(mrb);
}

static mrb_value
mrb_task_s_get(mrb_state *mrb, mrb_value self)
{
  mrb_value name;

  mrb_get_args(mrb, "S", &name);

  /* Search all queues for task with matching name. Compare bytes in C:
     Task#name= takes any object, and an `==` dispatched from here could
     close or relink the task under the walk. */
  for (int i = 0; i < MRB_NUM_TASK_QUEUE; i++) {
    mrb_task *t = mrb->task.queues[i];
    while (t != NULL) {
      if (mrb_string_p(t->name) && mrb_str_equal(mrb, t->name, name)) {
        return t->self;
      }
      t = t->next;
    }
  }

  return mrb_nil_value();
}

/*
 * Task instance methods
 */

MRB_API mrb_value
mrb_task_status(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);

  /* Return status as symbol matching original implementation */
  return mrb_symbol_value(
    (t->status == MRB_TASK_STATUS_RUNNING)   ? MRB_SYM(RUNNING)   :
    (t->status == MRB_TASK_STATUS_READY)     ? MRB_SYM(READY)     :
    (t->status == MRB_TASK_STATUS_WAITING)   ? MRB_SYM(WAITING)   :
    (t->status == MRB_TASK_STATUS_SUSPENDED) ? MRB_SYM(SUSPENDED) :
    (t->status == MRB_TASK_STATUS_DORMANT)   ? MRB_SYM(DORMANT)   :
                                               MRB_SYM(UNKNOWN));
}

static mrb_value
mrb_task_inspect(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;
  char buf[256];
  const char *name_str;
  const char *status_str;

  TASK_GET_PTR_OR_RAISE(t, self);

  /* Get status string directly from task status field */
  switch (t->status) {
    case MRB_TASK_STATUS_RUNNING:
      status_str = "RUNNING";
      break;
    case MRB_TASK_STATUS_READY:
      status_str = "READY";
      break;
    case MRB_TASK_STATUS_WAITING:
      status_str = "WAITING";
      break;
    case MRB_TASK_STATUS_SUSPENDED:
      status_str = "SUSPENDED";
      break;
    case MRB_TASK_STATUS_DORMANT:
      status_str = "DORMANT";
      break;
    default:
      status_str = "UNKNOWN";
      break;
  }

  /* Get name as C string - avoid mrb_funcall to prevent VM state issues */
  if (mrb_string_p(t->name)) {
    name_str = RSTRING_PTR(t->name);
  }
  else if (mrb_symbol_p(t->name)) {
    name_str = mrb_sym_name(mrb, mrb_symbol(t->name));
  }
  else {
    /* Treat nil, undef, or any other type as unnamed */
    name_str = "(unnamed)";
  }

  /* Format: #<Task:0x12345678 name:STATUS> */
  snprintf(buf, sizeof(buf), "#<Task:%p %s:%s>",
           (void *)t,
           name_str,
           status_str);

  return mrb_str_new_cstr(mrb, buf);
}

static mrb_value
mrb_task_name(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);

  /* Return "(noname)" if name is not set */
  if (mrb_nil_p(t->name)) {
    return mrb_str_new_lit(mrb, "(noname)");
  }

  return t->name;
}

static mrb_value
mrb_task_set_name(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;
  mrb_value name;

  TASK_GET_PTR_OR_RAISE(t, self);

  mrb_get_args(mrb, "o", &name);
  t->name = name;

  return name;
}

static mrb_value
mrb_task_priority(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);

  return mrb_fixnum_value(t->priority);
}

static mrb_value
mrb_task_set_priority(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;
  mrb_int priority;

  TASK_GET_PTR_OR_RAISE(t, self);

  mrb_get_args(mrb, "i", &priority);

  if (priority < 0 || priority > 255) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "priority must be 0-255");
  }

  mrb_task_excl_enter(mrb);
  t->priority = (uint8_t)priority;

  /* Re-sort in queue if task is ready */
  if (t->status == MRB_TASK_STATUS_READY || t->status == MRB_TASK_STATUS_RUNNING) {
    mrb_task_q_delete(mrb, t);
    mrb_task_q_insert(mrb, t);
  }
  mrb_task_excl_exit(mrb);

  return mrb_fixnum_value(priority);
}

/*
 * Forward declarations for internal functions
 */
static void suspend_task_internal(mrb_state *mrb, mrb_task *t);
static void resume_task_internal(mrb_state *mrb, mrb_task *t);
static void terminate_task_internal(mrb_state *mrb, mrb_task *t);

static mrb_value
mrb_task_suspend(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);
  task_check_scheduler_lock(mrb);

  suspend_task_internal(mrb, t);
  return self;
}

static mrb_value
mrb_task_resume(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);
  task_check_scheduler_lock(mrb);

  resume_task_internal(mrb, t);
  return self;
}

void
mrb_task_raise_at_wait(mrb_state *mrb, mrb_task *t)
{
  if (t && t->raise && t->raise_mode != MRB_TASK_RAISE_NEVER) {
    struct RObject *exc = t->raise;
    t->raise = NULL;
    mrb_exc_raise(mrb, mrb_obj_value(exc));
  }
}

uint8_t
mrb_task_set_raise_mode(mrb_state *mrb, mrb_task *t, uint8_t mode)
{
  uint8_t old = t->raise_mode;
  t->raise_mode = mode;
  /* a held raise now free to come is taken at the next switch */
  if (t->raise && mode == MRB_TASK_RAISE_IMMEDIATE) switching_ = TRUE;
  return old;
}

/*
 * Task#raise: raise an exception in the task, where it stopped. A task
 * that waits (a sleep, a join, a queue) or is suspended is made ready to
 * take it; the rescue and ensure clauses around the place it stopped run
 * as for an exception raised there. Its raise mode (Task.__raise_mode=) can
 * hold the exception back until it waits, or until the mode changes.
 */
static mrb_value
mrb_task_raise(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;
  mrb_value exc = mrb_obj_value(E_RUNTIME_ERROR);
  mrb_value mesg = mrb_undef_value();

  TASK_GET_PTR_OR_RAISE(t, self);
  if (mrb_get_args(mrb, "|oo", &exc, &mesg) == 0) {
    mesg = mrb_str_new_lit(mrb, "unhandled exception");
  }
  exc = mrb_make_exception(mrb, exc, mesg);
  /* making the exception runs its #initialize, which can close the task:
     take the pointer again rather than trust the one fetched before */
  TASK_GET_PTR_OR_RAISE(t, self);
  if (t->status == MRB_TASK_STATUS_DORMANT) return mrb_nil_value();
  if (t == mrb_task_running(mrb)) {
    if (t->raise_mode == MRB_TASK_RAISE_IMMEDIATE) mrb_exc_raise(mrb, exc);
    t->raise = mrb_obj_ptr(exc);
    return self;
  }
  task_check_scheduler_lock(mrb);

  t->raise = mrb_obj_ptr(exc);
  if ((t->status == MRB_TASK_STATUS_WAITING || t->status == MRB_TASK_STATUS_SUSPENDED) &&
      t->raise_mode != MRB_TASK_RAISE_NEVER) {
    t->raise_woken = TRUE;
    if (t->reason == MRB_TASK_REASON_QUEUE) {
      t->wait.queue.target = NULL;
      t->wait.queue.wakeup_tick = UINT32_MAX;
    }
    t->reason = MRB_TASK_REASON_NONE;
    task_change_state(mrb, t, MRB_TASK_STATUS_READY);
    MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);
  }
  return self;
}

/*
 * Task.__raise_mode -> the raise mode of the current task, nil on the root
 * context. Task.__raise_mode = mode sets it (a no-op on the root context).
 * The modes are those of CRuby's Thread.handle_interrupt: 0 immediate, 1 on
 * blocking (a Task#raise waits for the task to wait), 2 never.
 */
static mrb_value
mrb_task_s_raise_mode(mrb_state *mrb, mrb_value self)
{
  mrb_task *t = mrb_task_running(mrb);
  return t ? mrb_fixnum_value(t->raise_mode) : mrb_nil_value();
}

static mrb_value
mrb_task_s_set_raise_mode(mrb_state *mrb, mrb_value self)
{
  mrb_int mode;
  mrb_get_args(mrb, "i", &mode);
  if (mode < MRB_TASK_RAISE_IMMEDIATE || MRB_TASK_RAISE_NEVER < mode) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid raise mode %i", mode);
  }
  mrb_task *t = mrb_task_running(mrb);
  if (t) mrb_task_set_raise_mode(mrb, t, (uint8_t)mode);
  return mrb_fixnum_value(mode);
}

static mrb_value
mrb_task_terminate(mrb_state *mrb, mrb_value self)
{
  mrb_task *t;

  TASK_GET_PTR_OR_RAISE(t, self);
  task_check_scheduler_lock(mrb);

  terminate_task_internal(mrb, t);
  return self;
}

static mrb_value
mrb_task_close(mrb_state *mrb, mrb_value self)
{
  mrb_close_task(mrb, self);
  return mrb_nil_value();
}

static mrb_value
mrb_task_join(mrb_state *mrb, mrb_value self)
{
  mrb_task *t, *current;

  TASK_GET_PTR_OR_RAISE(t, self);

  /* Get current task using pointer arithmetic */
  if (mrb->c == mrb->root_c) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "join can only be called from running task");
  }
  current = mrb_task_running(mrb);

  /* Can't join self */
  if (t == current) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "can't join self");
  }

  /* If task is already dormant, return immediately */
  if (t->status == MRB_TASK_STATUS_DORMANT) {
    return t->result;
  }

  /* Check for C function boundary - cannot do cooperative context switch.
     Without this, join parks the task and sets the switch flag, but the
     C caller runs on; the switch happens only when control returns to
     the VM, so the statement after join runs before the target ends. */
  if (mrb_task_across_c_boundary(mrb)) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "can't join across C function boundary");
  }

  /* See sleep_us_impl: never park the temporary task of a synchronous
     execution. */
  task_check_scheduler_lock(mrb);

  mrb_task_raise_at_wait(mrb, current);

  /* Wait for task to complete */
  mrb_task_excl_enter(mrb);
  mrb_task_q_delete(mrb, current);
  current->status = MRB_TASK_STATUS_WAITING;
  current->reason = MRB_TASK_REASON_JOIN;
  current->wait.join = t;
  mrb_task_q_insert(mrb, current);
  mrb_task_excl_exit(mrb);

  /* Trigger context switch */
  switching_ = TRUE;

  return t->result;
}

/*
 * Synchronous execution
 */

/* Execute a proc synchronously without context switching
 *
 * This function creates a temporary task, executes it to completion,
 * and returns the result. The scheduler_lock prevents any asynchronous
 * task operations during execution.
 */
MRB_API mrb_value
mrb_execute_proc_synchronously(mrb_state *mrb, mrb_value proc_val, mrb_int argc, const mrb_value *argv)
{
  struct RProc *proc = mrb_proc_ptr(proc_val);
  int ai = mrb_gc_arena_save(mrb);

  /*
   * argc/argv are reserved for future use (e.g., passing arguments to
   * event handlers or callback functions). Currently all callers pass
   * 0 and NULL.
   */
  (void)argc;
  (void)argv;

  /* 1. Lock scheduler and save context */
  if (mrb->task.scheduler_lock >= MRB_TASK_SCHEDULER_LOCK_MAX) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "scheduler lock overflow");
  }
  mrb->task.scheduler_lock++;
  struct mrb_context *original_c = mrb->c;

  /* 2. Create a temporary task */
  mrb_task *t = task_alloc(mrb);
  t->priority = 0;  /* Highest priority */
  t->status = MRB_TASK_STATUS_DORMANT;
  t->reason = MRB_TASK_REASON_NONE;
  t->name = mrb_str_new_lit(mrb, "(sync)");

  /* Initialize task context */
  task_init_context(mrb, t, proc);

  /* Create wrapper object (not registered with GC as we'll free it manually) */
  mrb_value task_obj = mrb_obj_value(mrb_data_object_alloc(mrb, mrb->task.task_class, t, &mrb_task_type));
  t->self = task_obj;

  /* 3. Move task from DORMANT to READY */
  mrb_task_excl_enter(mrb);
  t->status = MRB_TASK_STATUS_READY;
  mrb_task_q_insert(mrb, t);
  mrb_task_excl_exit(mrb);

  /* 4. Execute the task in a dedicated loop (no context switching) */
  t->status = MRB_TASK_STATUS_RUNNING;
  t->c.prev = mrb->c;
  /* As in execute_task(): tells mrb_vm_exec() this context is driven from
     C, so an unhandled exception terminates it and returns instead of
     re-raising into the previous context. */
  t->c.vmexec = TRUE;
  mrb->c = &t->c;

  /* A pending switch request belongs to the scheduler, not to this loop.
     mrb_vm_exec() honors task.switching on entry by returning
     early (RETURN_IF_TASK_STOPPED), so with the flag left set it would
     return before executing a single instruction and the loop below
     would spin forever. Park the request while the temporary task runs
     and hand it back afterwards. */
  mrb_bool saved_switching = switching_;
  switching_ = FALSE;

  /* An exception the proc does not handle must come back here as a value,
     the way execute_task_vm() arranges for scheduled tasks. Without the
     flag mrb_vm_exec() longjmps to the caller's jmpbuf (when one exists)
     straight past the teardown below, leaving the temporary task queued
     with a freed stack, mrb->c pointing at it and the scheduler locked. */
  mrb_bool saved_exception_as_result = mrb->task.exception_as_result;
  mrb->task.exception_as_result = TRUE;

  while (t->c.status != MRB_TASK_STOPPED) {
    t->result = mrb_vm_exec(mrb, mrb->c->ci->proc, mrb->c->ci->pc);
    if (t->c.status == MRB_TASK_STOPPED) break;

    /* Early return without termination: a switch was requested from
       inside the synchronous code (a tick IRQ expiring the timeslice, a
       Task API that raised the flag, ...). The temporary task must keep
       the CPU, so a request that left it runnable is simply dropped.
       One that parked it (sleep, a suspend from a C extension) cannot be
       honored here: there is no scheduler to hand the CPU to, so end the
       execution with an error instead of spinning. */
    if (t->status == MRB_TASK_STATUS_RUNNING) {
      switching_ = FALSE;
      continue;
    }
    mrb->exc = mrb_obj_ptr(mrb_exc_new_lit(mrb, E_RUNTIME_ERROR,
      "Cannot suspend the current task during synchronous execution"));
    t->c.status = MRB_TASK_STOPPED;
    break;
  }
  mrb->task.exception_as_result = saved_exception_as_result;
  t->c.vmexec = FALSE;
  t->c.prev = NULL;

  /* If there's an unhandled exception after VM stops, save it as result */
  if (mrb->exc) {
    t->result = mrb_obj_value(mrb->exc);
  }

  /* 5. Get result and clean up */
  mrb_value result = t->result;
  if (mrb_obj_ptr(result) == mrb->exc) {
    mrb->exc = NULL;  /* Clear exception */
  }
  /* From here on the task is unlinked, its context is STOPPED and (for an
   * exception result) mrb->exc is cleared, so nothing the GC walks refers
   * to the result any more. task_unshare_envs() below allocates and can
   * therefore run a GC cycle: protect the result before that point, not
   * after the teardown. */
  mrb_gc_protect(mrb, result);

  /* 6. Free the temporary task's resources */
  mrb_task_excl_enter(mrb);
  mrb_task_q_delete(mrb, t);
  mrb_task_excl_exit(mrb);

  /* Prevent double-free: clear Data object's type before freeing task */
  DATA_TYPE(task_obj) = NULL;

  /* Free context resources directly (bypass GC since we own this task) */
  task_release_fiber(&t->c);
  task_unshare_envs(mrb, &t->c);
  if (t->c.stbase) {
    mrb_free(mrb, t->c.stbase);
    t->c.stbase = NULL;
  }
  if (t->c.cibase) {
    mrb_free(mrb, t->c.cibase);
    t->c.cibase = NULL;
  }
  mrb_free(mrb, t->c.svars);
  t->c.svars = NULL;
  mrb_free(mrb, t);

  /* 7. Restore context and unlock */
  mrb->c = original_c;
  mrb->task.scheduler_lock--;
  switching_ = saved_switching;

  mrb_gc_arena_restore(mrb, ai);
  mrb_gc_protect(mrb, result);

  return result;
}

/*
 * Task.tick class method
 */
static mrb_value
mrb_task_s_tick(mrb_state *mrb, mrb_value self)
{
  return mrb_int_value(mrb, tick_ * MRB_TICK_UNIT);
}

/*
 * Create a task from a proc
 * This is called from mrc_create_task() in mrc_utils.c
 */
MRB_API mrb_value
mrb_create_task(mrb_state *mrb, struct RProc *proc, mrb_value name, mrb_value priority, mrb_value top_self)
{
  task_check_scheduler_lock(mrb);

  /* Validate/default priority */
  mrb_int prio = 128;  /* Default priority */
  if (!mrb_nil_p(priority)) {
    if (!mrb_integer_p(priority)) {
      mrb_raise(mrb, E_TYPE_ERROR, "priority must be an Integer");
    }
    prio = mrb_integer(priority);
    if (prio < 0 || prio > 255) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "priority must be 0-255");
    }
  }

  /* Validate/default name */
  mrb_value name_val = mrb_nil_p(name) ? mrb_str_new_lit(mrb, "(noname)") : name;

  mrb_task *t = task_create_common(mrb, proc, name_val, (uint8_t)prio);

  /* Set top_self if provided */
  if (!mrb_nil_p(top_self)) {
    t->c.ci->stack[0] = top_self;
  }

  return t->self;
}

/*
 * Internal: Suspend a task (no validation, no scheduler_lock check)
 */
static void
suspend_task_internal(mrb_state *mrb, mrb_task *t)
{
  /*
   * WAITING task should also be suspended:
   *   Suspend trigger may occur while the task is sleeping (WAITING).
   * DORMANT task should also be suspended:
   *   e.g., IRB in PicoRuby suspends a DORMANT task to use it again.
   */
  if (t->status == MRB_TASK_STATUS_SUSPENDED) return;

  /*
   * Determine if context switch is needed BEFORE changing state.
   * Context switch is needed when suspending a RUNNING task or
   * the current ready task.
   */
  mrb_bool need_switch = (t == q_ready_ || t->status == MRB_TASK_STATUS_RUNNING);

  task_change_state(mrb, t, MRB_TASK_STATUS_SUSPENDED);
  MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);

  if (need_switch) {
    switching_ = TRUE;
  }
}

/*
 * Suspend a task
 */
MRB_API void
mrb_suspend_task(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  suspend_task_internal(mrb, t);
}

/*
 * Internal: Resume a task (no validation, no scheduler_lock check)
 */
static void
resume_task_internal(mrb_state *mrb, mrb_task *t)
{
  if (t->status != MRB_TASK_STATUS_SUSPENDED) return;

  /* Determine target state based on reason */
  uint8_t target_status = (t->reason == MRB_TASK_REASON_NONE) ?
                          MRB_TASK_STATUS_READY : MRB_TASK_STATUS_WAITING;

  task_change_state(mrb, t, target_status);
  MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);

  /* Trigger context switch if resumed task has higher priority */
  if (target_status == MRB_TASK_STATUS_READY && q_ready_ &&
      q_ready_->status == MRB_TASK_STATUS_RUNNING) {
    if (t->priority < q_ready_->priority) {
      switching_ = TRUE;
    }
  }

  /* Update wakeup_tick if task has sleep reason.
   *
   * Two fixes here vs the original:
   *   - The UINT32_MAX sentinel case (see comments in
   *     sleep_us_impl).
   *   - The read-modify-write on wakeup_tick_ races with
   *     mrb_tick, which also rewrites this field. sleep_us_impl
   *     already wraps its update in the IRQ pair; we need the
   *     same here to match the locking discipline. */
  if (t->reason == MRB_TASK_REASON_SLEEP ||
      (t->reason == MRB_TASK_REASON_QUEUE &&
       t->wait.queue.wakeup_tick != UINT32_MAX)) {
    uint32_t task_wakeup = t->reason == MRB_TASK_REASON_SLEEP ?
                           t->wait.wakeup_tick : t->wait.queue.wakeup_tick;
    mrb_task_excl_enter(mrb);
    if (wakeup_tick_ == UINT32_MAX ||
        (int32_t)(task_wakeup - wakeup_tick_) < 0) {
      wakeup_tick_ = task_wakeup;
    }
    mrb_task_excl_exit(mrb);
  }
}

/*
 * Resume a task
 */
MRB_API void
mrb_resume_task(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  resume_task_internal(mrb, t);
}

/*
 * Internal: Terminate a task (no validation, no scheduler_lock check)
 */
static void
terminate_task_internal(mrb_state *mrb, mrb_task *t)
{
  if (t->status == MRB_TASK_STATUS_DORMANT) return;

  mrb_bool was_running = (t->status == MRB_TASK_STATUS_RUNNING);

  task_abandon_fibers(mrb, t);

  mrb_task_excl_enter(mrb);
  mrb_task_q_delete(mrb, t);
  t->status = MRB_TASK_STATUS_DORMANT;
  t->c.status = MRB_TASK_STOPPED;
  mrb_task_q_insert(mrb, t);
  mrb_task_excl_exit(mrb);
  MRB_TASK_TRACE(mrb, t, MRB_TASK_TRACE_STATE);

  wake_up_join_waiters(mrb, t);

  /* If terminating self, trigger context switch */
  if (was_running) {
    switching_ = TRUE;
  }
}

/*
 * Terminate a task
 */
MRB_API void
mrb_terminate_task(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  terminate_task_internal(mrb, t);
}

MRB_API void
mrb_close_task(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  if (t == mrb->task.main_task ||
      (mrb->c != mrb->root_c && t == mrb_task_running(mrb))) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "can't close current task");
  }

  terminate_task_internal(mrb, t);
  mrb_task_excl_enter(mrb);
  mrb_task_q_delete(mrb, t);
  mrb_task_excl_exit(mrb);

  DATA_PTR(task) = NULL;
  task_unshare_envs(mrb, &t->c);
  mrb_task_free(mrb, t);
}

/*
 * Stop a task (mark as stopped but don't move to dormant)
 */
MRB_API mrb_bool
mrb_stop_task(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return FALSE;

  if (t->c.status == MRB_TASK_STOPPED) {
    return FALSE;  /* Already stopped */
  }
  t->c.status = MRB_TASK_STOPPED;
  return TRUE;
}

/*
 * Get task result value
 */
MRB_API mrb_value
mrb_task_value(mrb_state *mrb, mrb_value task)
{
  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return mrb_nil_value();

  return t->result;
}

/*
 * Initialize task context with a new proc
 */
MRB_API void
mrb_task_init_context(mrb_state *mrb, mrb_value task, struct RProc *proc)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  struct mrb_context *c = &t->c;

  /* Cleanup existing context if any */
  task_abandon_fibers(mrb, t);
  task_release_fiber(c);
  task_unshare_envs(mrb, c);
  if (c->stbase) {
    mrb_free(mrb, c->stbase);
    c->stbase = NULL;
  }
  if (c->cibase) {
    mrb_free(mrb, c->cibase);
    c->cibase = NULL;
  }
  mrb_free(mrb, c->svars);
  c->svars = NULL;
  c->errinfo = NULL;

  /* Re-initialize context */
  task_init_context(mrb, t, proc);
}

/*
 * Reset task context to initial state
 */
MRB_API void
mrb_task_reset_context(mrb_state *mrb, mrb_value task)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  struct mrb_context *c = &t->c;
  task_abandon_fibers(mrb, t);
  c->ci = c->cibase;
  c->status = MRB_TASK_CREATED;
  c->errinfo = NULL;
  if (c->ci) {
    mrb_vm_ci_target_class_set(c->ci, mrb->object_class);
    /* the special variables of the previous run die with it: the next
       body starts with `$~` unset, as a fresh task's does */
    mrb_ci_svar_set(mrb, c, c->ci, NULL);
  }
}

/*
 * Set proc for task
 */
/* Body of the stack growth in mrb_task_proc_set(): mrb->c already points at
   the task's context, and the caller's is kept so MRB_ENSURE can put it back
   whether the extend returns or raises. */
struct task_stack_grow_ctx {
  mrb_int need;
  struct mrb_context *prev_c;
};

static mrb_value
task_stack_grow_body(mrb_state *mrb, void *data)
{
  struct task_stack_grow_ctx *ctx = (struct task_stack_grow_ctx*)data;
  mrb_stack_extend(mrb, ctx->need);
  return mrb_nil_value();
}

MRB_API void
mrb_task_proc_set(mrb_state *mrb, mrb_value task, struct RProc *proc)
{
  task_check_scheduler_lock(mrb);

  mrb_task *t = (mrb_task*)mrb_data_check_get_ptr(mrb, task, &mrb_task_type);
  if (!t) return;

  struct mrb_context *c = &t->c;

  /* Follow the alias chain to the actual target proc, just like
   * mrb_proc_arity() and mrb_proc_eql() do. body.irep holds an mrb_sym
   * on an alias proc and a C function on a cfunc proc, so reading it
   * there is invalid. Furthermore, CI_PROC_SET refuses alias procs.
   * Thus, resolve the alias before sizing and installing the proc. */
  const struct RProc *rp = proc;
  while (rp && MRB_PROC_ALIAS_P(rp)) {
    rp = rp->upper;
  }
  const mrb_irep *irep = (rp && !MRB_PROC_CFUNC_P(rp)) ? rp->body.irep : NULL;

  /* Grow the task's stack to fit the proc being set. The proc is installed
   * on the task's current frame, so the room that matters is above
   * ci->stack, not the total capacity: a task preempted mid-call-chain
   * holds its frame at an offset. The check is stack_extend()'s own guard
   * with an exact fit allowed, so a proc the frame already holds does not
   * touch the allocator. mrb_stack_extend() works on mrb->c, so point
   * mrb->c at the task context across the call, and put it back through
   * MRB_ENSURE: the extend allocates, and an allocation that fails raises,
   * which would otherwise leave mrb->c on the task's context for whatever
   * runs next. */
  if (irep && c->stbase && c->ci) {
    mrb_int need = (mrb_int)irep->nregs;
    if (!c->ci->stack || c->ci->stack + need > c->stend) {
      struct task_stack_grow_ctx ctx = { need, mrb->c };
      mrb_value result;
      mrb->c = c;
      MRB_ENSURE(mrb, result, task_stack_grow_body, &ctx) {
        mrb->c = ctx.prev_c;
      }
      /* With no jmpbuf in the caller MRB_ENSURE cannot re-raise: a failed
       * extend leaves mrb->exc set and control here. Keep the old proc
       * rather than install one the stack cannot hold. */
      if (mrb->exc) return;
    }
  }

  /* Handle environment resize if needed. Widening is only valid for an
   * env still backed by the task's stack. A heap env owns exactly
   * MRB_ENV_LEN slots. */
  if (irep && t->c.cibase && t->c.cibase->u.env) {
    struct REnv *e = mrb_vm_ci_env(t->c.cibase);
    if (e && MRB_ENV_ONSTACK_P(e) && MRB_ENV_LEN(e) < irep->nlocals) {
      MRB_ENV_SET_LEN(e, irep->nlocals);
    }
  }

  if (t->c.ci) {
    mrb_vm_ci_proc_set(t->c.ci, rp);
  }
}

/*
 * Initialization
 */

void
mrb_mruby_task_gem_init(mrb_state *mrb)
{
  struct RClass *task_class;

  /* Initialize main task to NULL and scheduler_lock to 0 */
  mrb->task.main_task = NULL;
  mrb->task.scheduler_lock = 0;
  mrb->task.irq_nesting = 0;
  mrb->task.loop_running = FALSE;
  mrb->task.exception_as_result = FALSE;

  task_class = mrb_define_class_id(mrb, MRB_SYM(Task), mrb->object_class);
  MRB_SET_INSTANCE_TT(task_class, MRB_TT_DATA);

  /* The class of every task made from here. A script can remove the constant
     that names it, so it is rooted where no script reaches. */
  mrb->task.task_class = task_class;
  mrb_gc_register(mrb, mrb_obj_value(task_class));

  /* Task::Error - base error class for task synchronization errors */
  mrb_define_class_under_id(mrb, task_class, MRB_SYM(Error), mrb->eStandardError_class);

  /* Task::Queue */
  mrb_init_task_queue(mrb, task_class);

  /* GC.scheduler_driven family */
  mrb_init_task_gc(mrb);

  /* Class methods */
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(new),     mrb_task_s_new,     MRB_ARGS_KEY(2,0)|MRB_ARGS_BLOCK());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(current), mrb_task_s_current, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(list),    mrb_task_s_list,    MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(pass),    mrb_task_s_pass,    MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(stat),    mrb_task_s_stat,    MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(get),     mrb_task_s_get,     MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(run),     mrb_task_s_run,     MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(tick),    mrb_task_s_tick,    MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM(__raise_mode),   mrb_task_s_raise_mode,     MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, task_class, MRB_SYM_E(__raise_mode), mrb_task_s_set_raise_mode, MRB_ARGS_REQ(1));

  /* Instance methods */
  mrb_define_method_id(mrb, task_class, MRB_SYM(status),      mrb_task_status,       MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(inspect),     mrb_task_inspect,      MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(name),        mrb_task_name,         MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM_E(name),      mrb_task_set_name,     MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, task_class, MRB_SYM(priority),    mrb_task_priority,     MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM_E(priority),  mrb_task_set_priority, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, task_class, MRB_SYM(suspend),     mrb_task_suspend,      MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(resume),      mrb_task_resume,       MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(terminate),   mrb_task_terminate,    MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(raise),       mrb_task_raise,        MRB_ARGS_OPT(2));
  mrb_define_method_id(mrb, task_class, MRB_SYM(close),       mrb_task_close,        MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(join),        mrb_task_join,         MRB_ARGS_NONE());
  mrb_define_method_id(mrb, task_class, MRB_SYM(value),       mrb_task_value,        MRB_ARGS_NONE());

  /* Kernel methods (module functions like CRuby)
   * Note: sleep and usleep override mruby-sleep's implementation to be task-aware
   * (cooperative sleep within tasks, blocking sleep otherwise)
   */
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(sleep),    mrb_f_sleep,    MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(usleep),   mrb_f_usleep,   MRB_ARGS_REQ(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(sleep_ms), mrb_f_sleep_ms, MRB_ARGS_REQ(1));

  /* Initialize HAL (timer and interrupts) last: it registers the state with
     a process-wide timer that only mrb_mruby_task_gem_final() removes, and
     the gem is not finalized if anything above raises. */
  mrb_hal_task_init(mrb);
}

void
mrb_mruby_task_gem_final(mrb_state *mrb)
{
  /* Clear main task pointer - GC will handle freeing the object */
  if (mrb->task.main_task) {
    mrb_gc_unregister(mrb, mrb->task.main_task->self);
    mrb->task.main_task = NULL;
  }

  mrb_hal_task_final(mrb);
}
