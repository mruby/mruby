/*
** task_hal.c - POSIX HAL implementation for mruby-task
**
** See Copyright Notice in mruby.h
**
** POSIX implementation: a ticker thread calls mrb_tick() for every
** registered VM each MRB_TICK_UNIT ms, holding a recursive mutex that
** mrb_task_disable_irq()/mrb_task_enable_irq() take and release, as the
** Windows port does with a CRITICAL_SECTION and the glib port with a
** GRecMutex. No signal is involved: the tick neither interrupts the VM
** thread's system calls nor takes SIGALRM or ITIMER_REAL from a program.
**
** The tick is a thread and not an interval timer (setitimer) because an
** interval timer survives execve and its SIGALRM would kill the program
** exec replaces this one with. A thread ends with the process image. A
** child of fork has no ticker thread; its lock is made usable again.
**
** The thread starts at the first exclusion (mrb_task_disable_irq), which
** is the first thing a task, a sleep or a wait does, rather than when a
** VM opens: a program that never uses the scheduler has no thread and
** no wakeups. A thread that cannot be made then is reported where the
** scheduler would wait for a tick that is not coming (idle_cpu).
**
** What the tick changes (the tick count, the queues, the switch request)
** is changed on the VM side only inside the exclusion, which every caller
** enters through mrb_task_excl_enter(); the VM reads the switch request
** between instructions without it, as on the other threaded ports.
**
** Supported platforms: Linux, macOS, BSD, Unix
**
** Note: When compiled for Emscripten/WASM there is no ticker thread,
** because JavaScript calls mrb_tick via setInterval. Using both would
** cause tick_ to increment twice as fast, making sleep wake up early.
*/

#include <mruby.h>
#include "task_hal.h"
#ifndef __EMSCRIPTEN__
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <string.h>
#ifdef __APPLE__
#include <mach/mach.h>
#include <mach/mach_time.h>
#include <mach/thread_policy.h>
#endif
#endif
#include <time.h>
#include <unistd.h>
#include <stdint.h>

/* Time conversion constants.  NSEC_PER_SEC is spelled exactly as
   mruby-process's process_hal.h spells it, so an amalgamated build carrying
   both gems sees identical definitions rather than a redefinition. */
#define NSEC_PER_MSEC 1000000ULL
#ifndef NSEC_PER_SEC
#define NSEC_PER_SEC 1000000000LL
#endif
#define USEC_PER_MSEC 1000ULL

#ifndef __EMSCRIPTEN__
/* The registered VMs, the ticker, and the lock that orders them: the
   ticker calls mrb_tick with it held, the VM side holds it to change task
   state (mrb_task_disable_irq) and to register. Recursive, since two VMs
   on one thread can nest their exclusions. */
static mrb_state *vm_list[MRB_TASK_MAX_VMS];
static int vm_count = 0;                /* under irq_lock */
static pthread_mutex_t irq_lock;
static pthread_once_t irq_lock_once = PTHREAD_ONCE_INIT;
static pthread_t ticker_thread;
static int ticker_running = 0;          /* under irq_lock */
static int ticker_owed = 0;             /* VMs registered and no ticker yet */

static void
init_irq_lock(void)
{
  pthread_mutexattr_t attr;
  pthread_mutexattr_init(&attr);
  pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_RECURSIVE);
  pthread_mutex_init(&irq_lock, &attr);
  pthread_mutexattr_destroy(&attr);
}

/* fork: the forking thread takes the lock around it, so no ticker holds it
   at the moment of the fork. The child, whose only thread is the forking
   one, makes its lock anew (it cannot always release one locked in the
   parent: macOS refuses). It has no ticker thread, and starts one at its
   first exclusion (mrb_task_disable_irq), as a new VM does. */
static void
atfork_prepare(void)
{
  pthread_mutex_lock(&irq_lock);
}

static void
atfork_parent(void)
{
  pthread_mutex_unlock(&irq_lock);
}

static void
atfork_child(void)
{
  ticker_running = 0;
  ticker_owed = (vm_count > 0);
  init_irq_lock();
}

static void
init_once(void)
{
  init_irq_lock();
  pthread_atfork(atfork_prepare, atfork_parent, atfork_child);
}

/* now on a clock that does not jump, in nanoseconds */
static int64_t
monotonic_ns(void)
{
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (int64_t)ts.tv_sec * NSEC_PER_SEC + ts.tv_nsec;
}

#ifdef __APPLE__
/* macOS coalesces the wakeups of an ordinary thread: a 4 ms sleep comes
   back after 15 ms or more while the VM thread burns CPU, and a timeslice
   that should end inside a 50 ms stretch of work ends after it. A thread
   with the time-constraint policy (what audio threads use) wakes on time;
   it asks for a sliver of each tick. Should the kernel refuse, the ticker
   runs as an ordinary thread and the catch-up below keeps the count. */
static void
set_ticker_policy(void)
{
  mach_timebase_info_data_t tb;
  thread_time_constraint_policy_data_t policy;
  uint64_t ms;
  if (mach_timebase_info(&tb) != KERN_SUCCESS || tb.numer == 0) return;
  ms = NSEC_PER_MSEC * tb.denom / tb.numer;   /* one millisecond in Mach units */
  policy.period = (uint32_t)(ms * MRB_TICK_UNIT);
  policy.computation = (uint32_t)(ms / 10);
  policy.constraint = (uint32_t)(ms / 2);
  policy.preemptible = TRUE;
  thread_policy_set(pthread_mach_thread_np(pthread_self()), THREAD_TIME_CONSTRAINT_POLICY,
                    (thread_policy_t)&policy, THREAD_TIME_CONSTRAINT_POLICY_COUNT);
}
#endif

/* The ticker thread: mrb_tick on every registered VM, with the lock held,
   until told to stop. It sleeps MRB_TICK_UNIT ms at a time, but a sleep
   can come back much later (macOS coalesces timers), so each wakeup gives
   one tick per MRB_TICK_UNIT that passed on the clock and carries the rest
   to the next, as the glib port does: the tick count stays true to the
   clock however late a wakeup is. */
static void *
ticker(void *arg)
{
  const int64_t unit_ns = (int64_t)MRB_TICK_UNIT * (int64_t)NSEC_PER_MSEC;
  const struct timespec unit = {
    (time_t)(MRB_TICK_UNIT / 1000),
    (long)(MRB_TICK_UNIT % 1000) * (long)NSEC_PER_MSEC
  };
  int64_t last, carry = 0;
  (void)arg;
#ifdef __APPLE__
  set_ticker_policy();
#endif
  last = monotonic_ns();
  for (;;) {
    struct timespec left = unit;
    int r, i;
    int64_t now, total, ticks, k;
    while ((r = nanosleep(&left, &left)) != 0 && errno == EINTR) {}
    pthread_mutex_lock(&irq_lock);
    /* an interval nanosleep refuses gives no ticks, as a refused
       setitimer gave none, rather than a tick as fast as it can */
    if (!ticker_running || r != 0) {
      pthread_mutex_unlock(&irq_lock);
      break;
    }
    now = monotonic_ns();
    total = now - last + carry;
    ticks = total / unit_ns;
    carry = total - ticks * unit_ns;
    last = now;
    for (i = 0; i < vm_count; i++) {
      for (k = 0; k < ticks; k++) {
        mrb_tick(vm_list[i]);
      }
    }
    pthread_mutex_unlock(&irq_lock);
  }
  return NULL;
}

/* With irq_lock held. The thread takes no signal: one meant for the
   process goes to a thread that runs Ruby. 0, or the error of
   pthread_create. */
static int
start_ticker(void)
{
  sigset_t all, old;
  int err;
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &old);
  err = pthread_create(&ticker_thread, NULL, ticker, NULL);
  pthread_sigmask(SIG_SETMASK, &old, NULL);
  ticker_running = (err == 0);
  return err;
}
#endif /* __EMSCRIPTEN__ */

/*
 * HAL Interface Implementation
 */

void
mrb_hal_task_init(mrb_state *mrb)
{
  int i;

  /* Initialize task state */
  for (i = 0; i < 4; i++) {
    mrb->task.queues[i] = NULL;
  }
  mrb->task.tick = 0;
  mrb->task.wakeup_tick = UINT32_MAX;
  mrb->task.switching = FALSE;

#ifndef __EMSCRIPTEN__
  int registered = 0;

  pthread_once(&irq_lock_once, init_once);
  pthread_mutex_lock(&irq_lock);

  for (i = 0; i < vm_count; i++) {
    if (vm_list[i] == mrb) {
      registered = 1;
      break;
    }
  }
  if (!registered) {
    if (vm_count >= MRB_TASK_MAX_VMS) {
      pthread_mutex_unlock(&irq_lock);
      mrb_raisef(mrb, E_RUNTIME_ERROR,
                 "too many mrb_states with task scheduler (max: %d)",
                 MRB_TASK_MAX_VMS);
    }
    vm_list[vm_count++] = mrb;
  }

  /* the ticker waits for the first exclusion */
  if (!ticker_running) ticker_owed = 1;

  pthread_mutex_unlock(&irq_lock);
#endif
}

void
mrb_task_enable_irq(void)
{
#ifndef __EMSCRIPTEN__
  pthread_mutex_unlock(&irq_lock);
#endif
}

void
mrb_task_disable_irq(void)
{
#ifndef __EMSCRIPTEN__
  pthread_once(&irq_lock_once, init_once);
  pthread_mutex_lock(&irq_lock);
  if (ticker_owed) {
    /* the first exclusion of a VM, or of a forked child: the VMs tick from
       here. Should the thread not start, the next exclusion tries again,
       and idle_cpu reports it. */
    if (vm_count == 0 || ticker_running || start_ticker() == 0) {
      ticker_owed = 0;
    }
  }
#endif
}

void
mrb_hal_task_idle_cpu(mrb_state *mrb)
{
#ifndef __EMSCRIPTEN__
  /* Every task waits for a tick here, so a ticker that could not be made
     would leave them waiting for good: try once more, and raise if not. */
  int err = 0;
  pthread_mutex_lock(&irq_lock);
  if (ticker_owed && vm_count > 0 && !ticker_running) {
    err = start_ticker();
    if (err == 0) ticker_owed = 0;
  }
  pthread_mutex_unlock(&irq_lock);
  if (err != 0) {
    mrb_raisef(mrb, E_RUNTIME_ERROR, "cannot start the tick thread: %s", strerror(err));
  }
#else
  (void)mrb;
#endif
  /* On POSIX, just pause briefly */
  usleep(MRB_TICK_UNIT * 1000);
}

void
mrb_hal_task_sleep_us(mrb_state *mrb, mrb_int usec)
{
  struct timespec start, now, sleep_time;
  int ret;

  (void)mrb;

  /* Validate input to prevent overflow */
  if (usec < 0) {
    return;
  }

  ret = clock_gettime(CLOCK_MONOTONIC, &start);
  if (ret != 0) {
    /* Fallback to simple usleep if clock_gettime fails */
    usleep(usec);
    return;
  }

  uint64_t target_ns = (uint64_t)usec * USEC_PER_MSEC;

  /* Loop until enough real time has elapsed */
  while (1) {
    ret = clock_gettime(CLOCK_MONOTONIC, &now);
    if (ret != 0) {
      break;  /* Clock failure - exit loop */
    }

    uint64_t elapsed_ns = (uint64_t)(now.tv_sec - start.tv_sec) * NSEC_PER_SEC +
                          (uint64_t)(now.tv_nsec - start.tv_nsec);

    if (elapsed_ns >= target_ns) {
      break;
    }

    /* Sleep for remaining time, but at least 1ms to allow timer interrupts */
    uint64_t remaining_ns = target_ns - elapsed_ns;
    if (remaining_ns > NSEC_PER_MSEC) {
      sleep_time.tv_sec = remaining_ns / NSEC_PER_SEC;
      sleep_time.tv_nsec = remaining_ns % NSEC_PER_SEC;
    }
    else {
      sleep_time.tv_sec = 0;
      sleep_time.tv_nsec = NSEC_PER_MSEC;
    }

    nanosleep(&sleep_time, NULL);  /* Interrupted by signals - that's OK */
  }
}

void
mrb_hal_task_final(mrb_state *mrb)
{
#ifndef __EMSCRIPTEN__
  int i, j, stop = 0;

  pthread_once(&irq_lock_once, init_once);
  pthread_mutex_lock(&irq_lock);

  /* Find and remove this VM from the list */
  for (i = 0; i < vm_count; i++) {
    if (vm_list[i] == mrb) {
      for (j = i; j < vm_count - 1; j++) {
        vm_list[j] = vm_list[j + 1];
      }
      vm_list[--vm_count] = NULL;
      break;
    }
  }

  /* The last VM stops the ticker; it is joined with the lock released,
     which the ticker takes to see it is to stop */
  if (vm_count == 0) {
    ticker_owed = 0;
    if (ticker_running) {
      ticker_running = 0;
      stop = 1;
    }
  }
  pthread_mutex_unlock(&irq_lock);
  if (stop) {
    pthread_join(ticker_thread, NULL);
  }
#else
  /* WASM: No timer cleanup needed */
  (void)mrb;
#endif
}
