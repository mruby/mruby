/*
** task_hal.c - POSIX HAL implementation for mruby-task
**
** See Copyright Notice in mruby.h
**
** POSIX implementation: a ticker thread sends SIGALRM to the VM thread
** every MRB_TICK_UNIT ms, and sigprocmask() protects against it.
**
** The tick is a thread and not an interval timer (setitimer) because an
** interval timer survives execve: the program exec replaces this one with
** would receive the SIGALRM, whose handler did not survive, and be killed
** by it. A thread ends with the process image. A child of fork has neither.
**
** Supported platforms: Linux, macOS, BSD, Unix
**
** Note: When compiled for Emscripten/WASM, the SIGALRM tick is disabled
** because JavaScript handles tick calls via setInterval. Using both would
** cause tick_ to increment twice as fast, making sleep wake up early.
*/

#include <mruby.h>
#include "task_hal.h"
#ifndef __EMSCRIPTEN__
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <string.h>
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
/* Multi-VM support */
static mrb_state *vm_list[MRB_TASK_MAX_VMS];
static volatile sig_atomic_t vm_count = 0;
static sigset_t alarm_mask;

/* SIGALRM signal handler - ticks all registered VMs */
static void
sigalrm_handler(int sig)
{
  int i;
  (void)sig;
  /* Tick all registered VMs */
  for (i = 0; i < vm_count; i++) {
    if (vm_list[i]) {
      mrb_tick(vm_list[i]);
    }
  }
}

/* The ticker thread: SIGALRM to the VM thread every MRB_TICK_UNIT ms until
   told to stop. The thread the first VM registers from is the VM thread.
   The running flag is read by the ticker and written by the VM thread, so
   a mutex orders the two. */
static pthread_t vm_thread;
static pthread_t ticker_thread;
static pthread_mutex_t ticker_lock = PTHREAD_MUTEX_INITIALIZER;
static int ticker_running = 0;  /* under ticker_lock */

static int
ticker_is_running(void)
{
  int running;
  pthread_mutex_lock(&ticker_lock);
  running = ticker_running;
  pthread_mutex_unlock(&ticker_lock);
  return running;
}

static void
set_ticker_running(int running)
{
  pthread_mutex_lock(&ticker_lock);
  ticker_running = running;
  pthread_mutex_unlock(&ticker_lock);
}

static void *
ticker(void *arg)
{
  const struct timespec unit = {
    (time_t)(MRB_TICK_UNIT / 1000),
    (long)(MRB_TICK_UNIT % 1000) * (long)NSEC_PER_MSEC
  };
  (void)arg;
  while (ticker_is_running()) {
    struct timespec left = unit;
    int r;
    while ((r = nanosleep(&left, &left)) != 0 && errno == EINTR) {}
    /* an interval nanosleep refuses gives no ticks, as a refused
       setitimer gave none, rather than a tick as fast as it can */
    if (r != 0) break;
    if (ticker_is_running()) {
      pthread_kill(vm_thread, SIGALRM);
    }
  }
  return NULL;
}

/* Called with SIGALRM blocked; the thread inherits that mask, so the tick
   is for the VM thread alone. 0, or the error of pthread_create. */
static int
start_ticker(void)
{
  int err;
  vm_thread = pthread_self();
  set_ticker_running(1);
  err = pthread_create(&ticker_thread, NULL, ticker, NULL);
  if (err != 0) {
    set_ticker_running(0);
  }
  return err;
}

static void
stop_ticker(void)
{
  if (!ticker_is_running()) return;
  set_ticker_running(0);
  pthread_join(ticker_thread, NULL);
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
  /* POSIX: Set up the SIGALRM tick */
  struct sigaction sa;
  int vm_index = -1;

  /* Block SIGALRM during registration to avoid race */
  sigemptyset(&alarm_mask);
  sigaddset(&alarm_mask, SIGALRM);
  sigprocmask(SIG_BLOCK, &alarm_mask, NULL);

  /* Check if this VM is already registered */
  for (i = 0; i < vm_count; i++) {
    if (vm_list[i] == mrb) {
      vm_index = i;
      break;
    }
  }

  /* Register new VM if not already present */
  if (vm_index < 0) {
    if (vm_count >= MRB_TASK_MAX_VMS) {
      sigprocmask(SIG_UNBLOCK, &alarm_mask, NULL);
      mrb_raisef(mrb, E_RUNTIME_ERROR,
                 "too many mrb_states with task scheduler (max: %d)",
                 MRB_TASK_MAX_VMS);
    }
    vm_list[vm_count] = mrb;
    vm_count++;
  }

  /* Set up signal handler and ticker only for first VM */
  if (vm_count == 1 && !ticker_is_running()) {
    int err;
    /* Set up signal handler - SA_RESTART to avoid breaking IO operations */
    sa.sa_handler = sigalrm_handler;
    sa.sa_flags = SA_RESTART;
    sigemptyset(&sa.sa_mask);
    sigaction(SIGALRM, &sa, NULL);

    err = start_ticker();
    if (err != 0) {
      /* no tick source: a VM registered here would wait forever */
      if (vm_index < 0) {
        vm_count--;
        vm_list[vm_count] = NULL;
      }
      sigprocmask(SIG_UNBLOCK, &alarm_mask, NULL);
      mrb_raisef(mrb, E_RUNTIME_ERROR, "cannot start the tick thread: %s", strerror(err));
    }
  }

  /* Unblock SIGALRM */
  sigprocmask(SIG_UNBLOCK, &alarm_mask, NULL);
#endif
}

void
mrb_task_enable_irq(void)
{
#ifndef __EMSCRIPTEN__
  sigprocmask(SIG_UNBLOCK, &alarm_mask, NULL);
#endif
}

void
mrb_task_disable_irq(void)
{
#ifndef __EMSCRIPTEN__
  sigprocmask(SIG_BLOCK, &alarm_mask, NULL);
#endif
}

void
mrb_hal_task_idle_cpu(mrb_state *mrb)
{
  (void)mrb;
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
  int i, j;

  /* Block SIGALRM during unregistration */
  sigprocmask(SIG_BLOCK, &alarm_mask, NULL);

  /* Find and remove this VM from the list */
  for (i = 0; i < vm_count; i++) {
    if (vm_list[i] == mrb) {
      /* Shift remaining VMs down */
      for (j = i; j < vm_count - 1; j++) {
        vm_list[j] = vm_list[j + 1];
      }
      vm_list[vm_count - 1] = NULL;
      vm_count--;
      break;
    }
  }

  /* Stop the ticker if last VM */
  if (vm_count == 0) {
    stop_ticker();
  }

  /* Unblock SIGALRM */
  sigprocmask(SIG_UNBLOCK, &alarm_mask, NULL);
#else
  /* WASM: No timer cleanup needed */
  (void)mrb;
#endif
}
