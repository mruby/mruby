/**
** @file mruby/gc.h - garbage collector for mruby
**
** See Copyright Notice in mruby.h
*/

#ifndef MRUBY_GC_H
#define MRUBY_GC_H

#include <stddef.h>
#include "common.h"

/**
 * Uncommon memory management stuffs.
 */
MRB_BEGIN_DECL

#define MRB_EACH_OBJ_OK 0
#define MRB_EACH_OBJ_BREAK 1
typedef int (mrb_each_object_callback)(mrb_state *mrb, struct RBasic *obj, void *data);
void mrb_objspace_each_objects(mrb_state *mrb, mrb_each_object_callback *callback, void *data);
size_t mrb_objspace_page_slot_size(void);
MRB_API void mrb_free_context(mrb_state *mrb, struct mrb_context *c);

#ifndef MRB_GC_ARENA_SIZE
#define MRB_GC_ARENA_SIZE 100
#endif

#ifndef MRB_GRAY_STACK_SIZE
#define MRB_GRAY_STACK_SIZE 256
#endif

typedef enum {
  MRB_GC_STATE_ROOT = 0,
  MRB_GC_STATE_MARK,
  MRB_GC_STATE_SWEEP
} mrb_gc_state;

#ifdef MRB_GC_PROFILE
/* Number of log2 duration buckets for the pause histogram: bucket i counts
   pauses whose microsecond duration has its highest set bit at position i,
   i.e. [2^(i-1), 2^i). Bucket 0 counts 0us pauses. 20 buckets reaches ~0.5s. */
#define MRB_GC_PROFILE_NBUCKETS 20
typedef struct mrb_gc_prof_hist {
  uint64_t count;
  uint64_t total_us;
  uint64_t max_us;
  uint32_t buckets[MRB_GC_PROFILE_NBUCKETS];
} mrb_gc_prof_hist;
#endif

typedef struct mrb_gc {
  struct kh_gcroot *root;          /* mrb_gc_register()ed objects -> pin count */
#ifdef MRB_USE_GC_WEAK
  struct mrb_gc_weak *weaks;       /* mrb_gc_weak_add()ed tables */
#endif
  struct mrb_heap_page *heaps;     /* all heaps pages */
  struct mrb_heap_page *free_heaps;/* heaps for allocation */
  struct mrb_heap_page *sweeps;    /* page where sweep starts */
  struct mrb_heap_region *regions;  /* contiguous heap regions */
  struct RBasic *gray_stack[MRB_GRAY_STACK_SIZE]; /* stack of gray objects */
  size_t gray_stack_top;           /* top index of gray stack */
  mrb_bool gray_overflow:1;        /* gray stack overflowed; needs heap rescan */
  struct mrb_heap_page *gray_rescan; /* page where the heap rescan resumes */
  size_t live;                     /* count of live objects */
  size_t live_after_mark;          /* old generation objects */
  size_t reclaim_hold;             /* heap capacity at the last reclaim that
                                      found too little garbage; 0=none */
  mrb_int gc_debt;                 /* <0:credit, >0:needs GC */
  size_t oldgen_threshold;         /* threshold to kick major GC */
  mrb_gc_state state;              /* current state of gc */
  int interval_ratio;
  int step_ratio;
  int current_white_part :2;       /* make white object by white_part */
  mrb_bool giv_proc      :1;       /* a Proc has an ivar in the side table */
  mrb_bool iterating     :1;       /* currently iterating over objects */
  mrb_bool disabled      :1;       /* GC disabled */
  mrb_bool generational  :1;       /* generational GC mode */
  mrb_bool full          :1;       /* major GC mode */
  mrb_bool collecting    :1;       /* mark/sweep engine is on the stack;
                                      suppresses reentrant emergency GC */
  mrb_bool auto_step     :1;       /* run GC steps on allocation (default on) */
  mrb_bool sched_driven  :1;       /* task scheduler drives GC when idle (see
                                      mrb_gc_scheduler_driven); implies auto_step off */
  size_t step_limit;               /* 0=unlimited, >0=absolute step cap */
  size_t malloc_increase;          /* malloc bytes since last GC cycle */
  size_t malloc_since_major;       /* those before it, since the last major
                                      GC began or ended */
  size_t marked_bytes;             /* of strings and arrays marked since then */
  size_t malloc_threshold;         /* 0=disabled, >0=bytes to trigger GC */
  size_t ext_bytes;                /* live external bytes (mrb_gc_adjust_memory_usage) */
  size_t ext_survived;             /* ext_bytes baseline after last full GC */
  mrb_int debt_limit;              /* 0=disabled; when auto_step off, force a
                                      sync step once gc_debt exceeds this */

#ifdef MRB_GC_FIXED_ARENA
  struct RBasic *arena[MRB_GC_ARENA_SIZE]; /* GC protection array */
#else
  struct RBasic **arena;                   /* GC protection array */
  int arena_capa;                          /* size of protection array */
#endif
  int arena_idx;

#ifdef MRB_GC_STATS
  uint32_t gc_total_count;                 /* total GC invocations */
  uint32_t minor_gc_count;                 /* minor GC count */
  uint32_t major_gc_count;                 /* major GC count */
#endif

#ifdef MRB_GC_PROFILE
  mrb_gc_prof_hist prof_sync;   /* synchronous mutator pauses (mrb_incremental_gc/mrb_full_gc) */
  mrb_gc_prof_hist prof_step;   /* scheduler-driven step pauses (work moved off the allocation path) */
  mrb_gc_prof_hist prof_step_jitter; /* jitter GC steps actually injected: the
                                        wall time of each step after which a task
                                        was already READY (the step delayed it).
                                        Upper-bounds the delay that task suffered.
                                        Fed by the scheduler via mrb_gc_scheduler_jitter. */
  uint64_t prof_last_step_us;   /* wall time of the most recent mrb_gc_step, so
                                   the scheduler can attribute it as jitter */
  mrb_gc_prof_hist *prof_target;/* histogram the outermost GC entry records into */
  int prof_depth;               /* reentrancy guard so nested GC calls record once */
  uint64_t prof_final_mark_max_us;   /* longest final_marking_phase (irreducible pause) */
  size_t   prof_final_mark_max_live; /* live count at that longest final marking */
  uint64_t prof_mark_work_total;     /* machine-independent: objects mark-scanned */
  uint64_t prof_sweep_work_total;    /* machine-independent: slots swept */
  uint32_t prof_emergency_count;     /* full GCs triggered by allocator OOM */
#endif
} mrb_gc;

MRB_API mrb_bool mrb_object_dead_p(mrb_state *mrb, struct RBasic *object);
MRB_API int mrb_gc_add_region(mrb_state *mrb, void *start, size_t size);

/* Adjust the count of externally allocated bytes whose lifetime is tied to
 * GC-managed objects (such as an `RData` wrapping a GPU buffer, an `mmap`
 * mapping, or a third-party C library allocation), modeled on CRuby's
 * `rb_gc_adjust_memory_usage()`.
 *
 * - `diff > 0`: call *before* the external allocation so unreachable objects
 *   can be reclaimed first. Adds `diff` to `gc.ext_bytes` (live external
 *   bytes) and may run GC when `auto_step` is active, `gc.malloc_threshold > 0`,
 *   and GC is enabled outside an active collection or iteration (under
 *   `MRB_GC_STRESS` with `MRB_DEBUG`, it also runs a full GC like
 *   `mrb_malloc()`). `GC.malloc_threshold = 0` disables collections triggered
 *   here on the allocation path while still counting `ext_bytes`. Because this
 *   is a scheduling signal rather than an out-of-memory hook, if the external
 *   allocation fails, roll back the reservation with `-diff`, call
 *   `mrb_full_gc(mrb)`, reserve `+diff` again, and retry once. In
 *   scheduler-driven mode (`auto_step` off), it does not collect synchronously
 *   (outside `MRB_GC_STRESS` debug builds) and instead arms
 *   `mrb_gc_scheduler_pending()`.
 * - `diff < 0`: call when the external memory is released, including from an
 *   `RData` `dfree` callback or an explicit early-release method. It only
 *   lowers `gc.ext_bytes` (clamped at 0, leaving `gc.malloc_increase`
 *   untouched so sweep releases do not cancel concurrent mutator byte
 *   pressure) and never runs GC.
 * - `diff == 0`: no-op. */
MRB_API void mrb_gc_adjust_memory_usage(mrb_state *mrb, ptrdiff_t diff);

/* Task-scheduled GC control.
 *
 * mrb_gc_scheduler_driven(mrb, TRUE) hands GC scheduling to the task
 * scheduler: it turns auto_step off (so the allocation path stops driving
 * collection) and disables generational mode (a minor cycle otherwise runs to
 * completion inside one atomic step, defeating the point). The scheduler then
 * advances the collector from its idle points -- see mrb_task_run /
 * mrb_task_run_once. Enabling raises E_RUNTIME_ERROR while GC is disabled or
 * an ObjectSpace iteration is running, leaving the flags unchanged; while
 * scheduler-driven mode is on, re-enabling generational mode raises for the
 * same reason (a minor cycle is one atomic step). Passing FALSE restores
 * auto_step (standard mruby allocation-synchronous GC); it does not restore
 * generational mode.
 *
 * mrb_gc_scheduler_pending() reports whether, in scheduler-driven mode, there is
 * GC work worth doing right now (a cycle is in progress, collection is overdue
 * by object debt, or anything at all has been allocated through mrb_realloc()
 * since the collector last returned to its root state). It is FALSE whenever
 * scheduler-driven mode is off, so a caller can gate on it without checking the
 * mode itself.
 *
 * The byte arm is any growth, not the malloc_threshold test the allocation path
 * applies. A step taken in the scheduler's idle time costs the mutator nothing,
 * so what is asked here is whether work is available, not whether pressure has
 * built up far enough to be worth a pause. One consequence is that
 * malloc_threshold = 0 stops byte growth from driving collection on the
 * allocation path but does not stop the scheduler from stepping on it.
 *
 * mrb_gc_step() advances the incremental collector by one unit of work and
 * returns the amount done (objects mark-scanned plus slots swept), or 0 while
 * GC is disabled or an ObjectSpace iteration is in progress. It runs
 * regardless of auto_step, so the task scheduler can drive collection while
 * automatic (allocation-time) stepping is off. Note for embedders driving
 * this directly: with generational mode still on, one call runs a whole
 * minor cycle atomically -- go through mrb_gc_scheduler_driven (or disable
 * generational mode first) to get finely divisible steps. */
MRB_API void mrb_gc_scheduler_driven(mrb_state *mrb, mrb_bool enable);
MRB_API mrb_bool mrb_gc_scheduler_pending(mrb_state *mrb);
MRB_API mrb_int mrb_gc_step(mrb_state *mrb);

/* Attribute the just-finished mrb_gc_step as jitter, if it delayed a task.
 * The scheduler calls this right after an idle-point mrb_gc_step, passing
 * whether a task became READY during that step. When it did, the step held the
 * CPU while a task was due to run, so the step's wall time upper-bounds the
 * jitter that task suffered; it is recorded into the prof_step_jitter
 * histogram. A no-op unless built with MRB_GC_PROFILE. */
MRB_API void mrb_gc_scheduler_jitter(mrb_state *mrb, mrb_bool delayed_task);

#define MRB_GC_RED 7

MRB_END_DECL

#endif  /* MRUBY_GC_H */
