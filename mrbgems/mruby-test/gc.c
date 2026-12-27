/*
** gc.c - helpers for test/t/gc.rb
**
** mrb_gc_add_region() and mrb_gc_adjust_memory_usage() (mruby/gc.h) have no
** Ruby-visible face, so their C-level invariants are exercised from here.
*/

#include <mruby.h>
#include <mruby/data.h>
#include <mruby/gc.h>
#include <mruby/variable.h>

void mrb_init_test_gc(mrb_state *mrb);

static mrb_int gc_ext_freed_count = 0;

static void
gc_ext_data_dfree(mrb_state *mrb, void *p)
{
  if (p) {
    size_t bytes = (size_t)(uintptr_t)p;
    gc_ext_freed_count++;
    mrb_gc_adjust_memory_usage(mrb, -(ptrdiff_t)bytes);
  }
}

static const mrb_data_type gc_ext_data_type = {
  "GcTestExtData", gc_ext_data_dfree
};

static mrb_value
gc_ext_alloc_reset(mrb_state *mrb, mrb_value self)
{
  (void)mrb;
  (void)self;
  gc_ext_freed_count = 0;
  return mrb_nil_value();
}

static mrb_value
gc_ext_alloc_freed(mrb_state *mrb, mrb_value self)
{
  (void)self;
  return mrb_int_value(mrb, gc_ext_freed_count);
}

static mrb_value
gc_ext_live_bytes(mrb_state *mrb, mrb_value self)
{
  (void)self;
  return mrb_int_value(mrb, (mrb_int)mrb->gc.ext_bytes);
}

/* Report `bytes` of external memory before wrapping a dummy off-heap handle
   whose dfree reports `-bytes` back via mrb_gc_adjust_memory_usage(). */
static mrb_value
gc_ext_alloc_make(mrb_state *mrb, mrb_value self)
{
  mrb_int bytes;
  struct RData *d;

  (void)self;
  mrb_get_args(mrb, "i", &bytes);
  if (bytes < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "bytes must be non-negative");
  }
  mrb_gc_adjust_memory_usage(mrb, (ptrdiff_t)bytes);
  d = Data_Wrap_Struct(mrb, mrb->object_class, &gc_ext_data_type, (void*)(uintptr_t)bytes);
  return mrb_obj_value(d);
}

static void
gc_sub_ext_dfree(mrb_state *mrb, void *p)
{
  if (p) {
    size_t bytes = (size_t)(uintptr_t)p;
    mrb_gc_adjust_memory_usage(mrb, -(ptrdiff_t)bytes);
  }
}

static const mrb_data_type gc_sub_ext_type = {
  "GcSubExtData", gc_sub_ext_dfree
};

/* Verify C-level mrb_gc_adjust_memory_usage() invariants on an isolated state
   so MRB_GC_STRESS allocations inside GC.stat cannot clobber counters:
   1. diff == 0 is a no-op;
   2. negative diff lowers ext_bytes and ext_survived (clamped at 0, including
      PTRDIFF_MIN without signed overflow) without touching malloc_increase or
      running GC;
   3. positive diff saturates ext_bytes at SIZE_MAX and malloc_increase at
      min(SIZE_MAX, MRB_INT_MAX), and a subsequent mrb_malloc() stays saturated;
   4. iterating == TRUE and malloc_threshold == 0 suppress collection while
      counting ext_bytes;
   5. crossing malloc_threshold with auto_step on clears malloc_increase even
      under MRB_GC_STRESS, and rolling back a huge reservation lowers
      ext_survived back to 0 so subsequent small allocations still collect;
   6. non-generational mode finishes an in-progress cycle when reaching the
      external ceiling;
   7. in scheduler-driven mode, even a diff above 4 * malloc_threshold arms
      mrb_gc_scheduler_pending() without collecting synchronously, and idle
      mrb_gc_step() sweeps unreachable wrappers and clears pending;
   8. a live wrapper left until mrb_close() safely reports negative diff from
      dfree during mrb_gc_destroy(). */
static mrb_value
gc_adjust_memory_usage_c_invariants(mrb_state *mrb, mrb_value self)
{
  mrb_state *sub = mrb_open_core();
  mrb_int code = -1;
  size_t saturated;
  size_t live_before;
  int arena_idx;
  void *p;
  struct RData *pinned;

#if MRB_INT_MAX > SIZE_MAX
  const size_t expected_cap = SIZE_MAX;
#else
  const size_t expected_cap = (size_t)MRB_INT_MAX;
#endif

  (void)self;
  if (MRB_OPEN_FAILURE(sub)) {
    if (sub) mrb_close(sub);
    return mrb_int_value(mrb, -1);
  }

  mrb_full_gc(sub);
  sub->gc.disabled = TRUE;
  sub->gc.malloc_increase = 0;
  sub->gc.ext_bytes = 0;
  sub->gc.ext_survived = 0;

  mrb_gc_adjust_memory_usage(sub, 0);
  if (sub->gc.malloc_increase != 0 || sub->gc.ext_bytes != 0) { code = 1; goto out; }

  mrb_gc_adjust_memory_usage(sub, 1024);
  if (sub->gc.malloc_increase != 1024 || sub->gc.ext_bytes != 1024) { code = 2; goto out; }

  /* Partial release lowers ext_bytes only; malloc_increase is untouched. */
  mrb_gc_adjust_memory_usage(sub, -256);
  if (sub->gc.ext_bytes != 768 || sub->gc.malloc_increase != 1024) { code = 3; goto out; }

  /* Over-release clamps ext_bytes at 0 without wrapping. */
  mrb_gc_adjust_memory_usage(sub, -2048);
  if (sub->gc.ext_bytes != 0 || sub->gc.malloc_increase != 1024) { code = 4; goto out; }

  /* PTRDIFF_MIN negation must not overflow signed ptrdiff_t. */
  mrb_gc_adjust_memory_usage(sub, 512);
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MIN);
  if (sub->gc.ext_bytes != 0) { code = 5; goto out; }

  /* Three PTRDIFF_MAX additions exceed SIZE_MAX (2 * PTRDIFF_MAX == SIZE_MAX - 1). */
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MAX);
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MAX);
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MAX);
  saturated = sub->gc.malloc_increase;
  if (sub->gc.ext_bytes != SIZE_MAX ||
      saturated != expected_cap || (mrb_int)saturated <= 0) {
    code = 6;
    goto out;
  }

  /* A subsequent ordinary mrb_malloc() while saturated must stay saturated. */
  p = mrb_malloc(sub, 64);
  mrb_free(sub, p);
  if (sub->gc.malloc_increase != expected_cap || (mrb_int)sub->gc.malloc_increase <= 0) {
    code = 7;
    goto out;
  }

  /* Drain saturated ext_bytes back to 0 cleanly. */
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MIN);
  mrb_gc_adjust_memory_usage(sub, PTRDIFF_MIN);
  if (sub->gc.ext_bytes != 0 || sub->gc.ext_survived != 0) { code = 8; goto out; }

  /* iterating == TRUE and malloc_threshold == 0 must count without collecting. */
  sub->gc.disabled = FALSE;
  sub->gc.malloc_threshold = 4096;
  mrb_full_gc(sub);
  arena_idx = mrb_gc_arena_save(sub);
  (void)mrb_obj_alloc(sub, MRB_TT_OBJECT, sub->object_class);
  mrb_gc_arena_restore(sub, arena_idx);
  live_before = sub->gc.live;
  sub->gc.iterating = TRUE;
  mrb_gc_adjust_memory_usage(sub, 32768);
  sub->gc.iterating = FALSE;
  if (sub->gc.ext_bytes != 32768 || sub->gc.live != live_before) { code = 18; goto out; }
  mrb_gc_adjust_memory_usage(sub, -32768);

  sub->gc.malloc_threshold = 0;
  mrb_gc_adjust_memory_usage(sub, 32768);
#if !(defined(MRB_GC_STRESS) && defined(MRB_DEBUG))
  if (sub->gc.live != live_before) { code = 19; goto out; }
#endif
  if (sub->gc.ext_bytes != 32768) { code = 20; goto out; }
  mrb_gc_adjust_memory_usage(sub, -32768);

  /* Auto-step threshold crossing clears malloc_increase even in stress builds. */
  sub->gc.malloc_threshold = 4096;
  mrb_full_gc(sub);
  mrb_gc_adjust_memory_usage(sub, 4096);
  if (sub->gc.malloc_increase != 0 || sub->gc.ext_bytes != 4096) { code = 9; goto out; }
  mrb_gc_adjust_memory_usage(sub, -4096);
  if (sub->gc.ext_bytes != 0) { code = 10; goto out; }

  /* Rolling back a large failed reservation must drop ext_survived back to 0,
     not leave the full-GC ceiling elevated at 2 * huge. */
  mrb_gc_adjust_memory_usage(sub, 64 * 1024 * 1024);
  if (sub->gc.ext_survived != 64 * 1024 * 1024) { code = 21; goto out; }
  mrb_gc_adjust_memory_usage(sub, -(64 * 1024 * 1024));
  if (sub->gc.ext_bytes != 0 || sub->gc.ext_survived != 0) { code = 22; goto out; }

  /* Non-generational mode finishes an in-progress cycle when hitting ceiling. */
  sub->gc.generational = FALSE;
  sub->gc.full = FALSE;
  mrb_full_gc(sub);
  mrb_incremental_gc(sub); /* advance out of ROOT if work remains, or step */
  mrb_gc_adjust_memory_usage(sub, 16384);
  if (sub->gc.state != MRB_GC_STATE_ROOT || sub->gc.ext_survived != 16384) { code = 23; goto out; }
  mrb_gc_adjust_memory_usage(sub, -16384);
  if (sub->gc.ext_survived != 0) { code = 24; goto out; }

  /* Scheduler-driven mode: even a diff > 4 * malloc_threshold arms pending
     without synchronous GC, and idle mrb_gc_step() sweeps unreachable wrappers. */
  mrb_gc_scheduler_driven(sub, TRUE);
  mrb_full_gc(sub);
  sub->gc.gc_debt = -1024;
  sub->gc.malloc_increase = 0;
  if (mrb_gc_scheduler_pending(sub)) { code = 11; goto out; }

  arena_idx = mrb_gc_arena_save(sub);
  (void)Data_Wrap_Struct(sub, sub->object_class, &gc_sub_ext_type, (void*)(uintptr_t)20480);
  mrb_gc_arena_restore(sub, arena_idx);
  sub->gc.gc_debt = -1024;
  sub->gc.malloc_increase = 0;
  sub->gc.ext_bytes = 0;
  live_before = sub->gc.live;

  mrb_gc_adjust_memory_usage(sub, 20480);
  if (sub->gc.state != MRB_GC_STATE_ROOT) { code = 12; goto out; }
  if (!mrb_gc_scheduler_pending(sub)) { code = 13; goto out; }
  if (sub->gc.ext_bytes != 20480) { code = 14; goto out; }
#if !(defined(MRB_GC_STRESS) && defined(MRB_DEBUG))
  if (sub->gc.live != live_before) { code = 15; goto out; }
#else
  (void)live_before;
#endif

  while (mrb_gc_scheduler_pending(sub)) {
    mrb_gc_step(sub);
    sub->gc.gc_debt = -1024;
  }
  if (sub->gc.malloc_increase != 0) { code = 16; goto out; }
#if !(defined(MRB_GC_STRESS) && defined(MRB_DEBUG))
  if (sub->gc.ext_bytes != 0) { code = 17; goto out; }
#endif

  /* Leave one live RData registered so mrb_close() exercises negative diff
     from dfree inside mrb_gc_destroy(). */
  mrb_gc_adjust_memory_usage(sub, 1024);
  pinned = Data_Wrap_Struct(sub, sub->object_class, &gc_sub_ext_type, (void*)(uintptr_t)1024);
  mrb_gc_register(sub, mrb_obj_value(pinned));

  code = 0;
out:
  mrb_close(sub);
  return mrb_int_value(mrb, code);
}

/* Hand mrb_gc_add_region() a buffer smaller than the alignment padding that
   precedes its first usable byte: `base` sits one byte past an aligned
   address, so `sizeof(void*) - 1` bytes are skipped, and the size offered is
   one less again so the buffer cannot span even the padding. The count of
   pages carved must be zero, and on both 32- and 64-bit targets it is the
   guard that returns it: before the guard the subtraction that finds the
   usable size wrapped and a page was carved from past the buffer, which a
   throwaway state keeps clear of the live heap either way. */
static mrb_value
gc_add_region_undersized(mrb_state *mrb, mrb_value self)
{
  mrb_state *sub = mrb_open_core();
  mrb_int pages = -1;

  if (sub) {
    unsigned char raw[32];
    uintptr_t align = sizeof(void*);
    uintptr_t aligned = ((uintptr_t)raw + align - 1) & ~(align - 1);
    unsigned char *base = (unsigned char*)(aligned + 1);
    pages = (mrb_int)mrb_gc_add_region(sub, base, (size_t)(align - 2));
    mrb_close(sub);
  }
  return mrb_int_value(mrb, pages);
}

/* Call the block with the GC arena full but for `room` slots, so that what it
   does there has to grow the arena. Growing it is a realloc, which collects
   under MRB_GC_STRESS, and otherwise when memory has run out. */
static mrb_value
gc_with_arena_room(mrb_state *mrb, mrb_value self)
{
#ifndef MRB_GC_FIXED_ARENA
  mrb_int room;
  mrb_value blk;

  mrb_get_args(mrb, "i&!", &room, &blk);
  while (mrb->gc.arena_idx + room < mrb->gc.arena_capa) {
    mrb_gc_protect(mrb, self);
  }
  mrb_yield_argv(mrb, blk, 0, NULL);
#endif
  return mrb_nil_value();
}

void
mrb_init_test_gc(mrb_state *mrb)
{
  struct RClass *o = mrb->object_class;

  mrb_define_method(mrb, o, "__gc_add_region_undersized", gc_add_region_undersized, MRB_ARGS_NONE());
  mrb_define_method(mrb, o, "__gc_ext_alloc_reset", gc_ext_alloc_reset, MRB_ARGS_NONE());
  mrb_define_method(mrb, o, "__gc_ext_alloc_freed", gc_ext_alloc_freed, MRB_ARGS_NONE());
  mrb_define_method(mrb, o, "__gc_ext_live_bytes", gc_ext_live_bytes, MRB_ARGS_NONE());
  mrb_define_method(mrb, o, "__gc_ext_alloc_make", gc_ext_alloc_make, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, o, "__gc_with_arena_room", gc_with_arena_room, MRB_ARGS_REQ(1)|MRB_ARGS_BLOCK());
  mrb_define_method(mrb, o, "__gc_adjust_memory_usage_c_invariants", gc_adjust_memory_usage_c_invariants, MRB_ARGS_NONE());
}
