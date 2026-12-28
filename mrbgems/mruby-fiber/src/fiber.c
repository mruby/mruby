#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/debug.h>
#include <mruby/error.h>
#include <mruby/numeric.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/hash.h>
#include <mruby/variable.h>
#include <mruby/internal.h>

#define fiber_ptr(o) ((struct RFiber*)mrb_ptr(o))

#define FIBER_STACK_INIT_SIZE 64
#define FIBER_CI_INIT_SIZE 4
/* copied from vm.c */
#define CINFO_RESUMED 3

static mrb_value
init_fiber(mrb_state *mrb, struct RFiber *f, const struct RProc *p)
{
  static const struct mrb_context mrb_context_zero = { 0 };

  if (f->cxt) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "cannot initialize twice");
  }
  if (MRB_PROC_CFUNC_P(p)) {
    mrb_raise(mrb, E_FIBER_ERROR, "tried to create Fiber from C defined method");
  }

  struct mrb_context *c = (struct mrb_context*)mrb_malloc(mrb, sizeof(struct mrb_context));
  *c = mrb_context_zero;
  f->cxt = c;

  /* initialize VM stack */
  size_t slen = FIBER_STACK_INIT_SIZE;
  if (p->body.irep->nregs > slen) {
    slen += p->body.irep->nregs;
  }
  c->stbase = (mrb_value*)mrb_malloc(mrb, slen*sizeof(mrb_value));
  c->stend = c->stbase + slen;

  {
    mrb_value *s = c->stbase + 1;
    mrb_value *send = c->stend;

    while (s < send) {
      SET_NIL_VALUE(*s);
      s++;
    }
  }

  /* copy receiver from a block */
  c->stbase[0] = mrb->c->ci->stack[0];

  /* initialize callinfo stack */
  static const mrb_callinfo ci_zero = { 0 };
  c->cibase = (mrb_callinfo*)mrb_malloc(mrb, FIBER_CI_INIT_SIZE * sizeof(mrb_callinfo));
  c->ciend = c->cibase + FIBER_CI_INIT_SIZE;
  c->ci = c->cibase;
  c->cibase[0] = ci_zero;

  /* adjust return callinfo */
  mrb_callinfo *ci = c->ci;
  mrb_vm_ci_target_class_set(ci, MRB_PROC_TARGET_CLASS(p));
  mrb_vm_ci_proc_set(ci, p);
  mrb_field_write_barrier(mrb, (struct RBasic*)f, (struct RBasic*)p);
  ci->stack = c->stbase;
  ci[1] = ci[0];
  c->ci++;                      /* push dummy callinfo */

  c->fib = f;
  c->status = MRB_FIBER_CREATED;

  return mrb_obj_value(f);
}

/*
 *  call-seq:
 *     Fiber.new{...} -> obj
 *
 *  Creates a fiber, whose execution is suspended until it is explicitly
 *  resumed using `Fiber#resume` method.
 *  The code running inside the fiber can give up control by calling
 *  `Fiber.yield` in which case it yields control back to caller
 *  (the caller of the `Fiber#resume`).
 *
 *  Upon yielding or termination the Fiber returns the value of the last
 *  executed expression
 *
 *  For instance:
 *
 *    fiber = Fiber.new do
 *      Fiber.yield 1
 *      2
 *    end
 *
 *    puts fiber.resume
 *    puts fiber.resume
 *    puts fiber.resume
 *
 *  <em>produces</em>
 *
 *    1
 *    2
 *    resuming dead fiber (FiberError)
 *
 *  The `Fiber#resume` method accepts an arbitrary number of
 *  parameters, if it is the first call to `resume` then they
 *  will be passed as block arguments. Otherwise they will be the return
 *  value of the call to `Fiber.yield`
 *
 *  Example:
 *
 *    fiber = Fiber.new do |first|
 *      second = Fiber.yield first + 2
 *    end
 *
 *    puts fiber.resume 10
 *    puts fiber.resume 14
 *    puts fiber.resume 18
 *
 *  <em>produces</em>
 *
 *    12
 *    14
 *    resuming dead fiber (FiberError)
 *
 */
static mrb_value fiber_storage_check(mrb_state *mrb, mrb_value storage);
static mrb_value fiber_storage_of(mrb_state *mrb, mrb_value fib);

static mrb_value
fiber_init(mrb_state *mrb, mrb_value self)
{
  mrb_value blk;
  mrb_value storage;
  const mrb_sym kw_names[1] = { MRB_SYM(storage) };
  const mrb_kwargs kwargs = { 1, 0, kw_names, &storage, NULL };

  mrb_get_args(mrb, ":&!", &kwargs, &blk);
  if (mrb_undef_p(storage) || mrb_true_p(storage)) {
    /* a copy of the storage of the fiber that makes it, as in CRuby */
    storage = mrb->c->fib ? fiber_storage_of(mrb, mrb_obj_value(mrb->c->fib)) : mrb_nil_value();
    if (!mrb_nil_p(storage)) storage = mrb_hash_dup(mrb, storage);
  }
  else {
    storage = fiber_storage_check(mrb, storage);
  }
  mrb_value fib = init_fiber(mrb, fiber_ptr(self), mrb_proc_ptr(blk));
  if (!mrb_nil_p(storage)) {
    mrb_iv_set(mrb, fib, MRB_SYM(__storage__), storage);
  }
  return fib;
}

static struct mrb_context*
fiber_check(mrb_state *mrb, mrb_value fib)
{
  struct RFiber *f = fiber_ptr(fib);

  mrb_assert(f->tt == MRB_TT_FIBER);
  if (!f->cxt) {
    mrb_raise(mrb, E_FIBER_ERROR, "uninitialized Fiber");
  }
  return f->cxt;
}

static mrb_value
fiber_result(mrb_state *mrb, const mrb_value *a, mrb_int len)
{
  if (len == 0) return mrb_nil_value();
  if (len == 1) return a[0];
  return mrb_ary_new_from_values(mrb, len, a);
}

/* mark return from context modifying method */
#define MARK_CONTEXT_MODIFY(c) (c)->ci->u.keep_context = NULL

static void
fiber_check_cfunc(mrb_state *mrb, struct mrb_context *c)
{
  mrb_callinfo *ci;

  for (ci = c->ci; ci >= c->cibase; ci--) {
    if (ci->cci > 0) {
      mrb_raise(mrb, E_FIBER_ERROR, "can't cross C function boundary");
    }
  }
}

static void
fiber_check_cfunc_recursive(mrb_state *mrb, struct mrb_context *c)
{
  for (;; c = c->prev) {
    fiber_check_cfunc(mrb, c);
    if (c == mrb->root_c || !c->prev) {
      break;
    }
  }
}

static void
fiber_switch_context(mrb_state *mrb, struct mrb_context *c)
{
  if (mrb->c->fib) {
    mrb_write_barrier(mrb, (struct RBasic*)mrb->c->fib);
  }
  c->status = MRB_FIBER_RUNNING;
  mrb->c = c;
}

/* The context of the program or of a task, which is no fiber's */
#define fiber_base_p(c) (!(c)->fib || MRB_FLAG_TEST((c)->fib, MRB_FL_FIBER_BORROWED))

/* The outermost of the contexts that resumed one another down to `c` */
static struct mrb_context*
fiber_outermost(struct mrb_context *c)
{
  while (!fiber_base_p(c) && c->prev && c->prev->status == MRB_FIBER_RESUMED) {
    c = c->prev;
  }
  return c;
}

/* A fiber goes on with its `prev` when it ends. For one that was resumed that
   is its resumer. For one that was transferred to it is, as in CRuby, the
   innermost of the fibers resumed from the program or the task, which is the
   one the first transfer left. This `prev` is told by its status, which is
   MRB_FIBER_TRANSFERRED, and is there only while the fiber or one it resumed
   runs, as what it points to may be gone later. */
static void
fiber_leave(mrb_state *mrb, struct mrb_context *c)
{
  struct mrb_context *back = mrb->c;
  struct mrb_context *outer = fiber_outermost(back);

  if (!fiber_base_p(outer)) {
    back = outer->prev;
    outer->prev = NULL;
  }
  mrb->c->status = MRB_FIBER_TRANSFERRED;
  outer = fiber_outermost(c);
  if (!fiber_base_p(outer)) outer->prev = back;
}

/*
 * Argument mesg is limited to a string literal or "static const" string.
 * Also, it must be called as `return fiber_error(...)`.
 */
static mrb_value
fiber_error(mrb_state *mrb, const char *mesg)
{
  mrb_value str = mrb_str_new_static(mrb, mesg, strlen(mesg));
  mrb_value exc = mrb_exc_new_str(mrb, E_FIBER_ERROR, str);

  if (mrb->jmp) {
    mrb_exc_raise(mrb, exc);
  }

  mrb->exc = mrb_obj_ptr(exc);

  return exc;
}

/* This function must be called as `return fiber_switch(...)` */
static mrb_value
fiber_switch(mrb_state *mrb, mrb_value self, mrb_int len, const mrb_value *a, mrb_bool resume, mrb_bool vmexec)
{
  struct mrb_context *c = fiber_check(mrb, self);
  struct mrb_context *old_c = mrb->c;
  mrb_value value;

  if (resume && c == mrb->c) {
    return fiber_error(mrb, "attempt to resume the current fiber");
  }

  enum mrb_fiber_state status = c->status;
  switch (status) {
  case MRB_FIBER_CREATED:
    /* A borrowed context is CREATED while it runs, until it first switches
       fibers, so this is a call from another task and not a fiber to start:
       starting it would overwrite the frames that context is running. */
    if (MRB_FLAG_TEST(fiber_ptr(self), MRB_FL_FIBER_BORROWED)) {
      return fiber_error(mrb, "attempt to switch to a fiber of another task");
    }
    break;
  case MRB_FIBER_TRANSFERRED:
    if (resume) {
      return fiber_error(mrb, "resuming transferred fiber");
    }
    break;
  case MRB_FIBER_RUNNING:
  case MRB_FIBER_RESUMED:
    return fiber_error(mrb, "double resume");
    break;
  case MRB_FIBER_TERMINATED:
    return fiber_error(mrb, "resuming dead fiber");
    break;
  default:
    break;
  }
  fiber_check_cfunc(mrb, c);
  if (resume) {
    mrb_vm_context_nest(mrb, c);
    old_c->status = MRB_FIBER_RESUMED;
    c->prev = mrb->c;
  }
  else {
    /* a transfer runs beside the running fiber, not on top of it */
    c->base_level = old_c->base_level;
    fiber_leave(mrb, c);
  }
  fiber_switch_context(mrb, c);
  if (status == MRB_FIBER_CREATED) {
    if (!c->ci->proc) {
      return fiber_error(mrb, "double resume (current)");
    }
    if (vmexec) {
      c->ci--;                    /* pop dummy callinfo */
    }
    if (len >= 15) {
      mrb_stack_extend(mrb, 3);   /* for receiver, args and (optional) block */
      c->stbase[1] = mrb_ary_new_from_values(mrb, len, a);
      len = 15;
    }
    else {
      mrb_stack_extend(mrb, len+2); /* for receiver and (optional) block */

      mrb_value *b = c->stbase+1;
      mrb_value *e = b + len;

      while (b<e) {
        *b++ = *a++;
      }
    }
    c->cibase->n = (uint8_t)len;
    struct REnv *env = MRB_PROC_ENV(c->cibase->proc);
    if (env && env->stack) {
      value = env->stack[0];
    }
    else {
      value = mrb_top_self(mrb);
    }
    c->stbase[0] = value;
  }
  else {
    value = fiber_result(mrb, a, len);
    if (vmexec) {
      if (c->ci > c->cibase) c->ci--; /* pop dummy callinfo */
      c->ci[1].stack[0] = value;
    }
  }

  if (vmexec) {
    int cci = old_c->ci->cci;
    c->vmexec = TRUE;
    value = mrb_vm_exec(mrb, c->ci->proc, c->ci->pc);
    mrb->c = old_c;
    old_c->ci->cci = cci; /* restore values as they may have changed in Fiber.yield */
  }
  else {
    MARK_CONTEXT_MODIFY(c);
  }
  return value;
}

/*
 *  call-seq:
 *     fiber.resume(args, ...) -> obj
 *
 *  Resumes the fiber from the point at which the last `Fiber.yield`
 *  was called, or starts running it if it is the first call to
 *  `resume`. Arguments passed to resume will be the value of
 *  the `Fiber.yield` expression or will be passed as block
 *  parameters to the fiber's block if this is the first `resume`.
 *
 *  Alternatively, when resume is called it evaluates to the arguments passed
 *  to the next `Fiber.yield` statement inside the fiber's block
 *  or to the block value if it runs to completion without any
 *  `Fiber.yield`
 */
static mrb_value
fiber_resume(mrb_state *mrb, mrb_value self)
{
  const mrb_value *a;
  mrb_int len;
  mrb_bool vmexec = FALSE;

  mrb_get_args(mrb, "*!", &a, &len);
  if (mrb->c->ci->cci > 0) {
    vmexec = TRUE;
  }
  return fiber_switch(mrb, self, len, a, TRUE, vmexec);
}

MRB_API mrb_value
mrb_fiber_resume(mrb_state *mrb, mrb_value fib, mrb_int len, const mrb_value *a)
{
  return fiber_switch(mrb, fib, len, a, TRUE, TRUE);
}

/*
 *  call-seq:
 *     fiber.alive? -> true or false
 *
 *  Returns true if the fiber can still be resumed. After finishing
 *  execution of the fiber block this method will always return false.
 */
MRB_API mrb_value
mrb_fiber_alive_p(mrb_state *mrb, mrb_value self)
{
  struct mrb_context *c = fiber_check(mrb, self);
  return mrb_bool_value(c->status != MRB_FIBER_TERMINATED);
}
#define fiber_alive_p mrb_fiber_alive_p

static mrb_value
fiber_eq(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!mrb_fiber_p(other)) {
    return mrb_false_value();
  }
  return mrb_bool_value(fiber_ptr(self) == fiber_ptr(other));
}

/*
 *  call-seq:
 *      fiber.to_s      ->   string
 *      fiber.inspect   ->   string
 *
 *  Returns fiber object information as a string.
 *
 *  If the file information cannot be obtained, it is replaced with `(unknown):0`.
 *  Also, if the fiber is terminated, it will be replaced in the same way (mruby limitation).
 */
static mrb_value
fiber_to_s(mrb_state *mrb, mrb_value self)
{
  fiber_check(mrb, self);
  const struct RFiber *f = fiber_ptr(self);

  /* Cache status to avoid redundant lookups */
  enum mrb_fiber_state status = f->cxt->status;

  /* Pre-allocate buffer - 150 bytes handles typical fiber strings */
  mrb_value s = mrb_str_buf_new(mrb, 150);

  mrb_str_cat_lit(mrb, s, "#<");
  mrb_value cname = mrb_class_path(mrb, mrb_class_real(mrb_class(mrb, self)));
  if (mrb_nil_p(cname)) {
    mrb_str_cat_lit(mrb, s, "Fiber:");
  }
  else {
    mrb_str_cat_str(mrb, s, cname);
    mrb_str_cat_lit(mrb, s, ":");
  }
  mrb_str_cat_str(mrb, s, mrb_ptr_to_str(mrb, mrb_ptr(self)));

  const char *file;
  int32_t line;
  const struct RProc *p;
  if (status != MRB_FIBER_TERMINATED &&
      !MRB_PROC_CFUNC_P(p = f->cxt->cibase->proc) && !MRB_PROC_ALIAS_P(p) &&
      mrb_debug_get_position(mrb, p->body.irep, 0, &line, &file)) {
    mrb_str_cat_lit(mrb, s, " ");
    mrb_str_cat_cstr(mrb, s, file);
    mrb_str_cat_lit(mrb, s, ":");
    char buf[16];
    mrb_str_cat_cstr(mrb, s, mrb_int_to_cstr(buf, sizeof(buf), line, 10));
  }

  const char *st;
  switch (status) {
  case MRB_FIBER_CREATED:       st = "created"; break;
  case MRB_FIBER_RUNNING:       st = "resumed"; break;
  case MRB_FIBER_RESUMED:       st = "suspended by resuming"; break;
  case MRB_FIBER_SUSPENDED:     st = "suspended"; break;
  case MRB_FIBER_TRANSFERRED:   st = "suspended"; break;
  case MRB_FIBER_TERMINATED:    st = "terminated"; break;
  default:                      st = "UNKNOWN STATUS (BUG)"; break;
  }
  mrb_str_cat_lit(mrb, s, " (");
  mrb_str_cat_cstr(mrb, s, st);
  mrb_str_cat_lit(mrb, s, ")>");

  return s;
}

/*
 *  call-seq:
 *     fiber.transfer(args, ...) -> obj
 *
 *  Transfers control to receiver fiber of the method call.
 *  Unlike `resume` the receiver wouldn't be pushed to call
 * stack of fibers. Instead it will switch to the call stack of
 * transferring fiber.
 *  When resuming a fiber that was transferred to another fiber it would
 * cause double resume error. Though when the fiber is re-transferred
 * and `Fiber.yield` is called, the fiber would be resumable.
 */
static mrb_value
fiber_transfer(mrb_state *mrb, mrb_value self)
{
  struct mrb_context *c = fiber_check(mrb, self);
  const mrb_value* a;
  mrb_int len;

  fiber_check_cfunc_recursive(mrb, mrb->c);
  mrb_get_args(mrb, "*!", &a, &len);

  if (c->status == MRB_FIBER_RESUMED) {
    mrb_raise(mrb, E_FIBER_ERROR, "attempt to transfer to a resuming fiber");
  }

  /* `a` is on the stack of the fiber that is left, and there may be no other
     reference to that fiber */
  if (mrb->c->fib) mrb_gc_protect(mrb, mrb_obj_value(mrb->c->fib));

  if (c == mrb->root_c) {
    fiber_leave(mrb, c);
    fiber_switch_context(mrb, c);
    MARK_CONTEXT_MODIFY(c);
    return fiber_result(mrb, a, len);
  }

  if (c == mrb->c) {
    return fiber_result(mrb, a, len);
  }

  return fiber_switch(mrb, self, len, a, FALSE, FALSE);
}

MRB_API mrb_value
mrb_fiber_yield(mrb_state *mrb, mrb_int len, const mrb_value *a)
{
  struct mrb_context *c = mrb->c;

  if (!c->prev) {
    return fiber_error(mrb, "attempt to yield on a not resumed fiber");
  }
  if (fiber_base_p(c)) {
    return fiber_error(mrb, "can't yield from root fiber");
  }
  if (c->prev->status == MRB_FIBER_TRANSFERRED) {
    return fiber_error(mrb, "attempt to yield on a not resumed fiber");
  }

  fiber_check_cfunc(mrb, c);
  c->status = MRB_FIBER_SUSPENDED;
  fiber_switch_context(mrb, c->prev);
  c->prev = NULL;
  if (c->vmexec) {
    c->vmexec = FALSE;
    mrb->c->ci->cci = CINFO_RESUMED;
  }
  MARK_CONTEXT_MODIFY(mrb->c);
  return fiber_result(mrb, a, len);
}

/*
 *  call-seq:
 *     Fiber.yield(args, ...) -> obj
 *
 *  Yields control back to the context that resumed the fiber, passing
 *  along any arguments that were passed to it. The fiber will resume
 *  processing at this point when `resume` is called next.
 *  Any arguments passed to the next `resume` will be the
 *
 *  mruby limitation: Fiber resume/yield cannot cross C function boundary.
 *  thus you cannot yield from #initialize which is called by mrb_funcall().
 *
 *  This method cannot be called from C using `mrb_funcall()`.
 *  Use `mrb_fiber_yield()` function instead.
 */
static mrb_value
fiber_yield(mrb_state *mrb, mrb_value self)
{
  const mrb_value *a;
  mrb_int len;

  mrb_get_args(mrb, "*!", &a, &len);
  return mrb_fiber_yield(mrb, len, a);
}

/*
 *  call-seq:
 *     Fiber.current() -> fiber
 *
 *  Returns the current fiber. If you are not running in the context of
 *  a fiber this method will return the root fiber.
 */
static mrb_value
fiber_current(mrb_state *mrb, mrb_value self)
{
  if (!mrb->c->fib) {
    struct RFiber *f = MRB_OBJ_ALLOC(mrb, MRB_TT_FIBER, mrb_class_ptr(self));

    f->flags |= MRB_FL_FIBER_BORROWED;
    f->cxt = mrb->c;
    mrb->c->fib = f;
  }
  return mrb_obj_value(mrb->c->fib);
}

/*
 * Fiber storage (Ruby 3.2): a Hash of Symbol keys each fiber holds, which a
 * new fiber starts from a copy of. It is a hidden instance variable of the
 * Fiber object, so a fiber that never uses it pays nothing.
 */
static mrb_value
fiber_storage_of(mrb_state *mrb, mrb_value fib)
{
  mrb_value storage = mrb_iv_get(mrb, fib, MRB_SYM(__storage__));
  return mrb_hash_p(storage) ? storage : mrb_nil_value();
}

/* nil, or a copy of a Hash whose keys are all Symbols */
static mrb_value
fiber_storage_check(mrb_state *mrb, mrb_value storage)
{
  if (mrb_nil_p(storage)) return storage;
  if (!mrb_hash_p(storage)) {
    mrb_raise(mrb, E_TYPE_ERROR, "storage must be a hash");
  }
  mrb_value keys = mrb_hash_keys(mrb, storage);
  for (mrb_int i = 0; i < RARRAY_LEN(keys); i++) {
    mrb_value k = RARRAY_PTR(keys)[i];
    if (!mrb_symbol_p(k)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "wrong argument type %T (expected Symbol)", k);
    }
  }
  return mrb_hash_dup(mrb, storage);
}

static mrb_sym
fiber_storage_key(mrb_state *mrb, mrb_value key)
{
  if (mrb_symbol_p(key)) return mrb_symbol(key);
  if (mrb_string_p(key)) return mrb_intern_str(mrb, key);
  mrb_raisef(mrb, E_TYPE_ERROR, "%!v is not a symbol nor a string", key);
  return 0; /* not reached */
}

static void
fiber_storage_access_check(mrb_state *mrb, mrb_value self)
{
  if (!mrb->c->fib || mrb_obj_ptr(self) != (struct RObject*)mrb->c->fib) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "Fiber storage can only be accessed from the Fiber it belongs to");
  }
}

/*
 *  call-seq:
 *     Fiber[key] -> value
 *
 *  Returns the value the storage of the current fiber holds for `key`, a
 *  Symbol (or a String, taken as one), or nil.
 *
 *     Fiber[:request_id] = 1
 *     Fiber.new { Fiber[:request_id] }.resume  #=> 1
 */
static mrb_value
fiber_s_aref(mrb_state *mrb, mrb_value self)
{
  mrb_value key = mrb_get_arg1(mrb);
  mrb_sym k = fiber_storage_key(mrb, key);

  if (!mrb->c->fib) return mrb_nil_value();
  mrb_value storage = fiber_storage_of(mrb, mrb_obj_value(mrb->c->fib));
  if (mrb_nil_p(storage)) return storage;
  return mrb_hash_get(mrb, storage, mrb_symbol_value(k));
}

/*
 *  call-seq:
 *     Fiber[key] = value -> value
 *
 *  Sets `key` in the storage of the current fiber; nil removes it. Fibers
 *  this one makes from now on start from a copy that has it.
 */
static mrb_value
fiber_s_aset(mrb_state *mrb, mrb_value self)
{
  mrb_value key, val;
  mrb_get_args(mrb, "oo", &key, &val);
  mrb_sym k = fiber_storage_key(mrb, key);
  mrb_value fib = fiber_current(mrb, self);
  mrb_value storage = fiber_storage_of(mrb, fib);

  if (mrb_nil_p(val)) {
    if (!mrb_nil_p(storage)) mrb_hash_delete_key(mrb, storage, mrb_symbol_value(k));
    return val;
  }
  if (mrb_nil_p(storage)) {
    storage = mrb_hash_new(mrb);
    mrb_iv_set(mrb, fib, MRB_SYM(__storage__), storage);
  }
  mrb_hash_set(mrb, storage, mrb_symbol_value(k), val);
  return val;
}

/*
 *  call-seq:
 *     fiber.storage -> hash or nil
 *
 *  Returns a copy of the storage of the fiber, which only the fiber itself
 *  may ask for.
 */
static mrb_value
fiber_storage(mrb_state *mrb, mrb_value self)
{
  fiber_storage_access_check(mrb, self);
  mrb_value storage = fiber_storage_of(mrb, self);
  return mrb_nil_p(storage) ? storage : mrb_hash_dup(mrb, storage);
}

/*
 *  call-seq:
 *     fiber.storage = hash or nil
 *
 *  Replaces the storage of the fiber, which only the fiber itself may do.
 */
static mrb_value
fiber_storage_set(mrb_state *mrb, mrb_value self)
{
  mrb_value storage = mrb_get_arg1(mrb);

  fiber_storage_access_check(mrb, self);
  mrb_iv_set(mrb, self, MRB_SYM(__storage__), fiber_storage_check(mrb, storage));
  return storage;
}

MRB_API mrb_value
mrb_fiber_new(mrb_state *mrb, const struct RProc *p)
{
  struct RClass *c = mrb_class_get_id(mrb, MRB_SYM(Fiber));
  if (MRB_INSTANCE_TT(c) != MRB_TT_FIBER) {
    mrb_raise(mrb, E_TYPE_ERROR, "wrong Fiber class");
  }

  struct RFiber *f = MRB_OBJ_ALLOC(mrb, MRB_TT_FIBER, c);
  return init_fiber(mrb, f, p);
}

void
mrb_mruby_fiber_gem_init(mrb_state* mrb)
{
  struct RClass *c = mrb_define_class_id(mrb, MRB_SYM(Fiber), mrb->object_class);
  MRB_SET_INSTANCE_TT(c, MRB_TT_FIBER);

  mrb_define_method_id(mrb, c, MRB_SYM(initialize), fiber_init,     MRB_ARGS_KEY(1,0)|MRB_ARGS_BLOCK());
  mrb_define_method_id(mrb, c, MRB_SYM(resume),     fiber_resume,   MRB_ARGS_ANY());
  mrb_define_method_id(mrb, c, MRB_SYM(transfer),   fiber_transfer, MRB_ARGS_ANY());
  mrb_define_method_id(mrb, c, MRB_SYM_Q(alive),    fiber_alive_p,  MRB_ARGS_NONE());
  mrb_define_method_id(mrb, c, MRB_OPSYM(eq),       fiber_eq,       MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, c, MRB_SYM(to_s),       fiber_to_s,     MRB_ARGS_NONE());
  mrb_define_alias_id(mrb, c, MRB_SYM(inspect), MRB_SYM(to_s));

  mrb_define_class_method_id(mrb, c, MRB_SYM(yield), fiber_yield, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, c, MRB_SYM(current), fiber_current, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, c, MRB_OPSYM(aref), fiber_s_aref, MRB_ARGS_REQ(1));
  mrb_define_class_method_id(mrb, c, MRB_OPSYM(aset), fiber_s_aset, MRB_ARGS_REQ(2));
  mrb_define_method_id(mrb, c, MRB_SYM(storage), fiber_storage, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, c, MRB_SYM_E(storage), fiber_storage_set, MRB_ARGS_REQ(1));

  mrb_define_class_id(mrb, MRB_SYM(FiberError), E_STANDARD_ERROR);
}

void
mrb_mruby_fiber_gem_final(mrb_state* mrb)
{
}
