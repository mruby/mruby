/**
** @file mruby/proc.h - Proc class
**
** See Copyright Notice in mruby.h
*/

#ifndef MRUBY_PROC_H
#define MRUBY_PROC_H

#include "common.h"
#include <mruby/irep.h>
#include <string.h>

/**
 * Proc class
 */
MRB_BEGIN_DECL

/*
 * env object (for internal used)
 *
 * - don't create multiple envs on one ci.
 * - don't share a env to different ci.
 * - don't attach a closed env to any ci.
 */
struct REnv {
  MRB_OBJECT_HEADER;
  mrb_value *stack;
  struct mrb_context *cxt; /* if not null, it means that the stack is shared with the call frame */
  mrb_sym mid;
};

/* flags (20bits): 1(module_function):1(visibility break):2(visibility):1(given class):1(svar):6(bidx):8(stack_len)
 * The bit above the block argument index says whether the heap stack of a
 * closed env carries the special-variable slot past its locals; it is an
 * implementation detail of the core, so its accessors live in
 * mruby/internal.h (MRB_ENV_SVAR_P) rather than here.
 * The index range is 1..16. See also mrb_env_new(). */
#define MRB_ENV_SET_LEN(e,len) ((e)->flags = (((e)->flags & ~0xff)|((unsigned int)(len) & 0xff)))
#define MRB_ENV_LEN(e) ((mrb_int)((e)->flags & 0xff))
#define MRB_ENV_CLOSE(e) ((e)->cxt = NULL)
#define MRB_ENV_ONSTACK_P(e) ((e)->cxt != NULL)
#define MRB_ENV_BIDX(e) MRB_FLAGS_GET((e)->flags, 8, 6)
/* MRB_FLAGS_SET() masks to the width, so an index that does not fit is
   stored truncated rather than reaching the flag above it. That is silent,
   and this macro is public and was eight bits wide before, so a debug build
   says so instead. The tighter bound the VM itself works to, 43, is
   asserted where the VM computes the index (mrb_env_new()).
   Six bits, one fewer than it had: the bit that went is MRB_ENV_GIVEN_CLASS
   below, and every index the core stores is the 1..16 mrb_env_new() computes.
   A static inline function rather than a bare macro: mrb_assert() expands
   to nothing under release, so a macro body using it evaluates idx once in
   release and twice under MRB_DEBUG, which a public macro cannot ask a
   caller to plan around. */
static inline void
mrb_env_set_bidx(struct REnv *e, unsigned int idx)
{
  mrb_assert(idx < 64);
  MRB_FLAGS_SET(e->flags, 8, 6, idx);
}
#define MRB_ENV_SET_BIDX(e, idx) mrb_env_set_bidx((e), (unsigned int)(idx))
/* The class the scope this env belongs to runs under was given to it, the
   way `class_eval` and its kin give a block one, rather than being the class
   a method was found in.  A `def` written in that scope adds to it, and so
   does one written in a block made there, which closes over this env and
   reads the flag off it.  A constant is not looked up from it: see
   mrb_vm_cref_class() against mrb_vm_definee_class() in src/proc.c. */
#define MRB_ENV_GIVEN_CLASS_P(e) MRB_FLAG_CHECK((e)->flags, 14)
#define MRB_ENV_SET_GIVEN_CLASS(e) MRB_FLAG_ON((e)->flags, 14)
#define MRB_ENV_SET_VISIBILITY(e, vis) MRB_FLAGS_SET((e)->flags, 16, 2, vis)
#define MRB_ENV_VISIBILITY(e) MRB_FLAGS_GET((e)->flags, 16, 2)
#define MRB_ENV_VISIBILITY_BREAK_P(e) MRB_FLAG_CHECK((e)->flags, 18)
#define MRB_ENV_MODFUNC_P(e) MRB_FLAG_CHECK((e)->flags, 19)
#define MRB_ENV_SET_MODFUNC(e) MRB_FLAG_ON((e)->flags, 19)
#define MRB_ENV_CLEAR_MODFUNC(e) MRB_FLAG_OFF((e)->flags, 19)
/* copies visibility (2) + visibility-break (1) + module_function (1) = 4 bits */
#define MRB_ENV_COPY_FLAGS_FROM_CI(e, ci) MRB_FLAGS_SET((e)->flags, 16, 4, (ci)->vis)

/*
 * Returns TRUE on success.
 * If the function fails:
 * * Returns FALSE if noraise is TRUE.
 * * Raises a NoMemoryError exception if noraise is FALSE.
 */
mrb_bool mrb_env_unshare(mrb_state*, struct REnv*, mrb_bool noraise);

struct RProc {
  MRB_OBJECT_HEADER;
  union {
    const mrb_irep *irep;
    mrb_func_t func;
    mrb_sym mid;
  } body;
  const struct RProc *upper;
  union {
    struct RClass *target_class;
    struct REnv *env;
  } e;
};

/* aspec access */
#define MRB_ASPEC_REQ(a)          (((a) >> 18) & 0x1f)
#define MRB_ASPEC_OPT(a)          (((a) >> 13) & 0x1f)
#define MRB_ASPEC_REST(a)         (((a) >> 12) & 0x1)
#define MRB_ASPEC_POST(a)         (((a) >> 7) & 0x1f)
#define MRB_ASPEC_KEY(a)          (((a) >> 2) & 0x1f)
#define MRB_ASPEC_KDICT(a)        (((a) >> 1) & 0x1)
#define MRB_ASPEC_BLOCK(a)        ((a) & 1)
#define MRB_ASPEC_NOBLOCK(a)      (((a) >> 23) & 0x1)

#define MRB_PROC_CFUNC_FL 128
#define MRB_PROC_CFUNC_P(p) (((p)->flags & MRB_PROC_CFUNC_FL) != 0)
#define MRB_PROC_CFUNC(p) (p)->body.func
#define MRB_PROC_STRICT 256
#define MRB_PROC_STRICT_P(p) (((p)->flags & MRB_PROC_STRICT) != 0)
#define MRB_PROC_ORPHAN 512
#define MRB_PROC_ORPHAN_P(p) (((p)->flags & MRB_PROC_ORPHAN) != 0)
#define MRB_PROC_ENVSET 1024
#define MRB_PROC_ENV_P(p) (((p)->flags & MRB_PROC_ENVSET) != 0)
#define MRB_PROC_ENV(p) (MRB_PROC_ENV_P(p) ? (p)->e.env : NULL)
#define MRB_PROC_TARGET_CLASS(p) (MRB_PROC_ENV_P(p) ? (p)->e.env->c : (p)->e.target_class)
#define MRB_PROC_SET_TARGET_CLASS(p,tc) do {\
  if (MRB_PROC_ENV_P(p)) {\
    (p)->e.env->c = (tc);\
    mrb_field_write_barrier(mrb, (struct RBasic*)(p)->e.env, (struct RBasic*)(tc));\
  }\
  else {\
    (p)->e.target_class = (tc);\
    mrb_field_write_barrier(mrb, (struct RBasic*)p, (struct RBasic*)(tc));\
  }\
} while (0)
#define MRB_PROC_SCOPE 2048
#define MRB_PROC_SCOPE_P(p) (((p)->flags & MRB_PROC_SCOPE) != 0)
/* Where a walk up the `upper` chain looking for local variables has to
   stop.  A proc `def` made carries no env, and the locals of the scope it
   was written in are not its own.  `define_method` marks the block it
   installs a scope too, but that block keeps the closure it was made with:
   its `upper` chain is that closure chain, which is what the runtime walk
   (`uvenv()`) follows, so its locals go on up.  A scope the VM made
   (MRB_PROC_CREF, below) stays the end of the walk when it is given an env
   later: that env is its own frame's, which a bare `private` in a class
   body has it keep, and not a closure. */
#define MRB_PROC_LVAR_BOUNDARY_P(p) \
  (MRB_PROC_SCOPE_P(p) && (!MRB_PROC_ENV_P(p) || ((p)->flags & 16384) != 0))
#define MRB_PROC_NOARG 4096 /* for MRB_PROC_CFUNC_FL, aspec == MRB_ARGS_NONE() */
#define MRB_PROC_NOARG_P(p) (((p)->flags & MRB_PROC_NOARG) != 0)
/* A method written in Ruby where CRuby has a C function: its frame has no
   special variables, those of its caller are used (`Module#__share_svar`).
   The bit is MRB_PROC_NOARG on a cfunc proc. */
#define MRB_PROC_SHARE_SVAR 4096
#define MRB_PROC_SHARE_SVAR_P(p) (((p)->flags & (MRB_PROC_SHARE_SVAR | MRB_PROC_CFUNC_FL)) == MRB_PROC_SHARE_SVAR)
#define MRB_PROC_ALIAS 8192
/* A proc the VM made as a lexical scope: a class or module body, a method
   body, or an eval string given a class to run under.  What a `def` written
   in it adds to is the class the scope carries, and a walk up the `upper`
   chain looking for that class stops here.
   Not the same as MRB_PROC_SCOPE, which mrb_define_method_raw() also puts on
   a block installed by `define_method`: that block keeps the scope it was
   written in, its class along with its locals, and the walk goes on past
   it. */
#define MRB_PROC_CREF 16384
#define MRB_PROC_CREF_P(p) (((p)->flags & MRB_PROC_CREF) != 0)
/* A method body written in a block that was given the class to run under:
   a `Class.new`, `class_eval` or `instance_eval` block.  The class the proc
   carries is the given one, where a `def` in the body adds, and not its
   cref: the cref is the scope the block was written in, and a walk up the
   `upper` chain looking for the cref, or for the scopes a constant or a
   class variable is read from, passes over the proc as if it were a block.
   The bit is an aspec bit on a cfunc proc, and a walk that reads it may
   pass through one, so the test answers no for a cfunc proc. */
#define MRB_PROC_GIVEN 32768
#define MRB_PROC_GIVEN_P(p) (((p)->flags & (MRB_PROC_GIVEN | MRB_PROC_CFUNC_FL)) == MRB_PROC_GIVEN)
#define MRB_PROC_ALIAS_P(p) (((p)->flags & MRB_PROC_ALIAS) != 0)

/* Compressed aspec for cfunc procs (13 bits in RProc.flags).
 * Uses bits 0-6 and 14-19 to store a compressed argument spec.  Bits 14 and
 * 15 are also MRB_PROC_CREF and MRB_PROC_GIVEN; the two never meet, because
 * only mrb_proc_new() makes a proc that can be a scope and only
 * mrb_proc_new_cfunc() makes one that carries an aspec.  A walk that reads
 * MRB_PROC_CREF off the `upper` chain says so by stopping at
 * MRB_PROC_CFUNC_P(), and MRB_PROC_GIVEN_P() tests for a cfunc proc itself.
 * Layout: block(0) kdict(1) key(2-3) post(4-5) rest(6) opt(14-16) req(17-19)
 * Field widths are smaller than the full 24-bit aspec: req/opt max 7, post/key max 3.
 * Values exceeding the compressed range are clamped and rest is forced to 1. */
#define MRB_PROC_CASPEC_MASK  0xfc07fu  /* bits 0-6 and 14-19 */

#ifdef MRB_USE_REFINEMENTS
/* The refinement scope a proc carries, as an index+1 into mrb->refscopes
 * (0: none), packed into the flag bits an irep proc leaves unused: bits 0-6
 * and 16-19, which only a cfunc proc reads as its compressed aspec.  A scope
 * proc (MRB_PROC_CREF) carries the scope `using` gave it; a method body made
 * in a scope copies the scope's at definition, so a `using` written later
 * does not reach it; a block carries none and reads its scope's. */
#define MRB_PROC_REFSCOPE_MAX 2047
#define MRB_PROC_REFSCOPE(p) \
  (MRB_PROC_CFUNC_P(p) ? 0 : (((p)->flags & 0x7f) | (((p)->flags >> 9) & 0x780)))
#define MRB_PROC_SET_REFSCOPE(p, i) \
  ((p)->flags = ((p)->flags & ~0xf007fu) | ((i) & 0x7f) | (((i) & 0x780) << 9))
#endif

static inline uint32_t
mrb_proc_compress_aspec(mrb_aspec aspec)
{
  uint32_t req   = MRB_ASPEC_REQ(aspec);
  uint32_t opt   = MRB_ASPEC_OPT(aspec);
  uint32_t rest  = MRB_ASPEC_REST(aspec);
  uint32_t post  = MRB_ASPEC_POST(aspec);
  uint32_t key   = MRB_ASPEC_KEY(aspec);
  uint32_t kdict = MRB_ASPEC_KDICT(aspec);
  uint32_t block = MRB_ASPEC_BLOCK(aspec);

  if (req > 7 || opt > 7 || post > 3 || key > 3) {
    if (req > 7) req = 7;
    if (opt > 7) opt = 7;
    if (post > 3) post = 3;
    if (key > 3) key = 3;
    rest = 1;
  }

  return block | (kdict << 1) | (key << 2) | (post << 4) | (rest << 6)
       | (opt << 14) | (req << 17);
}

static inline mrb_aspec
mrb_proc_decompress_caspec(uint32_t flags)
{
  return (((flags >> 17) & 0x7) << 18)  /* req */
       | (((flags >> 14) & 0x7) << 13)  /* opt */
       | (((flags >> 6) & 0x1) << 12)   /* rest */
       | (((flags >> 4) & 0x3) << 7)    /* post */
       | (((flags >> 2) & 0x3) << 2)    /* key */
       | (((flags >> 1) & 0x1) << 1)    /* kdict */
       | (flags & 0x1);                 /* block */
}

static inline void
mrb_proc_set_cfunc_aspec(struct RProc *p, mrb_aspec aspec)
{
  p->flags &= ~(MRB_PROC_NOARG | MRB_PROC_CASPEC_MASK);
  if (aspec == 0) {
    p->flags |= MRB_PROC_NOARG;
  }
  else {
    p->flags |= mrb_proc_compress_aspec(aspec);
  }
}

#define mrb_proc_ptr(v)    ((struct RProc*)(mrb_ptr(v)))

struct RProc *mrb_proc_new(mrb_state*, const mrb_irep*);
MRB_API struct RProc *mrb_proc_new_cfunc(mrb_state*, mrb_func_t);
MRB_API struct RProc *mrb_closure_new_cfunc(mrb_state *mrb, mrb_func_t func, int nlocals);

/* following functions are defined in mruby-proc-ext so please include it when using */
MRB_API struct RProc *mrb_proc_new_cfunc_with_env(mrb_state *mrb, mrb_func_t func, mrb_int argc, const mrb_value *argv);
MRB_API mrb_value mrb_proc_cfunc_env_get(mrb_state *mrb, mrb_int idx);
/* old name */
#define mrb_cfunc_env_get(mrb, idx) mrb_proc_cfunc_env_get(mrb, idx)

#define MRB_METHOD_FUNC_FL    (1 << 24)
#define MRB_METHOD_PUBLIC_FL  0
#define MRB_METHOD_PRIVATE_FL (1 << 25)
#define MRB_METHOD_PROTECTED_FL (1 << 26)
#define MRB_METHOD_VDEFAULT_FL ((1 << 25) | (1 << 26))
#define MRB_METHOD_VISIBILITY_MASK ((1 << 25) | (1 << 26))

#define MRB_METHOD_FUNC_P(m) ((m).flags&MRB_METHOD_FUNC_FL)
#define MRB_METHOD_FUNC(m) ((m).as.func)
#define MRB_METHOD_FROM_FUNC(m,fn) do{(m).flags=MRB_METHOD_FUNC_FL;(m).as.func=(fn);}while(0)
#define MRB_METHOD_FROM_PROC(m,pr) do{(m).flags=0;(m).as.proc=(pr);}while(0)
#define MRB_METHOD_PROC_P(m) (!MRB_METHOD_FUNC_P(m))
#define MRB_METHOD_PROC(m) ((m).as.proc)
#define MRB_METHOD_UNDEF_P(m) ((m).as.proc==NULL)
/* A method whose body is `mrb_notimplement_m` stands for a feature the build
   does not have (`IO#pread` where there is no pread(2), etc.). It is defined,
   so it is listed and can be taken as a `Method`, but `respond_to?` answers
   false for it, as CRuby does for a method defined with `rb_f_notimplement`.
   The body is the mark: a table entry in ROM cannot be written at startup,
   and no flag bit is spent. */
#define MRB_METHOD_NOTIMPL_P(m) (MRB_METHOD_FUNC_P(m) && MRB_METHOD_FUNC(m)==mrb_notimplement_m)
#define MRB_METHOD_VISIBILITY(m) ((m).flags & MRB_METHOD_VISIBILITY_MASK)
#define MRB_SET_VISIBILITY_FLAGS(f,v) ((f)=(((f)&~MRB_METHOD_VISIBILITY_MASK)|(v)))
#define MRB_METHOD_SET_VISIBILITY(m,v) MRB_SET_VISIBILITY_FLAGS((m).flags,(v))

#define MRB_METHOD_CFUNC_P(m) (MRB_METHOD_FUNC_P(m) || (MRB_METHOD_PROC(m)?(MRB_PROC_CFUNC_P(MRB_METHOD_PROC(m))):FALSE))
/* use MRB_METHOD_CFUNC(m) only when MRB_METHOD_CFUNC_P(m) is true */
#define MRB_METHOD_CFUNC(m) (MRB_METHOD_FUNC_P(m)?MRB_METHOD_FUNC(m):MRB_PROC_CFUNC(MRB_METHOD_PROC(m)))

MRB_API mrb_value mrb_load_proc(mrb_state *mrb, const struct RProc *proc);

/**
 *  It can be used to isolate top-level scopes referenced by blocks generated by
 *  `mrb_load_string_cxt()` or similar called before entering the mruby VM (e.g. from `main()`).
 *  In that case, the `ci` parameter should be `mrb->c->cibase`.
 *
 *      #include <mruby.h>
 *      #include <mruby/compile.h>
 *      #include <mruby/proc.h>
 *
 *      int
 *      main(int argc, char **argv)
 *      {
 *        mrb_state *mrb;
 *        mrb_ccontext *cxt;
 *        mrb_value blk, ret;
 *
 *        mrb = mrb_open();
 *        cxt = mrb_ccontext_new(mrb);
 *        blk = mrb_load_string_cxt(mrb, "x, y, z = 1, 2, 3; proc { [x, y, z] }", cxt);
 *        mrb_vm_ci_env_clear(mrb, mrb->c->cibase);
 *        mrb_load_string_cxt(mrb, "x, y, z = 4, 5, 6", cxt);
 *        ret = mrb_funcall(mrb, blk, "call", 0);
 *        mrb_p(mrb, ret);  // => [1, 2, 3]
 *                          // => [4, 5, 6] if `mrb_vm_ci_env_clear()` is commented out
 *        mrb_ccontext_free(mrb, cxt);
 *        mrb_close(mrb);
 *
 *        return 0;
 *      }
 *
 *  The top-level local variable names stored in `mrb_ccontext` are retained.
 *  Use also `mrb_ccontext_cleanup_local_variables()` at the same time, if necessary.
 */
MRB_API void mrb_vm_ci_env_clear(mrb_state *mrb, mrb_callinfo *ci);

void mrb_vm_ci_proc_set(mrb_callinfo *ci, const struct RProc *p);
struct RClass * mrb_vm_ci_target_class(const mrb_callinfo *ci);
void mrb_vm_ci_target_class_set(mrb_callinfo *ci, struct RClass *tc);
struct REnv * mrb_vm_ci_env(const mrb_callinfo *ci);
void mrb_vm_ci_env_set(mrb_callinfo *ci, struct REnv *e);

MRB_END_DECL

#endif  /* MRUBY_PROC_H */
