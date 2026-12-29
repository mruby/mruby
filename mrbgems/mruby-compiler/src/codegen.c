
#include <assert.h>
#include <math.h>
#include <string.h>
#include "../include/mrc_irep.h"
#include "../include/mrc_ccontext.h"
#include "../include/mrc_parser_util.h"
#include "../include/mrc_throw.h"
#include "../include/mrc_opcode.h"
#include "../include/mrc_presym.h"
#include "../include/mrc_pool.h"
#include "../include/mrc_dump.h"
#include "../include/mrc_debug.h"
#include "../include/mrc_irep_pool_type.h"

#if defined(MRC_TARGET_MRUBY)
#include "../include/mrc_proc.h"
#include <mruby/error.h>
#endif

#ifdef MRBC_REQUIRE_32BIT_ALIGNMENT
#include <mrubyc.h>
#define printf(...) console_printf(__VA_ARGS__)
#else
#define printf(n) ((void)0)
#endif

/**
 * Function requires n arguments.
 *
 * @param n
 *      The number of required arguments.
 */
#define MRC_ARGS_REQ(n)     ((mrc_aspec)((n)&0x1f) << 18)

/**
 * Function takes n optional arguments
 *
 * @param n
 *      The number of optional arguments.
 */
#define MRC_ARGS_OPT(n)     ((mrc_aspec)((n)&0x1f) << 13)

/**
 * Function takes n1 mandatory arguments and n2 optional arguments
 *
 * @param n1
 *      The number of required arguments.
 * @param n2
 *      The number of optional arguments.
 */
#define MRC_ARGS_ARG(n1,n2)   (MRC_ARGS_REQ(n1)|MRC_ARGS_OPT(n2))

/** rest argument */
#define MRC_ARGS_REST()     ((mrc_aspec)(1 << 12))

/** required arguments after rest */
#define MRC_ARGS_POST(n)    ((mrc_aspec)((n)&0x1f) << 7)

/** keyword arguments (n of keys, kdict) */
#define MRC_ARGS_KEY(n1,n2) ((mrc_aspec)((((n1)&0x1f) << 2) | ((n2)?(1<<1):0)))

/**
 * Function takes a block argument
 */
#define MRC_ARGS_BLOCK()    ((mrc_aspec)1)

/* Function does not accept a block (&nil) */
#define MRC_ARGS_NOBLOCK()  ((mrc_aspec)(1 << 23))

/**
 * Function accepts any number of arguments
 */
#define MRC_ARGS_ANY()      MRC_ARGS_REST()

/**
 * Function accepts no arguments
 */
#define MRC_ARGS_NONE()     ((mrc_aspec)0)


#ifdef MRC_ENDIAN_BIG
# define MRC_ENDIAN_LOHI(a,b) a b
#else
# define MRC_ENDIAN_LOHI(a,b) b a
#endif
#ifndef MRC_CODEGEN_LEVEL_MAX
#define MRC_CODEGEN_LEVEL_MAX 256
#endif

enum looptype {
  LOOP_NORMAL,
  LOOP_BLOCK,
  LOOP_FOR,
  LOOP_BEGIN,
  LOOP_RESCUE,
};

struct loopinfo {
  enum looptype type;
  uint32_t pc0;                 /* `next` destination */
  uint32_t pc1;                 /* `redo` destination */
  uint32_t pc2;                 /* `break` destination */
  int reg;                      /* destination register */
  struct loopinfo *prev;
};

typedef struct scope {
  mrc_pool *mpool; // -> *page

  struct scope *prev;

  mrc_constant_id_list *lv;

  uint16_t sp;
  uint32_t pc;
  uint32_t lastpc;
  uint32_t lastlabel;
  uint16_t ainfo:15;
  mrc_bool mscope:1;
  uint32_t aspec;               /* the operand of this scope's `OP_ENTER` */

  struct loopinfo *loop;
  const char *filename;
  uint16_t lineno;
  const uint8_t *loc;           /* start of the node being compiled */

  mrc_code *iseq;
  uint16_t *lines;
  uint32_t icapa;

  mrc_irep *irep;
  mrc_pool_value *pool;
  mrc_sym *syms;
  /* Open-addressing indexes over pool/syms (entry index + 1, 0 = empty),
     built once a table grows past a small threshold so that deduplicating
     each new literal/symbol stays near-constant instead of rescanning the
     whole table. NULL while the table is small enough to scan linearly. */
  uint32_t *pool_index;
  uint32_t pool_index_capa;
  uint32_t *sym_index;
  uint32_t sym_index_capa;
  mrc_irep **reps;
  struct mrc_irep_catch_handler *catch_table;
  uint32_t pcapa, scapa, rcapa;

  uint16_t nlocals;
  uint16_t nregs;
  int ai;

  int debug_start_pos;
  uint16_t filename_index;
  mrc_ccontext* c;

  int rlev;                     /* recursion levels */
  uint16_t for_depth;           /* number of for-loop scopes above */

  /* Kept in the scope generate_code() made: the scope being compiled, from
     which the scopes are given back when an error leaves the codegen */
  struct scope *innermost;
} mrc_codegen_scope;

static void codegen(mrc_codegen_scope *s, mrc_node *tree, int val);

static mrc_codegen_scope*
scope_root(mrc_codegen_scope *s)
{
  while (s->prev) s = s->prev;
  return s;
}

/* Give back the scopes from s up to the one generate_code() made, and answer
   that one, which generate_code() gives back itself.  scope_finish() hands
   the buffers of a scope to its irep one at a time and clears each one it
   has handed over, so a scope finishing when the error came is taken apart
   without freeing anything twice. */
static mrc_codegen_scope*
scope_unwind(mrc_codegen_scope *s)
{
  while (s->prev) {
    mrc_codegen_scope *tmp = s->prev;
    if (s->irep) {
      mrc_free(s->c, s->iseq);
      if (s->pool) {
        for (int i=0; i<s->irep->plen; i++) {
          mrc_pool_value *pv = &s->pool[i];
          if ((pv->tt & 0x3) == IREP_TT_STR || pv->tt == IREP_TT_BIGINT) {
            mrc_free(s->c, (void*)pv->u.str);
          }
        }
        mrc_free(s->c, s->pool);
      }
      mrc_free(s->c, s->syms);
      mrc_free(s->c, s->pool_index);
      mrc_free(s->c, s->sym_index);
      mrc_free(s->c, s->catch_table);
      if (s->reps) {
        /* Compiler ireps are singly owned (refcnt is only ever set to 1), so
           freeing each child outright is equivalent to decref-to-zero. */
        for (int i=0; i<s->irep->rlen; i++) {
          if (s->reps[i])
            mrc_irep_free(s->c, (mrc_irep*)s->reps[i]);
        }
        mrc_free(s->c, s->reps);
      }
      mrc_free(s->c, s->lines);
    }
    mrc_pool_close(s->mpool);
    s = tmp;
  }
  return s;
}

static void
codegen_error(mrc_codegen_scope *s, const char *message)
{
  if (!s) return;
  s->c->capture_errors = TRUE;

  mrc_diagnostic_list_append(s->c, s->loc, message, MRC_GENERATOR_ERROR);

#ifndef MRC_NO_STDIO
  if (!s->c->quiet_errors) {
    if (s->filename && s->lineno) {
      const char *filename = (const char *)s->filename;
      fprintf(stderr, "%s:%d: %s\n", filename, s->lineno, message);
    }
    else {
      fprintf(stderr, "%s\n", message);
    }
  }
#endif
  s = scope_unwind(s);
  MRC_THROW(s->c->jmp);
}

static void*
codegen_palloc(mrc_codegen_scope *s, size_t len)
{
  void *p = mrc_pool_alloc(s->mpool, len);

  if (!p) codegen_error(s, "pool memory allocation");
  return p;
}

static void*
codegen_realloc(mrc_codegen_scope *s, void *p, size_t oldlen, size_t newlen)
{
  p = mrc_pool_realloc(s->mpool, p, oldlen, newlen);

  if (!p && 0 < newlen) codegen_error(s, "pool memory reallocation");
  return p;
}

static void
check_no_ext_ops(mrc_codegen_scope *s, uint16_t a, uint16_t b)
{
  if (s->c->no_ext_ops && (a | b) > 0xff) {
    codegen_error(s, "need OP_EXTs instruction (currently OP_EXTs are prohibited)");
  }
}

static int
new_label(mrc_codegen_scope *s)
{
  return s->lastlabel = s->pc;
}

static void
emit_B(mrc_codegen_scope *s, uint32_t pc, uint8_t i)
{
  if (pc >= s->icapa) {
    if (pc == UINT32_MAX) {
      codegen_error(s, "too big code block");
    }
    if (pc >= UINT32_MAX / 2) {
      pc = UINT32_MAX;
    }
    else {
      s->icapa *= 2;
    }
    s->iseq = (mrc_code*)mrc_realloc(s->c, s->iseq, sizeof(mrc_code)*s->icapa);
    if (s->lines) {
      s->lines = (uint16_t*)mrc_realloc(s->c, s->lines, sizeof(uint16_t)*s->icapa);
    }
  }
  if (s->lines) {
    if (s->lineno > 0 || pc == 0)
      s->lines[pc] = s->lineno;
    else
      s->lines[pc] = s->lines[pc-1];
  }
  s->iseq[pc] = i;
}

static void
emit_S(mrc_codegen_scope *s, int pc, uint16_t i)
{
  uint8_t hi = i>>8;
  uint8_t lo = i&0xff;

  emit_B(s, pc,   hi);
  emit_B(s, pc+1, lo);
}

static void
gen_B(mrc_codegen_scope *s, uint8_t i)
{
  emit_B(s, s->pc, i);
  s->pc++;
}

static void
gen_S(mrc_codegen_scope *s, uint16_t i)
{
  emit_S(s, s->pc, i);
  s->pc += 2;
}

static void
genop_0(mrc_codegen_scope *s, mrc_code i)
{
  s->lastpc = s->pc;
  gen_B(s, i);
}

static void
genop_1(mrc_codegen_scope *s, mrc_code i, uint16_t a)
{
  s->lastpc = s->pc;
  check_no_ext_ops(s, a, 0);
  if (a > 0xff) {
    gen_B(s, OP_EXT1);
    gen_B(s, i);
    gen_S(s, a);
  }
  else {
    gen_B(s, i);
    gen_B(s, (uint8_t)a);
  }
}

static void
genop_2(mrc_codegen_scope *s, mrc_code i, uint16_t a, uint16_t b)
{
  s->lastpc = s->pc;
  check_no_ext_ops(s, a, b);
  if (a > 0xff && b > 0xff) {
    gen_B(s, OP_EXT3);
    gen_B(s, i);
    gen_S(s, a);
    gen_S(s, b);
  }
  else if (b > 0xff) {
    gen_B(s, OP_EXT2);
    gen_B(s, i);
    gen_B(s, (uint8_t)a);
    gen_S(s, b);
  }
  else if (a > 0xff) {
    gen_B(s, OP_EXT1);
    gen_B(s, i);
    gen_S(s, a);
    gen_B(s, (uint8_t)b);
  }
  else {
    gen_B(s, i);
    gen_B(s, (uint8_t)a);
    gen_B(s, (uint8_t)b);
  }
}

static void
genop_3(mrc_codegen_scope *s, mrc_code i, uint16_t a, uint16_t b, uint16_t c)
{
  genop_2(s, i, a, b);
  gen_B(s, (uint8_t)c);
}

static void
genop_2S(mrc_codegen_scope *s, mrc_code i, uint16_t a, uint16_t b)
{
  genop_1(s, i, a);
  gen_S(s, b);
}

static void
genop_2SS(mrc_codegen_scope *s, mrc_code i, uint16_t a, uint32_t b)
{
  genop_1(s, i, a);
  gen_S(s, b>>16);
  gen_S(s, b&0xffff);
}

static void
genop_W(mrc_codegen_scope *s, mrc_code i, uint32_t a)
{
  uint8_t a1 = (a>>16) & 0xff;
  uint8_t a2 = (a>>8) & 0xff;
  uint8_t a3 = a & 0xff;

  s->lastpc = s->pc;
  gen_B(s, i);
  gen_B(s, a1);
  gen_B(s, a2);
  gen_B(s, a3);
}

#define NOVAL  0
#define VAL    1

#define nregs_update do {if (s->sp > s->nregs) s->nregs = s->sp;} while (0)

/* An operator instruction answers itself while the operator is the builtin
   one and sends otherwise, and the send needs the block slot after its two
   operands: R[a] receiver, R[a+1] operand, R[a+2] block.  Pattern-matching
   code emits operators at registers the surrounding frame may not reach,
   so the slot is reserved here rather than by a push the code has no use
   for. */
static void
binop_reserve(mrc_codegen_scope *s, int a)
{
  if (s->nregs < a + 3) s->nregs = a + 3;
}
static void
push_n_(mrc_codegen_scope *s, int n)
{
  if (s->sp+n >= 0xffff) {
    codegen_error(s, "too complex expression");
  }
  s->sp+=n;
  nregs_update;
}

static void
pop_n_(mrc_codegen_scope *s, int n)
{
  if ((int)s->sp-n < 0) {
    codegen_error(s, "stack pointer underflow");
  }
  s->sp-=n;
}

#define push() push_n_(s,1)
#define push_n(n) push_n_(s,n)
#define pop() pop_n_(s,1)
#define pop_n(n) pop_n_(s,n)
#define cursp() (s->sp)

static mrc_irep*
mrc_add_irep(mrc_ccontext *c)
{
  static const mrc_irep mrc_irep_zero = { 0 };
  mrc_irep *irep = (mrc_irep *)mrc_malloc(c, sizeof(mrc_irep));
  *irep = mrc_irep_zero;
  irep->refcnt = 1;
  return irep;
}

static void
scope_add_irep(mrc_codegen_scope *s)
{
  mrc_irep *irep;
  mrc_codegen_scope *prev = s->prev;
  if (prev->irep == NULL) {
    irep = mrc_add_irep(s->c);
    prev->irep = s->irep = irep;
    return;
  }
  else {
    if (prev->irep->rlen == UINT16_MAX) {
      codegen_error(s, "too many nested blocks/methods");
    }
    /* room first, so that the irep is in prev->reps, where scope_unwind()
       finds it, as soon as it exists */
    if (prev->irep->rlen == prev->rcapa) {
      prev->reps = (mrc_irep **)mrc_realloc(s->c, prev->reps, sizeof(mrc_irep *)*prev->rcapa*2);
      prev->rcapa *= 2;
    }
    s->irep = irep = mrc_add_irep(s->c);
    prev->reps[prev->irep->rlen++] = irep;
  }
}

#if defined(MRC_TARGET_MRUBY)
struct scope_alloc_args {
  mrc_pool *pool;
  mrc_codegen_scope *s;
};

static mrb_value
scope_alloc_body(mrb_state *mrb, void *data)
{
  struct scope_alloc_args *a = (struct scope_alloc_args *)data;

  (void)mrb;
  a->s = (mrc_codegen_scope *)mrc_pool_alloc(a->pool, sizeof(mrc_codegen_scope));
  return mrb_nil_value();
}
#endif

/* A scope is the first thing its pool holds.  The pool page is allocated
   with mrb_malloc(), which raises when it fails, and the pool would be lost
   with the raise: give it back on the way.  Caught through
   mrb_protect_error() rather than MRB_TRY, which is C++ where mruby is built
   with C++ exceptions and this file is not. */
static mrc_codegen_scope*
scope_alloc(mrc_ccontext *c, mrc_pool *pool)
{
#if defined(MRC_TARGET_MRUBY)
  mrb_state *mrb = c->mrb;

  if (pool && mrb && mrb->jmp) {
    struct scope_alloc_args a = { pool, NULL };
    mrb_bool failed;
    mrb_value exc = mrb_protect_error(mrb, scope_alloc_body, &a, &failed);

    if (failed) {
      mrc_pool_close(pool);
      mrb_exc_raise(mrb, exc);
    }
    return a.s;
  }
#else
  (void)c;
#endif
  return (mrc_codegen_scope *)mrc_pool_alloc(pool, sizeof(mrc_codegen_scope));
}

static mrc_codegen_scope *
scope_new(mrc_ccontext *c, mrc_codegen_scope *prev, mrc_constant_id_list *nlv)
{
  static const mrc_codegen_scope codegen_scope_zero = { 0 };
  mrc_pool *pool = mrc_pool_open(c);
  mrc_codegen_scope *s = scope_alloc(c, pool);
  if (!s) {
    mrc_pool_close(pool);
    if (prev)
      codegen_error(prev, "unexpected scope");
    return NULL;
  }
  *s = codegen_scope_zero;
  if (prev) {
    s->c = prev->c;
  } else {
    s->c = c;
  }
  s->mpool = pool;
  if (!prev) {
    s->innermost = s;
    return s;
  }
  s->prev = prev;
  /* What this scope takes from here on is given back with it if an error
     leaves the codegen; see generate_code() */
  scope_root(prev)->innermost = s;
  s->ainfo = 0;
  s->mscope = 0;
  /* inherited before the first check that can fail, so that a scope refused
     here is still named on standard error */
  s->filename = prev->filename;
  s->lineno = prev->lineno;
  s->loc = prev->loc;

  scope_add_irep(s);

  s->rcapa = 8;
  s->reps = (mrc_irep **)mrc_malloc(c, sizeof(mrc_irep *)*s->rcapa);
  s->icapa = 1024;
  s->iseq = (mrc_code *)mrc_malloc(c, sizeof(mrc_code)*s->icapa);
  s->pcapa = 32;
  s->pool = (mrc_pool_value *)mrc_malloc(c, sizeof(mrc_pool_value)*s->pcapa);
  s->scapa = 256;
  s->syms = (mrc_sym *)mrc_malloc(c, sizeof(mrc_sym)*s->scapa);
  if (nlv == NULL) {
    /* for-loop scope: empty lv so search_upvar skips this scope,
       but mirror parent's register layout */
    s->lv = NULL;
    s->sp = prev->nlocals;
    s->nlocals = s->nregs = s->sp;
    if (prev->irep->lv) {
      size_t lv_size = sizeof(mrc_sym) * (s->nlocals - 1);
      s->irep->lv = (mrc_sym *)mrc_malloc(c, lv_size);
      memcpy(s->irep->lv, prev->irep->lv, lv_size);
    }
    else {
      s->irep->lv = NULL;
    }
  }
  else {
    if (nlv->size >= UINT8_MAX) {
      codegen_error(s, "too many local variables");
    }
    /* the same bound new_sym() applies: the lv record is dumped with a 16-bit
       name length, and the glue interns every lv name into an mrb_sym, which
       raises past the parser (leaking it) for a name this long */
    for (size_t i = 0; i < nlv->size; i++) {
      mrc_int nlen = 0;
      if (nlv->ids[i] == PM_CONSTANT_ID_UNSET) continue; /* an unnamed slot */
      if (mrc_sym_name_len(c, nlv->ids[i], &nlen) && nlen >= MRC_DUMP_NULL_SYM_LEN) {
        codegen_error(s, "local variable name too long");
      }
    }
    s->lv = nlv;
    s->sp += nlv->size + 1; /* add self */
    s->nlocals = s->nregs = s->sp;
    mrc_sym *lv;
    size_t size = sizeof(mrc_sym) * nlv->size;
    if (0 < size) {
      s->irep->lv = lv = (mrc_sym *)mrc_malloc(c, sizeof(mrc_sym) * (s->nlocals - 1));
      memcpy(lv, nlv->ids, size);
    }
    else {
      s->irep->lv = lv = NULL;
    }
    mrc_assert(nlv->size < UINT16_MAX);
  }

  int ai = mrc_gc_arena_save(c);
  s->ai = ai;
  if (s->filename) {
    s->lines = (uint16_t *)mrc_malloc(c, sizeof(uint16_t)*s->icapa);
  }

  /* degug info */
  s->debug_start_pos = 0;
  if (s->filename) {
    mrc_debug_info_alloc(c, s->irep);
  }
  else {
    s->irep->debug_info = NULL;
  }
  s->c = prev->c;
  s->filename_index = prev->filename_index;
  s->rlev = prev->rlev + 1;
  return s;
}

static mrc_bool
no_optimize(mrc_codegen_scope *s)
{
  if (s && s->c && s->c->no_optimize)
    return TRUE;
  return FALSE;
}

/* The operand format of each instruction, for mrc_decode_insn() */
enum { FMT_Z, FMT_B, FMT_BB, FMT_BBB, FMT_BS, FMT_BSS, FMT_S, FMT_W };
static const uint8_t mrc_insn_fmt[] = {
#define OPCODE(_,x) FMT_ ## x,
#include "mrc_ops.h"
#undef OPCODE
};

/* Decode one instruction, with its OP_EXT1..3 prefix if any.  EXT1 widens
   the 1st operand (a) to 16 bits, EXT2 a 2nd operand (b) of 8 bits, and
   EXT3 both, except that it leaves the lone operand of a B instruction. */
struct mrc_insn_data
mrc_decode_insn(const mrc_code *pc)
{
  struct mrc_insn_data data = { 0 };
  if (pc == 0) return data;
  data.addr = pc;
  uint8_t insn = READ_B();
  int ext = 0;
  if (OP_EXT1 <= insn && insn <= OP_EXT3) {
    ext = insn - OP_EXT1 + 1;
    insn = READ_B();
  }
  uint8_t fmt = insn < sizeof(mrc_insn_fmt) ? mrc_insn_fmt[insn] : FMT_Z;
  mrc_bool wide_a = (ext & 1) && !(fmt == FMT_B && ext == 3);
  mrc_bool wide_b = (ext & 2) != 0;

  switch (fmt) {
  case FMT_B:
    data.a = wide_a ? READ_S() : READ_B();
    break;
  case FMT_BB:
  case FMT_BBB:
    data.a = wide_a ? READ_S() : READ_B();
    data.b = wide_b ? READ_S() : READ_B();
    if (fmt == FMT_BBB) data.cc = READ_B();
    break;
  case FMT_BS:
  case FMT_BSS:
    data.a = wide_a ? READ_S() : READ_B();
    data.b = READ_S();
    if (fmt == FMT_BSS) data.cc = READ_S();
    break;
  case FMT_S:
    data.a = READ_S();
    break;
  case FMT_W:
    data.a = READ_W();
    break;
  default:
    break;
  }
  data.insn = insn;
  data.next = pc;
  return data;
}

#undef OPCODE
#define Z 1
#define S 3
#define W 4
#define OPCODE(_,x) x,
/* instruction sizes */
static uint8_t mrc_insn_size[] = {
#define B 2
#define BB 3
#define BBB 4
#define BS 4
#define BSS 6
#include "mrc_ops.h"
#undef B
#undef BB
#undef BBB
#undef BS
#undef BSS
};
/* EXT1 instruction sizes */
static uint8_t mrc_insn_size1[] = {
#define B 3
#define BB 4
#define BBB 5
#define BS 5
#define BSS 7
#include "mrc_ops.h"
#undef B
#undef BS
#undef BSS
};
/* EXT2 instruction sizes */
static uint8_t mrc_insn_size2[] = {
#define B 2
#define BS 4
#define BSS 6
#include "mrc_ops.h"
#undef B
#undef BB
#undef BBB
#undef BS
#undef BSS
};
/* EXT3 instruction sizes */
#define B 3
#define BB 5
#define BBB 6
#define BS 5
#define BSS 7
static uint8_t mrc_insn_size3[] = {
#include "mrc_ops.h"
};
#undef B
#undef BB
#undef BBB
#undef BS
#undef BSS
#undef OPCODE

static const mrc_code*
mrc_prev_pc(mrc_codegen_scope *s, const mrc_code *pc)
{
  const mrc_code *prev_pc = NULL;
  const mrc_code *i = s->iseq;

  while (i<pc) {
    uint8_t insn = i[0];
    prev_pc = i;
    switch (insn) {
    case OP_EXT1:
      i += mrc_insn_size1[i[1]] + 1;
      break;
    case OP_EXT2:
      i += mrc_insn_size2[i[1]] + 1;
      break;
    case OP_EXT3:
      i += mrc_insn_size3[i[1]] + 1;
      break;
    default:
      i += mrc_insn_size[insn];
      break;
    }
  }
  return prev_pc;
}

#define pc_addr(s) &((s)->iseq[(s)->pc])
#define addr_pc(s, addr) (uint32_t)((addr) - s->iseq)
#define rewind_pc(s) s->pc = s->lastpc

static struct mrc_insn_data
mrc_last_insn(mrc_codegen_scope *s)
{
  if (s->pc == 0) {
    struct mrc_insn_data data = { OP_NOP, 0, 0, 0, NULL, NULL };
    return data;
  }
  return mrc_decode_insn(&s->iseq[s->lastpc]);
}

static mrc_bool
get_int_operand(mrc_codegen_scope *s, struct mrc_insn_data *data, mrc_int *n)
{
  switch (data->insn) {
  case OP_LOADI__1:
    *n = -1;
    return TRUE;

  case OP_LOADINEG:
    *n = -data->b;
    return TRUE;

  case OP_LOADI_0: case OP_LOADI_1: case OP_LOADI_2: case OP_LOADI_3:
  case OP_LOADI_4: case OP_LOADI_5: case OP_LOADI_6: case OP_LOADI_7:
    *n = data->insn - OP_LOADI_0;
    return TRUE;

  case OP_LOADI8:
  case OP_LOADI16:
    *n = (int16_t)data->b;
    return TRUE;

  case OP_LOADI32:
    *n = (int32_t)((uint32_t)data->b<<16)+data->cc;
    return TRUE;

  case OP_LOADL:
    {
      mrc_pool_value *pv = &s->pool[data->b];

      if (pv->tt == IREP_TT_INT32) {
        *n = (mrc_int)pv->u.i32;
      }
#ifdef MRC_INT64
      else if (pv->tt == IREP_TT_INT64) {
        *n = (mrc_int)pv->u.i64;
      }
#endif
      else {
        return FALSE;
      }
    }
    return TRUE;

  default:
    return FALSE;
  }
}

static mrc_bool
no_peephole(mrc_codegen_scope *s)
{
  return no_optimize(s) || s->lastlabel == s->pc || s->pc == 0 || s->pc == s->lastpc;
}

#define JMPLINK_START UINT32_MAX

static void
gen_jmpdst(mrc_codegen_scope *s, uint32_t pc)
{
  /* A jump that starts a link chain has no destination yet. Its operand is
     the end-of-chain marker 0, which dispatch() reads as such; a link always
     points back to an earlier operand, so it never encodes as 0. Encoding
     the marker as a jump to address 0 instead made every new chain fail
     with "too big jump offset" once the code passed 32KB. */
  if (pc == JMPLINK_START) {
    gen_S(s, 0);
    return;
  }
  uint32_t pos2 = s->pc+2;
  int32_t off = pc - pos2;

  if (off > INT16_MAX || INT16_MIN > off) {
    codegen_error(s, "too big jump offset");
  }
  gen_S(s, (uint16_t)off);
}

static uint32_t
genjmp(mrc_codegen_scope *s, mrc_code i, uint32_t pc)
{
  uint32_t pos;

  genop_0(s, i);
  pos = s->pc;
  gen_jmpdst(s, pc);
  return pos;
}

#define genjmp_0(s,i) genjmp(s,i,JMPLINK_START)

static uint32_t
genjmp2(mrc_codegen_scope *s, mrc_code i, uint16_t a, uint32_t pc, int val)
{
  uint32_t pos;

  if (!no_peephole(s) && !val) {
    struct mrc_insn_data data = mrc_last_insn(s);

    switch (data.insn) {
    case OP_MOVE:
      if (data.a == a && data.a > s->nlocals) {
        rewind_pc(s);
        a = data.b;
      }
      break;
    case OP_LOADNIL:
    case OP_LOADFALSE:
      if (data.a == a || data.a > s->nlocals) {
        s->pc = addr_pc(s, data.addr);
        if (i == OP_JMPNOT || (i == OP_JMPNIL && data.insn == OP_LOADNIL)) {
          return genjmp(s, OP_JMP, pc);
        }
        else {                  /* OP_JMPIF */
          return JMPLINK_START;
        }
      }
      break;
    case OP_LOADTRUE: case OP_LOADI8: case OP_LOADINEG: case OP_LOADI__1:
    case OP_LOADI_0: case OP_LOADI_1: case OP_LOADI_2: case OP_LOADI_3:
    case OP_LOADI_4: case OP_LOADI_5: case OP_LOADI_6: case OP_LOADI_7:
      if (data.a == a || data.a > s->nlocals) {
        s->pc = addr_pc(s, data.addr);
        if (i == OP_JMPIF) {
          return genjmp(s, OP_JMP, pc);
        }
        else {                  /* OP_JMPNOT and OP_JMPNIL */
          return JMPLINK_START;
        }
      }
      break;
    }
  }

  if (a > 0xff) {
    check_no_ext_ops(s, a, 0);
    gen_B(s, OP_EXT1);
    genop_0(s, i);
    gen_S(s, a);
  }
  else {
    genop_0(s, i);
    gen_B(s, (uint8_t)a);
  }
  pos = s->pc;
  gen_jmpdst(s, pc);
  return pos;
}

#define genjmp2_0(s,i,a,val) genjmp2(s,i,a,JMPLINK_START,val)

static int new_lit_int(mrc_codegen_scope *s, mrc_int num);

static void
gen_int(mrc_codegen_scope *s, uint16_t dst, mrc_int i)
{
  if (i < 0) {
    if (i == -1) genop_1(s, OP_LOADI__1, dst);
    else if (i >= -0xff) genop_2(s, OP_LOADINEG, dst, (uint16_t)-i);
    else if (i >= INT16_MIN) genop_2S(s, OP_LOADI16, dst, (uint16_t)i);
    else if (i >= INT32_MIN) genop_2SS(s, OP_LOADI32, dst, (uint32_t)i);
    else goto int_lit;
  }
  else if (i < 8) genop_1(s, OP_LOADI_0 + (uint8_t)i, dst);
  else if (i <= 0xff) genop_2(s, OP_LOADI8, dst, (uint16_t)i);
  else if (i <= INT16_MAX) genop_2S(s, OP_LOADI16, dst, (uint16_t)i);
  else if (i <= INT32_MAX) genop_2SS(s, OP_LOADI32, dst, (uint32_t)i);
  else {
  int_lit:
    genop_2(s, OP_LOADL, dst, new_lit_int(s, i));
  }
}

static void
gen_move(mrc_codegen_scope *s, uint16_t dst, uint16_t src, int nopeep)
{
  if (nopeep || no_peephole(s)) goto normal;
  else if (dst == src) return;
  else {
    struct mrc_insn_data data = mrc_last_insn(s);

    switch (data.insn) {
    case OP_MOVE:
      if (dst == src) return;   /* remove useless MOVE */
      if (data.a == src) {
        if (data.b == dst)      /* skip swapping MOVE */
          return;
        if (data.a < s->nlocals) goto normal;
        rewind_pc(s);
        s->lastpc = addr_pc(s, mrc_prev_pc(s, data.addr));
        gen_move(s, dst, data.b, FALSE);
        return;
      }
      if (dst == data.a) {      /* skip overwritten move */
        rewind_pc(s);
        s->lastpc = addr_pc(s, mrc_prev_pc(s, data.addr));
        gen_move(s, dst, src, FALSE);
        return;
      }
      goto normal;
    case OP_LOADNIL: case OP_LOADSELF: case OP_LOADTRUE: case OP_LOADFALSE:
    case OP_LOADI__1:
    case OP_LOADI_0: case OP_LOADI_1: case OP_LOADI_2: case OP_LOADI_3:
    case OP_LOADI_4: case OP_LOADI_5: case OP_LOADI_6: case OP_LOADI_7:
      if (data.a != src || data.a < s->nlocals) goto normal;
      rewind_pc(s);
      genop_1(s, data.insn, dst);
      return;
    case OP_HASH:
      if (data.b != 0) goto normal;
      /* fall through */
    case OP_LOADI8: case OP_LOADINEG:
    case OP_LOADL: case OP_LOADSYM:
    case OP_GETGV: case OP_GETSV: case OP_GETIV: case OP_GETCV:
    case OP_GETCONST: case OP_STRING:
    case OP_LAMBDA: case OP_BLOCK: case OP_METHOD: case OP_BLKPUSH:
      if (data.a != src || data.a < s->nlocals) goto normal;
      rewind_pc(s);
      genop_2(s, data.insn, dst, data.b);
      return;
    case OP_LOADI16:
      if (data.a != src || data.a < s->nlocals) goto normal;
      rewind_pc(s);
      genop_2S(s, data.insn, dst, data.b);
      return;
    case OP_LOADI32:
      if (data.a != src || data.a < s->nlocals) goto normal;
      else {
        uint32_t i = (uint32_t)data.b<<16|data.cc;
        rewind_pc(s);
        genop_2SS(s, data.insn, dst, i);
      }
      return;
    case OP_ARRAY:
      if (data.a != src || data.a < s->nlocals || data.a < dst) goto normal;
      rewind_pc(s);
      if (data.b == 0 || dst == data.a)
        genop_2(s, OP_ARRAY, dst, 0);
      else
        genop_3(s, OP_ARRAY2, dst, data.a, data.b);
      return;
    case OP_ARRAY2:
      if (data.a != src || data.a < s->nlocals || data.a < dst) goto normal;
      rewind_pc(s);
      genop_3(s, OP_ARRAY2, dst, data.b, data.cc);
      return;
    case OP_AREF:
    case OP_GETUPVAR:
      if (data.a != src || data.a < s->nlocals) goto normal;
      rewind_pc(s);
      genop_3(s, data.insn, dst, data.b, data.cc);
      return;
    case OP_ADDI: case OP_SUBI:
      if (addr_pc(s, data.addr) == s->lastlabel || data.a != src || data.a < s->nlocals) goto normal;
      else {
        struct mrc_insn_data data0 = mrc_decode_insn(mrc_prev_pc(s, data.addr));
        if (data0.insn != OP_MOVE || data0.a != data.a || data0.b != dst) goto normal;
        s->pc = addr_pc(s, data0.addr);
        /* ADDILV/SUBILV fusion: MOVE temp local; ADDI/SUBI temp imm; MOVE local temp */
        /* -> ADDILV/SUBILV local temp imm (temp is working space for method fallback) */
        genop_3(s, data.insn == OP_ADDI ? OP_ADDILV : OP_SUBILV, dst, data.a, data.b);
        return;
      }
      genop_2(s, data.insn, dst, data.b);
      return;
    default:
      break;
    }
  }
 normal:
  genop_2(s, OP_MOVE, dst, src);
  return;
}

static int
lv_idx(mrc_codegen_scope *s, mrc_sym id)
{
  if (!s->lv) return 0;
  for (size_t n = 0; n < s->lv->size; n++) {
    if (s->lv->ids[n] == id) return n + 1;
  }
  return 0;
}


static int
search_upvar(mrc_codegen_scope *s, mrc_sym id, int *idx)
{
  int lv = 0;
  mrc_codegen_scope *up = s->prev;

  while (up) {
    *idx = lv_idx(up, id);
    if (*idx > 0) {
      return lv;
    }
    lv++;
    up = up->prev;
  }

#if defined(MRC_TARGET_MRUBY)
  const struct RProc *u;

  if (lv < 1) lv = 1;
  u = s->c->upper;
  if (id != PM_CONSTANT_ID_UNSET && id <= s->c->p->constant_pool.size) {
    pm_constant_t *constant = pm_constant_pool_id_to_constant(&s->c->p->constant_pool, id);
    mrc_sym intern = mrb_intern(s->c->mrb, (const char *)constant->start, constant->length);
    while (u && !MRC_PROC_CFUNC_P(u)) {
      const struct mrc_irep *ir = (const struct mrc_irep *)u->body.irep;
      uint_fast16_t n = ir->nlocals;
      int i;
      const mrc_sym *v = ir->lv;
      if (v) {
        for (i=1; n > 1; n--, v++, i++) {
          if (*v == intern) {
            *idx = i;
            return lv - 1;
          }
        }
      }
      if (MRC_PROC_LVAR_BOUNDARY_P(u)) break;
      u = u->upper;
      lv++;
    }
  }
#endif

  if (id == MRC_OPSYM_2(and)) {
    codegen_error(s, "No anonymous block parameter");
  }
  else if (id == MRC_OPSYM_2(mul)) {
    codegen_error(s, "No anonymous rest parameter");
  }
  else if (id == MRC_OPSYM_2(pow)) {
    codegen_error(s, "No anonymous keyword rest parameter");
  }
  else {
    codegen_error(s, "Can't find local variables");
  }
  return -1; /* not reached */
}

static void
gen_getupvar(mrc_codegen_scope *s, uint16_t dst, mrc_sym id)
{
  int idx;
  int lv = search_upvar(s, id, &idx);

  if (!no_peephole(s)) {
    struct mrc_insn_data data = mrc_last_insn(s);
    if (data.insn == OP_SETUPVAR && data.a == dst && data.b == idx && data.cc == lv) {
      /* skip GETUPVAR right after SETUPVAR */
      return;
    }
  }
  genop_3(s, OP_GETUPVAR, dst, idx, lv);
}

static void
gen_setupvar(mrc_codegen_scope *s, uint16_t dst, mrc_sym id, int val)
{
  int idx;
  int lv = search_upvar(s, id, &idx);

  /* Folding the preceding `OP_MOVE dst, src` into `OP_SETUPVAR src` leaves
     `dst` unwritten, so it is only sound where the assignment is a statement.
     As an expression the value belongs in `dst`, and the store is the only
     thing that would have put it there. */
  if (!val && !no_peephole(s)) {
    struct mrc_insn_data data = mrc_last_insn(s);
    if (data.insn == OP_MOVE && data.a == dst) {
      dst = data.b;
      rewind_pc(s);
    }
  }
  genop_3(s, OP_SETUPVAR, dst, idx, lv);
}

static void
gen_return(mrc_codegen_scope *s, uint8_t op, uint16_t src)
{
  if (no_peephole(s)) {
    genop_1(s, op, src);
  }
  else {
    struct mrc_insn_data data = mrc_last_insn(s);

    if (data.insn == OP_MOVE && src == data.a) {
      rewind_pc(s);
      genop_1(s, op, data.b);
    }
    else if (data.insn == OP_LOADSELF && src == data.a && op == OP_RETURN) {
      /* LOADSELF + RETURN -> RETSELF */
      rewind_pc(s);
      genop_0(s, OP_RETSELF);
    }
    else if (data.insn == OP_LOADNIL && src == data.a && op == OP_RETURN) {
      /* LOADNIL + RETURN -> RETNIL */
      rewind_pc(s);
      genop_0(s, OP_RETNIL);
    }
    else if (data.insn == OP_LOADTRUE && src == data.a && op == OP_RETURN) {
      /* LOADTRUE + RETURN -> RETTRUE */
      rewind_pc(s);
      genop_0(s, OP_RETTRUE);
    }
    else if (data.insn == OP_LOADFALSE && src == data.a && op == OP_RETURN) {
      /* LOADFALSE + RETURN -> RETFALSE */
      rewind_pc(s);
      genop_0(s, OP_RETFALSE);
    }
    else if (data.insn != OP_RETURN && data.insn != OP_RETSELF && data.insn != OP_RETNIL &&
             data.insn != OP_RETTRUE && data.insn != OP_RETFALSE) {
      genop_1(s, op, src);
    }
  }
}

static void*
simple_realloc(mrc_ccontext *c, void *p, size_t len)
{
  if (len == 0) return p;
  return mrc_realloc(c, p, len);
}

static const char*
mrc_parser_get_filename(mrc_ccontext *c, uint16_t idx) {
  if (idx >= c->filename_table_length) return 0;
  else {
    return c->filename_table[idx].filename;
  }
}

static void
scope_finish(mrc_codegen_scope *s)
{
  mrc_irep *irep = s->irep;

  if (0xff < s->nlocals) {
    codegen_error(s, "too many local variables");
  }
  irep->flags = 0;
  if (s->iseq) {
    size_t catchsize = sizeof(struct mrc_irep_catch_handler) * irep->clen;
    irep->iseq = (const mrc_code *)mrc_realloc(s->c, s->iseq, sizeof(mrc_code)*s->pc + catchsize);
    s->iseq = NULL;
    irep->ilen = s->pc;
    if (0 < irep->clen) {
      memcpy((void *)(irep->iseq + irep->ilen), s->catch_table, catchsize);
    }
  }
  else {
    irep->clen = 0;
  }
  mrc_free(s->c, s->catch_table);
  s->catch_table = NULL;
  irep->pool = (const mrc_pool_value *)simple_realloc(s->c, s->pool, sizeof(mrc_pool_value)*irep->plen);
  s->pool = NULL;
  irep->syms = (const mrc_sym *)simple_realloc(s->c, s->syms, sizeof(mrc_sym)*irep->slen);
  s->syms = NULL;
  mrc_free(s->c, s->pool_index);
  s->pool_index = NULL;
  mrc_free(s->c, s->sym_index);
  s->sym_index = NULL;
  irep->reps = (const mrc_irep **)simple_realloc(s->c, s->reps, sizeof(mrc_irep *)*irep->rlen);
  s->reps = NULL;
  if (s->filename) {
    const char *filename = mrc_parser_get_filename(s->c, s->filename_index);
    mrc_debug_info_append_file(s->c, s->irep->debug_info,
                               filename, s->lines, s->debug_start_pos, s->pc);
  }
  mrc_free(s->c, s->lines);
  s->lines = NULL;
  irep->nlocals = s->nlocals;
  irep->nregs = s->nregs;

  mrc_gc_arena_restore(s->c, s->ai);
  scope_root(s)->innermost = s->prev;
  mrc_pool_close(s->mpool);
}

/* Deduplication indexes for the literal pool and the symbol table.
 *
 * Each new literal/symbol used to be deduplicated by scanning every entry
 * already in the scope, so compiling a scope with N distinct literals or
 * method names cost O(N^2) comparisons (and, for strings sharing a long
 * prefix, O(N^2) memcmp bytes): 60,000 distinct short string literals in
 * one scope took seconds to compile from under a megabyte of source, while
 * the same count of repeats of a few literals was linear. The tables can
 * hold up to 65,535 pool entries and 32,768 symbols, so the quadratic term
 * is reachable well inside the existing limits.
 *
 * Once a table passes INDEX_THRESHOLD entries, an open-addressing index
 * (entry index + 1 per slot, 0 = empty) answers the same first-occurrence
 * lookup in near-constant time. Entry order and the returned indices are
 * unchanged; small scopes keep the linear scan and allocate nothing. If an
 * index allocation fails, the index is dropped and the scan takes over. */
#define INDEX_THRESHOLD 64

static uint64_t
index_mix(uint64_t h)
{
  h ^= h >> 33;
  h *= 0xff51afd7ed558ccdULL;
  h ^= h >> 33;
  h *= 0xc4ceb9fe1a85ec53ULL;
  h ^= h >> 33;
  return h;
}

static uint64_t
index_seed(mrc_codegen_scope *s, uint64_t tag)
{
  /* Seeding with the scope address keeps the bucket layout from being
     precomputable from the source alone. */
  return 0xcbf29ce484222325ULL ^ tag ^ (uint64_t)(uintptr_t)s;
}

static uint64_t
index_hash_bytes(uint64_t h, const void *p, size_t len)
{
  const uint8_t *b = (const uint8_t *)p;
  size_t i = 0;

  /* A word at a time: hashing a repeated long literal should not cost
     more than the memcmp the linear scan would have done. */
  while (i + sizeof(uint64_t) <= len) {
    uint64_t word;
    memcpy(&word, b + i, sizeof(word));
    h = (h ^ word) * 0x100000001b3ULL;
    h = (h << 27) | (h >> 37);
    i += sizeof(uint64_t);
  }
  for (; i < len; i++) {
    h = (h ^ b[i]) * 0x100000001b3ULL;
  }
  return h;
}

enum pool_key_kind {
  POOL_KEY_STR,
  POOL_KEY_INT,
  POOL_KEY_FLOAT,
  POOL_KEY_BIGINT
};

struct pool_key {
  enum pool_key_kind kind;
  const char *str;      /* STR: bytes; BIGINT: digits */
  mrc_int len;          /* STR: byte length */
  size_t plen;          /* BIGINT: digit count */
  int base;             /* BIGINT */
  mrc_bool neg;         /* BIGINT */
  int64_t i;            /* INT */
#ifndef MRC_NO_FLOAT
  mrc_float f;          /* FLOAT */
#endif
};

static uint64_t
pool_key_hash(mrc_codegen_scope *s, const struct pool_key *key)
{
  uint64_t h = index_seed(s, (uint64_t)key->kind + 1);

  switch (key->kind) {
  case POOL_KEY_STR:
    h ^= (uint64_t)key->len;
    if (key->len > 0) h = index_hash_bytes(h, key->str, (size_t)key->len);
    break;
  case POOL_KEY_INT:
    h ^= (uint64_t)key->i;
    break;
  case POOL_KEY_FLOAT: {
#ifndef MRC_NO_FLOAT
    uint64_t bits = 0;
    memcpy(&bits, &key->f, sizeof(key->f));
    h ^= bits;
#endif
    break;
  }
  case POOL_KEY_BIGINT: {
    uint8_t head[2];
    head[0] = (uint8_t)key->plen;
    head[1] = (uint8_t)(key->neg ? -key->base : key->base);
    h = index_hash_bytes(h, head, sizeof(head));
    h = index_hash_bytes(h, key->str, key->plen);
    break;
  }
  }
  return index_mix(h);
}

static uint64_t
pool_entry_hash(mrc_codegen_scope *s, const mrc_pool_value *pv)
{
  struct pool_key key;

  memset(&key, 0, sizeof(key));
  if (!(pv->tt & IREP_TT_NFLAG)) {
    key.kind = POOL_KEY_STR;
    key.str = pv->u.str;
    key.len = pv->tt >> 2;
  }
  else if (pv->tt == IREP_TT_INT32) {
    key.kind = POOL_KEY_INT;
    key.i = pv->u.i32;
  }
  else if (pv->tt == IREP_TT_INT64) {
    key.kind = POOL_KEY_INT;
    key.i = pv->u.i64;
  }
#ifndef MRC_NO_FLOAT
  else if (pv->tt == IREP_TT_FLOAT) {
    key.kind = POOL_KEY_FLOAT;
    key.f = pv->u.f;
  }
#endif
  else if (pv->tt == IREP_TT_BIGINT) {
    key.kind = POOL_KEY_BIGINT;
    key.plen = (uint8_t)pv->u.str[0];
    key.base = pv->u.str[1] < 0 ? -pv->u.str[1] : pv->u.str[1];
    key.neg = pv->u.str[1] < 0;
    key.str = pv->u.str + 2;
  }
  else {
    /* No search matches this entry; keep it in its own bucket. */
    return index_mix(index_seed(s, 0) ^ pv->tt);
  }
  return pool_key_hash(s, &key);
}

/* The equality each new_lit_*() scan applied, unchanged. */
static mrc_bool
pool_key_eq(const mrc_pool_value *pv, const struct pool_key *key)
{
  switch (key->kind) {
  case POOL_KEY_STR: {
    mrc_int plen;
    if (pv->tt & IREP_TT_NFLAG) return FALSE;
    plen = pv->tt >> 2;
    if (key->len != plen) return FALSE;
    return plen == 0 || memcmp(pv->u.str, key->str, (size_t)plen) == 0;
  }
  case POOL_KEY_INT:
    if (pv->tt == IREP_TT_INT32) return pv->u.i32 == key->i;
#ifdef MRC_64BIT
    if (pv->tt == IREP_TT_INT64) return pv->u.i64 == key->i;
#endif
    return FALSE;
  case POOL_KEY_FLOAT:
#ifndef MRC_NO_FLOAT
    return pv->tt == IREP_TT_FLOAT && pv->u.f == key->f &&
           !signbit(pv->u.f) == !signbit(key->f);
#else
    return FALSE;
#endif
  case POOL_KEY_BIGINT:
    /* str[0] is a signed char, so a digit count over 127 never matched in
       the linear scan either; keep that behaviour. */
    return pv->tt == IREP_TT_BIGINT &&
           pv->u.str[0] >= 0 && (size_t)pv->u.str[0] == key->plen &&
           pv->u.str[1] == (key->neg ? -key->base : key->base) &&
           memcmp(pv->u.str + 2, key->str, key->plen) == 0;
  }
  return FALSE;
}

static int
pool_index_find(mrc_codegen_scope *s, const struct pool_key *key)
{
  uint32_t mask = s->pool_index_capa - 1;
  uint32_t pos = (uint32_t)pool_key_hash(s, key) & mask;

  while (s->pool_index[pos] != 0) {
    int idx = (int)s->pool_index[pos] - 1;
    if (pool_key_eq(&s->pool[idx], key)) return idx;
    pos = (pos + 1) & mask;
  }
  return -1;
}

/* The indexes are optional: a failed allocation must fall back to the
   linear scan, so it must not raise the way mrc_calloc() does in the
   default mruby build. */
static uint32_t*
index_try_calloc(mrc_codegen_scope *s, uint32_t capa)
{
  uint32_t *index;
#if defined(MRC_TARGET_MRUBY) && !defined(MRC_ALLOC_LIBC)
  index = (uint32_t *)mrb_malloc_simple(s->c->mrb, sizeof(uint32_t) * capa);
#else
  index = (uint32_t *)mrc_calloc(s->c, capa, sizeof(uint32_t));
#endif
  if (index) memset(index, 0, sizeof(uint32_t) * capa);
  return index;
}

/* Capacity for an index built (or rebuilt after a failed allocation) over
   count existing entries, keeping the table at most half full. */
static uint32_t
index_capacity(int count)
{
  uint32_t capa = 256;
  while (capa < (uint32_t)count * 2) capa *= 2;
  return capa;
}

static mrc_bool
pool_index_rebuild(mrc_codegen_scope *s, uint32_t capa)
{
  uint32_t *index = index_try_calloc(s, capa);
  uint32_t mask;
  int i;

  if (!index) return FALSE;
  mask = capa - 1;
  for (i = 0; i < s->irep->plen; i++) {
    uint32_t pos = (uint32_t)pool_entry_hash(s, &s->pool[i]) & mask;
    while (index[pos] != 0) pos = (pos + 1) & mask;
    index[pos] = (uint32_t)i + 1;
  }
  mrc_free(s->c, s->pool_index);
  s->pool_index = index;
  s->pool_index_capa = capa;
  return TRUE;
}

/* Record the pool entry at idx, which the caller has just filled in. */
static void
pool_index_insert(mrc_codegen_scope *s, int idx)
{
  uint32_t mask, pos;

  if (!s->pool_index) {
    if (s->irep->plen >= INDEX_THRESHOLD) pool_index_rebuild(s, index_capacity(s->irep->plen));
    return;
  }
  if ((uint32_t)s->irep->plen * 2 > s->pool_index_capa) {
    if (pool_index_rebuild(s, s->pool_index_capa * 2)) return;
    if ((uint32_t)s->irep->plen >= s->pool_index_capa) {
      mrc_free(s->c, s->pool_index);
      s->pool_index = NULL;
      s->pool_index_capa = 0;
      return;
    }
  }
  mask = s->pool_index_capa - 1;
  pos = (uint32_t)pool_entry_hash(s, &s->pool[idx]) & mask;
  while (s->pool_index[pos] != 0) pos = (pos + 1) & mask;
  s->pool_index[pos] = (uint32_t)idx + 1;
}

static uint64_t
sym_hash(mrc_codegen_scope *s, mrc_sym sym)
{
  return index_mix(index_seed(s, 0) ^ sym);
}

static int
sym_index_find(mrc_codegen_scope *s, mrc_sym sym)
{
  uint32_t mask = s->sym_index_capa - 1;
  uint32_t pos = (uint32_t)sym_hash(s, sym) & mask;

  while (s->sym_index[pos] != 0) {
    int idx = (int)s->sym_index[pos] - 1;
    if (s->syms[idx] == sym) return idx;
    pos = (pos + 1) & mask;
  }
  return -1;
}

static mrc_bool
sym_index_rebuild(mrc_codegen_scope *s, uint32_t capa)
{
  uint32_t *index = index_try_calloc(s, capa);
  uint32_t mask;
  int i;

  if (!index) return FALSE;
  mask = capa - 1;
  for (i = 0; i < s->irep->slen; i++) {
    uint32_t pos = (uint32_t)sym_hash(s, s->syms[i]) & mask;
    while (index[pos] != 0) pos = (pos + 1) & mask;
    index[pos] = (uint32_t)i + 1;
  }
  mrc_free(s->c, s->sym_index);
  s->sym_index = index;
  s->sym_index_capa = capa;
  return TRUE;
}

/* Record the symbol at idx, which the caller has just appended. */
static void
sym_index_insert(mrc_codegen_scope *s, int idx)
{
  uint32_t mask, pos;

  if (!s->sym_index) {
    if (s->irep->slen >= INDEX_THRESHOLD) sym_index_rebuild(s, index_capacity(s->irep->slen));
    return;
  }
  if ((uint32_t)s->irep->slen * 2 > s->sym_index_capa) {
    if (sym_index_rebuild(s, s->sym_index_capa * 2)) return;
    if ((uint32_t)s->irep->slen >= s->sym_index_capa) {
      mrc_free(s->c, s->sym_index);
      s->sym_index = NULL;
      s->sym_index_capa = 0;
      return;
    }
  }
  mask = s->sym_index_capa - 1;
  pos = (uint32_t)sym_hash(s, s->syms[idx]) & mask;
  while (s->sym_index[pos] != 0) pos = (pos + 1) & mask;
  s->sym_index[pos] = (uint32_t)idx + 1;
}

static mrc_pool_value*
lit_pool_extend(mrc_codegen_scope *s)
{
  /* `plen` is what the dump writes the pool count into, and it is 16 bits
     wide there and here, so the 65536th entry would wrap it to zero and leave
     every OP_LOADL past that pointing outside the pool. */
  if (s->irep->plen == 0xffff) {
    codegen_error(s, "too many literals");
  }
  if (s->irep->plen == s->pcapa) {
    s->pcapa *= 2;
    s->pool = (mrc_pool_value*)mrc_realloc(s->c, s->pool, sizeof(mrc_pool_value)*s->pcapa);
  }

  /* An empty string until the caller fills it in: a string the caller then
     fails to allocate leaves a null pointer for scope_unwind() to free, not
     whatever the pool held there. */
  mrc_pool_value *pv = &s->pool[s->irep->plen++];
  memset(pv, 0, sizeof(*pv));
  return pv;
}

#ifndef MRC_NO_FLOAT
static int
new_lit_float(mrc_codegen_scope *s, mrc_float num)
{
  int i;
  mrc_pool_value *pv;
  struct pool_key key;

  memset(&key, 0, sizeof(key));
  key.kind = POOL_KEY_FLOAT;
  key.f = num;
  if (s->pool_index) {
    i = pool_index_find(s, &key);
    if (i >= 0) return i;
  }
  else {
    for (i=0; i<s->irep->plen; i++) {
      if (pool_key_eq(&s->pool[i], &key)) return i;
    }
  }

  i = s->irep->plen;
  pv = lit_pool_extend(s);

  pv->tt = IREP_TT_FLOAT;
  pv->u.f = num;
  pool_index_insert(s, i);

  return i;
}
#endif

static int
new_sym(mrc_codegen_scope *s, mrc_sym sym)
{
  int i, len;

  mrc_assert(s->irep);

  len = s->irep->slen;
  if (s->sym_index) {
    i = sym_index_find(s, sym);
    if (i >= 0) return i;
  }
  else {
    for (i=0; i<len; i++) {
      if (s->syms[i] == sym) return i;
    }
  }
  {
    /* The dump writes a symbol name's length in 16 bits, and then walks the
       cursor by the truncated count while copying the name in full, so a
       longer name leaves the rest of the symbol block written over itself.
       0xffff is one short of that, and spoken for: it is the length the dump
       writes for a null symbol (MRC_DUMP_NULL_SYM_LEN), so a name that long
       is read back as no symbol at all. */
    mrc_int nlen = 0;
    if (mrc_sym_name_len(s->c, sym, &nlen) && nlen >= MRC_DUMP_NULL_SYM_LEN) {
      codegen_error(s, "symbol name too long");
    }
  }
  if (s->irep->slen >= s->scapa) {
    s->scapa *= 2;
    if (s->scapa > 0xffff) {
      codegen_error(s, "too many symbols");
    }
    s->syms = (mrc_sym*)mrc_realloc(s->c, s->syms, sizeof(mrc_sym)*s->scapa);
  }
  i = s->irep->slen;
  s->syms[i] = sym;
  s->irep->slen++;
  sym_index_insert(s, i);
  return i;
}

static void
gen_addsub(mrc_codegen_scope *s, uint8_t op, uint16_t dst)
{
  if (no_peephole(s)) {
  normal:
    genop_1(s, op, dst);
    return;
  }
  else {
    struct mrc_insn_data data = mrc_last_insn(s);
    mrc_int n;

    if (!get_int_operand(s, &data, &n)) {
      /* not integer immediate */
      goto normal;
    }
    /* Fold to OP_ADDI/OP_SUBI only for non-negative 8-bit n; flipping op
       for negative n would change the method sent on user override (#2557).
       Two literals are not folded to their sum for the same reason: the
       operator is a method of the receiver, and only the opcode can tell
       whether it is still the builtin. */
    if (n < 0 || n > UINT8_MAX) goto normal;
    rewind_pc(s);
    if (op == OP_ADD) genop_2(s, OP_ADDI, dst, (uint16_t)n);
    else genop_2(s, OP_SUBI, dst, (uint16_t)n);
  }
}

static mrc_bool
gen_uniop(mrc_codegen_scope *s, mrc_sym sym, uint16_t dst)
{
  if (no_peephole(s)) return FALSE;
  struct mrc_insn_data data = mrc_last_insn(s);
  mrc_int n;

  if (!get_int_operand(s, &data, &n)) return FALSE;
  if (sym == MRC_OPSYM_2(add)) {
    /* unary plus does nothing */
  }
  else if (sym == MRC_OPSYM_2(sub)) {
    if (n == MRC_INT_MIN) return FALSE;
    n = -n;
  }
  else {
    /* `~1` is a method call in CRuby too, and folding it would bypass a
       redefined `Integer#~` */
    return FALSE;
  }
  s->pc = addr_pc(s, data.addr);
  gen_int(s, dst, n);
  return TRUE;
}

static mrc_bool
gen_binop(mrc_codegen_scope *s, mrc_sym op, uint16_t dst)
{
  if (no_peephole(s)) return FALSE;
  else if (op == MRC_OPSYM_2(aref)) {
    /* GETIDX0 fusion: MOVE dst arr; LOADI_0 dst+1 -> GETIDX0 dst arr */
    struct mrc_insn_data data = mrc_last_insn(s);
    if (data.insn == OP_LOADI_0 && data.a == (uint32_t)(dst+1) && addr_pc(s, data.addr) != s->lastlabel) {
      struct mrc_insn_data data0 = mrc_decode_insn(mrc_prev_pc(s, data.addr));
      if (data0.insn == OP_MOVE && data0.a == dst && data0.b != dst) {
        s->pc = addr_pc(s, data0.addr);
        genop_2(s, OP_GETIDX0, dst, data0.b);
        return TRUE;
      }
    }
    genop_1(s, OP_GETIDX, dst);
    return TRUE;
  }
  else {
    return FALSE;
  }
}

#define JMPLINK_START UINT32_MAX

static uint32_t
dispatch(mrc_codegen_scope *s, uint32_t pos0)
{
  int32_t pos1;
  int32_t offset;
  int16_t newpos;

  if (pos0 == JMPLINK_START) return 0;

  pos1 = pos0 + 2;
  offset = s->pc - pos1;
  if (offset > INT16_MAX) {
    codegen_error(s, "too big jmp offset");
  }
  s->lastlabel = s->pc;
  newpos = (int16_t)PEEK_S(s->iseq+pos0);
  emit_S(s, pos0, (uint16_t)offset);
  if (newpos == 0) return 0;
  return pos1+newpos;
}

static void
dispatch_linked(mrc_codegen_scope *s, uint32_t pos)
{
  if (pos==JMPLINK_START) return;
  for (;;) {
    pos = dispatch(s, pos);
    if (pos==0) break;
  }
}

static int
new_litbint(mrc_codegen_scope *s, const char *p, int base, mrc_bool neg)
{
  int i;
  size_t plen;
  mrc_pool_value *pv;

  plen = strlen(p);
  if (plen > 255) {
    codegen_error(s, "integer too big");
  }
  {
    struct pool_key key;
    memset(&key, 0, sizeof(key));
    key.kind = POOL_KEY_BIGINT;
    key.str = p;
    key.plen = plen;
    key.base = base;
    key.neg = neg;
    if (s->pool_index) {
      i = pool_index_find(s, &key);
      if (i >= 0) return i;
    }
    else {
      for (i=0; i<s->irep->plen; i++) {
        if (pool_key_eq(&s->pool[i], &key)) return i;
      }
    }
  }

  i = s->irep->plen;
  pv = lit_pool_extend(s);

  char *buf;
  pv->tt = IREP_TT_BIGINT;
  buf = (char*)mrc_realloc(s->c, NULL, plen+3);
  buf[0] = (char)plen;
  if (neg) buf[1] = -base;
  else buf[1] = base;
  memcpy(buf+2, p, plen);
  buf[plen+2] = '\0';
  pv->u.str = buf;
  pool_index_insert(s, i);

  return i;
}

static int
new_lit_str(mrc_codegen_scope *s, const char *str, mrc_int len)
{
  int i;
  mrc_pool_value *pv;

  /* The dump writes a pool string's length in 16 bits, so a longer one is
     recorded truncated while its bytes are written in full, and every field
     after it is read from the wrong offset. */
  if (len > UINT16_MAX) {
    codegen_error(s, "string literal too long");
  }
  {
    struct pool_key key;
    memset(&key, 0, sizeof(key));
    key.kind = POOL_KEY_STR;
    key.str = str;
    key.len = len;
    if (s->pool_index) {
      i = pool_index_find(s, &key);
      if (i >= 0) return i;
    }
    else {
      for (i=0; i<s->irep->plen; i++) {
        if (pool_key_eq(&s->pool[i], &key)) return i;
      }
    }
  }

  i = s->irep->plen;
  pv = lit_pool_extend(s);

  char *p;
  pv->tt = (uint32_t)(len<<2) | IREP_TT_STR;
  p = (char*)mrc_realloc(s->c, NULL, len+1);
  if (len) memcpy(p, str, len);   /* str may be NULL for an empty literal */
  p[len] = '\0';
  pv->u.str = p;
  pool_index_insert(s, i);

  return i;
}

static int
new_lit_cstr(mrc_codegen_scope *s, const char *str)
{
  return new_lit_str(s, str, (mrc_int)strlen(str));
}

static int
new_lit_int(mrc_codegen_scope *s, mrc_int num)
{
  int i;
  mrc_pool_value *pv;

  {
    struct pool_key key;
    memset(&key, 0, sizeof(key));
    key.kind = POOL_KEY_INT;
    key.i = num;
    if (s->pool_index) {
      i = pool_index_find(s, &key);
      if (i >= 0) return i;
    }
    else {
      for (i=0; i<s->irep->plen; i++) {
        if (pool_key_eq(&s->pool[i], &key)) return i;
      }
    }
  }

  i = s->irep->plen;
  pv = lit_pool_extend(s);

#ifdef MRC_INT64
  pv->tt = IREP_TT_INT64;
  pv->u.i64 = num;
#else
  pv->tt = IREP_TT_INT32;
  pv->u.i32 = num;
#endif
  pool_index_insert(s, i);

  return i;
}

static int
catch_handler_new(mrc_codegen_scope *s)
{
  size_t newsize = sizeof(struct mrc_irep_catch_handler) * (s->irep->clen + 1);
  s->catch_table = (struct mrc_irep_catch_handler*)mrc_realloc(s->c, (void*)s->catch_table, newsize);
  return s->irep->clen++;
}

static void
catch_handler_set(mrc_codegen_scope *s, int ent, enum mrc_catch_type type, uint32_t begin, uint32_t end, uint32_t target)
{
  struct mrc_irep_catch_handler *e;
  mrc_assert(ent >= 0 && ent < s->irep->clen);
  e = &s->catch_table[ent];
  mrc_uint8_to_bin(type, &e->type);
  mrc_irep_catch_handler_pack(begin, e->begin);
  mrc_irep_catch_handler_pack(end, e->end);
  mrc_irep_catch_handler_pack(target, e->target);
}

static void
raise_error(mrc_codegen_scope *s, const char *msg)
{
  int idx = new_lit_cstr(s, msg);

  genop_1(s, OP_ERR, idx);
}

static struct loopinfo*
loop_push(mrc_codegen_scope *s, enum looptype t)
{
  struct loopinfo *p = (struct loopinfo*)codegen_palloc(s, sizeof(struct loopinfo));

  p->type = t;
  p->pc0 = p->pc1 = p->pc2 = JMPLINK_START;
  p->prev = s->loop;
  p->reg = cursp();
  s->loop = p;

  return p;
}

static void gen_retval(mrc_codegen_scope *s, mrc_node *tree);

static void
loop_break(mrc_codegen_scope *s, mrc_node *tree)
{
  if (!s->loop) {
    codegen(s, tree, NOVAL);
    raise_error(s, "unexpected break");
  }
  else {
    struct loopinfo *loop;

    loop = s->loop;
    if (tree) {
      if (loop->reg < 0) {
        codegen(s, tree, NOVAL);
      }
      else {
        gen_retval(s, tree);
      }
    }
    while (loop) {
      if (loop->type == LOOP_BEGIN) {
        loop = loop->prev;
      }
      else if (loop->type == LOOP_RESCUE) {
        loop = loop->prev;
      }
      else{
        break;
      }
    }
    if (!loop) {
      raise_error(s, "unexpected break");
      return;
    }

    if (loop->type == LOOP_NORMAL) {
      int tmp;

      if (loop->reg >= 0) {
        if (tree) {
          gen_move(s, loop->reg, cursp(), 0);
        }
        else {
          genop_1(s, OP_LOADNIL, loop->reg);
        }
      }
      tmp = genjmp(s, OP_JMPUW, loop->pc2);
      loop->pc2 = tmp;
    }
    else {
      if (!tree) {
        genop_1(s, OP_LOADNIL, cursp());
      }
      gen_return(s, OP_BREAK, cursp());
    }
  }
}

static void
loop_pop(mrc_codegen_scope *s, int val)
{
  if (val) {
    genop_1(s, OP_LOADNIL, cursp());
  }
  dispatch_linked(s, s->loop->pc2);
  s->loop = s->loop->prev;
  if (val) push();
}

/* The method scope a `super`, a `zsuper` or a `yield` belongs to. */
struct mscope {
  int ainfo;                    /* the argument layout the forwarded arguments
                                   and the block are read by; -1 when there
                                   is no method scope */
  int lv;                       /* scopes between the method and the asker */
  uint32_t aspec;               /* the operand of the method's `OP_ENTER` */
  const mrc_constant_id_list *names;  /* its locals by register, when the
                                         method is in this compile unit */
#if defined(MRC_TARGET_MRUBY)
  const mrc_irep *irep;         /* its irep, when the method is on the proc
                                   chain of the compile context instead */
#endif
};

/* Read the method's local in register `reg` into `cursp()`. */
static void
gen_mscope_lvar(mrc_codegen_scope *s, const struct mscope *m, int reg)
{
  if (m->lv == 0) {
    gen_move(s, cursp(), reg, 0);
  }
  else {
    /* `lv` counts the scopes between here and the method, while `OP_GETUPVAR`
       counts the envs above this frame's own, and the method's env is the
       first of those: one level fewer. */
    genop_3(s, OP_GETUPVAR, cursp(), reg, m->lv-1);
  }
  push();
}

static void
gen_blkmove(mrc_codegen_scope *s, const struct mscope *m)
{
  int m1 = (m->ainfo>>7)&0x3f;
  int r  = (m->ainfo>>6)&0x1;
  int m2 = (m->ainfo>>1)&0x1f;
  int kd = (m->ainfo)&0x1;
  gen_mscope_lvar(s, m, m1+r+m2+kd+1);
}

/* The operand `OP_ARGARY` and `OP_BLKPUSH` reach the method scope by.  It has
   sixteen bits for both the layout of the arguments to forward and the level
   the method scope is at, four of them the level, and neither the mandatory
   and optional parameters counted together nor the level is bounded anywhere
   else.  A `super` or a `yield` that outgrows either is refused rather than
   sent to a frame it did not mean. */
static uint16_t
mscope_operand(mrc_codegen_scope *s, const struct mscope *m)
{
  if (m->ainfo > 0xfff) {
    codegen_error(s, "too many formal arguments");
  }
  if (m->lv > 0xf) {
    codegen_error(s, "too many nested blocks/methods");
  }
  return (uint16_t)((m->ainfo<<4)|m->lv);
}

static mrc_sym nsym(mrc_parser_state *p, const uint8_t *start, size_t length);

/* The name of the method's local in register `reg`, as a symbol of this
   compile unit.  0 when the method carries no names. */
static mrc_sym
mscope_lvar_name(mrc_codegen_scope *s, const struct mscope *m, int reg)
{
  if (m->names) return m->names->ids[reg-1];
#if defined(MRC_TARGET_MRUBY)
  if (m->irep && m->irep->lv) {
    const char *name = mrb_sym_name(s->c->mrb, m->irep->lv[reg-1]);
    if (name) return nsym(s->c->p, (const uint8_t *)name, strlen(name));
  }
#endif
  return 0;
}

/* Build the keyword hash a bare `super` forwards, at `cursp()`.

   `OP_KARG` moves each keyword parameter into its local by deleting it from
   the dictionary the frame received, so by the time `super` runs that
   dictionary holds only what no parameter claimed, and it is the very object
   that `**rest` names.  Forwarding it as read hands the parent a dictionary
   with the declared keywords missing, and lets the parent's `OP_KARG` delete
   from the caller's `rest`.  The keyword locals hold the current values, as
   CRuby forwards them, so the hash is rebuilt from a copy of `rest` with
   those written over it: the order CRuby's parent sees the keys in, and the
   one that lets a declared keyword win over a key of its name in `rest`.

   Answers whether the hash was built; the registers above `cursp()` are
   used as scratch, the block's slot among them.  When the method carries no
   local names there is nothing to build it from, and the dictionary stays
   as read. */
static mrc_bool
gen_zsuper_kwargs(mrc_codegen_scope *s, const struct mscope *m)
{
  uint32_t a = m->aspec;
  int ka = MRC_ASPEC_KEY(a);
  int kd = MRC_ASPEC_KDICT(a);
  int kw_pos = MRC_ASPEC_REQ(a) + MRC_ASPEC_OPT(a) + MRC_ASPEC_REST(a) + MRC_ASPEC_POST(a) + 1;
  /* the keyword locals follow the dictionary, the block's slot and the
     block's name */
  int kw_reg = kw_pos + 2 + MRC_ASPEC_BLOCK(a);

  if (ka > 0 && mscope_lvar_name(s, m, kw_reg) == 0) return FALSE;
  if (kd) {
    genop_2(s, OP_HASH, cursp(), 0);
    push();
    gen_mscope_lvar(s, m, kw_pos);
    pop(); pop();
    genop_1(s, OP_HASHCAT, cursp());
    push();
  }
  for (int i = 0; i < ka; i++) {
    genop_2(s, OP_LOADSYM, cursp(), new_sym(s, mscope_lvar_name(s, m, kw_reg+i)));
    push();
    gen_mscope_lvar(s, m, kw_reg+i);
  }
  if (ka > 0) {
    pop_n(ka*2);
    if (kd) {
      pop();
      genop_2(s, OP_HASHADD, cursp(), ka);
    }
    else {
      genop_2(s, OP_HASH, cursp(), ka);
    }
    push();
  }
  pop();
  return TRUE;
}

/* Whether a `return` here leaves a method that is not part of this compile
   unit.  A string compiled for `eval` holds no method scope of its own, and
   `return` in it leaves the method that encloses the `eval` call, which is
   the frame the proc chain reaches and the one `OP_RETURN_BLK` unwinds to. */
static mrc_bool
return_leaves_upper_p(mrc_codegen_scope *s)
{
#if defined(MRC_TARGET_MRUBY)
  if (!s->c->upper) return FALSE;
  for (mrc_codegen_scope *s2 = s; s2; s2 = s2->prev) {
    if (s2->mscope) return FALSE;
  }
  return TRUE;
#else
  (void)s;
  return FALSE;
#endif
}

/* Find the method scope that a `super`, a `zsuper` or a `yield` belongs to.
   Fills `m` with its `ainfo`, the argument layout that the forwarded
   arguments and the block are read by, the number of levels between it and
   `s`, and where its locals are to be found.  `ainfo` is -1 when there is
   no method scope to find. */
static void
search_mscope(mrc_codegen_scope *s, struct mscope *m)
{
  mrc_codegen_scope *s2 = s;
  int lv = 0;

  memset(m, 0, sizeof(*m));
  m->ainfo = -1;
  while (!s2->mscope) {
    lv++;
    s2 = s2->prev;
    if (!s2) break;
  }
  m->lv = lv;
  if (s2) {
    m->ainfo = (int)s2->ainfo;
    m->aspec = s2->aspec;
    m->names = s2->lv;
    return;
  }

#if defined(MRC_TARGET_MRUBY)
  /* A string compiled for `eval` has a scope chain of its own, and the method
     that encloses the `eval` call is not on it: it is on the proc chain the
     context carries.  The walk above ended on the scope `generate_code()`
     wraps a compile unit in, which is one level more than the string's own
     scope and stands for no frame, so `c->upper` is the proc the level count
     has now reached.  Restate the `OP_ENTER` that the method scope emitted
     for itself as the `ainfo` it would have answered. */
  const struct RProc *u = s->c->upper;

  m->lv--;

  while (u && !MRC_PROC_CFUNC_P(u)) {
    if (MRC_PROC_SCOPE_P(u)) {
      const struct mrc_irep *ir = (const struct mrc_irep *)u->body.irep;
      if (!ir || ir->ilen == 0 || ir->iseq[0] != OP_ENTER) break;
      uint32_t a = PEEK_W(ir->iseq + 1);
      uint32_t ma = MRC_ASPEC_REQ(a) + MRC_ASPEC_OPT(a);
      m->ainfo = (int)(((ma & 0x3f) << 7)
                       | (MRC_ASPEC_REST(a) << 6)
                       | ((MRC_ASPEC_POST(a) & 0x1f) << 1)
                       | ((MRC_ASPEC_KEY(a) || MRC_ASPEC_KDICT(a)) ? 1 : 0));
      m->aspec = a;
      m->irep = ir;
      return;
    }
    u = u->upper;
    m->lv++;
  }
#endif
}

static void
gen_setxv(mrc_codegen_scope *s, uint8_t op, uint16_t dst, mrc_sym sym, int val)
{
  int idx = new_sym(s, sym);
  if (!val && !no_peephole(s)) {
    struct mrc_insn_data data = mrc_last_insn(s);
    if (data.insn == OP_MOVE && data.a == dst) {
      dst = data.b;
      rewind_pc(s);
    }
  }
  genop_2(s, op, dst, idx);
}

#if defined(MRC_TARGET_MRUBY)
struct codegen_args {
  mrc_codegen_scope *scope;
  mrc_node *node;
  int val;
};

static mrb_value
codegen_body(mrb_state *mrb, void *data)
{
  struct codegen_args *a = (struct codegen_args *)data;

  (void)mrb;
  codegen(a->scope, a->node, a->val);
  return mrb_nil_value();
}

/* The codegen allocates through mrb_malloc(), which raises NoMemoryError when
   it fails.  The raise goes to mrb->jmp, past codegen_error() and the catch in
   generate_code(), and would leave every scope being compiled behind: give
   them back and pass it on.  A codegen_error() leaves mrb_protect_error()
   through the jump it takes to generate_code(), which puts mrb->jmp back. */
static void
codegen_top(mrc_codegen_scope *scope, mrc_node *node, int val, struct mrc_jmpbuf *prev_jmp)
{
  mrc_ccontext *c = scope->c;
  mrb_state *mrb = c->mrb;
  struct codegen_args a = { scope, node, val };
  mrb_bool failed;
  mrb_value exc;

  if (!mrb || !mrb->jmp) {
    codegen(scope, node, val);
    return;
  }
  exc = mrb_protect_error(mrb, codegen_body, &a, &failed);
  if (failed) {
    scope_unwind(scope->innermost);
    if (scope->irep) mrc_irep_free(c, scope->irep);
    mrc_pool_close(scope->mpool);
    c->jmp = prev_jmp;
    mrb_exc_raise(mrb, exc);
  }
}
#else
#define codegen_top(scope, node, val, prev_jmp) codegen(scope, node, val)
#endif

static mrc_irep *
generate_code(mrc_ccontext *c, mrc_node *node, int val)
{
  mrc_codegen_scope *scope = scope_new(c, NULL, NULL);
  struct mrc_jmpbuf *prev_jmp = c->jmp;
  struct mrc_jmpbuf jmpbuf;
#if defined(MRC_TARGET_MRUBY)
  struct mrb_jmpbuf *prev_mrb_jmp = c->mrb ? c->mrb->jmp : NULL;
#endif

  c->jmp = &jmpbuf;

  scope->c = c;
  scope->filename_index = 0;
  scope->filename = (const char *)c->filename_table[0].filename;

  MRC_TRY(c->jmp) {
    codegen_top(scope, node, val, prev_jmp);
    // TODO: mrc_ccontext has an upper Proc if MRC_TARGET_MRUBY
    //proc->c = NULL;
    //if (mrb->c->cibase && mrb->c->cibase->proc == proc->upper) {
    //  proc->upper = NULL;
    //}
    //mrc_irep_free(c, scope->irep);
    mrc_irep *irep = scope->irep;
    mrc_pool_close(scope->mpool);
    c->jmp = prev_jmp;
    return irep;
  }
  MRC_CATCH(c->jmp) {
#if defined(MRC_TARGET_MRUBY)
    /* codegen_error() jumped here over the handler in codegen_top() */
    if (c->mrb) c->mrb->jmp = prev_mrb_jmp;
#endif
    /* scope->irep is the root irep (shared with the top-level scope). It is
       NULL only if codegen failed before the first scope_add_irep(). */
    if (scope->irep) mrc_irep_free(c, scope->irep);
    mrc_pool_close(scope->mpool);
    c->jmp = prev_jmp;
    return NULL;
  }
  MRC_END_EXC(c->jmp);
}

MRC_API mrc_irep *
mrc_generate_code(mrc_ccontext *c, mrc_node *node)
{
  return generate_code(c, node, VAL);
}

#define CALL_MAXARGS 15
#define GEN_LIT_ARY_MAX 64
#define GEN_VAL_STACK_MAX 99

/*--------------------------------------------------------------------------
 * Prism dependent code
 *------------------------------------------------------------------------*/

#define nint(node) PM_NODE_TYPE(node)

/* Names `defined?` will name in one constant path.  The walk holds them on
   the stack of a recursive codegen, so the bound stays well under what
   OP_ARRAY could carry; a path deeper than this is answered nil. */
#define DEFINED_PATH_MAX 32

#define CAST3(name, from, to) \
  pm_##name##_node_t *to = (pm_##name##_node_t *)from
#define CAST(name) CAST3(name,tree,cast)

static void gen_massignment(mrc_codegen_scope *s, mrc_node *tree, int rhs, int val);
static void gen_lvar(mrc_codegen_scope *s, mrc_sym name, int depth);
static void codegen_pattern(mrc_codegen_scope *s, mrc_node *pattern, int target,
                            uint32_t *fail_pos, int known_array_len, int cache);

static mrc_sym
nsym(mrc_parser_state *p, const uint8_t *start, size_t length)
{
  if (length == 0) {
    /* An empty name has no bytes to keep alive, and `start` can be NULL for
       one. The pool compares colliding entries with `memcmp()`, which is
       declared nonnull, so hand it an empty string instead. */
    return pm_constant_pool_insert_constant(&p->metadata_arena, &p->constant_pool, (const uint8_t *)"", 0);
  }
  if (start >= p->start && start < p->end) {
    /* Source-backed bytes stay valid for the parser's lifetime. */
    return pm_constant_pool_insert_constant(&p->metadata_arena, &p->constant_pool, start, length);
  }
  /* Bytes outside the source (e.g. a C string literal, or an unescaped
     symbol name containing escapes) are copied into the parser's own arena,
     which lives as long as the constant pool does. */
  return pm_parser_constant_insert(p, start, length);
}

static int32_t
loc_lineno(mrc_ccontext *c, const pm_location_t *loc)
{
  int32_t abs_line = pm_line_offset_list_line(&c->p->line_offsets, loc->start, 1);
  int32_t line_offset = c->lineno > 0 ? c->lineno - 1 : 0;
  uint32_t node_pos = loc->start;
  uint32_t file_start = 0;
  for (uint16_t i = 1; i < c->filename_table_length; i++) {
    if (c->filename_table[i].start <= node_pos) {
      file_start = c->filename_table[i].start;
    } else {
      break;
    }
  }
  if (file_start == 0) return abs_line + line_offset;
  int32_t file_start_line = pm_line_offset_list_line(&c->p->line_offsets, file_start, 1);
  return abs_line - file_start_line + 1 + line_offset;
}

static int32_t
node_lineno(mrc_ccontext *c, mrc_node *node)
{
  return loc_lineno(c, &((pm_node_t *)node)->location);
}

/* The line a call is on is the one its method name is on, as in CRuby, and
   not the one its receiver starts on or its last argument is on. To be set
   when these have been generated, right before the instruction that calls. */
static void
set_call_lineno(mrc_codegen_scope *s, pm_call_node_t *call)
{
  const pm_location_t *loc = &call->message_loc;
  if (loc->length == 0) loc = &call->base.location;   /* `recv.()` */
  s->lineno = loc_lineno(s->c, loc);
}

/* `alias` and `undef` take compile-time symbol indices, but prism hands them a
   SymbolNode *or* an InterpolatedSymbolNode (`alias :"#{x}" :y`), plus
   GlobalVariableReadNode / MissingNode on a parse error. Resolve the ones whose
   name is known at compile time and report the rest instead of reading the
   wrong node layout. */
static mrc_sym
alias_sym(mrc_codegen_scope *s, mrc_node *tree)
{
  switch (nint(tree)) {
  case PM_SYMBOL_NODE:
    {
      CAST3(symbol, tree, sym);
      return new_sym(s, nsym(s->c->p, sym->unescaped.source, sym->unescaped.length));
    }
  case PM_INTERPOLATED_SYMBOL_NODE:
    /* The name is only known at run time, but OP_ALIAS and OP_UNDEF carry a
       symbol index. Supporting it would mean interning and dispatching at run
       time, which is a separate feature. */
    codegen_error(s, "dynamic symbol is not supported by alias/undef");
    return 0;
  default:
    /* GlobalVariableReadNode / MissingNode: prism produces these for
       `alias a $b` and `alias a 42` and has already reported the error. */
    codegen_error(s, "invalid alias/undef argument");
    return 0;
  }
}

static mrc_bool
true_always(mrc_node *tree)
{
  switch (nint(tree)) {
  case PM_TRUE_NODE:
  case PM_INTEGER_NODE:
  case PM_STRING_NODE:
  case PM_SYMBOL_NODE:
    return TRUE;
  default:
    return FALSE;
  }
}

static mrc_bool
false_always(mrc_node *tree)
{
  switch (nint(tree)) {
  case PM_FALSE_NODE:
  case PM_NIL_NODE:
    return TRUE;
  default:
    return FALSE;
  }
}

static void gen_anon_splat(mrc_codegen_scope *s, mrc_sym sym);

static void
gen_retval(mrc_codegen_scope *s, mrc_node *tree)
{
  CAST(arguments);
  if (cast->arguments.size == 1 ) {
    if (nint(cast->arguments.nodes[0]) == PM_SPLAT_NODE) {
      pm_splat_node_t *splat = (pm_splat_node_t *)cast->arguments.nodes[0];
      if (splat->expression) {
        codegen(s, (mrc_node *)splat->expression, VAL);
      } else {
        /* anonymous splat: load local variable '*' */
        pm_constant_id_t astr = MRC_OPSYM_2(mul);
        gen_anon_splat(s, astr);
      }
      pop();
      genop_1(s, OP_ARYSPLAT, cursp());
    }
    else {
      codegen(s, cast->arguments.nodes[0], VAL);
      pop();
    }
  }
  else {
    codegen(s, tree, VAL);
    pop();
  }
}

static void
gen_assignment_lvar(mrc_codegen_scope *s, int sp, mrc_sym name, int depth, int val)
{
  if (depth == 0) {
    int idx = lv_idx(s, name);
    if (idx != sp) {
      gen_move(s, idx, sp, val);
    }
  }
  else {
    gen_setupvar(s, sp, name, val);
  }
}

/* Bind what a pattern captured to the local its target names.  Prism records
   how many scopes up that local lives, so a capture inside a block reaches a
   local of the enclosing scope the way an assignment does. */
static void
gen_pattern_bind(mrc_codegen_scope *s, pm_local_variable_target_node_t *var, int src)
{
  gen_assignment_lvar(s, src, var->name, var->depth + s->for_depth, 1);
}

/* Load the anonymous forwarding variable `sym` (one of `*`, `**`, `&`) into
   cursp(). When `...` is forwarded from inside a block the variable lives in
   an enclosing method scope, so fall back to an upvar load instead of asserting
   it is a local of the current scope. */
static void
gen_forward_arg(mrc_codegen_scope *s, mrc_sym sym, int val)
{
  int idx = lv_idx(s, sym);
  if (idx > 0) {
    gen_move(s, cursp(), idx, val);
  }
  else {
    gen_getupvar(s, cursp(), sym);
  }
}

/* Push the anonymous `*` or `**` parameter. Inside a block it is a variable
   of the method around it, which a load from the block's own registers
   would miss (register 0, self, is what it found). */
static void
gen_anon_splat(mrc_codegen_scope *s, mrc_sym sym)
{
  gen_forward_arg(s, sym, 1);
  push();
}

/* Whether a keyword hash is made of `**` alone, and so may come out empty. */
static mrc_bool
all_double_splat_p(mrc_node *tree)
{
  CAST(keyword_hash);
  for (size_t i = 0; i < cast->elements.size; i++) {
    if (nint(cast->elements.nodes[i]) != PM_ASSOC_SPLAT_NODE) return FALSE;
  }
  return TRUE;
}

/* The first `upto` of the arguments, which is all of them for gen_values()
   below.  With a limit of 0 they are the elements of an array, `[1, k: 2]` or
   `return 1, k: 2`, where the keywords are a hash like any other element; a
   call passes its keywords on its own, so they are left to the caller.  An attribute write asks for one fewer: the last of its arguments
   is the value being assigned, which it has to hold on to rather than let
   into the array a splat gathers the rest into. */
static int
gen_values_upto(mrc_codegen_scope *s, mrc_node *tree, int val, int limit, size_t upto)
{
  if (tree == NULL) return 0;   /* no arguments (e.g. empty index `a[]`) */
  CAST(arguments);
  mrc_node *t;

  int n = 0;
  int first = 1;
  int slimit = GEN_VAL_STACK_MAX;
  mrc_bool ary = (limit == 0);

  if (limit == 0) limit = GEN_LIT_ARY_MAX;
  if (cursp() >= slimit) slimit = INT16_MAX;

  if (!val) {
    for (size_t i = 0; i < upto; i++) {
      t = (mrc_node *)cast->arguments.nodes[i];
      codegen(s, t, NOVAL);
      n++;
    }
    return n;
  }

  for (size_t i = 0; i < upto; i++) {
    t = (mrc_node *)cast->arguments.nodes[i];
    if (nint(t) == PM_KEYWORD_HASH_NODE && !ary) break;
    /* `[1, **h]` has no hash in it when h is empty */
    int is_dsplat = nint(t) == PM_KEYWORD_HASH_NODE && all_double_splat_p(t);
    int is_splat = nint(t) == PM_SPLAT_NODE;
    int is_forwarding = nint(t) == PM_FORWARDING_ARGUMENTS_NODE;

    if (is_splat || is_dsplat || is_forwarding || cursp() >= slimit) { /* flush stack */
      pop_n(n);
      if (first) {
        if (n == 0 && is_dsplat) {
          genop_2(s, OP_ARRAY, cursp(), 0);
        }
        else if (n == 0) {
          genop_1(s, OP_LOADNIL, cursp());
        }
        else {
          genop_2(s, OP_ARRAY, cursp(), n);
        }
        push();
        first = 0;
        limit = GEN_LIT_ARY_MAX;
      }
      else if (n > 0) {
        pop();
        genop_2(s, OP_ARYPUSH, cursp(), n);
        push();
      }
      n = 0;
    }
    if (is_splat) {
      pm_splat_node_t *splat = (pm_splat_node_t *)t;
      if (splat->expression) {
        CAST3(array, splat->expression, a);
        codegen(s, (mrc_node *)a, val);
      } else {
        /* anonymous splat: load local variable '*' */
        pm_constant_id_t astr = MRC_OPSYM_2(mul);
        gen_anon_splat(s, astr);
      }
      pop(); pop();
      genop_1(s, OP_ARYCAT, cursp());
      push();
    }
    else if (is_dsplat) {
      codegen(s, t, val);
      gen_move(s, cursp(), cursp()-1, 1);
      push(); push(); pop(); pop(); /* space for a block */
      genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_2(__empty_p)), 0);
      uint32_t skip = genjmp2(s, OP_JMPIF, cursp(), JMPLINK_START, val);
      pop(); pop();
      genop_2(s, OP_ARYPUSH, cursp(), 1);
      push();
      dispatch(s, skip);
    }
    else if (is_forwarding) {
      /* ARYCAT rest args (*) into the flushed array */
      gen_forward_arg(s, MRC_OPSYM_2(mul), val);
      pop();
      genop_1(s, OP_ARYCAT, cursp());
      push();
      /* ** keyword hash */
      genop_2(s, OP_HASH, cursp(), 0);
      push();
      gen_forward_arg(s, MRC_OPSYM_2(pow), val);
      pop();
      genop_1(s, OP_HASHCAT, cursp());
      push();
      /* & block */
      gen_forward_arg(s, MRC_OPSYM_2(and), val);
      break;
    }
    else {
      codegen(s, t, val);
      n++;
    }
  }
  if (!first) {
    pop();
    if (n > 0) {
      pop_n(n);
      genop_2(s, OP_ARYPUSH, cursp(), n);
    }
    return -1;                  /* variable length */
  }
  else if (n > limit) {
    pop_n(n);
    genop_2(s, OP_ARRAY, cursp(), n);
    return -1;
  }
  return n;
}

static int
gen_values(mrc_codegen_scope *s, mrc_node *tree, int val, int limit)
{
  if (tree == NULL) return 0;
  CAST(arguments);
  return gen_values_upto(s, tree, val, limit, cast->arguments.size);
}

static void
gen_assignment(mrc_codegen_scope *s, mrc_node *tree, mrc_node *rhs, int sp, int val)
{
  int idx;

  switch (nint(tree)) {
    case PM_LOCAL_VARIABLE_WRITE_NODE:
    case PM_LOCAL_VARIABLE_TARGET_NODE:
    case PM_INSTANCE_VARIABLE_WRITE_NODE:
    case PM_INSTANCE_VARIABLE_TARGET_NODE:
    case PM_CONSTANT_WRITE_NODE:
    case PM_CONSTANT_TARGET_NODE:
    case PM_GLOBAL_VARIABLE_WRITE_NODE:
    case PM_GLOBAL_VARIABLE_TARGET_NODE:
    case PM_CLASS_VARIABLE_WRITE_NODE:
    case PM_CLASS_VARIABLE_TARGET_NODE:
    case PM_MULTI_TARGET_NODE:
    case PM_REQUIRED_PARAMETER_NODE:
    case PM_INDEX_TARGET_NODE:
    case PM_CALL_TARGET_NODE:
    {
      if (rhs) {
        codegen(s, rhs, VAL);
        pop();
        sp = cursp();
      }
      break;
    }
    case PM_CONSTANT_PATH_WRITE_NODE:
      break;
    default:
    {
      codegen_error(s, "Not implemented (#1)");
      break;
    }
  }

  switch (nint(tree)) {
    case PM_LOCAL_VARIABLE_WRITE_NODE:
    case PM_LOCAL_VARIABLE_TARGET_NODE:
    case PM_REQUIRED_PARAMETER_NODE:
    {
      /* Read through the target node, whose fields open every one of these
         nodes: Prism 2 packs a node at its own alignment, so a target node
         (no pointer in it) is not aligned for the write node's type. */
      CAST(local_variable_target);
      /* pm_required_parameter_node_t has no `depth` field (a parameter is
         always a local in the current scope); reading cast->depth on it would
         read past the node, yielding a garbage depth that sends the lookup to
         search_upvar and fails with "Can't find local variables". */
      int depth = (nint(tree) == PM_REQUIRED_PARAMETER_NODE) ? 0 : (int)cast->depth;
      gen_assignment_lvar(s, sp, cast->name, depth + s->for_depth, val);
      break;
    }
    case PM_INSTANCE_VARIABLE_WRITE_NODE:
    case PM_INSTANCE_VARIABLE_TARGET_NODE:
    {
      CAST(instance_variable_target);
      gen_setxv(s, OP_SETIV, sp, cast->name, val);
      break;
    }
    case PM_CONSTANT_WRITE_NODE:
    case PM_CONSTANT_TARGET_NODE:
    {
      CAST(constant_target);
      gen_setxv(s, OP_SETCONST, sp, cast->name, val);
      break;
    }
    case PM_CONSTANT_PATH_WRITE_NODE:
    case PM_CONSTANT_PATH_TARGET_NODE:
    {
      CAST(constant_path_write);
      if (sp) {
        gen_move(s, cursp(), sp, 0);
      }
      sp = cursp();
      push();
      if (cast->target->parent) {
        codegen(s, cast->target->parent, VAL);
        idx = new_sym(s, cast->target->name);
      }
      else {   /* NODE_COLON3 */
        genop_1(s, OP_OCLASS, cursp());
        push();
        idx = new_sym(s, cast->target->name);
      }
      if (rhs) {
        codegen(s, rhs, VAL); pop();
        gen_move(s, sp, cursp(), 0);
      }
      pop_n(2);
      genop_2(s, OP_SETMCNST, sp, idx);
      break;
    }
    case PM_GLOBAL_VARIABLE_WRITE_NODE:
    case PM_GLOBAL_VARIABLE_TARGET_NODE:
    {
      CAST(global_variable_read);
      gen_setxv(s, OP_SETGV, sp, cast->name, val);
      break;
    }
    case PM_CLASS_VARIABLE_WRITE_NODE:
    case PM_CLASS_VARIABLE_TARGET_NODE:
    {
      CAST(class_variable_read);
      gen_setxv(s, OP_SETCV, sp, cast->name, val);
      break;
    }
    case PM_MULTI_TARGET_NODE:
    {
      gen_massignment(s, tree, sp, val);
      break;
    }
    case PM_INDEX_TARGET_NODE:
    {
      CAST(index_target);
      codegen(s, cast->receiver, VAL);
      /* 13 rather than 14: the value to assign is an argument too, and a
         count that reaches CALL_MAXARGS is the mark for arguments gathered
         in an array rather than a count of them. */
      int n = gen_values(s, (mrc_node *)cast->arguments, VAL, 13);
      if (n < 0) {
        /* More indices than a count carries: gen_values() gathered them into
           an array at cursp(), and the value joins them there. */
        push();
        genop_2(s, OP_MOVE, cursp(), sp);
        push();          /* the value, which is also the block slot the send
                            reads after the array */
        pop();
        pop();
        genop_2(s, OP_ARYPUSH, cursp(), 1);
        pop();
        genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aset)), CALL_MAXARGS);
        break;
      }
      /* the value to assign lives in sp (set by the caller for multiple
         assignment); cursp()-n*2+1 would point at an index register */
      genop_2(s, OP_MOVE, cursp(), sp);
      push();  /* reserve the value register so nregs accounts for it */
      if (n == 1) {
        push(); pop();  /* and the block slot the OP_SETIDX fallback sets */
        pop_n(3);
        genop_1(s, OP_SETIDX, cursp());
      }
      else {
        push(); pop();  /* touch block slot so nregs covers the OP_SEND */
        pop_n(n+2);
        genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aset)), n+1);
      }
      break;
    }
    case PM_CALL_TARGET_NODE:
    {
      CAST(call_target);
      /* a written `self` is a call on self, so OP_SSEND, which fills the
         receiver register itself */
      int noself = nint(cast->receiver) == PM_SELF_NODE;
      if (noself) {
        push();
      }
      else {
        codegen(s, cast->receiver, VAL);
      }
      /* the value to assign lives in sp (set by the caller for multiple
         assignment) and goes in the register after the receiver, which the
         `aset` arm above reserves the same way: the OP_SEND below reads its
         one argument from there and its block from the register after that,
         so both have to be counted or `nregs` leaves the frame short of them */
      genop_2(s, OP_MOVE, cursp(), sp);
      push();  /* reserve the value register so nregs accounts for it */
      push(); pop();  /* touch block slot so nregs covers the OP_SEND */
      pop_n(2);
      genop_3(s, noself ? OP_SSEND : OP_SEND, cursp(), new_sym(s, cast->name), 1);
      break;
    }
    default:
    {
      codegen_error(s, "Not implemented (#2)");
      break;
    }
  }
  if (val) push();
}

static int
scope_body(mrc_codegen_scope *s, mrc_node *tree, int val)
{
  mrc_constant_id_list *nlv;
  mrc_node *statements;
  switch (nint(tree)) {
    case PM_PROGRAM_NODE:
    {
      CAST3(program, tree, program);
      nlv = &program->locals;
      statements = (mrc_node *)program->statements;
      break;
    }
    case PM_CLASS_NODE:
    {
      CAST3(class, tree, cls);
      nlv = &cls->locals;
      statements = cls->body;
      break;
    }
    case PM_SINGLETON_CLASS_NODE:
    {
      CAST3(singleton_class, tree, sclass);
      nlv = &sclass->locals;
      statements = sclass->body;
      break;
    }
    case PM_MODULE_NODE:
    {
      CAST3(module, tree, module);
      nlv = &module->locals;
      statements = module->body;
      break;
    }
    default:
    {
      codegen_error(s, "Not implemented (#3)");
      statements = NULL;
      nlv = NULL;
      break;
    }
  }
  mrc_codegen_scope *scope = scope_new(s->c, s, nlv);

  codegen(scope, statements, VAL);

  // For PICOIRB
  s->c->scope_sp = scope->sp - 1;

  gen_return(scope, OP_RETURN, scope->sp-1);
  if (!s->iseq) {
    genop_0(scope, OP_STOP);
  }
  scope_finish(scope);
  if (!s->irep) {
    /* should not happen */
    return 0;
  }
  return s->irep->rlen - 1;
}


static int
gen_hash(mrc_codegen_scope *s, mrc_node *tree, int val, int limit)
{
  struct pm_node_list elements;
  if (nint(tree) == PM_HASH_NODE) {
    CAST(hash);
    elements = cast->elements;
  }
  else {
    CAST(keyword_hash);
    elements = cast->elements;
  }

  int slimit = GEN_VAL_STACK_MAX;
  if (cursp() >= GEN_LIT_ARY_MAX) slimit = INT16_MAX;
  int len = 0;
  mrc_bool update = FALSE;
  mrc_bool first = TRUE;

  for (size_t i = 0; i < elements.size; i++) {
    if (nint(elements.nodes[i]) == PM_ASSOC_SPLAT_NODE) {
      CAST3(assoc_splat, elements.nodes[i], assocsplat);
      if (val && first) {
        genop_2(s, OP_HASH, cursp(), 0);
        push();
        update = TRUE;
      }
      else if (val && len > 0) {
        pop_n(len*2);
        if (!update) {
          genop_2(s, OP_HASH, cursp(), len);
        }
        else {
          pop();
          genop_2(s, OP_HASHADD, cursp(), len);
        }
        push();
      }
      if (assocsplat->value) {
        codegen(s, assocsplat->value, val);
      } else if (val) {
        /* anonymous keyword splat: load local variable '**' */
        pm_constant_id_t dastr = MRC_OPSYM_2(pow);
        gen_anon_splat(s, dastr);
      }
      if (val && (len > 0 || update)) {
        pop(); pop();
        genop_1(s, OP_HASHCAT, cursp());
        push();
      }
      update = TRUE;
      len = 0;
    }
    else {
      CAST3(assoc, elements.nodes[i], assoc);
      codegen(s, assoc->key, val);
      codegen(s, assoc->value, val);
      len++;
    }
    if (val && cursp() >= slimit) {
      pop_n(len*2);
      if (!update) {
        genop_2(s, OP_HASH, cursp(), len);
      }
      else {
        pop();
        genop_2(s, OP_HASHADD, cursp(), len);
      }
      push();
      update = TRUE;
      len = 0;
    }
    first = FALSE;
  }
  /* Once a `**` or a flush has started the hash, the pairs left over are
     added to it whatever their count, as gen_values_upto() tests `first`
     before its limit: a hash of their own would sit a register above the
     one the caller reads. */
  if (update) {
    if (val && len > 0) {
      pop_n(len*2+1);
      genop_2(s, OP_HASHADD, cursp(), len);
      push();
    }
    return -1;                  /* variable length */
  }
  if (val && len > limit) {
    pop_n(len*2);
    genop_2(s, OP_HASH, cursp(), len);
    push();
    return -1;
  }
  return len;
}

/* Attribute assignment (`recv.attr = v`, `recv[i] = v`) as an expression.
   Prism bundles the RHS as the last positional argument of the call node.
   The whole expression must evaluate to that RHS, not to the setter's
   return value, so the RHS is copied into a reserved slot below the call
   frame and used as the result while the SEND result is discarded.  With
   `recv_ready` the receiver has been evaluated already and sits at
   cursp()-1. */
static void
gen_call_assign(mrc_codegen_scope *s, mrc_node *tree, int val, int safe, int recv_ready)
{
  CAST(call);
  const mrc_sym sym = cast->name;
  int skip = 0, n = 0, noself = 0, noop = no_optimize(s);
  int top, callsp, opt_op = 0;

  if (!noop && sym == MRC_OPSYM_2(aset)) opt_op = OP_SETIDX;

  if (recv_ready) {
    /* the receiver's slot becomes the room for retval, and the receiver
       moves up above it */
    top = cursp()-1;
    gen_move(s, cursp(), top, 1);
    push();
    callsp = cursp()-1;
  }
  else {
    top = cursp();
    push();                    /* room for retval */
    callsp = cursp();

    /* receiver: a written `self` is a call on self, which OP_SSEND makes
       so that a private setter is reachable as in CRuby; the register is
       still loaded where an instruction reads it before the send, that
       is for OP_SETIDX and for the `&.` nil check */
    if (cast->receiver == NULL) {
      noself = 1;
      push();
    }
    else if (nint(cast->receiver) == PM_SELF_NODE) {
      noself = 1;
      if (opt_op || safe) {
        codegen(s, cast->receiver, VAL);
      }
      else {
        push();
      }
    }
    else {
      codegen(s, cast->receiver, VAL);
    }
  }
  if (safe) {
    int recv = cursp()-1;
    /* nil&.x = v is nil: the jump below skips the move of v to the result
       slot, which would otherwise keep whatever it held */
    if (val) genop_1(s, OP_LOADNIL, top);
    gen_move(s, cursp(), recv, 1);
    skip = genjmp2_0(s, OP_JMPNIL, cursp(), val);
  }

  /* The indices, then the RHS, which is the last of the arguments and is
     generated apart from them: a splat among the indices gathers them into
     an array, and the RHS has to be held back from it until it has been
     copied to the result slot.  13 leaves room for the RHS under
     CALL_MAXARGS, which is the mark for arguments gathered in an array
     rather than a count of them. */
  CAST3(arguments, cast->arguments, arguments);
  int gathered = 0;
  if (arguments && 0 < arguments->arguments.size) {
    size_t last = arguments->arguments.size - 1;
    n = gen_values_upto(s, (mrc_node *)arguments, VAL, 13, last);
    if (n < 0) {                /* the indices are in an array at cursp() */
      gathered = 1;
      push();
    }
    codegen(s, (mrc_node *)arguments->arguments.nodes[last], VAL);
    if (!gathered) n++;
  }
  if (val) {
    /* nopeep: keep the RHS in its argument slot for the SEND, while also
       copying it to the reserved result slot */
    gen_move(s, top, cursp()-1, 1);   /* preserve the RHS as the result */
  }

  if (gathered) {
    /* the RHS joins the indices in their array, which is the one argument */
    pop();
    pop();
    genop_2(s, OP_ARYPUSH, cursp(), 1);
    push();
    n = CALL_MAXARGS;
  }

  push(); pop();
  s->sp = callsp;
  set_call_lineno(s, cast);

  if (opt_op == OP_SETIDX && n == 2) {
    genop_1(s, OP_SETIDX, cursp());
  }
  else if (noself) {
    genop_3(s, OP_SSEND, cursp(), new_sym(s, sym), n);
  }
  else {
    genop_3(s, OP_SEND, cursp(), new_sym(s, sym), n);
  }

  if (safe) {
    dispatch(s, skip);
  }

  s->sp = top;
  if (val) {
    push();
  }
}

/* Are the call arguments simple enough for gen_call_assign (no splat,
   keyword hash, or forwarding that would obscure the RHS position)? */
static mrc_bool
attr_assign_simple_args(pm_call_node_t *cast)
{
  if (cast->arguments == NULL) return FALSE;
  pm_arguments_node_t *arguments = (pm_arguments_node_t *)cast->arguments;
  if (arguments->arguments.size == 0) return FALSE;
  for (size_t i = 0; i < arguments->arguments.size; i++) {
    int t = nint((mrc_node *)arguments->arguments.nodes[i]);
    /* A splat is gathered by gen_values_upto(); keywords and forwarding are
       not what an index assignment can be written with. */
    if (t == PM_KEYWORD_HASH_NODE || t == PM_FORWARDING_ARGUMENTS_NODE) {
      return FALSE;
    }
  }
  return TRUE;
}

static void
gen_call(mrc_codegen_scope *s, mrc_node *tree, int val, int safe, int recv_ready)
{
  CAST(call);
  const mrc_sym sym = cast->name;

  if (val && (cast->base.flags & PM_CALL_NODE_FLAGS_ATTRIBUTE_WRITE) &&
      attr_assign_simple_args(cast)) {
    gen_call_assign(s, tree, val, safe, recv_ready);
    return;
  }
  int skip = 0, n = 0, nk = 0, noop = no_optimize(s), noself = 0, blk = 0;
  int sp_save = recv_ready ? cursp()-1 : cursp();

  if (recv_ready) {
    /* the receiver has been evaluated already and sits at cursp()-1 */
  }
  else if (cast->receiver == NULL) {
    noself = noop = 1;
    push();
  }
  else if (nint(cast->receiver) == PM_SELF_NODE) {
    noself = noop = 1;
    /* OP_SSEND fills the receiver register itself; only the nil check of
       `self&.m` reads it before then, so it is loaded for that */
    if (safe) {
      codegen(s, cast->receiver, VAL);
    }
    else {
      push();
    }
  }
  else {
    codegen(s, cast->receiver, VAL); /* receiver */
  }
  if (safe) {
    int recv = cursp()-1;
    gen_move(s, cursp(), recv, 1);
    skip = genjmp2_0(s, OP_JMPNIL, cursp(), val);
  }
  CAST3(arguments, cast->arguments, arguments);
  if (arguments) {
    if (0 < arguments->arguments.size) {            /* positional arguments */
      n = gen_values(s, (mrc_node *)arguments, VAL, 14);
      if (n < 0) {              /* variable length */
        noop = 1;               /* not operator */
        n = 15;
        push();
      }
    }
    for (size_t i = 0; i < arguments->arguments.size; i++) {
      mrc_node *t = (mrc_node *)arguments->arguments.nodes[i];
      if (nint(t) == PM_KEYWORD_HASH_NODE) {       /* keyword arguments */
        noop = 1;
        nk = gen_hash(s, t, VAL, 14);
        if (nk < 0) nk = 15;
      }
    }
  }
  if (cast->block) {
    codegen(s, cast->block, VAL);
    pop();
    noop = 1;
    blk = 1;
  }
  if (cast->arguments && cast->arguments->base.flags &PM_ARGUMENTS_NODE_FLAGS_CONTAINS_FORWARDING) {
    blk = 1;
    n = 0xFF;
  }
  push();pop();
  s->sp = sp_save;
  set_call_lineno(s, cast);

  if (!noop && sym == MRC_OPSYM_2(add) && n == 1)  {
    gen_addsub(s, OP_ADD, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(sub) && n == 1)  {
    gen_addsub(s, OP_SUB, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(mul) && n == 1)  {
    genop_1(s, OP_MUL, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(div) && n == 1)  {
    genop_1(s, OP_DIV, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(lt) && n == 1)  {
    genop_1(s, OP_LT, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(le) && n == 1)  {
    genop_1(s, OP_LE, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(gt) && n == 1)  {
    genop_1(s, OP_GT, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(ge) && n == 1)  {
    genop_1(s, OP_GE, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(eq) && n == 1)  {
    genop_1(s, OP_EQ, cursp());
  }
  else if (!noop && sym == MRC_OPSYM_2(aset) && n == 2)  {
    genop_1(s, OP_SETIDX, cursp());
  }
  else if (!noop && n == 0 && gen_uniop(s, sym, cursp())) {
    /* a literal absorbed its sign */
  }
  else if (!noop && n == 1 && gen_binop(s, sym, cursp())) {
    /* an index opcode was emitted */
  }
  else if (noself) {
    if (!blk && n == 0 && nk == 0) {
      genop_2(s, OP_SSEND0, cursp(), new_sym(s, sym));
    }
    else {
      genop_3(s, blk ? OP_SSENDB : OP_SSEND, cursp(), new_sym(s, sym), n|(nk<<4));
    }
  }
  else if (!blk && n == 0 && nk == 0) {
    genop_2(s, OP_SEND0, cursp(), new_sym(s, sym));
  }
  else {
    genop_3(s, blk ? OP_SENDB : OP_SEND, cursp(), new_sym(s, sym), n|(nk<<4));
  }
  if (safe) {
    dispatch(s, skip);
  }
  if (val) {
    push();
  }
}

/* The index OP_AREF reads an element with is the third operand of a BBB
   instruction, and OP_EXT1 to OP_EXT3 widen only the first two, so a list of
   more than 256 elements cannot name its later ones. Every 255 elements the
   array is rebased on the ones not read yet and the index starts over.
   Dropping what has already been read leaves the groups that follow anchored
   where they were, so a rest and its post targets still choose the same
   elements. `scratch` is a register reserved for the whole walk by
   gen_aref_scratch(); `base` is what the index counts from now, and what this
   returns is what it counts from next. */
static int
gen_aref_rebase(mrc_codegen_scope *s, int base, int scratch)
{
  if (base != scratch) {
    gen_move(s, scratch, base, 0);
  }
  genop_3(s, OP_APOST, scratch, 255, 0);
  return scratch;
}

/* The register gen_aref_rebase() rebases into, or -1 when `len` elements are
   few enough to be read without one. */
static int
gen_aref_scratch(mrc_codegen_scope *s, int len)
{
  if (len <= 255) return -1;
  int scratch = cursp();
  push();
  return scratch;
}

/* The mrbc a build makes for itself has neither target macro set, and compiles
   for mruby. */
#if defined(MRB_USE_TO_ARY) && !defined(MRC_TARGET_MRUBYC)
# define MRC_CALL_TO_ARY
#endif

#ifdef MRC_CALL_TO_ARY
/* Leave the array that the value at `rhs` stands for in cursp(): what its
   `to_ary` answers, or the value itself. `Object` takes the call, as the
   value may be a BasicObject. */
static void
gen_masgn_ary(mrc_codegen_scope *s, int rhs)
{
  static const char mid[] = "__masgn_ary";
  int reg = cursp();

  genop_1(s, OP_OCLASS, reg);
  push();
  gen_move(s, cursp(), rhs, 1);
  push(); push(); pop();        /* argument and block slot */
  pop(); pop();
  genop_3(s, OP_SEND, reg, new_sym(s, nsym(s->c->p, (const uint8_t*)mid, sizeof(mid)-1)), 1);
}
#endif

static void
gen_massignment(mrc_codegen_scope *s, mrc_node *tree, int rhs, int val)
{
  CAST(multi_write);
  int n = cast->lefts.size, post = cast->rights.size;
  int has_rest = cast->rest && nint(cast->rest) != PM_IMPLICIT_REST_NODE;
  int base = rhs; /* the array the index below counts from */
  int idx = 0;    /* how far into `base` the pre targets have come */
  int scratch;
  int held = 0;   /* registers taken for the converted array */

  /* The post count is the third operand of OP_APOST and cannot be rebased
     away: whether the post targets are filled from the front or from the back
     depends on how long the array turns out to be, and each rebase would
     decide that over again for the group it split off. */
  if (255 < post) {
    codegen_error(s, "too many post-splat assignment targets");
  }
#ifdef MRC_CALL_TO_ARY
  gen_masgn_ary(s, rhs);
  base = cursp();
  push(); held = 1;             /* kept until the targets are filled */
#endif
  scratch = gen_aref_scratch(s, n);
  if (0 < n) { /* pre */
    for (int i = 0; i < n; i++) {
      if (idx == 255) {
        base = gen_aref_rebase(s, base, scratch);
        idx = 0;
      }
      int sp = cursp();
      genop_3(s, OP_AREF, sp, base, idx++);
      push();
      gen_assignment(s, cast->lefts.nodes[i], NULL, sp, NOVAL);
      pop();
    }
  }
  if (has_rest || 0 < post) {
    gen_move(s, cursp(), base, val);
    int sp = cursp();
    /* OP_APOST fills sp..sp+post, and the targets keep being read from there
       while they are assigned: a call or index target assigns through a send
       built from cursp() up, so those registers have to be reserved first */
    push_n(post+1);
    genop_3(s, OP_APOST, sp, idx, post);
    if (has_rest) { /* rest */
      pm_node_t *rest_expr = ((pm_splat_node_t *)cast->rest)->expression;
      if (rest_expr) {
        gen_assignment(s, rest_expr, NULL, sp, NOVAL);
      }
    }
    for (int i = 0; i < post; i++) {
      gen_assignment(s, cast->rights.nodes[i], NULL, sp+i+1, NOVAL);
    }
    pop_n(post+1);
    if (0 <= scratch) { /* the value is the original array, not a rebased one */
      pop();
      scratch = -1;
    }
    pop_n(held);
    held = 0;
    if (val) {
      gen_move(s, cursp(), rhs, 0);
    }
  }
  if (0 <= scratch) {
    pop();
  }
  pop_n(held);
}

/* Fail the match unless `value` answers `===` for the value at `target`: the
   test the constant of `Const[...]` and `Const(...)` makes, and the one a pin
   pattern makes over what `^` names. */
static void
gen_pattern_eqq(mrc_codegen_scope *s, mrc_node *value, int target, uint32_t *fail_pos)
{
  codegen(s, value, VAL);
  gen_move(s, cursp(), target, 0);
  push(); push(); pop(); pop(); pop();
  genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(eqq)), 1);
  *fail_pos = genjmp2(s, OP_JMPNOT, cursp(), *fail_pos, 1);
}

/* Fail the match unless the value at `target` answers `mid`.  A pattern asks
   before it sends, so a subject with no deconstruction hook simply does not
   match, the way CRuby has it, rather than raising NoMethodError. */
static void
gen_pattern_respond_to(mrc_codegen_scope *s, int target, mrc_sym mid, uint32_t *fail_pos, int cache)
{
  int reg = cursp();

  gen_move(s, reg, target, 0);
  push();                       /* protect receiver */
  genop_2(s, OP_LOADSYM, cursp(), new_sym(s, mid));
  push();                       /* protect the argument */
  push(); pop();                /* touch block slot */
  s->sp = reg;
  genop_3(s, OP_SEND, reg, new_sym(s, MRC_SYM_2(respond_to_p)), 1);
  if (cache) gen_move(s, cache, reg, 1);
  *fail_pos = genjmp2(s, OP_JMPNOT, reg, *fail_pos, 1);
}

/* Send `deconstruct` to `target` and leave the array in cursp().  `cache` is
   the register an enclosing `case/in` keeps for the answer across its
   clauses, or 0 for a pattern with none: `nil` until a clause asks, `false`
   once the subject has turned out to have no hook, the array otherwise.  A
   later clause reads it instead of asking again, as CRuby does. */
static void
gen_pattern_deconstruct(mrc_codegen_scope *s, int target, uint32_t *fail_pos, int cache)
{
  int reg = cursp();
  uint32_t ask = JMPLINK_START, have = JMPLINK_START;

  if (cache) {
    ask = genjmp2(s, OP_JMPNIL, cache, JMPLINK_START, 1);
    *fail_pos = genjmp2(s, OP_JMPNOT, cache, *fail_pos, 1);
    gen_move(s, reg, cache, 1);
    have = genjmp(s, OP_JMP, JMPLINK_START);
    dispatch(s, ask);
  }
  gen_pattern_respond_to(s, target, MRC_SYM_1(deconstruct), fail_pos, cache);
  gen_move(s, reg, target, 0);
  push_n(2); pop_n(2);          /* space for receiver and a block */
  genop_3(s, OP_SEND, reg, new_sym(s, MRC_SYM_1(deconstruct)), 0);
  if (cache) {
    gen_move(s, cache, reg, 1);
    dispatch(s, have);
  }
}

/* Whether `pattern`, at the top of an `in` clause, would send `deconstruct`
   to the subject: it is an array or find pattern, or holds one under a
   guard, a capture or an alternative. */
static int
pattern_deconstructs(mrc_node *pattern)
{
  for (;;) {
    switch (nint(pattern)) {
    case PM_IF_NODE:
      {
        pm_if_node_t *n = (pm_if_node_t *)pattern;
        if (!n->statements || n->statements->body.size == 0) return FALSE;
        pattern = n->statements->body.nodes[0];
      }
      break;
    case PM_UNLESS_NODE:
      {
        pm_unless_node_t *n = (pm_unless_node_t *)pattern;
        if (!n->statements || n->statements->body.size == 0) return FALSE;
        pattern = n->statements->body.nodes[0];
      }
      break;
    case PM_CAPTURE_PATTERN_NODE:
      pattern = (mrc_node *)((pm_capture_pattern_node_t *)pattern)->value;
      break;
    case PM_ALTERNATION_PATTERN_NODE:
      {
        pm_alternation_pattern_node_t *n = (pm_alternation_pattern_node_t *)pattern;
        if (pattern_deconstructs((mrc_node *)n->left)) return TRUE;
        pattern = (mrc_node *)n->right;
      }
      break;
    case PM_ARRAY_PATTERN_NODE:
    case PM_FIND_PATTERN_NODE:
      return TRUE;
    default:
      return FALSE;
    }
  }
}

/* Generate pattern matching code for a single pattern.
 * target: stack position of the value being matched
 * fail_pos: linked list of jump positions for pattern match failure
 * known_array_len: -1 if unknown, >= 0 if target is known to be an array of that length
 * cache: register of the `case/in` that keeps what `deconstruct` answered, or 0
 */
/* Put a jump that leaves a pattern on the chain the clause dispatches at its
   end.  genjmp2() answers JMPLINK_START when its peephole found the jump can
   never be taken and emitted none, as it does for the `if true` of a guard;
   the chain is then what it already was, and storing that answer as the chain
   would drop every jump on it, leaving each one with the zero it was written
   with, which is the start of the irep. */
static void
gen_pattern_fail_jmp(mrc_codegen_scope *s, mrc_code op, uint16_t a, uint32_t *fail_pos, int val)
{
  uint32_t tmp = genjmp2(s, op, a, *fail_pos, val);

  if (tmp != JMPLINK_START) *fail_pos = tmp;
}

static void
codegen_pattern_1(mrc_codegen_scope *s, mrc_node *pattern, int target, uint32_t *fail_pos, int known_array_len, int cache);

/* A pattern is walked by codegen_pattern_1() and not by codegen(), so its
   nesting is not on the count codegen() keeps against MRC_CODEGEN_LEVEL_MAX,
   and source of any depth would recurse there until the C stack ran out.  It
   goes on the same count here: the two walks are the same resource, and how
   deep either may go is a property of the compiler rather than of the machine
   it was built for, which is what makes a count portable where a measure of
   the stack in bytes is not.  The walk below has exits of its own, so the
   count is kept here, where there is one. */
static void
codegen_pattern(mrc_codegen_scope *s, mrc_node *pattern, int target, uint32_t *fail_pos, int known_array_len, int cache)
{
  int rlev = s->rlev;

  s->rlev++;
  if (s->rlev > MRC_CODEGEN_LEVEL_MAX) {
    s->rlev = rlev;
    codegen_error(s, "too complex pattern");
  }
  codegen_pattern_1(s, pattern, target, fail_pos, known_array_len, cache);
  s->rlev = rlev;
}

static void
codegen_pattern_1(mrc_codegen_scope *s, mrc_node *pattern, int target, uint32_t *fail_pos, int known_array_len, int cache)
{
  uint32_t tmp;

  /* A pattern reads `target` more than once: it asks whether the value answers
     the deconstruction hook before sending it, and a later alternative or a
     later `in` clause reads it again.  The instruction that produced the value
     is therefore not the last use the peephole would take this pattern's first
     read for, so label the point before generating any of the pattern. */
  new_label(s);

  /* Handle guard clause wrapper (PM_IF_NODE wrapping the actual pattern) */
  if (nint(pattern) == PM_IF_NODE) {
    pm_if_node_t *if_n = (pm_if_node_t *)pattern;
    /* In Prism: in pattern if condition
     * The IfNode.statements contains the actual pattern
     * The IfNode.predicate contains the guard condition */
    if (if_n->statements) {
      pm_statements_node_t *stmts = if_n->statements;
      if (stmts->body.size > 0) {
        /* Extract and match the inner pattern first */
        mrc_node *inner_pattern = stmts->body.nodes[0];
        codegen_pattern(s, inner_pattern, target, fail_pos, known_array_len, cache);
      }
    }
    /* Generate the guard condition */
    if (if_n->predicate) {
      codegen(s, (mrc_node *)if_n->predicate, VAL);
      pop();
      /* if guard: fail if guard is false */
      gen_pattern_fail_jmp(s, OP_JMPNOT, cursp(), fail_pos, 0);
    }
    return;
  }

  /* Handle unless guard clause (PM_UNLESS_NODE wrapping the actual pattern) */
  if (nint(pattern) == PM_UNLESS_NODE) {
    pm_unless_node_t *unless_n = (pm_unless_node_t *)pattern;
    /* In Prism: in pattern unless condition
     * The UnlessNode.statements contains the actual pattern
     * The UnlessNode.predicate contains the guard condition */
    if (unless_n->statements) {
      pm_statements_node_t *stmts = unless_n->statements;
      if (stmts->body.size > 0) {
        /* Extract and match the inner pattern first */
        mrc_node *inner_pattern = stmts->body.nodes[0];
        codegen_pattern(s, inner_pattern, target, fail_pos, known_array_len, cache);
      }
    }
    /* Generate the guard condition */
    if (unless_n->predicate) {
      codegen(s, (mrc_node *)unless_n->predicate, VAL);
      pop();
      /* unless guard: fail if guard is true (inverted from if) */
      gen_pattern_fail_jmp(s, OP_JMPIF, cursp(), fail_pos, 0);
    }
    return;
  }

  switch (nint(pattern)) {
  /* Value patterns: literals and constants */
  case PM_INTEGER_NODE:
  case PM_FLOAT_NODE:
  case PM_RATIONAL_NODE:
  case PM_IMAGINARY_NODE:
  case PM_STRING_NODE:
  case PM_INTERPOLATED_STRING_NODE:
  case PM_X_STRING_NODE:
  case PM_INTERPOLATED_X_STRING_NODE:
  case PM_SYMBOL_NODE:
  case PM_INTERPOLATED_SYMBOL_NODE:
  case PM_REGULAR_EXPRESSION_NODE:
  case PM_INTERPOLATED_REGULAR_EXPRESSION_NODE:
  case PM_RANGE_NODE:
  case PM_TRUE_NODE:
  case PM_FALSE_NODE:
  case PM_NIL_NODE:
  case PM_SELF_NODE:
  case PM_SOURCE_FILE_NODE:
  case PM_SOURCE_LINE_NODE:
  case PM_SOURCE_ENCODING_NODE:
  case PM_ARRAY_NODE:   /* %w[] and %i[] */
  case PM_LAMBDA_NODE:
  case PM_CONSTANT_READ_NODE:
  case PM_CONSTANT_PATH_NODE:
    {
      /* Generate: pattern_value === target */
      codegen(s, pattern, VAL);
      gen_move(s, cursp(), target, 0);
      push(); push(); pop(); pop(); pop();
      genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(eqq)), 1);
      /* Jump to fail if not matched */
      tmp = genjmp2(s, OP_JMPNOT, cursp(), *fail_pos, 1);
      *fail_pos = tmp;
    }
    break;

  case PM_LOCAL_VARIABLE_TARGET_NODE:
    {
      CAST3(local_variable_target, pattern, var_target);
      gen_pattern_bind(s, var_target, target);
      /* Variable pattern always matches */
    }
    break;

  case PM_IMPLICIT_NODE:
    {
      /* Unwrap implicit node and process inner value */
      pm_implicit_node_t *implicit = (pm_implicit_node_t *)pattern;
      codegen_pattern(s, (mrc_node *)implicit->value, target, fail_pos, known_array_len, 0);
    }
    break;

  case PM_PARENTHESES_NODE:
    {
      /* `(pattern)` groups a pattern, as around an alternation that is one
         element of an array pattern; the parentheses hold the pattern itself,
         not a statement list. Left to the default below, every such pattern
         failed. */
      CAST3(parentheses, pattern, paren);
      if (paren->body == NULL) {
        tmp = genjmp(s, OP_JMP, *fail_pos);
        *fail_pos = tmp;
        break;
      }
      codegen_pattern(s, (mrc_node *)paren->body, target, fail_pos, known_array_len, cache);
    }
    break;

  case PM_ALTERNATION_PATTERN_NODE:
    {
      CAST3(alternation_pattern, pattern, pat_alt);
      uint32_t left_fail = JMPLINK_START;
      uint32_t success_pos = JMPLINK_START;

      /* Try left pattern */
      codegen_pattern(s, (mrc_node *)pat_alt->left, target, &left_fail, known_array_len, cache);

      /* Optimize JMPNOT+JMP to JMPIF when possible: only when the left
         pattern's tail is an OP_JMPNOT, which is told by decoding the last
         instruction emitted. Reading the byte two before the operand instead
         answered for a plain OP_JMP (the default case below emits one) with
         the operand of whatever came before it, which once spelled OP_JMPNOT
         by chance and had that operand rewritten. */
      struct mrc_insn_data last = mrc_last_insn(s);
      if (nint(pat_alt->left) != PM_ALTERNATION_PATTERN_NODE &&
          /* nothing may already jump here: an alternation nested in the
             left pattern sends its successes to this pc, and the rewrite
             makes this pc the place the left pattern fails to */
          s->lastlabel != s->pc &&
          left_fail != JMPLINK_START && left_fail + 2 == s->pc &&
          last.insn == OP_JMPNOT && addr_pc(s, last.addr) + 2 == left_fail) {
        /* Extract the previous link from the JMPNOT chain */
        int16_t prev_offset = (int16_t)PEEK_S(s->iseq + left_fail);
        int32_t next_addr = (int32_t)(left_fail + 2) + prev_offset;
        uint32_t prev_link = (prev_offset == 0 || next_addr == 0) ? JMPLINK_START : (uint32_t)next_addr;
        /* Convert JMPNOT to JMPIF */
        s->iseq[left_fail - 2] = OP_JMPIF;
        /* Clear offset to mark end of success chain */
        emit_S(s, left_fail, 0);
        success_pos = left_fail;
        /* Continue with remaining fail chain */
        left_fail = prev_link;
      }
      else {
        /* Left succeeded - jump to success */
        tmp = genjmp(s, OP_JMP, success_pos);
        success_pos = tmp;
      }

      /* Left failed - try right pattern */
      if (left_fail != JMPLINK_START) {
        dispatch_linked(s, left_fail);
      }
      codegen_pattern(s, (mrc_node *)pat_alt->right, target, fail_pos, known_array_len, cache);

      /* Dispatch success jumps */
      if (success_pos != JMPLINK_START) {
        dispatch_linked(s, success_pos);
      }
    }
    break;

  case PM_CAPTURE_PATTERN_NODE:
    {
      CAST3(capture_pattern, pattern, pat_as);
      /* First match the inner pattern */
      codegen_pattern(s, (mrc_node *)pat_as->value, target, fail_pos, known_array_len, cache);
      /* Then bind the value to the variable */
      CAST3(local_variable_target, pat_as->target, var_target);
      gen_pattern_bind(s, var_target, target);
    }
    break;

  /* `^x`, `^@x`, `^@@x`, `^$x` and `^(expression)`: what the pin names is
     read the way any other expression is read, then asked `===`.  Reading it
     through codegen is what lets the pin reach a variable of an enclosing
     scope, an instance, class or global variable, and an expression. */
  case PM_PINNED_VARIABLE_NODE:
    {
      CAST3(pinned_variable, pattern, pat_pin);
      gen_pattern_eqq(s, (mrc_node *)pat_pin->variable, target, fail_pos);
    }
    break;

  case PM_PINNED_EXPRESSION_NODE:
    {
      CAST3(pinned_expression, pattern, pat_pin);
      gen_pattern_eqq(s, (mrc_node *)pat_pin->expression, target, fail_pos);
    }
    break;

  case PM_ARRAY_PATTERN_NODE:
    {
      CAST3(array_pattern, pattern, pat_arr);
      int pre_len = pat_arr->requireds.size;
      int post_len = pat_arr->posts.size;
      int arr_reg;
      int i;

      if (pat_arr->constant) {
        gen_pattern_eqq(s, (mrc_node *)pat_arr->constant, target, fail_pos);
      }

      /* Optimization: if we know the target is an array, skip deconstruct */
      if (known_array_len >= 0) {
        /* Use target directly as array register */
        arr_reg = target;

        /* Compile-time size check */
        if (pat_arr->rest == NULL) {
          /* No rest: exact length match required */
          if (known_array_len != pre_len + post_len) {
            /* Size mismatch - always fail */
            tmp = genjmp(s, OP_JMP, *fail_pos);
            *fail_pos = tmp;
            break;
          }
          /* Size matches, no runtime check needed */
        }
        else {
          /* Has rest: minimum length check */
          int min_len = pre_len + post_len;
          if (known_array_len < min_len) {
            /* Size too small - always fail */
            tmp = genjmp(s, OP_JMP, *fail_pos);
            *fail_pos = tmp;
            break;
          }
          /* Size sufficient, no runtime check needed */
        }

        /* Match pre-rest elements using AREF */
        {
          int base = arr_reg, idx = 0;
          int scratch = gen_aref_scratch(s, pre_len);
          for (i = 0; i < pre_len; i++) {
            if (idx == 255) {
              base = gen_aref_rebase(s, base, scratch);
              idx = 0;
            }
            /* Get arr[i] using AREF */
            int sp = cursp();
            genop_3(s, OP_AREF, sp, base, idx++);
            push();
            /* Element is now at sp */
            /* Match element pattern (elements are not known arrays) */
            codegen_pattern(s, pat_arr->requireds.nodes[i], sp, fail_pos, -1, 0);
            pop();
          }
          if (0 <= scratch) {
            pop();
          }
        }

        /* Bind rest elements if rest is a variable */
        if (pat_arr->rest && nint(pat_arr->rest) == PM_SPLAT_NODE) {
          pm_splat_node_t *splat = (pm_splat_node_t *)pat_arr->rest;
          if (splat->expression && nint(splat->expression) == PM_LOCAL_VARIABLE_TARGET_NODE) {
            pm_local_variable_target_node_t *rest_var = (pm_local_variable_target_node_t *)splat->expression;
            /* Generate: arr[pre_len..-(post_len+1)] or arr[pre_len..-1] if no post */
            int sp_save = cursp();
            gen_move(s, cursp(), arr_reg, 0);
            push();
            gen_int(s, cursp(), pre_len);
            push();
            if (post_len > 0) {
              gen_int(s, cursp(), -(post_len + 1));
            }
            else {
              gen_int(s, cursp(), -1);
            }
            /* Create inclusive range */
            genop_1(s, OP_RANGE_INC, cursp() - 1);
            push(); pop();  /* touch block slot */
            s->sp = sp_save;
            genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aref)), 1);
            gen_pattern_bind(s, rest_var, cursp());
          }
        }

        /* Match post-rest elements using negative indices (GETIDX) */
        for (i = 0; i < post_len; i++) {
          gen_move(s, cursp(), arr_reg, 0);
          push();
          gen_int(s, cursp(), -(post_len - i));
          push(); pop();  /* space for the index */
          genop_1(s, OP_GETIDX, cursp() - 1);
          binop_reserve(s, cursp() - 1);
          /* Element is now at cursp-1 */
          codegen_pattern(s, pat_arr->posts.nodes[i], cursp() - 1, fail_pos, -1, 0);
          pop();
        }
      }
      else {
        gen_pattern_deconstruct(s, target, fail_pos, cache);
        arr_reg = cursp();
        push();  /* protect arr_reg on stack */

        /* Check if deconstruct returned nil */
        gen_pattern_fail_jmp(s, OP_JMPNIL, arr_reg, fail_pos, 0);

        /* Runtime size check: arr.size() == or >= expected */
        {
          int chk = cursp();
          gen_move(s, chk, arr_reg, 0);
          push_n(2); pop_n(2);  /* space for receiver and a block */
          genop_3(s, OP_SEND, chk, new_sym(s, MRC_SYM_1(size)), 0);
          /* R[chk] = size */
          gen_int(s, chk + 1, pre_len + post_len);
          if (pat_arr->rest == NULL) {
            genop_1(s, OP_EQ, chk);
            binop_reserve(s, chk);
          }
          else {
            genop_1(s, OP_GE, chk);
            binop_reserve(s, chk);
          }
          tmp = genjmp2(s, OP_JMPNOT, chk, *fail_pos, 1);
          *fail_pos = tmp;
        }

        /* Match pre-rest elements */
        {
          int base = arr_reg, idx = 0;
          int scratch = gen_aref_scratch(s, pre_len);
          for (i = 0; i < pre_len; i++) {
            if (idx == 255) {
              base = gen_aref_rebase(s, base, scratch);
              idx = 0;
            }
            int sp = cursp();
            genop_3(s, OP_AREF, sp, base, idx++);
            push();
            codegen_pattern(s, pat_arr->requireds.nodes[i], sp, fail_pos, -1, 0);
            pop();
          }
          if (0 <= scratch) {
            pop();
          }
        }

        /* Bind rest elements if rest is a variable */
        if (pat_arr->rest && nint(pat_arr->rest) == PM_SPLAT_NODE) {
          pm_splat_node_t *splat = (pm_splat_node_t *)pat_arr->rest;
          if (splat->expression && nint(splat->expression) == PM_LOCAL_VARIABLE_TARGET_NODE) {
            pm_local_variable_target_node_t *rest_var = (pm_local_variable_target_node_t *)splat->expression;
            int sp_save = cursp();
            gen_move(s, cursp(), arr_reg, 0);
            push();
            gen_int(s, cursp(), pre_len);
            push();
            if (post_len > 0) {
              gen_int(s, cursp(), -(post_len + 1));
            }
            else {
              gen_int(s, cursp(), -1);
            }
            genop_1(s, OP_RANGE_INC, cursp() - 1);
            push(); pop();  /* touch block slot */
            s->sp = sp_save;
            genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aref)), 1);
            /* Result at R[sp_save] */
            gen_pattern_bind(s, rest_var, cursp());
          }
        }

        /* Match post-rest elements using negative indices (GETIDX) */
        for (i = 0; i < post_len; i++) {
          gen_move(s, cursp(), arr_reg, 0);
          push();
          gen_int(s, cursp(), -(post_len - i));
          push(); pop();  /* space for the index */
          genop_1(s, OP_GETIDX, cursp() - 1);
          binop_reserve(s, cursp() - 1);
          codegen_pattern(s, pat_arr->posts.nodes[i], cursp() - 1, fail_pos, -1, 0);
          pop();
        }
        pop();  /* release arr_reg */
      }
    }
    break;

  case PM_HASH_PATTERN_NODE:
    {
      CAST3(hash_pattern, pattern, pat_hash);
      int hash_reg;
      int num_keys = 0;

      if (pat_hash->constant) {
        gen_pattern_eqq(s, (mrc_node *)pat_hash->constant, target, fail_pos);
      }

      /* Count regular (non-rest) keys */
      for (size_t i = 0; i < pat_hash->elements.size; i++) {
        if (nint(pat_hash->elements.nodes[i]) == PM_ASSOC_NODE) num_keys++;
      }

      int has_rest = pat_hash->rest != NULL;
      int has_double_nil = has_rest && nint(pat_hash->rest) == PM_NO_KEYWORDS_PARAMETER_NODE;

      /* Call target.deconstruct_keys(keys_array or nil).
       * Pass keys_array only when no rest pattern (partial-match optimization).
       * Pass nil when any ** is present so deconstruct_keys returns all keys. */
      gen_pattern_respond_to(s, target, MRC_SYM_1(deconstruct_keys), fail_pos, 0);

      hash_reg = cursp();
      gen_move(s, hash_reg, target, 0);
      push(); /* protect receiver */

      if (!has_rest && num_keys > 0) {
        int keys_base = cursp();
        for (size_t i = 0; i < pat_hash->elements.size; i++) {
          mrc_node *elem = pat_hash->elements.nodes[i];
          if (nint(elem) == PM_ASSOC_NODE) {
            pm_assoc_node_t *assoc = (pm_assoc_node_t *)elem;
            codegen(s, (mrc_node *)assoc->key, VAL);
          }
        }
        pop_n(num_keys);
        genop_2(s, OP_ARRAY, keys_base, num_keys);
        push(); /* protect keys arg */
        push(); pop(); /* touch block slot */
        s->sp = hash_reg;
        genop_3(s, OP_SEND, hash_reg, new_sym(s, MRC_SYM_1(deconstruct_keys)), 1);
      }
      else {
        genop_1(s, OP_LOADNIL, cursp());
        push(); /* protect nil arg */
        push(); pop(); /* touch block slot */
        s->sp = hash_reg;
        genop_3(s, OP_SEND, hash_reg, new_sym(s, MRC_SYM_1(deconstruct_keys)), 1);
      }
      push(); /* protect hash_reg */

      /* Check all keys exist and get values via __pat_values.
       * __pat_values(keys_array) returns an array of values in key order,
       * or false if any key is missing.  It runs even for a pattern with no
       * keys, since it is also the type check: __pat_values is Hash's, and
       * Object's raises the TypeError CRuby raises when #deconstruct_keys
       * answers anything but a Hash, a nil included. */
      {
        int vals_reg = cursp();
        gen_move(s, vals_reg, hash_reg, 0);
        push(); /* protect receiver */

        int keys_base = cursp();
        for (size_t i = 0; i < pat_hash->elements.size; i++) {
          mrc_node *elem = pat_hash->elements.nodes[i];
          if (nint(elem) == PM_ASSOC_NODE) {
            pm_assoc_node_t *assoc = (pm_assoc_node_t *)elem;
            codegen(s, (mrc_node *)assoc->key, VAL);
          }
        }
        pop_n(num_keys);
        genop_2(s, OP_ARRAY, keys_base, num_keys);
        push(); /* protect keys arg */
        push(); pop(); /* touch block slot */
        s->sp = vals_reg;
        genop_3(s, OP_SEND, vals_reg, new_sym(s, MRC_SYM_1(__pat_values)), 1);
        push(); /* protect vals_reg */

        /* __pat_values returns false when a key is missing */
        tmp = genjmp2(s, OP_JMPNOT, vals_reg, *fail_pos, 1);
        *fail_pos = tmp;

        /* Match each value against its sub-pattern using vals_reg[i] */
        int loop_sp = cursp();
        int key_idx = 0;
        for (size_t i = 0; i < pat_hash->elements.size; i++) {
          mrc_node *elem = pat_hash->elements.nodes[i];
          if (nint(elem) == PM_ASSOC_NODE) {
            pm_assoc_node_t *assoc = (pm_assoc_node_t *)elem;

            int val_reg = cursp();
            gen_move(s, val_reg, vals_reg, 0);
            push(); /* protect receiver */
            gen_int(s, cursp(), key_idx);
            push(); /* protect index arg */
            push(); pop(); /* touch block slot */
            s->sp = val_reg;
            genop_3(s, OP_SEND, val_reg, new_sym(s, MRC_OPSYM_2(aref)), 1);

            /* Prism gives the shorthand `{a:}` an implicit local target
               as its value, so there is always a sub-pattern to match. */
            push(); /* keep the value below cursp() for the sub-pattern */
            codegen_pattern(s, (mrc_node *)assoc->value, val_reg, fail_pos, -1, 0);
            s->sp = loop_sp;
            key_idx++;
          }
        }
        pop(); /* release vals_reg */
      }

      /* Handle rest pattern */
      if (has_double_nil || (!has_rest && num_keys == 0)) {
        /* **nil or empty {}: exact match - verify hash.size == num_keys */
        int chk = cursp();
        gen_move(s, chk, hash_reg, 0);
        push_n(2); pop_n(2); /* space for receiver and a block */
        genop_3(s, OP_SEND, chk, new_sym(s, MRC_SYM_1(size)), 0);
        gen_int(s, chk + 1, num_keys);
        genop_1(s, OP_EQ, chk);
        binop_reserve(s, chk);
        tmp = genjmp2(s, OP_JMPNOT, chk, *fail_pos, 1);
        *fail_pos = tmp;
      }
      else if (has_rest && !has_double_nil) {
        if (nint(pat_hash->rest) == PM_ASSOC_SPLAT_NODE) {
          pm_assoc_splat_node_t *splat = (pm_assoc_splat_node_t *)pat_hash->rest;
          /* Named **var: capture remaining keys via hash.__except(keys_array) */
          if (splat->value && nint(splat->value) == PM_LOCAL_VARIABLE_TARGET_NODE) {
            pm_local_variable_target_node_t *rest_var = (pm_local_variable_target_node_t *)splat->value;
            {
              int recv = cursp();
              gen_move(s, recv, hash_reg, 0);
              push(); /* protect receiver */
              if (num_keys > 0) {
                int keys_base = cursp();
                for (size_t i = 0; i < pat_hash->elements.size; i++) {
                  mrc_node *elem = pat_hash->elements.nodes[i];
                  if (nint(elem) == PM_ASSOC_NODE) {
                    pm_assoc_node_t *assoc = (pm_assoc_node_t *)elem;
                    codegen(s, (mrc_node *)assoc->key, VAL);
                  }
                }
                pop_n(num_keys);
                genop_2(s, OP_ARRAY, keys_base, num_keys);
                push(); /* protect keys arg */
                push(); pop(); /* touch block slot */
                s->sp = recv;
                genop_3(s, OP_SEND, recv, new_sym(s, MRC_SYM_1(__except)), 1);
              }
              else {
                push(); pop(); /* touch block slot */
                s->sp = recv;
                genop_3(s, OP_SEND, recv, new_sym(s, MRC_SYM_1(dup)), 0);
              }
              gen_pattern_bind(s, rest_var, recv);
            }
          }
          /* Anonymous **: do nothing */
        }
      }

      pop(); /* release hash_reg */
    }
    break;

  case PM_FIND_PATTERN_NODE:
    {
      /* Find pattern: [*pre, elem1, elem2, ..., *post]
       * Searches for elems anywhere in the array. */
      CAST3(find_pattern, pattern, pat_find);
      int elems_len = pat_find->requireds.size;
      int arr_reg = cursp();
      int idx_reg;
      uint32_t loop_start, match_fail, loop_end;

      if (pat_find->constant) {
        gen_pattern_eqq(s, (mrc_node *)pat_find->constant, target, fail_pos);
      }

      gen_pattern_deconstruct(s, target, fail_pos, cache);
      push(); /* protect arr_reg */

      /* Check if deconstruct returned nil */
      gen_pattern_fail_jmp(s, OP_JMPNIL, arr_reg, fail_pos, 0);

      /* Check minimum length: arr.size >= elems_len */
      gen_move(s, cursp(), arr_reg, 0);
      push_n(2); pop_n(2);  /* space for receiver and a block, then for the GE operand */
      genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_1(size)), 0);
      gen_int(s, cursp() + 1, elems_len);
      genop_1(s, OP_GE, cursp());
      binop_reserve(s, cursp());
      tmp = genjmp2(s, OP_JMPNOT, cursp(), *fail_pos, 1);
      *fail_pos = tmp;

      /* Initialize index to 0 */
      idx_reg = cursp();
      gen_int(s, idx_reg, 0);
      push();

      /* Loop: try matching at each position */
      loop_start = new_label(s);
      match_fail = JMPLINK_START;

      /* Check if idx <= arr.size - elems_len */
      gen_move(s, cursp(), arr_reg, 0);
      push_n(2); pop_n(2);  /* space for receiver and a block, then for the SUB and GE operands */
      genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_1(size)), 0);
      gen_int(s, cursp() + 1, elems_len);
      genop_1(s, OP_SUB, cursp());
      binop_reserve(s, cursp());
      gen_move(s, cursp() + 1, idx_reg, 0);
      genop_1(s, OP_GE, cursp());
      binop_reserve(s, cursp());
      tmp = genjmp2(s, OP_JMPNOT, cursp(), *fail_pos, 1);
      *fail_pos = tmp;

      /* Try to match each middle element at idx+offset */
      for (size_t i = 0; i < pat_find->requireds.size; i++) {
        /* Get arr[idx + offset] */
        gen_move(s, cursp(), arr_reg, 0);
        push();
        if (i == 0) {
          gen_move(s, cursp(), idx_reg, 0);
        }
        else {
          gen_move(s, cursp(), idx_reg, 0);
          gen_int(s, cursp() + 1, (int)i);
          genop_1(s, OP_ADD, cursp());
          binop_reserve(s, cursp());
        }
        push_n(2); pop_n(2);  /* space for the index and the ADD operand */
        genop_1(s, OP_GETIDX, cursp() - 1);
        binop_reserve(s, cursp() - 1);
        int elem_reg = cursp() - 1;
        codegen_pattern(s, pat_find->requireds.nodes[i], elem_reg, &match_fail, -1, 0);
        pop();
      }

      /* All elements matched - bind pre and post if named */
      if (pat_find->left && nint((mrc_node *)pat_find->left) == PM_SPLAT_NODE) {
        pm_splat_node_t *pre_splat = (pm_splat_node_t *)pat_find->left;
        if (pre_splat->expression &&
            nint(pre_splat->expression) == PM_LOCAL_VARIABLE_TARGET_NODE) {
          pm_local_variable_target_node_t *pre_var =
              (pm_local_variable_target_node_t *)pre_splat->expression;
          {
            /* pre = arr[0...idx] */
            gen_move(s, cursp(), arr_reg, 0);
            push();
            gen_int(s, cursp(), 0);
            push();
            gen_move(s, cursp(), idx_reg, 0);
            push(); pop();  /* space for the range end, which is also the block slot */
            genop_1(s, OP_RANGE_EXC, cursp() - 1);
            pop(); pop();
            genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aref)), 1);
            gen_pattern_bind(s, pre_var, cursp());
          }
        }
      }

      if (pat_find->right && nint((mrc_node *)pat_find->right) == PM_SPLAT_NODE) {
        pm_splat_node_t *post_splat = (pm_splat_node_t *)pat_find->right;
        if (post_splat->expression &&
            nint(post_splat->expression) == PM_LOCAL_VARIABLE_TARGET_NODE) {
          pm_local_variable_target_node_t *post_var =
              (pm_local_variable_target_node_t *)post_splat->expression;
          {
            /* post = arr[(idx+elems_len)..-1] */
            gen_move(s, cursp(), arr_reg, 0);
            push();
            gen_move(s, cursp(), idx_reg, 0);
            gen_int(s, cursp() + 1, elems_len);
            genop_1(s, OP_ADD, cursp());
            binop_reserve(s, cursp());
            push();
            gen_int(s, cursp(), -1);
            push(); pop();  /* space for the range end, which is also the block slot */
            genop_1(s, OP_RANGE_INC, cursp() - 1);
            pop(); pop();
            genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aref)), 1);
            gen_pattern_bind(s, post_var, cursp());
          }
        }
      }

      /* Match succeeded - jump to end */
      tmp = genjmp(s, OP_JMP, JMPLINK_START);
      loop_end = tmp;

      /* Match failed at this position - try next index */
      if (match_fail != JMPLINK_START) {
        dispatch_linked(s, match_fail);
      }

      /* idx++ */
      genop_2(s, OP_ADDI, idx_reg, 1);

      /* Jump back to loop start */
      genjmp(s, OP_JMP, loop_start);

      /* Dispatch loop_end jump */
      dispatch(s, loop_end);

      /* Clean up stack */
      pop(); /* idx_reg */
      pop(); /* arr_reg */
    }
    break;

  default:
    /* Unimplemented pattern type - for now, always fail */
    tmp = genjmp(s, OP_JMP, *fail_pos);
    *fail_pos = tmp;
    break;
  }
}

static void
for_body(mrc_codegen_scope *s, mrc_node *tree)
{
  mrc_codegen_scope *prev = s;
  int idx;
  struct loopinfo *lp;
  mrc_node *n2;

  CAST(for);

  /* generate receiver */
  codegen(s, (mrc_node *)cast->collection, VAL);
  /* generate loop-block */
  s = scope_new(s->c, s, NULL);
  s->for_depth = prev->for_depth + 1;

  push();                       /* push for a block parameter */

  /* generate loop variable */
  n2 = cast->index;
  genop_W(s, OP_ENTER, 0x40000);
  if (nint(n2) == PM_MULTI_TARGET_NODE) {
    gen_massignment(s, n2, 1, VAL);
  }
  else {
    gen_assignment(s, n2, NULL, 1, NOVAL);
  }
  /* construct loop */
  lp = loop_push(s, LOOP_FOR);
  lp->pc1 = new_label(s);
  genop_0(s, OP_NOP); /* for redo */

  /* loop body */
  codegen(s, (mrc_node *)cast->statements, VAL);
  pop();
  gen_return(s, OP_RETURN, cursp());
  loop_pop(s, NOVAL);
  scope_finish(s);
  s = prev;
  genop_2(s, OP_BLOCK, cursp(), s->irep->rlen-1);
  push();pop(); /* space for a block */
  pop();
  idx = new_sym(s, MRC_SYM_1(each));
  genop_3(s, OP_SENDB, cursp(), idx, 0);
}

static void
mrc_constant_id_list_init_capacity(mrc_codegen_scope *s, pm_constant_id_list_t *list, size_t capacity)
{
  list->ids = (pm_constant_id_t *)codegen_palloc(s, capacity * sizeof(pm_constant_id_t));
  if (list->ids == NULL) codegen_error(s, "memory allocation error");
  list->size = 0;
  list->capacity = capacity;
}

static mrc_bool
mrc_constant_id_list_append(mrc_codegen_scope *s, pm_constant_id_list_t *list, pm_constant_id_t id)
{
  if (list->size >= list->capacity) {
    size_t oldlen = sizeof(pm_constant_id_t) * list->capacity;
    list->capacity = list->capacity == 0 ? 8 : list->capacity * 2;
    size_t newlen = sizeof(pm_constant_id_t) * list->capacity;
    list->ids = (pm_constant_id_t *)codegen_realloc(s, list->ids, oldlen, newlen);
    if (list->ids == NULL) return FALSE;
  }
  list->ids[list->size++] = id;
  return TRUE;
}

static mrc_bool
mrc_constant_id_list_includes(const pm_constant_id_list_t *list, pm_constant_id_t id)
{
  for (size_t i = 0; i < list->size; i++) {
    if (list->ids[i] == id) return TRUE;
  }
  return FALSE;
}

static int
lambda_body(mrc_codegen_scope *s, mrc_node *tree, mrc_node *body, pm_constant_id_list_t *locals, int blk)
{
  mrc_codegen_scope *parent = s;
  pm_parameters_node_t *parameters = NULL;
  int na = 0;
  if (tree) {
    switch nint(tree) {
      case PM_DEF_NODE:
        parameters = ((pm_def_node_t *)tree)->parameters;
        break;
      case PM_BLOCK_PARAMETERS_NODE:
        parameters = ((pm_block_parameters_node_t *)tree)->parameters;
        break;
      case PM_NUMBERED_PARAMETERS_NODE:
        parameters = NULL;
        na = ((pm_numbered_parameters_node_t *)tree)->maximum;
        break;
      case PM_IT_PARAMETERS_NODE:
        parameters = NULL;
        na = 1;
        break;
      default:
        codegen_error(s, "should not happen");
    }
  }
  else {
    parameters = NULL;
  }


  size_t i, ma, mma, oa, ra, pa, ppa, ka, kd, ba, forwarding;
  mrc_bool noblock = FALSE, nokey = FALSE;
  forwarding = 0;
  int block_reg = 0;
  pm_constant_id_list_t *lv = (pm_constant_id_list_t *)codegen_palloc(s, sizeof(pm_constant_id_list_t));
  /* Use a non-NULL zero-length pointer: pm_constant_pool_insert feeds it to
     memcmp/memcpy, whose nonnull attribute makes a NULL argument undefined
     behavior that clang miscompiles (the constant pool then misbehaves and
     codegen reports a spurious "Can't find local variables"). */
  pm_constant_id_t null_mark = pm_constant_pool_insert_constant(&s->c->p->metadata_arena, &s->c->p->constant_pool, (const uint8_t *)"", 0);

  // Create lv regs from Prism's locals
  if (parameters == NULL) {
    mrc_constant_id_list_init_capacity(s, lv, locals->size + 1);
    if (!tree || nint(tree) != PM_NUMBERED_PARAMETERS_NODE) {
      /* empty block or `it`: insert null_mark as a placeholder for slot 1 */
      mrc_constant_id_list_append(s, lv, null_mark);
      for (i = 0; i < locals->size; i++) {
        mrc_constant_id_list_append(s, lv, locals->ids[i]);
      }
    }
    else {
      /* Numbered parameters must own the first na slots so the arguments are
         stored into them, but Prism lists block locals in order of first
         appearance -- `{ tmp = _1 }` yields [tmp, _1]. Lay out _1.._na first
         (interning returns the ids the parser already created) and the
         remaining locals after them. */
      static const char *const num_names[9] = {"_1","_2","_3","_4","_5","_6","_7","_8","_9"};
      for (int k = 0; k < na; k++) {
        pm_constant_id_t nid = pm_constant_pool_insert_constant(&s->c->p->metadata_arena, &s->c->p->constant_pool,
                                 (const uint8_t*)num_names[k], 2);
        mrc_constant_id_list_append(s, lv, nid);
      }
      for (i = 0; i < locals->size; i++) {
        int k;
        for (k = 0; k < na; k++) {
          if (lv->ids[k] == locals->ids[i]) break;
        }
        if (k == na) {
          mrc_constant_id_list_append(s, lv, locals->ids[i]);
        }
      }
    }
    ma = mma = oa = ra = pa = ppa = ka = kd = ba = 0;
  }
  else {
    int nregs;
    /* mandatory arguments */
    ma = parameters->requireds.size;
    mma = 0;
    for (i = 0; i < ma; i++) {
      if (nint(parameters->requireds.nodes[i]) == PM_MULTI_TARGET_NODE) {
        CAST3(multi_target, parameters->requireds.nodes[i], m);
        mma += m->lefts.size;
      }
    }
    oa = parameters->optionals.size;
    ra = parameters->rest ? 1 : 0;
    pa = parameters->posts.size;
    ppa = 0;
    for (i = 0; i < pa; i++) {
      if (nint(parameters->posts.nodes[i]) == PM_MULTI_TARGET_NODE) {
        CAST3(multi_target, parameters->posts.nodes[i], m);
        ppa += m->lefts.size;
      }
    }
    ka = parameters->keywords.size;
    kd = parameters->keyword_rest ? 1 : 0;
    /* &nil takes no register: OP_ENTER rejects a block (the noblock flag) */
    noblock = parameters->block && nint(parameters->block) == PM_NO_BLOCK_PARAMETER_NODE;
    ba = (parameters->block && !noblock) ? 1 : 0;
    nregs = ma + mma + oa + ra + pa + ppa + ka + kd + ba;
    mrc_constant_id_list_init_capacity(s, lv, nregs);
    // mandatory
    for (i = 0; i < ma; i++) {
      if (nint(parameters->requireds.nodes[i]) == PM_MULTI_TARGET_NODE) {
        mrc_constant_id_list_append(s, lv, null_mark);
      } else {
        mrc_constant_id_list_append(s, lv, ((pm_required_parameter_node_t *)parameters->requireds.nodes[i])->name);
      }
    }
    // optional
    for (i = 0; i < oa; i++) {
      mrc_constant_id_list_append(s, lv, ((pm_optional_parameter_node_t *)parameters->optionals.nodes[i])->name);
    }
    // rest
    if (ra) {
      if (nint(parameters->rest) == PM_REST_PARAMETER_NODE &&
          ((pm_rest_parameter_node_t *)parameters->rest)->name) {
        mrc_constant_id_list_append(s, lv, ((pm_rest_parameter_node_t *)parameters->rest)->name);
      } else {
        /* anonymous rest (*) or implicit rest from a trailing comma (|a,|) */
        pm_constant_id_t astr = MRC_OPSYM_2(mul);
        mrc_constant_id_list_append(s, lv, astr);
      }
    }
    // post
    for (i = 0; i < pa; i++) {
      if (nint(parameters->posts.nodes[i]) == PM_MULTI_TARGET_NODE) {
        mrc_constant_id_list_append(s, lv, null_mark);
      } else {
        mrc_constant_id_list_append(s, lv, ((pm_required_parameter_node_t *)parameters->posts.nodes[i])->name);
      }
    }
    // keywords and block
    if (ka || kd || ba) {
      // keyword rest
      mrc_bool write_dastr = false;
      if (ka || kd) {
        write_dastr = true;
      }
      if (kd) {
        switch (nint(parameters->keyword_rest)) {
          case PM_KEYWORD_REST_PARAMETER_NODE: {
            if (((pm_keyword_rest_parameter_node_t *)parameters->keyword_rest)->name) {
              mrc_constant_id_list_append(s, lv, ((pm_keyword_rest_parameter_node_t *)parameters->keyword_rest)->name);
              write_dastr = false;
            } else {
              pm_constant_id_t dastr = MRC_OPSYM_2(pow);
              mrc_constant_id_list_append(s, lv, dastr);
              write_dastr = false;
            }
            break;
          }
          case PM_NO_KEYWORDS_PARAMETER_NODE: {
            /* **nil: the dictionary, named for Proc#parameters, must stay
               empty (OP_KEYEND below) */
            pm_constant_id_t nokey_sym = pm_constant_pool_insert_constant(&s->c->p->metadata_arena, &s->c->p->constant_pool,
                                           (const uint8_t*)"**nil", 5);
            mrc_constant_id_list_append(s, lv, nokey_sym);
            write_dastr = false;
            nokey = TRUE;
            break;
          }
          case PM_FORWARDING_PARAMETER_NODE: {
            forwarding = 1;
            write_dastr = false;
            pm_constant_id_t astr = MRC_OPSYM_2(mul);
            mrc_constant_id_list_append(s, lv, astr);
            pm_constant_id_t dastr = MRC_OPSYM_2(pow);
            mrc_constant_id_list_append(s, lv, dastr);
            mrc_constant_id_list_append(s, lv, null_mark);
            pm_constant_id_t and_sym = MRC_OPSYM_2(and);
            mrc_constant_id_list_append(s, lv, and_sym);
            block_reg = lv->size;
            break;
          }
          default:
            codegen_error(s, "Unknown node");
        }
      }
      if (write_dastr) {
        pm_constant_id_t dastr = MRC_OPSYM_2(pow);
        mrc_constant_id_list_append(s, lv, dastr);
      }
    }
    if (forwarding == 0) {
      mrc_constant_id_list_append(s, lv, null_mark);
    }
    // block
    if (ba) {
      if (((pm_block_parameter_node_t *)parameters->block)->name) {
        mrc_constant_id_list_append(s, lv, ((pm_block_parameter_node_t *)parameters->block)->name);
      }
      else {
        pm_constant_id_t and_sym = MRC_OPSYM_2(and);
        mrc_constant_id_list_append(s, lv, and_sym);
      }
      block_reg = lv->size;
    }
    // keywords
    for (i = 0; i < ka; i++) {
      if (nint(parameters->keywords.nodes[i]) == PM_REQUIRED_KEYWORD_PARAMETER_NODE) {
        mrc_constant_id_list_append(s, lv, ((pm_required_keyword_parameter_node_t *)parameters->keywords.nodes[i])->name);
      }
      else {
        mrc_constant_id_list_append(s, lv, ((pm_optional_keyword_parameter_node_t *)parameters->keywords.nodes[i])->name);
      }
    }
    for (i = 0; i < ma; i++) {
      if (nint(parameters->requireds.nodes[i]) == PM_MULTI_TARGET_NODE) {
        CAST3(multi_target, parameters->requireds.nodes[i], m);
        for (size_t j = 0; j < m->lefts.size; j++) {
          /* a nested pattern or a splat has no name of its own; the names
             inside it come in with Prism's locals below */
          if (nint(m->lefts.nodes[j]) != PM_REQUIRED_PARAMETER_NODE) continue;
          mrc_constant_id_list_append(s, lv, ((pm_required_parameter_node_t *)m->lefts.nodes[j])->name);
        }
      }
    }
    for (i = 0; i < pa; i++) {
      if (nint(parameters->posts.nodes[i]) == PM_MULTI_TARGET_NODE) {
        CAST3(multi_target, parameters->posts.nodes[i], m);
        for (size_t j = 0; j < m->lefts.size; j++) {
          /* a nested pattern or a splat has no name of its own; the names
             inside it come in with Prism's locals below */
          if (nint(m->lefts.nodes[j]) != PM_REQUIRED_PARAMETER_NODE) continue;
          mrc_constant_id_list_append(s, lv, ((pm_required_parameter_node_t *)m->lefts.nodes[j])->name);
        }
      }
    }
  }
  if (locals) {
    for (i = 0; i < locals->size; i++) {
      if (!mrc_constant_id_list_includes(lv, locals->ids[i])) {
        mrc_constant_id_list_append(s, lv, locals->ids[i]);
      }
    }
    // Prism's locals are in the node arena; drop the reference to them
    locals->ids = NULL;
    locals->size = locals->capacity = 0;
  }

  s = scope_new(s->c, s, lv);

  s->mscope = !blk;
  if (blk) {
    /* `for_depth` compensates for the loop body scope that `for` needs but
       Prism does not have, so a Prism depth of 0 there means the enclosing
       scope rather than the loop body.  A block is a scope Prism knows about,
       so depth 0 means its own locals again and the compensation must not
       carry into it: `gen_lvar()` reads depth only as local-or-upvar, and an
       inherited depth turned every own local into an upvar that the enclosing
       scopes do not hold ("Can't find local variables", #7012). */
    s->for_depth = 0;
    struct loopinfo *lp = loop_push(s, LOOP_BLOCK);
    lp->pc0 = new_label(s);
  }
  if (parameters == NULL) { /* empty parameter OR numbered parameters */
    genop_W(s, OP_ENTER, MRC_ARGS_REQ(na));
    s->ainfo = (na & 0x3f) << 7;
    s->aspec = MRC_ARGS_REQ(na);
  }
  else {
    mrc_aspec a;
    uint32_t pos;
    mrc_node **margs, **pargs;

    /* mandatory arguments */
    margs = parameters->requireds.nodes;
    /* mandatory arguments after rest argument */
    pargs = parameters->posts.nodes;

    if (ma > 0x1f || oa > 0x1f || pa > 0x1f || ka > 0x1f) {
      codegen_error(s, "too many formal arguments");
    }
    /* (24bits = 1:5:5:1:5:5:1:1) */
    ra = ra|forwarding;
    ba = ba|forwarding;
    a = (noblock ? MRC_ARGS_NOBLOCK() : 0)
      | MRC_ARGS_REQ(ma)
      | MRC_ARGS_OPT(oa)
      | (ra? MRC_ARGS_REST() : 0)
      | MRC_ARGS_POST(pa)
      | MRC_ARGS_KEY(ka, kd)
      | (ba? MRC_ARGS_BLOCK() : 0);
    genop_W(s, OP_ENTER, a);
    /* (12bits = 5:1:5:1) */
    s->ainfo = (((ma+oa) & 0x3f) << 7)
      | ((ra & 0x1) << 6)
      | ((pa & 0x1f) << 1)
      | ((ka | kd) ? 1 : 0);
    s->aspec = a;
    /* generate jump table for optional arguments initializer */
    pos = new_label(s);
    for (i=0; i<oa; i++) {
      new_label(s);
      genjmp_0(s, OP_JMP);
    }
    if (oa > 0) {
      genjmp_0(s, OP_JMP);
    }
    for (i = 0; i < oa; i++) {
      CAST3(optional_parameter, parameters->optionals.nodes[i], opt);
      int idx;
      mrc_sym id = opt->name;

      dispatch(s, pos+i*3+1);
      codegen(s, opt->value, VAL);
      pop();
      idx = lv_idx(s, id);
      if (idx > 0) {
        gen_move(s, idx, cursp(), 0);
      }
      else {
        mrc_assert(0 && "should not happen: keyword parameter must be local variable");
      }
    }
    if (oa > 0) {
      dispatch(s, pos+i*3+1);
    }

    /* keyword arguments */
    if (ka) {
      for (i = 0; i < ka; i++) {
        int jmpif_key_p, jmp_def_set = -1;
        CAST3(required_keyword_parameter, parameters->keywords.nodes[i], kwd);
        mrc_sym kwd_sym = kwd->name;

        if (nint((mrc_node *)kwd) == PM_OPTIONAL_KEYWORD_PARAMETER_NODE) {
          int idx;
          genop_2(s, OP_KEY_P, lv_idx(s, kwd_sym), new_sym(s, kwd_sym));
          jmpif_key_p = genjmp2_0(s, OP_JMPIF, lv_idx(s, kwd_sym), NOVAL);
          codegen(s, ((pm_optional_keyword_parameter_node_t *)kwd)->value, VAL);
          pop();
          idx = lv_idx(s, kwd_sym);
          if (idx > 0) {
            gen_move(s, idx, cursp(), 0);
          }
          else {
            mrc_assert(0 && "should not happen: keyword parameter must be local variable");
          }
          jmp_def_set = genjmp_0(s, OP_JMP);
          dispatch(s, jmpif_key_p);
        }
        genop_2(s, OP_KARG, lv_idx(s, kwd_sym), new_sym(s, kwd_sym));
        if (jmp_def_set != -1) {
          dispatch(s, jmp_def_set);
        }
      }
      if (!kd) {
        genop_0(s, OP_KEYEND);
      }
    }
    if (nokey) {
      genop_0(s, OP_KEYEND);
    }

    /* block argument */
    if (block_reg) {
      gen_move(s, block_reg, block_reg-1, 0);
    }

    /* argument destructuring */
    if (margs) {
      pos = 1;
      for (i = 0; i < ma; i++) {
        if (nint(margs[i]) == PM_MULTI_TARGET_NODE) {
          gen_massignment(s, margs[i], pos, NOVAL);
          // Enabling the following three lines would generate VM code equivalent to mruby-compiler,
          // but it would not work in mruby/c.
          // It appears to work correctly even when commented out, so it is left commented out
          uint16_t n = ((pm_multi_target_node_t *)margs[i])->lefts.size;
          gen_move(s, cursp(), pos, 0);
          genop_3(s, OP_APOST, cursp(), n, 0);
        }
        pos++;
      }
    }
    if (pargs) {
      pos = ma+oa+ra+1;
      for (i = 0; i < pa; i++) {
        if (nint(pargs[i]) == PM_MULTI_TARGET_NODE) {
          gen_massignment(s, pargs[i], pos, NOVAL);
          // Enabling the following three lines would generate VM code equivalent to mruby-compiler,
          // but it would not work in mruby/c.
          // It appears to work correctly even when commented out, so it is left commented out
          uint16_t n = ((pm_multi_target_node_t *)pargs[i])->lefts.size;
          gen_move(s, cursp(), pos, 0);
          genop_3(s, OP_APOST, cursp(), n, 0);
        }
        pos++;
      }
    }
  }

  if (blk) {
    /* `redo` restarts the body, not OP_ENTER: entering twice would take the
       already rearranged registers for the arguments again */
    s->loop->pc1 = new_label(s);
  }
  codegen(s, body, VAL);
  pop();
  if (s->pc > 0) {
    gen_return(s, OP_RETURN, cursp());
  }
  if (blk) {
    loop_pop(s, NOVAL);
  }
  scope_finish(s);
  return parent->irep->rlen - 1;
}

static void
gen_lvar(mrc_codegen_scope *s, mrc_sym name, int depth)
{
  if (depth == 0) {
    gen_move(s, cursp(), lv_idx(s, name), 1);
  }
  else {
    gen_getupvar(s, cursp(), name);
  }
  push();
}

/* Read what `||=` may find missing, a constant or a class variable: false
   when the read raises. OP_GETMCNST has its operand at cursp() already. */
static void
gen_get_or_false(mrc_codegen_scope *s, int op_get, int idx)
{
  struct loopinfo *lp = loop_push(s, LOOP_BEGIN);
  int catch_entry, begin, end, noexc;

  lp->pc0 = new_label(s);
  catch_entry = catch_handler_new(s);
  begin = s->pc;
  genop_2(s, op_get, cursp(), idx);
  end = s->pc;
  noexc = genjmp_0(s, OP_JMP);
  lp->type = LOOP_RESCUE;
  catch_handler_set(s, catch_entry, MRC_CATCH_RESCUE, begin, end, s->pc);
  genop_1(s, OP_EXCEPT, cursp());
  genop_1(s, OP_LOADFALSE, cursp());
  dispatch(s, noexc);
  loop_pop(s, NOVAL);
  push();
}

static void
gen_binary_operator(mrc_codegen_scope *s, mrc_node *tree, mrc_sym binary_operator)
{
  s->lineno = node_lineno(s->c, tree);
  if (binary_operator == MRC_OPSYM_2(add)) {
    gen_addsub(s, OP_ADD, cursp());
  }
  else if (binary_operator == MRC_OPSYM_2(sub)) {
    gen_addsub(s, OP_SUB, cursp());
  }
  else if (binary_operator == MRC_OPSYM_2(mul)) {
    genop_1(s, OP_MUL, cursp());
  }
  else if (binary_operator == MRC_OPSYM_2(div)) {
    genop_1(s, OP_DIV, cursp());
  }
  else {
    int idx = new_sym(s, binary_operator);
    genop_3(s, OP_SEND, cursp(), idx, 1);
  }
}

/* `$&`, `` $` ``, `$'`, `$+` and `$1` onward are not globals of their own but
   readings of `$~`, the way CRuby's `getspecial` derives each from the
   backref when it is read, so they compile to a read of `$~` and, where it is
   not nil, a send on it: `__group` with `n` for `$&` (0) and `$n`,
   `__pre_match` for `` $` ``, `__post_match` for `$'` and `__last_group`
   for `$+`. All five are private readings of the match rather than the
   methods that read the same things in Ruby (`[]`, `pre_match` and
   `post_match`), so that redefining those moves `$~[n]`, `$~.pre_match`
   and `$~.post_match` and leaves these names alone, the way CRuby's
   `rb_reg_nth_match` and the like are past reach. Where `$~` is nil,
   which it is without mruby-regexp, the name reads as nil, as an unset
   global does. A negative `n` is no argument. */
static void
gen_match_ref(mrc_codegen_scope *s, mrc_sym meth, mrc_int n)
{
  uint32_t skip;

  genop_2(s, OP_GETGV, cursp(), new_sym(s, MRC_SYM_2(last_match)));
  skip = genjmp2_0(s, OP_JMPNIL, cursp(), VAL);
  push();                       /* $~ is the receiver */
  if (n >= 0) {
    gen_int(s, cursp(), n);
    push();
  }
  push(); pop();                /* space for a block */
  pop_n(n >= 0 ? 2 : 1);
  if (n >= 0) {
    genop_3(s, OP_SEND, cursp(), new_sym(s, meth), 1);
  }
  else {
    genop_2(s, OP_SEND0, cursp(), new_sym(s, meth));
  }
  dispatch(s, skip);
  push();
}

/* The flag letters of a regexp literal, as the second argument of
 * Regexp.compile: "i", "x", "m" in that order, then the encoding flag
 * (one of "n", "e", "s", "u") when the literal has one, or an empty
 * string. The encoding flag is a letter in the same string because
 * Regexp.compile takes no further argument for it (CRuby dropped its
 * third argument in 3.3): a Regexp that reads patterns one way under
 * "n" takes it from here, and one that has no encodings passes it over.
 * The once flag (o) is left out, and so are the forced-encoding flags
 * Prism sets from the pattern's own bytes. p2 holds at least 5 bytes. */
static void
regex_set_flags(pm_node_flags_t flags, char *p2)
{
  int p2_len = 0;
  if (flags&PM_REGULAR_EXPRESSION_FLAGS_IGNORE_CASE) p2[p2_len++] = 'i';
  if (flags&PM_REGULAR_EXPRESSION_FLAGS_EXTENDED)    p2[p2_len++] = 'x';
  if (flags&PM_REGULAR_EXPRESSION_FLAGS_MULTI_LINE)  p2[p2_len++] = 'm';
  if (flags&PM_REGULAR_EXPRESSION_FLAGS_ASCII_8BIT)       p2[p2_len++] = 'n';
  else if (flags&PM_REGULAR_EXPRESSION_FLAGS_EUC_JP)      p2[p2_len++] = 'e';
  else if (flags&PM_REGULAR_EXPRESSION_FLAGS_WINDOWS_31J) p2[p2_len++] = 's';
  else if (flags&PM_REGULAR_EXPRESSION_FLAGS_UTF_8)       p2[p2_len++] = 'u';
  p2[p2_len] = '\0';
}

static void
gen_begin(mrc_codegen_scope *s, mrc_node *tree, int val)
{
  CAST(begin);
  if (val && !cast->statements) {
    genop_1(s, OP_LOADNIL, cursp());
    push();
  }
  if (cast->statements) {
    size_t last_index = cast->statements->body.size;
    for (uint32_t i = 0; i < last_index; i++) {
      codegen(s, (mrc_node *)cast->statements->body.nodes[i], (i+1 < last_index) ? NOVAL : val);
    }
  }
}

static void
gen_rescue(mrc_codegen_scope *s, mrc_node *tree, uint32_t *pos1, int *exc, uint32_t *extend, int val, int errsave, int landing)
{
  CAST3(rescue, tree, rescue);
  if (nint((mrc_node *)rescue) != PM_RESCUE_NODE) {
    codegen_error(s, "should not happen");
  }
  size_t i;
  uint32_t pos2, tmp;

  dispatch(s, *pos1);
  pos2 = JMPLINK_START;

  /* handle classes */
  if (rescue->exceptions.size == 0) {
    genop_2(s, OP_GETCONST, cursp(), new_sym(s, MRC_SYM_1(StandardError)));
    push();
    pop();
    genop_2(s, OP_RESCUE, *exc, cursp());
    tmp = genjmp2(s, OP_JMPIF, cursp(), pos2, val);
    pos2 = tmp;
  }
  else {
    for (i = 0; i < rescue->exceptions.size; i++) {
      if (nint((mrc_node *)rescue->exceptions.nodes[i]) == PM_SPLAT_NODE) {
        codegen(s, (mrc_node *)rescue->exceptions.nodes[i], VAL);
        gen_move(s, cursp(), *exc, 0);
        push_n(2); pop_n(2); /* space for one arg and a block */
        pop();
        genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_1(__case_eqq)), 1);
      }
      else {
        codegen(s, (mrc_node *)rescue->exceptions.nodes[i], VAL);
        pop();
        genop_2(s, OP_RESCUE, *exc, cursp());
      }
      tmp = genjmp2(s, OP_JMPIF, cursp(), pos2, val);
      pos2 = tmp;
    }
  }
  *pos1 = genjmp_0(s, OP_JMP);
  dispatch_linked(s, pos2);

  pop();
  /* This clause is the one that runs, so `$!` names its exception from here.
     Set after the class match rather than at OP_EXCEPT, so that a clause that
     does not match leaves the name alone. */
  genop_2(s, OP_SETGV, *exc, new_sym(s, MRC_SYM_2(errinfo)));
  /* exc_var: `=> e` */
  if (rescue->reference) {
    push();   /* keep the exception: the receiver of `=> a.b` goes above it */
    gen_assignment(s, rescue->reference, NULL, *exc, NOVAL);
    pop();
  }
  /* handle body */
  codegen(s, (mrc_node *)rescue->statements, val);
  if (val) pop();
  /* Leaving the clause normally puts back what `$!` held before the begin,
     so that the name does not outlive the clause that set it. */
  genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
  /* The saved slot is read by the ensure below as well, so the value cannot
     land on it; it lands on the register the begin would have used without a
     saved slot, which is where a body that raised nothing leaves its own. */
  if (val) gen_move(s, landing, cursp(), 0);
  tmp = genjmp(s, OP_JMP, *extend);
  *extend = tmp;
  push();
  /* rest of rescue(s) */
  if (rescue->subsequent) {
    gen_rescue(s, (mrc_node *)rescue->subsequent, pos1, exc, extend, val, errsave, landing);
  }
}

static void
gen_ensure(mrc_codegen_scope *s, mrc_node *tree, uint32_t catch_entry, uint32_t begin)
{
  CAST3(ensure, tree, ensure);
  int ensure_end, ensure_target;
  int idx, errsave, body_catch;
  uint32_t skip, restored, body_begin, body_end;
  push();
  ensure_end = ensure_target = s->pc;
  push();
  idx = cursp();
  genop_1(s, OP_EXCEPT, idx);
  push();
  /* An exception unwinding through the ensure is what `$!` names while it
     runs, and what `$!` held before is put back on the way out.  A normal
     entry and a `break` or `return` passing through leave the name alone:
     the register then holds `nil` or a break, neither an exception. */
  errsave = cursp();
  genop_2(s, OP_GETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
  push();
  /* `::Exception` rather than the lexical name, which a library that keeps
     an `Exception` of its own would shadow. */
  genop_1(s, OP_OCLASS, cursp());
  genop_2(s, OP_GETMCNST, cursp(), new_sym(s, MRC_SYM_1(Exception)));
  push();
  pop();
  genop_2(s, OP_RESCUE, idx, cursp());
  skip = genjmp2_0(s, OP_JMPNOT, cursp(), NOVAL);
  genop_2(s, OP_SETGV, idx, new_sym(s, MRC_SYM_2(errinfo)));
  dispatch(s, skip);
  body_catch = catch_handler_new(s);
  body_begin = s->pc;
  codegen(s, (mrc_node *)ensure->statements, NOVAL);
  genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
  restored = genjmp_0(s, OP_JMP);
  /* A body left by `return`, `break` or a raise of its own passes the
     restore above by, so the restore is also an ensure over the body. */
  body_end = s->pc;
  genop_1(s, OP_EXCEPT, cursp());
  push();                       /* counted in nregs: nothing else used it */
  pop();
  genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
  genop_1(s, OP_RAISEIF, cursp());
  catch_handler_set(s, body_catch, MRC_CATCH_ENSURE, body_begin, body_end, body_end);
  dispatch(s, restored);
  pop();
  pop();
  genop_1(s, OP_RAISEIF, idx);
  pop();
  catch_handler_set(s, catch_entry, MRC_CATCH_ENSURE, begin, ensure_end, ensure_target);
}

/* Load the integer described by a pm_integer_t into the current stack slot,
   handling the small (uint32), 64-bit, and bignum-literal cases. Shared by
   PM_INTEGER_NODE and the rational literal codegen. */
static void
gen_pm_integer(mrc_codegen_scope *s, const pm_integer_t *iv)
{
  mrc_uint value;
  mrc_bool fits = FALSE;

  if (iv->length == 0) {
    /* iv->value is a uint32_t, which is wider than mrc_int under MRC_INT32,
       so the magnitude still has to be range-checked below. */
    value = iv->value;
    fits = TRUE;
  }
#ifdef MRC_INT64
  else if (iv->length == 2) {
    value = ((mrc_uint)iv->values[0])|((mrc_uint)iv->values[1] << 32);
    fits = TRUE;
  }
#endif
  if (fits) {
    if (!iv->negative && MRC_INT_MAX < value) fits = FALSE;
    if (iv->negative) {
      if (value > (mrc_uint)MRC_INT_MIN) fits = FALSE;
      else value *= -1;
    }
  }
  if (fits) {
    gen_int(s, cursp(), (mrc_int)value);
    return;
  }
  {
    pm_buffer_t buf = {0};
    pm_integer_string(&buf, iv);
    /* pm_integer_string writes exactly buf.length bytes and reserves no room
       for a terminator; append the NUL through the buffer API so it grows the
       allocation instead of writing one byte past it. */
    pm_buffer_append_byte(&buf, '\0');
    const char *digits = buf.value;
    if (iv->negative) {
      digits++;   /* skip the leading '-'; new_litbint takes the sign separately */
    }
    int off = new_litbint(s, digits, 10, iv->negative);
    genop_2(s, OP_LOADL, cursp(), off);
    pm_buffer_cleanup(&buf);
  }
}

/* The answer `defined?` gives for one operand, as far as the operand's node
   type decides it: a literal string, or a runtime helper to ask, or neither,
   which is the nil answer. */
struct defined_answer {
  const char *type;                         /* literal answer, NULL for none */
  int helper;                               /* helper symbol, 0 for none */
  pm_constant_id_t arg;                     /* symbol operand, 0 for none */
  pm_constant_id_t path[DEFINED_PATH_MAX];  /* a constant path, root first */
  int path_len;                             /* names in `path`, 0 for none */
  mrc_bool path_toplevel;                   /* the path is rooted at Object */
  mrc_node *recv;                           /* recv.meth, NULL for none */
  const char *unless_nil;                   /* answer where the operand reads
                                               other than nil, NULL for none */
};

/* Whether a body holds no statement at all: `()` and `begin; end` are the
   nil they evaluate to, not an expression. */
static mrc_bool
defined_body_empty_p(mrc_node *body)
{
  if (body == NULL) return TRUE;
  return nint(body) == PM_STATEMENTS_NODE &&
         ((pm_statements_node_t *)body)->body.size == 0;
}

/* Whether a `begin` carries no rescue, else or ensure clause, and so is
   only its body. */
static mrc_bool
defined_bare_begin_p(mrc_node *value)
{
  pm_begin_node_t *b = (pm_begin_node_t *)value;
  return b->rescue_clause == NULL && b->else_clause == NULL &&
         b->ensure_clause == NULL;
}

/* Parentheses around a single expression are transparent here, so
   `defined?((x))` answers what `defined?(x)` does, and so is a bare `begin`
   around one; either holding no statement or several stays, and answers for
   itself.  The value a pair leaves implicit, as in `{x:}`, is the `x` it
   stands for. */
static mrc_node *
defined_operand(mrc_node *value)
{
  for (;;) {
    mrc_node *body;

    if (nint(value) == PM_IMPLICIT_NODE) {
      value = (mrc_node *)((pm_implicit_node_t *)value)->value;
      continue;
    }
    else if (nint(value) == PM_PARENTHESES_NODE) {
      body = (mrc_node *)((pm_parentheses_node_t *)value)->body;
    }
    else if (nint(value) == PM_BEGIN_NODE && defined_bare_begin_p(value)) {
      body = (mrc_node *)((pm_begin_node_t *)value)->statements;
    }
    else {
      break;
    }
    if (body == NULL || nint(body) != PM_STATEMENTS_NODE) break;
    pm_node_list_t *stmts = &((pm_statements_node_t *)body)->body;
    if (stmts->size != 1) break;
    value = (mrc_node *)stmts->nodes[0];
  }
  return value;
}

static void
defined_answer_for(mrc_node *value, struct defined_answer *a)
{
  memset(a, 0, sizeof(*a));
  switch (nint(value)) {
  case PM_INTEGER_NODE: case PM_FLOAT_NODE:
  case PM_RATIONAL_NODE: case PM_IMAGINARY_NODE:
  case PM_STRING_NODE: case PM_INTERPOLATED_STRING_NODE:
  case PM_X_STRING_NODE: case PM_INTERPOLATED_X_STRING_NODE:
  case PM_SYMBOL_NODE: case PM_INTERPOLATED_SYMBOL_NODE:
  case PM_REGULAR_EXPRESSION_NODE: case PM_INTERPOLATED_REGULAR_EXPRESSION_NODE:
  case PM_ARRAY_NODE: case PM_HASH_NODE: case PM_KEYWORD_HASH_NODE:
  case PM_RANGE_NODE: case PM_LAMBDA_NODE: case PM_DEFINED_NODE:
  case PM_SOURCE_FILE_NODE: case PM_SOURCE_LINE_NODE: case PM_SOURCE_ENCODING_NODE:
  /* control flow, jumps and definitions: CRuby answers "expression" for
     every one of these without looking inside them */
  case PM_AND_NODE: case PM_OR_NODE:
  case PM_IF_NODE: case PM_UNLESS_NODE:
  case PM_CASE_NODE: case PM_CASE_MATCH_NODE:
  case PM_WHILE_NODE: case PM_UNTIL_NODE: case PM_FOR_NODE:
  case PM_RETURN_NODE: case PM_BREAK_NODE: case PM_NEXT_NODE:
  case PM_REDO_NODE: case PM_RETRY_NODE:
  case PM_DEF_NODE: case PM_CLASS_NODE: case PM_MODULE_NODE:
  case PM_SINGLETON_CLASS_NODE:
  case PM_MATCH_PREDICATE_NODE: case PM_MATCH_REQUIRED_NODE:
  case PM_RESCUE_MODIFIER_NODE: case PM_MATCH_WRITE_NODE:
  case PM_ALIAS_METHOD_NODE: case PM_UNDEF_NODE: case PM_POST_EXECUTION_NODE:
    a->type = "expression";
    break;
  /* the literals CRuby names rather than calling expressions */
  case PM_NIL_NODE:
    a->type = "nil";
    break;
  case PM_TRUE_NODE:
    a->type = "true";
    break;
  case PM_FALSE_NODE:
    a->type = "false";
    break;
  case PM_PARENTHESES_NODE:
    /* `()` is the nil it evaluates to; parentheses holding several
       statements are an expression of their own */
    a->type = defined_body_empty_p((mrc_node *)((pm_parentheses_node_t *)value)->body)
              ? "nil" : "expression";
    break;
  case PM_BEGIN_NODE:
    /* likewise for a bare `begin`; one with a rescue, else or ensure
       clause is an expression whatever it holds */
    a->type = (defined_bare_begin_p(value) &&
               defined_body_empty_p((mrc_node *)((pm_begin_node_t *)value)->statements))
              ? "nil" : "expression";
    break;
  case PM_SELF_NODE:
    a->type = "self";
    break;
  case PM_LOCAL_VARIABLE_READ_NODE: case PM_IT_LOCAL_VARIABLE_READ_NODE:
    a->type = "local-variable";
    break;
  case PM_LOCAL_VARIABLE_WRITE_NODE: case PM_INSTANCE_VARIABLE_WRITE_NODE:
  case PM_GLOBAL_VARIABLE_WRITE_NODE: case PM_CLASS_VARIABLE_WRITE_NODE:
  case PM_CONSTANT_WRITE_NODE: case PM_CONSTANT_PATH_WRITE_NODE:
  case PM_MULTI_WRITE_NODE:
  case PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE:
  case PM_LOCAL_VARIABLE_OR_WRITE_NODE: case PM_LOCAL_VARIABLE_AND_WRITE_NODE:
  case PM_INSTANCE_VARIABLE_OPERATOR_WRITE_NODE:
  case PM_INSTANCE_VARIABLE_OR_WRITE_NODE: case PM_INSTANCE_VARIABLE_AND_WRITE_NODE:
  case PM_GLOBAL_VARIABLE_OPERATOR_WRITE_NODE:
  case PM_GLOBAL_VARIABLE_OR_WRITE_NODE: case PM_GLOBAL_VARIABLE_AND_WRITE_NODE:
  case PM_CLASS_VARIABLE_OPERATOR_WRITE_NODE:
  case PM_CLASS_VARIABLE_OR_WRITE_NODE: case PM_CLASS_VARIABLE_AND_WRITE_NODE:
  case PM_CONSTANT_OPERATOR_WRITE_NODE:
  case PM_CONSTANT_OR_WRITE_NODE: case PM_CONSTANT_AND_WRITE_NODE:
  case PM_CONSTANT_PATH_OPERATOR_WRITE_NODE:
  case PM_CONSTANT_PATH_OR_WRITE_NODE: case PM_CONSTANT_PATH_AND_WRITE_NODE:
  case PM_INDEX_OPERATOR_WRITE_NODE:
  case PM_INDEX_OR_WRITE_NODE: case PM_INDEX_AND_WRITE_NODE:
  case PM_CALL_OPERATOR_WRITE_NODE:
  case PM_CALL_OR_WRITE_NODE: case PM_CALL_AND_WRITE_NODE:
  case PM_SHAREABLE_CONSTANT_NODE:
    a->type = "assignment";
    break;
  case PM_INSTANCE_VARIABLE_READ_NODE:
    a->helper = MRC_SYM_2(defined_ivar_q);
    a->arg = ((pm_instance_variable_read_node_t *)value)->name;
    break;
  case PM_CONSTANT_READ_NODE:
    a->helper = MRC_SYM_2(defined_const_q);
    a->arg = ((pm_constant_read_node_t *)value)->name;
    break;
  case PM_CONSTANT_PATH_NODE:
    /* Walk the path to its root, collecting the names leaf first.  The
       root is either a plain constant, so the first name resolves in the
       lexical scope, or nothing at all, so `::A` starts at Object, or any
       other expression, which is evaluated the way a receiver is and has
       the names looked up from its value. */
    {
      mrc_node *seg = value;
      pm_constant_id_t names[DEFINED_PATH_MAX];
      int n = 0;
      mrc_bool rooted = FALSE;

      while (nint(seg) == PM_CONSTANT_PATH_NODE && n < DEFINED_PATH_MAX) {
        names[n++] = ((pm_constant_path_node_t *)seg)->name;
        seg = (mrc_node *)((pm_constant_path_node_t *)seg)->parent;
        if (seg == NULL) {      /* ::A, rooted at Object */
          a->path_toplevel = TRUE;
          rooted = TRUE;
          break;
        }
      }
      if (!rooted && seg != NULL && nint(seg) == PM_CONSTANT_READ_NODE &&
          n < DEFINED_PATH_MAX) {
        names[n++] = ((pm_constant_read_node_t *)seg)->name;
        rooted = TRUE;
      }
      else if (!rooted && seg != NULL && nint(seg) != PM_CONSTANT_PATH_NODE &&
               nint(seg) != PM_CONSTANT_READ_NODE) {
        a->recv = seg;
        rooted = TRUE;
      }
      if (rooted) {
        a->helper = MRC_SYM_2(defined_const_path_q);
        a->path_len = n;
        for (int i = 0; i < n; i++) a->path[i] = names[n - 1 - i];
      }
    }
    break;
  case PM_GLOBAL_VARIABLE_READ_NODE:
    a->helper = MRC_SYM_2(defined_gvar_q);
    a->arg = ((pm_global_variable_read_node_t *)value)->name;
    break;
  /* `$&`, `` $` ``, `$'`, `$+` and `$1` onward are readings of `$~`, not
     globals of their own, and are defined where they read other than nil,
     the way CRuby decides them by what `getspecial` yields */
  case PM_BACK_REFERENCE_READ_NODE: case PM_NUMBERED_REFERENCE_READ_NODE:
    a->unless_nil = "global-variable";
    break;
  case PM_CLASS_VARIABLE_READ_NODE:
    a->helper = MRC_SYM_2(defined_cvar_q);
    a->arg = ((pm_class_variable_read_node_t *)value)->name;
    break;
  case PM_YIELD_NODE:
    a->helper = MRC_SYM_2(defined_yield_q);
    break;
  case PM_SUPER_NODE: case PM_FORWARDING_SUPER_NODE:
    a->helper = MRC_SYM_2(defined_super_q);
    break;
  case PM_CALL_NODE:
  {
    pm_call_node_t *call = (pm_call_node_t *)value;
    /* CRuby answers "expression" for a call carrying a literal block,
       without asking whether the method is there; a block passed as
       `&arg` keeps the call an ordinary one */
    if (call->block != NULL && nint(call->block) == PM_BLOCK_NODE) {
      a->type = "expression";
    }
    /* a bare method call on self, which has no operand to evaluate */
    else if (call->receiver == NULL) {
      a->helper = MRC_SYM_2(defined_method_q);
      a->arg = call->name;
    }
    /* a call through a receiver: the receiver has to be defined, and then
       evaluated, before the method can be looked for on it */
    else {
      a->helper = MRC_SYM_2(defined_method_on_q);
      a->arg = call->name;
      a->recv = (mrc_node *)call->receiver;
    }
    break;
  }
  default:
    break;
  }
}

static void codegen_defined(mrc_codegen_scope *s, mrc_node *value, int val);

/* Leave the names of a constant path, root first, as an array at cursp(). */
static void
gen_defined_path(mrc_codegen_scope *s, struct defined_answer *a)
{
  for (int i = 0; i < a->path_len; i++) {
    genop_2(s, OP_LOADSYM, cursp(), new_sym(s, a->path[i]));
    push();
  }
  pop_n(a->path_len);
  genop_2(s, OP_ARRAY, cursp(), a->path_len);
  push();
}

/* Leave an answer at cursp() as a frozen string, which is what CRuby
   answers with.  A literal is a fresh string each time, so it is frozen by
   the same send `freeze` compiles to; an answer a helper gives comes back
   frozen already. */
static void
gen_defined_literal(mrc_codegen_scope *s, const char *answer)
{
  genop_2(s, OP_STRING, cursp(), new_lit_cstr(s, answer));
  push();                       /* the string is the receiver */
  push(); pop();                /* space for a block */
  pop();
  genop_2(s, OP_SEND0, cursp(), new_sym(s, MRC_SYM_1(freeze)));
  push();
}

/* Emit the answer an operand's node type alone decides: a literal string, or
   the helper call that resolves it at run time. */
static void
gen_defined_answer(mrc_codegen_scope *s, struct defined_answer *a)
{
  if (a->type) {
    gen_defined_literal(s, a->type);
    return;
  }
  genop_1(s, OP_LOADSELF, cursp());   /* receiver slot for the SSEND */
  if (a->path_len > 0) {       /* A::B::C: where to start, then the names */
    push();
    if (a->path_toplevel) genop_1(s, OP_OCLASS, cursp());
    else genop_1(s, OP_LOADNIL, cursp());
    push();
    gen_defined_path(s, a);
    push();                 /* reserve the block slot (nregs) */
    pop_n(4);
    genop_3(s, OP_SSEND, cursp(), new_sym(s, a->helper), 2);
  }
  else if (a->arg == 0) {      /* yield/super: no symbol operand */
    push(); push();         /* reserve arg + block slots (nregs) */
    pop_n(2);
    genop_2(s, OP_SSEND0, cursp(), new_sym(s, a->helper));
  }
  else {
    push();
    genop_2(s, OP_LOADSYM, cursp(), new_sym(s, a->arg));
    push(); push();         /* reserve value + block slots (nregs) */
    pop_n(3);
    genop_3(s, OP_SSEND, cursp(), new_sym(s, a->helper), 1);
  }
  push();
}

static void gen_defined_parts(mrc_codegen_scope *s, mrc_node *value, uint32_t *nil_jmps);
static void gen_defined_part(mrc_codegen_scope *s, mrc_node *part, uint32_t *nil_jmps);

/* Ask `__defined_method_on?` about the receiver evaluated at cursp()-1, or
   `__defined_const_path?` about the path rooted there.  With `keep` the
   receiver stays where it is and the answer lands above it, for a link of a
   chain whose value the next link is called on; without it the answer lands
   in the receiver's slot. */
static void
gen_defined_ask_method_on(mrc_codegen_scope *s, struct defined_answer *a, int keep)
{
  int recv = cursp() - 1;

  if (keep) {
    genop_1(s, OP_LOADSELF, cursp());   /* receiver slot for the SSEND */
    push();
    gen_move(s, cursp(), recv, 1);
  }
  else {
    gen_move(s, cursp(), recv, 1);
    genop_1(s, OP_LOADSELF, recv);      /* receiver slot for the SSEND */
  }
  push();
  if (a->path_len > 0) {
    gen_defined_path(s, a);
  }
  else {
    genop_2(s, OP_LOADSYM, cursp(), new_sym(s, a->arg));
    push();
  }
  push();                               /* reserve the block slot (nregs) */
  pop_n(4);
  genop_3(s, OP_SSEND, cursp(), new_sym(s, a->helper), 2);
  push();
}

/* Leave a receiver's value at cursp()-1, or jump to the nil answer.  A
   receiver that is itself a call through a receiver, or a constant path
   from an evaluated root, is a chain, checked link by link from the inside
   out, and each link is evaluated once: the value its method or constant
   was looked for on is the one it is then read from, the way CRuby keeps
   the result of its `defined` instruction.  A link's arguments are weighed
   before its receiver, as an operand's are. */
static void
gen_defined_recv(mrc_codegen_scope *s, mrc_node *value, uint32_t *nil_jmps)
{
  struct defined_answer a;
  int rlev = s->rlev;

  value = defined_operand(value);
  defined_answer_for(value, &a);
  if (a.recv == NULL) {
    gen_defined_part(s, value, nil_jmps);
    codegen(s, value, VAL);
    return;
  }
  s->rlev++;
  if (s->rlev > MRC_CODEGEN_LEVEL_MAX) {
    codegen_error(s, "too complex expression");
  }
  gen_defined_parts(s, value, nil_jmps);
  gen_defined_recv(s, a.recv, nil_jmps);
  gen_defined_ask_method_on(s, &a, 1);
  pop();
  *nil_jmps = genjmp2(s, OP_JMPNOT, cursp(), *nil_jmps, NOVAL);
  if (a.path_len > 0) {
    for (int i = 0; i < a.path_len; i++) {
      genop_2(s, OP_GETMCNST, cursp() - 1, new_sym(s, a.path[i]));
    }
  }
  else {
    gen_call(s, value, VAL,
             (((pm_call_node_t *)value)->base.flags & PM_CALL_NODE_FLAGS_SAFE_NAVIGATION) ? 1 : 0,
             1);
  }
  s->rlev = rlev;
}

/* `defined?(recv.meth)`, and `defined?(expr::NAME)` the same way.  The
   receiver must itself be defined, and must then be evaluated before the
   method can be looked for on it.  That evaluation is the one place
   `defined?` runs code the operand names, and CRuby answers nil rather than
   letting what it raises out, so it sits under a catch handler whose landing
   discards the exception.  Both ways of not answering join the caller's nil
   exit. */
static void
gen_defined_method_on(mrc_codegen_scope *s, struct defined_answer *a,
                      uint32_t *nil_jmps)
{
  int sp = cursp();
  int catch_entry = catch_handler_new(s);
  uint32_t begin = s->pc, end, ok;

  gen_defined_recv(s, a->recv, nil_jmps);
  gen_defined_ask_method_on(s, a, 0);
  end = s->pc;
  ok = genjmp_0(s, OP_JMP);
  catch_handler_set(s, catch_entry, MRC_CATCH_RESCUE, begin, end, s->pc);
  genop_1(s, OP_EXCEPT, sp);            /* discarded: what it raises is nil */
  *nil_jmps = genjmp(s, OP_JMP, *nil_jmps);
  dispatch(s, ok);
}

/* The parts of an operand whose own answers `defined?` weighs: a call's
   arguments, and the elements of an array or a hash literal.  The ends of a
   range are not among them, and neither are the arguments of a call that
   already answers "expression" for carrying a block. */
static pm_node_list_t *
defined_parts_of(mrc_node *value)
{
  pm_node_list_t *list = NULL;

  switch (nint(value)) {
  case PM_ARRAY_NODE:
    list = &((pm_array_node_t *)value)->elements;
    break;
  case PM_HASH_NODE:
    list = &((pm_hash_node_t *)value)->elements;
    break;
  case PM_KEYWORD_HASH_NODE:
    list = &((pm_keyword_hash_node_t *)value)->elements;
    break;
  case PM_CALL_NODE:
  {
    pm_call_node_t *call = (pm_call_node_t *)value;
    if (call->block != NULL && nint(call->block) == PM_BLOCK_NODE) break;
    if (call->arguments) list = &call->arguments->arguments;
    break;
  }
  default:
    break;
  }
  return (list != NULL && list->size > 0) ? list : NULL;
}

/* Weigh the parts of an operand, jumping to the nil answer where one of them
   is not defined.  CRuby weighs them before the receiver, so an argument that
   is missing answers nil with the receiver left unevaluated. */
static void
gen_defined_parts(mrc_codegen_scope *s, mrc_node *value, uint32_t *nil_jmps)
{
  pm_node_list_t *list = defined_parts_of(value);
  int rlev = s->rlev;

  if (list == NULL) return;
  s->rlev++;
  if (s->rlev > MRC_CODEGEN_LEVEL_MAX) {
    codegen_error(s, "too complex expression");
  }
  for (size_t i = 0; i < list->size; i++) {
    gen_defined_part(s, (mrc_node *)list->nodes[i], nil_jmps);
  }
  s->rlev = rlev;
}

/* One part of an operand.  A splat or a pair is weighed by what it holds,
   and an anonymous `*` or `**` holds nothing; a block argument and forwarded
   arguments are what CRuby does not look into.  A part whose own node type
   settles a non-nil answer emits no check, since the branch could not be
   taken, and its parts, if it has any, are weighed in its place. */
static void
gen_defined_part(mrc_codegen_scope *s, mrc_node *part, uint32_t *nil_jmps)
{
  struct defined_answer a;

  switch (nint(part)) {
  case PM_BLOCK_ARGUMENT_NODE: case PM_FORWARDING_ARGUMENTS_NODE:
    return;
  case PM_SPLAT_NODE:
    part = (mrc_node *)((pm_splat_node_t *)part)->expression;
    break;
  case PM_ASSOC_SPLAT_NODE:
    part = (mrc_node *)((pm_assoc_splat_node_t *)part)->value;
    break;
  case PM_ASSOC_NODE:
    gen_defined_part(s, (mrc_node *)((pm_assoc_node_t *)part)->key, nil_jmps);
    part = (mrc_node *)((pm_assoc_node_t *)part)->value;
    break;
  default:
    break;
  }
  if (part == NULL) return;
  part = defined_operand(part);
  defined_answer_for(part, &a);
  if (a.type != NULL) {
    gen_defined_parts(s, part, nil_jmps);
    return;
  }
  codegen_defined(s, part, VAL);
  pop();
  *nil_jmps = genjmp2(s, OP_JMPNOT, cursp(), *nil_jmps, NOVAL);
}

/* `defined?` must not evaluate its operand, with the one exception a receiver
   makes above.  Cases decidable from the operand's node type alone yield a
   literal string; ivar/const/method/yield existence is resolved at run time
   by a private helper (the helper reads the caller's frame for const lexical
   scope and for the block). */
static void
codegen_defined(mrc_codegen_scope *s, mrc_node *value, int val)
{
  struct defined_answer a;
  uint32_t nil_jmps = JMPLINK_START;
  int rlev = s->rlev;

  value = defined_operand(value);
  defined_answer_for(value, &a);
  if (!val) return;
  s->rlev++;
  if (s->rlev > MRC_CODEGEN_LEVEL_MAX) {
    codegen_error(s, "too complex expression");
  }
  if (a.type || a.helper) {
    gen_defined_parts(s, value, &nil_jmps);
    if (a.recv) gen_defined_method_on(s, &a, &nil_jmps);
    else gen_defined_answer(s, &a);
  }
  else if (a.unless_nil) {
    codegen(s, value, VAL);
    pop();
    nil_jmps = genjmp2(s, OP_JMPNIL, cursp(), nil_jmps, NOVAL);
    gen_defined_literal(s, a.unless_nil);
  }
  else {
    genop_1(s, OP_LOADNIL, cursp());
    push();
  }
  if (nil_jmps != JMPLINK_START) {
    uint32_t done = genjmp_0(s, OP_JMP);
    dispatch_linked(s, nil_jmps);
    pop();
    genop_1(s, OP_LOADNIL, cursp());
    push();
    dispatch(s, done);
  }
  s->rlev = rlev;
}

static void
codegen(mrc_codegen_scope *s, mrc_node *tree, int val)
{
  int rlev = s->rlev;

  if (!tree) {
    if (val) {
      genop_1(s, OP_LOADNIL, cursp());
      push();
    }
    return;
  }

  s->rlev++;
  if (s->rlev > MRC_CODEGEN_LEVEL_MAX) {
    codegen_error(s, "too complex expression");
  }
  uint32_t token_pos = tree->location.start;

  if (s->filename_index+1 < s->c->filename_table_length) {
    if (s->c->filename_table[s->filename_index+1].start <= token_pos) {
      /* The scope generate_code() starts in emits nothing and has no irep to
         attribute a range to. It still has to move to the file the node is
         in, which is the file it hands to the top-level scope below it. */
      if (s->irep) {
        mrc_debug_info_append_file(s->c, s->irep->debug_info,
                                  s->filename, s->lines, s->debug_start_pos, s->pc);
      }
      s->debug_start_pos = s->pc;
      s->filename_index++;
      s->filename = (const char *)s->c->filename_table[s->filename_index].filename;
    }
  }

  int nt = nint(tree);

  s->lineno = node_lineno(s->c, tree);
  s->loc = s->c->p->start + tree->location.start;

  switch (nt) {
    case PM_PROGRAM_NODE: {
      scope_body(s, tree, val);
      break;
    }
    case PM_STATEMENTS_NODE:
    {
      CAST(statements);
      size_t last_index = cast->body.size;
      if (last_index == 0) {
        genop_1(s, OP_LOADNIL, cursp());
        push();
        break;
      }
      for (uint32_t i = 0; i < last_index; i++) {
        codegen(s, (mrc_node *)cast->body.nodes[i], (i+1 < last_index) ? NOVAL : val);
      }
      break;
    }
    case PM_INSTANCE_VARIABLE_READ_NODE:
    {
      CAST(instance_variable_read);
      int sym = new_sym(s, cast->name);

      genop_2(s, OP_GETIV, cursp(), sym);
      if (val) push();
      break;
    }
    case PM_LOCAL_VARIABLE_READ_NODE:
    {
      if (val) {
        CAST(local_variable_read);
        gen_lvar(s, cast->name, cast->depth + s->for_depth);
      }
      break;
    }
    case PM_IT_LOCAL_VARIABLE_READ_NODE:
    {
      if (val) {
        gen_move(s, cursp(), 1, 1); /* `it` is always at slot 1 */
        push();
      }
      break;
    }
    case PM_GLOBAL_VARIABLE_READ_NODE:
    {
      CAST(global_variable_read);
      int sym = new_sym(s, cast->name);
      genop_2(s, OP_GETGV, cursp(), sym);
      if (val) push();
      break;
    }
    case PM_CLASS_VARIABLE_READ_NODE:
    {
      CAST(class_variable_read);
      int sym = new_sym(s, cast->name);
      genop_2(s, OP_GETCV, cursp(), sym);
      if (val) push();
      break;
    }
    case PM_CONSTANT_READ_NODE:
    {
      CAST(constant_read);
      int sym = new_sym(s, cast->name);
      genop_2(s, OP_GETCONST, cursp(), sym);
      if (val) push();
      break;
    }
#define case_WRITE_NODE(NODE_TYPE, CAST_TYPE) \
  case NODE_TYPE##_WRITE_NODE: \
    { \
      CAST_TYPE##_write_node_t *cast = (CAST_TYPE##_write_node_t *)tree; \
      gen_assignment(s, tree, (mrc_node *)cast->value, 0, val); \
      break; \
    } \
  case NODE_TYPE##_TARGET_NODE: \
    { \
      gen_assignment(s, tree, NULL, 0, val); \
      break; \
    }
    case_WRITE_NODE(PM_INSTANCE_VARIABLE, pm_instance_variable)
    case_WRITE_NODE(PM_LOCAL_VARIABLE, pm_local_variable)
    case_WRITE_NODE(PM_CONSTANT, pm_constant)
    case_WRITE_NODE(PM_GLOBAL_VARIABLE, pm_global_variable)
    case_WRITE_NODE(PM_CLASS_VARIABLE, pm_global_variable)
    case_WRITE_NODE(PM_CONSTANT_PATH, pm_constant_path)
    case PM_MULTI_WRITE_NODE:
    {
      CAST(multi_write);
      size_t len = 0, n = 0, post = 0;
      CAST3(array, cast->value, t);
      int rhs = cursp();

      if (!val && nint((mrc_node *)t) == PM_ARRAY_NODE && !(t->base.flags & PM_ARRAY_NODE_FLAGS_CONTAINS_SPLAT) ) {
        /* fixed rhs */
        len = t->elements.size;
        for (size_t i = 0; i < len; i++) {
          codegen(s, t->elements.nodes[i], VAL);
        }
        if (0 < cast->lefts.size) {
          n = 0;
          for (size_t i = 0; i < cast->lefts.size; i++) {
            if (i < len) {
              gen_assignment(s, cast->lefts.nodes[i], NULL, rhs+n, NOVAL);
              n++;
            }
            else {
              int sp = cursp();
              genop_1(s, OP_LOADNIL, sp);
              push();
              gen_assignment(s, cast->lefts.nodes[i], NULL, sp, NOVAL);
              pop();
            }
          }
        }
        post = cast->rights.size;
        if (cast->rest) {
          /* `a, = ...` and `a, * = ...` have no target for the rest */
          pm_node_t *rest_expr = nint(cast->rest) == PM_IMPLICIT_REST_NODE
            ? NULL : ((pm_splat_node_t *)cast->rest)->expression;
          int rn;
          if (len < post + n) {
            rn = 0;
          }
          else {
            rn = len - post - n;
          }
          if (rest_expr) {
            if (cursp() == rhs+n) {
              genop_2(s, OP_ARRAY, cursp(), rn);
            }
            else {
              genop_3(s, OP_ARRAY2, cursp(), rhs+n, rn);
            }
            int sp = cursp();
            /* the array is above the values but not reserved; a target that is
               a call or an index assigns through a send whose receiver is built
               at cursp() and would overwrite it */
            push();
            gen_assignment(s, rest_expr, NULL, sp, NOVAL);
            pop();
          }
          n += rn;
        }
        if (0 < post) {
          for (size_t i = 0; i < post; i++) {
            if (n < len) {
              gen_assignment(s, cast->rights.nodes[i], NULL, rhs+n, NOVAL);
              n++;
            }
            else {
              int sp = cursp();
              genop_1(s, OP_LOADNIL, sp);
              push();
              gen_assignment(s, cast->rights.nodes[i], NULL, sp, NOVAL);
              pop();
              n++;
            }
          }
        }
        pop_n(len);
      }
      else {
        /* variable rhs */
        codegen(s, cast->value, VAL);
        gen_massignment(s, tree, rhs, val);
        if (!val) {
          pop();
        }
      }
      break;
    }
    case PM_CONSTANT_PATH_OPERATOR_WRITE_NODE:
    case PM_CONSTANT_PATH_OR_WRITE_NODE:
    case PM_CONSTANT_PATH_AND_WRITE_NODE:
    {
      /* the three nodes have the path and the value at the same place */
      CAST(constant_path_or_write);
      int idx = new_sym(s, cast->target->name);
      int sp = cursp();
      uint32_t pos = JMPLINK_START;

      /* OP_SETMCNST takes the value and, next to it, what the path is
         looked up in, which is evaluated once */
      push();
      if (cast->target->parent) {
        codegen(s, cast->target->parent, VAL);
      }
      else {
        genop_1(s, OP_OCLASS, cursp());
        push();
      }
      gen_move(s, cursp(), sp+1, 1);
      if (nt == PM_CONSTANT_PATH_OR_WRITE_NODE) {
        gen_get_or_false(s, OP_GETMCNST, idx);
      }
      else {
        genop_2(s, OP_GETMCNST, cursp(), idx);
        push();
      }
      if (nt == PM_CONSTANT_PATH_OPERATOR_WRITE_NODE) {
        codegen(s, cast->value, VAL);
        push(); pop();
        pop(); pop();
        gen_binary_operator(s, tree, ((pm_constant_path_operator_write_node_t *)tree)->binary_operator);
      }
      else {
        pop();
        gen_move(s, sp, cursp(), 1);
        pos = genjmp2_0(s, nt == PM_CONSTANT_PATH_OR_WRITE_NODE ? OP_JMPIF : OP_JMPNOT, cursp(), VAL);
        codegen(s, cast->value, VAL);
        pop();
      }
      gen_move(s, sp, cursp(), 0);
      genop_2(s, OP_SETMCNST, sp, idx);
      dispatch(s, pos);
      pop_n(2);
      if (val) push();
      break;
    }
    case PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE:
    case PM_GLOBAL_VARIABLE_OPERATOR_WRITE_NODE:
    case PM_INSTANCE_VARIABLE_OPERATOR_WRITE_NODE:
    case PM_CLASS_VARIABLE_OPERATOR_WRITE_NODE:
    case PM_CONSTANT_OPERATOR_WRITE_NODE:
    {
      mrc_sym name = -1, binary_operator = -1;
      mrc_node *value = NULL;
      int op_set = -1, op_get = -1, depth = -1;
#define CAST_OP_WRITE(type) \
  CAST(type); \
  name = cast->name; \
  value = cast->value; \
  binary_operator = cast->binary_operator
      switch (nt) {
        case PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE:
          {
            CAST_OP_WRITE(local_variable_operator_write);
            depth = cast->depth + s->for_depth;
            break;
          }
        case PM_GLOBAL_VARIABLE_OPERATOR_WRITE_NODE:
          {
            CAST_OP_WRITE(global_variable_operator_write);
            op_set = OP_SETGV; op_get = OP_GETGV;
            break;
          }
        case PM_CLASS_VARIABLE_OPERATOR_WRITE_NODE:
          {
            CAST_OP_WRITE(class_variable_operator_write);
            op_set = OP_SETCV; op_get = OP_GETCV;
            break;
          }
        case PM_INSTANCE_VARIABLE_OPERATOR_WRITE_NODE:
          {
            CAST_OP_WRITE(instance_variable_operator_write);
            op_set = OP_SETIV; op_get = OP_GETIV;
            break;
          }
        case PM_CONSTANT_OPERATOR_WRITE_NODE:
          {
            CAST_OP_WRITE(constant_operator_write);
            op_set = OP_SETCONST; op_get = OP_GETCONST;
            break;
          }
        default: codegen_error(s, "Not implemented (#5)");
      }
      switch (nt) {
        case PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE:
          gen_lvar(s, name, depth);
          break;
        case PM_GLOBAL_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_CLASS_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_CONSTANT_OPERATOR_WRITE_NODE:
          genop_2(s, op_get, cursp(), new_sym(s, name));
          push();
          break;
        default: codegen_error(s, "Not implemented (#6)");
      }
      codegen(s, (mrc_node *)value, VAL);
      push(); pop();
      pop(); pop();

      gen_binary_operator(s, tree, binary_operator);
      switch (nt) {
        case PM_LOCAL_VARIABLE_OPERATOR_WRITE_NODE:
          gen_assignment_lvar(s, cursp(), name, depth, val);
          break;
        case PM_GLOBAL_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_CLASS_VARIABLE_OPERATOR_WRITE_NODE:
        case PM_CONSTANT_OPERATOR_WRITE_NODE:
          gen_setxv(s, op_set, cursp(), name, val);
          break;
        default: codegen_error(s, "Not implemented (#7)");
      }
      if (val) push();
      break;
    }
    case PM_CALL_OPERATOR_WRITE_NODE:
    case PM_CALL_OR_WRITE_NODE:
    case PM_CALL_AND_WRITE_NODE:
    {
#define CAST_CALL_WRITE(type) \
  CAST(type); \
  receiver = (mrc_node *)cast->receiver; \
  value = (mrc_node *)cast->value; \
  read_name = cast->read_name; \
  write_name = cast->write_name; \
  safe = (cast->base.flags & PM_CALL_NODE_FLAGS_SAFE_NAVIGATION) ? 1 : 0;
      mrc_node *receiver = NULL, *value = NULL;
      mrc_sym read_name = -1, write_name = -1, binary_operator = -1, op_jmp = -1;
      uint32_t pos = -1;
      int safe = 0, skip = 0;
      switch (nt) {
        case PM_CALL_OPERATOR_WRITE_NODE:
          {
            CAST_CALL_WRITE(call_operator_write);
            binary_operator = cast->binary_operator;
            break;
          }
        case PM_CALL_OR_WRITE_NODE:
          {
            CAST_CALL_WRITE(call_or_write);
            op_jmp = OP_JMPIF;
            break;
          }
        case PM_CALL_AND_WRITE_NODE:
          {
            CAST_CALL_WRITE(call_and_write);
            op_jmp = OP_JMPNOT;
            break;
          }
        default: codegen_error(s, "Not implemented (call_operator|or|and_write)");
      }
      int base;
      int idx, vsp = -1;
      /* a written `self` is a call on self for both the read and the
         write, so a private accessor is reachable as in CRuby; the
         receiver is still loaded for the `&.` nil check and the copy */
      int op_send = (nint(receiver) == PM_SELF_NODE) ? OP_SSEND : OP_SEND;
      if (val) {
        vsp = cursp();
        push();
      }
      codegen(s, receiver, VAL);
      if (safe) {
        /* nil&.x op= v short-circuits to nil without the read/write, and
           leaves that nil in the result slot */
        int recv = cursp()-1;
        if (0 <= vsp) genop_1(s, OP_LOADNIL, vsp);
        gen_move(s, cursp(), recv, 1);
        skip = genjmp2_0(s, OP_JMPNIL, cursp(), val);
      }
      idx = new_sym(s, read_name);
      base = cursp()-1;
      /* copy receiver and arguments */
      gen_move(s, cursp(), base, 1);
      push_n(2); pop_n(2); /* space for receiver, arguments and a block */
      genop_3(s, op_send, cursp(), idx, 0);

      if (-1 != (int32_t)binary_operator) {
        push();
        codegen(s, value, VAL);
        push(); pop();
        pop(); pop();
        gen_binary_operator(s, tree, binary_operator);
      }
      else { /* OR or AND */
        if (0 <= vsp) {
          gen_move(s, vsp, cursp(), 0);
        }
        pos = genjmp2_0(s, op_jmp, cursp(), val);
        codegen(s, value, VAL);
        pop();
      }
      if (0 <= vsp) {
        /* nopeep: a real MOVE, so peephole cannot hoist a loaded RHS out of
           the argument register (cursp()) that the write SEND reads below */
        gen_move(s, vsp, cursp(), TRUE);
      }
      pop();
      idx = new_sym(s, write_name);
      genop_3(s, op_send, cursp(), idx, 1);
      if (0 < pos) { dispatch(s, pos); }
      if (safe) { dispatch(s, skip); }
      break;
    }
    case PM_INDEX_OPERATOR_WRITE_NODE:
    case PM_INDEX_OR_WRITE_NODE:
    case PM_INDEX_AND_WRITE_NODE:
    {
#define CAST_INDEX_WRITE(type) \
  CAST(type); \
  receiver = (mrc_node *)cast->receiver; \
  value = (mrc_node *)cast->value; \
  arguments = (mrc_node *)cast->arguments;
      mrc_node *receiver, *value, *arguments;
      mrc_sym binary_operator = -1;
      mrc_sym op_jmp = -1;
      switch (nt) {
        case PM_INDEX_OPERATOR_WRITE_NODE:
          {
            CAST_INDEX_WRITE(index_operator_write);
            binary_operator = cast->binary_operator;
            break;
          }
        case PM_INDEX_OR_WRITE_NODE:
          {
            CAST_INDEX_WRITE(index_or_write);
            op_jmp = OP_JMPIF;
            break;
          }
        case PM_INDEX_AND_WRITE_NODE:
          {
            CAST_INDEX_WRITE(index_and_write);
            op_jmp = OP_JMPNOT;
            break;
          }
        default:
          {
            codegen_error(s, "Not implemented (index_operator|or|and_write)");
            return;
          }
      }
      int base, nargs = 0;
      int idx, callargs = -1, vsp = -1;
      int32_t pos = -1;
      /* a written `self` is a call on self for both the read and the
         write, so a private `[]` or `[]=` is reachable as in CRuby; the
         receiver is still loaded for the copy */
      int op_send = (nint(receiver) == PM_SELF_NODE) ? OP_SSEND : OP_SEND;
      if (val) {
        vsp = cursp();
        push();
      }
      codegen(s, (mrc_node *)receiver, VAL);
      idx = new_sym(s, MRC_OPSYM_2(aref));
      base = cursp()-1;
      nargs = gen_values(s, (mrc_node *)arguments, VAL, 13);
      if (nargs >= 0) {
        callargs = nargs;
      }
      else { /* varargs */
        push();
        nargs = 1;
        callargs = CALL_MAXARGS;
      }
      /* copy receiver and arguments */
      gen_move(s, cursp(), base, 1);
      for (int i = 0; i < nargs; i++) {
        gen_move(s, cursp()+i+1, base+i+1, 1);
      }
      push_n(nargs + 2); pop_n(nargs + 2); /* space for receiver, arguments and a block */
      genop_3(s, op_send, cursp(), idx, callargs);
      if (-1 != (int32_t)binary_operator) {
        push();
        codegen(s, value, VAL);
        push(); pop();
        pop(); pop();
        gen_binary_operator(s, tree, binary_operator);
      }
      else { /* OR or AND */
        if (0 <= vsp) {
          gen_move(s, vsp, cursp(), 0);
        }
        pos = genjmp2_0(s, op_jmp, cursp(), val);
        codegen(s, value, VAL);
        pop();
        dispatch(s, pos);
      }
      if (val && vsp >= 0) {
        gen_move(s, vsp, cursp(), 0);
      }
      if (callargs == CALL_MAXARGS) {
        pop();
        genop_2(s, OP_ARYPUSH, cursp(), 1);
      }
      else {
        pop_n(callargs);
        callargs++;
      }
      pop();
      idx = new_sym(s, MRC_OPSYM_2(aset));
      genop_3(s, op_send, cursp(), idx, callargs);
      if (0 <= pos) { dispatch(s, pos); }
      break;
    }
    case PM_LOCAL_VARIABLE_OR_WRITE_NODE:
    case PM_LOCAL_VARIABLE_AND_WRITE_NODE:
    case PM_INSTANCE_VARIABLE_OR_WRITE_NODE:
    case PM_INSTANCE_VARIABLE_AND_WRITE_NODE:
    case PM_CLASS_VARIABLE_OR_WRITE_NODE:
    case PM_CLASS_VARIABLE_AND_WRITE_NODE:
    case PM_GLOBAL_VARIABLE_OR_WRITE_NODE:
    case PM_GLOBAL_VARIABLE_AND_WRITE_NODE:
    case PM_CONSTANT_OR_WRITE_NODE:
    case PM_CONSTANT_AND_WRITE_NODE:
    {
      mrc_sym name = 0;
      mrc_node *value = NULL;
      int op_set = -1, op_get = -1, depth = -1;
      int op_jmp = OP_JMPNOT;
#define CAST_OR_WRITE(type) \
  CAST(type); \
  name = cast->name; \
  value = cast->value
      switch (nt) {
        case PM_LOCAL_VARIABLE_OR_WRITE_NODE: op_jmp = OP_JMPIF; /* fall through */
        case PM_LOCAL_VARIABLE_AND_WRITE_NODE:
          {
            CAST_OR_WRITE(local_variable_or_write);
            depth = cast->depth + s->for_depth;
            break;
          }
        case PM_INSTANCE_VARIABLE_OR_WRITE_NODE: op_jmp = OP_JMPIF; /* fall through */
        case PM_INSTANCE_VARIABLE_AND_WRITE_NODE:
          {
            CAST_OR_WRITE(instance_variable_or_write);
            op_set = OP_SETIV; op_get = OP_GETIV;
            break;
          }
        case PM_GLOBAL_VARIABLE_OR_WRITE_NODE: op_jmp = OP_JMPIF; /* fall through */
        case PM_GLOBAL_VARIABLE_AND_WRITE_NODE:
          {
            CAST_OR_WRITE(global_variable_or_write);
            op_set = OP_SETGV; op_get = OP_GETGV;
            break;
          }
        case PM_CLASS_VARIABLE_OR_WRITE_NODE: op_jmp = OP_JMPIF; /* fall through */
        case PM_CLASS_VARIABLE_AND_WRITE_NODE:
          {
            CAST_OR_WRITE(class_variable_or_write);
            op_set = OP_SETCV; op_get = OP_GETCV;
            break;
          }
        case PM_CONSTANT_OR_WRITE_NODE: op_jmp = OP_JMPIF; /* fall through */
        case PM_CONSTANT_AND_WRITE_NODE:
          {
            CAST_OR_WRITE(constant_or_write);
            op_set = OP_SETCONST; op_get = OP_GETCONST;
            break;
          }
        default: codegen_error(s, "Not implemented (or_write_node)");
      }
      switch (nt) {
        case PM_LOCAL_VARIABLE_OR_WRITE_NODE:
        case PM_LOCAL_VARIABLE_AND_WRITE_NODE:
          gen_lvar(s, name, depth);
          break;
        case PM_GLOBAL_VARIABLE_OR_WRITE_NODE:
        case PM_GLOBAL_VARIABLE_AND_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_OR_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_AND_WRITE_NODE:
        case PM_CLASS_VARIABLE_AND_WRITE_NODE:
        case PM_CONSTANT_AND_WRITE_NODE:
          genop_2(s, op_get, cursp(), new_sym(s, name));
          push();
          break;
        case PM_CLASS_VARIABLE_OR_WRITE_NODE:
        case PM_CONSTANT_OR_WRITE_NODE:
          gen_get_or_false(s, op_get, new_sym(s, name));
          break;
        default: codegen_error(s, "Not implemented (or_write_node)");
      }
      uint32_t pos;
      pop();
      pos = genjmp2_0(s, op_jmp, cursp(), val);
      codegen(s, value, VAL);
      pop();
      switch (nt) {
        case PM_LOCAL_VARIABLE_OR_WRITE_NODE:
        case PM_LOCAL_VARIABLE_AND_WRITE_NODE:
          /* gen_assignment_lvar() only moves, so the result has to be pushed
             here the way the other branches do below. Without it the
             expression yields nothing and every later register is off by
             one, which shows up as `bidx < irep->nregs` in the VM. */
          gen_assignment_lvar(s, cursp(), name, depth, val);
          if (val) push();
          break;
        case PM_GLOBAL_VARIABLE_OR_WRITE_NODE:
        case PM_GLOBAL_VARIABLE_AND_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_OR_WRITE_NODE:
        case PM_INSTANCE_VARIABLE_AND_WRITE_NODE:
        case PM_CLASS_VARIABLE_OR_WRITE_NODE:
        case PM_CLASS_VARIABLE_AND_WRITE_NODE:
        case PM_CONSTANT_OR_WRITE_NODE:
        case PM_CONSTANT_AND_WRITE_NODE:
          gen_setxv(s, op_set, cursp(), name, val);
          if (val) push();
          break;
        default: codegen_error(s, "Not implemented (or_write)");
      }
      dispatch(s, pos);
      break;
    }
    case PM_INTEGER_NODE:
    {
      if (val) {
        CAST(integer);
        gen_pm_integer(s, &cast->value);
        push();
      }
      break;
    }
    case PM_RATIONAL_NODE:
    {
      /* `Nr` literal -> Rational(numerator, denominator). Prism normalizes
         even float forms (1.5r -> 3/2), so both parts are integers. */
      if (val) {
        CAST(rational);
        int recv = cursp();
        push();                                  /* receiver (self) slot */
        gen_pm_integer(s, &cast->numerator); push();
        gen_pm_integer(s, &cast->denominator); push();
        push(); pop();                           /* reserve OP_SSEND block slot */
        pop_n(3);
        genop_3(s, OP_SSEND, recv,
                new_sym(s, nsym(s->c->p, (const uint8_t*)"Rational", 8)), 2);
        push();
      }
      break;
    }
    case PM_IMAGINARY_NODE:
    {
      /* `Ni` literal -> Complex(0, numeric). */
      if (val) {
        CAST(imaginary);
        int recv = cursp();
        push();                                  /* receiver (self) slot */
        gen_int(s, cursp(), 0); push();          /* real part */
        codegen(s, (mrc_node*)cast->numeric, VAL); /* imaginary part */
        push(); pop();                           /* reserve OP_SSEND block slot */
        pop_n(3);
        genop_3(s, OP_SSEND, recv,
                new_sym(s, nsym(s->c->p, (const uint8_t*)"Complex", 7)), 2);
        push();
      }
      break;
    }
  case PM_FLOAT_NODE:
  {
#ifndef MRC_NO_FLOAT
    if (val) {
      CAST(float);
      int off = new_lit_float(s, (mrc_float)cast->value);
      genop_2(s, OP_LOADL, cursp(), off);
      push();
    }
#else
    /* A build without Float still has to compile source that spells a
       float literal, so the literal is warned about and read as Integer 0,
       as the lrama parser did under MRB_NO_FLOAT. */
    mrc_diagnostic_list_append(s->c, s->c->p->start + tree->location.start,
                               "floating-point numbers are not supported",
                               MRC_GENERATOR_WARNING);
    if (val) {
      gen_int(s, cursp(), 0);
      push();
    }
#endif
    break;
  }
    case PM_CALL_NODE:
    {
      CAST(call);
      gen_call(s, tree, val, (cast->base.flags & PM_CALL_NODE_FLAGS_SAFE_NAVIGATION) ? 1 : 0, 0);
      break;
    }
    case PM_ARRAY_NODE:
    case PM_ARGUMENTS_NODE:
    {
      int n;
      n = gen_values(s, tree, val, 0);
      if (val) {
        if (n >= 0) {
          pop_n(n);
          genop_2(s, OP_ARRAY, cursp(), n);
        }
        push();
      }
      break;
    }
    case PM_SYMBOL_NODE:
    {
      if (val) {
        CAST(symbol);
        int sym = new_sym(s, nsym(s->c->p, cast->unescaped.source, cast->unescaped.length));

        genop_2(s, OP_LOADSYM, cursp(), sym);
        push();
      }
      break;
    }
    case PM_KEYWORD_HASH_NODE:
    case PM_HASH_NODE:
    {
      int nk = gen_hash(s, tree, val, GEN_LIT_ARY_MAX);
      if (val && nk >= 0) {
        pop_n(nk*2);
        genop_2(s, OP_HASH, cursp(), nk);
        push();
      }
      break;
    }
    case PM_IMPLICIT_NODE:
    {
      CAST(implicit);
      codegen(s, (mrc_node *)cast->value, val);
      break;
    }
    case PM_SPLAT_NODE:
    {
      CAST(splat);
      if (cast->expression) {
        codegen(s, (mrc_node *)cast->expression, val);
      } else if (val) {
        /* anonymous splat: load local variable '*' */
        pm_constant_id_t astr = MRC_OPSYM_2(mul);
        gen_anon_splat(s, astr);
      }
      break;
    }
    case PM_STRING_NODE:
    {
      if (val) {
        CAST(string);
        char *p = (char *)cast->unescaped.source;
        mrc_int len = cast->unescaped.length;
        int off = new_lit_str(s, p, len);

        genop_2(s, OP_STRING, cursp(), off);
        push();
      }
      break;
    }
    case PM_X_STRING_NODE:
    {
      CAST(x_string);
      char *p = (char *)cast->unescaped.source;
      mrc_int len = cast->unescaped.length;
      int off = new_lit_str(s, p, len);
      int sym = new_sym(s, MRC_OPSYM_2(tick));

      genop_1(s, OP_LOADSELF, cursp());
      push();
      genop_2(s, OP_STRING, cursp(), off);
      push(); push();
      pop_n(3);
      /* SSEND: backtick is a private Kernel method, call it on self */
      genop_3(s, OP_SSEND, cursp(), sym, 1);
      if (val) push();
      break;
    }
    case PM_REGULAR_EXPRESSION_NODE:
    {
      if (val) {
        CAST(regular_expression);
        char *p1 = (char *)cast->unescaped.source;
        char p2[5];
        regex_set_flags(cast->base.flags, p2);
        int sym = new_sym(s, MRC_SYM_1(Regexp));
        int off = new_lit_str(s, p1, cast->unescaped.length);
        int argc = 1;

        genop_1(s, OP_OCLASS, cursp());
        genop_2(s, OP_GETMCNST, cursp(), sym);
        push();
        genop_2(s, OP_STRING, cursp(), off);
        push();
        if (p2[0]) { /* opt */
          off = new_lit_cstr(s, p2);
          genop_2(s, OP_STRING, cursp(), off);
          push();
          argc++;
        }
        push(); /* space for a block */
        pop_n(argc+2);
        sym = new_sym(s, MRC_SYM_1(compile));
        genop_3(s, OP_SEND, cursp(), sym, argc);
        push();
      }
      break;
    }
    case PM_INTERPOLATED_REGULAR_EXPRESSION_NODE:
    {
      CAST(interpolated_regular_expression);
      if (val) {
        int sym = new_sym(s, MRC_SYM_1(Regexp));
        int argc = 1;

        genop_1(s, OP_OCLASS, cursp());
        genop_2(s, OP_GETMCNST, cursp(), sym);
        push();

        mrc_bool str_begin = FALSE;
        if (nint(cast->parts.nodes[0]) != PM_STRING_NODE) {
          genop_2(s, OP_STRING, cursp(), new_lit_cstr(s, ""));
          push();
          str_begin = TRUE;
        }
        for (size_t i = 0; i < cast->parts.size; i++) {
          codegen(s, cast->parts.nodes[i], VAL);
          pop();
          if (str_begin || 0 < i) {
            pop();
            genop_1(s, OP_STRCAT, cursp());
          }
          push();
        }

        char p2[5];
        regex_set_flags(cast->base.flags, p2);
        if (p2[0]) { /* opt */
          genop_2(s, OP_STRING, cursp(), new_lit_cstr(s, p2));
          push();
          argc++;
        }
        push(); /* space for a block */
        pop_n(argc+2);
        sym = new_sym(s, MRC_SYM_1(compile));
        genop_3(s, OP_SEND, cursp(), sym, argc);
        push();
      }
      else {
        for (size_t i = 0; i < cast->parts.size; i++) {
          if (nint(cast->parts.nodes[i]) != PM_STRING_NODE) {
            codegen(s, cast->parts.nodes[i], NOVAL);
          }
        }
      }
      break;
    }
    case PM_BACK_REFERENCE_READ_NODE:
    {
      if (val) {
        CAST(back_reference_read);
        pm_constant_t *c = pm_constant_pool_id_to_constant(&s->c->p->constant_pool, cast->name);
        /* `$&`, `` $` ``, `$'` and `$+`; the parser admits no other name here */
        switch (c->start[1]) {
        case '&':  gen_match_ref(s, MRC_SYM_1(__group), 0); break;
        case '`':  gen_match_ref(s, MRC_SYM_1(__pre_match), -1); break;
        case '\'': gen_match_ref(s, MRC_SYM_1(__post_match), -1); break;
        default:   gen_match_ref(s, MRC_SYM_1(__last_group), -1); break;
        }
      }
      break;
    }
    case PM_NUMBERED_REFERENCE_READ_NODE:
    {
      if (val) {
        CAST(numbered_reference_read);
        /* The parser hands a number too large for its field over as 0, and
           no match has a group that large either way, so the name reads as
           nil without asking; CRuby warns and answers nil. */
        if (cast->number == 0 || cast->number > INT32_MAX) {
          genop_1(s, OP_LOADNIL, cursp());
          push();
        }
        else {
          gen_match_ref(s, MRC_SYM_1(__group), (mrc_int)cast->number);
        }
      }
      break;
    }
    case PM_EMBEDDED_STATEMENTS_NODE:
    {
      CAST(embedded_statements);
      codegen(s, (mrc_node *)cast->statements, val);
      break;
    }
    case PM_EMBEDDED_VARIABLE_NODE:
    {
      /* `"#@iv"`, the brace-less form of `"#{@iv}"`. The variable read is an
         ordinary expression and OP_STRCAT converts it, so there is nothing to
         do beyond generating it. */
      CAST(embedded_variable);
      codegen(s, (mrc_node *)cast->variable, val);
      break;
    }
    case PM_INTERPOLATED_STRING_NODE:
    case PM_INTERPOLATED_SYMBOL_NODE:
    {
      size_t i;
      mrc_node **nodes;
      uint32_t size;
      if (nt == PM_INTERPOLATED_SYMBOL_NODE) {
        CAST(interpolated_symbol);
        nodes = (mrc_node **)cast->parts.nodes;
        size = cast->parts.size;
      }
      else {
        CAST(interpolated_string);
        nodes = (mrc_node **)cast->parts.nodes;
        size = cast->parts.size;
      }
      mrc_bool str_begin = FALSE;
      if (val) {
        if (nint(nodes[0]) != PM_STRING_NODE) {
          genop_2(s, OP_STRING, cursp(), new_lit_cstr(s, ""));
          push();
          str_begin = TRUE;
        }
        for (i = 0; i < size; i++) {
          codegen(s, nodes[i], VAL);
          pop();
          if (str_begin || 0 < i) {
            pop();
            genop_1(s, OP_STRCAT, cursp());
          }
          push();
        }
      }
      else {
        /* example:
         *  def my_method
         *    "Hey, #{something} happens!"
         *    return 1
         *  end
         * # The return value of the interpolated string will not be used.
         * # (This is a case when val is FALSE)
         * # So we ignore `'Hey, '` and `' happens!'`.
         * # However, we need to evaluate `something` as it may have side effects.
         */
        for (i = 0; i < size; i++) {
          if (nint(nodes[i]) != PM_STRING_NODE) {
            /* A NOVAL codegen leaves nothing on the stack, so there is nothing
               to pop: popping here took the register pointer down one for each
               part, and what the parts were then compiled over was whatever
               the frame already held below it. */
            codegen(s, nodes[i], NOVAL);
          }
        }
      }
      if (nt == PM_INTERPOLATED_SYMBOL_NODE) {
        if (val) {
          pop();
          if (!no_peephole(s)) {
            struct mrc_insn_data data = mrc_last_insn(s);
            if (data.insn == OP_STRING && data.a == cursp()) {
              rewind_pc(s);
              genop_2(s, OP_SYMBOL, data.a, data.b);
              push();
              break;
            }
          }
          genop_1(s, OP_INTERN, cursp());
          push();
        }
      }
      break;
    }
    case PM_INTERPOLATED_X_STRING_NODE:
    {
      size_t i;
      CAST(interpolated_x_string);
      int sym = new_sym(s, MRC_SYM_1(Kernel));

      genop_1(s, OP_LOADSELF, cursp());
      push();
      /*
       * Use the same pattern as PM_INTERPOLATED_STRING_NODE to avoid
       * mutating shared string references via OP_STRCAT.
       * When the first part is not a string literal (e.g. a variable),
       * prepend an empty string as a safe base for concatenation.
       */
      mrc_bool str_begin = FALSE;
      if (nint(cast->parts.nodes[0]) != PM_STRING_NODE) {
        genop_2(s, OP_STRING, cursp(), new_lit_cstr(s, ""));
        push();
        str_begin = TRUE;
      }
      for (i = 0; i < cast->parts.size; i++) {
        codegen(s, (mrc_node *)cast->parts.nodes[i], VAL);
        pop();
        if (str_begin || 0 < i) {
          pop();
          genop_1(s, OP_STRCAT, cursp());
        }
        push();
      }
      push();
      pop_n(3);
      sym = new_sym(s, MRC_OPSYM_2(tick));
      /* SSEND: backtick is a private Kernel method, call it on self */
      genop_3(s, OP_SSEND, cursp(), sym, 1);
      if (val) push();
      break;
    }
    case PM_SINGLETON_CLASS_NODE:
    {
      CAST(singleton_class);
      int idx;
      codegen(s, cast->expression, VAL);
      pop();
      genop_1(s, OP_SCLASS, cursp());
      if (cast->body == NULL) {
        genop_1(s, OP_LOADNIL, cursp());
      }
      else {
        idx = scope_body(s, tree, val);
        genop_2(s, OP_EXEC, cursp(), idx);
      }
      if (val) {
        push();
      }
      break;
    }
    case PM_DEF_NODE:
    {
      CAST(def);
      int sym = new_sym(s, cast->name);
      int idx = lambda_body(s, (mrc_node *)cast, cast->body, &cast->locals, 0);

      if (cast->receiver == NULL) {
        if (idx <= 0xff) {
          /* TDEF fusion: TCLASS + METHOD + DEF -> TDEF */
          genop_3(s, OP_TDEF, cursp(), sym, idx);
        }
        else {
          genop_1(s, OP_TCLASS, cursp());
          push();
          genop_2(s, OP_METHOD, cursp(), idx);
          push(); pop();
          pop();
          genop_2(s, OP_DEF, cursp(), sym);
        }
      }
      else {
        codegen(s, cast->receiver, VAL);
        pop();
        if (idx <= 0xff) {
          /* SDEF fusion: SCLASS + METHOD + DEF -> SDEF */
          genop_3(s, OP_SDEF, cursp(), sym, idx);
        }
        else {
          genop_1(s, OP_SCLASS, cursp());
          push();
          genop_2(s, OP_METHOD, cursp(), idx);
          push(); pop();
          pop();
          genop_2(s, OP_DEF, cursp(), sym);
        }
      }
      if (val) push();
      break;
    }
    case PM_LAMBDA_NODE:
    {
      if (val) {
        CAST(lambda);
        mrc_node *parameters = NULL;
        if ((pm_block_parameters_node_t *)cast->parameters) {
          parameters = (mrc_node *)cast->parameters;
        }
        int idx = lambda_body(s, parameters, cast->body, &cast->locals, 1);
        genop_2(s, OP_LAMBDA, cursp(), idx);
        push();
      }
      break;
    }
    case PM_BLOCK_NODE:
    {
      if (val) {
        CAST(block);
        mrc_node *parameters = NULL;
        if ((pm_block_parameters_node_t *)cast->parameters) {
          parameters = (mrc_node *)cast->parameters;
        }
        int idx = lambda_body(s, parameters, cast->body, &cast->locals, 1);
        genop_2(s, OP_BLOCK, cursp(), idx);
        push();
      }
      break;
    }
    case PM_IF_NODE:
    case PM_UNLESS_NODE:
    {
      mrc_node *predicate, *subsequent, *statements;
      if (nt == PM_IF_NODE) {
        CAST(if);
        predicate = (mrc_node *)cast->predicate;
        subsequent = (mrc_node *)cast->subsequent;
        statements = (mrc_node *)cast->statements;
      }
      else { /* unless */
        CAST(unless);
        predicate = (mrc_node *)cast->predicate;
        subsequent = (mrc_node *)cast->statements; /* opposite */
        statements = (mrc_node *)cast->else_clause; /* opposite */
      }
      uint32_t pos1, pos2;
      mrc_bool nil_p = FALSE;

      if (!predicate) {
        codegen(s, subsequent, val);
        goto exit;
      }
      if (true_always(predicate)) {
        codegen(s, statements, val);
        goto exit;
      }
      if (false_always(predicate)) {
        codegen(s, subsequent, val);
        goto exit;
      }
#ifndef MRC_CALL_NIL_P
      /* `nil?` as a condition is a jump on nil, not a call */
      if (nint(predicate) == PM_CALL_NODE) {
        pm_call_node_t *n = (pm_call_node_t *)predicate;
        mrc_sym mid = n->name;
        mrc_sym sym_nil_p = MRC_SYM_2(nil_p);
        if (mid == sym_nil_p && n->arguments == NULL &&
            !(n->base.flags & PM_CALL_NODE_FLAGS_SAFE_NAVIGATION)) {
          nil_p = TRUE;
          if (n->receiver) {
            codegen(s, (mrc_node *)n->receiver, VAL);
          }
          else {
            /* implicit receiver: bare `nil?` means `self.nil?` (#6874) */
            genop_1(s, OP_LOADSELF, cursp());
            push();
          }
        }
      }
#endif
      if (!nil_p) {
        codegen(s, predicate, VAL);
      }
      pop();
      if (val || statements) {
        if (nil_p) {
          pos2 = genjmp2_0(s, OP_JMPNIL, cursp(), val);
          pos1 = genjmp_0(s, OP_JMP);
          dispatch(s, pos2);
        }
        else {
          pos1 = genjmp2_0(s, OP_JMPNOT, cursp(), val);
        }
        codegen(s, statements, val);
        if (val) pop();
        if (subsequent || val) {
          pos2 = genjmp_0(s, OP_JMP);
          dispatch(s, pos1);
          codegen(s, subsequent, val);
          dispatch(s, pos2);
        }
        else {
          dispatch(s, pos1);
        }
      }
      else {                   /* empty then-part */
        if (subsequent) {
          if (nil_p) {
            pos1 = genjmp2_0(s, OP_JMPNIL, cursp(), val);
          }
          else {
            pos1 = genjmp2_0(s, OP_JMPIF, cursp(), val);
          }
          codegen(s, subsequent, val);
          dispatch(s, pos1);
        }
        else if (val && !nil_p) {
          genop_1(s, OP_LOADNIL, cursp());
          push();
        }
      }
      break;
    }
    case PM_ELSE_NODE:
    {
      CAST(else);
      codegen(s, (mrc_node *)cast->statements, val);
      break;
    }
    case PM_AND_NODE:
    {
      CAST(and);
      uint32_t pos;
      if (true_always(cast->left)) {
        codegen(s, cast->right, val);
        goto exit;
      }
      if (false_always(cast->left)) {
        codegen(s, cast->left, val);
        goto exit;
      }
      codegen(s, cast->left, VAL);
      pop();
      pos = genjmp2_0(s, OP_JMPNOT, cursp(), val);
      codegen(s, cast->right, val);
      dispatch(s, pos);
      break;
    }
    case PM_OR_NODE:
    {
      CAST(or);
      uint32_t pos;
      if (true_always(cast->left)) {
        codegen(s, cast->left, val);
        goto exit;
      }
      if (false_always(cast->left)) {
        codegen(s, cast->right, val);
        goto exit;
      }
      codegen(s, cast->left, VAL);
      pop();
      pos = genjmp2_0(s, OP_JMPIF, cursp(), val);
      codegen(s, cast->right, val);
      dispatch(s, pos);
      break;
    }
    case PM_PARENTHESES_NODE:
    {
      CAST(parentheses);
      codegen(s, cast->body, val);
      break;
    }
    case PM_SHAREABLE_CONSTANT_NODE:
    {
      /* a constant written under `# shareable_constant_value:`, which asks
         for a value Ractors can share; mruby has no Ractor, so the
         constant is written as it is */
      CAST(shareable_constant);
      codegen(s, cast->write, val);
      break;
    }
    case PM_WHILE_NODE:
    case PM_UNTIL_NODE:
    {
      CAST(while); /* Compatible with until? */
      if (cast->base.flags & PM_LOOP_FLAGS_BEGIN_MODIFIER) {
        /* do-while: `begin ... end while/until cond` runs the body once
           before testing the condition (mirrors codegen_loop_mod). */
        mrc_bool is_until = (nt == PM_UNTIL_NODE);
        /* a condition known to end the loop still makes one: break, next
           and redo in the body need it */
        if (is_until ? false_always(cast->predicate) : true_always(cast->predicate)) {
          /* infinite loop after first execution */
          struct loopinfo *lp = loop_push(s, LOOP_NORMAL);
          if (!val) lp->reg = -1;
          uint32_t pos0 = genjmp_0(s, OP_JMP);
          lp->pc0 = new_label(s);
          lp->pc1 = new_label(s);
          genop_0(s, OP_NOP); /* for redo */
          dispatch(s, pos0);
          codegen(s, (mrc_node *)cast->statements, NOVAL);
          genjmp(s, OP_JMP, lp->pc0);
          loop_pop(s, val);
          break;
        }
        struct loopinfo *lp = loop_push(s, LOOP_NORMAL);
        if (!val) lp->reg = -1;
        uint32_t pos0 = genjmp_0(s, OP_JMP);
        lp->pc0 = new_label(s);
        codegen(s, cast->predicate, VAL);
        pop();
        uint32_t pos = genjmp2_0(s, is_until ? OP_JMPIF : OP_JMPNOT, cursp(), NOVAL);
        lp->pc1 = new_label(s);
        genop_0(s, OP_NOP); /* for redo */
        dispatch(s, pos0);
        codegen(s, (mrc_node *)cast->statements, NOVAL);
        genjmp(s, OP_JMP, lp->pc0);
        dispatch(s, pos);
        loop_pop(s, val);
        break;
      }
      if (true_always(cast->predicate)) {
        if (nt == PM_UNTIL_NODE) {
          if (val) {
            genop_1(s, OP_LOADNIL, cursp());
            push();
          }
          goto exit;
        }
      }
      else if (false_always(cast->predicate)) {
        if (nt == PM_WHILE_NODE) {
          if (val) {
            genop_1(s, OP_LOADNIL, cursp());
            push();
          }
          goto exit;
        }
      }

      uint32_t pos = JMPLINK_START;
      struct loopinfo *lp = loop_push(s, LOOP_NORMAL);

      if (!val) lp->reg = -1;
      lp->pc0 = new_label(s);
      codegen(s, cast->predicate, VAL);
      pop();
      if (nt == PM_WHILE_NODE) {
        pos = genjmp2_0(s, OP_JMPNOT, cursp(), NOVAL);
      }
      else {
        pos = genjmp2_0(s, OP_JMPIF, cursp(), NOVAL);
      }
      lp->pc1 = new_label(s);
      genop_0(s, OP_NOP); /* for redo */
      codegen(s, (mrc_node *)cast->statements, NOVAL);
      genjmp(s, OP_JMP, lp->pc0);
      dispatch(s, pos);
      loop_pop(s, val);
      break;
    }
    case PM_FOR_NODE:
    {
      for_body(s, tree);
      if (val) push();
      break;
    }
    case PM_CASE_NODE:
    {
      CAST(case);
      int head = 0;
      uint32_t pos1, pos2, pos3, tmp;

      pos3 = JMPLINK_START;
      if (cast->predicate) {
        head = cursp();
        codegen(s, (mrc_node *)cast->predicate, VAL);
      }
      for (size_t i = 0; i < cast->conditions.size; i++) {
        pm_when_node_t *when = (pm_when_node_t *)cast->conditions.nodes[i];
        pos1 = pos2 = JMPLINK_START;
        for (size_t j = 0; j < when->conditions.size; j++) {
          mrc_node *cond = when->conditions.nodes[j];
          mrc_bool splat = FALSE;
          if (nint(cond) == PM_SPLAT_NODE) {
            splat = TRUE;
            codegen(s, (mrc_node *)((pm_splat_node_t *)cond)->expression, VAL);
          }
          else {
            codegen(s, cond, VAL);
          }
          if (head) {
            gen_move(s, cursp(), head, 0);
            push(); push(); pop(); pop(); pop();
            if (splat) {
              genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_1(__case_eqq)), 1);
            }
            else {
              genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(eqq)), 1);
            }
          }
          else {
            pop();
          }
          tmp = genjmp2(s, OP_JMPIF, cursp(), pos2, !head);
          pos2 = tmp;
        }
        pos1 = genjmp_0(s, OP_JMP);
        dispatch_linked(s, pos2);
        codegen(s, (mrc_node *)when->statements, val);
        if (val) pop();
        tmp = genjmp(s, OP_JMP, pos3);
        pos3 = tmp;
        dispatch(s, pos1);
      }
      if (cast->else_clause) {
        codegen(s, (mrc_node *)cast->else_clause, val);
        if (val) pop();
        tmp = genjmp(s, OP_JMP, pos3);
        pos3 = tmp;
      }
      if (val) {
        uint32_t pos = cursp();
        genop_1(s, OP_LOADNIL, pos);
        if (pos3 != JMPLINK_START) dispatch_linked(s, pos3);
        if (head) pop();
        if (cursp() != pos) {
          gen_move(s, cursp(), pos, 0);
        }
        push();
      }
      else {
        if (pos3 != JMPLINK_START) dispatch_linked(s, pos3);
        if (head) pop();
      }
      break;
    }
    case PM_MATCH_WRITE_NODE:
    {
      /* `/(?<name>..)/ =~ string`: each name is a local, bound to
         `$~[:name]` when the match leaves a `$~` and to nil when it does
         not, as CRuby decides it: on `$~`, not on what `=~` answers. */
      CAST(match_write);
      codegen(s, (mrc_node *)cast->call, VAL);
      int md = cursp();
      genop_2(s, OP_GETGV, md, new_sym(s, MRC_SYM_2(last_match)));
      push();
      uint32_t nomatch = genjmp2_0(s, OP_JMPNIL, md, VAL);
      for (size_t i = 0; i < cast->targets.size; i++) {
        pm_local_variable_target_node_t *var = (pm_local_variable_target_node_t *)cast->targets.nodes[i];
        genop_2(s, OP_MOVE, cursp(), md);
        push();
        genop_2(s, OP_LOADSYM, cursp(), new_sym(s, var->name));
        push();
        push(); pop();          /* space for a block */
        pop_n(2);
        genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_OPSYM_2(aref)), 1);
        gen_pattern_bind(s, var, cursp());
      }
      uint32_t done = genjmp(s, OP_JMP, JMPLINK_START);
      dispatch(s, nomatch);
      for (size_t i = 0; i < cast->targets.size; i++) {
        pm_local_variable_target_node_t *var = (pm_local_variable_target_node_t *)cast->targets.nodes[i];
        genop_1(s, OP_LOADNIL, cursp());
        gen_pattern_bind(s, var, cursp());
      }
      dispatch(s, done);
      pop();                    /* $~ */
      if (!val) pop();
      break;
    }
    case PM_MATCH_PREDICATE_NODE:
    {
      /* one-line `expr in pattern` -> true / false */
      CAST(match_predicate);
      int head = cursp();
      codegen(s, (mrc_node *)cast->value, VAL);
      uint32_t fail_pos = JMPLINK_START;
      codegen_pattern(s, (mrc_node *)cast->pattern, head, &fail_pos, -1, 0);
      genop_1(s, OP_LOADTRUE, head);
      uint32_t done = genjmp(s, OP_JMP, JMPLINK_START);
      if (fail_pos != JMPLINK_START) dispatch_linked(s, fail_pos);
      genop_1(s, OP_LOADFALSE, head);
      dispatch(s, done);
      if (!val) pop();
      break;
    }
    case PM_MATCH_REQUIRED_NODE:
    {
      /* one-line `expr => pattern`: binds on match, raises
         NoMatchingPatternError otherwise; evaluates to nil. */
      CAST(match_required);
      int head = cursp();
      codegen(s, (mrc_node *)cast->value, VAL);
      uint32_t fail_pos = JMPLINK_START;
      codegen_pattern(s, (mrc_node *)cast->pattern, head, &fail_pos, -1, 0);
      uint32_t ok = genjmp(s, OP_JMP, JMPLINK_START);
      if (fail_pos != JMPLINK_START) dispatch_linked(s, fail_pos);
      genop_1(s, OP_LOADFALSE, cursp());
      genop_1(s, OP_MATCHERR, cursp());
      dispatch(s, ok);
      pop();
      if (val) {
        genop_1(s, OP_LOADNIL, cursp());
        push();
      }
      break;
    }
    case PM_CASE_MATCH_NODE:
    {
      CAST(case_match);
      int head = 0;
      uint32_t case_end_jumps = JMPLINK_START;
      uint32_t tmp;

      /* Optimization: detect if predicate is array literal */
      int known_array_len = -1;
      if (cast->predicate && nint(cast->predicate) == PM_ARRAY_NODE) {
        pm_array_node_t *arr = (pm_array_node_t *)cast->predicate;
        int has_splat = 0;
        for (size_t i = 0; i < arr->elements.size; i++) {
          if (nint(arr->elements.nodes[i]) == PM_SPLAT_NODE) {
            has_splat = 1;
            break;
          }
        }
        if (!has_splat) {
          known_array_len = arr->elements.size;
        }
      }

      /* Generate code for the case value */
      int cache = 0;
      if (cast->predicate) {
        head = cursp();
        codegen(s, (mrc_node *)cast->predicate, VAL);

        /* A register that keeps what `deconstruct` answered across the
           clauses, when more than one of them could ask (an array literal
           subject is never asked). */
        if (known_array_len < 0 && cast->conditions.size > 1) {
          for (size_t i = 0; i < cast->conditions.size; i++) {
            pm_in_node_t *in_n = (pm_in_node_t *)cast->conditions.nodes[i];
            if (in_n->pattern && pattern_deconstructs((mrc_node *)in_n->pattern)) {
              cache = cursp();
              genop_1(s, OP_LOADNIL, cache);
              push();
              break;
            }
          }
        }
      }

      /* Iterate through in clauses */
      for (size_t i = 0; i < cast->conditions.size; i++) {
        pm_in_node_t *in_n = (pm_in_node_t *)cast->conditions.nodes[i];
        uint32_t fail_pos = JMPLINK_START;

        /* Generate pattern matching code */
        if (in_n->pattern) {
          codegen_pattern(s, (mrc_node *)in_n->pattern, head, &fail_pos, known_array_len, cache);
        }

        /* Guard clauses on patterns are handled inside codegen_pattern (via PM_IF_NODE/PM_UNLESS_NODE wrappers) */

        /* Generate in-clause body */
        codegen(s, (mrc_node *)in_n->statements, val);
        if (val) pop();

        /* Jump to end of case/in */
        tmp = genjmp(s, OP_JMP, case_end_jumps);
        case_end_jumps = tmp;

        /* Dispatch fail jumps to next in-clause */
        if (fail_pos != JMPLINK_START) {
          dispatch_linked(s, fail_pos);
        }
      }

      /* Handle else clause */
      if (cast->else_clause) {
        codegen(s, (mrc_node *)cast->else_clause, val);
        if (val) pop();
      }
      else {
        /* No pattern matched: raise NoMatchingPatternError */
        genop_1(s, OP_LOADFALSE, cursp());
        genop_1(s, OP_MATCHERR, cursp());
      }

      /* Dispatch all end jumps */
      if (case_end_jumps != JMPLINK_START) {
        dispatch_linked(s, case_end_jumps);
      }

      if (val) {
        /* Move result to original case value position */
        if (head) {
          gen_move(s, head, cursp(), 0);
          pop_n(cache ? 2 : 1);
        }
        push();
      }
      else {
        if (head) pop_n(cache ? 2 : 1);
      }
      break;
    }
    case PM_SELF_NODE:
    {
      if (val) {
        genop_1(s, OP_LOADSELF, cursp());
        push();
      }
      break;
    }
    case PM_TRUE_NODE:
    {
      if (val) {
        genop_1(s, OP_LOADTRUE, cursp());
        push();
      }
      break;
    }
    case PM_FALSE_NODE:
    {
      if (val) {
        genop_1(s, OP_LOADFALSE, cursp());
        push();
      }
      break;
    }
    case PM_NIL_NODE:
    {
      if (val) {
        genop_1(s, OP_LOADNIL, cursp());
        push();
      }
      break;
    }
    case PM_CONSTANT_PATH_NODE:
    {
      CAST(constant_path);
      int sym = new_sym(s, cast->name);
      if (cast->parent) {
        codegen(s, cast->parent, VAL);
        pop();
      }
      else { /* NODE_COLON3 */
        genop_1(s, OP_OCLASS, cursp());
      }
      genop_2(s, OP_GETMCNST, cursp(), sym);
      if (val) push();
      break;
    }
    case PM_CLASS_NODE:
    {
      int idx;
      CAST(class);
      mrc_node *cpath = (mrc_node *)cast->constant_path;
      switch (nint(cpath)) {
        case PM_CONSTANT_READ_NODE:
          {
            genop_1(s, OP_LOADNIL, cursp());
            push();
            break;
          }
        case PM_CONSTANT_PATH_NODE:
          {
            mrc_node *parent = ((pm_constant_path_node_t *)cpath)->parent;
            if (parent) {
              codegen(s, parent, VAL);
            }
            else { /* ::ClassName - root namespace */
              genop_1(s, OP_OCLASS, cursp());
              push();
            }
            break;
          }
        default:
          codegen_error(s, "Invalid constant path node");
      }

      if (cast->superclass) {
        codegen(s, cast->superclass, VAL);
      }
      else {
        genop_1(s, OP_LOADNIL, cursp());
        push();
      }
      pop(); pop();
      idx = new_sym(s, cast->name);
      genop_2(s, OP_CLASS, cursp(), idx);
      if (!cast->body) {
        genop_1(s, OP_LOADNIL, cursp());
      }
      else {
        idx = scope_body(s, tree, val);
        genop_2(s, OP_EXEC, cursp(), idx);
      }
      if (val) {
        push();
      }
      break;
    }
    case PM_MODULE_NODE:
    {
      int idx;
      CAST(module);
      switch (nint(cast->constant_path)) {
        case PM_CONSTANT_PATH_NODE:
          {
            CAST3(constant_path, cast->constant_path, cpath);
            if (cpath->parent) {
              codegen(s, cpath->parent, VAL);
            }
            else { /* ::ModuleName - root namespace */
              genop_1(s, OP_OCLASS, cursp());
              push();
            }
            break;
          }
        case PM_CONSTANT_READ_NODE:
          genop_1(s, OP_LOADNIL, cursp());
          push();
          break;
        default:
          codegen_error(s, "Invalid constant path node");
      }
      pop();
      idx = new_sym(s, cast->name);
      genop_2(s, OP_MODULE, cursp(), idx);
      if (!cast->body) {
        genop_1(s, OP_LOADNIL, cursp());
      }
      else {
        idx = scope_body(s, tree, val);
        genop_2(s, OP_EXEC, cursp(), idx);
      }
      if (val) {
        push();
      }
      break;
    }
    case PM_ALIAS_METHOD_NODE:
    {
      CAST(alias_method);
      int a = alias_sym(s, (mrc_node *)cast->new_name);
      int b = alias_sym(s, (mrc_node *)cast->old_name);
      genop_2(s, OP_ALIAS, a, b);
      if (val) {
        genop_1(s, OP_LOADNIL, cursp());
        push();
      }
      break;
    }
    case PM_UNDEF_NODE:
    {
      CAST(undef);
      for (size_t i = 0; i < cast->names.size; i++) {
        genop_1(s, OP_UNDEF, alias_sym(s, (mrc_node *)cast->names.nodes[i]));
      }
      if (val) {
        genop_1(s, OP_LOADNIL, cursp());
        push();
      }
      break;
    }
    case PM_SUPER_NODE:
    {
      CAST(super);
      struct mscope m;
      int n = 0, nk = 0, st = 0;
      int sp = cursp();

      search_mscope(s, &m);
      push();
      CAST3(arguments, cast->arguments, arguments);
      if (arguments && (arguments->base.flags & PM_ARGUMENTS_NODE_FLAGS_CONTAINS_FORWARDING)) {
        /* `...` leaves the array, the hash and the block in place, as in
           gen_call() */
        gen_values(s, (mrc_node *)arguments, VAL, 14);
        push(); push(); pop(); pop();
        s->sp = sp;
        s->lineno = node_lineno(s->c, tree);
        genop_2(s, OP_SUPER, cursp(), 0xFF);
        if (val) push();
        break;
      }
      if (arguments) {
        st = n = gen_values(s, (mrc_node *)arguments, VAL, 14);
        if (n < 0) {
          st = 1; n = 15;
          push();
        }
        /* keyword arguments */
        for (size_t i = 0; i < arguments->arguments.size; i++) {
          mrc_node *t = (mrc_node *)arguments->arguments.nodes[i];
          if (nint(t) == PM_KEYWORD_HASH_NODE) {
            nk = gen_hash(s, t, VAL, 14);
            if (nk < 0) {st++; nk = 15;}
            else st += nk*2;
            n |= nk<<4;
          }
        }
        /* block argument */
        if (cast->block) {
          codegen(s, (mrc_node *)cast->block, VAL);
        }
        else if (m.ainfo >= 0) gen_blkmove(s, &m);
        else {
          genop_1(s, OP_LOADNIL, cursp());
          push();
        }
      }
      else { /* `super()` parentheses without argument */
        /* block argument */
        if (cast->block) {
          codegen(s, (mrc_node *)cast->block, VAL);
        }
        else if (m.ainfo >= 0) gen_blkmove(s, &m);
        else {
          genop_1(s, OP_LOADNIL, cursp());
          push();
        }
      }
      st++;
      pop_n(st+1);
      s->lineno = node_lineno(s->c, tree);
      genop_2(s, OP_SUPER, cursp(), n);
      if (val) push();
      break;
    }
    case PM_FORWARDING_SUPER_NODE:
    {
      CAST(forwarding_super);
      struct mscope m;
      int n = CALL_MAXARGS;
      int sp = cursp();

      search_mscope(s, &m);
      push();        /* room for receiver */
      if (m.ainfo > 0) {
        mrc_bool blk_lost = FALSE;

        genop_2S(s, OP_ARGARY, cursp(), mscope_operand(s, &m));
        push(); push(); push();   /* ARGARY pushes 3 values at most */
        pop(); pop(); pop();
        /* keyword arguments */
        if (m.ainfo & 0x1) {
          n |= CALL_MAXARGS<<4;
          push();
          blk_lost = gen_zsuper_kwargs(s, &m);
        }
        /* block argument */
        if (cast->block) {
          push();
          codegen(s, (mrc_node *)cast->block, VAL);
        }
        else if (blk_lost) {
          push();
          gen_blkmove(s, &m);
        }
      }
      else {
        /* block argument */
        if (cast->block) {
          codegen(s, (mrc_node *)cast->block, VAL);
        }
        else if (m.ainfo >= 0) {
          gen_blkmove(s, &m);
        }
        else {
          /* There is no method scope to belong to, so there is no block to
             forward: a `super` here raises rather than call anything.
             PM_SUPER_NODE says the same. */
          genop_1(s, OP_LOADNIL, cursp());
          push();
        }
        n = 0;
      }
      s->sp = sp;
      s->lineno = node_lineno(s->c, tree);
      genop_2(s, OP_SUPER, cursp(), n);
      if (val) push();
      break;
    }
    case PM_RETURN_NODE:
    {
      CAST(return);
      if (cast->arguments) {
        gen_retval(s, (mrc_node *)cast->arguments);
      }
      else {
        genop_1(s, OP_LOADNIL, cursp());
      }
      if (s->loop || return_leaves_upper_p(s)) {
        gen_return(s, OP_RETURN_BLK, cursp());
      }
      else {
        gen_return(s, OP_RETURN, cursp());
      }
      if (val) push();
      break;
    }
    case PM_YIELD_NODE:
    {
      CAST(yield);
      struct mscope m;
      int n = 0, nk = 0, st = 0;

      search_mscope(s, &m);
      if (m.ainfo < 0) codegen_error(s, "invalid yield (SyntaxError)");
      push();
      CAST3(arguments, cast->arguments, arguments);
      if (arguments) {
        st = n = gen_values(s, (mrc_node *)cast->arguments, VAL, 14);
        if (n < 0) {
          st = 1; n = 15;
          push();
        }
        /* keyword arguments */
        for (size_t i = 0; i < arguments->arguments.size; i++) {
          mrc_node *t = (mrc_node *)arguments->arguments.nodes[i];
          if (nint(t) == PM_KEYWORD_HASH_NODE) {
            nk = gen_hash(s, t, VAL, 14);
            if (nk < 0) {st++; nk = 15;}
            else st += nk*2;
            n |= nk<<4;
          }
        }
      }
      push(); pop(); /* space for a block */
      pop_n(st+1);
      s->lineno = node_lineno(s->c, tree);
      genop_2S(s, OP_BLKPUSH, cursp(), mscope_operand(s, &m));
      if (nk == 0 && n < 15) {
        /* fast path: direct block call without method dispatch */
        genop_2(s, OP_BLKCALL, cursp(), n);
      }
      else {
        /* SEND carries the keyword count / splat array to Proc#call */
        genop_3(s, OP_SEND, cursp(), new_sym(s, MRC_SYM_1(call)), n);
      }
      if (val) push();
      break;
    }
    case PM_BREAK_NODE:
    {
      CAST(break);
      loop_break(s, (mrc_node *)cast->arguments);
      if (val) push();
      break;
    }
    case PM_NEXT_NODE:
    {
      CAST(next);
      /* next targets the enclosing loop or block, not the exception
         frames of surrounding begin/rescue, just like break and redo */
      struct loopinfo *lp = s->loop;
      while (lp && (lp->type == LOOP_BEGIN || lp->type == LOOP_RESCUE)) {
        lp = lp->prev;
      }
      if (!lp) {
        raise_error(s, "unexpected next");
      }
      else if (lp->type == LOOP_NORMAL) {
        codegen(s, (mrc_node *)cast->arguments, NOVAL);
        genjmp(s, OP_JMPUW, lp->pc0);
      }
      else {
        if ((mrc_node *)cast->arguments) {
          /* next v returns v itself; gen_retval unwraps a single argument
             instead of wrapping it in an array (next 1, 2 stays [1, 2]) */
          gen_retval(s, (mrc_node *)cast->arguments);
        }
        else {
          genop_1(s, OP_LOADNIL, cursp());
        }
        gen_return(s, OP_RETURN, cursp());
      }
      if (val) push();
      break;
    }
    case PM_REDO_NODE:
    {
      struct loopinfo *lp = s->loop;
      while (lp && (lp->type == LOOP_BEGIN || lp->type == LOOP_RESCUE)) {
        lp = lp->prev;
      }
      if (!lp) {
        raise_error(s, "unexpected redo");
      }
      else {
        genjmp(s, OP_JMPUW, lp->pc1);
      }
      if (val) push();
      break;
    }
    case PM_RETRY_NODE:
    {
      const char *msg = "unexpected retry";
      const struct loopinfo *lp = s->loop;
      while (lp && lp->type != LOOP_RESCUE) {
        lp = lp->prev;
      }
      if (!lp) {
        raise_error(s, msg);
      }
      else {
        genjmp(s, OP_JMPUW, lp->pc0);
      }
      if (val) push();
      break;
    }
    case PM_BEGIN_NODE:
    {
      CAST(begin);
      if (cast->rescue_clause == NULL && cast->else_clause == NULL &&
          cast->ensure_clause == NULL) {
        /* plain begin/end: no exception machinery, just the body. Emitting
           the rescue scaffold here left a dangling jump and an unbalanced
           loop entry that corrupted following code. */
        gen_begin(s, (mrc_node *)cast, val);
        break;
      }
      int noexc;
      uint32_t exend, pos1;
      struct loopinfo *lp;
      int catch_entry, begin, end;

      /* for ensure */
      int ensure_catch_entry = -1, ensure_begin = 0;
      if (cast->ensure_clause && cast->ensure_clause->statements) {
        /* `redo` jumps to the start of a block's body; the ensure has to
           begin past it, or the jump looks like one that stays inside, as
           `retry` is */
        lp = s->loop;
        while (lp && (lp->type == LOOP_BEGIN || lp->type == LOOP_RESCUE)) {
          lp = lp->prev;
        }
        if (lp && lp->pc1 == s->pc) {
          genop_0(s, OP_NOP);
        }
        ensure_catch_entry = catch_handler_new(s);
        ensure_begin = s->pc;
      }

      lp = loop_push(s, LOOP_BEGIN);
      lp->pc0 = new_label(s);
      /* a rescue entry only with a clause to land on: without one, the
         exception went on past the begin as if it had been rescued */
      catch_entry = cast->rescue_clause ? catch_handler_new(s) : -1;
      begin = s->pc;
      /* begin */
      gen_begin(s, (mrc_node *)cast, VAL);
      pop();
      lp->type = LOOP_RESCUE;
      end = s->pc;
      noexc = genjmp_0(s, OP_JMP);
      if (catch_entry >= 0) {
        catch_handler_set(s, catch_entry, MRC_CATCH_RESCUE, begin, end, s->pc);
      }
      exend = JMPLINK_START;
      pos1 = JMPLINK_START;
      if (cast->rescue_clause) {
        int errsave, exc, landing;
        int err_catch;
        uint32_t err_begin, err_end;
        /* Where the begin leaves its value: the register it would use with no
           saved slot at all, so that a clause and a body that raised nothing
           agree on it. */
        landing = cursp();
        push();
        /* What `$!` held before this begin, kept below the exception register
           so that a clause body cannot reuse it, and read on the way in so
           that leaving a clause can put it back.  Only an exception reaches
           here, so a begin whose body raises nothing never touches the name.
           The handler takes the exception first: until it does, a task
           switch or preemption between two instructions sees one in flight
           (#7662).  Taking it leaves `$!` alone, so the name is read after. */
        errsave = cursp();
        push();
        exc = cursp();
        genop_1(s, OP_EXCEPT, exc);
        genop_2(s, OP_GETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
        push();
        err_catch = catch_handler_new(s);
        err_begin = s->pc;
        /* rescue */
        gen_rescue(s, (mrc_node *)cast->rescue_clause, &pos1, &exc, &exend, val, errsave, landing);
        if (pos1 != JMPLINK_START) {
          dispatch(s, pos1);
          /* No clause matched, so this begin never named the exception and
             what it saved goes back before the raise carries on outward. */
          genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
          genop_1(s, OP_RAISEIF, exc);
        }
        pop();
        /* A clause left by `return`, `break` or a raise of its own passes none
           of the restores above, so the same restore is also an ensure over
           the clauses: the only way out that skips it is the VM tearing the
           frame down, where the name is going away regardless.  Normal exits
           reach here already restored and jump past it. */
        {
          int idx;
          push();
          err_end = s->pc;
          push();
          idx = cursp();
          genop_1(s, OP_EXCEPT, idx);
          push();                 /* counted in nregs */
          pop();
          genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
          genop_1(s, OP_RAISEIF, idx);
          pop();
          pop();
          catch_handler_set(s, err_catch, MRC_CATCH_ENSURE, err_begin, err_end, err_end);
        }
        pop();
      }
      pop();
      dispatch(s, noexc);
      if (cast->else_clause) {
        codegen(s, (mrc_node *)cast->else_clause, val);
      }
      else if (val) {
        push();
      }
      dispatch_linked(s, exend);
      loop_pop(s, NOVAL);

      /* ensure */
      if (cast->ensure_clause && cast->ensure_clause->statements) {
        /* When rescue is present, cursp is 1 higher than the no-rescue case
         * regardless of val. Normalize before gen_ensure so that the node
         * stays register-balanced; otherwise a NOVAL begin/rescue/ensure
         * (e.g. as a loop body) leaks one register and `break value` lands
         * in a different register than the loop exit reads. */
        if (cast->rescue_clause) pop();
        gen_ensure(s, (mrc_node *)cast->ensure_clause, ensure_catch_entry, ensure_begin);
      }
      else if (!cast->rescue_clause) {
        /* With no rescue the begin comes out one register short, which the
           slot gen_ensure() holds on to makes up for; an empty ensure emits
           nothing, so the slot is taken here instead. Left short, a begin
           whose value is used shared its register with whatever came next:
           the argument after `(begin ensure end)` overwrote it, and a splat
           after it left the VM reading an array that was not there. */
        push();
      }
      break;
    }
    case PM_RESCUE_MODIFIER_NODE:
    {
      CAST(rescue_modifier);
      int catch_entry, begin_pos, end_pos;
      struct loopinfo *lp;

      lp = loop_push(s, LOOP_BEGIN);
      lp->pc0 = new_label(s);
      catch_entry = catch_handler_new(s);
      begin_pos = s->pc;

      /* evaluate main expression */
      codegen(s, cast->expression, val);
      if (val) pop();

      lp->type = LOOP_RESCUE;
      end_pos = s->pc;
      int noexc = genjmp_0(s, OP_JMP);
      catch_handler_set(s, catch_entry, MRC_CATCH_RESCUE, begin_pos, end_pos, s->pc);

      /* rescue expression - only catches StandardError */
      /* The same layout as a begin with a rescue clause: the value lands
         where the expression left its own, `$!` is saved below the exception
         register on the way in and put back on the way out.  The exception
         is taken before `$!` is read, as there. */
      int landing = cursp();
      push();
      int errsave = cursp();
      push();
      int exc = cursp();
      genop_1(s, OP_EXCEPT, exc);
      genop_2(s, OP_GETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
      push();
      /* check if exception is StandardError */
      genop_2(s, OP_GETCONST, cursp(), new_sym(s, MRC_SYM_1(StandardError)));
      push();
      pop();
      genop_2(s, OP_RESCUE, exc, cursp());
      int rescue_jmp = genjmp2_0(s, OP_JMPIF, cursp(), val);
      /* not StandardError - re-raise */
      genop_1(s, OP_RAISEIF, exc);
      /* StandardError - execute rescue expression */
      dispatch(s, rescue_jmp);
      pop();
      genop_2(s, OP_SETGV, exc, new_sym(s, MRC_SYM_2(errinfo)));
      int err_catch = catch_handler_new(s);
      uint32_t err_begin = s->pc;
      codegen(s, cast->rescue_expression, val);
      if (val) pop();
      genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
      if (val) gen_move(s, landing, cursp(), 0);
      int restored = genjmp_0(s, OP_JMP);
      /* A rescue expression left by `return`, `break` or a raise of its own
         passes the restore above by, so the restore is also an ensure over
         it. */
      {
        uint32_t err_end = s->pc;
        push();
        int idx = cursp();
        genop_1(s, OP_EXCEPT, idx);
        push();                 /* counted in nregs */
        pop();
        genop_2(s, OP_SETGV, errsave, new_sym(s, MRC_SYM_2(errinfo)));
        genop_1(s, OP_RAISEIF, idx);
        pop();
        catch_handler_set(s, err_catch, MRC_CATCH_ENSURE, err_begin, err_end, err_end);
      }
      pop();
      pop();
      dispatch(s, restored);

      dispatch(s, noexc);
      if (val) push();
      loop_pop(s, NOVAL);
      break;
    }
    case PM_BLOCK_ARGUMENT_NODE:
    {
      CAST(block_argument);
      if (!cast->expression) {
        mrc_sym and_sym = MRC_OPSYM_2(and);
        int idx = lv_idx(s, and_sym);
        if (idx == 0) {
          gen_getupvar(s, cursp(), and_sym);
        }
        else {
          gen_move(s, cursp(), idx, val);
        }
        if (val) push();
      }
      else {
        codegen(s, cast->expression, val);
      }
      break;
    }
    case PM_POST_EXECUTION_NODE:
    {
      codegen_error(s, "END not supported");
      break;
    }
    case PM_RANGE_NODE:
    {
      CAST(range);
      codegen(s, cast->left, val);
      codegen(s, cast->right, val);
      if (val) {
        mrc_code op;
        if (cast->base.flags & PM_RANGE_FLAGS_EXCLUDE_END) {
          op = OP_RANGE_EXC;
        }
        else {
          op = OP_RANGE_INC;
        }
        pop(); pop();
        genop_1(s, op, cursp());
        push();
      }
      break;
    }
    case PM_SOURCE_FILE_NODE:
    {
      if (val) {
        CAST(source_file);
        char *p = (char *)cast->filepath.source;
        mrc_int len = cast->filepath.length;
        int off = new_lit_str(s, p, len);
        genop_2(s, OP_STRING, cursp(), off);
        push();
      }
      break;
    }
    case PM_SOURCE_LINE_NODE:
    {
      if (val) {
        int line = node_lineno(s->c, tree);
        gen_int(s, cursp(), (mrc_int)line);
        push();
      }
      break;
    }
    case PM_SOURCE_ENCODING_NODE:
    {
      /* a literal, as __FILE__ and __LINE__ are: nothing in void context,
         where a push would leave the stack one register off */
      if (val) {
        genop_3(s, OP_SSEND, cursp(), new_sym(s, MRC_SYM_1(__ENCODING__)), 0);
        push();
        /* OP_SSEND uses the register past its result for the block */
        push();
        pop();
      }
      break;
    }
    case PM_FORWARDING_ARGUMENTS_NODE:
    {
      if (val) {
        int idx;
        genop_1(s, OP_LOADNIL, cursp());
        push();
        // *
        idx = lv_idx(s, MRC_OPSYM_2(mul));
        assert(idx != 0);
        gen_move(s, cursp(), idx, val);
        pop();
        genop_1(s, OP_ARYCAT, cursp());
        push();
        // **
        genop_2(s, OP_HASH, cursp(), 0);
        push();
        idx = lv_idx(s, MRC_OPSYM_2(pow));
        assert(idx != 0);
        gen_move(s, cursp(), idx, val);
        pop();
        genop_1(s, OP_HASHCAT, cursp());
        push();
        // &
        idx = lv_idx(s, MRC_OPSYM_2(and));
        assert(idx != 0);
        gen_move(s, cursp(), idx, val);
      }
      break;
    }
    case PM_DEFINED_NODE:
    {
      CAST(defined);
      codegen_defined(s, cast->value, val);
      break;
    }
    default:
    {
      char buf[256];
      snprintf(buf, sizeof(buf), "Not implemented: %s", pm_node_type((pm_node_type_t)nt));
      codegen_error(s, buf);
      break;
    }
  }
 exit:
  s->rlev = rlev;
}
